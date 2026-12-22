// Phase 5 — LocalhostProvider: sync against a loopback-only endpoint (127.0.0.1 / [::1]).
//
// Invariants:
// - Binds strictly to loopback (127.0.0.1 or [::1]) via baseUrl validation.
// - Requires an explicit scoped bearer token (`scopedToken`), a non-empty list of allowed origins,
//   optionally enables Private Network Access (PNA), and enforces a request-size limit.
// - Servers only ever store opaque/encrypted blobs; no task/project parsing happens here.
// - Maintains an independent ProviderSyncState, isolated from WebDAV and RemoteHTTP providers.

// --- Localhost configuration & validation (shared contract) ---
//
// The provider reuses `SyncRemoteContracts.localhostConfig` and
// `SyncRemoteContracts.validateLocalhostConfig` so the contract and its
// implementation stay in sync.

let validateLocalhostConfig = SyncRemoteContracts.validateLocalhostConfig
let isLoopbackHost = SyncRemoteContracts.isLoopbackHost

// --- HTTP transport (mirrors WebDAVProvider's transport, scoped to loopback) ---

type httpMethod = | GET | PUT | HEAD | POST | DELETE | OPTIONS

type httpRequest = {
  method: httpMethod,
  url: string,
  headers: dict<string>,
  body: option<string>,
}

type httpResponse = {
  status: int,
  headers: dict<string>, // Lowercased header names
  body: string,
}

type transport = httpRequest => promise<result<httpResponse, string>>

let httpMethodToString = (m: httpMethod): string =>
  switch m {
  | GET => "GET"
  | PUT => "PUT"
  | HEAD => "HEAD"
  | POST => "POST"
  | DELETE => "DELETE"
  | OPTIONS => "OPTIONS"
  }

let fetchTransport: transport = %raw(`async function (req) {
  if (typeof globalThis === 'undefined' || typeof globalThis.fetch !== 'function') {
    return { TAG: 'Error', _0: 'fetch API is not available in this environment.' };
  }
  try {
    const init = {
      method: req.method,
      headers: req.headers,
    };
    if (req.body !== undefined) {
      init.body = req.body;
    }
    const res = await globalThis.fetch(req.url, init);
    const headers = {};
    res.headers.forEach(function (val, key) {
      headers[String(key).toLowerCase()] = val;
    });
    const text = req.method === 'HEAD' ? '' : await res.text();
    return {
      TAG: 'Ok',
      _0: { status: res.status, headers: headers, body: text },
    };
  } catch (err) {
    return { TAG: 'Error', _0: err && err.message ? String(err.message) : String(err) };
  }
}`)

let stripTrailingSlash = (url: string): string => {
  let trimmed = String.trim(url)
  String.endsWith(trimmed, "/") && String.length(trimmed) > 1
    ? String.slice(trimmed, ~start=0, ~end=String.length(trimmed) - 1)
    : trimmed
}

let validateConfig = (cfg: SyncRemoteContracts.localhostConfig): result<SyncRemoteContracts.localhostConfig, string> => {
  let trimmedUrl = stripTrailingSlash(cfg.baseUrl)
  if String.length(String.trim(cfg.providerId)) == 0 {
    Error("LocalhostProvider providerId cannot be empty.")
  } else if String.length(trimmedUrl) == 0 {
    Error("LocalhostProvider baseUrl cannot be empty.")
  } else if !isLoopbackHost(trimmedUrl) {
    Error(`LocalhostProvider baseUrl must be loopback (127.0.0.1 or [::1]), got "${cfg.baseUrl}".`)
  } else if String.length(String.trim(cfg.scopedToken)) == 0 {
    Error("LocalhostProvider requires a non-empty scoped token.")
  } else if Array.length(cfg.allowedOrigins) == 0 {
    Error("LocalhostProvider requires at least one explicitly allowed origin.")
  } else if cfg.allowedOrigins->Array.some(o => String.trim(o) == "*" || String.length(String.trim(o)) == 0) {
    Error("LocalhostProvider allowedOrigins must not contain '*' or empty entries.")
  } else if cfg.maxRequestBytes < 1 {
    Error("LocalhostProvider maxRequestBytes must be a positive integer.")
  } else {
    Ok({
      ...cfg,
      baseUrl: trimmedUrl,
    })
  }
}

type t = {
  config: SyncRemoteContracts.localhostConfig,
  transport: transport,
  authHeader: string,
  encryption: option<SyncProvider.encryptionConfig>,
}

let create = (
  ~config: SyncRemoteContracts.localhostConfig,
  ~transport: transport=fetchTransport,
  ~encryption: option<SyncProvider.encryptionConfig>=None,
): result<t, string> =>
  switch validateConfig(config) {
  | Error(e) => Error(e)
  | Ok(clean) =>
    Ok({
      config: clean,
      transport,
      authHeader: "Bearer " ++ clean.scopedToken,
      encryption,
    })
  }

let makeHeaders = (provider: t, ~extra: array<(string, string)>=[]): dict<string> => {
  let h = Dict.make()
  Dict.set(h, "Authorization", provider.authHeader)
  if provider.config.enablePnaHeader {
    Dict.set(h, "Access-Control-Allow-Private-Network", "true")
  }
  extra->Array.forEach(((k, v)) => Dict.set(h, k, v))
  h
}

let getHeader = (res: httpResponse, name: string): option<string> => {
  let target = String.toLowerCase(name)
  switch Dict.get(res.headers, target) {
  | Some(v) if String.length(String.trim(v)) > 0 => Some(String.trim(v))
  | _ => None
  }
}

let mapStatusError = (status: int, res: httpResponse): SyncProvider.providerError =>
  if status == 401 || status == 403 {
    SyncProvider.AuthError(`Localhost server rejected credentials (HTTP ${Int.toString(status)}).`)
  } else if status == 507 {
    SyncProvider.QuotaExceeded("Localhost storage quota exceeded (HTTP 507).")
  } else if status == 429 {
    let retryAfter = getHeader(res, "retry-after")->Option.flatMap(v => Int.fromString(v))
    SyncProvider.RateLimited({retryAfterSeconds: retryAfter})
  } else if status >= 500 {
    SyncProvider.Unavailable(`Localhost server error (HTTP ${Int.toString(status)}).`)
  } else {
    SyncProvider.NetworkError(`Unexpected Localhost HTTP status ${Int.toString(status)}.`)
  }

let buildUrl = (provider: t, path: string): string => provider.config.baseUrl ++ path

// Enforce the request-size limit before sending any request with a body.
let checkRequestSize = (body: option<string>, limit: int): result<unit, string> =>
  switch body {
  | None => Ok()
  | Some(b) =>
    if String.length(b) > limit {
      Error(`Request body exceeds maxRequestBytes limit (${Int.toString(String.length(b))} > ${Int.toString(limit)}).`)
    } else {
      Ok()
    }
  }

let send = async (
  provider: t,
  ~method: httpMethod,
  ~path: string,
  ~extraHeaders: array<(string, string)>=[],
  ~body: option<string>=None,
): result<httpResponse, SyncProvider.providerError> =>
  switch checkRequestSize(body, provider.config.maxRequestBytes) {
  | Error(msg) => Error(SyncProvider.NetworkError(msg))
  | Ok() =>
    let req: httpRequest = {
      method,
      url: buildUrl(provider, path),
      headers: makeHeaders(provider, ~extra=extraHeaders),
      body,
    }
    switch await provider.transport(req) {
    | Error(msg) => Error(SyncProvider.NetworkError(msg))
    | Ok(res) => Ok(res)
    }
  }

// --- Remote endpoint paths ---

module RemoteEndpoints = {
  let push = "/v1/sync/push"
  let pull = "/v1/sync/pull"
  let manifest = "/v1/sync/manifest"
  let deleteDevice = "/v1/sync/device"
}

// --- SyncProvider.S implementation ---

let id = (provider: t): string => provider.config.providerId

let kind = (_provider: t): SyncProvider.providerKind => SyncProvider.LocalhostKind

let capabilities = (_provider: t): SyncProvider.providerCapabilities => {
  supportsConditionalWrites: true,
  supportsRangeReads: false,
  supportsSnapshots: true,
  supportsDeviceRevocation: false,
}

let healthCheck = async (provider: t): result<unit, SyncProvider.providerError> =>
  switch await send(
    provider,
    ~method=OPTIONS,
    ~path=RemoteEndpoints.manifest,
  ) {
  | Error(e) => Error(e)
  | Ok(res) =>
    if res.status >= 200 && res.status < 300 || res.status == 404 || res.status == 401 {
      Ok()
    } else {
      Error(mapStatusError(res.status, res))
    }
  }

let pullManifest = async (
  provider: t,
): result<option<SyncProvider.manifestEnvelope>, SyncProvider.providerError> =>
  switch await send(provider, ~method=GET, ~path=RemoteEndpoints.manifest) {
  | Error(e) => Error(e)
  | Ok(res) =>
    if res.status == 404 {
      Ok(None)
    } else if res.status >= 200 && res.status < 300 {
      let decoded = switch provider.encryption {
      | Some(enc) =>
        await SyncProvider.decodeEncryptedManifest(
          ~dek=enc.dek,
          ~raw=res.body,
        )
      | None => SyncProvider.decodeManifest(res.body)
      }
      decoded->Result.map(manifest => {
        let envelope: SyncProvider.manifestEnvelope = {
          manifest,
          etag: getHeader(res, "etag"),
        }
        Some(envelope)
      })
    } else {
      Error(mapStatusError(res.status, res))
    }
  }

let pushManifest = async (
  provider: t,
  write: SyncProvider.conditionalWrite<SyncProvider.manifest>,
): result<SyncProvider.manifestEnvelope, SyncProvider.providerError> => {
  let encodedBodyRes = switch provider.encryption {
  | Some(enc) =>
    await SyncProvider.encodeEncryptedManifest(
      ~dek=enc.dek,
      ~keyId=enc.keyId,
      ~manifest=write.payload,
    )
  | None => Ok(SyncProvider.encodeManifest(write.payload))
  }
  switch encodedBodyRes {
  | Error(msg) => Error(SyncProvider.CorruptPayload(msg))
  | Ok(encodedBody) =>
    // Match WebDAVProvider's conditional-write semantics:
    //   ifMatchEtag=None + expectedRevision=None  -> If-None-Match: * (initial creation)
    //   ifMatchEtag=Some(etag)                   -> If-Match: etag
    let condHeaders = switch write.ifMatchEtag {
    | Some(etag) => [("Content-Type", "application/json"), ("If-Match", etag)]
    | None => [("Content-Type", "application/json"), ("If-None-Match", "*")]
    }
    switch await send(
      provider,
      ~method=PUT,
      ~path=RemoteEndpoints.manifest,
      ~extraHeaders=condHeaders,
      ~body=Some(encodedBody),
    ) {
    | Error(e) => Error(e)
    | Ok(res) =>
      if res.status >= 200 && res.status < 300 {
        Ok({manifest: write.payload, etag: getHeader(res, "etag")})
      } else if res.status == 412 {
        let actual = getHeader(res, "etag")
        Error(
          SyncProvider.PreconditionFailed({
            expectedEtag: write.ifMatchEtag->Option.getOr("*"),
            actualEtag: actual,
          }),
        )
      } else {
        Error(mapStatusError(res.status, res))
      }
    }
  }
}

let pullBatch = async (
  provider: t,
  ~batchRef: SyncProvider.remoteBatchRef,
): result<SyncProvider.opaqueBlob, SyncProvider.providerError> =>
  if !SyncProvider.isSafePathSegment(batchRef.batchId) {
    Error(SyncProvider.CorruptPayload(`Invalid batchId "${batchRef.batchId}".`))
  } else {
    let path = RemoteEndpoints.push ++ "/" ++ batchRef.batchId
    switch await send(provider, ~method=GET, ~path) {
    | Error(e) => Error(e)
    | Ok(res) =>
      if res.status >= 200 && res.status < 300 {
        let actualChecksum = SyncCodecs.computeChecksum(res.body)
        if actualChecksum != batchRef.wireChecksum {
          Error(
            SyncProvider.CorruptPayload(
              `Batch "${batchRef.batchId}" wire checksum mismatch (expected ${batchRef.wireChecksum}, got ${actualChecksum}).`,
            ),
          )
        } else {
          Ok(res.body)
        }
      } else if res.status == 404 {
        Error(SyncProvider.Unavailable(`Batch "${batchRef.batchId}" was not found on Localhost server.`))
      } else {
        Error(mapStatusError(res.status, res))
      }
    }
  }

let pushBatch = async (
  provider: t,
  ~batchRef: SyncProvider.remoteBatchRef,
  ~blob: SyncProvider.opaqueBlob,
): result<SyncProvider.pushBatchResult, SyncProvider.providerError> =>
  if !SyncProvider.isSafePathSegment(batchRef.batchId) {
    Error(SyncProvider.CorruptPayload(`Invalid batchId "${batchRef.batchId}".`))
  } else if SyncCodecs.computeChecksum(blob) != batchRef.wireChecksum {
    Error(
      SyncProvider.CorruptPayload(
        `Batch "${batchRef.batchId}" upload blob does not match its wire checksum.`,
      ),
    )
  } else {
    let batchPath = RemoteEndpoints.push ++ "/" ++ batchRef.batchId
    switch await send(
      provider,
      ~method=POST,
      ~path=batchPath,
      ~extraHeaders=[
        ("Content-Type", "application/octet-stream"),
        ("If-None-Match", "*"),
      ],
      ~body=Some(blob),
    ) {
    | Error(e) => Error(e)
    | Ok(res) =>
      if res.status >= 200 && res.status < 300 {
        Ok({batchRef, alreadyExisted: false})
      } else if res.status == 412 {
        // Idempotent re-upload: existing batch won the race.
        Ok({batchRef, alreadyExisted: true})
      } else {
        Error(mapStatusError(res.status, res))
      }
    }
  }

let pullSnapshot = async (
  provider: t,
  ~snapshotRef: SyncProvider.remoteSnapshotRef,
): result<SyncProvider.opaqueBlob, SyncProvider.providerError> =>
  if !SyncProvider.isSafePathSegment(snapshotRef.snapshotId) {
    Error(SyncProvider.CorruptPayload(`Invalid snapshotId "${snapshotRef.snapshotId}".`))
  } else {
    let path = RemoteEndpoints.push ++ "/snapshots/" ++ snapshotRef.snapshotId
    switch await send(provider, ~method=GET, ~path) {
    | Error(e) => Error(e)
    | Ok(res) =>
      if res.status >= 200 && res.status < 300 {
        let actualChecksum = SyncCodecs.computeChecksum(res.body)
        if actualChecksum != snapshotRef.checksum {
          Error(
            SyncProvider.CorruptPayload(
              `Snapshot "${snapshotRef.snapshotId}" checksum mismatch (expected ${snapshotRef.checksum}, got ${actualChecksum}).`,
            ),
          )
        } else {
          Ok(res.body)
        }
      } else if res.status == 404 {
        Error(SyncProvider.Unavailable(`Snapshot "${snapshotRef.snapshotId}" not found on Localhost server.`))
      } else {
        Error(mapStatusError(res.status, res))
      }
    }
  }

let pushSnapshot = async (
  provider: t,
  ~snapshotRef: SyncProvider.remoteSnapshotRef,
  ~blob: SyncProvider.opaqueBlob,
): result<unit, SyncProvider.providerError> =>
  if !SyncProvider.isSafePathSegment(snapshotRef.snapshotId) {
    Error(SyncProvider.CorruptPayload(`Invalid snapshotId "${snapshotRef.snapshotId}".`))
  } else {
    switch await send(
      provider,
      ~method=PUT,
      ~path=RemoteEndpoints.push ++ "/snapshots/" ++ snapshotRef.snapshotId,
      ~extraHeaders=[("Content-Type", "application/octet-stream")],
      ~body=Some(blob),
    ) {
    | Error(e) => Error(e)
    | Ok(res) =>
      if res.status >= 200 && res.status < 300 {
        Ok()
      } else if res.status == 412 {
        // Snapshot already exists: verify the stored bytes match the declared checksum.
        switch await pullSnapshot(provider, ~snapshotRef) {
        | Ok(_) => Ok()
        | Error(e) => Error(e)
        }
      } else {
        Error(mapStatusError(res.status, res))
      }
    }
  }

let deleteDevice = async (
  provider: t,
): result<unit, SyncProvider.providerError> =>
  switch await send(
    provider,
    ~method=DELETE,
    ~path=RemoteEndpoints.deleteDevice,
  ) {
  | Error(e) => Error(e)
  | Ok(res) =>
    if res.status >= 200 && res.status < 300 || res.status == 404 {
      Ok()
    } else {
      Error(mapStatusError(res.status, res))
    }
  }

let asAdapter = (provider: t): SyncProvider.adapter => {
  id: id(provider),
  kind: kind(provider),
  capabilities: capabilities(provider),
  healthCheck: () => healthCheck(provider),
  pullManifest: () => pullManifest(provider),
  pushManifest: write => pushManifest(provider, write),
  pullBatch: batchRef => pullBatch(provider, ~batchRef),
  pushBatch: (batchRef, blob) => pushBatch(provider, ~batchRef, ~blob),
  pullSnapshot: snapshotRef => pullSnapshot(provider, ~snapshotRef),
  pushSnapshot: (snapshotRef, blob) => pushSnapshot(provider, ~snapshotRef, ~blob),
}
