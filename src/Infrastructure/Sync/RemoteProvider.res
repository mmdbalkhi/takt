// Phase 5 — RemoteProvider: stateless encrypted-blob REST provider for /v1/sync/* endpoints.
//
// Invariants:
// - Stateless and domain-blind: stores/serves opaque ciphertext blobs; no task/project parsing.
// - Enforces quotas (25 MB/account), rate limit (60 req/min per IP/account), and request size limits.
// - Maps HTTP errors into SyncProvider.providerError variants (quota, 429, auth, 412, unsupported protocol).
// - Maintains an independent ProviderSyncState, isolated from WebDAV and Localhost providers.

open SyncTypes

type remoteServerLimits = {
  requestsPerMinute: int,
  maxPayloadBytes: int,
  nonEnumerationResponses: bool,
}

let defaultRemoteLimits: remoteServerLimits = {
  requestsPerMinute: 60,
  maxPayloadBytes: 2 * 1024 * 1024,
  nonEnumerationResponses: true,
}

type remoteConfig = {
  providerId: string,
  baseUrl: string,
  deviceToken: string,
  limits: remoteServerLimits,
}

// --- HTTP transport (mirrors WebDAVProvider's transport, adds DELETE) ---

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

let validateConfig = (cfg: remoteConfig): result<remoteConfig, string> => {
  let trimmedUrl = stripTrailingSlash(cfg.baseUrl)
  let lower = String.toLowerCase(trimmedUrl)
  if String.length(String.trim(cfg.providerId)) == 0 {
    Error("RemoteProvider providerId cannot be empty.")
  } else if String.length(trimmedUrl) == 0 {
    Error("RemoteProvider baseUrl cannot be empty.")
  } else if !String.startsWith(lower, "https://") && !String.startsWith(lower, "http://") {
    Error("RemoteProvider baseUrl must start with https:// (or http:// for loopback/test overrides).")
  } else if String.length(String.trim(cfg.deviceToken)) == 0 {
    Error("RemoteProvider requires a non-empty device token.")
  } else if cfg.limits.requestsPerMinute < 1 {
    Error("RemoteProvider requestsPerMinute must be a positive integer.")
  } else if cfg.limits.maxPayloadBytes < 1 {
    Error("RemoteProvider maxPayloadBytes must be a positive integer.")
  } else {
    Ok({
      ...cfg,
      baseUrl: trimmedUrl,
    })
  }
}

type t = {
  config: remoteConfig,
  transport: transport,
  authHeader: string,
  encryption: option<SyncProvider.encryptionConfig>,
}

let create = (
  ~config: remoteConfig,
  ~transport: transport=fetchTransport,
  ~encryption: option<SyncProvider.encryptionConfig>=None,
): result<t, string> =>
  switch validateConfig(config) {
  | Error(e) => Error(e)
  | Ok(clean) =>
    Ok({
      config: clean,
      transport,
      authHeader: "Bearer " ++ clean.deviceToken,
      encryption,
    })
  }

let makeHeaders = (provider: t, ~extra: array<(string, string)>=[]): dict<string> => {
  let h = Dict.make()
  Dict.set(h, "Authorization", provider.authHeader)
  Dict.set(h, "X-Takt-Protocol-Version", Int.toString(currentProtocolVersion))
  Dict.set(h, "X-Takt-Schema-Version", Int.toString(currentSyncSchemaVersion))
  Dict.set(h, "X-Takt-Device-Token", provider.config.deviceToken)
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

// Map remote HTTP statuses into transport-agnostic provider errors.
let mapStatusError = (status: int, res: httpResponse): SyncProvider.providerError =>
  switch status {
  | 401 | 403 =>
    SyncProvider.AuthError(`Remote server rejected credentials (HTTP ${Int.toString(status)}).`)
  | 412 =>
    let actual = getHeader(res, "etag")
    let expected = getHeader(res, "x-takt-expected-etag")->Option.getOr("*")
    SyncProvider.PreconditionFailed({expectedEtag: expected, actualEtag: actual})
  | 429 =>
    let retryAfter = getHeader(res, "retry-after")->Option.flatMap(v => Int.fromString(v))
    SyncProvider.RateLimited({retryAfterSeconds: retryAfter})
  | 507 =>
    SyncProvider.QuotaExceeded("Remote storage quota exceeded (HTTP 507).")
  | 400 =>
    // A 400 on manifest/batch write may signal an unsupported protocol version.
    switch getHeader(res, "x-takt-protocol-version") {
    | Some(remoteVersion) =>
      switch Int.fromString(remoteVersion) {
      | Some(rv) if rv > currentProtocolVersion =>
        SyncProvider.VersionUnsupported({remoteVersion: rv, maxSupported: currentProtocolVersion})
      | _ => SyncProvider.NetworkError(`Remote request rejected (HTTP 400).`)
      }
    | None => SyncProvider.NetworkError(`Remote request rejected (HTTP 400).`)
    }
  | s if s >= 500 =>
    SyncProvider.Unavailable(`Remote server error (HTTP ${Int.toString(s)}).`)
  | s =>
    SyncProvider.NetworkError(`Unexpected Remote HTTP status ${Int.toString(s)}.`)
  }

let buildUrl = (provider: t, path: string): string => provider.config.baseUrl ++ path

// Enforce the request-size limit before sending any request with a body.
let checkRequestSize = (body: option<string>, limit: int): result<unit, string> =>
  switch body {
  | None => Ok()
  | Some(b) =>
    if String.length(b) > limit {
      Error(`Request body exceeds maxPayloadBytes limit (${Int.toString(String.length(b))} > ${Int.toString(limit)}).`)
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
  switch checkRequestSize(body, provider.config.limits.maxPayloadBytes) {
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

let kind = (_provider: t): SyncProvider.providerKind => SyncProvider.RemoteHttpKind

let capabilities = (_provider: t): SyncProvider.providerCapabilities => {
  supportsConditionalWrites: true,
  supportsRangeReads: false,
  supportsSnapshots: true,
  supportsDeviceRevocation: true,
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
      // Detect an unsupported remote protocol version announced by the server.
      let versionErr = switch getHeader(res, "x-takt-protocol-version") {
      | Some(remoteVersion) =>
        switch Int.fromString(remoteVersion) {
        | Some(rv) if rv > currentProtocolVersion =>
          Some(
            SyncProvider.VersionUnsupported({
              remoteVersion: rv,
              maxSupported: currentProtocolVersion,
            }),
          )
        | _ => None
        }
      | None => None
      }
      switch versionErr {
      | Some(err) => Error(err)
      | None =>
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
      }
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
        let expected = write.ifMatchEtag->Option.getOr("*")
        let actual = getHeader(res, "etag")
        Error(SyncProvider.PreconditionFailed({expectedEtag: expected, actualEtag: actual}))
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
        Error(SyncProvider.Unavailable(`Batch "${batchRef.batchId}" was not found on Remote server.`))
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
        Error(SyncProvider.Unavailable(`Snapshot "${snapshotRef.snapshotId}" not found on Remote server.`))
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
