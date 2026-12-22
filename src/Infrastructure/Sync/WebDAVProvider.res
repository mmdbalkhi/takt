// Phase 3 — WebDAVProvider over standard WebDAV (HTTPS + Basic Auth + ETag/If-Match).
//
// Security & reliability invariants:
// - Rejects plain HTTP outside loopback unless `allowInsecureHttpForTests` is explicitly true.
// - Never logs or embeds Basic Auth credentials inside error messages.
// - Manifest writes use If-Match / If-None-Match; servers lacking reliable ETag support
//   follow explicit `conditionalUpdateFallback` policy (never blind overwrite).
// - Operation batches under /takt/operations/<device-id>/<batchId>.enc are immutable and idempotent.

open SyncTypes

// --- WebDAV configuration & canonical /takt/ layout ---

module WebDAVLayout = {
  let rootPrefix = "/takt"
  let manifestFile = "manifest.enc"
  let operationsDirName = "operations"
  let snapshotsDirName = "snapshots"

  let normalizeRoot = (rootPath: string): string => {
    let trimmed = String.trim(rootPath)
    let base = String.length(trimmed) == 0 ? rootPrefix : trimmed
    let withLead = String.startsWith(base, "/") ? base : "/" ++ base
    String.endsWith(withLead, "/") && String.length(withLead) > 1
      ? String.slice(withLead, ~start=0, ~end=String.length(withLead) - 1)
      : withLead
  }

  let join = (root: string, child: string): string =>
    root == "/" ? "/" ++ child : root ++ "/" ++ child

  let manifestPath = (~rootPath: string=rootPrefix): string =>
    join(normalizeRoot(rootPath), manifestFile)

  let operationsDir = (~rootPath: string=rootPrefix): string =>
    join(normalizeRoot(rootPath), operationsDirName)

  let deviceOperationsDir = (~rootPath: string=rootPrefix, ~deviceId: DeviceId.t): string =>
    join(operationsDir(~rootPath), DeviceId.toString(deviceId))

  let batchPath = (
    ~rootPath: string=rootPrefix,
    ~deviceId: DeviceId.t,
    ~batchId: string,
  ): string => join(deviceOperationsDir(~rootPath, ~deviceId), `${batchId}.enc`)

  let snapshotsDir = (~rootPath: string=rootPrefix): string =>
    join(normalizeRoot(rootPath), snapshotsDirName)

  let snapshotPath = (~rootPath: string=rootPrefix, ~snapshotId: string): string =>
    join(snapshotsDir(~rootPath), `${snapshotId}.enc`)
}

// Explicit behavior when a WebDAV server omits ETag or rejects If-Match / If-None-Match.
// None of these blindly overwrite remote state.
type conditionalUpdateFallback =
  | AbortOnMissingEtag
  | VerifyThenWrite

type webdavConfig = {
  providerId: string,
  baseUrl: string,
  username: string,
  password: string,
  rootPath: string, // Defaults to "/takt"
  requireHttps: bool,
  allowInsecureHttpForTests: bool,
  conditionalUpdateFallback: conditionalUpdateFallback,
}

type httpMethod =
  | GET
  | PUT
  | HEAD
  | MKCOL
  | PROPFIND

let httpMethodToString = (m: httpMethod): string =>
  switch m {
  | GET => "GET"
  | PUT => "PUT"
  | HEAD => "HEAD"
  | MKCOL => "MKCOL"
  | PROPFIND => "PROPFIND"
  }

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

// UTF-8 safe base64 encoding for Basic Auth header.
let encodeBasicAuth: (string, string) => string = %raw(`function (username, password) {
  const raw = username + ':' + password;
  if (typeof TextEncoder !== 'undefined' && typeof btoa === 'function') {
    const bytes = new TextEncoder().encode(raw);
    let bin = '';
    for (let i = 0; i < bytes.length; i++) {
      bin += String.fromCharCode(bytes[i]);
    }
    return 'Basic ' + btoa(bin);
  }
  if (typeof Buffer !== 'undefined') {
    return 'Basic ' + Buffer.from(raw, 'utf8').toString('base64');
  }
  throw new Error('Base64 encoding unavailable in this environment.');
}`)

// Browser/Node fetch transport adapter (never throws; lowercases response headers).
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

let isLoopbackHttpUrl = (url: string): bool => {
  let lower = String.toLowerCase(String.trim(url))
  String.startsWith(lower, "http://127.0.0.1:") ||
  lower == "http://127.0.0.1" ||
  String.startsWith(lower, "http://127.0.0.1/") ||
  String.startsWith(lower, "http://localhost:") ||
  lower == "http://localhost" ||
  String.startsWith(lower, "http://localhost/") ||
  String.startsWith(lower, "http://[::1]:") ||
  lower == "http://[::1]" ||
  String.startsWith(lower, "http://[::1]/")
}

let stripTrailingSlash = (url: string): string => {
  let trimmed = String.trim(url)
  String.endsWith(trimmed, "/") && String.length(trimmed) > 1
    ? String.slice(trimmed, ~start=0, ~end=String.length(trimmed) - 1)
    : trimmed
}

let validateConfig = (cfg: webdavConfig): result<webdavConfig, string> => {
  let trimmedUrl = stripTrailingSlash(cfg.baseUrl)
  let lower = String.toLowerCase(trimmedUrl)
  if String.length(String.trim(cfg.providerId)) == 0 {
    Error("WebDAV providerId cannot be empty.")
  } else if String.length(trimmedUrl) == 0 {
    Error("WebDAV baseUrl cannot be empty.")
  } else if !String.startsWith(lower, "https://") && !String.startsWith(lower, "http://") {
    Error("WebDAV baseUrl must start with https:// (or http:// for loopback/test overrides).")
  } else if (
    String.startsWith(lower, "http://") &&
    cfg.requireHttps &&
    !cfg.allowInsecureHttpForTests &&
    !isLoopbackHttpUrl(trimmedUrl)
  ) {
    Error("WebDAV refuses insecure plain HTTP outside loopback. Use HTTPS.")
  } else {
    Ok({
      ...cfg,
      baseUrl: trimmedUrl,
      rootPath: WebDAVLayout.normalizeRoot(cfg.rootPath),
    })
  }
}

type t = {
  config: webdavConfig,
  transport: transport,
  authHeader: string,
  encryption: option<SyncProvider.encryptionConfig>,
}

let create = (
  ~config: webdavConfig,
  ~transport: transport=fetchTransport,
  ~encryption: option<SyncProvider.encryptionConfig>=None,
): result<t, string> =>
  validateConfig(config)->Result.map(clean => {
    config: clean,
    transport,
    authHeader: encodeBasicAuth(clean.username, clean.password),
    encryption,
  })

let makeHeaders = (provider: t, ~extra: array<(string, string)>=[]): dict<string> => {
  let h = Dict.make()
  Dict.set(h, "Authorization", provider.authHeader)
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
    SyncProvider.AuthError(`Server rejected credentials (HTTP ${Int.toString(status)}).`)
  } else if status == 507 {
    SyncProvider.QuotaExceeded("WebDAV storage quota exceeded (HTTP 507).")
  } else if status == 429 {
    let retryAfter = getHeader(res, "retry-after")->Option.flatMap(v => Int.fromString(v))
    SyncProvider.RateLimited({retryAfterSeconds: retryAfter})
  } else if status >= 500 {
    SyncProvider.Unavailable(`WebDAV server error (HTTP ${Int.toString(status)}).`)
  } else {
    SyncProvider.NetworkError(`Unexpected WebDAV HTTP status ${Int.toString(status)}.`)
  }

let buildUrl = (provider: t, path: string): string => provider.config.baseUrl ++ path

let send = async (
  provider: t,
  ~method: httpMethod,
  ~path: string,
  ~extraHeaders: array<(string, string)>=[],
  ~body: option<string>=None,
): result<httpResponse, SyncProvider.providerError> => {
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

// Ensures a WebDAV collection path exists (creating parent collections if 409).
let rec ensureCollection = async (provider: t, ~path: string): result<unit, SyncProvider.providerError> => {
  switch await send(provider, ~method=MKCOL, ~path) {
  | Error(e) => Error(e)
  | Ok(res) =>
    if res.status == 201 || res.status == 200 || res.status == 204 || res.status == 405 {
      Ok()
    } else if res.status == 409 {
      // Parent missing: create parent first, then retry this path once.
      let lastSlash = String.lastIndexOf(path, "/")
      if lastSlash <= 0 {
        Error(SyncProvider.Unavailable(`Failed to create WebDAV collection "${path}" (HTTP 409).`))
      } else {
        let parent = String.slice(path, ~start=0, ~end=lastSlash)
        switch await ensureCollection(provider, ~path=parent) {
        | Error(e) => Error(e)
        | Ok() =>
          switch await send(provider, ~method=MKCOL, ~path) {
          | Error(e) => Error(e)
          | Ok(retryRes) =>
            if (
              retryRes.status == 201 ||
              retryRes.status == 200 ||
              retryRes.status == 204 ||
              retryRes.status == 405
            ) {
              Ok()
            } else {
              Error(mapStatusError(retryRes.status, retryRes))
            }
          }
        }
      }
    } else {
      Error(mapStatusError(res.status, res))
    }
  }
}

let ensureLayout = async (provider: t, ~deviceId: option<DeviceId.t>=None): result<
  unit,
  SyncProvider.providerError,
> => {
  let root = provider.config.rootPath
  switch await ensureCollection(provider, ~path=WebDAVLayout.operationsDir(~rootPath=root)) {
  | Error(e) => Error(e)
  | Ok() =>
    switch await ensureCollection(provider, ~path=WebDAVLayout.snapshotsDir(~rootPath=root)) {
    | Error(e) => Error(e)
    | Ok() =>
      switch deviceId {
      | None => Ok()
      | Some(devId) =>
        await ensureCollection(
          provider,
          ~path=WebDAVLayout.deviceOperationsDir(~rootPath=root, ~deviceId=devId),
        )
      }
    }
  }
}

let id = (provider: t): string => provider.config.providerId
let kind = (_provider: t): SyncProvider.providerKind => SyncProvider.WebDAVKind
let capabilities = (_provider: t): SyncProvider.providerCapabilities => {
  supportsConditionalWrites: true,
  supportsRangeReads: false,
  supportsSnapshots: true,
  supportsDeviceRevocation: false,
}

let healthCheck = async (provider: t): result<unit, SyncProvider.providerError> =>
  switch await send(
    provider,
    ~method=PROPFIND,
    ~path=provider.config.rootPath,
    ~extraHeaders=[("Depth", "0")],
  ) {
  | Error(e) => Error(e)
  | Ok(res) =>
    if (res.status >= 200 && res.status < 300) || res.status == 404 {
      Ok()
    } else {
      Error(mapStatusError(res.status, res))
    }
  }

let pullManifest = async (provider: t): result<option<SyncProvider.manifestEnvelope>, SyncProvider.providerError> => {
  let path = WebDAVLayout.manifestPath(~rootPath=provider.config.rootPath)
  switch await send(provider, ~method=GET, ~path) {
  | Error(e) => Error(e)
  | Ok(res) =>
    if res.status == 404 {
      Ok(None)
    } else if res.status >= 200 && res.status < 300 {
      let decoded = switch provider.encryption {
      | Some(enc) => await SyncProvider.decodeEncryptedManifest(~dek=enc.dek, ~raw=res.body)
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
}

// Explicit fallback when a WebDAV server omits ETag or rejects conditional headers.
// NEVER blindly overwrites remote state.
let pushManifestWithVerifyFallback = async (
  provider: t,
  ~path: string,
  ~encodedBody: string,
  ~write: SyncProvider.conditionalWrite<SyncProvider.manifest>,
): result<SyncProvider.manifestEnvelope, SyncProvider.providerError> =>
  switch provider.config.conditionalUpdateFallback {
  | AbortOnMissingEtag =>
    Error(
      SyncProvider.PreconditionFailed({
        expectedEtag: write.ifMatchEtag->Option.getOr("*"),
        actualEtag: None,
      }),
    )
  | VerifyThenWrite =>
    switch await pullManifest(provider) {
    | Error(e) => Error(e)
    | Ok(remoteOpt) =>
      let remoteChanged = switch (write.expectedRevision, remoteOpt) {
      | (None, None) => false
      | (None, Some(_)) => true
      | (Some(_), None) => true
      | (Some(expRev), Some(env)) => env.manifest.revision != expRev
      }
      if remoteChanged {
        let actualEtag = remoteOpt->Option.flatMap(env => env.etag)
        Error(
          SyncProvider.PreconditionFailed({
            expectedEtag: write.ifMatchEtag->Option.getOr(
              `rev:${write.expectedRevision->Option.mapOr("none", rev => Int.toString(rev))}`,
            ),
            actualEtag,
          }),
        )
      } else {
        switch await send(
          provider,
          ~method=PUT,
          ~path,
          ~extraHeaders=[("Content-Type", "application/json")],
          ~body=Some(encodedBody),
        ) {
        | Error(e) => Error(e)
        | Ok(putRes) =>
          if putRes.status >= 200 && putRes.status < 300 {
            let nextEtag = switch getHeader(putRes, "etag") {
            | Some(e) => Some(e)
            | None => None
            }
            Ok({manifest: write.payload, etag: nextEtag})
          } else {
            Error(mapStatusError(putRes.status, putRes))
          }
        }
      }
    }
  }

let pushManifest = async (
  provider: t,
  write: SyncProvider.conditionalWrite<SyncProvider.manifest>,
): result<SyncProvider.manifestEnvelope, SyncProvider.providerError> => {
  switch await ensureLayout(provider) {
  | Error(e) => Error(e)
  | Ok() =>
    let path = WebDAVLayout.manifestPath(~rootPath=provider.config.rootPath)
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
      switch write.ifMatchEtag {
      | Some(expectedEtag) =>
        switch await send(
          provider,
          ~method=PUT,
          ~path,
          ~extraHeaders=[("Content-Type", "application/json"), ("If-Match", expectedEtag)],
          ~body=Some(encodedBody),
        ) {
        | Error(e) => Error(e)
        | Ok(res) =>
          if res.status >= 200 && res.status < 300 {
            Ok({manifest: write.payload, etag: getHeader(res, "etag")})
          } else if res.status == 412 {
            let actual = getHeader(res, "etag")
            Error(SyncProvider.PreconditionFailed({expectedEtag, actualEtag: actual}))
          } else if res.status == 400 || res.status == 501 {
            // Server explicitly rejected If-Match conditional header: apply configured fallback.
            await pushManifestWithVerifyFallback(provider, ~path, ~encodedBody, ~write)
          } else {
            Error(mapStatusError(res.status, res))
          }
        }
      | None =>
        // No ETag provided: either initial manifest creation OR server lacked ETag on pull.
        switch write.expectedRevision {
        | Some(_) =>
          // Remote manifest existed without an ETag -> apply explicit fallback policy.
          await pushManifestWithVerifyFallback(provider, ~path, ~encodedBody, ~write)
        | None =>
          // Initial creation: guard with If-None-Match: * so concurrent first writers never clobber.
          switch await send(
            provider,
            ~method=PUT,
            ~path,
            ~extraHeaders=[("Content-Type", "application/json"), ("If-None-Match", "*")],
            ~body=Some(encodedBody),
          ) {
          | Error(e) => Error(e)
          | Ok(res) =>
            if res.status >= 200 && res.status < 300 {
              Ok({manifest: write.payload, etag: getHeader(res, "etag")})
            } else if res.status == 412 {
              Error(SyncProvider.PreconditionFailed({expectedEtag: "*", actualEtag: getHeader(res, "etag")}))
            } else if res.status == 400 || res.status == 501 {
              await pushManifestWithVerifyFallback(provider, ~path, ~encodedBody, ~write)
            } else {
              Error(mapStatusError(res.status, res))
            }
          }
        }
      }
    }
  }
}

let pullBatch = async (provider: t, ~batchRef: SyncProvider.remoteBatchRef): result<
  SyncProvider.opaqueBlob,
  SyncProvider.providerError,
> =>
  if !SyncProvider.isSafePathSegment(batchRef.batchId) {
    Error(SyncProvider.CorruptPayload(`Invalid batchId "${batchRef.batchId}".`))
  } else {
    let path = WebDAVLayout.batchPath(
      ~rootPath=provider.config.rootPath,
      ~deviceId=batchRef.deviceId,
      ~batchId=batchRef.batchId,
    )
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
        Error(SyncProvider.Unavailable(`Batch "${batchRef.batchId}" was not found on WebDAV server.`))
      } else {
        Error(mapStatusError(res.status, res))
      }
    }
  }

// Existing immutable batch path. Plaintext batches are deterministic so a checksum
// mismatch means corruption/divergence. Encrypted batches can differ in wire bytes
// for the same logical content (fresh nonce); accept the stored bytes and return a
// ref carrying the stored wire checksum so later pulls verify the real bytes.
let handleExistingBatch = async (
  provider: t,
  ~batchRef: SyncProvider.remoteBatchRef,
  ~path: string,
): result<SyncProvider.pushBatchResult, SyncProvider.providerError> =>
  switch await send(provider, ~method=GET, ~path) {
  | Error(e) => Error(e)
  | Ok(res) =>
    if res.status >= 200 && res.status < 300 {
      let actualChecksum = SyncCodecs.computeChecksum(res.body)
      if actualChecksum == batchRef.wireChecksum {
        Ok({batchRef, alreadyExisted: true})
      } else if batchRef.contentChecksum == batchRef.wireChecksum {
        Error(
          SyncProvider.CorruptPayload(
            `Batch "${batchRef.batchId}" wire checksum mismatch (expected ${batchRef.wireChecksum}, got ${actualChecksum}).`,
          ),
        )
      } else {
        Ok({
          batchRef: {
            ...batchRef,
            byteLength: String.length(res.body),
            checksum: actualChecksum,
            wireChecksum: actualChecksum,
          },
          alreadyExisted: true,
        })
      }
    } else if res.status == 404 {
      Error(
        SyncProvider.Unavailable(
          `Batch "${batchRef.batchId}" disappeared while verifying existing upload.`,
        ),
      )
    } else {
      Error(mapStatusError(res.status, res))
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
    switch await ensureLayout(provider, ~deviceId=Some(batchRef.deviceId)) {
    | Error(e) => Error(e)
    | Ok() =>
      let path = WebDAVLayout.batchPath(
        ~rootPath=provider.config.rootPath,
        ~deviceId=batchRef.deviceId,
        ~batchId=batchRef.batchId,
      )
      // Check if immutable batch already exists before uploading.
      switch await send(provider, ~method=HEAD, ~path) {
      | Error(e) => Error(e)
      | Ok(headRes) if headRes.status >= 200 && headRes.status < 300 =>
        // Immutable batch already stored: verify existing wire bytes and logical identity.
        await handleExistingBatch(provider, ~batchRef, ~path)
      | Ok(headRes) if headRes.status == 404 =>
        switch await send(
          provider,
          ~method=PUT,
          ~path,
          ~extraHeaders=[("Content-Type", "application/octet-stream"), ("If-None-Match", "*")],
          ~body=Some(blob),
        ) {
        | Error(e) => Error(e)
        | Ok(putRes) =>
          if putRes.status >= 200 && putRes.status < 300 {
            Ok({batchRef, alreadyExisted: false})
          } else if putRes.status == 412 {
            // Concurrent immutable upload won the race: verify existing bytes/identity.
            await handleExistingBatch(provider, ~batchRef, ~path)
          } else if putRes.status == 400 || putRes.status == 501 {
            // Immutable batches cannot be safely written without a precondition.
            Error(
              SyncProvider.ConditionalWriteUnsupported(
                `WebDAV server rejected conditional batch upload (HTTP ${Int.toString(putRes.status)}).`,
              ),
            )
          } else {
            Error(mapStatusError(putRes.status, putRes))
          }
        }
      | Ok(headRes) => Error(mapStatusError(headRes.status, headRes))
      }
    }
  }

let pullSnapshot = async (provider: t, ~snapshotRef: SyncProvider.remoteSnapshotRef): result<
  SyncProvider.opaqueBlob,
  SyncProvider.providerError,
> =>
  if !SyncProvider.isSafePathSegment(snapshotRef.snapshotId) {
    Error(SyncProvider.CorruptPayload(`Invalid snapshotId "${snapshotRef.snapshotId}".`))
  } else {
    let path = WebDAVLayout.snapshotPath(
      ~rootPath=provider.config.rootPath,
      ~snapshotId=snapshotRef.snapshotId,
    )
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
        Error(SyncProvider.Unavailable(`Snapshot "${snapshotRef.snapshotId}" not found on WebDAV server.`))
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
    switch await ensureLayout(provider) {
    | Error(e) => Error(e)
    | Ok() =>
      let path = WebDAVLayout.snapshotPath(
        ~rootPath=provider.config.rootPath,
        ~snapshotId=snapshotRef.snapshotId,
      )
      switch await send(
        provider,
        ~method=PUT,
        ~path,
        ~extraHeaders=[("Content-Type", "application/octet-stream"), ("If-None-Match", "*")],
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
        } else if res.status == 400 || res.status == 501 {
          Error(
            SyncProvider.ConditionalWriteUnsupported(
              `WebDAV server rejected conditional snapshot upload (HTTP ${Int.toString(res.status)}).`,
            ),
          )
        } else {
          Error(mapStatusError(res.status, res))
        }
      }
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
