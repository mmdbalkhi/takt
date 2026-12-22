// Phase 5 Skeleton — LocalhostProvider & Stateless RemoteProvider Contracts.
//
// Invariants:
// - LocalhostProvider binds strictly to loopback (127.0.0.1 / [::1]) with explicit origin checks,
//   scoped bearer tokens, and Private Network Access (PNA) / CORS awareness.
// - RemoteProvider is strictly stateless and domain-blind: stores/serves encrypted opaque blobs,
//   enforces quotas & rate limiting, and prevents account/device enumeration.

open SyncTypes

// --- Localhost companion service contract ---

type localhostConfig = {
  providerId: string,
  baseUrl: string, // Must target 127.0.0.1 or [::1] only
  allowedOrigins: array<string>,
  scopedToken: string,
  enablePnaHeader: bool, // Access-Control-Allow-Private-Network: true
  maxRequestBytes: int, // Reject requests whose body exceeds this limit
}

let isLoopbackHost = (url: string): bool => {
  let lower = String.toLowerCase(String.trim(url))
  String.startsWith(lower, "http://127.0.0.1:") ||
  lower == "http://127.0.0.1" ||
  String.startsWith(lower, "http://127.0.0.1/") ||
  String.startsWith(lower, "https://127.0.0.1:") ||
  lower == "https://127.0.0.1" ||
  String.startsWith(lower, "https://127.0.0.1/") ||
  String.startsWith(lower, "http://[::1]:") ||
  lower == "http://[::1]" ||
  String.startsWith(lower, "http://[::1]/") ||
  String.startsWith(lower, "https://[::1]:") ||
  lower == "https://[::1]" ||
  String.startsWith(lower, "https://[::1]/")
}

let validateLocalhostConfig = (cfg: localhostConfig): result<localhostConfig, string> =>
  if !isLoopbackHost(cfg.baseUrl) {
    Error(`LocalhostProvider baseUrl must be loopback (127.0.0.1 or [::1]), got "${cfg.baseUrl}".`)
  } else if String.length(String.trim(cfg.scopedToken)) == 0 {
    Error("LocalhostProvider requires a non-empty scoped token.")
  } else if Array.length(cfg.allowedOrigins) == 0 {
    Error("LocalhostProvider requires at least one explicitly allowed origin.")
  } else if cfg.allowedOrigins->Array.some(o => String.trim(o) == "*" || String.length(String.trim(o)) == 0) {
    Error("LocalhostProvider allowedOrigins must not contain '*' or empty entries.")
  } else {
    Ok(cfg)
  }

// --- Stateless encrypted-blob RemoteProvider REST contract ---

module RemoteEndpoints = {
  let push = "/v1/sync/push" // POST: upload immutable encrypted batch
  let pull = "/v1/sync/pull" // POST/GET: fetch encrypted batch refs/blobs since cursor/vector
  let manifest = "/v1/sync/manifest" // GET / PUT (with If-Match ETag)
  let deleteDevice = "/v1/sync/device" // DELETE: revoke authenticated device token/state
}

type remoteQuotaInfo = {
  usedBytes: float,
  limitBytes: float,
  maxBatchBytes: int,
}

type pushRequest = {
  batchId: string,
  encryptedBlob: SyncProvider.opaqueBlob,
  sha256Hex: string,
  byteLength: int,
}

type pushResponse = {
  accepted: bool,
  alreadyExisted: bool,
  quota: option<remoteQuotaInfo>,
}

type pullRequest = {
  knownVector: versionVector,
  cursor: option<string>,
  limit: int,
}

type pullResponse = {
  batches: array<(SyncProvider.remoteBatchRef, SyncProvider.opaqueBlob)>,
  nextCursor: option<string>,
  manifestEtag: option<SyncProvider.etag>,
}

type remoteServerLimits = {
  requestsPerMinute: int,
  maxPayloadBytes: int,
  nonEnumerationResponses: bool, // Always return uniform 401/404 without leaking account existence
}

type remoteConfig = {
  providerId: string,
  baseUrl: string,
  deviceToken: string,
  limits: remoteServerLimits,
}
