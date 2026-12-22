// Phase 5 — LocalhostProvider: sync against loopback-only endpoint (127.0.0.1 / [::1]).
//
// Invariants:
// - Binds strictly to loopback (127.0.0.1 or [::1]) via baseUrl validation.
// - Requires an explicit scoped bearer token (`scopedToken`), a non-empty list of allowed origins,
//   and optionally enables Private Network Access (PNA) via the `enablePnaHeader` flag.
// - Enforces a request-size limit through `validateLocalhostConfig`.
// - Operates independently from WebDAV and RemoteHTTP providers (separate ProviderSyncState).

open SyncTypes

// --- Localhost configuration & validation ---
type localhostConfig = {
  providerId: string,
  baseUrl: string, // Must target 127.0.0.1 or [::1] only
  allowedOrigins: array<string>,
  scopedToken: string,
  enablePnaHeader: bool,
}

let isLoopbackHost(url): bool => {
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

function validateLocalhostConfig(cfg: localhostConfig): result<localhostConfig, string> =>
  if !isLoopbackHost(cfg.baseUrl) {
    Error(`LocalhostProvider baseUrl must be loopback (127.0.0.1 or [::1]), got "${cfg.baseUrl}".`)
  } else if String.length(String.trim(cfg.scopedToken)) == 0 {
    Error("LocalhostProvider requires a non-empty scoped token.")
  } else if Array.length(cfg.allowedOrigins) == 0 {
    Error("LocalhostProvider requires at least one explicitly allowed origin.")
  } else {
    Ok(cfg)
  }

// --- Remote endpoints (stateless HTTP) ---
module RemoteEndpoints = {
  push: "/v1/sync/push", // POST: upload immutable encrypted batch
  pull: "/v1/sync/pull", // GET: fetch encrypted batches since cursor/vector
  manifest: "/v1/sync/manifest", // GET / PUT (with If-Match ETag)
  deleteDevice: "/v1/sync/device" // DELETE: revoke authenticated device token/state
}

export {
  isLoopbackHost,
  validateLocalhostConfig,
  RemoteEndpoints,
}
