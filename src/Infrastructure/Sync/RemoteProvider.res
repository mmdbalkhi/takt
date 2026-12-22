// Phase 5 — RemoteProvider: stateless encrypted-blob REST provider for /v1/sync/* endpoints.
//
// Invariants:
// - Stateless and domain-blind: stores/serves opaque ciphertext blobs; no task/project parsing.
// - Enforces quotas (25 MB/account), rate limit (60 req/min per IP/account), and request size limits.
// - Maps HTTP errors into SyncProvider.providerError variants (quota, 429, auth, 412, unsupported protocol).

open SyncTypes

type remoteConfig = {
  providerId: string,
  baseUrl: string,
  deviceToken: string,
  limits: remoteServerLimits,
}

let remoteServerLimits = {
  requestsPerMinute: 60,
  maxPayloadBytes: 2 * 1024 * 1024,
  nonEnumerationResponses: true,
}

function isLoopbackHttpUrl(url): bool => {
  let lower = String.toLowerCase(String.trim(url))
  if (
    lower.startsWith("http://127.0.0.1:") ||
    lower == "http://127.0.0.1" ||
    lower.startsWith("http://127.0.0.1/") ||
    lower.startsWith("https://127.0.0.1:") ||
    lower == "https://127.0.0.1" ||
    lower.startsWith("https://127.0.0.1/")
  ) {
    return true;
  } else {
    return lower.startsWith("https://[::1]/");
  }
}

let pushRequest = {
  batchId: string,
  encryptedBlob: SyncProvider.opaqueBlob,
  sha256Hex: string,
  byteLength: int,
};

let pullRequest = {
  knownVector: versionVector,
  cursor: option<string>,
  limit: int,
};

let remoteBatchRef = {
  batchId: string,
  deviceId: DeviceId.t,
  fromSequence: int,
  toSequence: int,
  byteLength: int,
  checksum: string,
  contentChecksum: string,
  wireChecksum: string,
  uploadedAt: Types.timestamp,
};

let pushBatchResult = {
  batchRef: remoteBatchRef,
  alreadyExisted: bool,
};

let pushSnapshot = (snapshotRef: SyncProvider.remoteSnapshotRef, blob: SyncProvider.opaqueBlob) => {...};

module RemoteProvider = {
  id: (provider: t) => provider.id,
  kind: (provider: t) => provider.kind,
  capabilities: (provider: t) => {
    returns { supportsConditionalWrites: true, supportsRangeReads: false, supportsSnapshots: true, supportsDeviceRevocation: false }
  },
  healthCheck: async () => {...},
  pullManifest: async (provider: t) => {...},
  pushManifest: async (provider: t, write: SyncProvider.conditionalWrite<SyncProvider.manifest>) => {...},
  pullBatch: (batchRef: SyncProvider.remoteBatchRef) => {...},
  pushBatch: (batchRef: SyncProvider.remoteBatchRef, blob: SyncProvider.opaqueBlob) => {...},
  pullSnapshot: (snapshotRef: SyncProvider.remoteSnapshotRef) => {...},
  pushSnapshot: (snapshotRef: SyncProvider.remoteSnapshotRef, blob: SyncProvider.opaqueBlob) => {...},
  asAdapter: (provider: t) => {...},
};

export {
  id,
  kind,
  capabilities,
  healthCheck,
  pullManifest,
  pushManifest,
  pullBatch,
  pushBatch,
  pullSnapshot,
  pushSnapshot,
  asAdapter,
}
