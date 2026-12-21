// Phase 3 — Transport-Agnostic SyncProvider Contract, Manifest Codecs & Batch Format.
//
// Invariants:
// - Sync orchestration depends ONLY on this module — never on WebDAV, HTTP, or localhost specifics.
// - Servers only ever store opaque/encrypted blobs (no domain logic server-side).
// - Multiple providers maintain independent ProviderSyncState and fault isolation.
// - Network/auth/quota/version/precondition errors never wipe or mutate local data.

open SyncTypes

type providerKind =
  | WebDAVKind
  | LocalhostKind
  | RemoteHttpKind
  | CustomKind(string)

type providerCapabilities = {
  supportsConditionalWrites: bool, // e.g., HTTP ETag / If-Match
  supportsRangeReads: bool,
  supportsSnapshots: bool,
  supportsDeviceRevocation: bool,
}

type providerError =
  | NetworkError(string)
  | AuthError(string)
  | QuotaExceeded(string)
  | PreconditionFailed({expectedEtag: string, actualEtag: option<string>})
  | VersionUnsupported({remoteVersion: int, maxSupported: int})
  | CorruptPayload(string)
  | RateLimited({retryAfterSeconds: option<int>})
  | Unavailable(string)
  | ConditionalWriteUnsupported(string)

let providerErrorToMessage = (err: providerError): string =>
  switch err {
  | NetworkError(msg) => `Network error: ${msg}`
  | AuthError(msg) => `Authentication failed: ${msg}`
  | QuotaExceeded(msg) => `Storage quota exceeded: ${msg}`
  | PreconditionFailed({expectedEtag, actualEtag}) =>
    let actual = actualEtag->Option.getOr("missing")
    `Remote manifest changed (expected ETag "${expectedEtag}", got "${actual}").`
  | VersionUnsupported({remoteVersion, maxSupported}) =>
    `Unsupported remote protocol version ${Int.toString(remoteVersion)} (max supported ${Int.toString(maxSupported)}).`
  | CorruptPayload(msg) => `Corrupt remote payload: ${msg}`
  | RateLimited({retryAfterSeconds}) =>
    switch retryAfterSeconds {
    | Some(s) => `Rate limited. Retry after ${Int.toString(s)} seconds.`
    | None => "Rate limited by remote provider."
    }
  | Unavailable(msg) => `Provider unavailable: ${msg}`
  | ConditionalWriteUnsupported(msg) => `Conditional writes unsupported: ${msg}`
  }

let isRetryableError = (err: providerError): bool =>
  switch err {
  | NetworkError(_) | PreconditionFailed(_) | RateLimited(_) | Unavailable(_) => true
  | AuthError(_) | QuotaExceeded(_) | VersionUnsupported(_) | CorruptPayload(_)
  | ConditionalWriteUnsupported(_) =>
    false
  }

// Manifest IDs are used as single URL path segments. Reject traversal/separators
// at the decode boundary so a hostile manifest cannot redirect WebDAV requests.
let isSafePathSegment = (segment: string): bool => {
  let len = String.length(segment)
  len > 0 &&
  segment != "." &&
  segment != ".." &&
  !String.includes(segment, "/") &&
  !String.includes(segment, "\\")
}

type etag = string

type remoteBatchRef = {
  batchId: string,
  deviceId: DeviceId.t,
  fromSequence: int,
  toSequence: int,
  byteLength: int,
  checksum: string,
  uploadedAt: Types.timestamp,
}

type remoteSnapshotRef = {
  snapshotId: string,
  coveredVector: versionVector,
  schemaVersion: syncSchemaVersion,
  byteLength: int,
  checksum: string,
  createdAt: Types.timestamp,
}

type manifest = {
  protocolVersion: protocolVersion,
  schemaVersion: syncSchemaVersion,
  revision: int,
  updatedAt: Types.timestamp,
  observedVector: versionVector,
  batches: array<remoteBatchRef>,
  latestSnapshot: option<remoteSnapshotRef>,
  encryptionKeyId: option<string>,
}

type manifestEnvelope = {
  manifest: manifest,
  etag: option<etag>,
}

// Opaque payload bytes/string (encrypted JSON envelope in Phase 4).
type opaqueBlob = string

type conditionalWrite<'a> = {
  payload: 'a,
  expectedRevision: option<int>, // Used for #VerifyThenWrite fallback when ETag is absent
  ifMatchEtag: option<etag>,
}

type pushBatchResult = {
  batchRef: remoteBatchRef,
  alreadyExisted: bool, // Idempotent upload signal
}

// Transport-agnostic provider module signature.
module type S = {
  type t
  let id: t => string
  let kind: t => providerKind
  let capabilities: t => providerCapabilities
  let healthCheck: t => promise<result<unit, providerError>>
  let pullManifest: t => promise<result<option<manifestEnvelope>, providerError>>
  let pushManifest: (
    t,
    conditionalWrite<manifest>,
  ) => promise<result<manifestEnvelope, providerError>>
  let pullBatch: (t, ~batchRef: remoteBatchRef) => promise<result<opaqueBlob, providerError>>
  let pushBatch: (
    t,
    ~batchRef: remoteBatchRef,
    ~blob: opaqueBlob,
  ) => promise<result<pushBatchResult, providerError>>
  let pullSnapshot: (t, ~snapshotRef: remoteSnapshotRef) => promise<result<opaqueBlob, providerError>>
  let pushSnapshot: (
    t,
    ~snapshotRef: remoteSnapshotRef,
    ~blob: opaqueBlob,
  ) => promise<result<unit, providerError>>
}

// First-class adapter record so registries can hold heterogeneous providers cleanly.
type adapter = {
  id: string,
  kind: providerKind,
  capabilities: providerCapabilities,
  healthCheck: unit => promise<result<unit, providerError>>,
  pullManifest: unit => promise<result<option<manifestEnvelope>, providerError>>,
  pushManifest: conditionalWrite<manifest> => promise<result<manifestEnvelope, providerError>>,
  pullBatch: remoteBatchRef => promise<result<opaqueBlob, providerError>>,
  pushBatch: (remoteBatchRef, opaqueBlob) => promise<result<pushBatchResult, providerError>>,
  pullSnapshot: remoteSnapshotRef => promise<result<opaqueBlob, providerError>>,
  pushSnapshot: (remoteSnapshotRef, opaqueBlob) => promise<result<unit, providerError>>,
}

// --- Manifest & immutable operation-batch codecs ---

let encodeBatchRef = (b: remoteBatchRef): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("batchId", JSON.Encode.string(b.batchId)),
      ("deviceId", JSON.Encode.string(DeviceId.toString(b.deviceId))),
      ("fromSequence", JSON.Encode.float(Int.toFloat(b.fromSequence))),
      ("toSequence", JSON.Encode.float(Int.toFloat(b.toSequence))),
      ("byteLength", JSON.Encode.float(Int.toFloat(b.byteLength))),
      ("checksum", JSON.Encode.string(b.checksum)),
      ("uploadedAt", JSON.Encode.float(b.uploadedAt)),
    ]),
  )

let decodeBatchRef = (json: JSON.t): result<remoteBatchRef, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("remoteBatchRef must be an object.")
  | Some(obj) =>
    switch (
      Codecs.getString(obj, "batchId"),
      Codecs.getString(obj, "deviceId")->Result.flatMap(DeviceId.fromString),
      Codecs.getInt(obj, "fromSequence"),
      Codecs.getInt(obj, "toSequence"),
      Codecs.getInt(obj, "byteLength"),
      Codecs.getString(obj, "checksum"),
      Codecs.getFloat(obj, "uploadedAt"),
    ) {
    | (
        Ok(batchId),
        Ok(deviceId),
        Ok(fromSequence),
        Ok(toSequence),
        Ok(byteLength),
        Ok(checksum),
        Ok(uploadedAt),
      ) =>
      if !isSafePathSegment(batchId) {
        Error(`Invalid batchId "${batchId}": must be a single safe path segment.`)
      } else if fromSequence < 1 || toSequence < fromSequence || byteLength < 0 {
        Error(`Invalid batch sequence range ${Int.toString(fromSequence)}..${Int.toString(toSequence)}.`)
      } else {
        Ok({batchId, deviceId, fromSequence, toSequence, byteLength, checksum, uploadedAt})
      }
    | (Error(e), _, _, _, _, _, _)
    | (_, Error(e), _, _, _, _, _)
    | (_, _, Error(e), _, _, _, _)
    | (_, _, _, Error(e), _, _, _)
    | (_, _, _, _, Error(e), _, _)
    | (_, _, _, _, _, Error(e), _)
    | (_, _, _, _, _, _, Error(e)) =>
      Error(e)
    }
  }

let encodeSnapshotRef = (s: remoteSnapshotRef): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("snapshotId", JSON.Encode.string(s.snapshotId)),
      ("coveredVector", SyncCodecs.encodeVersionVector(s.coveredVector)),
      ("schemaVersion", JSON.Encode.float(Int.toFloat(s.schemaVersion))),
      ("byteLength", JSON.Encode.float(Int.toFloat(s.byteLength))),
      ("checksum", JSON.Encode.string(s.checksum)),
      ("createdAt", JSON.Encode.float(s.createdAt)),
    ]),
  )

let decodeSnapshotRef = (json: JSON.t): result<remoteSnapshotRef, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("remoteSnapshotRef must be an object.")
  | Some(obj) =>
    switch (
      Codecs.getString(obj, "snapshotId"),
      Dict.get(obj, "coveredVector")->Option.mapOr(
        Error("Missing \"coveredVector\"."),
        SyncCodecs.decodeVersionVector,
      ),
      Codecs.getInt(obj, "schemaVersion"),
      Codecs.getInt(obj, "byteLength"),
      Codecs.getString(obj, "checksum"),
      Codecs.getFloat(obj, "createdAt"),
    ) {
    | (
        Ok(snapshotId),
        Ok(coveredVector),
        Ok(schemaVersion),
        Ok(byteLength),
        Ok(checksum),
        Ok(createdAt),
      ) =>
      if !isSafePathSegment(snapshotId) {
        Error(`Invalid snapshotId "${snapshotId}": must be a single safe path segment.`)
      } else if byteLength < 0 {
        Error("Snapshot byteLength cannot be negative.")
      } else {
        Ok({snapshotId, coveredVector, schemaVersion, byteLength, checksum, createdAt})
      }
    | (Error(e), _, _, _, _, _)
    | (_, Error(e), _, _, _, _)
    | (_, _, Error(e), _, _, _)
    | (_, _, _, Error(e), _, _)
    | (_, _, _, _, Error(e), _)
    | (_, _, _, _, _, Error(e)) =>
      Error(e)
    }
  }

let encodeManifest = (m: manifest): string => {
  let obj = Dict.fromArray([
    ("protocolVersion", JSON.Encode.float(Int.toFloat(m.protocolVersion))),
    ("schemaVersion", JSON.Encode.float(Int.toFloat(m.schemaVersion))),
    ("revision", JSON.Encode.float(Int.toFloat(m.revision))),
    ("updatedAt", JSON.Encode.float(m.updatedAt)),
    ("observedVector", SyncCodecs.encodeVersionVector(m.observedVector)),
    ("batches", JSON.Encode.array(m.batches->Array.map(encodeBatchRef))),
    (
      "latestSnapshot",
      switch m.latestSnapshot {
      | None => JSON.Encode.null
      | Some(s) => encodeSnapshotRef(s)
      },
    ),
    ("encryptionKeyId", Codecs.optStrToJson(m.encryptionKeyId)),
  ])
  JSON.stringify(JSON.Encode.object(obj))
}

let decodeManifest = (raw: string): result<manifest, providerError> => {
  let parsed = try {
    Ok(JSON.parseOrThrow(raw))
  } catch {
  | JsExn(_) => Error(CorruptPayload("Manifest is not valid JSON."))
  }
  switch parsed {
  | Error(e) => Error(e)
  | Ok(json) =>
    switch JSON.Decode.object(json) {
    | None => Error(CorruptPayload("Manifest root must be a JSON object."))
    | Some(obj) =>
      switch (
        Codecs.getInt(obj, "protocolVersion"),
        Codecs.getInt(obj, "schemaVersion"),
        Codecs.getInt(obj, "revision"),
        Codecs.getFloat(obj, "updatedAt"),
        Dict.get(obj, "observedVector")->Option.mapOr(
          Error("Missing \"observedVector\"."),
          SyncCodecs.decodeVersionVector,
        ),
        Dict.get(obj, "batches")->Option.mapOr(
          Error("Missing \"batches\"."),
          v => Codecs.decodeArrayWith(v, decodeBatchRef, "batches"),
        ),
        Codecs.getOptString(obj, "encryptionKeyId"),
      ) {
      | (
          Ok(protocolVersion),
          Ok(schemaVersion),
          Ok(revision),
          Ok(updatedAt),
          Ok(observedVector),
          Ok(batches),
          Ok(encryptionKeyId),
        ) =>
        if protocolVersion > currentProtocolVersion {
          Error(
            VersionUnsupported({
              remoteVersion: protocolVersion,
              maxSupported: currentProtocolVersion,
            }),
          )
        } else {
          let snapRes = switch Dict.get(obj, "latestSnapshot") {
          | None => Ok(None)
          | Some(v) =>
            switch JSON.Decode.null(v) {
            | Some(_) => Ok(None)
            | None => decodeSnapshotRef(v)->Result.map(s => Some(s))
            }
          }
          switch snapRes {
          | Error(msg) => Error(CorruptPayload(msg))
          | Ok(latestSnapshot) =>
            Ok({
              protocolVersion,
              schemaVersion,
              revision,
              updatedAt,
              observedVector,
              batches,
              latestSnapshot,
              encryptionKeyId,
            })
          }
        }
      | (Error(e), _, _, _, _, _, _)
      | (_, Error(e), _, _, _, _, _)
      | (_, _, Error(e), _, _, _, _)
      | (_, _, _, Error(e), _, _, _)
      | (_, _, _, _, Error(e), _, _)
      | (_, _, _, _, _, Error(e), _)
      | (_, _, _, _, _, _, Error(e)) =>
        Error(CorruptPayload(e))
      }
    }
  }
}

let makeBatchId = (
  ~deviceId: DeviceId.t,
  ~fromSequence: int,
  ~toSequence: int,
  ~checksum: string,
): string => {
  let hashTail = String.replace(checksum, "fnv1a64:", "")->String.slice(~start=0, ~end=8)
  `${DeviceId.toString(deviceId)}-${Int.toString(fromSequence)}-${Int.toString(toSequence)}-${hashTail}`
}

// Encodes multiple immutable journal operations into ONE batch blob (never one-file-per-op).
let encodeOperationBatch = (
  ~deviceId: DeviceId.t,
  ~ops: array<journalOperation>,
  ~now: Types.timestamp,
): result<(remoteBatchRef, opaqueBlob), string> =>
  if Array.length(ops) == 0 {
    Error("Cannot encode an empty operation batch.")
  } else {
    let sorted = Array.copy(ops)
    sorted->Array.sort((a, b) => Int.compare(a.sequence, b.sequence))
    let allSameDevice = sorted->Array.every(op => DeviceId.equals(op.deviceId, deviceId))
    let strictlyIncreasing = ref(true)
    for i in 1 to Array.length(sorted) - 1 {
      let prev = sorted->Array.getUnsafe(i - 1)
      let curr = sorted->Array.getUnsafe(i)
      if curr.sequence <= prev.sequence {
        strictlyIncreasing := false
      }
    }
    if !allSameDevice {
      Error(`Operation batch must contain only operations from device ${DeviceId.toString(deviceId)}.`)
    } else if !strictlyIncreasing.contents {
      Error("Operation batch sequences must be strictly increasing without duplicates.")
    } else {
      let fromSequence = (sorted->Array.getUnsafe(0)).sequence
      let toSequence = (sorted->Array.getUnsafe(Array.length(sorted) - 1)).sequence
      let envelope = Dict.fromArray([
        ("format", JSON.Encode.string("takt-op-batch-v1")),
        ("protocolVersion", JSON.Encode.float(Int.toFloat(currentProtocolVersion))),
        ("schemaVersion", JSON.Encode.float(Int.toFloat(currentSyncSchemaVersion))),
        ("deviceId", JSON.Encode.string(DeviceId.toString(deviceId))),
        ("fromSequence", JSON.Encode.float(Int.toFloat(fromSequence))),
        ("toSequence", JSON.Encode.float(Int.toFloat(toSequence))),
        ("operations", JSON.Encode.array(sorted->Array.map(SyncCodecs.encodeJournalOperation))),
      ])
      let blob = JSON.stringify(JSON.Encode.object(envelope))
      let checksum = SyncCodecs.computeChecksum(blob)
      let batchId = makeBatchId(~deviceId, ~fromSequence, ~toSequence, ~checksum)
      Ok((
        {
          batchId,
          deviceId,
          fromSequence,
          toSequence,
          byteLength: String.length(blob),
          checksum,
          uploadedAt: now,
        },
        blob,
      ))
    }
  }

// Returns raw operation JSON items so SyncEngine.ingestRawJsonBatch can quarantine
// any malformed entry without discarding valid siblings in the same batch.
let decodeOperationBatchRaw = (raw: opaqueBlob): result<array<JSON.t>, providerError> => {
  let parsed = try {
    Ok(JSON.parseOrThrow(raw))
  } catch {
  | JsExn(_) => Error(CorruptPayload("Operation batch is not valid JSON."))
  }
  switch parsed {
  | Error(e) => Error(e)
  | Ok(json) =>
    switch JSON.Decode.object(json) {
    | None => Error(CorruptPayload("Operation batch root must be an object."))
    | Some(obj) =>
      switch Dict.get(obj, "operations")->Option.flatMap(JSON.Decode.array) {
      | None => Error(CorruptPayload("Operation batch missing \"operations\" array."))
      | Some(items) => Ok(items)
      }
    }
  }
}

