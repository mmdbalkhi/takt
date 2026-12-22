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
  checksum: string, // Legacy alias kept for wire integrity (`wireChecksum`).
  contentChecksum: string, // Deterministic checksum of logical/plaintext batch JSON.
  wireChecksum: string, // Checksum of the exact uploaded bytes (ciphertext for encrypted batches).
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
  unknownFields: option<dict<JSON.t>>, // Future top-level fields preserved verbatim.
}

type manifestEnvelope = {
  manifest: manifest,
  etag: option<etag>,
}

// Opaque payload bytes/string (encrypted JSON envelope in Phase 4).
type opaqueBlob = string

// Optional client-side encryption boundary for manifests, batches, and snapshots.
type encryptionConfig = {
  dek: SyncCrypto.dek,
  keyId: string,
}

// Decoded immutable batch envelope; unknown future top-level fields are retained
// so a newer client's batch can be re-encoded without silently dropping them.
type operationBatch = {
  format: string,
  protocolVersion: protocolVersion,
  schemaVersion: syncSchemaVersion,
  deviceId: DeviceId.t,
  fromSequence: int,
  toSequence: int,
  operations: array<JSON.t>,
  unknownFields: option<dict<JSON.t>>,
}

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
      ("checksum", JSON.Encode.string(b.wireChecksum)),
      ("contentChecksum", JSON.Encode.string(b.contentChecksum)),
      ("wireChecksum", JSON.Encode.string(b.wireChecksum)),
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
      Codecs.getOptString(obj, "contentChecksum"),
      Codecs.getOptString(obj, "wireChecksum"),
      Codecs.getFloat(obj, "uploadedAt"),
    ) {
    | (
        Ok(batchId),
        Ok(deviceId),
        Ok(fromSequence),
        Ok(toSequence),
        Ok(byteLength),
        Ok(legacyChecksum),
        Ok(contentChecksumOpt),
        Ok(wireChecksumOpt),
        Ok(uploadedAt),
      ) =>
      // Older manifests only had `checksum`; treat it as both logical and wire checksum.
      let wireChecksum = wireChecksumOpt->Option.getOr(legacyChecksum)
      let contentChecksum = contentChecksumOpt->Option.getOr(wireChecksum)
      if !isSafePathSegment(batchId) {
        Error(`Invalid batchId "${batchId}": must be a single safe path segment.`)
      } else if fromSequence < 1 || toSequence < fromSequence || byteLength < 0 {
        Error(`Invalid batch sequence range ${Int.toString(fromSequence)}..${Int.toString(toSequence)}.`)
      } else {
        Ok({
          batchId,
          deviceId,
          fromSequence,
          toSequence,
          byteLength,
          checksum: wireChecksum,
          contentChecksum,
          wireChecksum,
          uploadedAt,
        })
      }
    | (Error(e), _, _, _, _, _, _, _, _)
    | (_, Error(e), _, _, _, _, _, _, _)
    | (_, _, Error(e), _, _, _, _, _, _)
    | (_, _, _, Error(e), _, _, _, _, _)
    | (_, _, _, _, Error(e), _, _, _, _)
    | (_, _, _, _, _, Error(e), _, _, _)
    | (_, _, _, _, _, _, Error(e), _, _)
    | (_, _, _, _, _, _, _, Error(e), _)
    | (_, _, _, _, _, _, _, _, Error(e)) =>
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

let knownManifestFields = [
  "protocolVersion",
  "schemaVersion",
  "revision",
  "updatedAt",
  "observedVector",
  "batches",
  "latestSnapshot",
  "encryptionKeyId",
]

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
  switch m.unknownFields {
  | None => ()
  | Some(extra) =>
    extra->Dict.forEachWithKey((v, k) => {
      if !(knownManifestFields->Array.includes(k)) {
        Dict.set(obj, k, v)
      }
    })
  }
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
            let extra = Dict.make()
            let hasExtra = ref(false)
            obj->Dict.forEachWithKey((v, k) => {
              if !(knownManifestFields->Array.includes(k)) {
                Dict.set(extra, k, v)
                hasExtra := true
              }
            })
            Ok({
              protocolVersion,
              schemaVersion,
              revision,
              updatedAt,
              observedVector,
              batches,
              latestSnapshot,
              encryptionKeyId,
              unknownFields: hasExtra.contents ? Some(extra) : None,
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

let knownBatchFields = [
  "format",
  "protocolVersion",
  "schemaVersion",
  "deviceId",
  "fromSequence",
  "toSequence",
  "operations",
]

let encodeOperationBatchJson = (batch: operationBatch): string => {
  let out = Dict.fromArray([
    ("format", JSON.Encode.string(batch.format)),
    ("protocolVersion", JSON.Encode.float(Int.toFloat(batch.protocolVersion))),
    ("schemaVersion", JSON.Encode.float(Int.toFloat(batch.schemaVersion))),
    ("deviceId", JSON.Encode.string(DeviceId.toString(batch.deviceId))),
    ("fromSequence", JSON.Encode.float(Int.toFloat(batch.fromSequence))),
    ("toSequence", JSON.Encode.float(Int.toFloat(batch.toSequence))),
    ("operations", JSON.Encode.array(batch.operations)),
  ])
  switch batch.unknownFields {
  | None => ()
  | Some(extra) =>
    extra->Dict.forEachWithKey((v, k) => {
      if !(knownBatchFields->Array.includes(k)) {
        Dict.set(out, k, v)
      }
    })
  }
  JSON.stringify(JSON.Encode.object(out))
}

let decodeOperationBatch = (raw: opaqueBlob): result<operationBatch, providerError> => {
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
      switch (
        Codecs.getString(obj, "format"),
        Codecs.getInt(obj, "protocolVersion"),
        Codecs.getInt(obj, "schemaVersion"),
        Codecs.getString(obj, "deviceId")->Result.flatMap(DeviceId.fromString),
        Codecs.getInt(obj, "fromSequence"),
        Codecs.getInt(obj, "toSequence"),
        Dict.get(obj, "operations")->Option.mapOr(
          Error("Missing \"operations\"."),
          v =>
            switch JSON.Decode.array(v) {
            | Some(items) => Ok(items)
            | None => Error("\"operations\" must be an array.")
            },
        ),
      ) {
      | (
          Ok(format),
          Ok(protocolVersion),
          Ok(schemaVersion),
          Ok(deviceId),
          Ok(fromSequence),
          Ok(toSequence),
          Ok(operations),
        ) =>
        if fromSequence < 1 || toSequence < fromSequence {
          Error(
            CorruptPayload(
              `Invalid batch sequence range ${Int.toString(fromSequence)}..${Int.toString(toSequence)}.`,
            ),
          )
        } else {
          let extra = Dict.make()
          let hasExtra = ref(false)
          obj->Dict.forEachWithKey((v, k) => {
            if !(knownBatchFields->Array.includes(k)) {
              Dict.set(extra, k, v)
              hasExtra := true
            }
          })
          Ok({
            format,
            protocolVersion,
            schemaVersion,
            deviceId,
            fromSequence,
            toSequence,
            operations,
            unknownFields: hasExtra.contents ? Some(extra) : None,
          })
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

let prepareOperationBatch = (
  ~deviceId: DeviceId.t,
  ~ops: array<journalOperation>,
): result<operationBatch, string> =>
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
      Ok({
        format: "takt-op-batch-v1",
        protocolVersion: currentProtocolVersion,
        schemaVersion: currentSyncSchemaVersion,
        deviceId,
        fromSequence,
        toSequence,
        operations: sorted->Array.map(SyncCodecs.encodeJournalOperation),
        unknownFields: None,
      })
    }
  }

// Encodes multiple immutable journal operations into ONE batch blob (never one-file-per-op).
let encodeOperationBatch = (
  ~deviceId: DeviceId.t,
  ~ops: array<journalOperation>,
  ~now: Types.timestamp,
): result<(remoteBatchRef, opaqueBlob), string> =>
  switch prepareOperationBatch(~deviceId, ~ops) {
  | Error(e) => Error(e)
  | Ok(batch) =>
    let blob = encodeOperationBatchJson(batch)
    let checksum = SyncCodecs.computeChecksum(blob)
    let batchId = makeBatchId(
      ~deviceId=batch.deviceId,
      ~fromSequence=batch.fromSequence,
      ~toSequence=batch.toSequence,
      ~checksum,
    )
    Ok((
      {
        batchId,
        deviceId: batch.deviceId,
        fromSequence: batch.fromSequence,
        toSequence: batch.toSequence,
        byteLength: String.length(blob),
        checksum,
        contentChecksum: checksum,
        wireChecksum: checksum,
        uploadedAt: now,
      },
      blob,
    ))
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

// --- Phase 4 encrypted provider boundary codecs ---
//
// Providers only transport opaqueBlob strings; encryption/decryption happens here
// before blobs leave or after they arrive on the client.

let cryptoErrorToProviderError = (err: SyncCrypto.cryptoError): providerError =>
  switch err {
  | WebCryptoUnavailable => Unavailable(SyncCrypto.cryptoErrorToString(err))
  | InvalidPassphraseOrKey
  | UnsupportedEnvelopeVersion(_)
  | UnsupportedCipher(_)
  | DecryptionFailed(_)
  | EncryptionFailed(_) =>
    CorruptPayload(SyncCrypto.cryptoErrorToString(err))
  }

let encodeEncryptedOperationBatchFromBatch = async (
  ~dek: SyncCrypto.dek,
  ~keyId: string,
  ~batch: operationBatch,
  ~now: Types.timestamp,
): result<(remoteBatchRef, opaqueBlob), string> =>
  if Array.length(batch.operations) == 0 {
    Error("Cannot encode an empty operation batch.")
  } else if batch.fromSequence < 1 || batch.toSequence < batch.fromSequence {
    Error(
      `Invalid batch sequence range ${Int.toString(batch.fromSequence)}..${Int.toString(batch.toSequence)}.`,
    )
  } else {
    let plainBlob = encodeOperationBatchJson(batch)
    let contentChecksum = SyncCodecs.computeChecksum(plainBlob)
    switch await SyncCrypto.encrypt(
      ~dek,
      ~keyId,
      ~plaintext=plainBlob,
      ~aad=Some("takt-op-batch-v1"),
    ) {
    | Error(err) => Error(SyncCrypto.cryptoErrorToString(err))
    | Ok(envelope) =>
      let blob = SyncCrypto.encodeEnvelope(envelope)
      let wireChecksum = SyncCodecs.computeChecksum(blob)
      // Logical batchId is derived from deterministic plaintext content so retries
      // with fresh nonces/ciphertext still target the same immutable batch identity.
      let batchId = makeBatchId(
        ~deviceId=batch.deviceId,
        ~fromSequence=batch.fromSequence,
        ~toSequence=batch.toSequence,
        ~checksum=contentChecksum,
      )
      Ok((
        {
          batchId,
          deviceId: batch.deviceId,
          fromSequence: batch.fromSequence,
          toSequence: batch.toSequence,
          byteLength: String.length(blob),
          checksum: wireChecksum,
          contentChecksum,
          wireChecksum,
          uploadedAt: now,
        },
        blob,
      ))
    }
  }

let encodeEncryptedOperationBatch = async (
  ~dek: SyncCrypto.dek,
  ~keyId: string,
  ~deviceId: DeviceId.t,
  ~ops: array<journalOperation>,
  ~now: Types.timestamp,
): result<(remoteBatchRef, opaqueBlob), string> =>
  switch prepareOperationBatch(~deviceId, ~ops) {
  | Error(e) => Error(e)
  | Ok(batch) =>
    await encodeEncryptedOperationBatchFromBatch(~dek, ~keyId, ~batch, ~now)
  }

let decodeEncryptedOperationBatch = async (
  ~dek: SyncCrypto.dek,
  ~raw: opaqueBlob,
): result<operationBatch, providerError> =>
  switch SyncCrypto.decodeEnvelope(raw) {
  | Error(err) => Error(cryptoErrorToProviderError(err))
  | Ok(envelope) =>
    switch await SyncCrypto.decrypt(~dek, ~envelope) {
    | Error(err) => Error(cryptoErrorToProviderError(err))
    | Ok(plaintext) => decodeOperationBatch(plaintext)
    }
  }

let decodeEncryptedOperationBatchRaw = async (
  ~dek: SyncCrypto.dek,
  ~raw: opaqueBlob,
): result<array<JSON.t>, providerError> =>
  switch await decodeEncryptedOperationBatch(~dek, ~raw) {
  | Error(e) => Error(e)
  | Ok(batch) => Ok(batch.operations)
  }

let encodeEncryptedSnapshot = async (
  ~dek: SyncCrypto.dek,
  ~keyId: string,
  ~snap: snapshot,
  ~now: Types.timestamp,
): result<(remoteSnapshotRef, opaqueBlob), string> =>
  if !isSafePathSegment(snap.id) {
    Error(`Invalid snapshotId "${snap.id}": must be a single safe path segment.`)
  } else {
    let plainBlob = JSON.stringify(SyncCodecs.encodeSnapshot(snap))
    switch await SyncCrypto.encrypt(
      ~dek,
      ~keyId,
      ~plaintext=plainBlob,
      ~aad=Some("takt-snapshot-v1"),
    ) {
    | Error(err) => Error(SyncCrypto.cryptoErrorToString(err))
    | Ok(envelope) =>
      let blob = SyncCrypto.encodeEnvelope(envelope)
      let checksum = SyncCodecs.computeChecksum(blob)
      let hashTail = String.replace(checksum, "fnv1a64:", "")->String.slice(~start=0, ~end=8)
      let snapshotId = `${snap.id}-${hashTail}`
      Ok((
        {
          snapshotId,
          coveredVector: snap.coveredVector,
          schemaVersion: snap.schemaVersion,
          byteLength: String.length(blob),
          checksum,
          createdAt: now,
        },
        blob,
      ))
    }
  }

let decodeEncryptedSnapshot = async (
  ~dek: SyncCrypto.dek,
  ~raw: opaqueBlob,
): result<snapshot, providerError> =>
  switch SyncCrypto.decodeEnvelope(raw) {
  | Error(err) => Error(cryptoErrorToProviderError(err))
  | Ok(envelope) =>
    switch await SyncCrypto.decrypt(~dek, ~envelope) {
    | Error(err) => Error(cryptoErrorToProviderError(err))
    | Ok(plaintext) =>
      let parsed = try {
        Ok(JSON.parseOrThrow(plaintext))
      } catch {
      | JsExn(_) => Error(CorruptPayload("Snapshot is not valid JSON."))
      }
      switch parsed {
      | Error(e) => Error(e)
      | Ok(json) =>
        switch SyncCodecs.decodeSnapshot(json) {
        | Ok(snap) => Ok(snap)
        | Error(msg) => Error(CorruptPayload(msg))
        }
      }
    }
  }

let encodeEncryptedManifest = async (
  ~dek: SyncCrypto.dek,
  ~keyId: string,
  ~manifest: manifest,
): result<opaqueBlob, string> => {
  let plainBlob = encodeManifest(manifest)
  switch await SyncCrypto.encrypt(
    ~dek,
    ~keyId,
    ~plaintext=plainBlob,
    ~aad=Some("takt-manifest-v1"),
  ) {
  | Error(err) => Error(SyncCrypto.cryptoErrorToString(err))
  | Ok(envelope) => Ok(SyncCrypto.encodeEnvelope(envelope))
  }
}

let decodeEncryptedManifest = async (
  ~dek: SyncCrypto.dek,
  ~raw: opaqueBlob,
): result<manifest, providerError> =>
  switch SyncCrypto.decodeEnvelope(raw) {
  | Error(err) => Error(cryptoErrorToProviderError(err))
  | Ok(envelope) =>
    switch await SyncCrypto.decrypt(~dek, ~envelope) {
    | Error(err) => Error(cryptoErrorToProviderError(err))
    | Ok(plaintext) => decodeManifest(plaintext)
    }
  }

