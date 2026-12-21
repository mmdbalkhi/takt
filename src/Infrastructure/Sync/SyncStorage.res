// Append-only operation journal & sync metadata persistence adapter (Phase 1).
//
// Hard invariants enforced structurally at this boundary:
// - `operations` is append-only: NO delete/clear function is exposed for operations.
// - Sequence allocation, journal append, device lastKnownSequence update, and
//   materialized entity writes execute inside ONE atomic IndexedDB transaction.
// - Device identity (UUID DeviceId) is stored separately from mutable displayName.
// - Snapshots optimize replay but never replace the journal; corrupt snapshots
//   transparently fall back to full journal replay.

open SyncTypes

let localDeviceIdSettingKey = "sync.localDeviceId"
let localClockSettingKey = "sync.localSequenceClock"

let extractError = Storage.extractJsError

let decodeAllSync = (
  items: array<JSON.t>,
  decoder: JSON.t => result<'a, string>,
): result<array<'a>, Storage.storageError> => {
  let out = []
  let err = ref(None)
  items->Array.forEach(item => {
    if Option.isNone(err.contents) {
      switch decoder(item) {
      | Ok(v) => Array.push(out, v)
      | Error(msg) => err := Some(Storage.DecodeFailed(msg))
      }
    }
  })
  switch err.contents {
  | Some(e) => Error(e)
  | None => Ok(out)
  }
}

// --- Settings store ---

let saveSetting = async (storage: Storage.t, ~key: string, ~value: JSON.t): result<
  unit,
  Storage.storageError,
> => {
  try {
    let record = SyncCodecs.encodeSyncSetting({key, value})
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.settings],
      [IndexedDB.putOp(Migrations.Stores.settings, record)],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(Storage.WriteFailed(extractError(e)))
  }
}

let loadSetting = async (storage: Storage.t, ~key: string): result<
  option<JSON.t>,
  Storage.storageError,
> => {
  try {
    let raw = await IndexedDB.getByKey(storage.db, Migrations.Stores.settings, key)
    switch Nullable.toOption(raw) {
    | None => Ok(None)
    | Some(json) =>
      SyncCodecs.decodeSyncSetting(json)
      ->Result.map(s => Some(s.value))
      ->Result.mapError(msg => Storage.DecodeFailed(msg))
    }
  } catch {
  | JsExn(e) => Error(Storage.ReadFailed(extractError(e)))
  }
}

// --- Devices store ---

let saveDevice = async (storage: Storage.t, dev: device): result<unit, Storage.storageError> => {
  try {
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.devices],
      [IndexedDB.putOp(Migrations.Stores.devices, SyncCodecs.encodeDevice(dev))],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(Storage.WriteFailed(extractError(e)))
  }
}

let getDeviceById = async (storage: Storage.t, deviceId: DeviceId.t): result<
  option<device>,
  Storage.storageError,
> => {
  try {
    let raw = await IndexedDB.getByKey(
      storage.db,
      Migrations.Stores.devices,
      DeviceId.toString(deviceId),
    )
    switch Nullable.toOption(raw) {
    | None => Ok(None)
    | Some(json) =>
      SyncCodecs.decodeDevice(json)
      ->Result.map(d => Some(d))
      ->Result.mapError(msg => Storage.DecodeFailed(msg))
    }
  } catch {
  | JsExn(e) => Error(Storage.ReadFailed(extractError(e)))
  }
}

let listDevices = async (storage: Storage.t): result<array<device>, Storage.storageError> => {
  try {
    let raw = await IndexedDB.getAll(storage.db, Migrations.Stores.devices)
    decodeAllSync(raw, SyncCodecs.decodeDevice)
  } catch {
  | JsExn(e) => Error(Storage.ReadFailed(extractError(e)))
  }
}

// Idempotently loads or initializes this browser profile's persistent UUID DeviceId
// and corresponding Device metadata record inside a single transaction.
let ensureLocalDevice = async (
  storage: Storage.t,
  ~displayName: string="This Device",
  ~generateUuid: unit => string,
  ~now: Types.timestamp,
): result<device, Storage.storageError> => {
  switch await loadSetting(storage, ~key=localDeviceIdSettingKey) {
  | Error(e) => Error(e)
  | Ok(Some(json)) =>
    switch JSON.Decode.string(json)->Option.mapOr(Error("Stored device ID is not a string."), DeviceId.fromString) {
    | Error(msg) => Error(Storage.DecodeFailed(msg))
    | Ok(existingId) =>
      switch await getDeviceById(storage, existingId) {
      | Error(e) => Error(e)
      | Ok(Some(dev)) => Ok(dev)
      | Ok(None) =>
        let restored: device = {
          id: existingId,
          displayName,
          createdAt: now,
          lastSeenAt: now,
          lastKnownSequence: 0,
          revokedAt: None,
          metadata: None,
        }
        (await saveDevice(storage, restored))->Result.map(_ => restored)
      }
    }
  | Ok(None) =>
    switch DeviceId.fromString(generateUuid()) {
    | Error(msg) => Error(Storage.WriteFailed(msg))
    | Ok(newId) =>
      let dev: device = {
        id: newId,
        displayName,
        createdAt: now,
        lastSeenAt: now,
        lastKnownSequence: 0,
        revokedAt: None,
        metadata: None,
      }
      try {
        let settingRec = SyncCodecs.encodeSyncSetting({
          key: localDeviceIdSettingKey,
          value: JSON.Encode.string(DeviceId.toString(newId)),
        })
        await IndexedDB.commitBatch(
          storage.db,
          [Migrations.Stores.settings, Migrations.Stores.devices],
          [
            IndexedDB.putOp(Migrations.Stores.settings, settingRec),
            IndexedDB.putOp(Migrations.Stores.devices, SyncCodecs.encodeDevice(dev)),
          ],
        )
        Ok(dev)
      } catch {
      | JsExn(e) => Error(Storage.WriteFailed(extractError(e)))
      }
    }
  }
}

// Renames a device without altering its persistent DeviceId or sequence counter.
let renameDevice = async (
  storage: Storage.t,
  ~deviceId: DeviceId.t,
  ~displayName: string,
  ~now: Types.timestamp,
): result<device, Storage.storageError> => {
  let cleanName = String.trim(displayName)
  if String.length(cleanName) == 0 {
    Error(Storage.WriteFailed("Device display name cannot be empty."))
  } else {
    switch await getDeviceById(storage, deviceId) {
    | Error(e) => Error(e)
    | Ok(None) => Error(Storage.ReadFailed(`Device ${DeviceId.toString(deviceId)} not found.`))
    | Ok(Some(existing)) =>
      let updated: device = {
        ...existing,
        displayName: cleanName,
        lastSeenAt: now,
      }
      (await saveDevice(storage, updated))->Result.map(_ => updated)
    }
  }
}

let getLocalSequence = async (storage: Storage.t): result<int, Storage.storageError> => {
  switch await loadSetting(storage, ~key=localClockSettingKey) {
  | Error(e) => Error(e)
  | Ok(None) => Ok(0)
  | Ok(Some(json)) => Ok(JSON.Decode.float(json)->Option.mapOr(0, Float.toInt))
  }
}

// --- Atomic Single-Transaction Journal Append ---

// Atomically allocates sequence numbers, appends immutable operation(s) to `operations`,
// updates `devices.lastKnownSequence`, and commits materialized `stateOps` inside ONE
// IndexedDB readwrite transaction.
let appendLocalOperations = async (
  storage: Storage.t,
  ~deviceId: DeviceId.t,
  ~causalContext: versionVector,
  ~payloads: array<operationPayload>,
  ~stateStores: array<string>=[],
  ~stateOps: array<IndexedDB.batchOp>=[],
  ~timestamp: Types.timestamp,
): result<array<journalOperation>, Storage.storageError> => {
  if Array.length(payloads) == 0 {
    Ok([])
  } else {
    let storeSet = Set.make()
    Set.add(storeSet, Migrations.Stores.settings)
    Set.add(storeSet, Migrations.Stores.devices)
    Set.add(storeSet, Migrations.Stores.operations)
    stateStores->Array.forEach(s => Set.add(storeSet, s))
    stateOps->Array.forEach(op => Set.add(storeSet, op.store))
    let storeNames = Set.values(storeSet)->Array.fromIterator

    let createdOpsRef = ref([])

    let buildPlan = (baseSeq: int): IndexedDB.journaledPlan => {
      let errRef = ref(None)
      let ops = []
      let encodedOps = []
      let runningVec = ref(SyncCausality.VersionVector.set(causalContext, deviceId, baseSeq))

      payloads->Array.forEachWithIndex((payload, idx) => {
        if Option.isNone(errRef.contents) {
          let seq = baseSeq + idx + 1
          switch OperationId.make(~deviceId, ~sequence=seq) {
          | Error(msg) => errRef := Some(msg)
          | Ok(opId) =>
            let op: journalOperation = {
              id: opId,
              deviceId,
              sequence: seq,
              protocolVersion: currentProtocolVersion,
              schemaVersion: currentSyncSchemaVersion,
              timestamp,
              causalContext: SyncCausality.VersionVector.copy(runningVec.contents),
              payload,
              unknownFields: None,
            }
            runningVec := SyncCausality.VersionVector.set(runningVec.contents, deviceId, seq)
            Array.push(ops, op)
            Array.push(encodedOps, SyncCodecs.encodeJournalOperation(op))
          }
        }
      })

      switch errRef.contents {
      | Some(err) => {
          journalOps: [],
          stateOps: [],
          nextSequence: baseSeq,
          error: err,
        }
      | None =>
        createdOpsRef := ops
        {
          journalOps: encodedOps,
          stateOps,
          nextSequence: baseSeq + Array.length(ops),
          timestamp,
        }
      }
    }

    try {
      let _ = await IndexedDB.commitJournaledTransaction(
        storage.db,
        storeNames,
        Migrations.Stores.settings,
        localClockSettingKey,
        Migrations.Stores.devices,
        DeviceId.toString(deviceId),
        Migrations.Stores.operations,
        buildPlan,
      )
      Ok(createdOpsRef.contents)
    } catch {
    | JsExn(e) => Error(Storage.WriteFailed(extractError(e)))
    }
  }
}

let appendLocalOperation = async (
  storage: Storage.t,
  ~deviceId: DeviceId.t,
  ~causalContext: versionVector,
  ~payload: operationPayload,
  ~stateStores: array<string>=[],
  ~stateOps: array<IndexedDB.batchOp>=[],
  ~timestamp: Types.timestamp,
): result<journalOperation, Storage.storageError> => {
  switch await appendLocalOperations(
    storage,
    ~deviceId,
    ~causalContext,
    ~payloads=[payload],
    ~stateStores,
    ~stateOps,
    ~timestamp,
  ) {
  | Error(e) => Error(e)
  | Ok(ops) if Array.length(ops) == 1 => Ok(ops->Array.getUnsafe(0))
  | Ok(_) => Error(Storage.WriteFailed("Expected exactly one journal operation to be committed."))
  }
}

// --- Idempotent remote operation append (never overwrites or deletes) ---

// Stores a validated remote journalOperation only if its OperationId is not already present.
// Returns Ok(true) if newly persisted, Ok(false) if duplicate skipped.
let storeRemoteOperationIfAbsent = async (
  storage: Storage.t,
  op: journalOperation,
): result<bool, Storage.storageError> => {
  try {
    let encoded = SyncCodecs.encodeJournalOperation(op)
    let inserted = await IndexedDB.addIfAbsent(
      storage.db,
      Migrations.Stores.operations,
      OperationId.toString(op.id),
      encoded,
    )
    Ok(inserted)
  } catch {
  | JsExn(e) => Error(Storage.WriteFailed(extractError(e)))
  }
}

// --- Quarantined malformed remote payloads (never silently dropped) ---

let quarantineKeyPrefix = "sync.quarantine:"

type quarantinedEntry = {
  id: string,
  reason: string,
  rawJson: JSON.t,
  quarantinedAt: Types.timestamp,
}

let saveQuarantinedEntry = async (
  storage: Storage.t,
  entry: quarantinedEntry,
): result<unit, Storage.storageError> => {
  let payload = JSON.Encode.object(
    Dict.fromArray([
      ("id", JSON.Encode.string(entry.id)),
      ("reason", JSON.Encode.string(entry.reason)),
      ("rawJson", entry.rawJson),
      ("quarantinedAt", JSON.Encode.float(entry.quarantinedAt)),
    ]),
  )
  await saveSetting(storage, ~key=`${quarantineKeyPrefix}${entry.id}`, ~value=payload)
}

let loadQuarantinedEntries = async (storage: Storage.t): result<
  array<quarantinedEntry>,
  Storage.storageError,
> => {
  try {
    let raw = await IndexedDB.getAll(storage.db, Migrations.Stores.settings)
    let out = []
    raw->Array.forEach(item => {
      switch SyncCodecs.decodeSyncSetting(item) {
      | Ok(s) if String.startsWith(s.key, quarantineKeyPrefix) =>
        switch JSON.Decode.object(s.value) {
        | Some(obj) =>
          switch (
            Codecs.getString(obj, "id"),
            Codecs.getString(obj, "reason"),
            Dict.get(obj, "rawJson"),
            Codecs.getFloat(obj, "quarantinedAt"),
          ) {
          | (Ok(id), Ok(reason), Some(rawJson), Ok(quarantinedAt)) =>
            Array.push(out, {id, reason, rawJson, quarantinedAt})
          | _ => ()
          }
        | None => ()
        }
      | _ => ()
      }
    })
    Ok(out)
  } catch {
  | JsExn(e) => Error(Storage.ReadFailed(extractError(e)))
  }
}

// --- Append-only journal queries (NO delete API exists) ---

let loadAllOperations = async (storage: Storage.t): result<
  array<journalOperation>,
  Storage.storageError,
> => {
  try {
    let raw = await IndexedDB.getAll(storage.db, Migrations.Stores.operations)
    switch decodeAllSync(raw, SyncCodecs.decodeJournalOperation) {
    | Error(e) => Error(e)
    | Ok(ops) =>
      ops->Array.sort((a, b) => OperationId.compare(a.id, b.id))
      Ok(ops)
    }
  } catch {
  | JsExn(e) => Error(Storage.ReadFailed(extractError(e)))
  }
}

let loadOperationsByDevice = async (
  storage: Storage.t,
  deviceId: DeviceId.t,
): result<array<journalOperation>, Storage.storageError> => {
  try {
    let raw = await IndexedDB.getByIndex(
      storage.db,
      Migrations.Stores.operations,
      "deviceId",
      JSON.Encode.string(DeviceId.toString(deviceId)),
    )
    switch decodeAllSync(raw, SyncCodecs.decodeJournalOperation) {
    | Error(e) => Error(e)
    | Ok(ops) =>
      ops->Array.sort((a, b) => Int.compare(a.sequence, b.sequence))
      Ok(ops)
    }
  } catch {
  | JsExn(e) => Error(Storage.ReadFailed(extractError(e)))
  }
}

let loadOperationsForEntity = async (
  storage: Storage.t,
  ~entityId: string,
): result<array<journalOperation>, Storage.storageError> => {
  try {
    let raw = await IndexedDB.getByIndex(
      storage.db,
      Migrations.Stores.operations,
      "entityId",
      JSON.Encode.string(entityId),
    )
    switch decodeAllSync(raw, SyncCodecs.decodeJournalOperation) {
    | Error(e) => Error(e)
    | Ok(ops) =>
      ops->Array.sort((a, b) => OperationId.compare(a.id, b.id))
      Ok(ops)
    }
  } catch {
  | JsExn(e) => Error(Storage.ReadFailed(extractError(e)))
  }
}

// --- Snapshots store (optimization only; never replaces the journal) ---

let saveSnapshot = async (storage: Storage.t, snap: snapshot): result<
  unit,
  Storage.storageError,
> => {
  try {
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.snapshots],
      [IndexedDB.putOp(Migrations.Stores.snapshots, SyncCodecs.encodeSnapshot(snap))],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(Storage.WriteFailed(extractError(e)))
  }
}

let loadAllSnapshots = async (storage: Storage.t): result<array<snapshot>, Storage.storageError> => {
  try {
    let raw = await IndexedDB.getAll(storage.db, Migrations.Stores.snapshots)
    switch decodeAllSync(raw, SyncCodecs.decodeSnapshot) {
    | Error(e) => Error(e)
    | Ok(snaps) =>
      snaps->Array.sort((a, b) => Float.compare(b.createdAt, a.createdAt))
      Ok(snaps)
    }
  } catch {
  | JsExn(e) => Error(Storage.ReadFailed(extractError(e)))
  }
}

let loadLatestSnapshot = async (storage: Storage.t): result<
  option<snapshot>,
  Storage.storageError,
> =>
  switch await loadAllSnapshots(storage) {
  | Error(e) => Error(e)
  | Ok(snaps) => Ok(snaps->Array.get(0))
  }

// --- Sync state store (independent per provider) ---

let saveProviderSyncState = async (storage: Storage.t, state: providerSyncState): result<
  unit,
  Storage.storageError,
> => {
  try {
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.syncState],
      [IndexedDB.putOp(Migrations.Stores.syncState, SyncCodecs.encodeProviderSyncState(state))],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(Storage.WriteFailed(extractError(e)))
  }
}

let loadProviderSyncState = async (
  storage: Storage.t,
  ~providerId: string,
): result<option<providerSyncState>, Storage.storageError> => {
  try {
    let raw = await IndexedDB.getByKey(storage.db, Migrations.Stores.syncState, providerId)
    switch Nullable.toOption(raw) {
    | None => Ok(None)
    | Some(json) =>
      SyncCodecs.decodeProviderSyncState(json)
      ->Result.map(s => Some(s))
      ->Result.mapError(msg => Storage.DecodeFailed(msg))
    }
  } catch {
  | JsExn(e) => Error(Storage.ReadFailed(extractError(e)))
  }
}

let loadAllProviderSyncStates = async (storage: Storage.t): result<
  array<providerSyncState>,
  Storage.storageError,
> => {
  try {
    let raw = await IndexedDB.getAll(storage.db, Migrations.Stores.syncState)
    decodeAllSync(raw, SyncCodecs.decodeProviderSyncState)
  } catch {
  | JsExn(e) => Error(Storage.ReadFailed(extractError(e)))
  }
}

// --- Conflicts store ---

let saveConflict = async (storage: Storage.t, conflict: conflictRecord): result<
  unit,
  Storage.storageError,
> => {
  try {
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.conflicts],
      [IndexedDB.putOp(Migrations.Stores.conflicts, SyncCodecs.encodeConflict(conflict))],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(Storage.WriteFailed(extractError(e)))
  }
}

let loadConflicts = async (storage: Storage.t): result<
  array<conflictRecord>,
  Storage.storageError,
> => {
  try {
    let raw = await IndexedDB.getAll(storage.db, Migrations.Stores.conflicts)
    decodeAllSync(raw, SyncCodecs.decodeConflict)
  } catch {
  | JsExn(e) => Error(Storage.ReadFailed(extractError(e)))
  }
}

let loadOpenConflicts = async (storage: Storage.t): result<
  array<conflictRecord>,
  Storage.storageError,
> =>
  (await loadConflicts(storage))->Result.map(items => items->Array.filter(c => c.status == Open))

// --- Journal replay helper (uses latest valid snapshot, falls back on corruption) ---

let replayWorkspace = async (storage: Storage.t): result<
  SyncJournal.replayState,
  Storage.storageError,
> =>
  switch (await loadLatestSnapshot(storage), await loadAllOperations(storage)) {
  | (Error(e), _) | (_, Error(e)) => Error(e)
  | (Ok(snapshot), Ok(operations)) =>
    let report = SyncJournal.restoreFromSnapshotOrReplay(~snapshot, ~operations)
    Ok(report.state)
  }

let replayWorkspaceWithReport = async (storage: Storage.t): result<
  SyncJournal.restoreReport,
  Storage.storageError,
> =>
  switch (await loadLatestSnapshot(storage), await loadAllOperations(storage)) {
  | (Error(e), _) | (_, Error(e)) => Error(e)
  | (Ok(snapshot), Ok(operations)) =>
    Ok(SyncJournal.restoreFromSnapshotOrReplay(~snapshot, ~operations))
  }
