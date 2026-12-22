// Mobile persistent storage adapter.
//
// Mirrors `src/Infrastructure/Sync/SyncStorage.res`'s sync-relevant surface
// (settings, devices, append-only operation journal, snapshots, per-provider
// sync state, conflicts, journal replay) over a `StorageBridge.Bridge`.
// `StorageBridge.InMemory` is used here so the adapter layer is verifiable by
// unit tests without a native toolchain; a React Native build substitutes a
// SQLite-backed bridge for the journal/atomic transactions.
//
// The journal/conflict/resolution rules themselves live in the shared core
// (`SyncJournal`, `SyncCausality`, `ConflictResolver`, `SyncEngine`) and are
// NOT duplicated here. This layer only persists the encoded JSON that
// `SyncCodecs` produces.

open SyncTypes

module Stores = Migrations.Stores

let localDeviceIdSettingKey = "sync.localDeviceId"
let localClockSettingKey = "sync.localSequenceClock"

let storageErrorToString = (err: Storage.storageError): string => Storage.storageErrorToString(err)

type t = {db: StorageBridge.InMemory.t}

// --- Helpers ---

let putOp = (store: string, key: string, value: JSON.t): StorageBridge.batchOp => {
  kind: "put",
  store,
  value: Some(value),
  key: Some(key),
}

let addOp = (store: string, key: string, value: JSON.t): StorageBridge.batchOp => {
  kind: "add",
  store,
  value: Some(value),
  key: Some(key),
}

type planResult = {
  journalOps: array<(string, JSON.t)>,
  stateOps: array<StorageBridge.batchOp>,
  nextSequence: int,
  timestamp: Types.timestamp,
  error: option<string>,
}

let openStore = async (): result<t, string> =>
  switch await StorageBridge.InMemory.openStore() {
  | Error(e) => Error(e)
  | Ok(db) => Ok({db: db})
  }

let close = (storage: t): unit =>
  StorageBridge.InMemory.close(storage.db)

// --- Settings store ---

let saveSetting = async (storage: t, ~key: string, ~value: JSON.t): result<unit, Storage.storageError> => {
  let record = SyncCodecs.encodeSyncSetting({key, value})
  switch await StorageBridge.InMemory.commitBatch(
    storage.db,
    [Stores.settings],
    [putOp(Stores.settings, key, record)],
  ) {
  | Error(e) => Error(Storage.WriteFailed(e))
  | Ok(_) => Ok()
  }
}

let loadSetting = async (storage: t, ~key: string): result<option<JSON.t>, Storage.storageError> => {
  switch await StorageBridge.InMemory.getItem(storage.db, Stores.settings, key) {
  | Error(e) => Error(Storage.ReadFailed(e))
  | Ok(None) => Ok(None)
  | Ok(Some(json)) =>
    switch SyncCodecs.decodeSyncSetting(json) {
    | Error(msg) => Error(Storage.DecodeFailed(msg))
    | Ok(setting) => Ok(Some(setting.value))
    }
  }
}

// --- Devices store ---

let saveDevice = async (storage: t, dev: device): result<unit, Storage.storageError> => {
  switch await StorageBridge.InMemory.commitBatch(
    storage.db,
    [Stores.devices],
    [putOp(Stores.devices, DeviceId.toString(dev.id), SyncCodecs.encodeDevice(dev))],
  ) {
  | Error(e) => Error(Storage.WriteFailed(e))
  | Ok(_) => Ok()
  }
}

let getDeviceById = async (
  storage: t,
  deviceId: DeviceId.t,
): result<option<device>, Storage.storageError> => {
  switch await StorageBridge.InMemory.getItem(storage.db, Stores.devices, DeviceId.toString(deviceId)) {
  | Error(e) => Error(Storage.ReadFailed(e))
  | Ok(None) => Ok(None)
  | Ok(Some(json)) =>
    switch SyncCodecs.decodeDevice(json) {
    | Error(msg) => Error(Storage.DecodeFailed(msg))
    | Ok(dev) => Ok(Some(dev))
    }
  }
}

let listDevices = async (storage: t): result<array<device>, Storage.storageError> => {
  switch await StorageBridge.InMemory.getAll(storage.db, Stores.devices) {
  | Error(e) => Error(Storage.ReadFailed(e))
  | Ok(items) =>
    let out = []
    items->Array.forEach(pair =>
      switch pair {
      | (_key, value) =>
        switch SyncCodecs.decodeDevice(value) {
        | Ok(dev) => Array.push(out, dev)
        | Error(_) => ()
        }
      },
    )
    Ok(out)
  }
}

// Idempotently loads or initializes this device's persistent UUID DeviceId.
let ensureLocalDevice = async (
  storage: t,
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
        switch await saveDevice(storage, restored) {
        | Error(e) => Error(e)
        | Ok(_) => Ok(restored)
        }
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
      let settingRec = SyncCodecs.encodeSyncSetting({
        key: localDeviceIdSettingKey,
        value: JSON.Encode.string(DeviceId.toString(newId)),
      })
      switch await StorageBridge.InMemory.commitBatch(
        storage.db,
        [Stores.settings, Stores.devices],
        [
          putOp(Stores.settings, localDeviceIdSettingKey, settingRec),
          putOp(Stores.devices, DeviceId.toString(newId), SyncCodecs.encodeDevice(dev)),
        ],
      ) {
      | Error(e) => Error(Storage.WriteFailed(e))
      | Ok(_) => Ok(dev)
      }
    }
  }
}

let renameDevice = async (
  storage: t,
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
      let updated: device = {...existing, displayName: cleanName, lastSeenAt: now}
      switch await saveDevice(storage, updated) {
      | Error(e) => Error(e)
      | Ok(_) => Ok(updated)
      }
    }
  }
}

let getLocalSequence = async (storage: t): result<int, Storage.storageError> => {
  switch await loadSetting(storage, ~key=localClockSettingKey) {
  | Error(e) => Error(e)
  | Ok(None) => Ok(0)
  | Ok(Some(json)) => Ok(JSON.Decode.float(json)->Option.mapOr(0, Float.toInt))
  }
}

// --- Atomic single-transaction journal append ---
//
// Allocates sequence numbers, appends immutable operations to `operations`,
// updates `devices.lastKnownSequence`, and commits materialized `stateOps`
// inside ONE bridge transaction.

let appendLocalOperations = async (
  storage: t,
  ~deviceId: DeviceId.t,
  ~causalContext: versionVector,
  ~payloads: array<operationPayload>,
  ~stateStores: array<string>=[],
  ~stateOps: array<StorageBridge.batchOp>=[],
  ~timestamp: Types.timestamp,
): result<array<journalOperation>, Storage.storageError> => {
  if Array.length(payloads) == 0 {
    Ok([])
  } else {
    let storeSet = Set.make()
    Set.add(storeSet, Stores.settings)
    Set.add(storeSet, Stores.devices)
    Set.add(storeSet, Stores.operations)
    stateStores->Array.forEach(s => Set.add(storeSet, s))
    stateOps->Array.forEach(op => Set.add(storeSet, op.store))
    let storeNames = Set.values(storeSet)->Array.fromIterator

    let createdOpsRef = ref([])

    let buildPlan = (baseSeq: int): planResult => {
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
            Array.push(encodedOps, (OperationId.toString(opId), SyncCodecs.encodeJournalOperation(op)))
          }
        }
      })

      switch errRef.contents {
      | Some(err) =>
        {journalOps: [], stateOps: [], nextSequence: baseSeq, timestamp, error: Some(err)}
      | None =>
        createdOpsRef := ops
        {
          journalOps: encodedOps,
          stateOps,
          nextSequence: baseSeq + Array.length(ops),
          timestamp,
          error: None,
        }
      }
    }

    switch await getLocalSequence(storage) {
    | Error(e) => Error(e)
    | Ok(baseSeq) =>
      let plan = buildPlan(baseSeq)
      switch plan.error {
      | Some(err) => Error(Storage.WriteFailed(err))
      | None =>
        let clockRec = SyncCodecs.encodeSyncSetting({
          key: localClockSettingKey,
          value: JSON.Encode.float(Int.toFloat(plan.nextSequence)),
        })
        let deviceIdStr = DeviceId.toString(deviceId)
        switch await getDeviceById(storage, deviceId) {
        | Error(e) => Error(e)
        | Ok(None) => Error(Storage.WriteFailed(`Device ${deviceIdStr} not found.`))
        | Ok(Some(dev)) =>
          let updatedDev = {...dev, lastKnownSequence: plan.nextSequence, lastSeenAt: timestamp}
          let ops = [
            putOp(Stores.settings, localClockSettingKey, clockRec),
            putOp(Stores.devices, DeviceId.toString(deviceId), SyncCodecs.encodeDevice(updatedDev)),
          ]->Array.concat(
            plan.journalOps->Array.map(pair => {
              let (opIdKey, encoded) = pair
              putOp(Stores.operations, opIdKey, encoded)
            }),
          )->Array.concat(plan.stateOps)
          switch await StorageBridge.InMemory.commitBatch(storage.db, storeNames, ops) {
          | Error(e) => Error(Storage.WriteFailed(e))
          | Ok(_) => Ok(createdOpsRef.contents)
          }
        }
        }
      }
    }
  }

let appendLocalOperation = async (
  storage: t,
  ~deviceId: DeviceId.t,
  ~causalContext: versionVector,
  ~payload: operationPayload,
  ~stateStores: array<string>=[],
  ~stateOps: array<StorageBridge.batchOp>=[],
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

// --- Idempotent remote operation append ---

let storeRemoteOperationIfAbsent = async (
  storage: t,
  op: journalOperation,
): result<bool, Storage.storageError> => {
  let encoded = SyncCodecs.encodeJournalOperation(op)
  switch await StorageBridge.InMemory.addIfAbsent(
    storage.db,
    Stores.operations,
    OperationId.toString(op.id),
    encoded,
  ) {
  | Error(e) => Error(Storage.WriteFailed(e))
  | Ok(inserted) => Ok(inserted)
  }
}

// --- Append-only journal queries ---

let loadAllOperations = async (storage: t): result<array<journalOperation>, Storage.storageError> => {
  switch await StorageBridge.InMemory.getAll(storage.db, Stores.operations) {
  | Error(e) => Error(Storage.ReadFailed(e))
  | Ok(items) =>
    let out = []
    items->Array.forEach(pair =>
      switch pair {
      | (_key, value) =>
        switch SyncCodecs.decodeJournalOperation(value) {
        | Ok(op) => Array.push(out, op)
        | Error(_) => ()
        }
      },
    )
    Ok(out)
  }
}

// --- Snapshots store ---

let saveSnapshot = async (storage: t, snap: snapshot): result<unit, Storage.storageError> => {
  switch await StorageBridge.InMemory.commitBatch(
    storage.db,
    [Stores.snapshots],
    [putOp(Stores.snapshots, snap.id, SyncCodecs.encodeSnapshot(snap))],
  ) {
  | Error(e) => Error(Storage.WriteFailed(e))
  | Ok(_) => Ok()
  }
}

let loadAllSnapshots = async (storage: t): result<array<snapshot>, Storage.storageError> => {
  switch await StorageBridge.InMemory.getAll(storage.db, Stores.snapshots) {
  | Error(e) => Error(Storage.ReadFailed(e))
  | Ok(items) =>
    let out = []
    items->Array.forEach(pair =>
      switch pair {
      | (_key, value) =>
        switch SyncCodecs.decodeSnapshot(value) {
        | Ok(snap) => Array.push(out, snap)
        | Error(_) => ()
        }
      },
    )
    Ok(out)
  }
}

let loadLatestSnapshot = async (storage: t): result<option<snapshot>, Storage.storageError> => {
  switch await loadAllSnapshots(storage) {
  | Error(e) => Error(e)
  | Ok(snaps) => Ok(snaps->Array.get(0))
  }
}

// --- Sync state store (independent per provider) ---

let saveProviderSyncState = async (storage: t, state: providerSyncState): result<unit, Storage.storageError> => {
  switch await StorageBridge.InMemory.commitBatch(
    storage.db,
    [Stores.syncState],
    [putOp(Stores.syncState, state.providerId, SyncCodecs.encodeProviderSyncState(state))],
  ) {
  | Error(e) => Error(Storage.WriteFailed(e))
  | Ok(_) => Ok()
  }
}

let loadProviderSyncState = async (
  storage: t,
  ~providerId: string,
): result<option<providerSyncState>, Storage.storageError> => {
  switch await StorageBridge.InMemory.getItem(storage.db, Stores.syncState, providerId) {
  | Error(e) => Error(Storage.ReadFailed(e))
  | Ok(None) => Ok(None)
  | Ok(Some(json)) =>
    switch SyncCodecs.decodeProviderSyncState(json) {
    | Error(msg) => Error(Storage.DecodeFailed(msg))
    | Ok(state) => Ok(Some(state))
    }
  }
}

// --- Conflicts store ---

let saveConflict = async (storage: t, conflict: conflictRecord): result<unit, Storage.storageError> => {
  switch await StorageBridge.InMemory.commitBatch(
    storage.db,
    [Stores.conflicts],
    [putOp(Stores.conflicts, conflict.id, SyncCodecs.encodeConflict(conflict))],
  ) {
  | Error(e) => Error(Storage.WriteFailed(e))
  | Ok(_) => Ok()
  }
}

let loadConflicts = async (storage: t): result<array<conflictRecord>, Storage.storageError> => {
  switch await StorageBridge.InMemory.getAll(storage.db, Stores.conflicts) {
  | Error(e) => Error(Storage.ReadFailed(e))
  | Ok(items) =>
    let out = []
    items->Array.forEach(pair =>
      switch pair {
      | (_key, value) =>
        switch SyncCodecs.decodeConflict(value) {
        | Ok(c) => Array.push(out, c)
        | Error(_) => ()
        }
      },
    )
    Ok(out)
  }
}

let loadOpenConflicts = async (storage: t): result<array<conflictRecord>, Storage.storageError> => {
  switch await loadConflicts(storage) {
  | Error(e) => Error(e)
  | Ok(cs) => Ok(cs->Array.filter(c => c.status == Open))
  }
}

// --- Journal replay helper ---

let replayWorkspace = async (storage: t): result<SyncJournal.replayState, Storage.storageError> => {
  switch (await loadLatestSnapshot(storage), await loadAllOperations(storage)) {
  | (Error(e), _) | (_, Error(e)) => Error(e)
  | (Ok(snapshot), Ok(operations)) =>
    let report = SyncJournal.restoreFromSnapshotOrReplay(~snapshot, ~operations)
    Ok(report.state)
  }
}
