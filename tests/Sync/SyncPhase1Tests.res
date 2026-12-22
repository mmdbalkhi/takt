// Phase 1 Sync Architecture tests: identity, OperationId, fractional positions,
// field-level patches, tombstones/restore, unknown-op preservation, snapshots with
// corrupt-snapshot fallback, idempotent replay, v1->v2 migration, and atomic
// single-transaction sequence allocation.

open SyncTypes

let passed = ref(0)
let failed = ref(0)

let assertTrue = (name: string, cond: bool, detail: string) =>
  if cond {
    passed := passed.contents + 1
    Console.log(`PASS: ${name}`)
  } else {
    failed := failed.contents + 1
    Console.error(`FAIL: ${name} — ${detail}`)
  }

let makeSampleTask = (~id: string, ~title: string, ~sortOrder: int=0): Types.task => {
  id,
  title,
  description: "Initial desc",
  projectId: Some("proj-1"),
  planId: None,
  planStepId: None,
  status: Types.Todo,
  priority: Types.Medium,
  scheduledDate: Some({year: 2026, month: 12, day: 20}),
  dueDate: None,
  estimatedMinutes: Some(30),
  tags: ["sync"],
  checklist: [],
  recurrence: Types.NoRepeat,
  sortOrder,
  createdAt: 1700000000000.0,
  updatedAt: 1700000000000.0,
  completedAt: None,
}

let runPure = () => {
  // 1. DeviceId & OperationId validation
  let devAStr = "11111111-1111-4111-8111-111111111111"
  let devBStr = "22222222-2222-4222-8222-222222222222"
  let devA = DeviceId.fromString(devAStr)->Result.getOrThrow
  let devB = DeviceId.fromString(devBStr)->Result.getOrThrow

  assertTrue(
    "DeviceId accepts valid UUID and normalizes lowercase",
    DeviceId.toString(DeviceId.fromString("AAAAAAAA-BBBB-4CCC-8DDD-EEEEEEEEEEEE")->Result.getOrThrow) ==
      "aaaaaaaa-bbbb-4ccc-8ddd-eeeeeeeeeeee",
    "UUID normalization failed",
  )
  assertTrue(
    "DeviceId rejects colons and empty strings",
    Result.isError(DeviceId.fromString("")) &&
    Result.isError(DeviceId.fromString("11111111-1111-4111-8111:111111111111")) &&
    Result.isError(DeviceId.fromString("not-a-uuid")),
    "expected invalid DeviceId rejections",
  )

  let op1 = OperationId.make(~deviceId=devA, ~sequence=1)->Result.getOrThrow
  let op1Str = OperationId.toString(op1)
  assertTrue(
    "OperationId formats as <device_id>:<sequence> and round-trips",
    op1Str == `${devAStr}:1` &&
    switch OperationId.parse(op1Str) {
    | Ok(parsed) => OperationId.equals(parsed, op1)
    | Error(_) => false
    },
    `got ${op1Str}`,
  )
  assertTrue(
    "OperationId rejects sequence <= 0 and non-canonical sequences",
    Result.isError(OperationId.make(~deviceId=devA, ~sequence=0)) &&
    Result.isError(OperationId.parse(`${devAStr}:01`)) &&
    Result.isError(OperationId.parse(`${devAStr}:abc`)),
    "expected OperationId rejection",
  )

  // 2. Fractional position model (independent ordering)
  let initial = Position.initialList(5)
  let strictlyOrdered = ref(true)
  for i in 0 to Array.length(initial) - 2 {
    if Position.compare(initial->Array.getUnsafe(i), initial->Array.getUnsafe(i + 1)) != Ordering.less {
      strictlyOrdered := false
    }
  }
  assertTrue(
    "Position.initialList creates strictly ascending keys",
    Array.length(initial) == 5 && strictlyOrdered.contents,
    "initial positions not strictly ascending",
  )

  // 50 repeated tight midpoint insertions between initial[1] and initial[2]
  let low = ref(initial->Array.getUnsafe(1))
  let high = initial->Array.getUnsafe(2)
  let allBetweenOk = ref(true)
  for _ in 0 to 49 {
    switch Position.between(Some(low.contents), Some(high)) {
    | Error(_) => allBetweenOk := false
    | Ok(mid) =>
      if (
        !Position.isValid(mid) ||
        Position.compare(low.contents, mid) != Ordering.less ||
        Position.compare(mid, high) != Ordering.less
      ) {
        allBetweenOk := false
      }
      low := mid
    }
  }
  assertTrue(
    "Position.between handles 50 consecutive tight midpoint inserts cleanly",
    allBetweenOk.contents,
    "tight midpoint ordering invariant violated",
  )

  let beforeFirst = Position.between(None, Some(initial->Array.getUnsafe(0)))->Result.getOrThrow
  assertTrue(
    "Position.between inserts strictly before minimum key",
    Position.isValid(beforeFirst) &&
    Position.compare(beforeFirst, initial->Array.getUnsafe(0)) == Ordering.less,
    `got ${beforeFirst} vs ${initial->Array.getUnsafe(0)}`,
  )

  let legacyOk = ref(true)
  for i in 0 to 130 {
    let a = Position.fromLegacySortOrder(i)
    let b = Position.fromLegacySortOrder(i + 1)
    if !Position.isValid(a) || !Position.isValid(b) || Position.compare(a, b) != Ordering.less {
      legacyOk := false
    }
  }
  assertTrue(
    "Position.fromLegacySortOrder is strictly monotonic across base-62 rollover (0..130)",
    legacyOk.contents,
    "legacy sortOrder mapping violated monotonicity",
  )

  // 3. Semantic operations, field-level patches, disjoint merge, tombstones, restore, reorder, move
  let t1 = makeSampleTask(~id="t-1", ~title="Original", ~sortOrder=0)
  let t2 = makeSampleTask(~id="t-2", ~title="Second", ~sortOrder=1)

  let mkOp = (deviceId: DeviceId.t, seq: int, ts: float, payload: operationPayload, vv: versionVector): journalOperation => {
    id: OperationId.make(~deviceId, ~sequence=seq)->Result.getOrThrow,
    deviceId,
    sequence: seq,
    protocolVersion: currentProtocolVersion,
    schemaVersion: currentSyncSchemaVersion,
    timestamp: ts,
    causalContext: vv,
    payload,
    unknownFields: None,
  }

  let vv0 = SyncCausality.VersionVector.empty()
  let opCreate1 = mkOp(
    devA,
    1,
    1000.0,
    EntityCreate({
      entityKind: TaskEntity,
      entityId: "t-1",
      data: Codecs.encodeTask(t1),
      position: Some("V"),
      containerKey: Some("date:2026-12-20"),
    }),
    vv0,
  )
  let opCreate2 = mkOp(
    devA,
    2,
    1001.0,
    EntityCreate({
      entityKind: TaskEntity,
      entityId: "t-2",
      data: Codecs.encodeTask(t2),
      position: Some("k"),
      containerKey: Some("date:2026-12-20"),
    }),
    SyncCausality.VersionVector.set(vv0, devA, 1),
  )
  // Disjoint patch from devA (title only) and devB (clear projectId + change priority)
  let opPatchA = mkOp(
    devA,
    3,
    1010.0,
    EntityUpdate({
      entityKind: TaskEntity,
      entityId: "t-1",
      patch: TaskPatch({...emptyTaskPatch, title: Set("Edited on A")}),
    }),
    SyncCausality.VersionVector.set(vv0, devA, 2),
  )
  let opPatchB = mkOp(
    devB,
    1,
    1011.0,
    EntityUpdate({
      entityKind: TaskEntity,
      entityId: "t-1",
      patch: TaskPatch({...emptyTaskPatch, priority: Set(Types.Urgent), projectId: Set(None)}),
    }),
    SyncCausality.VersionVector.set(vv0, devA, 2),
  )
  // Reorder t-2 before t-1 (ONLY touches t-2's position, not t-1!)
  let opReorder = mkOp(
    devA,
    4,
    1020.0,
    EntityReorder({
      entityKind: TaskEntity,
      entityId: "t-2",
      containerKey: "date:2026-12-20",
      position: "F",
    }),
    SyncCausality.VersionVector.set(vv0, devA, 3),
  )
  // Move t-1 to a different date container
  let opMove = mkOp(
    devA,
    5,
    1030.0,
    EntityMove({
      entityKind: TaskEntity,
      entityId: "t-1",
      fromContainer: Some("date:2026-12-20"),
      toContainer: Some("date:2026-12-25"),
      position: Some("V"),
    }),
    SyncCausality.VersionVector.set(vv0, devA, 4),
  )
  // Unknown future op (must be preserved verbatim, never dropped!)
  let futureOp = mkOp(
    devB,
    2,
    1040.0,
    UnknownOperation({
      opType: "entity.annotate_v99",
      entityKind: Some("task"),
      entityId: Some("t-1"),
      rawPayload: JSON.Encode.object(Dict.fromArray([("note", JSON.Encode.string("future"))])),
    }),
    SyncCausality.VersionVector.set(vv0, devB, 1),
  )

  let ops = [opCreate1, opCreate2, opPatchA, opPatchB, opReorder, opMove, futureOp]
  let (st1, errs1) = SyncJournal.replay(ops)
  let replayedT1 = Map.get(st1.tasks, "t-1")
  let ordered = SyncJournal.liveTasks(st1)

  assertTrue(
    "Disjoint field-level patches preserve both edits and explicit null clear",
    Array.length(errs1) == 0 &&
    switch replayedT1 {
    | Some(t) =>
      t.title == "Edited on A" &&
      t.priority == Types.Urgent &&
      Option.isNone(t.projectId) &&
      t.description == "Initial desc" &&
      t.scheduledDate == Some({year: 2026, month: 12, day: 25})
    | None => false
    },
    "field-level patch merge mismatch",
  )

  assertTrue(
    "entity.reorder moves single item without rewriting sibling positions",
    Array.length(ordered) == 2 &&
    (ordered->Array.getUnsafe(0)).id == "t-2" &&
    (ordered->Array.getUnsafe(1)).id == "t-1" &&
    SyncJournal.getPosition(st1, TaskEntity, "t-2") ==
      Some({containerKey: "date:2026-12-20", position: "F"}) &&
    SyncJournal.getPosition(st1, TaskEntity, "t-1") ==
      Some({containerKey: "date:2026-12-25", position: "V"}),
    "independent position ordering mismatch",
  )

  assertTrue(
    "Unknown future operation is preserved during replay and codec round-trip",
    Array.length(st1.unknownOperations) == 1 &&
    switch SyncCodecs.decodeJournalOperation(SyncCodecs.encodeJournalOperation(futureOp)) {
    | Ok(decoded) => operationTypeString(decoded.payload) == "entity.annotate_v99"
    | Error(_) => false
    },
    "future operation was lost",
  )

  // Unknown top-level field preservation
  let withExtraField: journalOperation = {
    ...opPatchA,
    unknownFields: Some(Dict.fromArray([("futureHeader", JSON.Encode.string("keep-me"))])),
  }
  let extraRoundTrip = SyncCodecs.decodeJournalOperation(
    SyncCodecs.encodeJournalOperation(withExtraField),
  )
  assertTrue(
    "Unknown top-level fields survive journal codec round-trip",
    switch extraRoundTrip {
    | Ok(dec) =>
      switch dec.unknownFields {
      | Some(dict) =>
        Dict.get(dict, "futureHeader")->Option.flatMap(JSON.Decode.string) == Some("keep-me")
      | None => false
      }
    | Error(_) => false
    },
    "unknownFields dropped",
  )

  // Idempotent replay
  let (st2, _) = SyncJournal.replay(~baseState=Some(st1), ops)
  assertTrue(
    "Replaying already-applied operations is strictly idempotent",
    Array.length(SyncJournal.liveTasks(st2)) == 2 &&
    Array.length(st2.unknownOperations) == 1 &&
    Set.size(st2.appliedOpIds) == Set.size(st1.appliedOpIds),
    "idempotent replay duplicated state",
  )

  // Tombstone delete & restore
  let opDel = mkOp(
    devA,
    6,
    1050.0,
    EntityDelete({entityKind: TaskEntity, entityId: "t-1", reason: Some("user deleted")}),
    SyncCausality.VersionVector.set(vv0, devA, 5),
  )
  let (stDel, _) = SyncJournal.replay(Array.concat(ops, [opDel]))
  assertTrue(
    "entity.delete records tombstone and hides entity from liveTasks",
    SyncJournal.isEntityDeleted(stDel, TaskEntity, "t-1") &&
    Array.length(SyncJournal.liveTasks(stDel)) == 1 &&
    Option.isSome(Map.get(stDel.tombstones, entityCompositeKey(TaskEntity, "t-1"))),
    "tombstone delete failed",
  )

  let opRestore = mkOp(
    devA,
    7,
    1060.0,
    EntityRestore({entityKind: TaskEntity, entityId: "t-1"}),
    SyncCausality.VersionVector.set(vv0, devA, 6),
  )
  let (stRestored, _) = SyncJournal.replay(Array.concat(ops, [opDel, opRestore]))
  assertTrue(
    "entity.restore revives tombstoned entity while keeping tombstone history",
    !SyncJournal.isEntityDeleted(stRestored, TaskEntity, "t-1") &&
    Array.length(SyncJournal.liveTasks(stRestored)) == 2 &&
    switch Map.get(stRestored.tombstones, entityCompositeKey(TaskEntity, "t-1")) {
    | Some(tb) => tb.restoredBy == Some(opRestore.id)
    | None => false
    },
    "entity restore failed",
  )

  // 4. Snapshot verification & corrupt snapshot fallback
  let validSnap = SyncJournal.buildSnapshot(st1, ~id="snap-1", ~now=1100.0)
  let fromSnap = SyncJournal.restoreFromSnapshotOrReplay(
    ~snapshot=Some(validSnap),
    ~operations=[opDel],
  )
  assertTrue(
    "Valid snapshot accelerates replay and applies journal tail",
    fromSnap.usedSnapshot &&
    Option.isNone(fromSnap.snapshotFallbackReason) &&
    SyncJournal.isEntityDeleted(fromSnap.state, TaskEntity, "t-1"),
    "valid snapshot restore failed",
  )

  let corruptSnap: snapshot = {...validSnap, checksum: "fnv1a64:0000000000000000"}
  let fallback = SyncJournal.restoreFromSnapshotOrReplay(
    ~snapshot=Some(corruptSnap),
    ~operations=Array.concat(ops, [opDel]),
  )
  assertTrue(
    "Corrupt snapshot triggers automatic fallback to full journal replay",
    !fallback.usedSnapshot &&
    Option.isSome(fallback.snapshotFallbackReason) &&
    Array.length(SyncJournal.liveTasks(fallback.state)) == 1 &&
    SyncJournal.isEntityDeleted(fallback.state, TaskEntity, "t-1"),
    "corrupt snapshot fallback failed",
  )

  // 5. VersionVector causality checks
  let vA = SyncCausality.VersionVector.set(vv0, devA, 2)
  let vB = SyncCausality.VersionVector.set(vv0, devB, 1)
  let vMerged = SyncCausality.VersionVector.merge(vA, vB)
  assertTrue(
    "VersionVector distinguishes causal precedence from concurrency",
    SyncCausality.VersionVector.areConcurrent(vA, vB) &&
    SyncCausality.VersionVector.happensBefore(vA, vMerged) &&
    SyncCausality.VersionVector.happensBefore(vB, vMerged) &&
    !SyncCausality.VersionVector.isEqual(vA, vB) &&
    SyncCausality.VersionVector.pendingOperationCount(~observed=vMerged, ~acknowledged=vA) == 1,
    "VersionVector invariants failed",
  )

  // 6. Phase 5 Localhost loopback validation sanity check
  assertTrue(
    "LocalhostProvider rejects non-loopback host and accepts 127.0.0.1",
    Result.isOk(
      SyncRemoteContracts.validateLocalhostConfig({
        providerId: "local",
        baseUrl: "http://127.0.0.1:4190",
        allowedOrigins: ["https://www.mmdbalkhi.ir"],
        scopedToken: "tok-123",
        enablePnaHeader: true,
        maxRequestBytes: 1024 * 1024,
      }),
    ) &&
    Result.isError(
      SyncRemoteContracts.validateLocalhostConfig({
        providerId: "bad",
        baseUrl: "http://0.0.0.0:4190",
        allowedOrigins: ["https://www.mmdbalkhi.ir"],
        scopedToken: "tok-123",
        enablePnaHeader: true,
        maxRequestBytes: 1024 * 1024,
      }),
    ) &&
    Result.isError(
      SyncRemoteContracts.validateLocalhostConfig({
        providerId: "bad2",
        baseUrl: "https://example.com",
        allowedOrigins: ["https://www.mmdbalkhi.ir"],
        scopedToken: "tok-123",
        enablePnaHeader: false,
        maxRequestBytes: 1024 * 1024,
      }),
    ),
    "localhost validation failed",
  )
}

let runIndexedDb = async () => {
  // 1. Upgrade migration test: v1 DB with real data -> v2 adds 6 sync stores without data loss
  let migDbName = "yatl_test_v1_to_v2_migration"
  let _ = await IndexedDB.deleteDatabase(migDbName)
  let v1Db = await IndexedDB.openDatabase(migDbName, 1, (db, tx, oldVersion, _newVersion) => {
    if oldVersion < 1 {
      Migrations.v1Stores->Array.forEach(spec => {
        IndexedDB.ensureObjectStore(db, tx, spec.name, spec.keyPath, spec.indexes)
      })
    }
  })
  let legacyTask = makeSampleTask(~id="legacy-t1", ~title="Pre-migration task")
  await IndexedDB.commitBatch(
    v1Db,
    [Migrations.Stores.tasks],
    [IndexedDB.putOp(Migrations.Stores.tasks, Codecs.encodeTask(legacyTask))],
  )
  IndexedDB.closeDatabase(v1Db)

  switch await Storage.openStore(~dbName=migDbName) {
  | Error(e) =>
    assertTrue("Upgrade v1 -> v2 opens cleanly", false, Storage.storageErrorToString(e))
  | Ok(v2Store) =>
    let loadedTask = await Storage.getTaskById(v2Store, "legacy-t1")
    let opsRes = await SyncStorage.loadAllOperations(v2Store)
    let snapsRes = await SyncStorage.loadAllSnapshots(v2Store)
    let devsRes = await SyncStorage.listDevices(v2Store)
    let syncRes = await SyncStorage.loadAllProviderSyncStates(v2Store)
    let confRes = await SyncStorage.loadConflicts(v2Store)
    let setRes = await SyncStorage.loadSetting(v2Store, ~key="missing")
    assertTrue(
      "v1 -> v2 migration preserves existing tasks and initializes all 6 sync stores",
      switch loadedTask {
      | Ok(Some(t)) => t.title == "Pre-migration task"
      | _ => false
      } &&
      Result.isOk(opsRes) &&
      Result.isOk(snapsRes) &&
      Result.isOk(devsRes) &&
      Result.isOk(syncRes) &&
      Result.isOk(confRes) &&
      setRes == Ok(None),
      "v1 -> v2 migration check failed",
    )
    Storage.close(v2Store)
  }

  // 2. Persistent DeviceId, rename decoupled from identity, atomic sequence allocation
  let dbName = "yatl_test_sync_phase1"
  let _ = await IndexedDB.deleteDatabase(dbName)
  switch await Storage.openStore(~dbName) {
  | Error(e) =>
    assertTrue("Open Phase 1 sync test DB", false, Storage.storageErrorToString(e))
  | Ok(store) =>
    let fixedUuid = "33333333-3333-4333-8333-333333333333"
    let devRes = await SyncStorage.ensureLocalDevice(
      store,
      ~displayName="Laptop",
      ~generateUuid=() => fixedUuid,
      ~now=1700000000000.0,
    )
    let devRes2 = await SyncStorage.ensureLocalDevice(
      store,
      ~displayName="Different Name Should Not Override",
      ~generateUuid=() => "99999999-9999-4999-8999-999999999999",
      ~now=1700000001000.0,
    )
    let device = devRes->Result.getOrThrow
    let device2 = devRes2->Result.getOrThrow
    assertTrue(
      "ensureLocalDevice persists UUID across repeated calls",
      DeviceId.equals(device.id, device2.id) &&
      DeviceId.toString(device.id) == fixedUuid &&
      device2.displayName == "Laptop",
      "device identity did not persist",
    )

    // Atomic concurrent local appends -> strictly unique contiguous sequences 1..5
    let concurrentTasks = [1, 2, 3, 4, 5]->Array.map(i =>
      makeSampleTask(~id=`conc-${Int.toString(i)}`, ~title=`Concurrent ${Int.toString(i)}`)
    )
    let results = await Promise.all(
      concurrentTasks->Array.map(task =>
        SyncStorage.appendLocalOperation(
          store,
          ~deviceId=device.id,
          ~causalContext=SyncCausality.VersionVector.empty(),
          ~payload=EntityCreate({
            entityKind: TaskEntity,
            entityId: task.id,
            data: Codecs.encodeTask(task),
            position: Some(Position.fromLegacySortOrder(0)),
            containerKey: Some("date:2026-12-20"),
          }),
          ~stateOps=[IndexedDB.putOp(Migrations.Stores.tasks, Codecs.encodeTask(task))],
          ~timestamp=1700000002000.0,
        )
      ),
    )
    let seqs = results->Array.filterMap(r =>
      switch r {
      | Ok(op) => Some(op.sequence)
      | Error(_) => None
      }
    )
    seqs->Array.sort(Int.compare)
    let seqExact =
      Array.length(seqs) == 5 &&
      seqs->Array.everyWithIndex((s, idx) => s == idx + 1)
    assertTrue(
      "Concurrent local appends allocate strictly unique sequences 1..5 atomically",
      seqExact,
      `got sequences ${Array.join(seqs->Array.map(s => Int.toString(s)), ",")}`,
    )

    // Rename device preserves identity and lastKnownSequence
    let renamed =
      (await SyncStorage.renameDevice(
        store,
        ~deviceId=device.id,
        ~displayName="Workstation",
        ~now=1700000003000.0,
      ))->Result.getOrThrow
    assertTrue(
      "Renaming device preserves DeviceId and lastKnownSequence",
      DeviceId.equals(renamed.id, device.id) &&
      renamed.displayName == "Workstation" &&
      renamed.lastKnownSequence == 5,
      `got name=${renamed.displayName}, seq=${Int.toString(renamed.lastKnownSequence)}`,
    )

    // Rollback atomicity: force an error in stateOps (duplicate add) and verify
    // sequence counter, journal length, and tasks store are unchanged.
    let failingTask = makeSampleTask(~id="conc-1", ~title="Should rollback")
    let failRes = await SyncStorage.appendLocalOperation(
      store,
      ~deviceId=device.id,
      ~causalContext=SyncCausality.VersionVector.empty(),
      ~payload=EntityCreate({
        entityKind: TaskEntity,
        entityId: "conc-rollback",
        data: Codecs.encodeTask(failingTask),
        position: None,
        containerKey: None,
      }),
      ~stateOps=[IndexedDB.addOp(Migrations.Stores.tasks, Codecs.encodeTask(failingTask))],
      ~timestamp=1700000004000.0,
    )
    let seqAfterFail = await SyncStorage.getLocalSequence(store)
    let opsAfterFail = await SyncStorage.loadAllOperations(store)
    assertTrue(
      "Failed state write rolls back sequence counter and journal append atomically",
      Result.isError(failRes) &&
      seqAfterFail == Ok(5) &&
      switch opsAfterFail {
      | Ok(arr) => Array.length(arr) == 5
      | Error(_) => false
      },
      "transaction did not roll back atomically",
    )

    // Delete op appends tombstone op WITHOUT removing prior create op
    let _ = await SyncStorage.appendLocalOperation(
      store,
      ~deviceId=device.id,
      ~causalContext=SyncCausality.VersionVector.set(
        SyncCausality.VersionVector.empty(),
        device.id,
        5,
      ),
      ~payload=EntityDelete({
        entityKind: TaskEntity,
        entityId: "conc-2",
        reason: Some("removed"),
      }),
      ~stateOps=[IndexedDB.deleteOp(Migrations.Stores.tasks, "conc-2")],
      ~timestamp=1700000005000.0,
    )
    let entityOps = (await SyncStorage.loadOperationsForEntity(store, ~entityId="conc-2"))->Result.getOr([])
    assertTrue(
      "Entity delete keeps prior create op in append-only journal",
      Array.length(entityOps) == 2 &&
      operationTypeString((entityOps->Array.getUnsafe(0)).payload) == "entity.create" &&
      operationTypeString((entityOps->Array.getUnsafe(1)).payload) == "entity.delete",
      `got ${Int.toString(Array.length(entityOps))} ops for conc-2`,
    )

    // Save snapshot, provider sync_state, conflict record, and reload after close/reopen
    let replayed = (await SyncStorage.replayWorkspace(store))->Result.getOrThrow
    let snap = SyncJournal.buildSnapshot(replayed, ~id="snap-latest", ~now=1700000006000.0)
    let _ = await SyncStorage.saveSnapshot(store, snap)

    let pState: providerSyncState = {
      providerId: "webdav-primary",
      observedVector: SyncCausality.VersionVector.set(SyncCausality.VersionVector.empty(), device.id, 6),
      acknowledgedVector: SyncCausality.VersionVector.set(SyncCausality.VersionVector.empty(), device.id, 4),
      lastSuccessfulSync: Some(1700000005500.0),
      status: Idle,
      lastError: None,
      cursor: Some("etag-abc"),
    }
    let _ = await SyncStorage.saveProviderSyncState(store, pState)

    let opId1 = OperationId.make(~deviceId=device.id, ~sequence=1)->Result.getOrThrow
    let opId2 = OperationId.make(~deviceId=device.id, ~sequence=2)->Result.getOrThrow
    let conflict: conflictRecord = {
      id: "cf-1",
      entityKind: TaskEntity,
      entityId: "conc-1",
      kind: ConcurrentSameField({field: "title"}),
      localOpId: opId1,
      remoteOpId: opId2,
      localValue: Some(JSON.Encode.string("Local title")),
      remoteValue: Some(JSON.Encode.string("Remote title")),
      status: Open,
      detectedAt: 1700000006100.0,
      resolvedAt: None,
      resolutionOpId: None,
    }
    let _ = await SyncStorage.saveConflict(store, conflict)

    Storage.close(store)

    // Reopen and verify every store survived reload cleanly
    switch await Storage.openStore(~dbName) {
    | Error(e) =>
      assertTrue("Reopen Phase 1 sync DB after reload", false, Storage.storageErrorToString(e))
    | Ok(reopened) =>
      let report = (await SyncStorage.replayWorkspaceWithReport(reopened))->Result.getOrThrow
      let loadedPState = (await SyncStorage.loadProviderSyncState(reopened, ~providerId="webdav-primary"))->Result.getOrThrow
      let openConflicts = (await SyncStorage.loadOpenConflicts(reopened))->Result.getOr([])
      let localSeq = (await SyncStorage.getLocalSequence(reopened))->Result.getOr(0)
      assertTrue(
        "Snapshot, replay, sync_state, open conflicts, and clock survive reload",
        report.usedSnapshot &&
        Array.length(SyncJournal.liveTasks(report.state)) == 4 &&
        SyncJournal.isEntityDeleted(report.state, TaskEntity, "conc-2") &&
        localSeq == 6 &&
        switch loadedPState {
        | Some(ps) =>
          ps.providerId == "webdav-primary" &&
          SyncCausality.VersionVector.pendingOperationCount(
            ~observed=ps.observedVector,
            ~acknowledged=ps.acknowledgedVector,
          ) == 2
        | None => false
        } &&
        Array.length(openConflicts) == 1 &&
        (openConflicts->Array.getUnsafe(0)).id == "cf-1",
        "reload verification failed",
      )
      Storage.close(reopened)
    }
  }
}

let run = async () => {
  passed := 0
  failed := 0
  runPure()
  await runIndexedDb()
  {"passed": passed.contents, "failed": failed.contents}
}
