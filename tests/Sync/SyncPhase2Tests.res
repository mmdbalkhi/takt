// Phase 2 Sync Engine & Causality tests:
// - Out-of-order sequence gap buffering & automatic release
// - Malformed payload quarantine & reporting (without wiping local data)
// - Disjoint field auto-merge vs. causally newer update vs. concurrent same-field conflict
// - Delete-vs-edit tombstone preservation + explicit conflict recording + resolution emitting new op
// - Duplicate batch idempotency
// - Per-provider lock serialization, local writes unblocked during sync, and failed/aborted sync
//   never advancing acknowledgedVector or lastSuccessfulSync
// - 3-device randomized network-partition convergence test against a pure reference model

open SyncTypes
open SyncCausality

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

let devAUuid = "aaaa0000-0000-4000-8000-000000000001"
let devBUuid = "bbbb0000-0000-4000-8000-000000000002"
let devCUuid = "cccc0000-0000-4000-8000-000000000003"

let makeTask = (~id: string, ~title: string, ~desc: string="base", ~priority: Types.priority=Types.Medium): Types.task => {
  id,
  title,
  description: desc,
  projectId: Some("proj-1"),
  planId: None,
  planStepId: None,
  status: Types.Todo,
  priority,
  scheduledDate: Some({year: 2026, month: 12, day: 20}),
  dueDate: None,
  estimatedMinutes: Some(30),
  tags: [],
  checklist: [],
  recurrence: Types.NoRepeat,
  sortOrder: 0,
  createdAt: 1700000000000.0,
  updatedAt: 1700000000000.0,
  completedAt: None,
}

let mkRemoteOp = (
  ~deviceId: DeviceId.t,
  ~sequence: int,
  ~causalContext: versionVector,
  ~payload: operationPayload,
  ~timestamp: float,
): journalOperation => {
  id: OperationId.make(~deviceId, ~sequence)->Result.getOrThrow,
  deviceId,
  sequence,
  protocolVersion: currentProtocolVersion,
  schemaVersion: currentSyncSchemaVersion,
  timestamp,
  causalContext,
  payload,
  unknownFields: None,
}

// Deterministic LCG PRNG (reproducible seed across every run).
let makeRng = (seed: int) => {
  let state = ref(seed)
  () => {
    let next = mod(state.contents * 1103515245 + 12345, 2147483647)
    let positive = next < 0 ? -next : next
    state := positive
    state.contents
  }
}

let openFreshEngine = async (dbName: string, devUuid: string): (Storage.t, SyncEngine.t, DeviceId.t) => {
  let _ = await IndexedDB.deleteDatabase(dbName)
  let store = (await Storage.openStore(~dbName))->Result.getOrThrow
  let dev =
    (await SyncStorage.ensureLocalDevice(
      store,
      ~displayName=`Device-${String.slice(devUuid, ~start=0, ~end=4)}`,
      ~generateUuid=() => devUuid,
      ~now=1700000000000.0,
    ))->Result.getOrThrow
  let engine = (await SyncEngine.hydrate(store, ~deviceId=dev.id))->Result.getOrThrow
  (store, engine, dev.id)
}

// Reference model for the 3-device partition convergence test:
// Given the complete set of all operations created across all devices, sort by
// canonical OperationId and compute the maximal causal frontier per (entity, field)
// plus deterministic tie-break value and tombstone presence.
let computeReferenceProjection = (allOps: array<journalOperation>): (
  Map.t<string, string>, // "taskId:field" -> deterministic winning JSON value
  Set.t<string>, // deleted entityIds (tombstones active)
  Set.t<string>, // canonical open conflict IDs
) => {
  let dotOf = (op: journalOperation) => VersionVector.set(op.causalContext, op.deviceId, op.sequence)
  let sorted = Array.copy(allOps)
  sorted->Array.sort((a, b) => OperationId.compare(a.id, b.id))

  let writesByField: Map.t<string, array<(OperationId.t, versionVector, JSON.t)>> = Map.make()
  let deletesByEntity: Map.t<string, array<(OperationId.t, versionVector)>> = Map.make()

  sorted->Array.forEach(op => {
    let dot = dotOf(op)
    switch op.payload {
    | EntityUpdate({entityKind: TaskEntity, entityId, patch}) =>
      SyncEngine.extractPatchFields(patch)->Array.forEach(((f, v)) => {
        let key = `${entityId}:${f}`
        let arr = Map.get(writesByField, key)->Option.getOr([])
        let filtered = arr->Array.filter(((_, wDot, _)) => !VersionVector.happensBefore(wDot, dot))
        let dominated = filtered->Array.some(((_, wDot, _)) => VersionVector.happensBefore(dot, wDot))
        if !dominated {
          Map.set(writesByField, key, Array.concat(filtered, [(op.id, dot, v)]))
        }
      })
    | EntityDelete({entityKind: TaskEntity, entityId, _}) =>
      let arr = Map.get(deletesByEntity, entityId)->Option.getOr([])
      let filtered = arr->Array.filter(((_, dDot)) => !VersionVector.happensBefore(dDot, dot))
      Map.set(deletesByEntity, entityId, Array.concat(filtered, [(op.id, dot)]))
    | _ => ()
    }
  })

  let winners = Map.make()
  let conflictIds = Set.make()

  writesByField->Map.forEachWithKey((frontier, key) => {
    if Array.length(frontier) > 0 {
      let best = ref(frontier->Array.getUnsafe(0))
      for i in 1 to Array.length(frontier) - 1 {
        let cand = frontier->Array.getUnsafe(i)
        let (cId, _, _) = cand
        let (bId, _, _) = best.contents
        if OperationId.compare(cId, bId) == Ordering.greater {
          best := cand
        }
      }
      let (_, _, val) = best.contents
      Map.set(winners, key, JSON.stringify(val))

      // Record pairwise concurrent distinct-value conflicts.
      for i in 0 to Array.length(frontier) - 1 {
        for j in i + 1 to Array.length(frontier) - 1 {
          let (idA, _, valA) = frontier->Array.getUnsafe(i)
          let (idB, _, valB) = frontier->Array.getUnsafe(j)
          if JSON.stringify(valA) != JSON.stringify(valB) {
            let parts = String.split(key, ":")
            let eid = parts->Array.getUnsafe(0)
            let field = parts->Array.getUnsafe(1)
            let cid = SyncEngine.makeConflictId(
              ~entityKey=`task:${eid}`,
              ~kindKey=`field:${field}`,
              ~opA=idA,
              ~opB=idB,
            )
            Set.add(conflictIds, cid)
          }
        }
      }
    }
  })

  let deletedSet = Set.make()
  deletesByEntity->Map.forEachWithKey((dels, eid) => {
    if Array.length(dels) > 0 {
      Set.add(deletedSet, eid)
      dels->Array.forEach(((delId, delDot)) => {
        writesByField->Map.forEachWithKey((frontier, key) => {
          if String.startsWith(key, `${eid}:`) {
            frontier->Array.forEach(((wId, wDot, _)) => {
              if VersionVector.areConcurrent(delDot, wDot) {
                let cid = SyncEngine.makeConflictId(
                  ~entityKey=`task:${eid}`,
                  ~kindKey="delete_vs_edit",
                  ~opA=delId,
                  ~opB=wId,
                )
                Set.add(conflictIds, cid)
              }
            })
          }
        })
      })
    }
  })

  (winners, deletedSet, conflictIds)
}

let getTaskFieldJson = (task: Types.task, field: string): string =>
  switch JSON.Decode.object(Codecs.encodeTask(task)) {
  | Some(obj) => Dict.get(obj, field)->Option.mapOr("null", v => JSON.stringify(v))
  | None => "null"
  }

let run = async () => {
  passed := 0
  failed := 0

  let devB = DeviceId.fromString(devBUuid)->Result.getOrThrow

  // 1. Out-of-order sequence gap buffering & release + malformed payload quarantine
  let (s1, e1, _) = await openFreshEngine("yatl_p2_gap_buffer", devAUuid)
  let tBase = makeTask(~id="gap-t1", ~title="v1")
  let opB1 = mkRemoteOp(
    ~deviceId=devB,
    ~sequence=1,
    ~causalContext=VersionVector.empty(),
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "gap-t1",
      data: Codecs.encodeTask(tBase),
      position: Some("V"),
      containerKey: Some("date:2026-12-20"),
    }),
    ~timestamp=1000.0,
  )
  let opB2 = mkRemoteOp(
    ~deviceId=devB,
    ~sequence=2,
    ~causalContext=VersionVector.set(VersionVector.empty(), devB, 1),
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "gap-t1",
      patch: TaskPatch({...emptyTaskPatch, title: Set("v2")}),
    }),
    ~timestamp=1001.0,
  )
  let opB3 = mkRemoteOp(
    ~deviceId=devB,
    ~sequence=3,
    ~causalContext=VersionVector.set(VersionVector.empty(), devB, 2),
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "gap-t1",
      patch: TaskPatch({...emptyTaskPatch, title: Set("v3")}),
    }),
    ~timestamp=1002.0,
  )

  // Deliver B:3 then B:2 BEFORE B:1 arrives
  let r3 = await SyncEngine.ingestRemoteOperation(e1, opB3, ~now=1010.0)
  let r2 = await SyncEngine.ingestRemoteOperation(e1, opB2, ~now=1011.0)
  assertTrue(
    "Out-of-order sequences B:3 and B:2 are buffered until B:1 arrives",
    r3 == Ok(BufferedOutOfOrder({expectedSequence: 1, receivedSequence: 3})) &&
    r2 == Ok(BufferedOutOfOrder({expectedSequence: 1, receivedSequence: 2})) &&
    SyncEngine.bufferedCount(e1) == 2 &&
    Option.isNone(Map.get(e1.replayState.tasks, "gap-t1")),
    "gap buffering failed",
  )

  // Now deliver missing B:1 -> must automatically drain B:2 and B:3 in order!
  let r1 = await SyncEngine.ingestRemoteOperation(e1, opB1, ~now=1012.0)
  let taskAfterDrain = Map.get(e1.replayState.tasks, "gap-t1")
  assertTrue(
    "Closing gap with B:1 releases buffered B:2 and B:3 in sequence order",
    r1 == Ok(Applied) &&
    SyncEngine.bufferedCount(e1) == 0 &&
    VersionVector.get(e1.contiguousVector, devB) == 3 &&
    switch taskAfterDrain {
    | Some(t) => t.title == "v3"
    | None => false
    },
    "gap drain failed",
  )

  // Quarantine malformed raw JSON envelope without affecting valid data
  let badJson = JSON.Encode.object(Dict.fromArray([("corrupt", JSON.Encode.bool(true))]))
  let badReport = await SyncEngine.ingestRawJsonBatch(e1, [badJson], ~now=1015.0)
  let persistedQ = (await SyncStorage.loadQuarantinedEntries(s1))->Result.getOr([])
  assertTrue(
    "Malformed remote envelope is quarantined and reported without wiping local data",
    Array.length(badReport.quarantined) == 1 &&
    SyncEngine.quarantinedCount(e1) == 1 &&
    Array.length(persistedQ) == 1 &&
    Map.get(e1.replayState.tasks, "gap-t1")->Option.mapOr("", t => t.title) == "v3",
    "quarantine check failed",
  )
  Storage.close(s1)

  // 2. Disjoint field auto-merge vs. causally newer update vs. concurrent same-field conflict
  let (s2, e2, id2) = await openFreshEngine("yatl_p2_conflicts", devAUuid)
  let task2 = makeTask(~id="c-t1", ~title="Original", ~desc="Original desc", ~priority=Types.Low)
  let _ = await SyncEngine.appendLocalOperation(
    e2,
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "c-t1",
      data: Codecs.encodeTask(task2),
      position: Some("V"),
      containerKey: Some("date:2026-12-20"),
    }),
    ~timestamp=2000.0,
  )
  let baseCtx = VersionVector.set(VersionVector.empty(), id2, 1)

  // Local A edits description & title
  let _ = await SyncEngine.appendLocalOperation(
    e2,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "c-t1",
      patch: TaskPatch({...emptyTaskPatch, title: Set("A title"), description: Set("A desc")}),
    }),
    ~timestamp=2001.0,
  )

  // Remote B (based only on baseCtx {A:1}) edits priority (DISJOINT!) -> auto-merge
  let opDisjoint = mkRemoteOp(
    ~deviceId=devB,
    ~sequence=1,
    ~causalContext=baseCtx,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "c-t1",
      patch: TaskPatch({...emptyTaskPatch, priority: Set(Types.Urgent)}),
    }),
    ~timestamp=2002.0,
  )
  let disRes = await SyncEngine.ingestRemoteOperation(e2, opDisjoint, ~now=2003.0)
  let afterDisjoint = Map.get(e2.replayState.tasks, "c-t1")
  assertTrue(
    "Disjoint concurrent edit auto-merges without creating a conflict",
    disRes == Ok(AutoMergedDisjoint) &&
    Array.length(SyncEngine.getOpenConflicts(e2)) == 0 &&
    switch afterDisjoint {
    | Some(t) => t.title == "A title" && t.description == "A desc" && t.priority == Types.Urgent
    | None => false
    },
    "disjoint auto-merge failed",
  )

  // Remote B (based only on baseCtx {A:1}, concurrent with A:2!) edits title -> CONFLICT!
  let opSameField = mkRemoteOp(
    ~deviceId=devB,
    ~sequence=2,
    ~causalContext=VersionVector.set(baseCtx, devB, 1),
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "c-t1",
      patch: TaskPatch({...emptyTaskPatch, title: Set("B title")}),
    }),
    ~timestamp=2004.0,
  )
  let sameRes = await SyncEngine.ingestRemoteOperation(e2, opSameField, ~now=2005.0)
  let openConflicts = SyncEngine.getOpenConflicts(e2)
  let persistedConflicts = (await SyncStorage.loadOpenConflicts(s2))->Result.getOr([])
  assertTrue(
    "Concurrent same-field edit records explicit Open conflict in IndexedDB",
    switch sameRes {
    | Ok(ConflictRecorded(c)) => c.kind == ConcurrentSameField({field: "title"})
    | _ => false
    } &&
    Array.length(openConflicts) == 1 &&
    Array.length(persistedConflicts) == 1,
    "same-field conflict recording failed",
  )

  // Causally newer edit (knows both A:2 and B:2) applies cleanly without conflict
  let causalCtxNew = VersionVector.merge(
    VersionVector.set(VersionVector.empty(), id2, 2),
    VersionVector.set(VersionVector.empty(), devB, 2),
  )
  let opNewer = mkRemoteOp(
    ~deviceId=devB,
    ~sequence=3,
    ~causalContext=causalCtxNew,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "c-t1",
      patch: TaskPatch({...emptyTaskPatch, description: Set("Causally newer desc")}),
    }),
    ~timestamp=2006.0,
  )
  let _ = await SyncEngine.ingestRemoteOperation(e2, opNewer, ~now=2007.0)
  assertTrue(
    "Causally newer update applies cleanly without spurious conflict",
    Map.get(e2.replayState.tasks, "c-t1")->Option.mapOr("", t => t.description) ==
      "Causally newer desc" &&
    Array.length(SyncEngine.getOpenConflicts(e2)) == 1,
    "causally newer update failed",
  )

  // Resolve the Open conflict -> emits NEW journaled op (seq 3 on A) and marks conflict Resolved
  let conflictId = (openConflicts->Array.getUnsafe(0)).id
  let resOp = (await SyncEngine.resolveConflict(
    e2,
    ~conflictId,
    ~resolution=MergeFields(JSON.Encode.object(Dict.fromArray([("title", JSON.Encode.string("Merged A+B"))]))),
    ~now=2008.0,
  ))->Result.getOrThrow
  let opsCount = Array.length((await SyncStorage.loadAllOperations(s2))->Result.getOr([]))
  let openAfterResolve = SyncEngine.getOpenConflicts(e2)
  assertTrue(
    "Resolving conflict emits new dominating op and marks conflict Resolved without mutating history",
    resOp.sequence == 3 &&
    opsCount == 6 && // A:1, A:2, B:1, B:2, B:3, A:3
    Array.length(openAfterResolve) == 0 &&
    Map.get(e2.replayState.tasks, "c-t1")->Option.mapOr("", t => t.title) == "Merged A+B",
    `got seq=${Int.toString(resOp.sequence)}, opsCount=${Int.toString(opsCount)}, open=${Int.toString(Array.length(openAfterResolve))}`,
  )
  Storage.close(s2)

  // 3. Delete-vs-edit preserves tombstone and records explicit DeleteVsEdit conflict
  let (s3, e3, id3) = await openFreshEngine("yatl_p2_del_edit", devAUuid)
  let tDel = makeTask(~id="del-t1", ~title="Before delete")
  let _ = await SyncEngine.appendLocalOperation(
    e3,
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "del-t1",
      data: Codecs.encodeTask(tDel),
      position: Some("V"),
      containerKey: Some("date:2026-12-20"),
    }),
    ~timestamp=3000.0,
  )
  let ctxAfterCreate = VersionVector.set(VersionVector.empty(), id3, 1)
  // Local A deletes del-t1
  let _ = await SyncEngine.appendLocalOperation(
    e3,
    ~payload=EntityDelete({
      entityKind: TaskEntity,
      entityId: "del-t1",
      reason: Some("local delete"),
    }),
    ~timestamp=3001.0,
  )
  // Remote B (concurrent with delete!) edits del-t1 title
  let opEditVsDel = mkRemoteOp(
    ~deviceId=devB,
    ~sequence=1,
    ~causalContext=ctxAfterCreate,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "del-t1",
      patch: TaskPatch({...emptyTaskPatch, title: Set("Remote edit after delete")}),
    }),
    ~timestamp=3002.0,
  )
  let delEditRes = await SyncEngine.ingestRemoteOperation(e3, opEditVsDel, ~now=3003.0)
  let delConflicts = SyncEngine.getOpenConflicts(e3)
  assertTrue(
    "Delete-vs-edit preserves tombstone and records explicit DeleteVsEdit conflict",
    switch delEditRes {
    | Ok(ConflictRecorded(c)) => c.kind == DeleteVsEdit
    | _ => false
    } &&
    SyncJournal.isEntityDeleted(e3.replayState, TaskEntity, "del-t1") &&
    Array.length(SyncJournal.liveTasks(e3.replayState)) == 0 &&
    Array.length(delConflicts) == 1,
    "delete-vs-edit failed",
  )

  // Resolving DeleteVsEdit with RestoreEntity revives task with remote edit intact!
  let delConflictId = (delConflicts->Array.getUnsafe(0)).id
  let _ = await SyncEngine.resolveConflict(
    e3,
    ~conflictId=delConflictId,
    ~resolution=RestoreEntity,
    ~now=3004.0,
  )
  assertTrue(
    "Resolving DeleteVsEdit with RestoreEntity restores task cleanly",
    !SyncJournal.isEntityDeleted(e3.replayState, TaskEntity, "del-t1") &&
    Array.length(SyncJournal.liveTasks(e3.replayState)) == 1 &&
    Array.length(SyncEngine.getOpenConflicts(e3)) == 0,
    "restore resolution failed",
  )

  // Hydrate fresh engine from same DB to confirm reload durability
  let e3Reload = (await SyncEngine.hydrate(s3, ~deviceId=id3))->Result.getOrThrow
  assertTrue(
    "Hydrating SyncEngine after reload preserves state and resolved conflict status",
    !SyncJournal.isEntityDeleted(e3Reload.replayState, TaskEntity, "del-t1") &&
    Array.length(SyncEngine.getOpenConflicts(e3Reload)) == 0 &&
    Array.length(SyncEngine.getAllConflicts(e3Reload)) == 1,
    "hydrate after reload mismatch",
  )
  Storage.close(s3)

  // 4. Duplicate batch idempotency + per-provider lock + failed sync retry safety
  let (s4, e4, id4) = await openFreshEngine("yatl_p2_locks_retry", devAUuid)
  let tDup = makeTask(~id="dup-1", ~title="Dup task")
  let opD1 = mkRemoteOp(
    ~deviceId=devB,
    ~sequence=1,
    ~causalContext=VersionVector.empty(),
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "dup-1",
      data: Codecs.encodeTask(tDup),
      position: Some("V"),
      containerKey: Some("date:2026-12-20"),
    }),
    ~timestamp=4000.0,
  )
  let batch1 = await SyncEngine.ingestRemoteBatch(e4, [opD1, opD1, opD1], ~now=4001.0)
  let batch2 = await SyncEngine.ingestRemoteBatch(e4, [opD1], ~now=4002.0)
  let storedOpsCount = Array.length((await SyncStorage.loadAllOperations(s4))->Result.getOr([]))
  assertTrue(
    "Duplicate batch ingestion is strictly idempotent",
    batch1.applied == 1 &&
    batch1.duplicates == 2 &&
    batch2.duplicates == 1 &&
    storedOpsCount == 1,
    `applied=${Int.toString(batch1.applied)}, dups1=${Int.toString(batch1.duplicates)}, stored=${Int.toString(storedOpsCount)}`,
  )

  // Provider lock serializes concurrent syncs while allowing local writes!
  let releaseGate = ref(() => ())
  let gatePromise = Promise.make((resolve, _reject) => {
    releaseGate := () => resolve()
  })
  let firstSyncPromise = SyncEngine.runProviderSync(
    e4,
    ~providerId="webdav-1",
    ~now=4010.0,
    ~syncFn=async _ps => {
      await gatePromise
      Error("Simulated mid-sync network abort")
    },
  )

  // While webdav-1 is locked:
  // (a) Second sync on SAME provider returns LockBusy
  let secondAttempt = await SyncEngine.runProviderSync(
    e4,
    ~providerId="webdav-1",
    ~now=4011.0,
    ~syncFn=async _ps => Ok((VersionVector.empty(), None)),
  )
  // (b) Local journal write MUST SUCCEED immediately without blocking!
  let localDuringSync = await SyncEngine.appendLocalOperation(
    e4,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "dup-1",
      patch: TaskPatch({...emptyTaskPatch, title: Set("Edited during sync")}),
    }),
    ~timestamp=4012.0,
  )
  // Release first sync (which fails mid-sync)
  releaseGate.contents()
  let firstRes = await firstSyncPromise
  let stateAfterFail = (await SyncStorage.loadProviderSyncState(s4, ~providerId="webdav-1"))->Result.getOrThrow

  assertTrue(
    "Per-provider lock rejects concurrent sync, unblocks local writes, and keeps ack untouched on failure",
    SyncEngine.isProviderLocked(e4, ~providerId="webdav-1") == false &&
    switch secondAttempt {
    | Error(SyncEngine.LockBusy(_)) => true
    | _ => false
    } &&
    Result.isOk(localDuringSync) &&
    switch firstRes {
    | Error(SyncEngine.SyncFailed(_)) => true
    | _ => false
    } &&
    switch stateAfterFail {
    | Some(ps) =>
      Option.isNone(ps.lastSuccessfulSync) &&
      VersionVector.get(ps.acknowledgedVector, id4) == 0 &&
      Option.isSome(ps.lastError)
    | None => false
    },
    "provider lock or failed sync invariant violated",
  )

  // Retry succeeds -> advances acknowledgedVector and sets lastSuccessfulSync
  let retryAck = VersionVector.set(VersionVector.empty(), id4, 1)
  let retryRes = await SyncEngine.runProviderSync(
    e4,
    ~providerId="webdav-1",
    ~now=4020.0,
    ~syncFn=async _ps => Ok((retryAck, Some("etag-2"))),
  )
  assertTrue(
    "Retry after failed sync advances acknowledgedVector and clears error",
    switch retryRes {
    | Ok(ps) =>
      VersionVector.get(ps.acknowledgedVector, id4) == 1 &&
      ps.lastSuccessfulSync == Some(4020.0) &&
      Option.isNone(ps.lastError) &&
      ps.cursor == Some("etag-2")
    | Error(_) => false
    },
    "retry failed",
  )
  Storage.close(s4)

  // 5. Deterministic 3-device randomized network-partition convergence test vs. reference model
  let (sA, eA, idA) = await openFreshEngine("yatl_p2_conv_a", devAUuid)
  let (sB, eB, idB) = await openFreshEngine("yatl_p2_conv_b", devBUuid)
  let (sC, eC, idC) = await openFreshEngine("yatl_p2_conv_c", devCUuid)
  let engines = [eA, eB, eC]
  let ids = [idA, idB, idC]

  let rng = makeRng(424242)
  let allOps: array<journalOperation> = []
  let opsByDevice: array<array<journalOperation>> = [[], [], []]
  let taskIds = ["p-t1", "p-t2", "p-t3"]

  // Seed initial 3 tasks on Device A and propagate to B and C before partitioning.
  for i in 0 to Array.length(taskIds) - 1 {
    let tid = taskIds->Array.getUnsafe(i)
    let task = makeTask(~id=tid, ~title=`Init ${tid}`, ~desc=`Desc ${tid}`, ~priority=Types.Low)
    let op = (await SyncEngine.appendLocalOperation(
      eA,
      ~payload=EntityCreate({
        entityKind: TaskEntity,
        entityId: tid,
        data: Codecs.encodeTask(task),
        position: Some(Position.fromLegacySortOrder(i)),
        containerKey: Some("date:2026-12-20"),
      }),
      ~timestamp=5000.0 +. Int.toFloat(i),
    ))->Result.getOrThrow
    Array.push(allOps, op)
    Array.push(opsByDevice->Array.getUnsafe(0), op)
  }
  let _ = await SyncEngine.ingestRemoteBatch(eB, allOps, ~now=5010.0)
  let _ = await SyncEngine.ingestRemoteBatch(eC, allOps, ~now=5011.0)

  // Partition phase: 24 randomized concurrent ops across A, B, C with partial gossip & shuffling.
  let priorities = [Types.Low, Types.Medium, Types.High, Types.Urgent]
  let statuses = [Types.Todo, Types.InProgress, Types.Done]
  for step in 0 to 23 {
    let devIdx = mod(rng(), 3)
    let eng = engines->Array.getUnsafe(devIdx)
    let tid = taskIds->Array.getUnsafe(mod(rng(), 3))
    let action = mod(rng(), 5)
    let ts = 5100.0 +. Int.toFloat(step)

    let payload = switch action {
    | 0 =>
      EntityUpdate({
        entityKind: TaskEntity,
        entityId: tid,
        patch: TaskPatch({
          ...emptyTaskPatch,
          title: Set(`Title-${Int.toString(devIdx)}-${Int.toString(step)}`),
        }),
      })
    | 1 =>
      EntityUpdate({
        entityKind: TaskEntity,
        entityId: tid,
        patch: TaskPatch({
          ...emptyTaskPatch,
          description: Set(`Desc-${Int.toString(devIdx)}-${Int.toString(step)}`),
        }),
      })
    | 2 =>
      EntityUpdate({
        entityKind: TaskEntity,
        entityId: tid,
        patch: TaskPatch({
          ...emptyTaskPatch,
          priority: Set(priorities->Array.getUnsafe(mod(rng(), 4))),
        }),
      })
    | 3 =>
      EntityUpdate({
        entityKind: TaskEntity,
        entityId: tid,
        patch: TaskPatch({
          ...emptyTaskPatch,
          status: Set(statuses->Array.getUnsafe(mod(rng(), 3))),
        }),
      })
    | _ =>
      EntityDelete({
        entityKind: TaskEntity,
        entityId: tid,
        reason: Some(`del-${Int.toString(step)}`),
      })
    }

    let op = (await SyncEngine.appendLocalOperation(eng, ~payload, ~timestamp=ts))->Result.getOrThrow
    Array.push(allOps, op)
    Array.push(opsByDevice->Array.getUnsafe(devIdx), op)

    // Partial partition gossip: occasionally deliver a shuffled subset (with dupes!) to 1 peer.
    if mod(rng(), 3) == 0 {
      let targetIdx = mod(devIdx + 1 + mod(rng(), 2), 3)
      let targetEng = engines->Array.getUnsafe(targetIdx)
      let srcOps = opsByDevice->Array.getUnsafe(devIdx)
      if Array.length(srcOps) > 0 {
        let pick = srcOps->Array.getUnsafe(mod(rng(), Array.length(srcOps)))
        let _ = await SyncEngine.ingestRemoteBatch(targetEng, [op, pick], ~now=ts +. 0.5)
      }
    }
  }

  // Heal partition: shuffle entire op log differently for each replica and deliver in batches (with duplicates).
  let shuffleCopy = (arr: array<journalOperation>) => {
    let copy = Array.copy(arr)
    for i in Array.length(copy) - 1 downto 1 {
      let j = mod(rng(), i + 1)
      let tmp = copy->Array.getUnsafe(i)
      copy->Array.setUnsafe(i, copy->Array.getUnsafe(j))
      copy->Array.setUnsafe(j, tmp)
    }
    copy
  }

  let _ = await SyncEngine.ingestRemoteBatch(eA, shuffleCopy(allOps), ~now=6000.0)
  let _ = await SyncEngine.ingestRemoteBatch(eB, shuffleCopy(allOps), ~now=6001.0)
  let _ = await SyncEngine.ingestRemoteBatch(eC, shuffleCopy(allOps), ~now=6002.0)

  // Verify ALL 3 devices converged identically AND match the independent reference model!
  let (refWinners, refDeleted, refConflictIds) = computeReferenceProjection(allOps)
  let checkedFields = ["title", "description", "priority", "status"]

  let allMatchRef = ref(true)
  let mismatchDetail = ref("")

  for d in 0 to 2 {
    let eng = engines->Array.getUnsafe(d)
    if SyncEngine.bufferedCount(eng) != 0 {
      allMatchRef := false
      mismatchDetail := `device ${Int.toString(d)} still has ${Int.toString(SyncEngine.bufferedCount(eng))} buffered ops`
    }

    taskIds->Array.forEach(tid => {
      let isDel = SyncJournal.isEntityDeleted(eng.replayState, TaskEntity, tid)
      if isDel != Set.has(refDeleted, tid) {
        allMatchRef := false
        mismatchDetail := `device ${Int.toString(d)} tombstone mismatch for ${tid}`
      }
      switch Map.get(eng.replayState.tasks, tid) {
      | None =>
        allMatchRef := false
        mismatchDetail := `device ${Int.toString(d)} missing task ${tid}`
      | Some(task) =>
        checkedFields->Array.forEach(f => {
          switch Map.get(refWinners, `${tid}:${f}`) {
          | None => ()
          | Some(expectedJson) =>
            let actualJson = getTaskFieldJson(task, f)
            if actualJson != expectedJson {
              allMatchRef := false
              mismatchDetail := `device ${Int.toString(d)} ${tid}.${f}: got ${actualJson}, expected ${expectedJson}`
            }
          }
        })
      }
    })

    let engConflictIds = Set.make()
    SyncEngine.getOpenConflicts(eng)->Array.forEach(c => Set.add(engConflictIds, c.id))
    let refArr = Set.values(refConflictIds)->Array.fromIterator
    let engArr = Set.values(engConflictIds)->Array.fromIterator
    refArr->Array.sort(String.compare)
    engArr->Array.sort(String.compare)
    if Array.join(refArr, ",") != Array.join(engArr, ",") {
      allMatchRef := false
      mismatchDetail := `device ${Int.toString(d)} conflict set mismatch: got ${Int.toString(Array.length(engArr))} vs ref ${Int.toString(Array.length(refArr))}`
    }
  }

  let _ = ids
  assertTrue(
    "3-device randomized partition converges identically to reference model (state, tombstones, conflicts)",
    allMatchRef.contents,
    mismatchDetail.contents,
  )

  Storage.close(sA)
  Storage.close(sB)
  Storage.close(sC)

  {"passed": passed.contents, "failed": failed.contents}
}
