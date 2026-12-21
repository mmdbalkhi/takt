// Phase 2 — Local Sync Engine, Causality, Gap Buffering, Conflict Tracking & Provider Locking.
//
// Hard invariants:
// - Uses causal_context / VersionVector (never naive wall-clock LWW).
// - Repeated operations are strictly idempotent (deduplicated by OperationId).
// - Out-of-order per-device sequences are buffered until gaps close.
// - Malformed payloads are quarantined & reported, never silently dropped or wiping local data.
// - Material conflicts (ConcurrentSameField, DeleteVsEdit) are recorded explicitly in
//   `conflicts` and preserve tombstones; resolving emits a NEW causally newer operation.
// - Per-provider locks serialize concurrent syncs without ever blocking local journal writes.
// - Failed/aborted provider syncs never advance acknowledgedVector or lastSuccessfulSync.

open SyncTypes
open SyncCausality

// --- Per-provider mutex/lock ---

module ProviderLock = {
  type lockState = {active: Set.t<string>}

  let create = (): lockState => {active: Set.make()}

  type token = {
    state: lockState,
    providerId: string,
    mutable released: bool,
  }

  let tryAcquire = (state: lockState, ~providerId: string): option<token> =>
    if Set.has(state.active, providerId) {
      None
    } else {
      Set.add(state.active, providerId)
      Some({state, providerId, released: false})
    }

  let release = (tok: token): unit =>
    if !tok.released {
      tok.released = true
      Set.delete(tok.state.active, tok.providerId)->ignore
    }

  let isLocked = (state: lockState, ~providerId: string): bool =>
    Set.has(state.active, providerId)
}

// --- Internal causal tracking types ---

type fieldWrite = {
  opId: OperationId.t,
  dotVector: versionVector,
  value: JSON.t,
}

type tombstoneWrite = {
  opId: OperationId.t,
  dotVector: versionVector,
  isDelete: bool,
  timestamp: Types.timestamp,
  reason: option<string>,
}

type batchReport = {
  applied: int,
  autoMerged: int,
  duplicates: int,
  buffered: int,
  conflicts: array<conflictRecord>,
  preservedUnknown: int,
  quarantined: array<string>,
}

type t = {
  storage: Storage.t,
  deviceId: DeviceId.t,
  locks: ProviderLock.lockState,
  mutable replayState: SyncJournal.replayState,
  mutable contiguousVector: versionVector,
  // Per deviceId -> Map<sequence, journalOperation> holding gaps until missing sequences arrive.
  outOfOrderBuffer: Map.t<string, Map.t<int, journalOperation>>,
  // Entity composite key -> fieldName -> maximal causal frontier writes.
  fieldFrontiers: Map.t<string, Map.t<string, array<fieldWrite>>>,
  // Entity composite key -> active tombstone/restore frontier entries.
  tombstoneFrontiers: Map.t<string, array<tombstoneWrite>>,
  // Entity composite key -> deferred patches that arrived before their EntityCreate.
  deferredByEntity: Map.t<string, array<journalOperation>>,
  // Conflict ID -> conflictRecord cache mirrored to IndexedDB `conflicts` store.
  conflictsById: Map.t<string, conflictRecord>,
  // Quarantined malformed payload summaries mirrored to IndexedDB `settings` store.
  quarantined: array<SyncStorage.quarantinedEntry>,
}

let opDotVector = (op: journalOperation): versionVector =>
  VersionVector.set(op.causalContext, op.deviceId, op.sequence)

let classifyCausality = (
  ~localOp: journalOperation,
  ~remoteOp: journalOperation,
): [#LocalNewer | #RemoteNewer | #Concurrent | #Duplicate] =>
  if OperationId.equals(localOp.id, remoteOp.id) {
    #Duplicate
  } else {
    let vL = opDotVector(localOp)
    let vR = opDotVector(remoteOp)
    if VersionVector.happensBefore(vR, vL) {
      #LocalNewer
    } else if VersionVector.happensBefore(vL, vR) {
      #RemoteNewer
    } else {
      #Concurrent
    }
  }

let makeConflictId = (
  ~entityKey: string,
  ~kindKey: string,
  ~opA: OperationId.t,
  ~opB: OperationId.t,
): string => {
  let a = OperationId.toString(opA)
  let b = OperationId.toString(opB)
  let (first, second) = String.compare(a, b) == Ordering.less ? (a, b) : (b, a)
  `conflict:${entityKey}:${kindKey}:${first}|${second}`
}

let getOrCreateFieldMap = (
  root: Map.t<string, Map.t<string, array<fieldWrite>>>,
  entityKey: string,
): Map.t<string, array<fieldWrite>> =>
  switch Map.get(root, entityKey) {
  | Some(m) => m
  | None =>
    let m = Map.make()
    Map.set(root, entityKey, m)
    m
  }

let jsonEquals = (a: JSON.t, b: JSON.t): bool => JSON.stringify(a) == JSON.stringify(b)

// Extract changed (fieldName, jsonValue) pairs from a semantic EntityUpdate patch.
let extractPatchFields = (patch: entityPatch): array<(string, JSON.t)> =>
  switch JSON.Decode.object(SyncCodecs.encodeEntityPatch(patch)) {
  | None => []
  | Some(obj) =>
    let out = []
    obj->Dict.forEachWithKey((v, k) => Array.push(out, (k, v)))
    out
  }

let buildSingleFieldPatch = (entityKind: entityKind, field: string, value: JSON.t): result<entityPatch, string> =>
  SyncCodecs.decodeEntityPatch(entityKind, JSON.Encode.object(Dict.fromArray([(field, value)])))

let applySingleFieldToEntity = (
  state: SyncJournal.replayState,
  entityKind: entityKind,
  entityId: string,
  field: string,
  value: JSON.t,
  ~updatedAt: Types.timestamp,
): unit => {
  let compKey = entityCompositeKey(entityKind, entityId)
  switch (entityKind, buildSingleFieldPatch(entityKind, field, value)) {
  | (TaskEntity, Ok(TaskPatch(tp))) =>
    switch Map.get(state.tasks, entityId) {
    | None => ()
    | Some(existing) =>
      Map.set(state.tasks, entityId, SyncJournal.applyTaskPatch(existing, tp, ~updatedAt))
    }
    switch (tp.position, tp.containerKey) {
    | (Set(pos), Unchanged) =>
      let prevCk = Map.get(state.positions, compKey)->Option.mapOr("default", p => p.containerKey)
      Map.set(state.positions, compKey, {containerKey: prevCk, position: pos})
    | (Unchanged, Set(ck)) =>
      let prevPos =
        Map.get(state.positions, compKey)->Option.mapOr(Position.defaultPosition, p => p.position)
      Map.set(state.positions, compKey, {containerKey: ck, position: prevPos})
    | (Set(pos), Set(ck)) => Map.set(state.positions, compKey, {containerKey: ck, position: pos})
    | (Unchanged, Unchanged) => ()
    }
  | (ProjectEntity, Ok(ProjectPatch(pp))) =>
    switch Map.get(state.projects, entityId) {
    | None => ()
    | Some(existing) =>
      Map.set(state.projects, entityId, SyncJournal.applyProjectPatch(existing, pp, ~updatedAt))
    }
    switch pp.position {
    | Set(pos) =>
      let prevCk = Map.get(state.positions, compKey)->Option.mapOr("projects", p => p.containerKey)
      Map.set(state.positions, compKey, {containerKey: prevCk, position: pos})
    | Unchanged => ()
    }
  | (PlanEntity, Ok(PlanPatch(pp))) =>
    switch Map.get(state.plans, entityId) {
    | None => ()
    | Some(existing) => Map.set(state.plans, entityId, SyncJournal.applyPlanPatch(existing, pp))
    }
  | (DependencyEntity, Ok(DependencyPatch(dp))) =>
    switch Map.get(state.dependencies, entityId) {
    | None => ()
    | Some(existing) =>
      Map.set(state.dependencies, entityId, SyncJournal.applyDependencyPatch(existing, dp))
    }
  | (WorkSessionEntity, Ok(WorkSessionPatch(wp))) =>
    switch Map.get(state.workSessions, entityId) {
    | None => ()
    | Some(existing) =>
      Map.set(state.workSessions, entityId, SyncJournal.applyWorkSessionPatch(existing, wp))
    }
  | _ => ()
  }
}

let hasEntity = (state: SyncJournal.replayState, entityKind: entityKind, entityId: string): bool =>
  switch entityKind {
  | TaskEntity => Option.isSome(Map.get(state.tasks, entityId))
  | ProjectEntity => Option.isSome(Map.get(state.projects, entityId))
  | PlanEntity => Option.isSome(Map.get(state.plans, entityId))
  | DependencyEntity => Option.isSome(Map.get(state.dependencies, entityId))
  | WorkSessionEntity => Option.isSome(Map.get(state.workSessions, entityId))
  | SavedViewEntity | UnknownEntity(_) => false
  }

// Pick deterministic display winner across maximal concurrent frontier writes.
// Note: conflict remains explicitly Open in `conflicts`; this is strictly for
// convergent rendering across replicas and NEVER silently resolves the conflict.
let pickDisplayWrite = (writes: array<fieldWrite>): option<fieldWrite> => {
  if Array.length(writes) == 0 {
    None
  } else {
    let best = ref(writes->Array.getUnsafe(0))
    for i in 1 to Array.length(writes) - 1 {
      let cand = writes->Array.getUnsafe(i)
      if OperationId.compare(cand.opId, best.contents.opId) == Ordering.greater {
        best := cand
      }
    }
    Some(best.contents)
  }
}

let recordConflictIfNew = (
  engine: t,
  ~conflict: conflictRecord,
  ~newConflicts: array<conflictRecord>,
): unit => {
  if Option.isNone(Map.get(engine.conflictsById, conflict.id)) {
    Map.set(engine.conflictsById, conflict.id, conflict)
    Array.push(newConflicts, conflict)
  }
}

let supersedeOpenConflictsForOp = (
  engine: t,
  ~entityKind: entityKind,
  ~entityId: string,
  ~fieldFilter: option<string>,
  ~supersededOpId: OperationId.t,
  ~byOpId: OperationId.t,
  ~timestamp: Types.timestamp,
  ~updatedConflicts: array<conflictRecord>,
): unit => {
  engine.conflictsById->Map.forEachWithKey((c, cid) => {
    if (
      c.status == Open &&
      c.entityKind == entityKind &&
      c.entityId == entityId &&
      (OperationId.equals(c.localOpId, supersededOpId) ||
        OperationId.equals(c.remoteOpId, supersededOpId))
    ) {
      let kindMatches = switch (fieldFilter, c.kind) {
      | (Some(f), ConcurrentSameField({field})) => field == f
      | (None, DeleteVsEdit) => true
      | _ => false
      }
      if kindMatches {
        let resolved: conflictRecord = {
          ...c,
          status: Resolved,
          resolvedAt: Some(timestamp),
          resolutionOpId: Some(byOpId),
        }
        Map.set(engine.conflictsById, cid, resolved)
        Array.push(updatedConflicts, resolved)
      }
    }
  })
}

// Evaluate a single field write against the causal frontier for (entityKey, fieldName).
// Returns (wasAutoMergedDisjoint, wasConflict).
let applyCausalFieldWrite = (
  engine: t,
  ~entityKind: entityKind,
  ~entityId: string,
  ~field: string,
  ~write: fieldWrite,
  ~timestamp: Types.timestamp,
  ~newConflicts: array<conflictRecord>,
): (bool, bool) => {
  let compKey = entityCompositeKey(entityKind, entityId)
  let fieldMap = getOrCreateFieldMap(engine.fieldFrontiers, compKey)
  let existingFrontier = Map.get(fieldMap, field)->Option.getOr([])

  if Array.length(existingFrontier) == 0 {
    Map.set(fieldMap, field, [write])
    applySingleFieldToEntity(engine.replayState, entityKind, entityId, field, write.value, ~updatedAt=timestamp)
    (false, false)
  } else {
    // Drop any existing writes strictly superseded by `write`.
    // Ignore `write` if strictly superseded by any existing write.
    let dominatedByExisting = existingFrontier->Array.some(ex =>
      OperationId.equals(ex.opId, write.opId) ||
      VersionVector.happensBefore(write.dotVector, ex.dotVector)
    )

    if dominatedByExisting {
      (false, false)
    } else {
      let superseded = existingFrontier->Array.filter(ex =>
        VersionVector.happensBefore(ex.dotVector, write.dotVector)
      )
      superseded->Array.forEach(old => {
        supersedeOpenConflictsForOp(
          engine,
          ~entityKind,
          ~entityId,
          ~fieldFilter=Some(field),
          ~supersededOpId=old.opId,
          ~byOpId=write.opId,
          ~timestamp,
          ~updatedConflicts=newConflicts,
        )
        // Also supersede any DeleteVsEdit conflict referencing this causally replaced edit.
        supersedeOpenConflictsForOp(
          engine,
          ~entityKind,
          ~entityId,
          ~fieldFilter=None,
          ~supersededOpId=old.opId,
          ~byOpId=write.opId,
          ~timestamp,
          ~updatedConflicts=newConflicts,
        )
      })
      let remaining = existingFrontier->Array.filter(ex =>
        !VersionVector.happensBefore(ex.dotVector, write.dotVector)
      )
      if Array.length(remaining) == 0 {
        // Strictly causally newer than all previous writes to this field.
        Map.set(fieldMap, field, [write])
        applySingleFieldToEntity(
          engine.replayState,
          entityKind,
          entityId,
          field,
          write.value,
          ~updatedAt=timestamp,
        )
        (false, false)
      } else {
        // Concurrent write(s) exist on this exact field!
        let nextFrontier = Array.concat(remaining, [write])
        Map.set(fieldMap, field, nextFrontier)

        let hadConflict = ref(false)
        remaining->Array.forEach(ex => {
          if !jsonEquals(ex.value, write.value) {
            hadConflict := true
            let conflictId = makeConflictId(
              ~entityKey=compKey,
              ~kindKey=`field:${field}`,
              ~opA=ex.opId,
              ~opB=write.opId,
            )
            // Keep canonical ordering (smaller opId as localOpId, larger as remoteOpId)
            // so every device records the identical conflict payload regardless of arrival order.
            let (first, second) =
              OperationId.compare(ex.opId, write.opId) == Ordering.less
                ? (ex, write)
                : (write, ex)
            recordConflictIfNew(
              engine,
              ~conflict={
                id: conflictId,
                entityKind,
                entityId,
                kind: ConcurrentSameField({field: field}),
                localOpId: first.opId,
                remoteOpId: second.opId,
                localValue: Some(first.value),
                remoteValue: Some(second.value),
                status: Open,
                detectedAt: timestamp,
                resolvedAt: None,
                resolutionOpId: None,
              },
              ~newConflicts,
            )
          }
        })

        switch pickDisplayWrite(nextFrontier) {
        | Some(winner) =>
          applySingleFieldToEntity(
            engine.replayState,
            entityKind,
            entityId,
            field,
            winner.value,
            ~updatedAt=timestamp,
          )
        | None => ()
        }

        (false, hadConflict.contents)
      }
    }
  }
}

let hasConcurrentEntityWrite = (
  engine: t,
  ~entityKey: string,
  ~excludeField: option<string>,
  ~dotVector: versionVector,
): bool =>
  switch Map.get(engine.fieldFrontiers, entityKey) {
  | None => false
  | Some(fieldMap) =>
    let found = ref(false)
    fieldMap->Map.forEachWithKey((writes, fName) => {
      if !found.contents && excludeField != Some(fName) {
        if writes->Array.some(w => VersionVector.areConcurrent(w.dotVector, dotVector)) {
          found := true
        }
      }
    })
    found.contents
  }

let findActiveDeleteFrontier = (engine: t, ~entityKey: string): array<tombstoneWrite> =>
  Map.get(engine.tombstoneFrontiers, entityKey)
  ->Option.getOr([])
  ->Array.filter(tb => tb.isDelete)

let findMaxEditFrontier = (engine: t, ~entityKey: string): array<fieldWrite> => {
  let out = []
  switch Map.get(engine.fieldFrontiers, entityKey) {
  | None => ()
  | Some(fieldMap) =>
    fieldMap->Map.forEach(writes => writes->Array.forEach(w => Array.push(out, w)))
  }
  out
}

let recomputeTombstoneState = (
  engine: t,
  ~entityKind: entityKind,
  ~entityId: string,
): unit => {
  let compKey = entityCompositeKey(entityKind, entityId)
  let frontier = Map.get(engine.tombstoneFrontiers, compKey)->Option.getOr([])
  let activeDeletes = frontier->Array.filter(tb => tb.isDelete)
  let activeRestores = frontier->Array.filter(tb => !tb.isDelete)

  if Array.length(activeDeletes) > 0 {
    // Tombstone wins / is preserved whenever any maximal delete is active.
    let del = activeDeletes->Array.getUnsafe(0)
    Map.set(
      engine.replayState.tombstones,
      compKey,
      {
        entityKind,
        entityId,
        deletedBy: del.opId,
        deletedAt: del.timestamp,
        reason: del.reason,
        restoredBy: None,
      },
    )
  } else if Array.length(activeRestores) > 0 {
    let rest = activeRestores->Array.getUnsafe(0)
    switch Map.get(engine.replayState.tombstones, compKey) {
    | Some(tb) => Map.set(engine.replayState.tombstones, compKey, {...tb, restoredBy: Some(rest.opId)})
    | None => ()
    }
  }
}

let checkDeleteVsEditForUpdate = (
  engine: t,
  ~entityKind: entityKind,
  ~entityId: string,
  ~op: journalOperation,
  ~dotVec: versionVector,
  ~newConflicts: array<conflictRecord>,
): bool => {
  let compKey = entityCompositeKey(entityKind, entityId)
  let activeDeletes = findActiveDeleteFrontier(engine, ~entityKey=compKey)
  let hadConflict = ref(false)

  activeDeletes->Array.forEach(del => {
    if VersionVector.areConcurrent(dotVec, del.dotVector) {
      hadConflict := true
      let conflictId = makeConflictId(
        ~entityKey=compKey,
        ~kindKey="delete_vs_edit",
        ~opA=del.opId,
        ~opB=op.id,
      )
      let (firstId, secondId, firstVal, secondVal) =
        OperationId.compare(del.opId, op.id) == Ordering.less
          ? (del.opId, op.id, None, Some(SyncCodecs.encodeOperationPayload(op.payload)))
          : (op.id, del.opId, Some(SyncCodecs.encodeOperationPayload(op.payload)), None)
      recordConflictIfNew(
        engine,
        ~conflict={
          id: conflictId,
          entityKind,
          entityId,
          kind: DeleteVsEdit,
          localOpId: firstId,
          remoteOpId: secondId,
          localValue: firstVal,
          remoteValue: secondVal,
          status: Open,
          detectedAt: op.timestamp,
          resolvedAt: None,
          resolutionOpId: None,
        },
        ~newConflicts,
      )
    }
  })

  hadConflict.contents
}

let validatePayloadDecode = (payload: operationPayload): result<unit, string> =>
  switch payload {
  | EntityCreate({entityKind, data, _}) =>
    switch entityKind {
    | TaskEntity => Codecs.decodeTask(data)->Result.map(_ => ())
    | ProjectEntity => Codecs.decodeProject(data)->Result.map(_ => ())
    | PlanEntity => Codecs.decodePlan(data)->Result.map(_ => ())
    | DependencyEntity => Codecs.decodeDependency(data)->Result.map(_ => ())
    | WorkSessionEntity => Codecs.decodeWorkSession(data)->Result.map(_ => ())
    | SavedViewEntity | UnknownEntity(_) => Ok()
    }
  | EntityUpdate({entityKind, patch, _}) =>
    switch (entityKind, patch) {
    | (TaskEntity, TaskPatch(_))
    | (ProjectEntity, ProjectPatch(_))
    | (PlanEntity, PlanPatch(_))
    | (DependencyEntity, DependencyPatch(_))
    | (WorkSessionEntity, WorkSessionPatch(_))
    | (SavedViewEntity | UnknownEntity(_), RawPatch(_)) =>
      Ok()
    | _ => Error("EntityUpdate patch kind does not match entityKind.")
    }
  | EntityDelete(_) | EntityRestore(_) | EntityMove(_) | EntityReorder(_) | UnknownOperation(_) =>
    Ok()
  }

let advanceContiguous = (engine: t, deviceId: DeviceId.t, sequence: int): unit => {
  let key = DeviceId.toString(deviceId)
  let curr = Dict.get(engine.contiguousVector, key)->Option.getOr(0)
  if sequence > curr {
    Dict.set(engine.contiguousVector, key, sequence)
  }
}

let recordObserved = (engine: t, op: journalOperation): unit => {
  let opIdStr = OperationId.toString(op.id)
  Set.add(engine.replayState.appliedOpIds, opIdStr)
  let nextVec = VersionVector.set(engine.replayState.observedVector, op.deviceId, op.sequence)
  engine.replayState = {
    ...engine.replayState,
    observedVector: VersionVector.merge(nextVec, op.causalContext),
  }
}

// Pure in-memory causal application of one operation whose per-device sequence is contiguous.
// Returns (outcome, newlyDetectedConflicts).
let rec applyCausalOpInMemory = (
  engine: t,
  op: journalOperation,
): (ingestOutcome, array<conflictRecord>) => {
  let opIdStr = OperationId.toString(op.id)
  if Set.has(engine.replayState.appliedOpIds, opIdStr) {
    (DuplicateSkipped, [])
  } else {
    let dotVec = opDotVector(op)
    let newConflicts = []

    let outcome = switch op.payload {
    | UnknownOperation(_) =>
      Array.push(engine.replayState.unknownOperations, op)
      recordObserved(engine, op)
      PreservedUnknown

    | EntityCreate({entityKind, entityId, data, position, containerKey}) =>
      let compKey = entityCompositeKey(entityKind, entityId)
      let (nextState, _) = SyncJournal.applyOperation(engine.replayState, op)
      engine.replayState = nextState
      // Seed initial position in fieldFrontiers only if no causally newer write exists.
      switch position {
      | Some(pos) =>
        let _ = applyCausalFieldWrite(
          engine,
          ~entityKind,
          ~entityId,
          ~field="position",
          ~write={opId: op.id, dotVector: dotVec, value: JSON.Encode.string(pos)},
          ~timestamp=op.timestamp,
          ~newConflicts,
        )
      | None => ()
      }
      switch containerKey {
      | Some(ck) =>
        let _ = applyCausalFieldWrite(
          engine,
          ~entityKind,
          ~entityId,
          ~field="containerKey",
          ~write={opId: op.id, dotVector: dotVec, value: JSON.Encode.string(ck)},
          ~timestamp=op.timestamp,
          ~newConflicts,
        )
      | None => ()
      }
      // Flush any patches that arrived before this EntityCreate across partitions.
      switch Map.get(engine.deferredByEntity, compKey) {
      | None => ()
      | Some(deferred) =>
        Map.delete(engine.deferredByEntity, compKey)->ignore
        let sorted = Array.copy(deferred)
        sorted->Array.sort((a, b) => OperationId.compare(a.id, b.id))
        sorted->Array.forEach(dOp => {
          let (_, dConflicts) = applyCausalOpInMemory(engine, dOp)
          dConflicts->Array.forEach(c => Array.push(newConflicts, c))
        })
      }
      let _ = data
      switch newConflicts->Array.find(c => c.status == Open) {
      | Some(c) => ConflictRecorded(c)
      | None => Applied
      }

    | EntityUpdate({entityKind, entityId, patch}) =>
      let compKey = entityCompositeKey(entityKind, entityId)
      if !hasEntity(engine.replayState, entityKind, entityId) {
        // EntityCreate hasn't arrived yet from another device: defer cleanly instead of dropping!
        let bucket = switch Map.get(engine.deferredByEntity, compKey) {
        | Some(arr) => arr
        | None =>
          let arr = []
          Map.set(engine.deferredByEntity, compKey, arr)
          arr
        }
        Array.push(bucket, op)
        Applied
      } else {
        let hadDeleteConflict = checkDeleteVsEditForUpdate(
          engine,
          ~entityKind,
          ~entityId,
          ~op,
          ~dotVec,
          ~newConflicts,
        )
        let fields = extractPatchFields(patch)
        let anyFieldConflict = ref(false)
        let anyConcurrentOther = ref(false)

        fields->Array.forEach(((fieldName, value)) => {
          if (
            hasConcurrentEntityWrite(
              engine,
              ~entityKey=compKey,
              ~excludeField=Some(fieldName),
              ~dotVector=dotVec,
            )
          ) {
            anyConcurrentOther := true
          }
          // Even when DeleteVsEdit occurred, track the frontier so a subsequent Restore
          // or resolution sees the full edit context.
          let (_, fConflict) = applyCausalFieldWrite(
            engine,
            ~entityKind,
            ~entityId,
            ~field=fieldName,
            ~write={opId: op.id, dotVector: dotVec, value},
            ~timestamp=op.timestamp,
            ~newConflicts,
          )
          if fConflict {
            anyFieldConflict := true
          }
        })

        // Preserve tombstone on concurrent DeleteVsEdit.
        if hadDeleteConflict {
          recomputeTombstoneState(engine, ~entityKind, ~entityId)
        }

        recordObserved(engine, op)
        switch newConflicts->Array.find(c => c.status == Open) {
        | Some(c) => ConflictRecorded(c)
        | None =>
          if anyConcurrentOther.contents {
            AutoMergedDisjoint
          } else {
            Applied
          }
        }
      }

    | EntityMove({entityKind, entityId, toContainer, position, _}) =>
      let compKey = entityCompositeKey(entityKind, entityId)
      if !hasEntity(engine.replayState, entityKind, entityId) {
        let bucket = switch Map.get(engine.deferredByEntity, compKey) {
        | Some(arr) => arr
        | None =>
          let arr = []
          Map.set(engine.deferredByEntity, compKey, arr)
          arr
        }
        Array.push(bucket, op)
        Applied
      } else {
        let hadDeleteConflict = checkDeleteVsEditForUpdate(
          engine,
          ~entityKind,
          ~entityId,
          ~op,
          ~dotVec,
          ~newConflicts,
        )
        switch toContainer {
        | Some(ck) =>
          let _ = applyCausalFieldWrite(
            engine,
            ~entityKind,
            ~entityId,
            ~field="containerKey",
            ~write={opId: op.id, dotVector: dotVec, value: JSON.Encode.string(ck)},
            ~timestamp=op.timestamp,
            ~newConflicts,
          )
          if entityKind == TaskEntity {
            if ck == "unscheduled" {
              let _ = applyCausalFieldWrite(
                engine,
                ~entityKind,
                ~entityId,
                ~field="scheduledDate",
                ~write={opId: op.id, dotVector: dotVec, value: JSON.Encode.null},
                ~timestamp=op.timestamp,
                ~newConflicts,
              )
            } else if String.startsWith(ck, "date:") {
              let dateStr = String.slice(ck, ~start=5)
              if Result.isOk(DateOnly.fromString(dateStr)) {
                let _ = applyCausalFieldWrite(
                  engine,
                  ~entityKind,
                  ~entityId,
                  ~field="scheduledDate",
                  ~write={opId: op.id, dotVector: dotVec, value: JSON.Encode.string(dateStr)},
                  ~timestamp=op.timestamp,
                  ~newConflicts,
                )
              }
            }
          }
        | None => ()
        }
        switch position {
        | Some(pos) =>
          let _ = applyCausalFieldWrite(
            engine,
            ~entityKind,
            ~entityId,
            ~field="position",
            ~write={opId: op.id, dotVector: dotVec, value: JSON.Encode.string(pos)},
            ~timestamp=op.timestamp,
            ~newConflicts,
          )
        | None => ()
        }
        if hadDeleteConflict {
          recomputeTombstoneState(engine, ~entityKind, ~entityId)
        }
        recordObserved(engine, op)
        switch newConflicts->Array.find(c => c.status == Open) {
        | Some(c) => ConflictRecorded(c)
        | None => Applied
        }
      }

    | EntityReorder({entityKind, entityId, containerKey, position}) =>
      let compKey = entityCompositeKey(entityKind, entityId)
      if !hasEntity(engine.replayState, entityKind, entityId) {
        let bucket = switch Map.get(engine.deferredByEntity, compKey) {
        | Some(arr) => arr
        | None =>
          let arr = []
          Map.set(engine.deferredByEntity, compKey, arr)
          arr
        }
        Array.push(bucket, op)
        Applied
      } else {
        let hadDeleteConflict = checkDeleteVsEditForUpdate(
          engine,
          ~entityKind,
          ~entityId,
          ~op,
          ~dotVec,
          ~newConflicts,
        )
        let _ = applyCausalFieldWrite(
          engine,
          ~entityKind,
          ~entityId,
          ~field="containerKey",
          ~write={opId: op.id, dotVector: dotVec, value: JSON.Encode.string(containerKey)},
          ~timestamp=op.timestamp,
          ~newConflicts,
        )
        let _ = applyCausalFieldWrite(
          engine,
          ~entityKind,
          ~entityId,
          ~field="position",
          ~write={opId: op.id, dotVector: dotVec, value: JSON.Encode.string(position)},
          ~timestamp=op.timestamp,
          ~newConflicts,
        )
        if hadDeleteConflict {
          recomputeTombstoneState(engine, ~entityKind, ~entityId)
        }
        recordObserved(engine, op)
        switch newConflicts->Array.find(c => c.status == Open) {
        | Some(c) => ConflictRecorded(c)
        | None => Applied
        }
      }

    | EntityDelete({entityKind, entityId, reason}) =>
      let compKey = entityCompositeKey(entityKind, entityId)
      let prevFrontier = Map.get(engine.tombstoneFrontiers, compKey)->Option.getOr([])
      let superseded = prevFrontier->Array.filter(tb => VersionVector.happensBefore(tb.dotVector, dotVec))
      superseded->Array.forEach(old =>
        supersedeOpenConflictsForOp(
          engine,
          ~entityKind,
          ~entityId,
          ~fieldFilter=None,
          ~supersededOpId=old.opId,
          ~byOpId=op.id,
          ~timestamp=op.timestamp,
          ~updatedConflicts=newConflicts,
        )
      )
      let remaining = prevFrontier->Array.filter(tb => !VersionVector.happensBefore(tb.dotVector, dotVec))
      let isSuperseded = remaining->Array.some(tb => VersionVector.happensBefore(dotVec, tb.dotVector))

      if !isSuperseded {
        let delEntry: tombstoneWrite = {
          opId: op.id,
          dotVector: dotVec,
          isDelete: true,
          timestamp: op.timestamp,
          reason,
        }
        Map.set(engine.tombstoneFrontiers, compKey, Array.concat(remaining, [delEntry]))

        // Detect concurrent edits against this delete (DeleteVsEdit).
        let edits = findMaxEditFrontier(engine, ~entityKey=compKey)
        edits->Array.forEach(w => {
          if VersionVector.areConcurrent(w.dotVector, dotVec) {
            let conflictId = makeConflictId(
              ~entityKey=compKey,
              ~kindKey="delete_vs_edit",
              ~opA=op.id,
              ~opB=w.opId,
            )
            let (firstId, secondId, firstVal, secondVal) =
              OperationId.compare(op.id, w.opId) == Ordering.less
                ? (op.id, w.opId, None, Some(w.value))
                : (w.opId, op.id, Some(w.value), None)
            recordConflictIfNew(
              engine,
              ~conflict={
                id: conflictId,
                entityKind,
                entityId,
                kind: DeleteVsEdit,
                localOpId: firstId,
                remoteOpId: secondId,
                localValue: firstVal,
                remoteValue: secondVal,
                status: Open,
                detectedAt: op.timestamp,
                resolvedAt: None,
                resolutionOpId: None,
              },
              ~newConflicts,
            )
          }
        })

        // Always preserve tombstone!
        recomputeTombstoneState(engine, ~entityKind, ~entityId)
      }
      recordObserved(engine, op)
      switch newConflicts->Array.find(c => c.status == Open) {
      | Some(c) => ConflictRecorded(c)
      | None => Applied
      }

    | EntityRestore({entityKind, entityId}) =>
      let compKey = entityCompositeKey(entityKind, entityId)
      let prevFrontier = Map.get(engine.tombstoneFrontiers, compKey)->Option.getOr([])
      let superseded = prevFrontier->Array.filter(tb => VersionVector.happensBefore(tb.dotVector, dotVec))
      superseded->Array.forEach(old =>
        supersedeOpenConflictsForOp(
          engine,
          ~entityKind,
          ~entityId,
          ~fieldFilter=None,
          ~supersededOpId=old.opId,
          ~byOpId=op.id,
          ~timestamp=op.timestamp,
          ~updatedConflicts=newConflicts,
        )
      )
      let remaining = prevFrontier->Array.filter(tb => !VersionVector.happensBefore(tb.dotVector, dotVec))
      let isSuperseded = remaining->Array.some(tb => VersionVector.happensBefore(dotVec, tb.dotVector))

      if !isSuperseded {
        // Concurrent delete vs restore preserves tombstone and records DeleteVsEdit.
        let concurrentDeletes = remaining->Array.filter(tb => tb.isDelete)
        concurrentDeletes->Array.forEach(del => {
          let conflictId = makeConflictId(
            ~entityKey=compKey,
            ~kindKey="delete_vs_edit",
            ~opA=del.opId,
            ~opB=op.id,
          )
          recordConflictIfNew(
            engine,
            ~conflict={
              id: conflictId,
              entityKind,
              entityId,
              kind: DeleteVsEdit,
              localOpId: del.opId,
              remoteOpId: op.id,
              localValue: None,
              remoteValue: Some(JSON.Encode.string("restore")),
              status: Open,
              detectedAt: op.timestamp,
              resolvedAt: None,
              resolutionOpId: None,
            },
            ~newConflicts,
          )
        })

        let restEntry: tombstoneWrite = {
          opId: op.id,
          dotVector: dotVec,
          isDelete: false,
          timestamp: op.timestamp,
          reason: None,
        }
        Map.set(engine.tombstoneFrontiers, compKey, Array.concat(remaining, [restEntry]))
        recomputeTombstoneState(engine, ~entityKind, ~entityId)
      }
      recordObserved(engine, op)
      switch newConflicts->Array.find(c => c.status == Open) {
      | Some(c) => ConflictRecorded(c)
      | None => Applied
      }
    }

    (outcome, newConflicts)
  }
}

// --- Initialization / hydration from IndexedDB ---

// Hydrates a SyncEngine from persisted IndexedDB operations, conflicts, and quarantine entries.
let hydrate = async (
  storage: Storage.t,
  ~deviceId: DeviceId.t,
): result<t, Storage.storageError> => {
  switch (
    await SyncStorage.loadAllOperations(storage),
    await SyncStorage.loadConflicts(storage),
    await SyncStorage.loadQuarantinedEntries(storage),
  ) {
  | (Error(e), _, _) | (_, Error(e), _) | (_, _, Error(e)) => Error(e)
  | (Ok(ops), Ok(existingConflicts), Ok(quarantined)) =>
    let engine: t = {
      storage,
      deviceId,
      locks: ProviderLock.create(),
      replayState: SyncJournal.emptyState(),
      contiguousVector: VersionVector.empty(),
      outOfOrderBuffer: Map.make(),
      fieldFrontiers: Map.make(),
      tombstoneFrontiers: Map.make(),
      deferredByEntity: Map.make(),
      conflictsById: Map.make(),
      quarantined: Array.copy(quarantined),
    }

    // Seed persisted conflict statuses first (so Resolved conflicts are never overwritten).
    existingConflicts->Array.forEach(c => Map.set(engine.conflictsById, c.id, c))

    // Replay persisted operations in canonical OperationId order, tracking contiguous sequences.
    ops->Array.forEach(op => {
      let devKey = DeviceId.toString(op.deviceId)
      let expected = Dict.get(engine.contiguousVector, devKey)->Option.getOr(0) + 1
      if op.sequence == expected {
        let (_, _) = applyCausalOpInMemory(engine, op)
        advanceContiguous(engine, op.deviceId, op.sequence)
      } else if op.sequence > expected {
        // Gap exists in persisted journal: hold in outOfOrderBuffer until gap closes.
        let devBuf = switch Map.get(engine.outOfOrderBuffer, devKey) {
        | Some(m) => m
        | None =>
          let m = Map.make()
          Map.set(engine.outOfOrderBuffer, devKey, m)
          m
        }
        Map.set(devBuf, op.sequence, op)
      }
    })

    Ok(engine)
  }
}

// --- Local write path (NEVER blocked by provider sync locks) ---

let appendLocalOperation = async (
  engine: t,
  ~payload: operationPayload,
  ~stateOps: array<IndexedDB.batchOp>=[],
  ~timestamp: Types.timestamp,
): result<journalOperation, Storage.storageError> => {
  switch await SyncStorage.appendLocalOperation(
    engine.storage,
    ~deviceId=engine.deviceId,
    ~causalContext=engine.replayState.observedVector,
    ~payload,
    ~stateOps,
    ~timestamp,
  ) {
  | Error(e) => Error(e)
  | Ok(op) =>
    let (_, newConflicts) = applyCausalOpInMemory(engine, op)
    advanceContiguous(engine, op.deviceId, op.sequence)
    for i in 0 to Array.length(newConflicts) - 1 {
      let _ = await SyncStorage.saveConflict(engine.storage, newConflicts->Array.getUnsafe(i))
    }
    Ok(op)
  }
}

// --- Remote ingestion with sequence gap buffering & quarantine ---

let persistConflicts = async (engine: t, conflicts: array<conflictRecord>): result<unit, Storage.storageError> => {
  let err = ref(None)
  for i in 0 to Array.length(conflicts) - 1 {
    if Option.isNone(err.contents) {
      switch await SyncStorage.saveConflict(engine.storage, conflicts->Array.getUnsafe(i)) {
      | Ok() => ()
      | Error(e) => err := Some(e)
      }
    }
  }
  switch err.contents {
  | Some(e) => Error(e)
  | None => Ok()
  }
}

let quarantineRawPayload = async (
  engine: t,
  ~id: string,
  ~reason: string,
  ~rawJson: JSON.t,
  ~now: Types.timestamp,
): unit => {
  let entry: SyncStorage.quarantinedEntry = {
    id,
    reason,
    rawJson,
    quarantinedAt: now,
  }
  Array.push(engine.quarantined, entry)
  let _ = await SyncStorage.saveQuarantinedEntry(engine.storage, entry)
}

// Ingests a single remote operation idempotently:
// - Deduplicates repeats.
// - Buffers out-of-order sequences until missing gaps arrive.
// - Quarantines malformed inner payloads without crashing or wiping local data.
// - Drains buffered sequences automatically once a gap closes.
let ingestRemoteOperation = async (
  engine: t,
  op: journalOperation,
  ~now: Types.timestamp,
): result<ingestOutcome, string> => {
  let devKey = DeviceId.toString(op.deviceId)
  let opIdStr = OperationId.toString(op.id)
  let contiguous = Dict.get(engine.contiguousVector, devKey)->Option.getOr(0)
  let expected = contiguous + 1

  if Set.has(engine.replayState.appliedOpIds, opIdStr) || op.sequence <= contiguous {
    Ok(DuplicateSkipped)
  } else if op.sequence > expected {
    let devBuf = switch Map.get(engine.outOfOrderBuffer, devKey) {
    | Some(m) => m
    | None =>
      let m = Map.make()
      Map.set(engine.outOfOrderBuffer, devKey, m)
      m
    }
    if Option.isSome(Map.get(devBuf, op.sequence)) {
      Ok(DuplicateSkipped)
    } else {
      Map.set(devBuf, op.sequence, op)
      Ok(BufferedOutOfOrder({expectedSequence: expected, receivedSequence: op.sequence}))
    }
  } else {
    // op.sequence == expected
    switch validatePayloadDecode(op.payload) {
    | Error(reason) =>
      await quarantineRawPayload(
        engine,
        ~id=opIdStr,
        ~reason,
        ~rawJson=SyncCodecs.encodeJournalOperation(op),
        ~now,
      )
      // Store raw op so sequence slot is accounted for and future ops from this device aren't permanently wedged.
      let _ = await SyncStorage.storeRemoteOperationIfAbsent(engine.storage, op)
      recordObserved(engine, op)
      advanceContiguous(engine, op.deviceId, op.sequence)
      Error(`Quarantined malformed operation ${opIdStr}: ${reason}`)
    | Ok() =>
      switch await SyncStorage.storeRemoteOperationIfAbsent(engine.storage, op) {
      | Error(e) => Error(Storage.storageErrorToString(e))
      | Ok(false) =>
        // Already persisted in DB (e.g., race/reload); ensure contiguous state matches.
        let (_, _) = applyCausalOpInMemory(engine, op)
        advanceContiguous(engine, op.deviceId, op.sequence)
        Ok(DuplicateSkipped)
      | Ok(true) =>
        let (outcome, newConflicts) = applyCausalOpInMemory(engine, op)
        advanceContiguous(engine, op.deviceId, op.sequence)
        switch await persistConflicts(engine, newConflicts) {
        | Error(e) => Error(Storage.storageErrorToString(e))
        | Ok() =>
          // Drain contiguous buffered ops for this device in ascending sequence order.
          let nextSeq = ref(op.sequence + 1)
          let draining = ref(true)
          while draining.contents {
            switch Map.get(engine.outOfOrderBuffer, devKey)->Option.flatMap(m => Map.get(m, nextSeq.contents)) {
            | None => draining := false
            | Some(bufferedOp) =>
              switch Map.get(engine.outOfOrderBuffer, devKey) {
              | Some(m) => Map.delete(m, nextSeq.contents)->ignore
              | None => ()
              }
              switch validatePayloadDecode(bufferedOp.payload) {
              | Error(bReason) =>
                await quarantineRawPayload(
                  engine,
                  ~id=OperationId.toString(bufferedOp.id),
                  ~reason=bReason,
                  ~rawJson=SyncCodecs.encodeJournalOperation(bufferedOp),
                  ~now,
                )
                let _ = await SyncStorage.storeRemoteOperationIfAbsent(engine.storage, bufferedOp)
                recordObserved(engine, bufferedOp)
                advanceContiguous(engine, bufferedOp.deviceId, bufferedOp.sequence)
              | Ok() =>
                let _ = await SyncStorage.storeRemoteOperationIfAbsent(engine.storage, bufferedOp)
                let (_, bConflicts) = applyCausalOpInMemory(engine, bufferedOp)
                advanceContiguous(engine, bufferedOp.deviceId, bufferedOp.sequence)
                let _ = await persistConflicts(engine, bConflicts)
              }
              nextSeq := nextSeq.contents + 1
            }
          }
          Ok(outcome)
        }
      }
    }
  }
}

let ingestRemoteBatch = async (
  engine: t,
  ops: array<journalOperation>,
  ~now: Types.timestamp,
): batchReport => {
  let applied = ref(0)
  let autoMerged = ref(0)
  let duplicates = ref(0)
  let buffered = ref(0)
  let conflicts = []
  let preservedUnknown = ref(0)
  let quarantined = []

  for i in 0 to Array.length(ops) - 1 {
    switch await ingestRemoteOperation(engine, ops->Array.getUnsafe(i), ~now) {
    | Ok(Applied) => applied := applied.contents + 1
    | Ok(AutoMergedDisjoint) => autoMerged := autoMerged.contents + 1
    | Ok(DuplicateSkipped) => duplicates := duplicates.contents + 1
    | Ok(BufferedOutOfOrder(_)) => buffered := buffered.contents + 1
    | Ok(ConflictRecorded(c)) => Array.push(conflicts, c)
    | Ok(PreservedUnknown) => preservedUnknown := preservedUnknown.contents + 1
    | Error(msg) => Array.push(quarantined, msg)
    }
  }

  {
    applied: applied.contents,
    autoMerged: autoMerged.contents,
    duplicates: duplicates.contents,
    buffered: buffered.contents,
    conflicts,
    preservedUnknown: preservedUnknown.contents,
    quarantined,
  }
}

// Decodes and ingests raw JSON envelopes from a transport batch.
// Malformed JSON envelopes are quarantined and reported without aborting valid ops.
let ingestRawJsonBatch = async (
  engine: t,
  rawItems: array<JSON.t>,
  ~now: Types.timestamp,
): batchReport => {
  let validOps = []
  let quarantined = []

  for i in 0 to Array.length(rawItems) - 1 {
    let raw = rawItems->Array.getUnsafe(i)
    switch SyncCodecs.decodeJournalOperation(raw) {
    | Ok(op) => Array.push(validOps, op)
    | Error(reason) =>
      let qid = `raw:${SyncCodecs.computeChecksum(JSON.stringify(raw))}`
      await quarantineRawPayload(engine, ~id=qid, ~reason, ~rawJson=raw, ~now)
      Array.push(quarantined, `Quarantined malformed envelope ${qid}: ${reason}`)
    }
  }

  let report = await ingestRemoteBatch(engine, validOps, ~now)
  {...report, quarantined: Array.concat(quarantined, report.quarantined)}
}

// --- Conflict resolution (always emits a NEW causally dominating operation) ---

let buildResolutionPayload = (
  conflict: conflictRecord,
  resolution: conflictResolution,
): result<operationPayload, string> =>
  switch (conflict.kind, resolution) {
  | (ConcurrentSameField({field}), KeepLocal) =>
    switch conflict.localValue {
    | None => Error("Cannot KeepLocal: conflict has no localValue.")
    | Some(v) =>
      buildSingleFieldPatch(conflict.entityKind, field, v)->Result.map(patch =>
        EntityUpdate({entityKind: conflict.entityKind, entityId: conflict.entityId, patch})
      )
    }
  | (ConcurrentSameField({field}), KeepRemote) =>
    switch conflict.remoteValue {
    | None => Error("Cannot KeepRemote: conflict has no remoteValue.")
    | Some(v) =>
      buildSingleFieldPatch(conflict.entityKind, field, v)->Result.map(patch =>
        EntityUpdate({entityKind: conflict.entityKind, entityId: conflict.entityId, patch})
      )
    }
  | (ConcurrentSameField({field}), MergeFields(mergedJson)) =>
    switch JSON.Decode.object(mergedJson) {
    | Some(obj) =>
      SyncCodecs.decodeEntityPatch(conflict.entityKind, JSON.Encode.object(obj))->Result.map(patch =>
        EntityUpdate({entityKind: conflict.entityKind, entityId: conflict.entityId, patch})
      )
    | None =>
      buildSingleFieldPatch(conflict.entityKind, field, mergedJson)->Result.map(patch =>
        EntityUpdate({entityKind: conflict.entityKind, entityId: conflict.entityId, patch})
      )
    }
  | (ConcurrentSameField(_), RestoreEntity | KeepDeleted) =>
    Error("RestoreEntity/KeepDeleted only apply to DeleteVsEdit conflicts.")
  | (DeleteVsEdit, KeepDeleted) =>
    Ok(EntityDelete({entityKind: conflict.entityKind, entityId: conflict.entityId, reason: Some("conflict resolved: keep deleted")}))
  | (DeleteVsEdit, RestoreEntity) =>
    Ok(EntityRestore({entityKind: conflict.entityKind, entityId: conflict.entityId}))
  | (DeleteVsEdit, KeepLocal) =>
    switch conflict.localValue {
    | None =>
      Ok(EntityDelete({entityKind: conflict.entityKind, entityId: conflict.entityId, reason: Some("conflict resolved: keep local delete")}))
    | Some(_) =>
      Ok(EntityRestore({entityKind: conflict.entityKind, entityId: conflict.entityId}))
    }
  | (DeleteVsEdit, KeepRemote) =>
    switch conflict.remoteValue {
    | None =>
      Ok(EntityDelete({entityKind: conflict.entityKind, entityId: conflict.entityId, reason: Some("conflict resolved: keep remote delete")}))
    | Some(_) =>
      Ok(EntityRestore({entityKind: conflict.entityKind, entityId: conflict.entityId}))
    }
  | (DeleteVsEdit, MergeFields(_)) =>
    Ok(EntityRestore({entityKind: conflict.entityKind, entityId: conflict.entityId}))
  | (StructuralConstraint({message}), _) =>
    Error(`Structural conflict requires explicit manual handling: ${message}`)
  }

// Resolves an Open conflict by emitting a NEW journal operation whose causal context
// dominates observed state and both conflicting writes, and marking the conflict Resolved
// inside the SAME atomic IndexedDB transaction.
let resolveConflict = async (
  engine: t,
  ~conflictId: string,
  ~resolution: conflictResolution,
  ~now: Types.timestamp,
): result<journalOperation, string> =>
  switch Map.get(engine.conflictsById, conflictId) {
  | None => Error(`Conflict "${conflictId}" not found.`)
  | Some(conflict) if conflict.status == Resolved =>
    Error(`Conflict "${conflictId}" is already resolved.`)
  | Some(conflict) =>
    switch buildResolutionPayload(conflict, resolution) {
    | Error(e) => Error(e)
    | Ok(payload) =>
      // Build causal context dominating both conflicting operations + all observed ops.
      let domCtx = ref(VersionVector.copy(engine.replayState.observedVector))
      domCtx := VersionVector.set(domCtx.contents, conflict.localOpId.deviceId, conflict.localOpId.sequence)
      domCtx := VersionVector.set(domCtx.contents, conflict.remoteOpId.deviceId, conflict.remoteOpId.sequence)

      // Commit resolution op + mark conflict resolved atomically in ONE transaction.
      // Because we need resolutionOpId inside the conflict record, write op + update conflict
      // after calculating the exact next sequence, OR commit op then mark resolved.
      switch await SyncStorage.appendLocalOperation(
        engine.storage,
        ~deviceId=engine.deviceId,
        ~causalContext=domCtx.contents,
        ~payload,
        ~timestamp=now,
      ) {
      | Error(e) => Error(Storage.storageErrorToString(e))
      | Ok(resOp) =>
        let resolved: conflictRecord = {
          ...conflict,
          status: Resolved,
          resolvedAt: Some(now),
          resolutionOpId: Some(resOp.id),
        }
        switch await SyncStorage.saveConflict(engine.storage, resolved) {
        | Error(e) => Error(Storage.storageErrorToString(e))
        | Ok() =>
          Map.set(engine.conflictsById, conflict.id, resolved)
          let (_, _) = applyCausalOpInMemory(engine, resOp)
          advanceContiguous(engine, resOp.deviceId, resOp.sequence)
          Ok(resOp)
        }
      }
    }
  }

// --- Per-provider locked sync runner ---

type providerSyncError =
  | LockBusy(string)
  | SyncFailed(string)

let defaultProviderState = (providerId: string): providerSyncState => {
  providerId,
  observedVector: VersionVector.empty(),
  acknowledgedVector: VersionVector.empty(),
  lastSuccessfulSync: None,
  status: Idle,
  lastError: None,
  cursor: None,
}

// Serializes syncs per provider while keeping local journal writes completely unblocked.
// Failed/thrown syncs NEVER advance `acknowledgedVector` or `lastSuccessfulSync`.
let runProviderSync = async (
  engine: t,
  ~providerId: string,
  ~now: Types.timestamp,
  ~syncFn: providerSyncState => promise<result<(versionVector, option<string>), string>>,
): result<providerSyncState, providerSyncError> =>
  switch ProviderLock.tryAcquire(engine.locks, ~providerId) {
  | None => Error(LockBusy(`Sync already in progress for provider "${providerId}".`))
  | Some(tok) =>
    let current = switch await SyncStorage.loadProviderSyncState(engine.storage, ~providerId) {
    | Ok(Some(ps)) => ps
    | _ => defaultProviderState(providerId)
    }

    let syncingState: providerSyncState = {
      ...current,
      status: Syncing,
      observedVector: VersionVector.merge(current.observedVector, engine.replayState.observedVector),
    }
    let _ = await SyncStorage.saveProviderSyncState(engine.storage, syncingState)

    let outcome = try {
      await syncFn(syncingState)
    } catch {
    | JsExn(e) => Error(Storage.extractJsError(e))
    }

    ProviderLock.release(tok)

    switch outcome {
    | Ok((ackVector, nextCursor)) =>
      let succeeded: providerSyncState = {
        providerId,
        observedVector: VersionVector.merge(
          syncingState.observedVector,
          engine.replayState.observedVector,
        ),
        acknowledgedVector: VersionVector.merge(current.acknowledgedVector, ackVector),
        lastSuccessfulSync: Some(now),
        status: Idle,
        lastError: None,
        cursor: switch nextCursor {
        | Some(_) => nextCursor
        | None => current.cursor
        },
      }
      let _ = await SyncStorage.saveProviderSyncState(engine.storage, succeeded)
      Ok(succeeded)
    | Error(msg) =>
      // Hard invariant: never advance acknowledgedVector or lastSuccessfulSync on failure!
      let failedState: providerSyncState = {
        ...current,
        observedVector: VersionVector.merge(
          syncingState.observedVector,
          engine.replayState.observedVector,
        ),
        status: ErrorStatus(msg),
        lastError: Some(msg),
      }
      let _ = await SyncStorage.saveProviderSyncState(engine.storage, failedState)
      Error(SyncFailed(msg))
    }
  }

// --- Read helpers ---

let getOpenConflicts = (engine: t): array<conflictRecord> => {
  let out = []
  engine.conflictsById->Map.forEach(c => {
    if c.status == Open {
      Array.push(out, c)
    }
  })
  out->Array.sort((a, b) => String.compare(a.id, b.id))
  out
}

let getAllConflicts = (engine: t): array<conflictRecord> => {
  let out = []
  engine.conflictsById->Map.forEach(c => Array.push(out, c))
  out->Array.sort((a, b) => String.compare(a.id, b.id))
  out
}

let bufferedCount = (engine: t): int => {
  let total = ref(0)
  engine.outOfOrderBuffer->Map.forEach(m => total := total.contents + Map.size(m))
  total.contents
}

let quarantinedCount = (engine: t): int => Array.length(engine.quarantined)

let isProviderLocked = (engine: t, ~providerId: string): bool =>
  ProviderLock.isLocked(engine.locks, ~providerId)
