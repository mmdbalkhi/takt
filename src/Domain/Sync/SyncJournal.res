// Pure, deterministic, idempotent replay engine for the append-only operation journal.
//
// Invariants:
// - Replaying an already-applied OperationId is a strict no-op.
// - Deleting an entity records a tombstone; journal entries are never discarded.
// - Field-level patches only touch fields explicitly marked Set(...).
// - Position/container ordering is stored independently of entity fields.
// - Unknown future operations are preserved verbatim in `unknownOperations`.
// - Snapshots are purely replay optimizations; corrupt/stale snapshots fall back
//   transparently to full replay from the journal.

open SyncTypes

type replayState = {
  tasks: Map.t<string, Types.task>,
  projects: Map.t<string, Types.project>,
  plans: Map.t<string, Types.plan>,
  dependencies: Map.t<string, Types.dependency>,
  workSessions: Map.t<string, Types.workSession>,
  tombstones: Map.t<string, tombstone>,
  positions: Map.t<string, positionEntry>,
  appliedOpIds: Set.t<string>,
  unknownOperations: array<journalOperation>,
  observedVector: versionVector,
}

type applyResult =
  | AppliedOp
  | SkippedDuplicate
  | IgnoredUnknownEntity
  | PreservedFutureOp
  | ReplayError(string)

let emptyState = (): replayState => {
  tasks: Map.make(),
  projects: Map.make(),
  plans: Map.make(),
  dependencies: Map.make(),
  workSessions: Map.make(),
  tombstones: Map.make(),
  positions: Map.make(),
  appliedOpIds: Set.make(),
  unknownOperations: [],
  observedVector: SyncCausality.VersionVector.empty(),
}

let cloneState = (s: replayState): replayState => {
  let copyMap = m => {
    let out = Map.make()
    m->Map.forEachWithKey((v, k) => Map.set(out, k, v))
    out
  }
  let appliedCopy = Set.make()
  s.appliedOpIds->Set.forEach(id => Set.add(appliedCopy, id))
  {
    tasks: copyMap(s.tasks),
    projects: copyMap(s.projects),
    plans: copyMap(s.plans),
    dependencies: copyMap(s.dependencies),
    workSessions: copyMap(s.workSessions),
    tombstones: copyMap(s.tombstones),
    positions: copyMap(s.positions),
    appliedOpIds: appliedCopy,
    unknownOperations: Array.copy(s.unknownOperations),
    observedVector: SyncCausality.VersionVector.copy(s.observedVector),
  }
}

let applyPatchField = (curr: 'a, patch: fieldPatch<'a>): 'a =>
  switch patch {
  | Unchanged => curr
  | Set(v) => v
  }

let applyTaskPatch = (t: Types.task, p: taskPatch, ~updatedAt: Types.timestamp): Types.task => {
  title: applyPatchField(t.title, p.title),
  description: applyPatchField(t.description, p.description),
  projectId: applyPatchField(t.projectId, p.projectId),
  planId: applyPatchField(t.planId, p.planId),
  planStepId: applyPatchField(t.planStepId, p.planStepId),
  status: applyPatchField(t.status, p.status),
  priority: applyPatchField(t.priority, p.priority),
  scheduledDate: applyPatchField(t.scheduledDate, p.scheduledDate),
  dueDate: applyPatchField(t.dueDate, p.dueDate),
  estimatedMinutes: applyPatchField(t.estimatedMinutes, p.estimatedMinutes),
  tags: applyPatchField(t.tags, p.tags),
  checklist: applyPatchField(t.checklist, p.checklist),
  recurrence: applyPatchField(t.recurrence, p.recurrence),
  sortOrder: applyPatchField(t.sortOrder, p.sortOrder),
  createdAt: t.createdAt,
  updatedAt,
  completedAt: applyPatchField(t.completedAt, p.completedAt),
  id: t.id,
}

let applyProjectPatch = (pr: Types.project, p: projectPatch, ~updatedAt: Types.timestamp): Types.project => {
  id: pr.id,
  name: applyPatchField(pr.name, p.name),
  description: applyPatchField(pr.description, p.description),
  color: applyPatchField(pr.color, p.color),
  archived: applyPatchField(pr.archived, p.archived),
  createdAt: pr.createdAt,
  updatedAt,
}

let applyPlanPatch = (pl: Types.plan, p: planPatch): Types.plan => {
  id: pl.id,
  projectId: applyPatchField(pl.projectId, p.projectId),
  name: applyPatchField(pl.name, p.name),
  description: applyPatchField(pl.description, p.description),
  status: applyPatchField(pl.status, p.status),
  steps: applyPatchField(pl.steps, p.steps),
  baseline: applyPatchField(pl.baseline, p.baseline),
  createdAt: pl.createdAt,
  activatedAt: applyPatchField(pl.activatedAt, p.activatedAt),
}

let applyDependencyPatch = (d: Types.dependency, p: dependencyPatch): Types.dependency => {
  id: d.id,
  predecessorId: applyPatchField(d.predecessorId, p.predecessorId),
  successorId: applyPatchField(d.successorId, p.successorId),
  lagDays: applyPatchField(d.lagDays, p.lagDays),
}

let applyWorkSessionPatch = (ws: Types.workSession, p: workSessionPatch): Types.workSession => {
  id: ws.id,
  taskId: applyPatchField(ws.taskId, p.taskId),
  startedAt: applyPatchField(ws.startedAt, p.startedAt),
  endedAt: applyPatchField(ws.endedAt, p.endedAt),
  note: applyPatchField(ws.note, p.note),
}

let isEntityDeleted = (state: replayState, kind: entityKind, entityId: string): bool => {
  let key = entityCompositeKey(kind, entityId)
  switch Map.get(state.tombstones, key) {
  | Some(tb) => Option.isNone(tb.restoredBy)
  | None => false
  }
}

let markApplied = (state: replayState, op: journalOperation): replayState => {
  let opIdStr = OperationId.toString(op.id)
  Set.add(state.appliedOpIds, opIdStr)
  let nextVec =
    SyncCausality.VersionVector.set(state.observedVector, op.deviceId, op.sequence)
  {...state, observedVector: SyncCausality.VersionVector.merge(nextVec, op.causalContext)}
}

// Applies a single journalOperation to `state` (returning updated state + outcome).
// Does NOT mutate the caller's replayState reference (clones maps on apply? Actually clones
// inside applyOperation so callers get referential transparency).
let applyOperation = (inputState: replayState, op: journalOperation): (replayState, applyResult) => {
  let opIdStr = OperationId.toString(op.id)
  if Set.has(inputState.appliedOpIds, opIdStr) {
    (inputState, SkippedDuplicate)
  } else {
    let state = cloneState(inputState)
    switch op.payload {
    | UnknownOperation(_) =>
      Array.push(state.unknownOperations, op)
      (markApplied(state, op), PreservedFutureOp)

    | EntityCreate({entityKind, entityId, data, position, containerKey}) =>
      let compKey = entityCompositeKey(entityKind, entityId)
      let posOk = switch position {
      | Some(pos) =>
        let container = switch containerKey {
        | Some(ck) => ck
        | None => "default"
        }
        Map.set(state.positions, compKey, {containerKey: container, position: pos})
      | None => ()
      }
      let _ = posOk
      switch entityKind {
      | TaskEntity =>
        switch Codecs.decodeTask(data) {
        | Error(e) => (inputState, ReplayError(`Task create decode failed: ${e}`))
        | Ok(task) =>
          Map.set(state.tasks, task.id, task)
          // Creating with explicit container if omitted uses task's scheduledDate bucket.
          if Option.isNone(Map.get(state.positions, compKey)) {
            Map.set(
              state.positions,
              compKey,
              {
                containerKey: containerKey->Option.getOr(taskContainerKey(task.scheduledDate)),
                position: position->Option.getOr(Position.fromLegacySortOrder(task.sortOrder)),
              },
            )
          }
          // Clear tombstone if previously deleted and re-created.
          switch Map.get(state.tombstones, compKey) {
          | Some(tb) => Map.set(state.tombstones, compKey, {...tb, restoredBy: Some(op.id)})
          | None => ()
          }
          (markApplied(state, op), AppliedOp)
        }
      | ProjectEntity =>
        switch Codecs.decodeProject(data) {
        | Error(e) => (inputState, ReplayError(`Project create decode failed: ${e}`))
        | Ok(proj) =>
          Map.set(state.projects, proj.id, proj)
          switch Map.get(state.tombstones, compKey) {
          | Some(tb) => Map.set(state.tombstones, compKey, {...tb, restoredBy: Some(op.id)})
          | None => ()
          }
          (markApplied(state, op), AppliedOp)
        }
      | PlanEntity =>
        switch Codecs.decodePlan(data) {
        | Error(e) => (inputState, ReplayError(`Plan create decode failed: ${e}`))
        | Ok(plan) =>
          Map.set(state.plans, plan.id, plan)
          switch Map.get(state.tombstones, compKey) {
          | Some(tb) => Map.set(state.tombstones, compKey, {...tb, restoredBy: Some(op.id)})
          | None => ()
          }
          (markApplied(state, op), AppliedOp)
        }
      | DependencyEntity =>
        switch Codecs.decodeDependency(data) {
        | Error(e) => (inputState, ReplayError(`Dependency create decode failed: ${e}`))
        | Ok(dep) =>
          Map.set(state.dependencies, dep.id, dep)
          switch Map.get(state.tombstones, compKey) {
          | Some(tb) => Map.set(state.tombstones, compKey, {...tb, restoredBy: Some(op.id)})
          | None => ()
          }
          (markApplied(state, op), AppliedOp)
        }
      | WorkSessionEntity =>
        switch Codecs.decodeWorkSession(data) {
        | Error(e) => (inputState, ReplayError(`WorkSession create decode failed: ${e}`))
        | Ok(ws) =>
          Map.set(state.workSessions, ws.id, ws)
          switch Map.get(state.tombstones, compKey) {
          | Some(tb) => Map.set(state.tombstones, compKey, {...tb, restoredBy: Some(op.id)})
          | None => ()
          }
          (markApplied(state, op), AppliedOp)
        }
      | SavedViewEntity | UnknownEntity(_) =>
        Array.push(state.unknownOperations, op)
        (markApplied(state, op), IgnoredUnknownEntity)
      }

    | EntityUpdate({entityKind, entityId, patch}) =>
      let compKey = entityCompositeKey(entityKind, entityId)
      switch (entityKind, patch) {
      | (TaskEntity, TaskPatch(tp)) =>
        switch Map.get(state.tasks, entityId) {
        | None => (markApplied(state, op), AppliedOp)
        | Some(existing) =>
          let updated = applyTaskPatch(existing, tp, ~updatedAt=op.timestamp)
          Map.set(state.tasks, entityId, updated)
          switch (tp.position, tp.containerKey) {
          | (Set(pos), Set(ck)) => Map.set(state.positions, compKey, {containerKey: ck, position: pos})
          | (Set(pos), Unchanged) =>
            let prevCk =
              Map.get(state.positions, compKey)->Option.mapOr(
                taskContainerKey(updated.scheduledDate),
                p => p.containerKey,
              )
            Map.set(state.positions, compKey, {containerKey: prevCk, position: pos})
          | (Unchanged, Set(ck)) =>
            let prevPos =
              Map.get(state.positions, compKey)->Option.mapOr(
                Position.fromLegacySortOrder(updated.sortOrder),
                p => p.position,
              )
            Map.set(state.positions, compKey, {containerKey: ck, position: prevPos})
          | (Unchanged, Unchanged) => ()
          }
          (markApplied(state, op), AppliedOp)
        }
      | (ProjectEntity, ProjectPatch(pp)) =>
        switch Map.get(state.projects, entityId) {
        | None => (markApplied(state, op), AppliedOp)
        | Some(existing) =>
          Map.set(state.projects, entityId, applyProjectPatch(existing, pp, ~updatedAt=op.timestamp))
          switch pp.position {
          | Set(pos) =>
            let prevCk = Map.get(state.positions, compKey)->Option.mapOr("projects", p => p.containerKey)
            Map.set(state.positions, compKey, {containerKey: prevCk, position: pos})
          | Unchanged => ()
          }
          (markApplied(state, op), AppliedOp)
        }
      | (PlanEntity, PlanPatch(pp)) =>
        switch Map.get(state.plans, entityId) {
        | None => (markApplied(state, op), AppliedOp)
        | Some(existing) =>
          Map.set(state.plans, entityId, applyPlanPatch(existing, pp))
          (markApplied(state, op), AppliedOp)
        }
      | (DependencyEntity, DependencyPatch(dp)) =>
        switch Map.get(state.dependencies, entityId) {
        | None => (markApplied(state, op), AppliedOp)
        | Some(existing) =>
          Map.set(state.dependencies, entityId, applyDependencyPatch(existing, dp))
          (markApplied(state, op), AppliedOp)
        }
      | (WorkSessionEntity, WorkSessionPatch(wp)) =>
        switch Map.get(state.workSessions, entityId) {
        | None => (markApplied(state, op), AppliedOp)
        | Some(existing) =>
          Map.set(state.workSessions, entityId, applyWorkSessionPatch(existing, wp))
          (markApplied(state, op), AppliedOp)
        }
      | _ =>
        Array.push(state.unknownOperations, op)
        (markApplied(state, op), IgnoredUnknownEntity)
      }

    | EntityDelete({entityKind, entityId, reason}) =>
      // Preserve tombstone permanently; live entity map entry is retained under tombstone
      // so `entity.restore` can bring the entity back cleanly without losing history.
      let compKey = entityCompositeKey(entityKind, entityId)
      Map.set(
        state.tombstones,
        compKey,
        {
          entityKind,
          entityId,
          deletedBy: op.id,
          deletedAt: op.timestamp,
          reason,
          restoredBy: None,
        },
      )
      (markApplied(state, op), AppliedOp)

    | EntityRestore({entityKind, entityId}) =>
      let compKey = entityCompositeKey(entityKind, entityId)
      switch Map.get(state.tombstones, compKey) {
      | Some(tb) => Map.set(state.tombstones, compKey, {...tb, restoredBy: Some(op.id)})
      | None => ()
      }
      (markApplied(state, op), AppliedOp)

    | EntityMove({entityKind, entityId, toContainer, position, _}) =>
      let compKey = entityCompositeKey(entityKind, entityId)
      let prev = Map.get(state.positions, compKey)
      let nextContainer =
        toContainer->Option.getOr(prev->Option.mapOr("default", p => p.containerKey))
      let nextPos =
        position->Option.getOr(prev->Option.mapOr(Position.defaultPosition, p => p.position))
      Map.set(state.positions, compKey, {containerKey: nextContainer, position: nextPos})
      // If a task is moved to a "date:YYYY-MM-DD" or "unscheduled" container, update scheduledDate too.
      if entityKind == TaskEntity {
        switch (Map.get(state.tasks, entityId), toContainer) {
        | (Some(t), Some("unscheduled")) =>
          Map.set(state.tasks, entityId, {...t, scheduledDate: None, updatedAt: op.timestamp})
        | (Some(t), Some(ck)) if String.startsWith(ck, "date:") =>
          let dateStr = String.slice(ck, ~start=5)
          switch DateOnly.fromString(dateStr) {
          | Ok(d) =>
            Map.set(state.tasks, entityId, {...t, scheduledDate: Some(d), updatedAt: op.timestamp})
          | Error(_) => ()
          }
        | _ => ()
        }
      }
      (markApplied(state, op), AppliedOp)

    | EntityReorder({entityKind, entityId, containerKey, position}) =>
      let compKey = entityCompositeKey(entityKind, entityId)
      Map.set(state.positions, compKey, {containerKey, position})
      (markApplied(state, op), AppliedOp)
    }
  }
}

// Replays operations deterministically and idempotently.
// Causal depth (longest dependency chain) orders an operation after everything in its
// causal context; OperationId breaks ties between concurrent operations. This keeps
// replay deterministic while ensuring a conflict resolution op is never overwritten by
// the causally older remote write it resolved.
let replay = (~baseState: option<replayState>=None, ops: array<journalOperation>): (
  replayState,
  array<string>,
) => {
  let byId = Map.make()
  ops->Array.forEach(op => Map.set(byId, OperationId.toString(op.id), op))
  let depths = Map.make()
  let inProgress = Set.make()
  let rec depth = (op: journalOperation): int => {
    let key = OperationId.toString(op.id)
    switch Map.get(depths, key) {
    | Some(d) => d
    | None =>
      if Set.has(inProgress, key) {
        0
      } else {
        Set.add(inProgress, key)
        let d = ref(0)
        op.causalContext->Dict.forEachWithKey((seq, devKey) => {
          let depKey = `${devKey}:${Int.toString(seq)}`
          if depKey != key {
            switch Map.get(byId, depKey) {
            | Some(depOp) => d := Pervasives.max(d.contents, depth(depOp) + 1)
            | None => ()
            }
          }
        })
        Map.set(depths, key, d.contents)
        d.contents
      }
    }
  }
  let sorted = Array.copy(ops)
  sorted->Array.sort((a, b) => {
    let byDepth = Int.compare(depth(a), depth(b))
    byDepth != 0.0 ? byDepth : OperationId.compare(a.id, b.id)
  })
  let curr = ref(baseState->Option.getOr(emptyState()))
  let errors = []
  sorted->Array.forEach(op => {
    let (next, outcome) = applyOperation(curr.contents, op)
    curr := next
    switch outcome {
    | ReplayError(msg) => Array.push(errors, `${OperationId.toString(op.id)}: ${msg}`)
    | AppliedOp | SkippedDuplicate | IgnoredUnknownEntity | PreservedFutureOp => ()
    }
  })
  (curr.contents, errors)
}

// Live (non-tombstoned) projections sorted cleanly by independent position where applicable.
let liveTasks = (state: replayState): array<Types.task> => {
  let out = []
  state.tasks->Map.forEachWithKey((t, id) => {
    if !isEntityDeleted(state, TaskEntity, id) {
      Array.push(out, t)
    }
  })
  out->Array.sort((a, b) => {
    let posA =
      Map.get(state.positions, entityCompositeKey(TaskEntity, a.id))->Option.mapOr(
        Position.fromLegacySortOrder(a.sortOrder),
        p => p.position,
      )
    let posB =
      Map.get(state.positions, entityCompositeKey(TaskEntity, b.id))->Option.mapOr(
        Position.fromLegacySortOrder(b.sortOrder),
        p => p.position,
      )
    Position.compareWithTieBreak(posA, a.id, posB, b.id)
  })
  out
}

let liveProjects = (state: replayState): array<Types.project> => {
  let out = []
  state.projects->Map.forEachWithKey((p, id) => {
    if !isEntityDeleted(state, ProjectEntity, id) {
      Array.push(out, p)
    }
  })
  out
}

let livePlans = (state: replayState): array<Types.plan> => {
  let out = []
  state.plans->Map.forEachWithKey((pl, id) => {
    if !isEntityDeleted(state, PlanEntity, id) {
      Array.push(out, pl)
    }
  })
  out
}

let liveDependencies = (state: replayState): array<Types.dependency> => {
  let out = []
  state.dependencies->Map.forEachWithKey((d, id) => {
    if !isEntityDeleted(state, DependencyEntity, id) {
      Array.push(out, d)
    }
  })
  out
}

let liveWorkSessions = (state: replayState): array<Types.workSession> => {
  let out = []
  state.workSessions->Map.forEachWithKey((ws, id) => {
    if !isEntityDeleted(state, WorkSessionEntity, id) {
      Array.push(out, ws)
    }
  })
  out
}

let getPosition = (state: replayState, kind: entityKind, entityId: string): option<positionEntry> =>
  Map.get(state.positions, entityCompositeKey(kind, entityId))

// Snapshot serialization & checksum verification.
let encodeReplayState = (state: replayState): JSON.t => {
  let tasks = []
  state.tasks->Map.forEach(t => Array.push(tasks, Codecs.encodeTask(t)))
  let projects = []
  state.projects->Map.forEach(p => Array.push(projects, Codecs.encodeProject(p)))
  let plans = []
  state.plans->Map.forEach(pl => Array.push(plans, Codecs.encodePlan(pl)))
  let dependencies = []
  state.dependencies->Map.forEach(d => Array.push(dependencies, Codecs.encodeDependency(d)))
  let workSessions = []
  state.workSessions->Map.forEach(ws => Array.push(workSessions, Codecs.encodeWorkSession(ws)))
  let tombstones = []
  state.tombstones->Map.forEach(tb => Array.push(tombstones, SyncCodecs.encodeTombstone(tb)))
  let positions = Dict.make()
  state.positions->Map.forEachWithKey((pe, k) =>
    Dict.set(positions, k, SyncCodecs.encodePositionEntry(pe))
  )
  let appliedIds = Set.values(state.appliedOpIds)->Array.fromIterator
  let unknownOps = state.unknownOperations->Array.map(SyncCodecs.encodeJournalOperation)

  JSON.Encode.object(
    Dict.fromArray([
      ("tasks", JSON.Encode.array(tasks)),
      ("projects", JSON.Encode.array(projects)),
      ("plans", JSON.Encode.array(plans)),
      ("dependencies", JSON.Encode.array(dependencies)),
      ("workSessions", JSON.Encode.array(workSessions)),
      ("tombstones", JSON.Encode.array(tombstones)),
      ("positions", JSON.Encode.object(positions)),
      ("appliedOpIds", JSON.Encode.array(appliedIds->Array.map(JSON.Encode.string))),
      ("unknownOperations", JSON.Encode.array(unknownOps)),
      ("observedVector", SyncCodecs.encodeVersionVector(state.observedVector)),
    ]),
  )
}

let decodeListFromObj = (
  obj: dict<JSON.t>,
  key: string,
  dec: JSON.t => result<'a, string>,
): result<array<'a>, string> =>
  switch Dict.get(obj, key) {
  | None => Ok([])
  | Some(v) => Codecs.decodeArrayWith(v, dec, key)
  }

let decodeReplayState = (json: JSON.t): result<replayState, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Snapshot state must be a JSON object.")
  | Some(obj) =>
    switch (
      decodeListFromObj(obj, "tasks", Codecs.decodeTask),
      decodeListFromObj(obj, "projects", Codecs.decodeProject),
      decodeListFromObj(obj, "plans", Codecs.decodePlan),
      decodeListFromObj(obj, "dependencies", Codecs.decodeDependency),
      decodeListFromObj(obj, "workSessions", Codecs.decodeWorkSession),
      decodeListFromObj(obj, "tombstones", SyncCodecs.decodeTombstone),
      decodeListFromObj(obj, "unknownOperations", SyncCodecs.decodeJournalOperation),
      Codecs.getStringArray(obj, "appliedOpIds"),
      Dict.get(obj, "observedVector")->Option.mapOr(
        Ok(SyncCausality.VersionVector.empty()),
        SyncCodecs.decodeVersionVector,
      ),
    ) {
    | (
        Ok(tasks),
        Ok(projects),
        Ok(plans),
        Ok(deps),
        Ok(sessions),
        Ok(tombstones),
        Ok(unknownOperations),
        Ok(appliedIds),
        Ok(observedVector),
      ) =>
      let st = emptyState()
      tasks->Array.forEach(t => Map.set(st.tasks, t.id, t))
      projects->Array.forEach(p => Map.set(st.projects, p.id, p))
      plans->Array.forEach(pl => Map.set(st.plans, pl.id, pl))
      deps->Array.forEach(d => Map.set(st.dependencies, d.id, d))
      sessions->Array.forEach(ws => Map.set(st.workSessions, ws.id, ws))
      tombstones->Array.forEach(tb =>
        Map.set(st.tombstones, entityCompositeKey(tb.entityKind, tb.entityId), tb)
      )
      appliedIds->Array.forEach(id => Set.add(st.appliedOpIds, id))
      switch Dict.get(obj, "positions")->Option.flatMap(JSON.Decode.object) {
      | None => ()
      | Some(pObj) =>
        pObj->Dict.forEachWithKey((pv, k) => {
          switch SyncCodecs.decodePositionEntry(pv) {
          | Ok(entry) => Map.set(st.positions, k, entry)
          | Error(_) => ()
          }
        })
      }
      Ok({...st, unknownOperations, observedVector})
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

let buildSnapshot = (state: replayState, ~id: string, ~now: Types.timestamp): snapshot => {
  let encoded = encodeReplayState(state)
  let raw = JSON.stringify(encoded)
  let checksum = SyncCodecs.computeChecksum(raw)
  {
    id,
    schemaVersion: currentSyncSchemaVersion,
    protocolVersion: currentProtocolVersion,
    createdAt: now,
    coveredVector: SyncCausality.VersionVector.copy(state.observedVector),
    checksum,
    state: encoded,
  }
}

let verifySnapshot = (snap: snapshot): result<replayState, string> =>
  if snap.schemaVersion != currentSyncSchemaVersion {
    Error(
      `Snapshot schemaVersion ${Int.toString(snap.schemaVersion)} does not match current ${Int.toString(currentSyncSchemaVersion)}.`,
    )
  } else {
    let raw = JSON.stringify(snap.state)
    let actual = SyncCodecs.computeChecksum(raw)
    if actual != snap.checksum {
      Error(`Snapshot checksum mismatch (expected ${snap.checksum}, got ${actual}).`)
    } else {
      decodeReplayState(snap.state)
    }
  }

type restoreReport = {
  state: replayState,
  usedSnapshot: bool,
  snapshotFallbackReason: option<string>,
  replayErrors: array<string>,
}

// Restores materialized state using a valid snapshot + journal tail,
// or falls back automatically to full journal replay when missing/corrupt.
let restoreFromSnapshotOrReplay = (
  ~snapshot: option<snapshot>,
  ~operations: array<journalOperation>,
): restoreReport => {
  switch snapshot {
  | None =>
    let (state, replayErrors) = replay(operations)
    {state, usedSnapshot: false, snapshotFallbackReason: None, replayErrors}
  | Some(snap) =>
    switch verifySnapshot(snap) {
    | Error(reason) =>
      let (state, replayErrors) = replay(operations)
      {
        state,
        usedSnapshot: false,
        snapshotFallbackReason: Some(reason),
        replayErrors,
      }
    | Ok(baseState) =>
      let (state, replayErrors) = replay(~baseState=Some(baseState), operations)
      {state, usedSnapshot: true, snapshotFallbackReason: None, replayErrors}
    }
  }
}

// Computes minimal field-level patch between two task snapshots (avoids whole-entity overwrite).
let diffTaskPatch = (prev: Types.task, next: Types.task): taskPatch => {
  let checklistChanged =
    JSON.stringify(JSON.Encode.array(prev.checklist->Array.map(Codecs.encodeChecklistItem))) !=
      JSON.stringify(JSON.Encode.array(next.checklist->Array.map(Codecs.encodeChecklistItem)))
  let tagsChanged =
    JSON.stringify(JSON.Encode.array(prev.tags->Array.map(JSON.Encode.string))) !=
      JSON.stringify(JSON.Encode.array(next.tags->Array.map(JSON.Encode.string)))
  {
    title: prev.title == next.title ? Unchanged : Set(next.title),
    description: prev.description == next.description ? Unchanged : Set(next.description),
    projectId: prev.projectId == next.projectId ? Unchanged : Set(next.projectId),
    planId: prev.planId == next.planId ? Unchanged : Set(next.planId),
    planStepId: prev.planStepId == next.planStepId ? Unchanged : Set(next.planStepId),
    status: prev.status == next.status ? Unchanged : Set(next.status),
    priority: prev.priority == next.priority ? Unchanged : Set(next.priority),
    scheduledDate: prev.scheduledDate == next.scheduledDate ? Unchanged : Set(next.scheduledDate),
    dueDate: prev.dueDate == next.dueDate ? Unchanged : Set(next.dueDate),
    estimatedMinutes: prev.estimatedMinutes == next.estimatedMinutes
      ? Unchanged
      : Set(next.estimatedMinutes),
    tags: tagsChanged ? Set(next.tags) : Unchanged,
    checklist: checklistChanged ? Set(next.checklist) : Unchanged,
    recurrence: prev.recurrence == next.recurrence ? Unchanged : Set(next.recurrence),
    sortOrder: prev.sortOrder == next.sortOrder ? Unchanged : Set(next.sortOrder),
    completedAt: prev.completedAt == next.completedAt ? Unchanged : Set(next.completedAt),
    position: Unchanged,
    containerKey: Unchanged,
  }
}

let diffProjectPatch = (prev: Types.project, next: Types.project): projectPatch => {
  name: prev.name == next.name ? Unchanged : Set(next.name),
  description: prev.description == next.description ? Unchanged : Set(next.description),
  color: prev.color == next.color ? Unchanged : Set(next.color),
  archived: prev.archived == next.archived ? Unchanged : Set(next.archived),
  position: Unchanged,
}
