// Local-only write path for task/project mutations.
//
// Every mutation is appended to the immutable operation journal and its
// materialized row is written in the SAME IndexedDB transaction, so a crash can
// never leave the workspace ahead of or behind the operation log.
//
// Ordering: reorders emit one `entity.reorder` with a fractional `Position` key
// (never N sibling updates). `sortOrder` remains a UI cache; `orderTasks`
// derives it from journal positions on load.

open SyncTypes

type t = {
  storage: Storage.t,
  deviceId: DeviceId.t,
}

let connect = async (
  ~storage: Storage.t,
  ~generateUuid: unit => string,
  ~now: Types.timestamp,
): result<t, Storage.storageError> =>
  switch await SyncStorage.ensureLocalDevice(storage, ~generateUuid, ~now) {
  | Error(e) => Error(e)
  | Ok(device) => Ok({storage, deviceId: device.id})
  }

let replay = async (ctx: t): result<SyncJournal.replayState, Storage.storageError> =>
  await SyncStorage.replayWorkspace(ctx.storage)

let commit = async (
  ctx: t,
  ~state: SyncJournal.replayState,
  ~payloads: array<operationPayload>,
  ~stateOps: array<IndexedDB.batchOp>,
  ~now: Types.timestamp,
): result<unit, Storage.storageError> =>
  switch await SyncStorage.appendLocalOperations(
    ctx.storage,
    ~deviceId=ctx.deviceId,
    ~causalContext=state.observedVector,
    ~payloads,
    ~stateOps,
    ~timestamp=now,
  ) {
  | Error(e) => Error(e)
  | Ok(_) => Ok()
  }

// --- Position helpers ---

let taskPosition = (state: SyncJournal.replayState, task: Types.task): string =>
  switch SyncJournal.getPosition(state, TaskEntity, task.id) {
  | Some(entry) => entry.position
  | None => Position.fromLegacySortOrder(task.sortOrder)
  }

let projectPosition = (state: SyncJournal.replayState, projectId: string): string =>
  switch SyncJournal.getPosition(state, ProjectEntity, projectId) {
  | Some(entry) => entry.position
  | None => Position.defaultPosition
  }

let lastPosition = (positions: array<string>): option<string> => {
  let best = ref(None)
  positions->Array.forEach(pos =>
    switch best.contents {
    | None => best := Some(pos)
    | Some(current) =>
      if String.compare(pos, current) == Ordering.greater {
        best := Some(pos)
      }
    }
  )
  best.contents
}

let lastTaskPosition = (state: SyncJournal.replayState, ~containerKey: string): option<string> => {
  let positions = []
  SyncJournal.liveTasks(state)->Array.forEach(task => {
    if taskContainerKey(task.scheduledDate) == containerKey {
      Array.push(positions, taskPosition(state, task))
    }
  })
  lastPosition(positions)
}

let taskPositionAtEnd = (
  state: SyncJournal.replayState,
  ~containerKey: string,
): result<string, string> => Position.between(lastTaskPosition(state, ~containerKey), None)

let lastProjectPosition = (state: SyncJournal.replayState): option<string> => {
  let positions = []
  SyncJournal.liveProjects(state)->Array.forEach(project => {
    Array.push(positions, projectPosition(state, project.id))
  })
  lastPosition(positions)
  }

// --- Task payload builders ---

let taskCreatePayload = (~task: Types.task, ~position: string): operationPayload =>
  EntityCreate({
    entityKind: TaskEntity,
    entityId: task.id,
    data: Codecs.encodeTask(task),
    position: Some(position),
    containerKey: Some(taskContainerKey(task.scheduledDate)),
  })

// Builds a field-level update from `prev` (the UI's view of the entity) and
// materializes the journal-applied result so the row always equals replay state.
let taskUpsert = (
  state: SyncJournal.replayState,
  ~prev: option<Types.task>,
  next: Types.task,
): result<(operationPayload, Types.task), Storage.storageError> =>
  switch Map.get(state.tasks, next.id) {
  | None =>
    let position = switch prev {
    | Some(p) => Position.fromLegacySortOrder(p.sortOrder)
    | None =>
      switch taskPositionAtEnd(state, ~containerKey=taskContainerKey(next.scheduledDate)) {
      | Ok(pos) => pos
      | Error(_) => Position.fromLegacySortOrder(next.sortOrder)
      }
    }
    Ok((taskCreatePayload(~task=next, ~position), next))
  | Some(base) =>
    let diff = SyncJournal.diffTaskPatch(prev->Option.getOr(base), next)
    let nextContainer = taskContainerKey(next.scheduledDate)
    let patchResult = if taskContainerKey(base.scheduledDate) == nextContainer {
      Ok(diff)
    } else {
      taskPositionAtEnd(state, ~containerKey=nextContainer)->Result.map(position =>
        {...diff, containerKey: Set(nextContainer), position: Set(position)}
      )
    }
    patchResult
    ->Result.map(patch => {
      let materialized = SyncJournal.applyTaskPatch(base, patch, ~updatedAt=next.updatedAt)
      (
        EntityUpdate({entityKind: TaskEntity, entityId: next.id, patch: TaskPatch(patch)}),
        materialized,
      )
    })
    ->Result.mapError(msg => Storage.WriteFailed(msg))
  }

let taskStateOps = (row: Types.task, ~event: Types.activityEvent): array<IndexedDB.batchOp> => [
  IndexedDB.putOp(Migrations.Stores.tasks, Codecs.encodeTask(row)),
  IndexedDB.putOp(Migrations.Stores.activityEvents, Codecs.encodeActivityEvent(event)),
]

// --- Task writers ---

let saveTaskMutation = async (
  ctx: t,
  mutation: Commands.taskMutation,
  ~prev: option<Types.task>,
): result<unit, Storage.storageError> =>
  switch await replay(ctx) {
  | Error(e) => Error(e)
  | Ok(state) =>
    switch taskUpsert(state, ~prev, mutation.task) {
    | Error(e) => Error(e)
    | Ok((payload, row)) =>
      await commit(
        ctx,
        ~state,
        ~payloads=[payload],
        ~stateOps=taskStateOps(row, ~event=mutation.event),
        ~now=mutation.task.updatedAt,
      )
    }
  }

let saveTaskBatch = async (
  ctx: t,
  batch: Commands.batchTaskMutation,
  ~prevTasks: array<Types.task>,
): result<unit, Storage.storageError> =>
  switch await replay(ctx) {
  | Error(e) => Error(e)
  | Ok(state) =>
    let prevById = Map.make()
    prevTasks->Array.forEach(task => Map.set(prevById, task.id, task))
    let payloads = []
    let stateOps = [
      IndexedDB.putOp(
        Migrations.Stores.activityEvents,
        Codecs.encodeActivityEvent(batch.event),
      ),
    ]
    let error = ref(None)
    batch.tasks->Array.forEach(next => {
      if Option.isNone(error.contents) {
        switch taskUpsert(state, ~prev=Map.get(prevById, next.id), next) {
        | Error(e) => error := Some(e)
        | Ok((payload, row)) => {
            Array.push(payloads, payload)
            Array.push(stateOps, IndexedDB.putOp(Migrations.Stores.tasks, Codecs.encodeTask(row)))
          }
        }
      }
    })
    switch error.contents {
    | Some(e) => Error(e)
    | None =>
      await commit(ctx, ~state, ~payloads, ~stateOps, ~now=batch.event.occurredAt)
    }
  }

let commitTaskDeletion = async (
  ctx: t,
  deletion: Commands.taskDeletion,
): result<unit, Storage.storageError> =>
  switch await replay(ctx) {
  | Error(e) => Error(e)
  | Ok(state) =>
    let reason = Some("Deleted from app")
    let payloads = [
      EntityDelete({entityKind: TaskEntity, entityId: deletion.taskId, reason}),
    ]
    let stateOps = [
      IndexedDB.deleteOp(Migrations.Stores.tasks, deletion.taskId),
      IndexedDB.putOp(
        Migrations.Stores.activityEvents,
        Codecs.encodeActivityEvent(deletion.event),
      ),
    ]
    deletion.removedDependencyIds->Array.forEach(dependencyId => {
      Array.push(payloads, EntityDelete({entityKind: DependencyEntity, entityId: dependencyId, reason}))
      Array.push(
        stateOps,
        IndexedDB.deleteOp(Migrations.Stores.dependencies, dependencyId),
      )
    })
    deletion.removedWorkSessionIds->Array.forEach(sessionId => {
      Array.push(payloads, EntityDelete({entityKind: WorkSessionEntity, entityId: sessionId, reason}))
      Array.push(stateOps, IndexedDB.deleteOp(Migrations.Stores.workSessions, sessionId))
    })
    await commit(ctx, ~state, ~payloads, ~stateOps, ~now=deletion.event.occurredAt)
  }

// Emits one position-based reorder for `taskId` at `targetIndex` in `orderedTasks`.
// Sibling sortOrder values are intentionally not written: the journal is the
// ordering source and `orderTasks` rebuilds the UI cache on load.
let reorderTask = async (
  ctx: t,
  ~orderedTasks: array<Types.task>,
  ~taskId: string,
  ~targetIndex: int,
  ~now: Types.timestamp,
): result<unit, Storage.storageError> =>
  switch await replay(ctx) {
  | Error(e) => Error(e)
  | Ok(state) =>
    switch orderedTasks->Array.find(task => task.id == taskId) {
    | None => Error(Storage.WriteFailed("Task to reorder was not found."))
    | Some(task) =>
      let without = orderedTasks->Array.filter(t => t.id != taskId)
      let length = Array.length(without)
      let index = targetIndex < 0 ? 0 : targetIndex > length ? length : targetIndex
      let before = index > 0 ? Some(taskPosition(state, without->Array.getUnsafe(index - 1))) : None
      let after = index < length ? Some(taskPosition(state, without->Array.getUnsafe(index))) : None
      switch Position.between(before, after) {
      | Error(msg) => Error(Storage.WriteFailed(msg))
      | Ok(position) =>
        await commit(
          ctx,
          ~state,
          ~payloads=[
            EntityReorder({
              entityKind: TaskEntity,
              entityId: taskId,
              containerKey: taskContainerKey(task.scheduledDate),
              position,
            }),
          ],
          ~stateOps=[],
          ~now,
        )
      }
    }
  }

// Rebuilds the legacy integer sortOrder cache from journal positions.
let orderTasks = async (ctx: t, ~tasks: array<Types.task>): array<Types.task> =>
  switch await replay(ctx) {
  | Error(_) => tasks
  | Ok(state) =>
    let copy = Array.copy(tasks)
    copy->Array.sort((a, b) =>
      Position.compareWithTieBreak(taskPosition(state, a), a.id, taskPosition(state, b), b.id)
    )
    copy->Array.mapWithIndex((task, index) => {...task, sortOrder: index})
  }

// --- Project writers ---

let saveProjectMutation = async (
  ctx: t,
  mutation: Commands.projectMutation,
): result<unit, Storage.storageError> =>
  switch await replay(ctx) {
  | Error(e) => Error(e)
  | Ok(state) =>
    let next = mutation.project
    let payloadAndRow = switch Map.get(state.projects, next.id) {
    | None =>
      let position = switch lastProjectPosition(state) {
      | None => Position.defaultPosition
      | Some(last) => Position.between(Some(last), None)->Result.getOr(Position.defaultPosition)
      }
      Ok((
        EntityCreate({
          entityKind: ProjectEntity,
          entityId: next.id,
          data: Codecs.encodeProject(next),
          position: Some(position),
          containerKey: Some("projects"),
        }),
        next,
      ))
    | Some(base) =>
      let patch = SyncJournal.diffProjectPatch(base, next)
      Ok((
        EntityUpdate({entityKind: ProjectEntity, entityId: next.id, patch: ProjectPatch(patch)}),
        SyncJournal.applyProjectPatch(base, patch, ~updatedAt=next.updatedAt),
      ))
    }
    switch payloadAndRow {
    | Error(e) => Error(e)
    | Ok((payload, row)) =>
      await commit(
        ctx,
        ~state,
        ~payloads=[payload],
        ~stateOps=[
          IndexedDB.putOp(Migrations.Stores.projects, Codecs.encodeProject(row)),
          IndexedDB.putOp(
            Migrations.Stores.activityEvents,
            Codecs.encodeActivityEvent(mutation.event),
          ),
        ],
        ~now=next.updatedAt,
      )
    }
  }

let commitProjectDeletion = async (
  ctx: t,
  deletion: Commands.projectDeletion,
  ~prevTasks: array<Types.task>,
): result<unit, Storage.storageError> =>
  switch await replay(ctx) {
  | Error(e) => Error(e)
  | Ok(state) =>
    let prevById = Map.make()
    prevTasks->Array.forEach(task => Map.set(prevById, task.id, task))
    let payloads = [
      EntityDelete({
        entityKind: ProjectEntity,
        entityId: deletion.projectId,
        reason: Some("Deleted from app"),
      }),
    ]
    let stateOps = [
      IndexedDB.deleteOp(Migrations.Stores.projects, deletion.projectId),
      IndexedDB.putOp(
        Migrations.Stores.activityEvents,
        Codecs.encodeActivityEvent(deletion.event),
      ),
    ]
    let error = ref(None)
    deletion.unlinkedTasks->Array.forEach(next => {
      if Option.isNone(error.contents) {
        switch taskUpsert(state, ~prev=Map.get(prevById, next.id), next) {
        | Error(e) => error := Some(e)
        | Ok((payload, row)) => {
            Array.push(payloads, payload)
            Array.push(stateOps, IndexedDB.putOp(Migrations.Stores.tasks, Codecs.encodeTask(row)))
          }
        }
      }
    })
    switch error.contents {
    | Some(e) => Error(e)
    | None =>
      await commit(ctx, ~state, ~payloads, ~stateOps, ~now=deletion.event.occurredAt)
    }
  }

// --- One-time journal bootstrap for pre-existing materialized rows ---

let bootstrap = async (
  ctx: t,
  ~tasks: array<Types.task>,
  ~projects: array<Types.project>,
  ~now: Types.timestamp,
): result<unit, Storage.storageError> =>
  switch await replay(ctx) {
  | Error(e) => Error(e)
  | Ok(state) =>
    let payloads = []
    projects->Array.forEachWithIndex((project, index) => {
      let known =
        Option.isSome(Map.get(state.projects, project.id)) ||
        SyncJournal.isEntityDeleted(state, ProjectEntity, project.id)
      if !known {
        Array.push(
          payloads,
          EntityCreate({
            entityKind: ProjectEntity,
            entityId: project.id,
            data: Codecs.encodeProject(project),
            position: Some(Position.fromLegacySortOrder(index)),
            containerKey: Some("projects"),
          }),
        )
      }
    })
    tasks->Array.forEach(task => {
      let known =
        Option.isSome(Map.get(state.tasks, task.id)) ||
        SyncJournal.isEntityDeleted(state, TaskEntity, task.id)
      if !known {
        Array.push(
          payloads,
          taskCreatePayload(~task, ~position=Position.fromLegacySortOrder(task.sortOrder)),
        )
      }
    })
    if Array.length(payloads) == 0 {
      Ok()
    } else {
      await commit(ctx, ~state, ~payloads, ~stateOps=[], ~now)
    }
  }
