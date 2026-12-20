// Atomic repository adapter over IndexedDB for yatl.

open Types

type storageError =
  | OpenFailed(string)
  | ReadFailed(string)
  | WriteFailed(string)
  | DecodeFailed(string)

let storageErrorToString = (err: storageError): string =>
  switch err {
  | OpenFailed(msg) => `Could not open local database: ${msg}`
  | ReadFailed(msg) => `Could not read local data: ${msg}`
  | WriteFailed(msg) => `Could not save local data: ${msg}`
  | DecodeFailed(msg) => `Stored record is invalid: ${msg}`
  }

let extractJsError: 'a => string = %raw(`function (err) {
  if (!err) return 'Unknown storage error';
  if (typeof err === 'string') return err;
  if (err.message) return String(err.message);
  return String(err);
}`)

type t = {db: IndexedDB.db}

let openStore = async (~dbName: string=Migrations.dbName): result<t, storageError> => {
  try {
    let db = await IndexedDB.openDatabase(
      dbName,
      Migrations.currentVersion,
      Migrations.applyMigrations,
    )
    // Persist schema version metadata idempotently.
    let metaRecord = Codecs.encodeMetadataRecord(
      ~key="schemaVersion",
      ~value=JSON.Encode.float(Int.toFloat(Migrations.currentVersion)),
    )
    await IndexedDB.commitBatch(
      db,
      [Migrations.Stores.metadata],
      [IndexedDB.putOp(Migrations.Stores.metadata, metaRecord)],
    )
    Ok({db: db})
  } catch {
  | JsExn(e) => Error(OpenFailed(extractJsError(e)))
  }
}

let close = (storage: t): unit => IndexedDB.closeDatabase(storage.db)

let getSchemaVersion = async (storage: t): result<option<int>, storageError> => {
  try {
    let raw = await IndexedDB.getByKey(storage.db, Migrations.Stores.metadata, "schemaVersion")
    switch Nullable.toOption(raw) {
    | None => Ok(None)
    | Some(json) =>
      switch JSON.Decode.object(json)->Option.flatMap(o => Dict.get(o, "value")) {
      | Some(v) => Ok(JSON.Decode.float(v)->Option.map(Float.toInt))
      | None => Ok(None)
      }
    }
  } catch {
  | JsExn(e) => Error(ReadFailed(extractJsError(e)))
  }
}

let decodeAll = (
  items: array<JSON.t>,
  decoder: JSON.t => result<'a, string>,
): result<array<'a>, storageError> => {
  let out = []
  let err = ref(None)
  items->Array.forEach(item => {
    if Option.isNone(err.contents) {
      switch decoder(item) {
      | Ok(v) => Array.push(out, v)
      | Error(msg) => err := Some(DecodeFailed(msg))
      }
    }
  })
  switch err.contents {
  | Some(e) => Error(e)
  | None => Ok(out)
  }
}

let loadTasksAndEvents = async (storage: t): result<
  (array<task>, array<activityEvent>),
  storageError,
> => {
  try {
    let rawTasks = await IndexedDB.getAll(storage.db, Migrations.Stores.tasks)
    let rawEvents = await IndexedDB.getAll(storage.db, Migrations.Stores.activityEvents)
    switch (
      decodeAll(rawTasks, Codecs.decodeTask),
      decodeAll(rawEvents, Codecs.decodeActivityEvent),
    ) {
    | (Ok(tasks), Ok(events)) => Ok((tasks, events))
    | (Error(e), _) | (_, Error(e)) => Error(e)
    }
  } catch {
  | JsExn(e) => Error(ReadFailed(extractJsError(e)))
  }
}

let getTaskById = async (storage: t, id: string): result<option<task>, storageError> => {
  try {
    let raw = await IndexedDB.getByKey(storage.db, Migrations.Stores.tasks, id)
    switch Nullable.toOption(raw) {
    | None => Ok(None)
    | Some(json) =>
      Codecs.decodeTask(json)
      ->Result.map(t => Some(t))
      ->Result.mapError(msg => DecodeFailed(msg))
    }
  } catch {
  | JsExn(e) => Error(ReadFailed(extractJsError(e)))
  }
}

// Atomically persists a task and its corresponding activity event in one readwrite transaction.
let saveTaskMutation = async (storage: t, mutation: Commands.taskMutation): result<
  unit,
  storageError,
> => {
  try {
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.tasks, Migrations.Stores.activityEvents],
      [
        IndexedDB.putOp(Migrations.Stores.tasks, Codecs.encodeTask(mutation.task)),
        IndexedDB.putOp(
          Migrations.Stores.activityEvents,
          Codecs.encodeActivityEvent(mutation.event),
        ),
      ],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

// Atomically deletes a task, any dependency edges touching it, and appends its deletion activity event.
let commitTaskDeletion = async (storage: t, deletion: Commands.taskDeletion): result<
  unit,
  storageError,
> => {
  try {
    let ops = [
      IndexedDB.deleteOp(Migrations.Stores.tasks, deletion.taskId),
      IndexedDB.putOp(
        Migrations.Stores.activityEvents,
        Codecs.encodeActivityEvent(deletion.event),
      ),
    ]
    deletion.removedDependencyIds->Array.forEach(depId =>
      Array.push(ops, IndexedDB.deleteOp(Migrations.Stores.dependencies, depId))
    )
    deletion.removedWorkSessionIds->Array.forEach(sessionId =>
      Array.push(ops, IndexedDB.deleteOp(Migrations.Stores.workSessions, sessionId))
    )
    await IndexedDB.commitBatch(
      storage.db,
      [
        Migrations.Stores.tasks,
        Migrations.Stores.dependencies,
        Migrations.Stores.workSessions,
        Migrations.Stores.activityEvents,
      ],
      ops,
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

// Atomically replaces tasks and events (used by validated JSON restore).
let replaceTasksAndEvents = async (
  storage: t,
  ~tasks: array<task>,
  ~events: array<activityEvent>,
): result<unit, storageError> => {
  try {
    let ops = [
      IndexedDB.clearOp(Migrations.Stores.tasks),
      IndexedDB.clearOp(Migrations.Stores.activityEvents),
    ]
    tasks->Array.forEach(t =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.tasks, Codecs.encodeTask(t)))
    )
    events->Array.forEach(e =>
      Array.push(
        ops,
        IndexedDB.putOp(Migrations.Stores.activityEvents, Codecs.encodeActivityEvent(e)),
      )
    )
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.tasks, Migrations.Stores.activityEvents],
      ops,
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let loadAll = async (storage: t): result<
  (array<project>, array<task>, array<activityEvent>),
  storageError,
> => {
  try {
    let rawProjects = await IndexedDB.getAll(storage.db, Migrations.Stores.projects)
    let rawTasks = await IndexedDB.getAll(storage.db, Migrations.Stores.tasks)
    let rawEvents = await IndexedDB.getAll(storage.db, Migrations.Stores.activityEvents)
    switch (
      decodeAll(rawProjects, Codecs.decodeProject),
      decodeAll(rawTasks, Codecs.decodeTask),
      decodeAll(rawEvents, Codecs.decodeActivityEvent),
    ) {
    | (Ok(projects), Ok(tasks), Ok(events)) => Ok((projects, tasks, events))
    | (Error(e), _, _) | (_, Error(e), _) | (_, _, Error(e)) => Error(e)
    }
  } catch {
  | JsExn(e) => Error(ReadFailed(extractJsError(e)))
  }
}

let saveProjectMutation = async (storage: t, mutation: Commands.projectMutation): result<
  unit,
  storageError,
> => {
  try {
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.projects, Migrations.Stores.activityEvents],
      [
        IndexedDB.putOp(Migrations.Stores.projects, Codecs.encodeProject(mutation.project)),
        IndexedDB.putOp(
          Migrations.Stores.activityEvents,
          Codecs.encodeActivityEvent(mutation.event),
        ),
      ],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

// Atomically deletes a project, unlinks its tasks, and writes the deletion event in one transaction.
let commitProjectDeletion = async (storage: t, deletion: Commands.projectDeletion): result<
  unit,
  storageError,
> => {
  try {
    let ops = [
      IndexedDB.deleteOp(Migrations.Stores.projects, deletion.projectId),
      IndexedDB.putOp(
        Migrations.Stores.activityEvents,
        Codecs.encodeActivityEvent(deletion.event),
      ),
    ]
    deletion.unlinkedTasks->Array.forEach(t =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.tasks, Codecs.encodeTask(t)))
    )
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.projects, Migrations.Stores.tasks, Migrations.Stores.activityEvents],
      ops,
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let saveTaskBatch = async (storage: t, batch: Commands.batchTaskMutation): result<
  unit,
  storageError,
> => {
  try {
    let ops = [
      IndexedDB.putOp(
        Migrations.Stores.activityEvents,
        Codecs.encodeActivityEvent(batch.event),
      ),
    ]
    batch.tasks->Array.forEach(t =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.tasks, Codecs.encodeTask(t)))
    )
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.tasks, Migrations.Stores.activityEvents],
      ops,
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

// Atomically replaces projects, tasks, and activityEvents during validated JSON backup restore.
let replaceAll = async (
  storage: t,
  ~projects: array<project>,
  ~tasks: array<task>,
  ~events: array<activityEvent>,
): result<unit, storageError> => {
  try {
    let ops = [
      IndexedDB.clearOp(Migrations.Stores.projects),
      IndexedDB.clearOp(Migrations.Stores.tasks),
      IndexedDB.clearOp(Migrations.Stores.activityEvents),
    ]
    projects->Array.forEach(p =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.projects, Codecs.encodeProject(p)))
    )
    tasks->Array.forEach(t =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.tasks, Codecs.encodeTask(t)))
    )
    events->Array.forEach(e =>
      Array.push(
        ops,
        IndexedDB.putOp(Migrations.Stores.activityEvents, Codecs.encodeActivityEvent(e)),
      )
    )
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.projects, Migrations.Stores.tasks, Migrations.Stores.activityEvents],
      ops,
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let loadWorkspace = async (storage: t): result<
  (array<project>, array<task>, array<plan>, array<dependency>, array<activityEvent>),
  storageError,
> => {
  try {
    let rawProjects = await IndexedDB.getAll(storage.db, Migrations.Stores.projects)
    let rawTasks = await IndexedDB.getAll(storage.db, Migrations.Stores.tasks)
    let rawPlans = await IndexedDB.getAll(storage.db, Migrations.Stores.plans)
    let rawDeps = await IndexedDB.getAll(storage.db, Migrations.Stores.dependencies)
    let rawEvents = await IndexedDB.getAll(storage.db, Migrations.Stores.activityEvents)
    switch (
      decodeAll(rawProjects, Codecs.decodeProject),
      decodeAll(rawTasks, Codecs.decodeTask),
      decodeAll(rawPlans, Codecs.decodePlan),
      decodeAll(rawDeps, Codecs.decodeDependency),
      decodeAll(rawEvents, Codecs.decodeActivityEvent),
    ) {
    | (Ok(projects), Ok(tasks), Ok(plans), Ok(deps), Ok(events)) =>
      Ok((projects, tasks, plans, deps, events))
    | (Error(e), _, _, _, _)
    | (_, Error(e), _, _, _)
    | (_, _, Error(e), _, _)
    | (_, _, _, Error(e), _)
    | (_, _, _, _, Error(e)) =>
      Error(e)
    }
  } catch {
  | JsExn(e) => Error(ReadFailed(extractJsError(e)))
  }
}

let saveDependencyMutation = async (storage: t, mutation: Commands.dependencyMutation): result<
  unit,
  storageError,
> => {
  try {
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.dependencies, Migrations.Stores.activityEvents],
      [
        IndexedDB.putOp(
          Migrations.Stores.dependencies,
          Codecs.encodeDependency(mutation.dependency),
        ),
        IndexedDB.putOp(
          Migrations.Stores.activityEvents,
          Codecs.encodeActivityEvent(mutation.event),
        ),
      ],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let commitDependencyDeletion = async (storage: t, deletion: Commands.dependencyDeletion): result<
  unit,
  storageError,
> => {
  try {
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.dependencies, Migrations.Stores.activityEvents],
      [
        IndexedDB.deleteOp(Migrations.Stores.dependencies, deletion.dependencyId),
        IndexedDB.putOp(
          Migrations.Stores.activityEvents,
          Codecs.encodeActivityEvent(deletion.event),
        ),
      ],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let savePlanMutation = async (storage: t, mutation: Commands.planMutation): result<
  unit,
  storageError,
> => {
  try {
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.plans, Migrations.Stores.activityEvents],
      [
        IndexedDB.putOp(Migrations.Stores.plans, Codecs.encodePlan(mutation.plan)),
        IndexedDB.putOp(
          Migrations.Stores.activityEvents,
          Codecs.encodeActivityEvent(mutation.event),
        ),
      ],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let commitPlanDeletion = async (storage: t, deletion: Commands.planDeletion): result<
  unit,
  storageError,
> => {
  try {
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.plans, Migrations.Stores.activityEvents],
      [
        IndexedDB.deleteOp(Migrations.Stores.plans, deletion.planId),
        IndexedDB.putOp(
          Migrations.Stores.activityEvents,
          Codecs.encodeActivityEvent(deletion.event),
        ),
      ],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let replaceWorkspace = async (
  storage: t,
  ~projects: array<project>,
  ~tasks: array<task>,
  ~plans: array<plan>,
  ~dependencies: array<dependency>,
  ~events: array<activityEvent>,
): result<unit, storageError> => {
  try {
    let ops = [
      IndexedDB.clearOp(Migrations.Stores.projects),
      IndexedDB.clearOp(Migrations.Stores.tasks),
      IndexedDB.clearOp(Migrations.Stores.plans),
      IndexedDB.clearOp(Migrations.Stores.dependencies),
      IndexedDB.clearOp(Migrations.Stores.activityEvents),
    ]
    projects->Array.forEach(p =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.projects, Codecs.encodeProject(p)))
    )
    tasks->Array.forEach(t =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.tasks, Codecs.encodeTask(t)))
    )
    plans->Array.forEach(p =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.plans, Codecs.encodePlan(p)))
    )
    dependencies->Array.forEach(d =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.dependencies, Codecs.encodeDependency(d)))
    )
    events->Array.forEach(e =>
      Array.push(
        ops,
        IndexedDB.putOp(Migrations.Stores.activityEvents, Codecs.encodeActivityEvent(e)),
      )
    )
    await IndexedDB.commitBatch(
      storage.db,
      [
        Migrations.Stores.projects,
        Migrations.Stores.tasks,
        Migrations.Stores.plans,
        Migrations.Stores.dependencies,
        Migrations.Stores.activityEvents,
      ],
      ops,
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

// Atomically commits plan activation: freezes baseline on plan, creates all linked tasks,
// creates all DAG dependency edges, and appends the PlanActivated event.
let commitPlanActivation = async (storage: t, activation: Commands.planActivation): result<
  unit,
  storageError,
> => {
  try {
    let ops = [
      IndexedDB.putOp(Migrations.Stores.plans, Codecs.encodePlan(activation.plan)),
      IndexedDB.putOp(
        Migrations.Stores.activityEvents,
        Codecs.encodeActivityEvent(activation.event),
      ),
    ]
    activation.tasks->Array.forEach(t =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.tasks, Codecs.encodeTask(t)))
    )
    activation.dependencies->Array.forEach(d =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.dependencies, Codecs.encodeDependency(d)))
    )
    await IndexedDB.commitBatch(
      storage.db,
      [
        Migrations.Stores.plans,
        Migrations.Stores.tasks,
        Migrations.Stores.dependencies,
        Migrations.Stores.activityEvents,
      ],
      ops,
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let saveWorkSessionMutation = async (storage: t, mutation: Commands.workSessionMutation): result<
  unit,
  storageError,
> => {
  try {
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.workSessions, Migrations.Stores.activityEvents],
      [
        IndexedDB.putOp(
          Migrations.Stores.workSessions,
          Codecs.encodeWorkSession(mutation.session),
        ),
        IndexedDB.putOp(
          Migrations.Stores.activityEvents,
          Codecs.encodeActivityEvent(mutation.event),
        ),
      ],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let commitWorkSessionDeletion = async (
  storage: t,
  deletion: Commands.workSessionDeletion,
): result<unit, storageError> => {
  try {
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.workSessions, Migrations.Stores.activityEvents],
      [
        IndexedDB.deleteOp(Migrations.Stores.workSessions, deletion.sessionId),
        IndexedDB.putOp(
          Migrations.Stores.activityEvents,
          Codecs.encodeActivityEvent(deletion.event),
        ),
      ],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let loadFullWorkspace = async (storage: t): result<
  (
    array<project>,
    array<task>,
    array<plan>,
    array<dependency>,
    array<workSession>,
    array<activityEvent>,
  ),
  storageError,
> => {
  try {
    let rawProjects = await IndexedDB.getAll(storage.db, Migrations.Stores.projects)
    let rawTasks = await IndexedDB.getAll(storage.db, Migrations.Stores.tasks)
    let rawPlans = await IndexedDB.getAll(storage.db, Migrations.Stores.plans)
    let rawDeps = await IndexedDB.getAll(storage.db, Migrations.Stores.dependencies)
    let rawSessions = await IndexedDB.getAll(storage.db, Migrations.Stores.workSessions)
    let rawEvents = await IndexedDB.getAll(storage.db, Migrations.Stores.activityEvents)
    switch (
      decodeAll(rawProjects, Codecs.decodeProject),
      decodeAll(rawTasks, Codecs.decodeTask),
      decodeAll(rawPlans, Codecs.decodePlan),
      decodeAll(rawDeps, Codecs.decodeDependency),
      decodeAll(rawSessions, Codecs.decodeWorkSession),
      decodeAll(rawEvents, Codecs.decodeActivityEvent),
    ) {
    | (Ok(projects), Ok(tasks), Ok(plans), Ok(deps), Ok(sessions), Ok(events)) =>
      Ok((projects, tasks, plans, deps, sessions, events))
    | (Error(e), _, _, _, _, _)
    | (_, Error(e), _, _, _, _)
    | (_, _, Error(e), _, _, _)
    | (_, _, _, Error(e), _, _)
    | (_, _, _, _, Error(e), _)
    | (_, _, _, _, _, Error(e)) =>
      Error(e)
    }
  } catch {
  | JsExn(e) => Error(ReadFailed(extractJsError(e)))
  }
}

let replaceFullWorkspace = async (
  storage: t,
  ~projects: array<project>,
  ~tasks: array<task>,
  ~plans: array<plan>,
  ~dependencies: array<dependency>,
  ~workSessions: array<workSession>,
  ~events: array<activityEvent>,
): result<unit, storageError> => {
  try {
    let ops = [
      IndexedDB.clearOp(Migrations.Stores.projects),
      IndexedDB.clearOp(Migrations.Stores.tasks),
      IndexedDB.clearOp(Migrations.Stores.plans),
      IndexedDB.clearOp(Migrations.Stores.dependencies),
      IndexedDB.clearOp(Migrations.Stores.workSessions),
      IndexedDB.clearOp(Migrations.Stores.activityEvents),
    ]
    projects->Array.forEach(p =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.projects, Codecs.encodeProject(p)))
    )
    tasks->Array.forEach(t =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.tasks, Codecs.encodeTask(t)))
    )
    plans->Array.forEach(p =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.plans, Codecs.encodePlan(p)))
    )
    dependencies->Array.forEach(d =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.dependencies, Codecs.encodeDependency(d)))
    )
    workSessions->Array.forEach(s =>
      Array.push(ops, IndexedDB.putOp(Migrations.Stores.workSessions, Codecs.encodeWorkSession(s)))
    )
    events->Array.forEach(e =>
      Array.push(
        ops,
        IndexedDB.putOp(Migrations.Stores.activityEvents, Codecs.encodeActivityEvent(e)),
      )
    )
    await IndexedDB.commitBatch(
      storage.db,
      [
        Migrations.Stores.projects,
        Migrations.Stores.tasks,
        Migrations.Stores.plans,
        Migrations.Stores.dependencies,
        Migrations.Stores.workSessions,
        Migrations.Stores.activityEvents,
      ],
      ops,
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let saveFocusTimer = async (storage: t, timer: focusTimerState): result<unit, storageError> => {
  try {
    let record = Codecs.encodeMetadataRecord(
      ~key="focusTimer",
      ~value=Codecs.encodeFocusTimer(timer),
    )
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.metadata],
      [IndexedDB.putOp(Migrations.Stores.metadata, record)],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let clearFocusTimer = async (storage: t): result<unit, storageError> => {
  try {
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.metadata],
      [IndexedDB.deleteOp(Migrations.Stores.metadata, "focusTimer")],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let loadFocusTimer = async (storage: t): result<option<focusTimerState>, storageError> => {
  try {
    let raw = await IndexedDB.getByKey(storage.db, Migrations.Stores.metadata, "focusTimer")
    switch Nullable.toOption(raw) {
    | None => Ok(None)
    | Some(json) =>
      let val = JSON.Decode.object(json)->Option.flatMap(o => Dict.get(o, "value"))
      Ok(val->Option.flatMap(Codecs.decodeFocusTimer))
    }
  } catch {
  | JsExn(e) => Error(ReadFailed(extractJsError(e)))
  }
}

let saveSavedViews = async (storage: t, views: array<savedFilterView>): result<
  unit,
  storageError,
> => {
  try {
    let record = Codecs.encodeMetadataRecord(
      ~key="savedViews",
      ~value=JSON.Encode.array(views->Array.map(Codecs.encodeSavedView)),
    )
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.metadata],
      [IndexedDB.putOp(Migrations.Stores.metadata, record)],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let loadSavedViews = async (storage: t): result<array<savedFilterView>, storageError> => {
  try {
    let raw = await IndexedDB.getByKey(storage.db, Migrations.Stores.metadata, "savedViews")
    switch Nullable.toOption(raw) {
    | None => Ok([])
    | Some(json) =>
      let arr =
        JSON.Decode.object(json)
        ->Option.flatMap(o => Dict.get(o, "value"))
        ->Option.flatMap(JSON.Decode.array)
      switch arr {
      | None => Ok([])
      | Some(items) => Ok(items->Array.filterMap(Codecs.decodeSavedView))
      }
    }
  } catch {
  | JsExn(e) => Error(ReadFailed(extractJsError(e)))
  }
}

let saveTheme = async (storage: t, themeKey: string): result<unit, storageError> => {
  try {
    let record = Codecs.encodeMetadataRecord(
      ~key="theme",
      ~value=JSON.Encode.string(themeKey),
    )
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.metadata],
      [IndexedDB.putOp(Migrations.Stores.metadata, record)],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let loadTheme = async (storage: t): result<option<string>, storageError> => {
  try {
    let raw = await IndexedDB.getByKey(storage.db, Migrations.Stores.metadata, "theme")
    switch Nullable.toOption(raw) {
    | None => Ok(None)
    | Some(json) =>
      let val =
        JSON.Decode.object(json)
        ->Option.flatMap(o => Dict.get(o, "value"))
        ->Option.flatMap(JSON.Decode.string)
      Ok(val)
    }
  } catch {
  | JsExn(e) => Error(ReadFailed(extractJsError(e)))
  }
}

let saveCalendarSystem = async (storage: t, systemKey: string): result<unit, storageError> => {
  try {
    let record = Codecs.encodeMetadataRecord(
      ~key="calendarSystem",
      ~value=JSON.Encode.string(systemKey),
    )
    await IndexedDB.commitBatch(
      storage.db,
      [Migrations.Stores.metadata],
      [IndexedDB.putOp(Migrations.Stores.metadata, record)],
    )
    Ok()
  } catch {
  | JsExn(e) => Error(WriteFailed(extractJsError(e)))
  }
}

let loadCalendarSystem = async (storage: t): result<option<string>, storageError> => {
  try {
    let raw = await IndexedDB.getByKey(storage.db, Migrations.Stores.metadata, "calendarSystem")
    switch Nullable.toOption(raw) {
    | None => Ok(None)
    | Some(json) =>
      let val =
        JSON.Decode.object(json)
        ->Option.flatMap(o => Dict.get(o, "value"))
        ->Option.flatMap(JSON.Decode.string)
      Ok(val)
    }
  } catch {
  | JsExn(e) => Error(ReadFailed(extractJsError(e)))
  }
}



