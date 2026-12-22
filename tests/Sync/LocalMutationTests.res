// Integration tests for the app-layer local mutation path.
// Verifies task/project mutations append valid operations to IndexedDB,
// materialize rows atomically, and replay to the same state.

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

let devUuid = "30303030-3030-4030-8030-303030303030"

let encodeTasksJson = (tasks: array<Types.task>): string => {
  let sorted = Array.copy(tasks)
  sorted->Array.sort((a, b) => String.compare(a.id, b.id))
  JSON.stringify(JSON.Encode.array(sorted->Array.map(Codecs.encodeTask)))
}

let encodeProjectsJson = (projects: array<Types.project>): string => {
  let sorted = Array.copy(projects)
  sorted->Array.sort((a, b) => String.compare(a.id, b.id))
  JSON.stringify(JSON.Encode.array(sorted->Array.map(Codecs.encodeProject)))
}

let taskIds = (tasks: array<Types.task>): array<string> => tasks->Array.map(t => t.id)

let sameStrings = (a: array<string>, b: array<string>): bool => {
  if Array.length(a) != Array.length(b) {
    false
  } else {
    let ok = ref(true)
    for i in 0 to Array.length(a) - 1 {
      if ok.contents && a->Array.getUnsafe(i) != b->Array.getUnsafe(i) {
        ok := false
      }
    }
    ok.contents
  }
}

let run = async () => {
  passed := 0
  failed := 0

  let dbName = "yatl_local_mutations_test"
  let _ = await IndexedDB.deleteDatabase(dbName)
  let storage = (await Storage.openStore(~dbName))->Result.getOrThrow
  let journal =
    (await LocalMutations.connect(~storage, ~generateUuid=() => devUuid, ~now=1000.0))->Result.getOrThrow

  let d1 = DateOnly.fromString("2026-12-20")->Result.getOrThrow
  let d2 = DateOnly.fromString("2026-12-21")->Result.getOrThrow

  // 1. Project create -> EntityCreate with position + container.
  let projMut =
    Commands.planCreateProject(
      ~projectId="proj-1",
      ~eventId="ev-proj-1",
      ~name="Alpha",
      ~description="desc",
      ~color="#112233",
      ~now=1100.0,
    )->Result.getOrThrow
  let _ = (await LocalMutations.saveProjectMutation(journal, projMut))->Result.getOrThrow
  let opsAfterProjectCreate = (await SyncStorage.loadAllOperations(storage))->Result.getOrThrow
  let projectCreateOk = switch opsAfterProjectCreate {
  | [op] =>
    switch op.payload {
    | EntityCreate({entityKind: ProjectEntity, entityId, data, position: Some(_), containerKey: Some("projects")}) =>
      entityId == "proj-1" &&
      switch Codecs.decodeProject(data) {
      | Ok(p) => p.name == "Alpha" && p.description == "desc"
      | Error(_) => false
      }
    | _ => false
    }
  | _ => false
  }
  assertTrue(
    "project create appends EntityCreate to IndexedDB",
    projectCreateOk,
    "expected one EntityCreate(ProjectEntity) with position and projects container",
  )

  // 2. Project update -> field-level patch (only changed field is Set).
  let state1: AppState.t = {...AppState.empty(~today=d1), projects: [projMut.project]}
  let projUpd =
    Commands.planUpdateProject(
      state1,
      ~projectId="proj-1",
      ~eventId="ev-proj-2",
      ~name="Alpha renamed",
      ~description="desc",
      ~color="#112233",
      ~archived=false,
      ~now=1200.0,
    )->Result.getOrThrow
  let _ = (await LocalMutations.saveProjectMutation(journal, projUpd))->Result.getOrThrow
  let opsAfterProjectUpdate = (await SyncStorage.loadAllOperations(storage))->Result.getOrThrow
  let projectUpdateOk = switch (opsAfterProjectUpdate->Array.getUnsafe(1)).payload {
  | EntityUpdate({entityKind: ProjectEntity, entityId: "proj-1", patch: ProjectPatch(patch)}) =>
    patch.name == Set("Alpha renamed") &&
    patch.description == Unchanged &&
    patch.color == Unchanged &&
    patch.archived == Unchanged
  | _ => false
  }
  assertTrue(
    "project update appends field-level ProjectPatch",
    Array.length(opsAfterProjectUpdate) == 2 && projectUpdateOk,
    "expected second op to set only name",
  )

  // 3. Task creates A, B, C (C linked to project) with journal positions.
  let state2: AppState.t = {...state1, projects: [projUpd.project]}
  let taskMutA =
    Commands.planCreateTask(
      state2,
      ~taskId="task-a",
      ~eventId="ev-a",
      ~title="A",
      ~scheduledDate=Some(d1),
      ~now=1300.0,
    )->Result.getOrThrow
  let state3: AppState.t = {...state2, tasks: [taskMutA.task]}
  let taskMutB =
    Commands.planCreateTask(
      state3,
      ~taskId="task-b",
      ~eventId="ev-b",
      ~title="B",
      ~scheduledDate=Some(d1),
      ~now=1301.0,
    )->Result.getOrThrow
  let state4: AppState.t = {...state3, tasks: [taskMutA.task, taskMutB.task]}
  let taskMutC =
    Commands.planCreateTask(
      state4,
      ~taskId="task-c",
      ~eventId="ev-c",
      ~title="C",
      ~projectId=Some("proj-1"),
      ~scheduledDate=Some(d1),
      ~now=1302.0,
    )->Result.getOrThrow
  let _ = (await LocalMutations.saveTaskMutation(journal, taskMutA, ~prev=None))->Result.getOrThrow
  let _ = (await LocalMutations.saveTaskMutation(journal, taskMutB, ~prev=None))->Result.getOrThrow
  let _ = (await LocalMutations.saveTaskMutation(journal, taskMutC, ~prev=None))->Result.getOrThrow

  let opsAfterTaskCreates = (await SyncStorage.loadAllOperations(storage))->Result.getOrThrow
  let taskCreateOk = switch (opsAfterTaskCreates->Array.getUnsafe(2)).payload {
  | EntityCreate({entityKind: TaskEntity, entityId: "task-a", position: Some(_), containerKey: Some("date:2026-12-20")}) =>
    true
  | _ => false
  }
  assertTrue(
    "task create appends EntityCreate with container + position",
    Array.length(opsAfterTaskCreates) == 5 && taskCreateOk,
    "expected 5 ops and task-a create with date container",
  )

  // 4. Task update (title only) -> field-level patch, no whole-entity replacement.
  let state5: AppState.t = {...state4, tasks: [taskMutA.task, taskMutB.task, taskMutC.task]}
  let updatePatch: Task.updateTaskInput = {
    title: Some("A edited"),
    description: None,
    projectId: None,
    status: None,
    priority: None,
    scheduledDate: None,
    dueDate: None,
    estimatedMinutes: None,
    tags: None,
    checklist: None,
    recurrence: None,
    sortOrder: None,
  }
  let taskUpd =
    Commands.planUpdateTask(
      state5,
      ~taskId="task-a",
      ~eventId="ev-a-upd",
      ~patch=updatePatch,
      ~now=1400.0,
    )->Result.getOrThrow
  let _ =
    (await LocalMutations.saveTaskMutation(journal, taskUpd, ~prev=Some(taskMutA.task)))->Result.getOrThrow
  let opsAfterTaskUpdate = (await SyncStorage.loadAllOperations(storage))->Result.getOrThrow
  let taskUpdateOk = switch (opsAfterTaskUpdate->Array.getUnsafe(5)).payload {
  | EntityUpdate({entityKind: TaskEntity, entityId: "task-a", patch: TaskPatch(patch)}) =>
    patch.title == Set("A edited") &&
    patch.description == Unchanged &&
    patch.position == Unchanged &&
    patch.containerKey == Unchanged
  | _ => false
  }
  assertTrue(
    "task update appends field-level TaskPatch",
    Array.length(opsAfterTaskUpdate) == 6 && taskUpdateOk,
    "expected only title Set on task-a update",
  )

  // 5. Reorder -> exactly one EntityReorder with a Position between neighbors.
  let orderedBefore = [taskUpd.task, taskMutB.task, taskMutC.task]
  let _ =
    (await LocalMutations.reorderTask(
      journal,
      ~orderedTasks=orderedBefore,
      ~taskId="task-a",
      ~targetIndex=2,
      ~now=1500.0,
    ))->Result.getOrThrow
  let opsAfterReorder = (await SyncStorage.loadAllOperations(storage))->Result.getOrThrow
  let replayAfterReorder = (await SyncStorage.replayWorkspace(storage))->Result.getOrThrow
  let reorderOpOk = switch (opsAfterReorder->Array.getUnsafe(6)).payload {
  | EntityReorder({entityKind: TaskEntity, entityId: "task-a", containerKey: "date:2026-12-20", position}) =>
    String.length(position) > 0
  | _ => false
  }
  assertTrue(
    "reorder appends one EntityReorder with position key",
    Array.length(opsAfterReorder) == 7 &&
    reorderOpOk &&
    sameStrings(taskIds(SyncJournal.liveTasks(replayAfterReorder)), ["task-b", "task-c", "task-a"]),
    "expected single EntityReorder and live order B,C,A",
  )

  // 6. Move to another date -> containerKey + position update.
  let stateAfterReorder: AppState.t = {
    ...state5,
    tasks: [taskUpd.task, taskMutB.task, taskMutC.task],
  }
  let movePatch: Task.updateTaskInput = {
    ...updatePatch,
    title: None,
    scheduledDate: Some(Some(d2)),
  }
  let taskMoved =
    Commands.planUpdateTask(
      stateAfterReorder,
      ~taskId="task-a",
      ~eventId="ev-a-move",
      ~patch=movePatch,
      ~now=1600.0,
    )->Result.getOrThrow
  let _ =
    (await LocalMutations.saveTaskMutation(journal, taskMoved, ~prev=Some(taskUpd.task)))->Result.getOrThrow
  let opsAfterMove = (await SyncStorage.loadAllOperations(storage))->Result.getOrThrow
  let replayAfterMove = (await SyncStorage.replayWorkspace(storage))->Result.getOrThrow
  let movePatchOk = switch (opsAfterMove->Array.getUnsafe(7)).payload {
  | EntityUpdate({entityKind: TaskEntity, entityId: "task-a", patch: TaskPatch(patch)}) =>
    patch.scheduledDate == Set(Some(d2)) &&
    patch.containerKey == Set("date:2026-12-21") &&
    switch patch.position {
    | Set(_) => true
    | Unchanged => false
    }
  | _ => false
  }
  let movedPositionOk = switch SyncJournal.getPosition(replayAfterMove, TaskEntity, "task-a") {
  | Some(entry) => entry.containerKey == "date:2026-12-21"
  | None => false
  }
  assertTrue(
    "task date move updates containerKey and position",
    Array.length(opsAfterMove) == 8 && movePatchOk && movedPositionOk,
    "expected scheduledDate/containerKey/position in patch and new container in replay",
  )

  // 7. Delete -> tombstone; journal history retained; materialized row removed.
  let stateBeforeDelete: AppState.t = {
    ...stateAfterReorder,
    tasks: [taskMoved.task, taskMutB.task, taskMutC.task],
  }
  let deletion =
    Commands.planDeleteTask(
      stateBeforeDelete,
      ~taskId="task-b",
      ~eventId="ev-b-del",
      ~now=1700.0,
    )->Result.getOrThrow
  let _ = (await LocalMutations.commitTaskDeletion(journal, deletion))->Result.getOrThrow
  let opsAfterDelete = (await SyncStorage.loadAllOperations(storage))->Result.getOrThrow
  let replayAfterDelete = (await SyncStorage.replayWorkspace(storage))->Result.getOrThrow
  let (_, materializedTasksAfterDelete, _, _, _, _) =
    (await Storage.loadFullWorkspace(storage))->Result.getOrThrow
  let deleteOpOk = switch (opsAfterDelete->Array.getUnsafe(8)).payload {
  | EntityDelete({entityKind: TaskEntity, entityId: "task-b", reason: Some(_)}) => true
  | _ => false
  }
  assertTrue(
    "task delete records tombstone and removes materialized row",
    Array.length(opsAfterDelete) == 9 &&
    deleteOpOk &&
    SyncJournal.isEntityDeleted(replayAfterDelete, TaskEntity, "task-b") &&
    !(materializedTasksAfterDelete->Array.some(t => t.id == "task-b")),
    "expected tombstone op, retained history, and removed row",
  )

  // 8. Project delete -> project tombstone + unlink task via field patch.
  let stateBeforeProjectDelete: AppState.t = {
    ...stateBeforeDelete,
    projects: [projUpd.project],
    tasks: [taskMoved.task, taskMutC.task],
  }
  let projectDeletion =
    Commands.planDeleteProject(
      stateBeforeProjectDelete,
      ~projectId="proj-1",
      ~eventId="ev-proj-del",
      ~now=1800.0,
    )->Result.getOrThrow
  let _ =
    (await LocalMutations.commitProjectDeletion(
      journal,
      projectDeletion,
      ~prevTasks=stateBeforeProjectDelete.tasks,
    ))->Result.getOrThrow
  let opsAfterProjectDelete = (await SyncStorage.loadAllOperations(storage))->Result.getOrThrow
  let replayAfterProjectDelete = (await SyncStorage.replayWorkspace(storage))->Result.getOrThrow
  let (materializedProjects, materializedTasks, _, _, _, _) =
    (await Storage.loadFullWorkspace(storage))->Result.getOrThrow
  let unlinkOk = switch (opsAfterProjectDelete->Array.getUnsafe(10)).payload {
  | EntityUpdate({entityKind: TaskEntity, entityId: "task-c", patch: TaskPatch(patch)}) =>
    patch.projectId == Set(None) && patch.title == Unchanged
  | _ => false
  }
  assertTrue(
    "project delete tombstones project and unlinks tasks via patch",
    Array.length(opsAfterProjectDelete) == 11 &&
    unlinkOk &&
    Array.length(materializedProjects) == 0 &&
    materializedTasks->Array.find(t => t.id == "task-c")->Option.mapOr(false, t => Option.isNone(t.projectId)) &&
    SyncJournal.isEntityDeleted(replayAfterProjectDelete, ProjectEntity, "proj-1"),
    "expected project tombstone + task-c projectId unlink",
  )

  // 9. Replay matches materialized state and reconstructed order.
  let replayLiveTasks = SyncJournal.liveTasks(replayAfterProjectDelete)
  let replayLiveProjects = SyncJournal.liveProjects(replayAfterProjectDelete)
  let orderedTasks = await LocalMutations.orderTasks(journal, ~tasks=materializedTasks)
  let replayMatches =
    encodeTasksJson(replayLiveTasks) == encodeTasksJson(materializedTasks) &&
    encodeProjectsJson(replayLiveProjects) == encodeProjectsJson(materializedProjects)
  assertTrue(
    "replay matches materialized workspace rows",
    replayMatches,
    "replayed tasks/projects differ from materialized rows",
  )
  assertTrue(
    "journal positions reconstruct materialized task order",
    sameStrings(taskIds(orderedTasks), taskIds(replayLiveTasks)),
    "orderTasks does not match replay liveTasks order",
  )

  Storage.close(storage)
  {"passed": passed.contents, "failed": failed.contents}
}
