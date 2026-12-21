// IndexedDB persistence & backup round-trip tests (executed with fake-indexeddb in Node).

open Types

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

let run = async () => {
  let dbName = "yatl_test_suite"
  let _ = await IndexedDB.deleteDatabase(dbName)

  // 1. Open database & verify schema version metadata
  switch await Storage.openStore(~dbName) {
  | Error(e) =>
    assertTrue("Open IndexedDB yatl_test_suite", false, Storage.storageErrorToString(e))
  | Ok(store1) =>
    switch await Storage.getSchemaVersion(store1) {
    | Ok(Some(v)) =>
      assertTrue(
        `Schema version metadata recorded as ${Int.toString(Migrations.currentVersion)}`,
        v == Migrations.currentVersion,
        `got ${Int.toString(v)}`,
      )
    | _ =>
      assertTrue(
        `Schema version metadata recorded as ${Int.toString(Migrations.currentVersion)}`,
        false,
        "missing schemaVersion",
      )
    }

    // 2. Create task + atomic activity event
    let today = DateOnly.fromString("2026-12-19")->Result.getOr({year: 2026, month: 12, day: 19})
    let initialState = AppState.empty(~today)
    switch Commands.planCreateTask(
      initialState,
      ~taskId="task-1",
      ~eventId="evt-1",
      ~title="Verify IndexedDB round-trip",
      ~description="First vertical slice test",
      ~status=Todo,
      ~priority=High,
      ~scheduledDate=Some(today),
      ~estimatedMinutes=Some(25),
      ~tags=["persistence", "mvp"],
      ~now=1700000000000.0,
    ) {
    | Error(e) => assertTrue("Plan create task", false, domainErrorToString(e))
    | Ok(createMut) =>
      switch await Storage.saveTaskMutation(store1, createMut) {
      | Error(e) => assertTrue("Persist created task", false, Storage.storageErrorToString(e))
      | Ok() =>
        assertTrue("Persist created task atomically", true, "")
        // Simulate browser reload: close DB and reopen from scratch.
        Storage.close(store1)

        switch await Storage.openStore(~dbName) {
        | Error(e) => assertTrue("Reopen DB after reload", false, Storage.storageErrorToString(e))
        | Ok(store2) =>
          switch await Storage.loadTasksAndEvents(store2) {
          | Error(e) =>
            assertTrue("Retrieve task after reload", false, Storage.storageErrorToString(e))
          | Ok((tasks, events)) =>
            assertTrue(
              "Reload retrieves exact created task and event",
              Array.length(tasks) == 1 &&
              Array.length(events) == 1 &&
              (tasks->Array.getUnsafe(0)).id == "task-1" &&
              (tasks->Array.getUnsafe(0)).title == "Verify IndexedDB round-trip",
              "task or event mismatch after reload",
            )

            // 3. Update task status to Done & verify reload persistence
            let reloadedState = {...initialState, tasks, activityEvents: events}
            switch Commands.planUpdateTask(
              reloadedState,
              ~taskId="task-1",
              ~eventId="evt-2",
              ~patch={
                ...Task.emptyPatch,
                title: Some("Verified IndexedDB round-trip"),
                status: Some(Done),
              },
              ~now=1700000060000.0,
            ) {
            | Error(e) => assertTrue("Plan update task", false, domainErrorToString(e))
            | Ok(updateMut) =>
              let _ = await Storage.saveTaskMutation(store2, updateMut)
              Storage.close(store2)

              switch await Storage.openStore(~dbName) {
              | Error(e) =>
                assertTrue("Reopen DB after update", false, Storage.storageErrorToString(e))
              | Ok(store3) =>
                switch await Storage.getTaskById(store3, "task-1") {
                | Ok(Some(updated)) =>
                  assertTrue(
                    "Updated title, Done status, and completedAt survive reload",
                    updated.title == "Verified IndexedDB round-trip" &&
                    updated.status == Done &&
                    updated.completedAt == Some(1700000060000.0),
                    "updated task mismatch",
                  )
                | _ => assertTrue("Updated task exists after reload", false, "not found")
                }

                // 4. JSON Export / Import round-trip validation
                let (_, loadedEvents) =
                  (await Storage.loadTasksAndEvents(store3))->Result.getOr(([], []))
                let loadedTasks = switch await Storage.getTaskById(store3, "task-1") {
                | Ok(Some(t)) => [t]
                | _ => []
                }
                let exported = ExportImport.exportJson(
                  ~tasks=loadedTasks,
                  ~activityEvents=loadedEvents,
                  ~now=1700000090000.0,
                )
                switch ExportImport.parseImportJson(exported) {
                | Error(msg) => assertTrue("Export/Import round-trip parses cleanly", false, msg)
                | Ok(payload) =>
                  assertTrue(
                    "Export/Import round-trip preserves tasks & events",
                    Array.length(payload.tasks) == 1 &&
                    Array.length(payload.activityEvents) == 2 &&
                    (payload.tasks->Array.getUnsafe(0)).status == Done,
                    "round-trip payload mismatch",
                  )
                }

                let badImport = ExportImport.parseImportJson(`{"app":"other","schemaVersion":1,"exportedAt":0,"tasks":[],"activityEvents":[]}`)
                assertTrue(
                  "Import rejects wrong app identifier",
                  Result.isError(badImport),
                  "expected rejection",
                )

                // 5. Delete task & verify removal survives reload
                let stateBeforeDel = {...initialState, tasks: loadedTasks, activityEvents: loadedEvents}
                switch Commands.planDeleteTask(
                  stateBeforeDel,
                  ~taskId="task-1",
                  ~eventId="evt-3",
                  ~now=1700000120000.0,
                ) {
                | Error(e) => assertTrue("Plan delete task", false, domainErrorToString(e))
                | Ok(deletion) =>
                  let _ = await Storage.commitTaskDeletion(store3, deletion)
                  Storage.close(store3)

                  switch await Storage.openStore(~dbName) {
                  | Error(e) =>
                    assertTrue("Reopen DB after delete", false, Storage.storageErrorToString(e))
                  | Ok(store4) =>
                    switch await Storage.loadTasksAndEvents(store4) {
                    | Ok((finalTasks, finalEvents)) =>
                      assertTrue(
                        "Deleted task stays removed and deletion event persists",
                        Array.length(finalTasks) == 0 && Array.length(finalEvents) == 3,
                        `got ${Int.toString(Array.length(finalTasks))} tasks, ${Int.toString(Array.length(finalEvents))} events`,
                      )
                    | Error(e) =>
                      assertTrue("Load after delete", false, Storage.storageErrorToString(e))
                    }
                    Storage.close(store4)

                    // 6. Milestone 2: Projects CRUD, task linkage, reorder, unlink-on-delete & full backup
                    switch await Storage.openStore(~dbName) {
                    | Error(e) =>
                      assertTrue("Reopen DB for project tests", false, Storage.storageErrorToString(e))
                    | Ok(store5) =>
                      let baseState = AppState.empty(~today)
                      switch (
                        Commands.planCreateProject(
                          ~projectId="proj-alpha",
                          ~eventId="evt-p1",
                          ~name="Alpha Launch",
                          ~description="Milestone 2 test project",
                          ~color="#0F766E",
                          ~now=1700000200000.0,
                        ),
                        Commands.planCreateTask(
                          baseState,
                          ~taskId="t-a",
                          ~eventId="evt-ta",
                          ~title="Task A",
                          ~projectId=Some("proj-alpha"),
                          ~status=Todo,
                          ~priority=High,
                          ~scheduledDate=Some(today),
                          ~now=1700000201000.0,
                        ),
                        Commands.planCreateTask(
                          baseState,
                          ~taskId="t-b",
                          ~eventId="evt-tb",
                          ~title="Task B",
                          ~projectId=Some("proj-alpha"),
                          ~status=Todo,
                          ~priority=Medium,
                          ~scheduledDate=Some(today),
                          ~now=1700000202000.0,
                        ),
                      ) {
                      | (Ok(pMut), Ok(tAMut), Ok(tBMut)) =>
                        let _ = await Storage.saveProjectMutation(store5, pMut)
                        let _ = await Storage.saveTaskMutation(store5, tAMut)
                        let _ = await Storage.saveTaskMutation(store5, tBMut)

                        // Reorder Task B above Task A
                        switch Commands.planReorderWithinList(
                          ~orderedTasks=[tAMut.task, tBMut.task],
                          ~taskId="t-b",
                          ~direction=-1,
                          ~eventId="evt-reo",
                          ~now=1700000203000.0,
                        ) {
                        | Ok(batch) => let _ = await Storage.saveTaskBatch(store5, batch)
                        | Error(_) => ()
                        }

                        Storage.close(store5)

                        // Reload and verify project, linked tasks, and persisted order
                        switch await Storage.openStore(~dbName) {
                        | Error(e) =>
                          assertTrue("Reopen DB after project saves", false, Storage.storageErrorToString(e))
                        | Ok(store6) =>
                          switch await Storage.loadAll(store6) {
                          | Error(e) =>
                            assertTrue("loadAll after reload", false, Storage.storageErrorToString(e))
                          | Ok((projs, ts, evts)) =>
                            let st = {...baseState, projects: projs, tasks: ts, activityEvents: evts}
                            let todayOrdered = Queries.filterTasks(st, ~filter=TodayView)
                            assertTrue(
                              "Project and linked tasks survive reload",
                              Array.length(projs) == 1 &&
                              (projs->Array.getUnsafe(0)).name == "Alpha Launch" &&
                              Array.length(ts) == 2 &&
                              (ts->Array.getUnsafe(0)).projectId == Some("proj-alpha"),
                              "project/task reload mismatch",
                            )
                            assertTrue(
                              "Reordered Today task order survives reload",
                              Array.length(todayOrdered) == 2 &&
                              (todayOrdered->Array.getUnsafe(0)).id == "t-b",
                              "expected t-b first after reload",
                            )

                            // Full backup round-trip with projects
                            let fullExport = ExportImport.exportJson(
                              ~projects=projs,
                              ~tasks=ts,
                              ~activityEvents=evts,
                              ~now=1700000210000.0,
                            )
                            switch ExportImport.parseImportJson(fullExport) {
                            | Ok(payload) =>
                              assertTrue(
                                "Full backup round-trip preserves projects & tasks",
                                Array.length(payload.projects) == 1 && Array.length(payload.tasks) == 2,
                                "full backup count mismatch",
                              )
                            | Error(msg) => assertTrue("Full backup round-trip", false, msg)
                            }

                            // Legacy backup omitting "projects" stays importable
                            let legacyJson = `{"app":"yatl","schemaVersion":1,"exportedAt":1700000000000,"tasks":[],"activityEvents":[]}`
                            assertTrue(
                              "Legacy backup without projects array imports cleanly",
                              Result.isOk(ExportImport.parseImportJson(legacyJson)),
                              "expected Ok for legacy backup",
                            )

                            // Dangling projectId in backup is rejected
                            let danglingTask = {...tAMut.task, projectId: Some("missing-proj")}
                            let danglingJson = ExportImport.exportJson(
                              ~projects=[],
                              ~tasks=[danglingTask],
                              ~activityEvents=[],
                              ~now=1700000220000.0,
                            )
                            assertTrue(
                              "Import rejects task referencing missing project",
                              Result.isError(ExportImport.parseImportJson(danglingJson)),
                              "expected Error for dangling projectId",
                            )

                            // Delete project atomically -> verify linked tasks stay with projectId = None
                            switch Commands.planDeleteProject(
                              st,
                              ~projectId="proj-alpha",
                              ~eventId="evt-pdel",
                              ~now=1700000230000.0,
                            ) {
                            | Ok(pDel) =>
                              let _ = await Storage.commitProjectDeletion(store6, pDel)
                              Storage.close(store6)
                              switch await Storage.openStore(~dbName) {
                              | Ok(store7) =>
                                switch await Storage.loadAll(store7) {
                                | Ok((pAfter, tAfter, _)) =>
                                  let allUnlinked = tAfter->Array.every(t => Option.isNone(t.projectId))
                                  assertTrue(
                                    "Atomic project deletion removes project and unlinks tasks on reload",
                                    Array.length(pAfter) == 0 &&
                                    Array.length(tAfter) == 2 &&
                                    allUnlinked,
                                    "project deletion or unlinking failed",
                                  )
                                | Error(e) =>
                                  assertTrue("loadAll after project delete", false, Storage.storageErrorToString(e))
                                }
                                Storage.close(store7)
                              | Error(e) =>
                                assertTrue("Reopen after project delete", false, Storage.storageErrorToString(e))
                              }
                            | Error(e) =>
                              assertTrue("planDeleteProject", false, domainErrorToString(e))
                            }
                          }
                        }
                      | _ => assertTrue("Project test fixtures", false, "fixture creation failed")
                      }
                    }
                  }
                }
              }
            }
          }
        }
      }
    }
  }

  // 7. Milestone 3: Plans CRUD, Dependencies CRUD, atomic edge cleanup on task delete, replaceWorkspace & backup validation
  switch await Storage.openStore(~dbName) {
  | Error(e) =>
    assertTrue("Reopen DB for Milestone 3 tests", false, Storage.storageErrorToString(e))
  | Ok(storeM3) =>
    let todayM3 = DateOnly.fromString("2026-12-19")->Result.getOr({year: 2026, month: 12, day: 19})
    let emptyM3 = AppState.empty(~today=todayM3)
    let draftSteps: array<planStep> = [
      {
        id: "st-1",
        title: "Design schema",
        description: "",
        estimatedMinutes: Some(45),
        priority: High,
        predecessorIds: [],
        dayOffset: 0,
        sortOrder: 0,
      },
      {
        id: "st-2",
        title: "Build migration",
        description: "",
        estimatedMinutes: Some(60),
        priority: Medium,
        predecessorIds: ["st-1"],
        dayOffset: 2,
        sortOrder: 1,
      },
    ]

    switch (
      Commands.planCreatePlan(
        ~planId="plan-m3",
        ~projectId=None,
        ~name="Launch Prep",
        ~description="Draft DAG plan",
        ~steps=draftSteps,
        ~eventId="evt-pl-1",
        ~now=1700001000000.0,
      ),
      Commands.planCreateTask(
        emptyM3,
        ~taskId="m3-a",
        ~eventId="evt-m3-a",
        ~title="Write spec",
        ~status=Todo,
        ~priority=High,
        ~scheduledDate=Some(todayM3),
        ~now=1700001001000.0,
      ),
      Commands.planCreateTask(
        emptyM3,
        ~taskId="m3-b",
        ~eventId="evt-m3-b",
        ~title="Implement feature",
        ~status=Todo,
        ~priority=Medium,
        ~scheduledDate=Some(DateOnly.addDays(todayM3, 3)),
        ~now=1700001002000.0,
      ),
    ) {
    | (Ok(planMut), Ok(taskAMut), Ok(taskBMut)) =>
      let _ = await Storage.savePlanMutation(storeM3, planMut)
      let _ = await Storage.saveTaskMutation(storeM3, taskAMut)
      let _ = await Storage.saveTaskMutation(storeM3, taskBMut)

      let stateWithTasks: AppState.t = {
        ...emptyM3,
        tasks: [taskAMut.task, taskBMut.task],
        plans: [planMut.plan],
      }

      switch Commands.planAddDependency(
        stateWithTasks,
        ~predecessorId="m3-a",
        ~successorId="m3-b",
        ~lagDays=2,
        ~eventId="evt-dep-1",
        ~now=1700001003000.0,
      ) {
      | Error(e) => assertTrue("Plan add dependency", false, domainErrorToString(e))
      | Ok(depMut) =>
        let _ = await Storage.saveDependencyMutation(storeM3, depMut)
        Storage.close(storeM3)

        // Reload and verify plan, steps, tasks, and dependency
        switch await Storage.openStore(~dbName) {
        | Error(e) =>
          assertTrue("Reopen DB after M3 writes", false, Storage.storageErrorToString(e))
        | Ok(storeM3Reload) =>
          switch await Storage.loadWorkspace(storeM3Reload) {
          | Error(e) =>
            assertTrue("loadWorkspace after M3 writes", false, Storage.storageErrorToString(e))
          | Ok((projs, ts, pls, deps, evts)) =>
            assertTrue(
              "Plan and DAG steps survive reload",
              Array.length(pls) == 1 &&
              Array.length((pls->Array.getUnsafe(0)).steps) == 2 &&
              Array.length(((pls->Array.getUnsafe(0)).steps->Array.getUnsafe(1)).predecessorIds) == 1,
              "plan/steps mismatch on reload",
            )
            assertTrue(
              "Dependency with lagDays survives reload",
              Array.length(deps) == 1 &&
              (deps->Array.getUnsafe(0)).predecessorId == "m3-a" &&
              (deps->Array.getUnsafe(0)).successorId == "m3-b" &&
              (deps->Array.getUnsafe(0)).lagDays == 2,
              "dependency mismatch on reload",
            )

            // Full export -> parse -> replaceWorkspace round-trip
            let exportedWs = ExportImport.exportJson(
              ~projects=projs,
              ~tasks=ts,
              ~plans=pls,
              ~dependencies=deps,
              ~activityEvents=evts,
              ~now=1700001004000.0,
            )
            switch ExportImport.parseImportJson(exportedWs) {
            | Error(msg) => assertTrue("Full M3 backup parses cleanly", false, msg)
            | Ok(payload) =>
              assertTrue(
                "Full M3 backup round-trips plans & dependencies",
                Array.length(payload.plans) == 1 && Array.length(payload.dependencies) == 1,
                "backup counts mismatch",
              )
              let replaceRes = await Storage.replaceWorkspace(
                storeM3Reload,
                ~projects=payload.projects,
                ~tasks=payload.tasks,
                ~plans=payload.plans,
                ~dependencies=payload.dependencies,
                ~events=payload.activityEvents,
              )
              assertTrue(
                "replaceWorkspace succeeds atomically",
                Result.isOk(replaceRes),
                "replaceWorkspace failed",
              )
            }

            // Legacy backup omitting plans & dependencies imports cleanly
            let legacyM3 = `{"app":"yatl","schemaVersion":1,"exportedAt":1700000000000,"projects":[],"tasks":[],"activityEvents":[]}`
            assertTrue(
              "Legacy backup without plans/dependencies imports cleanly",
              Result.isOk(ExportImport.parseImportJson(legacyM3)),
              "expected Ok",
            )

            // Backup with cyclic dependencies is rejected
            let cyclicDeps: array<dependency> = [
              {id: "m3-a->m3-b", predecessorId: "m3-a", successorId: "m3-b", lagDays: 0},
              {id: "m3-b->m3-a", predecessorId: "m3-b", successorId: "m3-a", lagDays: 0},
            ]
            let cyclicJson = ExportImport.exportJson(
              ~projects=[],
              ~tasks=ts,
              ~plans=[],
              ~dependencies=cyclicDeps,
              ~activityEvents=[],
              ~now=1700001005000.0,
            )
            assertTrue(
              "Import rejects cyclic dependencies",
              Result.isError(ExportImport.parseImportJson(cyclicJson)),
              "expected Error for cycle",
            )

            // Backup with dangling dependency is rejected
            let danglingDep: array<dependency> = [
              {id: "ghost->m3-b", predecessorId: "ghost", successorId: "m3-b", lagDays: 0},
            ]
            let danglingDepJson = ExportImport.exportJson(
              ~projects=[],
              ~tasks=ts,
              ~plans=[],
              ~dependencies=danglingDep,
              ~activityEvents=[],
              ~now=1700001006000.0,
            )
            assertTrue(
              "Import rejects dangling dependency referencing missing task",
              Result.isError(ExportImport.parseImportJson(danglingDepJson)),
              "expected Error for dangling dependency",
            )

            // Deleting m3-a removes touching dependency atomically on reload
            let stBeforeDel: AppState.t = {
              ...emptyM3,
              projects: projs,
              tasks: ts,
              plans: pls,
              dependencies: deps,
              activityEvents: evts,
            }
            switch Commands.planDeleteTask(
              stBeforeDel,
              ~taskId="m3-a",
              ~eventId="evt-del-m3-a",
              ~now=1700001007000.0,
            ) {
            | Error(e) => assertTrue("Plan delete m3-a", false, domainErrorToString(e))
            | Ok(del) =>
              let _ = await Storage.commitTaskDeletion(storeM3Reload, del)
              Storage.close(storeM3Reload)

              switch await Storage.openStore(~dbName) {
              | Error(e) =>
                assertTrue("Reopen after M3 task delete", false, Storage.storageErrorToString(e))
              | Ok(storeM3Final) =>
                switch await Storage.loadWorkspace(storeM3Final) {
                | Ok((_, tsAfter, _, depsAfter, _)) =>
                  let m3aGone = !(tsAfter->Array.some(t => t.id == "m3-a"))
                  assertTrue(
                    "Deleting task atomically removes touching dependency edges on reload",
                    Array.length(tsAfter) == Array.length(ts) - 1 &&
                    m3aGone &&
                    Array.length(depsAfter) == 0,
                    `got ${Int.toString(Array.length(tsAfter))} tasks (expected ${Int.toString(Array.length(ts) - 1)}), ${Int.toString(Array.length(depsAfter))} deps`,
                  )
                | Error(e) =>
                  assertTrue("loadWorkspace after M3 task delete", false, Storage.storageErrorToString(e))
                }
                Storage.close(storeM3Final)
              }
            }
          }
        }
      }
    | _ => assertTrue("M3 fixtures", false, "fixture creation failed")
    }
  }

  // 8. Milestone 4: Atomic plan activation, work sessions CRUD, cleanup on task delete, replaceFullWorkspace & validation
  let dbM4 = "yatl_test_suite_m4"
  let _ = await IndexedDB.deleteDatabase(dbM4)
  switch await Storage.openStore(~dbName=dbM4) {
  | Error(e) => assertTrue("Open isolated M4 database", false, Storage.storageErrorToString(e))
  | Ok(s4) =>
    let todayM4 = DateOnly.fromString("2026-12-19")->Result.getOr({year: 2026, month: 12, day: 19})
    let draftStepsM4: array<planStep> = [
      {
        id: "m4-s1",
        title: "Kickoff",
        description: "",
        estimatedMinutes: Some(30),
        priority: High,
        predecessorIds: [],
        dayOffset: 0,
        sortOrder: 0,
      },
      {
        id: "m4-s2",
        title: "Deliver",
        description: "",
        estimatedMinutes: Some(90),
        priority: Urgent,
        predecessorIds: ["m4-s1"],
        dayOffset: 3,
        sortOrder: 1,
      },
    ]

    switch Commands.planCreatePlan(
      ~planId="m4-plan",
      ~projectId=None,
      ~name="Sprint Plan",
      ~description="Milestone 4 activation test",
      ~steps=draftStepsM4,
      ~eventId="m4-ev-create",
      ~now=1700002000000.0,
    ) {
    | Error(e) => assertTrue("Create M4 draft plan", false, domainErrorToString(e))
    | Ok(plMut) =>
      let _ = await Storage.savePlanMutation(s4, plMut)
      let stDraft: AppState.t = {...AppState.empty(~today=todayM4), plans: [plMut.plan]}
      switch Commands.planActivatePlan(
        stDraft,
        ~planId="m4-plan",
        ~startDate=todayM4,
        ~makeTaskId=sid => `inst-${sid}`,
        ~eventId="m4-ev-act",
        ~now=1700002001000.0,
      ) {
      | Error(e) => assertTrue("Plan activate M4", false, domainErrorToString(e))
      | Ok(act) =>
        let actRes = await Storage.commitPlanActivation(s4, act)
        assertTrue("commitPlanActivation succeeds atomically", Result.isOk(actRes), "activation write failed")

        let stActive: AppState.t = {
          ...stDraft,
          plans: [act.plan],
          tasks: act.tasks,
          dependencies: act.dependencies,
        }
        let wsStart = 1700002100000.0
        let wsEnd = wsStart +. 60.0 *. 60000.0
        switch Commands.planLogWorkSession(
          stActive,
          ~sessionId="m4-ws-1",
          ~taskId="inst-m4-s1",
          ~startedAt=wsStart,
          ~endedAt=wsEnd,
          ~note="Deep kickoff work",
          ~eventId="m4-ev-ws",
          ~now=1700002105000.0,
        ) {
        | Error(e) => assertTrue("Plan log work session", false, domainErrorToString(e))
        | Ok(wsMut) =>
          let _ = await Storage.saveWorkSessionMutation(s4, wsMut)
          Storage.close(s4)

          switch await Storage.openStore(~dbName=dbM4) {
          | Error(e) => assertTrue("Reopen M4 DB", false, Storage.storageErrorToString(e))
          | Ok(s4Reload) =>
            switch await Storage.loadFullWorkspace(s4Reload) {
            | Error(e) => assertTrue("loadFullWorkspace M4", false, Storage.storageErrorToString(e))
            | Ok((projs, ts, pls, deps, sessions, evts)) =>
              assertTrue(
                "Activated plan, baseline, instantiated tasks, dependencies, and session survive reload",
                Array.length(pls) == 1 &&
                (pls->Array.getUnsafe(0)).status == Active &&
                Option.isSome((pls->Array.getUnsafe(0)).baseline) &&
                Array.length(ts) == 2 &&
                Array.length(deps) == 1 &&
                Array.length(sessions) == 1,
                "M4 reload counts mismatch",
              )

              let exportedFull = ExportImport.exportJson(
                ~projects=projs,
                ~tasks=ts,
                ~plans=pls,
                ~dependencies=deps,
                ~workSessions=sessions,
                ~activityEvents=evts,
                ~now=1700002200000.0,
              )
              switch ExportImport.parseImportJson(exportedFull) {
              | Error(msg) => assertTrue("Full M4 backup parses cleanly", false, msg)
              | Ok(payload) =>
                assertTrue(
                  "Full M4 backup preserves workSessions and active plan baseline",
                  Array.length(payload.workSessions) == 1 &&
                  Array.length(payload.plans) == 1 &&
                  Option.isSome((payload.plans->Array.getUnsafe(0)).baseline),
                  "full M4 backup mismatch",
                )
                let repRes = await Storage.replaceFullWorkspace(
                  s4Reload,
                  ~projects=payload.projects,
                  ~tasks=payload.tasks,
                  ~plans=payload.plans,
                  ~dependencies=payload.dependencies,
                  ~workSessions=payload.workSessions,
                  ~events=payload.activityEvents,
                )
                assertTrue("replaceFullWorkspace succeeds atomically", Result.isOk(repRes), "replaceFullWorkspace failed")
              }

              let legacyNoWs = `{"app":"yatl","schemaVersion":1,"exportedAt":1700000000000,"projects":[],"tasks":[],"plans":[],"dependencies":[],"activityEvents":[]}`
              assertTrue(
                "Legacy backup without workSessions imports cleanly",
                Result.isOk(ExportImport.parseImportJson(legacyNoWs)),
                "expected Ok",
              )

              let badWs: array<workSession> = [
                {id: "ws-dangling", taskId: "missing", startedAt: wsStart, endedAt: wsEnd, note: None},
              ]
              let badWsJson = ExportImport.exportJson(
                ~projects=[],
                ~tasks=ts,
                ~plans=[],
                ~dependencies=[],
                ~workSessions=badWs,
                ~activityEvents=[],
                ~now=1700002250000.0,
              )
              assertTrue(
                "Import rejects workSession referencing missing task",
                Result.isError(ExportImport.parseImportJson(badWsJson)),
                "expected Error for dangling workSession",
              )

              // Deleting inst-m4-s1 atomically removes touching dependency and workSession
              let stLoaded: AppState.t = {
                ...stDraft,
                projects: projs,
                tasks: ts,
                plans: pls,
                dependencies: deps,
                workSessions: sessions,
                activityEvents: evts,
              }
              switch Commands.planDeleteTask(
                stLoaded,
                ~taskId="inst-m4-s1",
                ~eventId="m4-ev-del",
                ~now=1700002300000.0,
              ) {
              | Error(e) => assertTrue("Plan delete inst-m4-s1", false, domainErrorToString(e))
              | Ok(del) =>
                let _ = await Storage.commitTaskDeletion(s4Reload, del)
                Storage.close(s4Reload)
                switch await Storage.openStore(~dbName=dbM4) {
                | Ok(s4Final) =>
                  switch await Storage.loadFullWorkspace(s4Final) {
                  | Ok((_, tsAfter, _, depsAfter, sessionsAfter, _)) =>
                    assertTrue(
                      "Deleting task atomically removes touching dependency and work session on reload",
                      Array.length(tsAfter) == 1 &&
                      Array.length(depsAfter) == 0 &&
                      Array.length(sessionsAfter) == 0,
                      `got tasks=${Int.toString(Array.length(tsAfter))}, deps=${Int.toString(Array.length(depsAfter))}, sessions=${Int.toString(Array.length(sessionsAfter))}`,
                    )
                  | Error(e) => assertTrue("loadFullWorkspace final", false, Storage.storageErrorToString(e))
                  }
                  Storage.close(s4Final)
                | Error(e) => assertTrue("Reopen final M4", false, Storage.storageErrorToString(e))
                }
              }
            }
          }
        }
      }
    }
  }
  // 9. Phase 5: Cloned Draft plan persistence & SampleWorkspace full IndexedDB round-trip
  let dbP5 = "yatl_test_suite_p5"
  let _ = await IndexedDB.deleteDatabase(dbP5)
  switch await Storage.openStore(~dbName=dbP5) {
  | Error(e) => assertTrue("Open isolated P5 database", false, Storage.storageErrorToString(e))
  | Ok(s5) =>
    let todayP5 = DateOnly.fromString("2026-12-19")->Result.getOr({year: 2026, month: 12, day: 19})
    let seed = SampleWorkspace.build(~today=todayP5, ~now=1700003000000.0)
    let replaceRes = await Storage.replaceFullWorkspace(
      s5,
      ~projects=seed.projects,
      ~tasks=seed.tasks,
      ~plans=seed.plans,
      ~dependencies=seed.dependencies,
      ~workSessions=seed.workSessions,
      ~events=seed.activityEvents,
    )
    assertTrue("SampleWorkspace persists via replaceFullWorkspace", Result.isOk(replaceRes), "replaceFullWorkspace failed")

    let loadedState: AppState.t = {
      AppState.projects: seed.projects,
      tasks: seed.tasks,
      plans: seed.plans,
      dependencies: seed.dependencies,
      workSessions: seed.workSessions,
      activityEvents: seed.activityEvents,
      today: todayP5,
    }
    switch Commands.planClonePlanAsDraft(
      loadedState,
      ~sourcePlanId="sample-plan-launch",
      ~newPlanId="p5-cloned-plan",
      ~makeStepId=sid => `p5-${sid}`,
      ~eventId="p5-evt-clone",
      ~now=1700003100000.0,
    ) {
    | Error(e) => assertTrue("Clone active sample plan", false, domainErrorToString(e))
    | Ok(cloneMut) =>
      let _ = await Storage.savePlanMutation(s5, cloneMut)
      Storage.close(s5)

      switch await Storage.openStore(~dbName=dbP5) {
      | Error(e) => assertTrue("Reopen P5 DB after clone", false, Storage.storageErrorToString(e))
      | Ok(s5Reload) =>
        switch await Storage.loadFullWorkspace(s5Reload) {
        | Error(e) => assertTrue("loadFullWorkspace P5", false, Storage.storageErrorToString(e))
        | Ok((projs, ts, pls, deps, sessions, _)) =>
          let clonedOpt = pls->Array.find(p => p.id == "p5-cloned-plan")
          let cloneOk = switch clonedOpt {
          | Some(c) =>
            c.status == Draft &&
            Option.isNone(c.baseline) &&
            Array.length(c.steps) == 4 &&
            Result.isOk(Plan.calculateSchedule(c, ~startDate=todayP5))
          | None => false
          }
          assertTrue(
            "SampleWorkspace and cloned Draft plan survive IndexedDB reload",
            Array.length(projs) == 2 &&
            Array.length(ts) == 6 &&
            Array.length(pls) == 3 &&
            Array.length(deps) == 4 &&
            Array.length(sessions) == 2 &&
            cloneOk,
            `got p=${Int.toString(Array.length(projs))}, t=${Int.toString(Array.length(ts))}, pl=${Int.toString(Array.length(pls))}, d=${Int.toString(Array.length(deps))}, s=${Int.toString(Array.length(sessions))}`,
          )
        }
        Storage.close(s5Reload)
      }
    }
  }
  // 10. Phase 6: focusTimer, savedViews, checklist/recurrence persistence & atomic cascade shift
  let dbP6 = "yatl_test_suite_p6"
  let _ = await IndexedDB.deleteDatabase(dbP6)
  switch await Storage.openStore(~dbName=dbP6) {
  | Error(e) => assertTrue("Open isolated P6 database", false, Storage.storageErrorToString(e))
  | Ok(s6) =>
    let todayP6 = DateOnly.fromString("2026-12-19")->Result.getOr({year: 2026, month: 12, day: 19})
    let timerFixture: focusTimerState = {
      taskId: "p6-t1",
      mode: Countdown,
      targetMinutes: 25,
      running: true,
      startedAtMs: Some(1700004000000.0),
      accumulatedMs: 120000.0,
    }
    let viewFixture: savedFilterView = {
      id: "sv-1",
      name: "Urgent Launch",
      statusFilter: Some(Todo),
      projectIdFilter: Some("proj-1"),
      tagFilter: Some("launch"),
      dateFrom: Some(todayP6),
      dateTo: Some(DateOnly.addDays(todayP6, 7)),
      search: "release",
    }
    let _ = await Storage.saveFocusTimer(s6, timerFixture)
    let _ = await Storage.saveSavedViews(s6, [viewFixture])

    let emptyP6 = AppState.empty(~today=todayP6)
    switch (
      Commands.planCreateTask(
        emptyP6,
        ~taskId="p6-t1",
        ~eventId="p6-e1",
        ~title="Parent recurring",
        ~scheduledDate=Some(todayP6),
        ~checklist=[{id: "c1", title: "Step 1", done: true}, {id: "c2", title: "Step 2", done: false}],
        ~recurrence=Weekly,
        ~now=1700004000000.0,
      ),
      Commands.planCreateTask(
        emptyP6,
        ~taskId="p6-t2",
        ~eventId="p6-e2",
        ~title="Downstream child",
        ~scheduledDate=Some(DateOnly.addDays(todayP6, 2)),
        ~now=1700004001000.0,
      ),
    ) {
    | (Ok(t1Mut), Ok(t2Mut)) =>
      let _ = await Storage.saveTaskMutation(s6, t1Mut)
      let _ = await Storage.saveTaskMutation(s6, t2Mut)
      let stP6: AppState.t = {...emptyP6, tasks: [t1Mut.task, t2Mut.task]}
      switch Commands.planAddDependency(
        stP6,
        ~predecessorId="p6-t1",
        ~successorId="p6-t2",
        ~lagDays=1,
        ~eventId="p6-dep-1",
        ~now=1700004002000.0,
      ) {
      | Error(e) => assertTrue("P6 add dependency", false, domainErrorToString(e))
      | Ok(depMut) =>
        let _ = await Storage.saveDependencyMutation(s6, depMut)
        let stWithDep: AppState.t = {...stP6, dependencies: [depMut.dependency]}
        switch Commands.planCascadeShiftTasks(
          stWithDep,
          ~rootTaskId="p6-t1",
          ~shiftDays=3,
          ~eventId="p6-cascade-1",
          ~now=1700004003000.0,
        ) {
        | Error(e) => assertTrue("P6 planCascadeShiftTasks", false, domainErrorToString(e))
        | Ok(batch) =>
          let _ = await Storage.saveTaskBatch(s6, batch)
          Storage.close(s6)

          switch await Storage.openStore(~dbName=dbP6) {
          | Error(e) => assertTrue("Reopen P6 DB", false, Storage.storageErrorToString(e))
          | Ok(s6Reload) =>
            let loadedTimer = await Storage.loadFocusTimer(s6Reload)
            let loadedViews = await Storage.loadSavedViews(s6Reload)
            let wsRes = await Storage.loadFullWorkspace(s6Reload)
            switch (loadedTimer, loadedViews, wsRes) {
            | (Ok(Some(tm)), Ok(vs), Ok((_, ts, _, _, _, _))) =>
              let t1After = ts->Array.find(t => t.id == "p6-t1")
              let t2After = ts->Array.find(t => t.id == "p6-t2")
              assertTrue(
                "focusTimer and savedViews survive IndexedDB reload",
                tm.taskId == "p6-t1" &&
                tm.mode == Countdown &&
                tm.targetMinutes == 25 &&
                tm.running &&
                Array.length(vs) == 1 &&
                (vs->Array.getUnsafe(0)).name == "Urgent Launch" &&
                (vs->Array.getUnsafe(0)).tagFilter == Some("launch"),
                "focusTimer or savedViews mismatch after reload",
              )
              assertTrue(
                "Checklist, recurrence, and cascade-shifted dates persist atomically on reload",
                t1After->Option.mapOr(false, t =>
                  t.recurrence == Weekly &&
                  Array.length(t.checklist) == 2 &&
                  t.scheduledDate->Option.mapOr("", DateOnly.toString) == "2026-12-22"
                ) &&
                t2After->Option.mapOr(false, t =>
                  t.scheduledDate->Option.mapOr("", DateOnly.toString) == "2026-12-24"
                ),
                "task checklist/recurrence/cascade mismatch",
              )

              let exportedP6 = ExportImport.exportJson(~tasks=ts, ~activityEvents=[], ~now=1700004010000.0)
              switch ExportImport.parseImportJson(exportedP6) {
              | Ok(payload) =>
                let p1 = payload.tasks->Array.find(t => t.id == "p6-t1")
                assertTrue(
                  "JSON export/import preserves checklist and recurrence",
                  p1->Option.mapOr(false, t =>
                    t.recurrence == Weekly && Array.length(t.checklist) == 2
                  ),
                  "exported checklist/recurrence missing",
                )
              | Error(msg) => assertTrue("P6 JSON export/import", false, msg)
              }
            | _ => assertTrue("P6 reload assertions", false, "failed reading P6 stores")
            }

            let _ = await Storage.saveTheme(s6Reload, "anar-dark")
            switch await Storage.loadTheme(s6Reload) {
            | Ok(Some("anar-dark")) =>
              assertTrue("saveTheme/loadTheme persists theme key across metadata store", true, "")
            | _ =>
              assertTrue("saveTheme/loadTheme persists theme key across metadata store", false, "theme mismatch")
            }

            let allRoundTripOk =
              Array.length(Theme.all) == 8 &&
              Theme.all->Array.every(info => Theme.fromString(Theme.toString(info.id)) == info.id) &&
              Theme.fromString("unknown-theme") == Theme.defaultTheme &&
              Theme.isDark(Theme.AnarDark) &&
              !Theme.isDark(Theme.AnarLight) &&
              Theme.isDark(Theme.KavirDark) &&
              !Theme.isDark(Theme.KavirLight) &&
              Theme.isDark(Theme.KashiDark) &&
              !Theme.isDark(Theme.KashiLight) &&
              Theme.isDark(Theme.GoyDark) &&
              !Theme.isDark(Theme.GoyLight)
            assertTrue(
              "All 8 Persian Landscapes themes round-trip with valid light/dark flags",
              allRoundTripOk,
              "theme registry check failed",
            )

            let _ = await Storage.saveCalendarSystem(s6Reload, "jalali")
            switch await Storage.loadCalendarSystem(s6Reload) {
            | Ok(Some("jalali")) =>
              assertTrue("saveCalendarSystem/loadCalendarSystem persists calendar preference", true, "")
            | _ =>
              assertTrue(
                "saveCalendarSystem/loadCalendarSystem persists calendar preference",
                false,
                "calendarSystem mismatch",
              )
            }

            let _ = await Storage.clearFocusTimer(s6Reload)
            switch await Storage.loadFocusTimer(s6Reload) {
            | Ok(None) => assertTrue("clearFocusTimer removes persisted timer", true, "")
            | _ => assertTrue("clearFocusTimer removes persisted timer", false, "timer still present")
            }
            Storage.close(s6Reload)
          }
        }
      }
    | _ => assertTrue("P6 task fixtures", false, "fixture creation failed")
    }
  }
  let _ = await IndexedDB.deleteDatabase(dbP6)
  let _ = await IndexedDB.deleteDatabase(dbP5)
  let _ = await IndexedDB.deleteDatabase(dbM4)
  let _ = await IndexedDB.deleteDatabase(dbName)

  {
    "passed": passed.contents,
    "failed": failed.contents,
  }
}
