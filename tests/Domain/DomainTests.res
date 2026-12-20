// Pure domain invariant tests executed via Node after ReScript compilation.

open Types

let passed = ref(0)
let failed = ref(0)

let failTest = (name: string, detail: string) => {
  failed := failed.contents + 1
  Console.error(`FAIL: ${name} — ${detail}`)
}

let passTest = (name: string) => {
  passed := passed.contents + 1
  Console.log(`PASS: ${name}`)
}

let assertTrue = (name: string, cond: bool, detail: string) =>
  if cond {
    passTest(name)
  } else {
    failTest(name, detail)
  }

let assertOk = (name: string, res: result<'a, 'e>): option<'a> =>
  switch res {
  | Ok(v) =>
    passTest(name)
    Some(v)
  | Error(_) =>
    failTest(name, "expected Ok, got Error")
    None
  }

let assertErr = (name: string, res: result<'a, 'e>, pred: 'e => bool) =>
  switch res {
  | Error(e) if pred(e) => passTest(name)
  | Error(_) => failTest(name, "returned Error, but unexpected error variant")
  | Ok(_) => failTest(name, "expected Error, got Ok")
  }

let unwrapDate = (s: string): dateOnly =>
  switch DateOnly.fromString(s) {
  | Ok(d) => d
  | Error(_) => JsError.throwWithMessage(`Invalid fixture date: ${s}`)
  }

let run = () => {
  // 1. DateOnly invariants
  assertOk("DateOnly parses leap day 2024-02-29", DateOnly.fromString("2024-02-29"))->ignore
  assertErr(
    "DateOnly rejects non-leap 2025-02-29",
    DateOnly.fromString("2025-02-29"),
    e =>
      switch e {
      | InvalidDate(_) => true
      | _ => false
      },
  )
  assertErr(
    "DateOnly rejects invalid format",
    DateOnly.fromString("2026/05/01"),
    e =>
      switch e {
      | InvalidDate(_) => true
      | _ => false
      },
  )
  let yearEnd = unwrapDate("2026-12-30")
  let rolled = DateOnly.addDays(yearEnd, 3)
  assertTrue(
    "DateOnly crosses year boundary accurately",
    DateOnly.toString(rolled) == "2027-01-02",
    `got ${DateOnly.toString(rolled)}`,
  )
  assertTrue(
    "DateOnly diffDays is signed calendar difference",
    DateOnly.diffDays(rolled, yearEnd) == 3 && DateOnly.diffDays(yearEnd, rolled) == -3,
    "signed diff mismatch",
  )

  // 2. Task validation & state transitions
  assertErr(
    "Task rejects empty/whitespace title",
    Task.create(
      {
        id: "t-empty",
        title: "   ",
        description: "",
        projectId: None,
        planId: None,
        planStepId: None,
        status: Inbox,
        priority: Medium,
        scheduledDate: None,
        dueDate: None,
        estimatedMinutes: None,
        tags: [],
        sortOrder: 0,
      },
      ~now=1000.0,
    ),
    e =>
      switch e {
      | EmptyField(_) => true
      | _ => false
      },
  )
  assertErr(
    "Task rejects negative estimatedMinutes",
    Task.create(
      {
        id: "t-neg",
        title: "Valid",
        description: "",
        projectId: None,
        planId: None,
        planStepId: None,
        status: Todo,
        priority: Low,
        scheduledDate: None,
        dueDate: None,
        estimatedMinutes: Some(-10),
        tags: [],
        sortOrder: 0,
      },
      ~now=1000.0,
    ),
    e =>
      switch e {
      | NegativeValue(_) => true
      | _ => false
      },
  )

  switch Task.create(
    {
      id: "t1",
      title: "Draft architecture",
      description: "",
      projectId: None,
      planId: None,
      planStepId: None,
      status: Inbox,
      priority: High,
      scheduledDate: Some(unwrapDate("2026-03-10")),
      dueDate: None,
      estimatedMinutes: Some(45),
      tags: ["Design", " design ", "MVP"],
      sortOrder: 0,
    },
    ~now=1000.0,
  ) {
  | Error(_) => failTest("Task creation fixture", "unexpected error")
  | Ok(t1) =>
    assertTrue(
      "Task normalizes and deduplicates tags",
      Array.length(t1.tags) == 2 &&
      t1.tags->Array.getUnsafe(0) == "design" &&
      t1.tags->Array.getUnsafe(1) == "mvp",
      `got ${Array.join(t1.tags, ",")}`,
    )

    switch Task.transitionStatus(t1, Done, ~now=2000.0) {
    | Error(_) => failTest("Inbox -> Done transition", "should succeed")
    | Ok(doneTask) =>
      assertTrue(
        "Done sets completedAt timestamp",
        doneTask.completedAt == Some(2000.0),
        "completedAt not set",
      )
      assertErr(
        "Done -> Cancelled direct transition is rejected",
        Task.transitionStatus(doneTask, Cancelled, ~now=3000.0),
        e =>
          switch e {
          | InvalidStatusTransition(_) => true
          | _ => false
          },
      )
      switch Task.transitionStatus(doneTask, Todo, ~now=3500.0) {
      | Error(_) => failTest("Done -> Todo reopen", "should succeed")
      | Ok(reopened) =>
        assertTrue(
          "Reopening Done task clears completedAt",
          reopened.completedAt == None,
          "completedAt should be None",
        )
      }
    }
  }

  // 3. Work session validation
  assertOk("Work session allows non-negative duration", Validation.validateWorkSession(1000.0, 2500.0))->ignore
  assertErr(
    "Work session rejects endedAt < startedAt",
    Validation.validateWorkSession(5000.0, 4000.0),
    e => e == InvalidDuration,
  )

  // 4. DAG & Dependency invariants
  assertErr(
    "Dependency rejects self-dependency",
    Dependency.makeDependency(~predecessorId="a", ~successorId="a", ~lagDays=0),
    e =>
      switch e {
      | SelfDependency("a") => true
      | _ => false
      },
  )
  assertErr(
    "Dependency rejects negative lagDays",
    Dependency.makeDependency(~predecessorId="a", ~successorId="b", ~lagDays=-1),
    e =>
      switch e {
      | NegativeLagDays(-1) => true
      | _ => false
      },
  )
  assertErr(
    "DAG detects 3-node cycle",
    Dependency.topologicalSort(["a", "b", "c"], [("a", "b"), ("b", "c"), ("c", "a")]),
    e => e == DependencyCycle,
  )
  assertErr(
    "DAG rejects missing predecessor",
    Dependency.topologicalSort(["a", "b"], [("ghost", "b")]),
    e =>
      switch e {
      | MissingPredecessor("ghost") => true
      | _ => false
      },
  )
  assertErr(
    "DAG rejects duplicate node IDs",
    Dependency.topologicalSort(["a", "a"], []),
    e =>
      switch e {
      | DuplicateId("a") => true
      | _ => false
      },
  )

  // 5. Plan multi-parent DAG scheduling & immutable baseline
  let planFixture: plan = {
    id: "p1",
    projectId: None,
    name: "Release Cut",
    description: "",
    status: Draft,
    steps: [
      {
        id: "s-spec",
        title: "Freeze spec",
        description: "",
        estimatedMinutes: Some(60),
        priority: High,
        predecessorIds: [],
        dayOffset: 0,
        sortOrder: 0,
      },
      {
        id: "s-qa",
        title: "QA pass",
        description: "",
        estimatedMinutes: Some(120),
        priority: High,
        predecessorIds: ["s-spec"],
        dayOffset: 2,
        sortOrder: 1,
      },
      {
        id: "s-docs",
        title: "Write docs",
        description: "",
        estimatedMinutes: Some(60),
        priority: Medium,
        predecessorIds: ["s-spec"],
        dayOffset: 4,
        sortOrder: 2,
      },
      {
        id: "s-ship",
        title: "Ship",
        description: "",
        estimatedMinutes: Some(30),
        priority: Urgent,
        predecessorIds: ["s-qa", "s-docs"],
        dayOffset: 1,
        sortOrder: 3,
      },
    ],
    baseline: None,
    createdAt: 100.0,
    activatedAt: None,
  }

  let startDate = unwrapDate("2026-04-01")
  switch Plan.activate(planFixture, ~startDate, ~now=500.0) {
  | Error(_) => failTest("Plan activation", "expected Ok")
  | Ok(activePlan) =>
    let shipPlanned = Plan.findBaselineDate(activePlan, "s-ship")
    assertTrue(
      "Multi-parent step schedules from latest parent + offset",
      shipPlanned->Option.mapOr("", DateOnly.toString) == "2026-04-06",
      `got ${shipPlanned->Option.mapOr("None", DateOnly.toString)}`,
    )
    assertTrue("Activated plan status is Active", activePlan.status == Active, "expected Active")
    assertErr(
      "Baseline cannot be overwritten by re-activation",
      Plan.activate(activePlan, ~startDate=unwrapDate("2026-05-01"), ~now=900.0),
      e => e == BaselineImmutable,
    )
  }

  // 6. Scheduling derivation (blocked, overdue, eligible date lag, conflict)
  let today = unwrapDate("2026-06-10")
  let predTask: task = {
    id: "pred",
    title: "Predecessor",
    description: "",
    projectId: None,
    planId: None,
    planStepId: None,
    status: Todo,
    priority: High,
    scheduledDate: Some(unwrapDate("2026-06-08")),
    dueDate: None,
    estimatedMinutes: None,
    tags: [],
    checklist: [],
    recurrence: NoRepeat,
    sortOrder: 0,
    createdAt: 1.0,
    updatedAt: 1.0,
    completedAt: None,
  }
  let succTask: task = {
    id: "succ",
    title: "Successor",
    description: "",
    projectId: None,
    planId: None,
    planStepId: None,
    status: Todo,
    priority: Medium,
    scheduledDate: Some(unwrapDate("2026-06-09")),
    dueDate: None,
    estimatedMinutes: None,
    tags: [],
    checklist: [],
    recurrence: NoRepeat,
    sortOrder: 1,
    createdAt: 2.0,
    updatedAt: 2.0,
    completedAt: None,
  }
  let dep: dependency = {
    id: "pred->succ",
    predecessorId: "pred",
    successorId: "succ",
    lagDays: 3,
  }
  let derivs = Scheduling.deriveAll([predTask, succTask], ~dependencies=[dep], ~today)
  switch Map.get(derivs, "succ") {
  | None => failTest("Scheduling derivation exists", "missing succ derivation")
  | Some(d) =>
    assertTrue("Incomplete predecessor marks successor blocked", d.isBlocked, "expected blocked")
    assertTrue(
      "Earliest eligible date equals anchor + lagDays",
      d.earliestEligibleDate->Option.mapOr("", DateOnly.toString) == "2026-06-11",
      `got ${d.earliestEligibleDate->Option.mapOr("None", DateOnly.toString)}`,
    )
    let hasConflict = d.conflicts->Array.some(c =>
      switch c {
      | BeforeEarliestEligible(_) => true
      | _ => false
      }
    )
    assertTrue(
      "Scheduling before earliest eligible date flags conflict",
      hasConflict,
      "expected BeforeEarliestEligible",
    )
  }

  let tasksById = Map.make()
  Map.set(tasksById, "pred", predTask)
  Map.set(tasksById, "succ", succTask)
  assertErr(
    "validateScheduleMove rejects moving before predecessor lag",
    Scheduling.validateScheduleMove(
      succTask,
      ~targetDate=unwrapDate("2026-06-10"),
      ~tasksById,
      ~dependencies=[dep],
    ),
    e =>
      switch e {
      | ScheduleConflict(_) => true
      | _ => false
      },
  )

  // 7. Deviation tracking
  let devScheduleMoved = Deviation.calculate(
    ~plannedDate=Some(unwrapDate("2026-06-10")),
    ~scheduledDate=Some(unwrapDate("2026-06-12")),
    ~completedAt=None,
    ~status=Todo,
    ~today=unwrapDate("2026-06-10"),
  )
  assertTrue(
    "Deviation reports moved 2 days later",
    devScheduleMoved.scheduleShiftDays == Some(2) &&
      Deviation.summarize(devScheduleMoved) == "Moved 2 days later",
    `got ${Deviation.summarize(devScheduleMoved)}`,
  )

  let devOverdue = Deviation.calculate(
    ~plannedDate=Some(unwrapDate("2026-06-07")),
    ~scheduledDate=Some(unwrapDate("2026-06-07")),
    ~completedAt=None,
    ~status=Todo,
    ~today=unwrapDate("2026-06-10"),
  )
  assertTrue(
    "Deviation reports overdue by 3 days",
    devOverdue.overdueDays == Some(3) && Deviation.summarize(devOverdue) == "Overdue by 3 days",
    `got ${Deviation.summarize(devOverdue)}`,
  )

  let completedEarlyTs = Date.makeWithYMDHM(~year=2026, ~month=5, ~day=9, ~hours=12, ~minutes=0)->Date.getTime
  let devCompletedEarly = Deviation.calculate(
    ~plannedDate=Some(unwrapDate("2026-06-10")),
    ~scheduledDate=Some(unwrapDate("2026-06-12")),
    ~completedAt=Some(completedEarlyTs),
    ~status=Done,
    ~today=unwrapDate("2026-06-10"),
  )
  assertTrue(
    "Deviation distinguishes schedule shift (+2) from actual completion (-1)",
    devCompletedEarly.scheduleShiftDays == Some(2) &&
    devCompletedEarly.completionShiftDays == Some(-1) &&
    Deviation.summarize(devCompletedEarly) == "Completed 1 day earlier",
    `got ${Deviation.summarize(devCompletedEarly)}`,
  )

  // 8. Project domain & command invariants
  assertErr(
    "Project rejects empty name",
    Project.create(~id="p-empty", ~name="   ", ~now=100.0),
    e =>
      switch e {
      | EmptyField(_) => true
      | _ => false
      },
  )

  switch Project.create(~id="proj-1", ~name="Core Roadmap", ~color="not-hex", ~now=100.0) {
  | Error(_) => failTest("Project creation fixture", "unexpected error")
  | Ok(proj) =>
    assertTrue(
      "Project falls back safely on invalid hex color",
      String.startsWith(proj.color, "#") && String.length(proj.color) == 7,
      `got ${proj.color}`,
    )

    let linkedTask: task = {
      ...predTask,
      id: "linked-1",
      projectId: Some(proj.id),
      sortOrder: 0,
    }
    let secondTask: task = {
      ...succTask,
      id: "linked-2",
      projectId: None,
      sortOrder: 1,
    }
    let stateWithProj: AppState.t = {
      ...AppState.empty(~today),
      projects: [proj],
      tasks: [linkedTask, secondTask],
    }

    switch Commands.planDeleteProject(stateWithProj, ~projectId=proj.id, ~eventId="e-del", ~now=200.0) {
    | Error(_) => failTest("planDeleteProject unlinks tasks", "expected Ok")
    | Ok(del) =>
      assertTrue(
        "Deleting project unlinks associated tasks without dropping them",
        Array.length(del.unlinkedTasks) == 1 &&
        Option.isNone((del.unlinkedTasks->Array.getUnsafe(0)).projectId),
        "expected 1 unlinked task with projectId=None",
      )
    }

    switch Commands.planReorderWithinList(
      ~orderedTasks=[linkedTask, secondTask],
      ~taskId="linked-2",
      ~direction=-1,
      ~eventId="e-reo",
      ~now=250.0,
    ) {
    | Error(_) => failTest("planReorderWithinList", "expected Ok")
    | Ok(batch) =>
      assertTrue(
        "Reordering swaps positions and compacts sortOrder 0..N-1",
        Array.length(batch.tasks) == 2 &&
        (batch.tasks->Array.getUnsafe(0)).id == "linked-2" &&
        (batch.tasks->Array.getUnsafe(0)).sortOrder == 0 &&
        (batch.tasks->Array.getUnsafe(1)).id == "linked-1" &&
        (batch.tasks->Array.getUnsafe(1)).sortOrder == 1,
        "unexpected reorder output",
      )
    }
  }

  // 9. Milestone 3: Calendar grid, week builder, DAG layers, dependency & plan commands
  switch Scheduling.buildMonthGrid(~year=2024, ~month=2) {
  | Error(_) => failTest("buildMonthGrid leap Feb 2024", "expected Ok")
  | Ok(cells) =>
    let hasLeapDay = cells->Array.some(c => DateOnly.toString(c.date) == "2024-02-29" && c.inCurrentMonth)
    assertTrue(
      "Month grid for leap Feb 2024 is multiple of 7 and includes 2024-02-29",
      mod(Array.length(cells), 7) == 0 && Array.length(cells) >= 28 && hasLeapDay,
      `len=${Int.toString(Array.length(cells))}`,
    )
    let firstCell = cells->Array.getUnsafe(0)
    assertTrue(
      "Month grid starts on Monday (2024-01-29 for Feb 2024)",
      DateOnly.toString(firstCell.date) == "2024-01-29" && !firstCell.inCurrentMonth,
      `got ${DateOnly.toString(firstCell.date)}`,
    )
  }

  switch Scheduling.buildMonthGrid(~year=2026, ~month=12) {
  | Error(_) => failTest("buildMonthGrid Dec 2026", "expected Ok")
  | Ok(cells) =>
    let hasJan2027 = cells->Array.some(c => DateOnly.toString(c.date) == "2027-01-01" && !c.inCurrentMonth)
    assertTrue(
      "Month grid crosses Dec/Jan year boundary",
      mod(Array.length(cells), 7) == 0 && hasJan2027,
      "missing 2027-01-01 trailing cell",
    )
  }

  let newYearEve = unwrapDate("2026-12-31")
  let monStart = Scheduling.weekStartForDate(newYearEve)
  let weekDays = Scheduling.buildWeekDays(monStart)
  assertTrue(
    "weekStartForDate + buildWeekDays returns 7 Monday-first days across year boundary",
    DateOnly.toString(monStart) == "2026-12-28" &&
    Array.length(weekDays) == 7 &&
    DateOnly.toString(weekDays->Array.getUnsafe(6)) == "2027-01-03",
    `start=${DateOnly.toString(monStart)}`,
  )

  switch Plan.computeStepLayers(planFixture.steps) {
  | Error(_) => failTest("Plan.computeStepLayers diamond DAG", "expected Ok")
  | Ok(layers) =>
    let layerOf = id =>
      layers->Array.find(((s, _)) => s.id == id)->Option.map(((_, l)) => l)
    assertTrue(
      "Diamond DAG computes layers 0, 1, 1, 2",
      layerOf("s-spec") == Some(0) &&
      layerOf("s-qa") == Some(1) &&
      layerOf("s-docs") == Some(1) &&
      layerOf("s-ship") == Some(2),
      "unexpected layer assignment",
    )
  }

  let depState: AppState.t = {
    ...AppState.empty(~today),
    tasks: [predTask, succTask],
    dependencies: [dep],
  }
  assertErr(
    "planAddDependency rejects cycle",
    Commands.planAddDependency(
      depState,
      ~predecessorId="succ",
      ~successorId="pred",
      ~lagDays=0,
      ~eventId="e-cyc",
      ~now=500.0,
    ),
    e => e == DependencyCycle,
  )
  assertErr(
    "planAddDependency rejects negative lagDays",
    Commands.planAddDependency(
      depState,
      ~predecessorId="pred",
      ~successorId="succ",
      ~lagDays=-2,
      ~eventId="e-neg-lag",
      ~now=500.0,
    ),
    e =>
      switch e {
      | NegativeLagDays(-2) => true
      | _ => false
      },
  )

  switch Commands.planDeleteTask(depState, ~taskId="pred", ~eventId="e-del-pred", ~now=600.0) {
  | Error(_) => failTest("planDeleteTask collects removedDependencyIds", "expected Ok")
  | Ok(del) =>
    assertTrue(
      "Deleting task reports touching dependency IDs for atomic cleanup",
      Array.length(del.removedDependencyIds) == 1 &&
      (del.removedDependencyIds->Array.getUnsafe(0)) == "pred->succ",
      "missing removed dependency id",
    )
  }

  switch Plan.activate(planFixture, ~startDate, ~now=500.0) {
  | Error(_) => failTest("Active plan immutability fixture", "expected Ok")
  | Ok(activePlan) =>
    let stateWithActive: AppState.t = {...AppState.empty(~today), plans: [activePlan]}
    assertErr(
      "planUpdateDraftPlan rejects editing non-Draft plan",
      Commands.planUpdateDraftPlan(
        stateWithActive,
        ~planId=activePlan.id,
        ~name="Tampered",
        ~description="",
        ~projectId=None,
        ~steps=activePlan.steps,
        ~eventId="e-tamper",
        ~now=700.0,
      ),
      e => e == BaselineImmutable,
    )
  }

  // 10. Milestone 4: Plan activation instantiation, lifecycle transitions, deviations, work sessions & weekly review
  let m4Start = unwrapDate("2026-06-08") // Monday
  let m4DraftState: AppState.t = {...AppState.empty(~today=unwrapDate("2026-06-10")), plans: [planFixture]}
  switch Commands.planActivatePlan(
    m4DraftState,
    ~planId=planFixture.id,
    ~startDate=m4Start,
    ~makeTaskId=sid => `task-${sid}`,
    ~eventId="e-act-1",
    ~now=1000.0,
  ) {
  | Error(e) => failTest("planActivatePlan instantiates tasks & deps", domainErrorToString(e))
  | Ok(act) =>
    assertTrue(
      "planActivatePlan freezes baseline and creates 4 linked tasks + 4 DAG dependencies",
      act.plan.status == Active &&
      Option.isSome(act.plan.baseline) &&
      Array.length(act.tasks) == 4 &&
      Array.length(act.dependencies) == 4,
      `tasks=${Int.toString(Array.length(act.tasks))}, deps=${Int.toString(Array.length(act.dependencies))}`,
    )

    let shiftedTasks = act.tasks->Array.map(t =>
      t.planStepId == Some("s-ship")
        ? {...t, scheduledDate: Some(DateOnly.addDays(unwrapDate("2026-06-13"), 2))}
        : t.planStepId == Some("s-spec")
        ? {
            ...t,
            status: Done,
            completedAt: Some(
              Date.makeWithYMDHM(~year=2026, ~month=5, ~day=8, ~hours=14, ~minutes=0)->Date.getTime,
            ),
          }
        : t
    )

    let m4ActiveState: AppState.t = {
      ...m4DraftState,
      plans: [act.plan],
      tasks: shiftedTasks,
      dependencies: act.dependencies,
    }

    assertErr(
      "Re-activating active plan returns BaselineImmutable",
      Commands.planActivatePlan(
        m4ActiveState,
        ~planId=act.plan.id,
        ~startDate=unwrapDate("2026-07-01"),
        ~makeTaskId=sid => `dup-${sid}`,
        ~eventId="e-act-dup",
        ~now=1500.0,
      ),
      e => e == BaselineImmutable,
    )

    switch Queries.buildPlanReviewSummary(m4ActiveState, act.plan) {
    | None => failTest("buildPlanReviewSummary for active plan", "expected Some")
    | Some(summary) =>
      assertTrue(
        "Plan review tracks 1 done and 1 shifted step without altering baseline",
        summary.doneSteps == 1 &&
        summary.shiftedSteps == 1 &&
        Plan.findBaselineDate(act.plan, "s-ship")->Option.mapOr("", DateOnly.toString) == "2026-06-13",
        `done=${Int.toString(summary.doneSteps)}, shifted=${Int.toString(summary.shiftedSteps)}`,
      )
    }

    switch Commands.planTransitionStatus(
      m4ActiveState,
      ~planId=act.plan.id,
      ~nextStatus=Completed,
      ~eventId="e-plan-done",
      ~now=2000.0,
    ) {
    | Error(e) => failTest("Active -> Completed transition", domainErrorToString(e))
    | Ok(compMut) =>
      assertTrue(
        "Completing plan preserves immutable baseline snapshot",
        compMut.plan.status == Completed && Option.isSome(compMut.plan.baseline),
        "baseline lost on completion",
      )
      assertErr(
        "Completed -> Draft transition is rejected",
        Commands.planTransitionStatus(
          {...m4ActiveState, plans: [compMut.plan]},
          ~planId=compMut.plan.id,
          ~nextStatus=Draft,
          ~eventId="e-plan-back",
          ~now=2100.0,
        ),
        e =>
          switch e {
          | InvalidPlanTransition(_) => true
          | _ => false
          },
      )
    }

    let sessStart = Date.makeWithYMDHM(~year=2026, ~month=5, ~day=9, ~hours=10, ~minutes=0)->Date.getTime
    let sessEnd = sessStart +. 45.0 *. 60000.0
    assertErr(
      "planLogWorkSession rejects negative duration",
      Commands.planLogWorkSession(
        m4ActiveState,
        ~sessionId="ws-bad",
        ~taskId="task-s-spec",
        ~startedAt=sessEnd,
        ~endedAt=sessStart,
        ~eventId="e-ws-bad",
        ~now=3000.0,
      ),
      e => e == InvalidDuration,
    )
    assertErr(
      "planLogWorkSession rejects unknown task",
      Commands.planLogWorkSession(
        m4ActiveState,
        ~sessionId="ws-ghost",
        ~taskId="missing-task",
        ~startedAt=sessStart,
        ~endedAt=sessEnd,
        ~eventId="e-ws-ghost",
        ~now=3000.0,
      ),
      e =>
        switch e {
        | TaskNotFound(_) => true
        | _ => false
        },
    )

    switch Commands.planLogWorkSession(
      m4ActiveState,
      ~sessionId="ws-1",
      ~taskId="task-s-spec",
      ~startedAt=sessStart,
      ~endedAt=sessEnd,
      ~note="Reviewed spec edge cases",
      ~eventId="e-ws-1",
      ~now=3000.0,
    ) {
    | Error(e) => failTest("planLogWorkSession valid session", domainErrorToString(e))
    | Ok(wsMut) =>
      let stateWithWs: AppState.t = {...m4ActiveState, workSessions: [wsMut.session]}
      let review = Queries.buildWeeklyReview(stateWithWs, ~weekStart=m4Start)
      assertTrue(
        "Weekly review aggregates completed tasks, 45m session, and active plan summary",
        Array.length(review.completedTasks) == 1 &&
        review.totalLoggedMinutes == 45 &&
        Array.length(review.planSummaries) == 1,
        `completed=${Int.toString(Array.length(review.completedTasks))}, mins=${Int.toString(review.totalLoggedMinutes)}`,
      )
      switch Commands.planDeleteTask(
        stateWithWs,
        ~taskId="task-s-spec",
        ~eventId="e-del-ws-task",
        ~now=4000.0,
      ) {
      | Error(e) => failTest("planDeleteTask collects removedWorkSessionIds", domainErrorToString(e))
      | Ok(del) =>
        assertTrue(
          "Deleting task reports linked work session IDs for atomic cleanup",
          Array.length(del.removedWorkSessionIds) == 1 &&
          (del.removedWorkSessionIds->Array.getUnsafe(0)) == "ws-1",
          "missing removedWorkSessionIds",
        )
      }
    }
  }

  // 11. Phase 5: Plan cloning, Activity & Calendar filtering, Review Markdown export & SampleWorkspace validation
  switch Plan.activate(planFixture, ~startDate=m4Start, ~now=1000.0) {
  | Error(e) => failTest("Phase 5 clone fixture activation", domainErrorToString(e))
  | Ok(activeSrc) =>
    let cloneState: AppState.t = {...AppState.empty(~today=m4Start), plans: [activeSrc]}
    switch Commands.planClonePlanAsDraft(
      cloneState,
      ~sourcePlanId=activeSrc.id,
      ~newPlanId="p1-clone",
      ~makeStepId=sid => `copy-${sid}`,
      ~eventId="e-clone-1",
      ~now=2000.0,
    ) {
    | Error(e) => failTest("planClonePlanAsDraft on Active plan", domainErrorToString(e))
    | Ok(cloneMut) =>
      let cloned = cloneMut.plan
      let shipStep = cloned.steps->Array.find(s => s.id == "copy-s-ship")
      let predsRemapped = shipStep->Option.mapOr(false, s =>
        s.predecessorIds->Array.some(id => id == "copy-s-qa") &&
        s.predecessorIds->Array.some(id => id == "copy-s-docs")
      )
      assertTrue(
        "planClonePlanAsDraft produces Draft with no baseline and remapped DAG step IDs",
        cloned.status == Draft &&
        Option.isNone(cloned.baseline) &&
        cloned.name == "Release Cut (Copy)" &&
        predsRemapped &&
        Result.isOk(Plan.calculateSchedule(cloned, ~startDate=m4Start)),
        "cloned draft mismatch",
      )
    }
  }

  let sampleToday = unwrapDate("2026-12-19")
  let seed = SampleWorkspace.build(~today=sampleToday, ~now=1700003000000.0)
  let exportedSeed = ExportImport.exportJson(
    ~projects=seed.projects,
    ~tasks=seed.tasks,
    ~plans=seed.plans,
    ~dependencies=seed.dependencies,
    ~workSessions=seed.workSessions,
    ~activityEvents=seed.activityEvents,
    ~now=1700003000000.0,
  )
  switch ExportImport.parseImportJson(exportedSeed) {
  | Error(msg) => failTest("SampleWorkspace round-trips cleanly through ExportImport", msg)
  | Ok(parsedSeed) =>
    assertTrue(
      "SampleWorkspace produces valid backup with 2 projects, 6 tasks, 2 plans, 2 sessions",
      Array.length(parsedSeed.projects) == 2 &&
      Array.length(parsedSeed.tasks) == 6 &&
      Array.length(parsedSeed.plans) == 2 &&
      Array.length(parsedSeed.workSessions) == 2,
      `got p=${Int.toString(Array.length(parsedSeed.projects))}, t=${Int.toString(Array.length(parsedSeed.tasks))}, pl=${Int.toString(Array.length(parsedSeed.plans))}, ws=${Int.toString(Array.length(parsedSeed.workSessions))}`,
    )
  }

  let sampleState: AppState.t = {
    AppState.projects: seed.projects,
    tasks: seed.tasks,
    plans: seed.plans,
    dependencies: seed.dependencies,
    workSessions: seed.workSessions,
    activityEvents: seed.activityEvents,
    today: sampleToday,
  }
  let sampleDerivs = Queries.derivations(sampleState)
  let overdueOnly = Queries.filterCalendarTasks(
    sampleState.tasks,
    ~derivationsMap=sampleDerivs,
    ~attention=Queries.OverdueOnly,
  )
  let blockedOnly = Queries.filterCalendarTasks(
    sampleState.tasks,
    ~derivationsMap=sampleDerivs,
    ~attention=Queries.BlockedOnly,
  )
  let launchProjOnly = Queries.filterCalendarTasks(
    sampleState.tasks,
    ~derivationsMap=sampleDerivs,
    ~projectIdFilter=Some("sample-proj-launch"),
  )
  assertTrue(
    "filterCalendarTasks filters Overdue, Blocked, and Project accurately",
    Array.length(overdueOnly) >= 1 &&
    Array.length(blockedOnly) >= 1 &&
    Array.length(launchProjOnly) == 5,
    `ov=${Int.toString(Array.length(overdueOnly))}, bl=${Int.toString(Array.length(blockedOnly))}, proj=${Int.toString(Array.length(launchProjOnly))}`,
  )

  let filteredBackups = Queries.filterEvents(
    sampleState,
    ~category=Queries.BackupEvents,
    ~search="sample",
  )
  let filteredNoMatch = Queries.filterEvents(
    sampleState,
    ~category=Queries.SessionEvents,
    ~search="nonexistent-xyz",
  )
  assertTrue(
    "filterEvents filters by event category and case-insensitive search",
    Array.length(filteredBackups) == 1 && Array.length(filteredNoMatch) == 0,
    `backups=${Int.toString(Array.length(filteredBackups))}, nomatch=${Int.toString(Array.length(filteredNoMatch))}`,
  )

  let sampleWeekStart = Scheduling.weekStartForDate(sampleToday)
  let sampleReview = Queries.buildWeeklyReview(sampleState, ~weekStart=sampleWeekStart)
  let md = ExportImport.exportReviewMarkdown(sampleReview, ~tasks=sampleState.tasks)
  assertTrue(
    "exportReviewMarkdown includes week header, plan deviation, and session minutes",
    String.includes(md, `# yatl Weekly Review (${DateOnly.toString(sampleWeekStart)}`) &&
    String.includes(md, "v1.0 Launch Checklist") &&
    String.includes(md, "75 minutes"),
    "markdown export missing expected sections",
  )

  // 12. Phase 6: Recurrence, checklists, downstream cascade shift, critical path, drag move, tag/date filters & legacy codecs
  let jan31 = unwrapDate("2026-01-31")
  let dec15 = unwrapDate("2026-12-15")
  assertTrue(
    "advanceByRecurrence handles Daily, Weekly, Monthly end-of-month clamping, and Dec->Jan rollover",
    DateOnly.toString(Task.advanceByRecurrence(jan31, Daily)) == "2026-02-01" &&
    DateOnly.toString(Task.advanceByRecurrence(jan31, Weekly)) == "2026-02-07" &&
    DateOnly.toString(Task.advanceByRecurrence(jan31, Monthly)) == "2026-02-28" &&
    DateOnly.toString(Task.advanceByRecurrence(dec15, Monthly)) == "2027-01-15",
    "recurrence advancement mismatch",
  )

  let recurringSrc: task = {
    ...predTask,
    id: "rec-src",
    title: "Weekly triage",
    status: Done,
    scheduledDate: Some(unwrapDate("2026-06-08")),
    dueDate: Some(unwrapDate("2026-06-09")),
    checklist: [
      {id: "cl-1", title: "Review inbox", done: true},
      {id: "cl-2", title: "Check blockers", done: true},
    ],
    recurrence: Weekly,
    tags: ["routine", "ops"],
  }
  switch Commands.planSpawnRecurringTask(
    {...AppState.empty(~today), tasks: [recurringSrc]},
    ~completedTask=recurringSrc,
    ~newTaskId="rec-next",
    ~eventId="e-rec-next",
    ~now=5000.0,
  ) {
  | None => failTest("planSpawnRecurringTask spawns next occurrence", "expected Some")
  | Some(spawn) =>
    let allReset = spawn.task.checklist->Array.every(c => !c.done)
    assertTrue(
      "planSpawnRecurringTask creates Todo task with advanced dates and reset checklist",
      spawn.task.status == Todo &&
      spawn.task.scheduledDate->Option.mapOr("", DateOnly.toString) == "2026-06-15" &&
      spawn.task.dueDate->Option.mapOr("", DateOnly.toString) == "2026-06-16" &&
      Array.length(spawn.task.checklist) == 2 &&
      allReset &&
      spawn.task.recurrence == Weekly,
      "spawned recurring task mismatch",
    )
  }

  let gA: task = {...predTask, id: "g-a", estimatedMinutes: Some(30), scheduledDate: Some(unwrapDate("2026-06-01")), tags: ["alpha"]}
  let gB: task = {...predTask, id: "g-b", estimatedMinutes: Some(20), scheduledDate: Some(unwrapDate("2026-06-02")), tags: ["beta"]}
  let gC: task = {...predTask, id: "g-c", estimatedMinutes: Some(120), scheduledDate: Some(unwrapDate("2026-06-03")), tags: ["alpha", "beta"]}
  let gD: task = {...predTask, id: "g-d", estimatedMinutes: Some(40), scheduledDate: Some(unwrapDate("2026-06-05")), tags: ["gamma"]}
  let gUnrelated: task = {...predTask, id: "g-u", estimatedMinutes: Some(300), scheduledDate: Some(unwrapDate("2026-06-01")), tags: ["solo"]}
  let gDeps: array<dependency> = [
    {id: "g-a->g-b", predecessorId: "g-a", successorId: "g-b", lagDays: 1},
    {id: "g-a->g-c", predecessorId: "g-a", successorId: "g-c", lagDays: 2},
    {id: "g-b->g-d", predecessorId: "g-b", successorId: "g-d", lagDays: 1},
    {id: "g-c->g-d", predecessorId: "g-c", successorId: "g-d", lagDays: 1},
  ]
  let downFromA = Dependency.computeDownstream("g-a", gDeps)
  assertTrue(
    "computeDownstream returns transitive downstream IDs excluding root and unrelated tasks",
    Array.length(downFromA) == 3 &&
    downFromA->Array.some(id => id == "g-b") &&
    downFromA->Array.some(id => id == "g-c") &&
    downFromA->Array.some(id => id == "g-d") &&
    !(downFromA->Array.some(id => id == "g-u")),
    `got ${Array.join(downFromA, ",")}`,
  )

  let cascade = Scheduling.computeCascadeShift(
    [gA, gB, gC, gD, gUnrelated],
    ~dependencies=gDeps,
    ~rootTaskId="g-a",
    ~shiftDays=3,
  )
  let shiftedIds = cascade->Array.map(item => item.task.id)
  let gDNew = cascade->Array.find(item => item.task.id == "g-d")->Option.map(i => DateOnly.toString(i.newDate))
  assertTrue(
    "computeCascadeShift shifts root and downstream dependents only without moving unrelated tasks",
    Array.length(cascade) == 4 &&
    !(shiftedIds->Array.some(id => id == "g-u")) &&
    gDNew == Some("2026-06-08"),
    `len=${Int.toString(Array.length(cascade))}, gDNew=${gDNew->Option.getOr("None")}`,
  )

  let critPath = Scheduling.computeCriticalPath([gA, gB, gC, gD, gUnrelated], ~dependencies=gDeps)
  assertTrue(
    "computeCriticalPath picks longest weighted dependency chain (g-a -> g-c -> g-d)",
    Array.length(critPath) == 3 &&
    critPath->Array.getUnsafe(0) == "g-a" &&
    critPath->Array.getUnsafe(1) == "g-c" &&
    critPath->Array.getUnsafe(2) == "g-d",
    `got ${Array.join(critPath, " -> ")}`,
  )

  switch Commands.planMoveTaskToIndex(
    ~orderedTasks=[gA, gB, gC],
    ~taskId="g-c",
    ~targetIndex=0,
    ~eventId="e-move-0",
    ~now=6000.0,
  ) {
  | Error(e) => failTest("planMoveTaskToIndex", domainErrorToString(e))
  | Ok(batch) =>
    assertTrue(
      "planMoveTaskToIndex moves task to targetIndex and compacts sortOrder 0..N-1",
      Array.length(batch.tasks) == 3 &&
      (batch.tasks->Array.getUnsafe(0)).id == "g-c" &&
      (batch.tasks->Array.getUnsafe(0)).sortOrder == 0 &&
      (batch.tasks->Array.getUnsafe(1)).id == "g-a" &&
      (batch.tasks->Array.getUnsafe(2)).id == "g-b",
      "move reorder mismatch",
    )
  }

  let filterState: AppState.t = {
    ...AppState.empty(~today),
    tasks: [gA, gB, gC, gD, gUnrelated],
  }
  let tagsAll = Queries.allTags(filterState)
  let alphaInRange = Queries.filterTasks(
    filterState,
    ~filter=AllTasks,
    ~tagFilter=Some("alpha"),
    ~dateFrom=Some(unwrapDate("2026-06-02")),
    ~dateTo=Some(unwrapDate("2026-06-04")),
  )
  assertTrue(
    "allTags and filterTasks filter accurately by tag and date range",
    Array.length(tagsAll) == 4 &&
    Array.length(alphaInRange) == 1 &&
    (alphaInRange->Array.getUnsafe(0)).id == "g-c",
    `tags=${Array.join(tagsAll, ",")}, matched=${Int.toString(Array.length(alphaInRange))}`,
  )

  assertTrue(
    "checklistProgress returns (done, total) or None for empty checklist",
    Queries.checklistProgress(recurringSrc) == Some((2, 2)) &&
    Option.isNone(Queries.checklistProgress(gA)),
    "checklist progress mismatch",
  )

  let legacyTaskRaw = `{"id":"leg-1","title":"Legacy Task","description":"","projectId":null,"planId":null,"planStepId":null,"status":"Todo","priority":"Medium","scheduledDate":"2026-06-01","dueDate":null,"estimatedMinutes":null,"tags":[],"sortOrder":0,"createdAt":1,"updatedAt":1,"completedAt":null}`
  switch JSON.parseOrThrow(legacyTaskRaw)->Codecs.decodeTask {
  | Error(msg) => failTest("Codecs.decodeTask legacy task compatibility", msg)
  | Ok(lt) =>
    assertTrue(
      "Legacy task JSON omitting checklist & recurrence decodes safely with defaults",
      Array.length(lt.checklist) == 0 && lt.recurrence == NoRepeat,
      "legacy decode defaults mismatch",
    )
  }

  // 13. Expanded recurrence (Weekdays & Biweekly), Jalali calendar conversions, and backup scope
  let fri = unwrapDate("2026-12-18")
  let sat = unwrapDate("2026-12-19")
  let tue = unwrapDate("2026-12-15")
  assertTrue(
    "advanceByRecurrence Weekdays skips weekend and Biweekly adds 14 days",
    DateOnly.toString(Task.advanceByRecurrence(fri, Weekdays)) == "2026-12-21" &&
    DateOnly.toString(Task.advanceByRecurrence(sat, Weekdays)) == "2026-12-21" &&
    DateOnly.toString(Task.advanceByRecurrence(tue, Weekdays)) == "2026-12-16" &&
    DateOnly.toString(Task.advanceByRecurrence(tue, Biweekly)) == "2026-12-29" &&
    recurrenceFromString(recurrenceToString(Weekdays)) == Weekdays &&
    recurrenceFromString(recurrenceToString(Biweekly)) == Biweekly,
    "expanded recurrence mismatch",
  )

  let nowruz1403 = Jalali.gregorianToJalali(unwrapDate("2024-03-20"))
  let esfand30_1403 = Jalali.gregorianToJalali(unwrapDate("2025-03-20"))
  let nowruz1404 = Jalali.gregorianToJalali(unwrapDate("2025-03-21"))
  let nowruz1405 = Jalali.gregorianToJalali(unwrapDate("2026-03-21"))
  let todayJ = Jalali.gregorianToJalali(unwrapDate("2026-12-19"))
  assertTrue(
    "Jalali Gregorian anchor dates match Nowruz and leap year Esfand 30",
    nowruz1403.year == 1403 && nowruz1403.month == 1 && nowruz1403.day == 1 &&
    esfand30_1403.year == 1403 && esfand30_1403.month == 12 && esfand30_1403.day == 30 &&
    nowruz1404.year == 1404 && nowruz1404.month == 1 && nowruz1404.day == 1 &&
    nowruz1405.year == 1405 && nowruz1405.month == 1 && nowruz1405.day == 1 &&
    todayJ.year == 1405 && todayJ.month == 9 && todayJ.day == 28 &&
    Jalali.isLeapJalaliYear(1403) &&
    !Jalali.isLeapJalaliYear(1404) &&
    !Jalali.isLeapJalaliYear(1405) &&
    Jalali.daysInJalaliMonth(1403, 12) == 30 &&
    Jalali.daysInJalaliMonth(1404, 12) == 29,
    `1403=${Int.toString(nowruz1403.year)}-${Int.toString(nowruz1403.month)}-${Int.toString(nowruz1403.day)}, today=${Int.toString(todayJ.year)}-${Int.toString(todayJ.month)}-${Int.toString(todayJ.day)}`,
  )

  let roundTripOk = ref(true)
  let startRt = unwrapDate("2024-03-01")
  for i in 0 to 1100 {
    let g = DateOnly.addDays(startRt, i)
    let j = Jalali.gregorianToJalali(g)
    let gBack = Jalali.jalaliToGregorian(j.year, j.month, j.day)
    if !DateOnly.equals(g, gBack) {
      roundTripOk := false
    }
  }
  assertTrue(
    "Jalali round-trip gregorian -> jalali -> gregorian holds across 1100 consecutive days",
    roundTripOk.contents,
    "round-trip mismatch",
  )

  let azarGrid = Jalali.buildJalaliMonthGrid(~jYear=1405, ~jMonth=9)
  let azarInMonth = azarGrid->Array.filter(c => c.inCurrentMonth)
  let (nextJY, nextJM) = Jalali.stepJalaliMonth(1405, 12, 1)
  let (prevJY, prevJM) = Jalali.stepJalaliMonth(1405, 1, -1)
  let satWeekStart = Jalali.weekStartForDate(unwrapDate("2026-12-19"), Jalali)
  let sunWeekStart = Jalali.weekStartForDate(unwrapDate("2026-12-20"), Jalali)
  assertTrue(
    "Jalali month grid, month rollover, and Saturday-first week start work cleanly",
    mod(Array.length(azarGrid), 7) == 0 &&
    Array.length(azarInMonth) == 30 &&
    nextJY == 1406 && nextJM == 1 &&
    prevJY == 1404 && prevJM == 12 &&
    DateOnly.toString(satWeekStart) == "2026-12-19" &&
    DateOnly.toString(sunWeekStart) == "2026-12-19" &&
    calendarSystemFromString(calendarSystemToString(Jalali)) == Jalali,
    "jalali grid/week mismatch",
  )

  let sampleSavedView: savedFilterView = {
    id: "sv-backup-1",
    name: "High Ops",
    statusFilter: Some(Todo),
    projectIdFilter: None,
    tagFilter: Some("ops"),
    dateFrom: None,
    dateTo: None,
    search: "triage",
  }
  let fullBackup = ExportImport.exportJson(
    ~tasks=[gA],
    ~activityEvents=[],
    ~savedViews=[sampleSavedView],
    ~theme=Some("goy-dark"),
    ~calendarSystem=Some("jalali"),
    ~now=9000.0,
  )
  switch ExportImport.parseImportJson(fullBackup) {
  | Error(msg) => failTest("ExportImport expanded backup round-trip", msg)
  | Ok(payload) =>
    assertTrue(
      "ExportImport preserves savedViews, theme, and calendarSystem",
      Array.length(payload.savedViews) == 1 &&
      (payload.savedViews->Array.getUnsafe(0)).name == "High Ops" &&
      payload.theme == Some("goy-dark") &&
      payload.calendarSystem == Some("jalali"),
      "expanded backup fields mismatch",
    )
  }

  let legacyBackup = `{"app":"yatl","schemaVersion":1,"exportedAt":1000,"tasks":[],"activityEvents":[]}`
  switch ExportImport.parseImportJson(legacyBackup) {
  | Error(msg) => failTest("ExportImport legacy backup compatibility", msg)
  | Ok(payload) =>
    assertTrue(
      "Legacy backup omitting savedViews, theme, and calendarSystem imports cleanly",
      Array.length(payload.savedViews) == 0 &&
      Option.isNone(payload.theme) &&
      Option.isNone(payload.calendarSystem),
      "legacy backup defaults mismatch",
    )
  }

  {
    "passed": passed.contents,
    "failed": failed.contents,
  }
}
