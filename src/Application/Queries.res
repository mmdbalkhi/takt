// Pure read queries and derived view models over AppState.

open Types

let sortTasksForList = (tasks: array<task>): array<task> => {
  let copy = Array.copy(tasks)
  copy->Array.sort((a, b) => {
    let aTerm = isTerminalStatus(a.status) ? 1 : 0
    let bTerm = isTerminalStatus(b.status) ? 1 : 0
    if aTerm != bTerm {
      Int.compare(aTerm, bTerm)
    } else {
      let pCmp = Int.compare(priorityRank(a.priority), priorityRank(b.priority))
      if pCmp != Ordering.equal {
        pCmp
      } else {
        switch (a.scheduledDate, b.scheduledDate) {
        | (Some(da), Some(db)) =>
          let dCmp = Int.compare(DateOnly.toEpochDay(da), DateOnly.toEpochDay(db))
          dCmp != Ordering.equal ? dCmp : Int.compare(a.sortOrder, b.sortOrder)
        | (Some(_), None) => Ordering.less
        | (None, Some(_)) => Ordering.greater
        | (None, None) => Float.compare(b.createdAt, a.createdAt)
        }
      }
    }
  })
  copy
}

let filterTasks = (
  state: AppState.t,
  ~filter: AppState.taskFilter,
  ~projectIdFilter: option<string>=None,
  ~tagFilter: option<string>=None,
  ~dateFrom: option<dateOnly>=None,
  ~dateTo: option<dateOnly>=None,
  ~search: string="",
): array<task> => {
  let q = String.trim(search)->String.toLowerCase
  let matchesFilter = (t: task): bool =>
    switch filter {
    | AllTasks => true
    | InboxView => t.status == Inbox
    | TodayView =>
      switch t.scheduledDate {
      | Some(d) =>
        DateOnly.equals(d, state.today) ||
        (!isTerminalStatus(t.status) && DateOnly.isBefore(d, state.today))
      | None => false
      }
    | ProjectView(pid) => t.projectId == Some(pid)
    | StatusFilter(s) => t.status == s
    }

  let matchesProject = (t: task): bool =>
    switch projectIdFilter {
    | None => true
    | Some("__none__") => Option.isNone(t.projectId)
    | Some(pid) => t.projectId == Some(pid)
    }

  let matchesTag = (t: task): bool =>
    switch tagFilter {
    | None => true
    | Some(tag) => t.tags->Array.some(x => x == tag)
    }

  let matchesDateRange = (t: task): bool =>
    switch (dateFrom, dateTo) {
    | (None, None) => true
    | (optFrom, optTo) =>
      switch (t.scheduledDate, t.dueDate) {
      | (None, None) => false
      | (Some(d), _) | (None, Some(d)) =>
        let afterFrom = switch optFrom {
        | None => true
        | Some(f) => !DateOnly.isBefore(d, f)
        }
        let beforeTo = switch optTo {
        | None => true
        | Some(td) => !DateOnly.isAfter(d, td)
        }
        afterFrom && beforeTo
      }
    }

  let matchesSearch = (t: task): bool =>
    if String.length(q) == 0 {
      true
    } else {
      String.includes(String.toLowerCase(t.title), q) ||
      String.includes(String.toLowerCase(t.description), q) ||
      t.tags->Array.some(tag => String.includes(tag, q))
    }

  let filtered =
    state.tasks->Array.filter(t =>
      matchesFilter(t) &&
      matchesProject(t) &&
      matchesTag(t) &&
      matchesDateRange(t) &&
      matchesSearch(t)
    )

  switch filter {
  | TodayView =>
    let copy = Array.copy(filtered)
    copy->Array.sort((a, b) => {
      let aTerm = isTerminalStatus(a.status) ? 1 : 0
      let bTerm = isTerminalStatus(b.status) ? 1 : 0
      if aTerm != bTerm {
        Int.compare(aTerm, bTerm)
      } else {
        let ordCmp = Int.compare(a.sortOrder, b.sortOrder)
        ordCmp != Ordering.equal
          ? ordCmp
          : Int.compare(priorityRank(a.priority), priorityRank(b.priority))
      }
    })
    copy
  | _ => sortTasksForList(filtered)
  }
}

type taskCounts = {
  total: int,
  inbox: int,
  today: int,
  active: int,
  doneCount: int,
  activeProjects: int,
  planCount: int,
}

let countTasks = (state: AppState.t): taskCounts => {
  let inbox = ref(0)
  let today = ref(0)
  let active = ref(0)
  let doneCount = ref(0)
  state.tasks->Array.forEach(t => {
    if t.status == Inbox {
      inbox := inbox.contents + 1
    }
    if t.status == Done {
      doneCount := doneCount.contents + 1
    } else if t.status != Cancelled {
      active := active.contents + 1
    }
    switch t.scheduledDate {
    | Some(d)
      if DateOnly.equals(d, state.today) ||
      (!isTerminalStatus(t.status) && DateOnly.isBefore(d, state.today)) =>
      today := today.contents + 1
    | _ => ()
    }
  })
  let activeProjects = state.projects->Array.filter(p => !p.archived)->Array.length
  {
    total: Array.length(state.tasks),
    inbox: inbox.contents,
    today: today.contents,
    active: active.contents,
    doneCount: doneCount.contents,
    activeProjects,
    planCount: Array.length(state.plans),
  }
}

let tasksOnDate = (state: AppState.t, ~date: dateOnly): array<task> => {
  let matched = state.tasks->Array.filter(t =>
    switch t.scheduledDate {
    | Some(d) => DateOnly.equals(d, date)
    | None => false
    }
  )
  matched->Array.sort((a, b) => {
    let aTerm = isTerminalStatus(a.status) ? 1 : 0
    let bTerm = isTerminalStatus(b.status) ? 1 : 0
    if aTerm != bTerm {
      Int.compare(aTerm, bTerm)
    } else {
      let ordCmp = Int.compare(a.sortOrder, b.sortOrder)
      ordCmp != Ordering.equal
        ? ordCmp
        : Int.compare(priorityRank(a.priority), priorityRank(b.priority))
    }
  })
  matched
}

let unscheduledTasks = (state: AppState.t): array<task> =>
  state.tasks
  ->Array.filter(t => Option.isNone(t.scheduledDate) && !isTerminalStatus(t.status))
  ->sortTasksForList

let incomingDependencies = (state: AppState.t, ~taskId: string): array<dependency> =>
  state.dependencies->Array.filter(d => d.successorId == taskId)

let sortedPlans = (state: AppState.t): array<plan> => {
  let copy = Array.copy(state.plans)
  copy->Array.sort((a, b) => Float.compare(b.createdAt, a.createdAt))
  copy
}

let sortedProjects = (state: AppState.t, ~includeArchived: bool=true): array<project> => {
  let filtered = includeArchived
    ? Array.copy(state.projects)
    : state.projects->Array.filter(p => !p.archived)
  filtered->Array.sort((a, b) => {
    if a.archived != b.archived {
      a.archived ? Ordering.greater : Ordering.less
    } else {
      String.compare(String.toLowerCase(a.name), String.toLowerCase(b.name))
    }
  })
  filtered
}

let projectMap = (state: AppState.t): Map.t<string, project> => {
  let map = Map.make()
  state.projects->Array.forEach(p => Map.set(map, p.id, p))
  map
}

let projectTaskCounts = (state: AppState.t, ~projectId: string): (int, int) => {
  let openCount = ref(0)
  let doneCount = ref(0)
  state.tasks->Array.forEach(t => {
    if t.projectId == Some(projectId) {
      if t.status == Done {
        doneCount := doneCount.contents + 1
      } else if t.status != Cancelled {
        openCount := openCount.contents + 1
      }
    }
  })
  (openCount.contents, doneCount.contents)
}

let recentEvents = (state: AppState.t, ~entityId: option<string>=None, ~limit: int=20): array<
  activityEvent,
> => {
  let filtered = switch entityId {
  | None => Array.copy(state.activityEvents)
  | Some(id) => state.activityEvents->Array.filter(e => e.entityId == id)
  }
  filtered->Array.sort((a, b) => Float.compare(b.occurredAt, a.occurredAt))
  filtered->Array.slice(~start=0, ~end=limit)
}

let derivations = (state: AppState.t): Map.t<string, taskDerivation> =>
  Scheduling.deriveAll(state.tasks, ~dependencies=state.dependencies, ~today=state.today)

let taskBaselineDate = (state: AppState.t, task: task): option<dateOnly> =>
  switch (task.planId, task.planStepId) {
  | (Some(pid), Some(sid)) =>
    state.plans
    ->Array.find(p => p.id == pid)
    ->Option.flatMap(plan => Plan.findBaselineDate(plan, sid))
  | _ => None
  }

let taskDeviation = (state: AppState.t, task: task): option<deviationReport> =>
  taskBaselineDate(state, task)->Option.map(planned =>
    Deviation.calculate(
      ~plannedDate=Some(planned),
      ~scheduledDate=task.scheduledDate,
      ~completedAt=task.completedAt,
      ~status=task.status,
      ~today=state.today,
    )
  )

let tasksForPlan = (state: AppState.t, ~planId: string): array<task> => {
  let matched = state.tasks->Array.filter(t => t.planId == Some(planId))
  matched->Array.sort((a, b) => Int.compare(a.sortOrder, b.sortOrder))
  matched
}

let sessionDurationMinutes = (session: workSession): int => {
  let diffMs = session.endedAt -. session.startedAt
  diffMs <= 0.0 ? 0 : Float.toInt(Math.round(diffMs /. 60000.0))
}

let sessionsForTask = (state: AppState.t, ~taskId: string): array<workSession> => {
  let matched = state.workSessions->Array.filter(s => s.taskId == taskId)
  matched->Array.sort((a, b) => Float.compare(b.startedAt, a.startedAt))
  matched
}

let totalMinutesForTask = (state: AppState.t, ~taskId: string): int => {
  let total = ref(0)
  state.workSessions->Array.forEach(s => {
    if s.taskId == taskId {
      total := total.contents + sessionDurationMinutes(s)
    }
  })
  total.contents
}

type planStepDeviationRow = {
  stepId: string,
  stepTitle: string,
  plannedDate: dateOnly,
  task: option<task>,
  report: deviationReport,
  summary: string,
}

type planReviewSummary = {
  plan: plan,
  totalSteps: int,
  doneSteps: int,
  shiftedSteps: int,
  overdueSteps: int,
  rows: array<planStepDeviationRow>,
}

let buildPlanReviewSummary = (state: AppState.t, plan: plan): option<planReviewSummary> =>
  switch plan.baseline {
  | None => None
  | Some(_) =>
    let linkedTasks = tasksForPlan(state, ~planId=plan.id)
    let taskByStepId = Map.make()
    linkedTasks->Array.forEach(t =>
      switch t.planStepId {
      | Some(sid) => Map.set(taskByStepId, sid, t)
      | None => ()
      }
    )

    let doneSteps = ref(0)
    let shiftedSteps = ref(0)
    let overdueSteps = ref(0)
    let rows = []

    let sortedSteps = Array.copy(plan.steps)
    sortedSteps->Array.sort((a, b) => Int.compare(a.sortOrder, b.sortOrder))

    sortedSteps->Array.forEach(step => {
      switch Plan.findBaselineDate(plan, step.id) {
      | None => ()
      | Some(plannedDate) =>
        let optTask = Map.get(taskByStepId, step.id)
        let (scheduledDate, completedAt, status) = switch optTask {
        | Some(t) => (t.scheduledDate, t.completedAt, t.status)
        | None => (None, None, Cancelled)
        }
        let report = Deviation.calculate(
          ~plannedDate=Some(plannedDate),
          ~scheduledDate,
          ~completedAt,
          ~status,
          ~today=state.today,
        )
        switch optTask {
        | Some(t) if t.status == Done => doneSteps := doneSteps.contents + 1
        | _ => ()
        }
        switch report.scheduleShiftDays {
        | Some(d) if d != 0 => shiftedSteps := shiftedSteps.contents + 1
        | _ => ()
        }
        switch report.overdueDays {
        | Some(d) if d > 0 => overdueSteps := overdueSteps.contents + 1
        | _ => ()
        }
        let summary = switch optTask {
        | Some(_) => Deviation.summarize(report)
        | None => "Task removed"
        }
        Array.push(
          rows,
          {
            stepId: step.id,
            stepTitle: step.title,
            plannedDate,
            task: optTask,
            report,
            summary,
          },
        )
      }
    })

    Some({
      plan,
      totalSteps: Array.length(rows),
      doneSteps: doneSteps.contents,
      shiftedSteps: shiftedSteps.contents,
      overdueSteps: overdueSteps.contents,
      rows,
    })
  }

type weeklyReview = {
  weekStart: dateOnly,
  weekEnd: dateOnly,
  completedTasks: array<task>,
  scheduledTasks: array<task>,
  overdueTasks: array<task>,
  blockedTasks: array<task>,
  weekSessions: array<workSession>,
  totalLoggedMinutes: int,
  planSummaries: array<planReviewSummary>,
}

let inDateRange = (d: dateOnly, ~startDate: dateOnly, ~endDate: dateOnly): bool => {
  let v = DateOnly.toEpochDay(d)
  v >= DateOnly.toEpochDay(startDate) && v <= DateOnly.toEpochDay(endDate)
}

let buildWeeklyReview = (state: AppState.t, ~weekStart: dateOnly): weeklyReview => {
  let weekEnd = DateOnly.addDays(weekStart, 6)
  let derivs = derivations(state)

  let completedTasks =
    state.tasks
    ->Array.filter(t =>
      switch t.completedAt {
      | Some(ts) =>
        inDateRange(DateOnly.fromLocalTimestamp(ts), ~startDate=weekStart, ~endDate=weekEnd)
      | None => false
      }
    )
    ->sortTasksForList

  let scheduledTasks =
    state.tasks
    ->Array.filter(t =>
      switch t.scheduledDate {
      | Some(d) => inDateRange(d, ~startDate=weekStart, ~endDate=weekEnd)
      | None => false
      }
    )
    ->sortTasksForList

  let overdueTasks =
    state.tasks
    ->Array.filter(t =>
      switch Map.get(derivs, t.id) {
      | Some(d) => d.isOverdue
      | None => false
      }
    )
    ->sortTasksForList

  let blockedTasks =
    state.tasks
    ->Array.filter(t =>
      switch Map.get(derivs, t.id) {
      | Some(d) => d.isBlocked
      | None => false
      }
    )
    ->sortTasksForList

  let weekSessions = state.workSessions->Array.filter(s =>
    inDateRange(DateOnly.fromLocalTimestamp(s.startedAt), ~startDate=weekStart, ~endDate=weekEnd)
  )
  weekSessions->Array.sort((a, b) => Float.compare(b.startedAt, a.startedAt))

  let totalLoggedMinutes = ref(0)
  weekSessions->Array.forEach(s =>
    totalLoggedMinutes := totalLoggedMinutes.contents + sessionDurationMinutes(s)
  )

  let planSummaries = []
  sortedPlans(state)->Array.forEach(p => {
    switch p.status {
    | Active | Completed =>
      switch buildPlanReviewSummary(state, p) {
      | Some(summary) => Array.push(planSummaries, summary)
      | None => ()
      }
    | Draft | Archived => ()
    }
  })

  {
    weekStart,
    weekEnd,
    completedTasks,
    scheduledTasks,
    overdueTasks,
    blockedTasks,
    weekSessions,
    totalLoggedMinutes: totalLoggedMinutes.contents,
    planSummaries,
  }
}

type eventCategory =
  | AllEvents
  | TaskEvents
  | ProjectEvents
  | PlanEvents
  | DependencyEvents
  | SessionEvents
  | BackupEvents

let eventMatchesCategory = (eventType: activityEventType, cat: eventCategory): bool =>
  switch (cat, eventType) {
  | (AllEvents, _) => true
  | (TaskEvents, TaskCreated | TaskUpdated | TaskStatusChanged | TaskScheduled | TaskDeleted) => true
  | (ProjectEvents, ProjectCreated | ProjectUpdated) => true
  | (PlanEvents, PlanCreated | PlanActivated | PlanUpdated) => true
  | (DependencyEvents, DependencyAdded | DependencyRemoved) => true
  | (SessionEvents, WorkSessionLogged) => true
  | (BackupEvents, BackupImported) => true
  | _ => false
  }

let filterEvents = (
  state: AppState.t,
  ~category: eventCategory=AllEvents,
  ~search: string="",
  ~limit: int=100,
): array<activityEvent> => {
  let q = String.trim(search)->String.toLowerCase
  let filtered = state.activityEvents->Array.filter(evt => {
    let catOk = eventMatchesCategory(evt.eventType, category)
    let searchOk =
      String.length(q) == 0 ||
      String.includes(String.toLowerCase(evt.metadata), q) ||
      String.includes(String.toLowerCase(activityEventTypeToString(evt.eventType)), q)
    catOk && searchOk
  })
  filtered->Array.sort((a, b) => Float.compare(b.occurredAt, a.occurredAt))
  filtered->Array.slice(~start=0, ~end=limit)
}

type calendarAttention =
  | AllItems
  | OverdueOnly
  | BlockedOnly
  | ConflictsOnly

let hasScheduleConflict = (drv: taskDerivation): bool =>
  drv.conflicts->Array.some(c =>
    switch c {
    | BeforeEarliestEligible(_) | CancelledPredecessor(_) => true
    | UnscheduledPredecessor(_) => false
    }
  )

let filterCalendarTasks = (
  tasks: array<task>,
  ~derivationsMap: Map.t<string, taskDerivation>,
  ~projectIdFilter: option<string>=None,
  ~attention: calendarAttention=AllItems,
): array<task> =>
  tasks->Array.filter(t => {
    let projectOk = switch projectIdFilter {
    | None => true
    | Some("__none__") => Option.isNone(t.projectId)
    | Some(pid) => t.projectId == Some(pid)
    }
    let attentionOk = switch attention {
    | AllItems => true
    | OverdueOnly =>
      Map.get(derivationsMap, t.id)->Option.mapOr(false, d => d.isOverdue)
    | BlockedOnly =>
      Map.get(derivationsMap, t.id)->Option.mapOr(false, d => d.isBlocked)
    | ConflictsOnly =>
      Map.get(derivationsMap, t.id)->Option.mapOr(false, hasScheduleConflict)
    }
    projectOk && attentionOk
  })

let allTags = (state: AppState.t): array<string> => {
  let seen = Set.make()
  let out = []
  state.tasks->Array.forEach(t =>
    t.tags->Array.forEach(tag => {
      if !Set.has(seen, tag) {
        Set.add(seen, tag)
        Array.push(out, tag)
      }
    })
  )
  out->Array.sort(String.compare)
  out
}

let checklistProgress = (task: task): option<(int, int)> =>
  if Array.length(task.checklist) == 0 {
    None
  } else {
    let done = task.checklist->Array.filter(item => item.done)->Array.length
    Some((done, Array.length(task.checklist)))
  }

let loggedMinutesMap = (state: AppState.t): Map.t<string, int> => {
  let map = Map.make()
  state.workSessions->Array.forEach(s => {
    let curr = Map.get(map, s.taskId)->Option.getOr(0)
    Map.set(map, s.taskId, curr + sessionDurationMinutes(s))
  })
  map
}


