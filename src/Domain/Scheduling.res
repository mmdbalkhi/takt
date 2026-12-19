// Pure scheduling engine: derives eligibility, blocked state, overdue state, and conflicts.
// Never silently moves unrelated tasks.

open Types

// Effective anchor date for a predecessor edge:
// - If completed, use actual local completion calendar date.
// - Otherwise, if scheduled, use scheduledDate.
// - Otherwise None (unscheduled).
let effectiveAnchorDate = (task: task): option<dateOnly> =>
  switch task.completedAt {
  | Some(ts) => Some(DateOnly.fromLocalTimestamp(ts))
  | None => task.scheduledDate
  }

let deriveForTask = (
  task: task,
  ~tasksById: Map.t<string, task>,
  ~incomingDeps: array<dependency>,
  ~today: dateOnly,
): taskDerivation => {
  let terminal = isTerminalStatus(task.status)
  let conflicts = []
  let isBlocked = ref(false)
  let earliest = ref(None)

  incomingDeps->Array.forEach(dep => {
    switch Map.get(tasksById, dep.predecessorId) {
    | None => ()
    | Some(pred) =>
      if !terminal {
        switch pred.status {
        | Done => ()
        | Cancelled =>
          isBlocked := true
          Array.push(conflicts, CancelledPredecessor({predecessorId: pred.id}))
        | Inbox | Todo | InProgress => isBlocked := true
        }
      }

      switch effectiveAnchorDate(pred) {
      | None =>
        if !terminal && pred.status != Cancelled {
          Array.push(conflicts, UnscheduledPredecessor({predecessorId: pred.id}))
        }
      | Some(anchor) =>
        let eligible = DateOnly.addDays(anchor, dep.lagDays)
        earliest := switch earliest.contents {
        | None => Some(eligible)
        | Some(curr) => Some(DateOnly.max(curr, eligible))
        }
      }
    }
  })

  switch (task.scheduledDate, earliest.contents) {
  | (Some(scheduled), Some(earliestEligible)) if DateOnly.isBefore(scheduled, earliestEligible) =>
    Array.push(conflicts, BeforeEarliestEligible({earliestEligible, scheduled}))
  | _ => ()
  }

  let targetDate = switch (task.dueDate, task.scheduledDate) {
  | (Some(due), _) => Some(due)
  | (None, Some(sched)) => Some(sched)
  | (None, None) => None
  }

  let (isOverdue, overdueDays) = if terminal {
    (false, 0)
  } else {
    switch targetDate {
    | Some(d) if DateOnly.isBefore(d, today) => (true, DateOnly.diffDays(today, d))
    | _ => (false, 0)
    }
  }

  {
    taskId: task.id,
    isBlocked: isBlocked.contents,
    isOverdue,
    overdueDays,
    earliestEligibleDate: earliest.contents,
    conflicts,
  }
}

let deriveAll = (
  tasks: array<task>,
  ~dependencies: array<dependency>,
  ~today: dateOnly,
): Map.t<string, taskDerivation> => {
  let tasksById: Map.t<string, task> = Map.make()
  tasks->Array.forEach(t => Map.set(tasksById, t.id, t))

  let incomingBySucc: Map.t<string, array<dependency>> = Map.make()
  dependencies->Array.forEach(dep => {
    let bucket = switch Map.get(incomingBySucc, dep.successorId) {
    | Some(arr) => arr
    | None =>
      let arr = []
      Map.set(incomingBySucc, dep.successorId, arr)
      arr
    }
    Array.push(bucket, dep)
  })

  let out: Map.t<string, taskDerivation> = Map.make()
  tasks->Array.forEach(task => {
    let incoming = Map.get(incomingBySucc, task.id)->Option.getOr([])
    Map.set(out, task.id, deriveForTask(task, ~tasksById, ~incomingDeps=incoming, ~today))
  })
  out
}

// Validates scheduling a task on targetDate without modifying any other task.
let validateScheduleMove = (
  task: task,
  ~targetDate: dateOnly,
  ~tasksById: Map.t<string, task>,
  ~dependencies: array<dependency>,
): result<dateOnly, domainError> => {
  let incoming = dependencies->Array.filter(d => d.successorId == task.id)
  let earliest = ref(None)

  incoming->Array.forEach(dep => {
    switch Map.get(tasksById, dep.predecessorId) {
    | None => ()
    | Some(pred) =>
      switch effectiveAnchorDate(pred) {
      | None => ()
      | Some(anchor) =>
        let eligible = DateOnly.addDays(anchor, dep.lagDays)
        earliest := switch earliest.contents {
        | None => Some(eligible)
        | Some(curr) => Some(DateOnly.max(curr, eligible))
        }
      }
    }
  })

  switch earliest.contents {
  | Some(minDate) if DateOnly.isBefore(targetDate, minDate) =>
    Error(
      ScheduleConflict({
        taskId: task.id,
        message: `Cannot schedule before ${DateOnly.toString(minDate)} due to predecessor dependency lag.`,
      }),
    )
  | _ => Ok(targetDate)
  }
}

type calendarDay = {
  date: dateOnly,
  inCurrentMonth: bool,
}

// Returns the Monday starting the ISO week containing date.
let weekStartForDate = (date: dateOnly): dateOnly => {
  let offset = DateOnly.weekdayMondayFirst(date)
  DateOnly.addDays(date, -offset)
}

// Returns exactly 7 consecutive calendar dates starting at weekStart.
let buildWeekDays = (weekStart: dateOnly): array<dateOnly> => {
  let days = []
  for i in 0 to 6 {
    Array.push(days, DateOnly.addDays(weekStart, i))
  }
  days
}

// Builds a Monday-first calendar matrix (multiple of 7 cells) covering an entire month.
let buildMonthGrid = (~year: int, ~month: int): result<array<calendarDay>, domainError> =>
  DateOnly.make(year, month, 1)->Result.map(firstOfMonth => {
    let lead = DateOnly.weekdayMondayFirst(firstOfMonth)
    let dim = DateOnly.daysInMonth(year, month)
    let totalUsed = lead + dim
    let cellCount = mod(totalUsed, 7) == 0 ? totalUsed : totalUsed + (7 - mod(totalUsed, 7))
    let gridStart = DateOnly.addDays(firstOfMonth, -lead)
    let cells = []
    for i in 0 to cellCount - 1 {
      let d = DateOnly.addDays(gridStart, i)
      Array.push(
        cells,
        {
          date: d,
          inCurrentMonth: d.year == year && d.month == month,
        },
      )
    }
    cells
  })

// Computes topological layer indices for rendering the live task dependency graph.
let computeTaskLayers = (
  tasks: array<task>,
  ~dependencies: array<dependency>,
): result<array<(task, int)>, domainError> => {
  let ids = tasks->Array.map(t => t.id)
  Dependency.validateDependencies(ids, dependencies)->Result.map(order => {
    let taskById = Map.make()
    tasks->Array.forEach(t => Map.set(taskById, t.id, t))
    let incomingBySucc = Map.make()
    dependencies->Array.forEach(dep => {
      let bucket = switch Map.get(incomingBySucc, dep.successorId) {
      | Some(arr) => arr
      | None =>
        let arr = []
        Map.set(incomingBySucc, dep.successorId, arr)
        arr
      }
      Array.push(bucket, dep.predecessorId)
    })

    let layerById = Map.make()
    order->Array.forEach(id => {
      let preds = Map.get(incomingBySucc, id)->Option.getOr([])
      let maxPred = ref(-1)
      preds->Array.forEach(pid => {
        let pl = Map.get(layerById, pid)->Option.getOr(0)
        if pl > maxPred.contents {
          maxPred := pl
        }
      })
      Map.set(layerById, id, maxPred.contents + 1)
    })

    order->Array.filterMap(id =>
      switch (Map.get(taskById, id), Map.get(layerById, id)) {
      | (Some(t), Some(l)) => Some((t, l))
      | _ => None
      }
    )
  })
}

// Computes the critical path (longest dependency chain weighted by estimatedMinutes, or 30m default).
let computeCriticalPath = (
  tasks: array<task>,
  ~dependencies: array<dependency>,
): array<string> => {
  let ids = tasks->Array.map(t => t.id)
  switch Dependency.validateDependencies(ids, dependencies) {
  | Error(_) => []
  | Ok(order) =>
    if Array.length(order) == 0 || Array.length(dependencies) == 0 {
      []
    } else {
      let taskById = Map.make()
      tasks->Array.forEach(t => Map.set(taskById, t.id, t))
      let incoming = Map.make()
      dependencies->Array.forEach(dep => {
        let bucket = switch Map.get(incoming, dep.successorId) {
        | Some(arr) => arr
        | None =>
          let arr = []
          Map.set(incoming, dep.successorId, arr)
          arr
        }
        Array.push(bucket, dep)
      })

      let dist = Map.make()
      let prev = Map.make()
      let bestId = ref("")
      let bestDist = ref(-1)

      order->Array.forEach(id => {
        let weight =
          Map.get(taskById, id)
          ->Option.flatMap(t => t.estimatedMinutes)
          ->Option.getOr(30)
        let weightSafe = weight < 1 ? 1 : weight
        let preds = Map.get(incoming, id)->Option.getOr([])
        let maxIn = ref(0)
        let chosenPred = ref(None)
        preds->Array.forEach(dep => {
          let pd = Map.get(dist, dep.predecessorId)->Option.getOr(0)
          if pd > maxIn.contents {
            maxIn := pd
            chosenPred := Some(dep.predecessorId)
          }
        })
        let total = maxIn.contents + weightSafe
        Map.set(dist, id, total)
        switch chosenPred.contents {
        | Some(pid) => Map.set(prev, id, pid)
        | None => ()
        }
        if Option.isSome(chosenPred.contents) && total > bestDist.contents {
          bestDist := total
          bestId := id
        }
      })

      // Only highlight a chain when it has at least one dependency edge.
      if bestDist.contents < 0 {
        []
      } else {
        let path = []
        let curr = ref(Some(bestId.contents))
        while Option.isSome(curr.contents) {
          switch curr.contents {
          | None => ()
          | Some(id) =>
            Array.push(path, id)
            curr := Map.get(prev, id)
          }
        }
        Array.reverse(path)
        path
      }
    }
  }
}

type cascadeShiftItem = {
  task: task,
  oldDate: dateOnly,
  newDate: dateOnly,
  isRoot: bool,
}

// Purely previews shifting a root task and all its scheduled downstream dependents by shiftDays.
// Never mutates tasks or touches unrelated tasks.
let computeCascadeShift = (
  tasks: array<task>,
  ~dependencies: array<dependency>,
  ~rootTaskId: string,
  ~shiftDays: int,
): array<cascadeShiftItem> =>
  if shiftDays == 0 {
    []
  } else {
    let taskById = Map.make()
    tasks->Array.forEach(t => Map.set(taskById, t.id, t))
    let ids = Array.concat([rootTaskId], Dependency.computeDownstream(rootTaskId, dependencies))
    ids->Array.filterMap(id =>
      switch Map.get(taskById, id) {
      | Some(t) =>
        switch t.scheduledDate {
        | Some(oldDate) if !isTerminalStatus(t.status) || id == rootTaskId =>
          Some({
            task: t,
            oldDate,
            newDate: DateOnly.addDays(oldDate, shiftDays),
            isRoot: id == rootTaskId,
          })
        | _ => None
        }
      | None => None
      }
    )
  }
