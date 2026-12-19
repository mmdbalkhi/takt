// Pure Task domain operations.

open Types

type createTaskInput = {
  id: string,
  title: string,
  description: string,
  projectId: option<string>,
  planId: option<string>,
  planStepId: option<string>,
  status: taskStatus,
  priority: priority,
  scheduledDate: option<dateOnly>,
  dueDate: option<dateOnly>,
  estimatedMinutes: option<int>,
  tags: array<string>,
  checklist?: array<checklistItem>,
  recurrence?: recurrenceRule,
  sortOrder: int,
}

type updateTaskInput = {
  title: option<string>,
  description: option<string>,
  projectId: option<option<string>>,
  status: option<taskStatus>,
  priority: option<priority>,
  scheduledDate: option<option<dateOnly>>,
  dueDate: option<option<dateOnly>>,
  estimatedMinutes: option<option<int>>,
  tags: option<array<string>>,
  checklist: option<array<checklistItem>>,
  recurrence: option<recurrenceRule>,
  sortOrder: option<int>,
}

let create = (input: createTaskInput, ~now: timestamp): result<task, domainError> =>
  switch (
    Validation.validateTaskTitle(input.title),
    Validation.validateOptionalDescription(input.description),
    Validation.validateEstimatedMinutes(input.estimatedMinutes),
  ) {
  | (Error(e), _, _) => Error(e)
  | (_, Error(e), _) => Error(e)
  | (_, _, Error(e)) => Error(e)
  | (Ok(title), Ok(description), Ok(estimatedMinutes)) =>
    let completedAt = switch input.status {
    | Done => Some(now)
    | _ => None
    }
    Ok({
      id: input.id,
      title,
      description,
      projectId: input.projectId,
      planId: input.planId,
      planStepId: input.planStepId,
      status: input.status,
      priority: input.priority,
      scheduledDate: input.scheduledDate,
      dueDate: input.dueDate,
      estimatedMinutes,
      tags: Validation.normalizeTags(input.tags),
      checklist: input.checklist->Option.getOr([]),
      recurrence: input.recurrence->Option.getOr(NoRepeat),
      sortOrder: input.sortOrder,
      createdAt: now,
      updatedAt: now,
      completedAt,
    })
  }

let transitionStatus = (task: task, nextStatus: taskStatus, ~now: timestamp): result<
  task,
  domainError,
> =>
  switch Validation.validateTaskTransition(task.status, nextStatus) {
  | Error(e) => Error(e)
  | Ok() =>
    let completedAt = switch nextStatus {
    | Done =>
      switch task.completedAt {
      | Some(ts) => Some(ts)
      | None => Some(now)
      }
    | Inbox | Todo | InProgress | Cancelled => None
    }
    Ok({
      ...task,
      status: nextStatus,
      completedAt,
      updatedAt: now,
    })
  }

let update = (task: task, patch: updateTaskInput, ~now: timestamp): result<task, domainError> => {
  let titleRes = switch patch.title {
  | Some(t) => Validation.validateTaskTitle(t)
  | None => Ok(task.title)
  }
  let descRes = switch patch.description {
  | Some(d) => Validation.validateOptionalDescription(d)
  | None => Ok(task.description)
  }
  let estRes = switch patch.estimatedMinutes {
  | Some(m) => Validation.validateEstimatedMinutes(m)
  | None => Ok(task.estimatedMinutes)
  }
  let statusRes = switch patch.status {
  | Some(nextStatus) => Validation.validateTaskTransition(task.status, nextStatus)->Result.map(_ => nextStatus)
  | None => Ok(task.status)
  }

  switch (titleRes, descRes, estRes, statusRes) {
  | (Error(e), _, _, _) => Error(e)
  | (_, Error(e), _, _) => Error(e)
  | (_, _, Error(e), _) => Error(e)
  | (_, _, _, Error(e)) => Error(e)
  | (Ok(title), Ok(description), Ok(estimatedMinutes), Ok(status)) =>
    let completedAt = switch (task.status, status) {
    | (Done, Done) => task.completedAt
    | (_, Done) => Some(now)
    | (_, Inbox | Todo | InProgress | Cancelled) => None
    }
    Ok({
      ...task,
      title,
      description,
      projectId: switch patch.projectId {
      | Some(pid) => pid
      | None => task.projectId
      },
      status,
      priority: switch patch.priority {
      | Some(p) => p
      | None => task.priority
      },
      scheduledDate: switch patch.scheduledDate {
      | Some(d) => d
      | None => task.scheduledDate
      },
      dueDate: switch patch.dueDate {
      | Some(d) => d
      | None => task.dueDate
      },
      estimatedMinutes,
      tags: switch patch.tags {
      | Some(ts) => Validation.normalizeTags(ts)
      | None => task.tags
      },
      checklist: switch patch.checklist {
      | Some(cl) => cl
      | None => task.checklist
      },
      recurrence: switch patch.recurrence {
      | Some(r) => r
      | None => task.recurrence
      },
      sortOrder: switch patch.sortOrder {
      | Some(so) => so
      | None => task.sortOrder
      },
      completedAt,
      updatedAt: now,
    })
  }
}

let emptyPatch: updateTaskInput = {
  title: None,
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

// Re-indexes tasks sharing the same scheduledDate to compact 0..N-1 sortOrder ordinals.
let normalizeDayOrder = (tasks: array<task>): array<task> => {
  let byDate: Map.t<string, array<task>> = Map.make()
  tasks->Array.forEach(t => {
    let key = switch t.scheduledDate {
    | Some(d) => DateOnly.toString(d)
    | None => "__unscheduled__"
    }
    let bucket = switch Map.get(byDate, key) {
    | Some(arr) => arr
    | None =>
      let arr = []
      Map.set(byDate, key, arr)
      arr
    }
    Array.push(bucket, t)
  })

  let orderById: Map.t<string, int> = Map.make()
  byDate->Map.forEach(bucket => {
    bucket->Array.sort((a, b) => Int.compare(a.sortOrder, b.sortOrder))
    bucket->Array.forEachWithIndex((t, idx) => Map.set(orderById, t.id, idx))
  })

  tasks->Array.map(t =>
    switch Map.get(orderById, t.id) {
    | Some(ord) => {...t, sortOrder: ord}
    | None => t
    }
  )
}

// Advances a calendar date by a recurrence rule (clamping Monthly to end-of-month).
let advanceByRecurrence = (date: dateOnly, rule: recurrenceRule): dateOnly =>
  switch rule {
  | NoRepeat => date
  | Daily => DateOnly.addDays(date, 1)
  | Weekdays =>
    let next = DateOnly.addDays(date, 1)
    let wd = DateOnly.weekdayMondayFirst(next)
    if wd == 5 {
      DateOnly.addDays(next, 2)
    } else if wd == 6 {
      DateOnly.addDays(next, 1)
    } else {
      next
    }
  | Weekly => DateOnly.addDays(date, 7)
  | Biweekly => DateOnly.addDays(date, 14)
  | Monthly =>
    let nextMonth = date.month == 12 ? 1 : date.month + 1
    let nextYear = date.month == 12 ? date.year + 1 : date.year
    let maxDay = DateOnly.daysInMonth(nextYear, nextMonth)
    let clampedDay = date.day > maxDay ? maxDay : date.day
    {year: nextYear, month: nextMonth, day: clampedDay}
  }
