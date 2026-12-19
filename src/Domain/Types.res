// Core domain types for Takt.
// DateOnly values ("YYYY-MM-DD") are kept strictly separate from epoch ms timestamps.

type timestamp = float

type dateOnly = {
  year: int,
  month: int,
  day: int,
}

type taskStatus =
  | Inbox
  | Todo
  | InProgress
  | Done
  | Cancelled

type priority =
  | Low
  | Medium
  | High
  | Urgent

type planStatus =
  | Draft
  | Active
  | Completed
  | Archived

type project = {
  id: string,
  name: string,
  description: string,
  color: string,
  archived: bool,
  createdAt: timestamp,
  updatedAt: timestamp,
}

type checklistItem = {
  id: string,
  title: string,
  done: bool,
}

type recurrenceRule =
  | NoRepeat
  | Daily
  | Weekdays
  | Weekly
  | Biweekly
  | Monthly

type calendarSystem =
  | Gregorian
  | Jalali

type timerMode =
  | Stopwatch
  | Countdown

type focusTimerState = {
  taskId: string,
  mode: timerMode,
  targetMinutes: int,
  running: bool,
  startedAtMs: option<timestamp>,
  accumulatedMs: float,
}

type savedFilterView = {
  id: string,
  name: string,
  statusFilter: option<taskStatus>,
  projectIdFilter: option<string>,
  tagFilter: option<string>,
  dateFrom: option<dateOnly>,
  dateTo: option<dateOnly>,
  search: string,
}

type task = {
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
  checklist: array<checklistItem>,
  recurrence: recurrenceRule,
  sortOrder: int,
  createdAt: timestamp,
  updatedAt: timestamp,
  completedAt: option<timestamp>,
}

type planStep = {
  id: string,
  title: string,
  description: string,
  estimatedMinutes: option<int>,
  priority: priority,
  predecessorIds: array<string>,
  dayOffset: int,
  sortOrder: int,
}

type baselineEntry = {
  stepId: string,
  plannedDate: dateOnly,
}

type planBaseline = {
  activatedAt: timestamp,
  startDate: dateOnly,
  entries: array<baselineEntry>,
}

type plan = {
  id: string,
  projectId: option<string>,
  name: string,
  description: string,
  status: planStatus,
  steps: array<planStep>,
  baseline: option<planBaseline>,
  createdAt: timestamp,
  activatedAt: option<timestamp>,
}

type dependency = {
  id: string,
  predecessorId: string,
  successorId: string,
  lagDays: int,
}

type workSession = {
  id: string,
  taskId: string,
  startedAt: timestamp,
  endedAt: timestamp,
  note: option<string>,
}

type activityEventType =
  | TaskCreated
  | TaskUpdated
  | TaskStatusChanged
  | TaskScheduled
  | TaskDeleted
  | ProjectCreated
  | ProjectUpdated
  | PlanCreated
  | PlanActivated
  | PlanUpdated
  | DependencyAdded
  | DependencyRemoved
  | WorkSessionLogged
  | BackupImported

type activityEvent = {
  id: string,
  entityId: string,
  eventType: activityEventType,
  occurredAt: timestamp,
  metadata: string,
}

type scheduleConflictKind =
  | BeforeEarliestEligible({earliestEligible: dateOnly, scheduled: dateOnly})
  | UnscheduledPredecessor({predecessorId: string})
  | CancelledPredecessor({predecessorId: string})

type taskDerivation = {
  taskId: string,
  isBlocked: bool,
  isOverdue: bool,
  overdueDays: int,
  earliestEligibleDate: option<dateOnly>,
  conflicts: array<scheduleConflictKind>,
}

type deviationReport = {
  plannedDate: option<dateOnly>,
  scheduledDate: option<dateOnly>,
  actualCompletedDate: option<dateOnly>,
  scheduleShiftDays: option<int>,
  completionShiftDays: option<int>,
  overdueDays: option<int>,
}

type domainError =
  | EmptyField(string)
  | FieldTooLong({field: string, maxLength: int})
  | InvalidDate(string)
  | NegativeValue({field: string, value: int})
  | InvalidDuration
  | InvalidStatusTransition({from: taskStatus, to: taskStatus})
  | InvalidPlanTransition({from: planStatus, to: planStatus})
  | BaselineImmutable
  | SelfDependency(string)
  | MissingPredecessor(string)
  | DuplicateId(string)
  | DependencyCycle
  | NegativeLagDays(int)
  | EmptyPlanSteps
  | TaskNotFound(string)
  | ProjectNotFound(string)
  | PlanNotFound(string)
  | ScheduleConflict({taskId: string, message: string})

let domainErrorToString = (err: domainError): string =>
  switch err {
  | EmptyField(field) => `${field} cannot be empty.`
  | FieldTooLong({field, maxLength}) => `${field} must be ${Int.toString(maxLength)} characters or fewer.`
  | InvalidDate(raw) => `Invalid calendar date: ${raw}. Expected YYYY-MM-DD.`
  | NegativeValue({field, value}) => `${field} cannot be negative (got ${Int.toString(value)}).`
  | InvalidDuration => "Work session end time must be at or after its start time."
  | InvalidStatusTransition(_) => "That task status transition is not allowed."
  | InvalidPlanTransition(_) => "That plan lifecycle transition is not allowed."
  | BaselineImmutable => "An active plan baseline is immutable and cannot be overwritten."
  | SelfDependency(id) => `Item ${id} cannot depend on itself.`
  | MissingPredecessor(id) => `Predecessor ${id} does not exist.`
  | DuplicateId(id) => `Duplicate identifier: ${id}.`
  | DependencyCycle => "Dependencies contain a cycle and cannot form a valid DAG."
  | NegativeLagDays(days) => `Lag days cannot be negative (got ${Int.toString(days)}).`
  | EmptyPlanSteps => "A plan must contain at least one step before activation."
  | TaskNotFound(id) => `Task ${id} was not found.`
  | ProjectNotFound(id) => `Project ${id} was not found.`
  | PlanNotFound(id) => `Plan ${id} was not found.`
  | ScheduleConflict({message, _}) => message
  }

let taskStatusToString = (status: taskStatus): string =>
  switch status {
  | Inbox => "Inbox"
  | Todo => "Todo"
  | InProgress => "InProgress"
  | Done => "Done"
  | Cancelled => "Cancelled"
  }

let taskStatusLabel = (status: taskStatus): string =>
  switch status {
  | Inbox => "Inbox"
  | Todo => "Todo"
  | InProgress => "In Progress"
  | Done => "Done"
  | Cancelled => "Cancelled"
  }

let taskStatusFromString = (raw: string): result<taskStatus, domainError> =>
  switch raw {
  | "Inbox" => Ok(Inbox)
  | "Todo" => Ok(Todo)
  | "InProgress" => Ok(InProgress)
  | "Done" => Ok(Done)
  | "Cancelled" => Ok(Cancelled)
  | other => Error(EmptyField(`Unknown task status "${other}"`))
  }

let priorityToString = (priority: priority): string =>
  switch priority {
  | Low => "Low"
  | Medium => "Medium"
  | High => "High"
  | Urgent => "Urgent"
  }

let priorityRank = (priority: priority): int =>
  switch priority {
  | Urgent => 0
  | High => 1
  | Medium => 2
  | Low => 3
  }

let priorityFromString = (raw: string): result<priority, domainError> =>
  switch raw {
  | "Low" => Ok(Low)
  | "Medium" => Ok(Medium)
  | "High" => Ok(High)
  | "Urgent" => Ok(Urgent)
  | other => Error(EmptyField(`Unknown priority "${other}"`))
  }

let planStatusToString = (status: planStatus): string =>
  switch status {
  | Draft => "Draft"
  | Active => "Active"
  | Completed => "Completed"
  | Archived => "Archived"
  }

let planStatusFromString = (raw: string): result<planStatus, domainError> =>
  switch raw {
  | "Draft" => Ok(Draft)
  | "Active" => Ok(Active)
  | "Completed" => Ok(Completed)
  | "Archived" => Ok(Archived)
  | other => Error(EmptyField(`Unknown plan status "${other}"`))
  }

let activityEventTypeToString = (eventType: activityEventType): string =>
  switch eventType {
  | TaskCreated => "TaskCreated"
  | TaskUpdated => "TaskUpdated"
  | TaskStatusChanged => "TaskStatusChanged"
  | TaskScheduled => "TaskScheduled"
  | TaskDeleted => "TaskDeleted"
  | ProjectCreated => "ProjectCreated"
  | ProjectUpdated => "ProjectUpdated"
  | PlanCreated => "PlanCreated"
  | PlanActivated => "PlanActivated"
  | PlanUpdated => "PlanUpdated"
  | DependencyAdded => "DependencyAdded"
  | DependencyRemoved => "DependencyRemoved"
  | WorkSessionLogged => "WorkSessionLogged"
  | BackupImported => "BackupImported"
  }

let isTerminalStatus = (status: taskStatus): bool =>
  switch status {
  | Done | Cancelled => true
  | Inbox | Todo | InProgress => false
  }

let recurrenceToString = (rule: recurrenceRule): string =>
  switch rule {
  | NoRepeat => "None"
  | Daily => "Daily"
  | Weekdays => "Weekdays"
  | Weekly => "Weekly"
  | Biweekly => "Biweekly"
  | Monthly => "Monthly"
  }

let recurrenceLabel = (rule: recurrenceRule): string =>
  switch rule {
  | NoRepeat => "Does not repeat"
  | Daily => "Daily"
  | Weekdays => "Weekdays (Mon–Fri)"
  | Weekly => "Weekly"
  | Biweekly => "Biweekly"
  | Monthly => "Monthly"
  }

let recurrenceFromString = (raw: string): recurrenceRule =>
  switch raw {
  | "Daily" => Daily
  | "Weekdays" => Weekdays
  | "Weekly" => Weekly
  | "Biweekly" => Biweekly
  | "Monthly" => Monthly
  | _ => NoRepeat
  }

let calendarSystemToString = (system: calendarSystem): string =>
  switch system {
  | Gregorian => "gregorian"
  | Jalali => "jalali"
  }

let calendarSystemFromString = (raw: string): calendarSystem =>
  switch raw {
  | "jalali" => Jalali
  | _ => Gregorian
  }

let calendarSystemLabel = (system: calendarSystem): string =>
  switch system {
  | Gregorian => "Gregorian"
  | Jalali => "Jalali"
  }

let timerModeToString = (mode: timerMode): string =>
  switch mode {
  | Stopwatch => "Stopwatch"
  | Countdown => "Countdown"
  }

let timerModeFromString = (raw: string): timerMode =>
  switch raw {
  | "Countdown" => Countdown
  | _ => Stopwatch
  }
