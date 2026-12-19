// Pure application command planners returning validated entity updates + activity events.
// No I/O occurs here; Infrastructure.Storage commits returned changes atomically.

open Types

type taskMutation = {
  task: task,
  event: activityEvent,
}

let makeEvent = (
  ~eventId: string,
  ~entityId: string,
  ~eventType: activityEventType,
  ~occurredAt: timestamp,
  ~metadata: string,
): activityEvent => {
  id: eventId,
  entityId,
  eventType,
  occurredAt,
  metadata,
}

let planCreateTask = (
  state: AppState.t,
  ~taskId: string,
  ~eventId: string,
  ~title: string,
  ~description: string="",
  ~projectId: option<string>=None,
  ~status: taskStatus=Inbox,
  ~priority: priority=Medium,
  ~scheduledDate: option<dateOnly>=None,
  ~dueDate: option<dateOnly>=None,
  ~estimatedMinutes: option<int>=None,
  ~tags: array<string>=[],
  ~checklist: array<checklistItem>=[],
  ~recurrence: recurrenceRule=NoRepeat,
  ~now: timestamp,
): result<taskMutation, domainError> => {
  let sortOrder = Array.length(state.tasks)
  Task.create(
    {
      id: taskId,
      title,
      description,
      projectId,
      planId: None,
      planStepId: None,
      status,
      priority,
      scheduledDate,
      dueDate,
      estimatedMinutes,
      tags,
      checklist,
      recurrence,
      sortOrder,
    },
    ~now,
  )->Result.map(task => {
    let event = makeEvent(
      ~eventId,
      ~entityId=task.id,
      ~eventType=TaskCreated,
      ~occurredAt=now,
      ~metadata=`Created "${task.title}"`,
    )
    {task, event}
  })
}

let planUpdateTask = (
  state: AppState.t,
  ~taskId: string,
  ~eventId: string,
  ~patch: Task.updateTaskInput,
  ~now: timestamp,
): result<taskMutation, domainError> =>
  switch state.tasks->Array.find(t => t.id == taskId) {
  | None => Error(TaskNotFound(taskId))
  | Some(existing) =>
    // Validate schedule conflict if moving scheduledDate onto a concrete date.
    let conflictCheck = switch patch.scheduledDate {
    | Some(Some(targetDate)) =>
      let tasksById: Map.t<string, task> = Map.make()
      state.tasks->Array.forEach(t => Map.set(tasksById, t.id, t))
      Scheduling.validateScheduleMove(
        existing,
        ~targetDate,
        ~tasksById,
        ~dependencies=state.dependencies,
      )->Result.map(_ => ())
    | _ => Ok()
    }

    switch conflictCheck {
    | Error(e) => Error(e)
    | Ok() =>
      Task.update(existing, patch, ~now)->Result.map(updated => {
        let (eventType, metadata) = if updated.status != existing.status {
          (
            TaskStatusChanged,
            `Status: ${taskStatusLabel(existing.status)} -> ${taskStatusLabel(updated.status)}`,
          )
        } else if updated.scheduledDate != existing.scheduledDate {
          let prev = existing.scheduledDate->Option.mapOr("unscheduled", DateOnly.toString)
          let next = updated.scheduledDate->Option.mapOr("unscheduled", DateOnly.toString)
          (TaskScheduled, `Scheduled: ${prev} -> ${next}`)
        } else {
          (TaskUpdated, `Updated "${updated.title}"`)
        }
        {
          task: updated,
          event: makeEvent(~eventId, ~entityId=updated.id, ~eventType, ~occurredAt=now, ~metadata),
        }
      })
    }
  }

type taskDeletion = {
  taskId: string,
  removedDependencyIds: array<string>,
  removedWorkSessionIds: array<string>,
  event: activityEvent,
}

type dependencyMutation = {
  dependency: dependency,
  event: activityEvent,
}

type dependencyDeletion = {
  dependencyId: string,
  event: activityEvent,
}

type planMutation = {
  plan: plan,
  event: activityEvent,
}

type planActivation = {
  plan: plan,
  tasks: array<task>,
  dependencies: array<dependency>,
  event: activityEvent,
}

type planDeletion = {
  planId: string,
  event: activityEvent,
}

type workSessionMutation = {
  session: workSession,
  event: activityEvent,
}

type workSessionDeletion = {
  sessionId: string,
  event: activityEvent,
}

let planDeleteTask = (
  state: AppState.t,
  ~taskId: string,
  ~eventId: string,
  ~now: timestamp,
): result<taskDeletion, domainError> =>
  switch state.tasks->Array.find(t => t.id == taskId) {
  | None => Error(TaskNotFound(taskId))
  | Some(existing) =>
    let removedDependencyIds =
      state.dependencies
      ->Array.filter(d => d.predecessorId == taskId || d.successorId == taskId)
      ->Array.map(d => d.id)
    let removedWorkSessionIds =
      state.workSessions
      ->Array.filter(s => s.taskId == taskId)
      ->Array.map(s => s.id)
    Ok({
      taskId: existing.id,
      removedDependencyIds,
      removedWorkSessionIds,
      event: makeEvent(
        ~eventId,
        ~entityId=existing.id,
        ~eventType=TaskDeleted,
        ~occurredAt=now,
        ~metadata=`Deleted "${existing.title}"`,
      ),
    })
  }

let planAddDependency = (
  state: AppState.t,
  ~predecessorId: string,
  ~successorId: string,
  ~lagDays: int,
  ~eventId: string,
  ~now: timestamp,
): result<dependencyMutation, domainError> =>
  switch Dependency.makeDependency(~predecessorId, ~successorId, ~lagDays) {
  | Error(e) => Error(e)
  | Ok(dep) =>
    let taskIds = state.tasks->Array.map(t => t.id)
    let withoutSameEdge = state.dependencies->Array.filter(d => d.id != dep.id)
    switch Dependency.canAddDependency(taskIds, withoutSameEdge, dep) {
    | Error(e) => Error(e)
    | Ok(_) =>
      let predTitle =
        state.tasks
        ->Array.find(t => t.id == predecessorId)
        ->Option.mapOr(predecessorId, t => t.title)
      let succTitle =
        state.tasks
        ->Array.find(t => t.id == successorId)
        ->Option.mapOr(successorId, t => t.title)
      Ok({
        dependency: dep,
        event: makeEvent(
          ~eventId,
          ~entityId=successorId,
          ~eventType=DependencyAdded,
          ~occurredAt=now,
          ~metadata=`"${succTitle}" depends on "${predTitle}" (+${Int.toString(lagDays)}d lag)`,
        ),
      })
    }
  }

let planRemoveDependency = (
  state: AppState.t,
  ~dependencyId: string,
  ~eventId: string,
  ~now: timestamp,
): result<dependencyDeletion, domainError> =>
  switch state.dependencies->Array.find(d => d.id == dependencyId) {
  | None => Error(MissingPredecessor(dependencyId))
  | Some(existing) =>
    Ok({
      dependencyId: existing.id,
      event: makeEvent(
        ~eventId,
        ~entityId=existing.successorId,
        ~eventType=DependencyRemoved,
        ~occurredAt=now,
        ~metadata=`Removed dependency ${existing.predecessorId} -> ${existing.successorId}`,
      ),
    })
  }

let planCreatePlan = (
  ~planId: string,
  ~projectId: option<string>,
  ~name: string,
  ~description: string,
  ~steps: array<planStep>=[],
  ~eventId: string,
  ~now: timestamp,
): result<planMutation, domainError> =>
  Plan.createDraft(~id=planId, ~projectId, ~name, ~description, ~steps, ~now)->Result.map(plan => {
    plan,
    event: makeEvent(
      ~eventId,
      ~entityId=plan.id,
      ~eventType=PlanCreated,
      ~occurredAt=now,
      ~metadata=`Created plan "${plan.name}"`,
    ),
  })

let planUpdateDraftPlan = (
  state: AppState.t,
  ~planId: string,
  ~name: string,
  ~description: string,
  ~projectId: option<string>,
  ~steps: array<planStep>,
  ~eventId: string,
  ~now: timestamp,
): result<planMutation, domainError> =>
  switch state.plans->Array.find(p => p.id == planId) {
  | None => Error(PlanNotFound(planId))
  | Some(existing) =>
    if existing.status != Draft {
      Error(BaselineImmutable)
    } else {
      switch (
        Validation.validatePlanName(name),
        Validation.validateOptionalDescription(description),
      ) {
      | (Error(e), _) | (_, Error(e)) => Error(e)
      | (Ok(cleanName), Ok(cleanDesc)) =>
        let updated: plan = {
          ...existing,
          name: cleanName,
          description: cleanDesc,
          projectId,
          steps,
        }
        Ok({
          plan: updated,
          event: makeEvent(
            ~eventId,
            ~entityId=updated.id,
            ~eventType=PlanUpdated,
            ~occurredAt=now,
            ~metadata=`Updated plan "${updated.name}" (${Int.toString(Array.length(steps))} steps)`,
          ),
        })
      }
    }
  }

let planDeletePlan = (
  state: AppState.t,
  ~planId: string,
  ~eventId: string,
  ~now: timestamp,
): result<planDeletion, domainError> =>
  switch state.plans->Array.find(p => p.id == planId) {
  | None => Error(PlanNotFound(planId))
  | Some(existing) =>
    Ok({
      planId: existing.id,
      event: makeEvent(
        ~eventId,
        ~entityId=existing.id,
        ~eventType=PlanUpdated,
        ~occurredAt=now,
        ~metadata=`Deleted plan "${existing.name}"`,
      ),
    })
  }

type projectMutation = {
  project: project,
  event: activityEvent,
}

type projectDeletion = {
  projectId: string,
  unlinkedTasks: array<task>,
  event: activityEvent,
}

type batchTaskMutation = {
  tasks: array<task>,
  event: activityEvent,
}

let planCreateProject = (
  ~projectId: string,
  ~eventId: string,
  ~name: string,
  ~description: string="",
  ~color: string="#1D4ED8",
  ~now: timestamp,
): result<projectMutation, domainError> =>
  Project.create(~id=projectId, ~name, ~description, ~color, ~now)->Result.map(project => {
    project,
    event: makeEvent(
      ~eventId,
      ~entityId=project.id,
      ~eventType=ProjectCreated,
      ~occurredAt=now,
      ~metadata=`Created project "${project.name}"`,
    ),
  })

let planUpdateProject = (
  state: AppState.t,
  ~projectId: string,
  ~eventId: string,
  ~name: string,
  ~description: string,
  ~color: string,
  ~archived: bool,
  ~now: timestamp,
): result<projectMutation, domainError> =>
  switch state.projects->Array.find(p => p.id == projectId) {
  | None => Error(ProjectNotFound(projectId))
  | Some(existing) =>
    Project.update(existing, ~name, ~description, ~color, ~archived, ~now)->Result.map(updated => {
      let metadata = if updated.archived != existing.archived {
        updated.archived
          ? `Archived project "${updated.name}"`
          : `Unarchived project "${updated.name}"`
      } else {
        `Updated project "${updated.name}"`
      }
      {
        project: updated,
        event: makeEvent(
          ~eventId,
          ~entityId=updated.id,
          ~eventType=ProjectUpdated,
          ~occurredAt=now,
          ~metadata,
        ),
      }
    })
  }

// Deleting a project atomically clears projectId from any linked tasks so no dangling links remain.
let planDeleteProject = (
  state: AppState.t,
  ~projectId: string,
  ~eventId: string,
  ~now: timestamp,
): result<projectDeletion, domainError> =>
  switch state.projects->Array.find(p => p.id == projectId) {
  | None => Error(ProjectNotFound(projectId))
  | Some(existing) =>
    let unlinkedTasks =
      state.tasks
      ->Array.filter(t => t.projectId == Some(projectId))
      ->Array.map(t => {...t, projectId: None, updatedAt: now})
    let count = Array.length(unlinkedTasks)
    let suffix = if count == 0 {
      ""
    } else if count == 1 {
      " (unlinked 1 task)"
    } else {
      ` (unlinked ${Int.toString(count)} tasks)`
    }
    Ok({
      projectId: existing.id,
      unlinkedTasks,
      event: makeEvent(
        ~eventId,
        ~entityId=existing.id,
        ~eventType=ProjectUpdated,
        ~occurredAt=now,
        ~metadata=`Deleted project "${existing.name}"${suffix}`,
      ),
    })
  }

// Swaps a task up (-1) or down (+1) within a provided ordered slice and compacts sortOrder 0..N-1.
let planReorderWithinList = (
  ~orderedTasks: array<task>,
  ~taskId: string,
  ~direction: int,
  ~eventId: string,
  ~now: timestamp,
): result<batchTaskMutation, domainError> => {
  let idx = orderedTasks->Array.findIndex(t => t.id == taskId)
  if idx < 0 {
    Error(TaskNotFound(taskId))
  } else {
    let targetIdx = idx + direction
    if targetIdx < 0 || targetIdx >= Array.length(orderedTasks) {
      Ok({
        tasks: [],
        event: makeEvent(
          ~eventId,
          ~entityId=taskId,
          ~eventType=TaskUpdated,
          ~occurredAt=now,
          ~metadata="Order unchanged",
        ),
      })
    } else {
      let copy = Array.copy(orderedTasks)
      let current = copy->Array.getUnsafe(idx)
      let neighbor = copy->Array.getUnsafe(targetIdx)
      copy->Array.setUnsafe(idx, neighbor)
      copy->Array.setUnsafe(targetIdx, current)
      let updated = copy->Array.mapWithIndex((t, i) => {...t, sortOrder: i, updatedAt: now})
      Ok({
        tasks: updated,
        event: makeEvent(
          ~eventId,
          ~entityId=taskId,
          ~eventType=TaskUpdated,
          ~occurredAt=now,
          ~metadata=`Reordered "${current.title}"`,
        ),
      })
    }
  }
}

// Activates a Draft plan, freezes its immutable baseline snapshot, and instantiates
// linked tasks plus DAG task dependencies atomically.
let planActivatePlan = (
  state: AppState.t,
  ~planId: string,
  ~startDate: dateOnly,
  ~makeTaskId: string => string,
  ~eventId: string,
  ~now: timestamp,
): result<planActivation, domainError> =>
  switch state.plans->Array.find(p => p.id == planId) {
  | None => Error(PlanNotFound(planId))
  | Some(existing) =>
    Plan.activate(existing, ~startDate, ~now)->Result.flatMap(activePlan => {
      let stepIdToTaskId = Map.make()
      let sortedSteps = Array.copy(activePlan.steps)
      sortedSteps->Array.sort((a, b) => Int.compare(a.sortOrder, b.sortOrder))
      sortedSteps->Array.forEach(s => Map.set(stepIdToTaskId, s.id, makeTaskId(s.id)))

      let baseSortOrder = Array.length(state.tasks)
      let tasks = []
      let creationErr = ref(None)

      sortedSteps->Array.forEachWithIndex((step, idx) => {
        if Option.isNone(creationErr.contents) {
          let tid = Map.get(stepIdToTaskId, step.id)->Option.getUnsafe
          let plannedDate = Plan.findBaselineDate(activePlan, step.id)
          switch Task.create(
            {
              id: tid,
              title: step.title,
              description: step.description,
              projectId: activePlan.projectId,
              planId: Some(activePlan.id),
              planStepId: Some(step.id),
              status: Todo,
              priority: step.priority,
              scheduledDate: plannedDate,
              dueDate: None,
              estimatedMinutes: step.estimatedMinutes,
              tags: [],
              sortOrder: baseSortOrder + idx,
            },
            ~now,
          ) {
          | Ok(t) => Array.push(tasks, t)
          | Error(e) => creationErr := Some(e)
          }
        }
      })

      switch creationErr.contents {
      | Some(e) => Error(e)
      | None =>
        let dependencies = []
        let depErr = ref(None)
        sortedSteps->Array.forEach(step => {
          let succTaskId = Map.get(stepIdToTaskId, step.id)->Option.getUnsafe
          step.predecessorIds->Array.forEach(predStepId => {
            if Option.isNone(depErr.contents) {
              switch Map.get(stepIdToTaskId, predStepId) {
              | None => depErr := Some(MissingPredecessor(predStepId))
              | Some(predTaskId) =>
                switch Dependency.makeDependency(
                  ~predecessorId=predTaskId,
                  ~successorId=succTaskId,
                  ~lagDays=step.dayOffset,
                ) {
                | Ok(dep) => Array.push(dependencies, dep)
                | Error(e) => depErr := Some(e)
                }
              }
            }
          })
        })

        switch depErr.contents {
        | Some(e) => Error(e)
        | None =>
          Ok({
            plan: activePlan,
            tasks,
            dependencies,
            event: makeEvent(
              ~eventId,
              ~entityId=activePlan.id,
              ~eventType=PlanActivated,
              ~occurredAt=now,
              ~metadata=`Activated "${activePlan.name}" (${Int.toString(Array.length(tasks))} tasks, baseline start ${DateOnly.toString(startDate)})`,
            ),
          })
        }
      }
    })
  }

let planTransitionStatus = (
  state: AppState.t,
  ~planId: string,
  ~nextStatus: planStatus,
  ~eventId: string,
  ~now: timestamp,
): result<planMutation, domainError> =>
  switch state.plans->Array.find(p => p.id == planId) {
  | None => Error(PlanNotFound(planId))
  | Some(existing) =>
    Plan.transitionStatus(existing, nextStatus)->Result.map(updated => {
      plan: updated,
      event: makeEvent(
        ~eventId,
        ~entityId=updated.id,
        ~eventType=PlanUpdated,
        ~occurredAt=now,
        ~metadata=`Plan "${updated.name}": ${planStatusToString(existing.status)} -> ${planStatusToString(updated.status)}`,
      ),
    })
  }

let planLogWorkSession = (
  state: AppState.t,
  ~sessionId: string,
  ~taskId: string,
  ~startedAt: timestamp,
  ~endedAt: timestamp,
  ~note: string="",
  ~eventId: string,
  ~now: timestamp,
): result<workSessionMutation, domainError> =>
  switch state.tasks->Array.find(t => t.id == taskId) {
  | None => Error(TaskNotFound(taskId))
  | Some(task) =>
    switch (
      Validation.validateWorkSession(startedAt, endedAt),
      Validation.validateOptionalDescription(note),
    ) {
    | (Error(e), _) | (_, Error(e)) => Error(e)
    | (Ok(), Ok(cleanNote)) =>
      let optNote = String.length(cleanNote) == 0 ? None : Some(cleanNote)
      let minutes = Float.toInt(Math.round((endedAt -. startedAt) /. 60000.0))
      let session: workSession = {
        id: sessionId,
        taskId,
        startedAt,
        endedAt,
        note: optNote,
      }
      Ok({
        session,
        event: makeEvent(
          ~eventId,
          ~entityId=taskId,
          ~eventType=WorkSessionLogged,
          ~occurredAt=now,
          ~metadata=`Logged ${Int.toString(minutes)}m on "${task.title}"`,
        ),
      })
    }
  }

let planDeleteWorkSession = (
  state: AppState.t,
  ~sessionId: string,
  ~eventId: string,
  ~now: timestamp,
): result<workSessionDeletion, domainError> =>
  switch state.workSessions->Array.find(s => s.id == sessionId) {
  | None => Error(TaskNotFound(sessionId))
  | Some(existing) =>
    Ok({
      sessionId: existing.id,
      event: makeEvent(
        ~eventId,
        ~entityId=existing.taskId,
        ~eventType=TaskUpdated,
        ~occurredAt=now,
        ~metadata="Removed work session",
      ),
    })
  }

// Clones any plan (Draft, Active, Completed, or Archived) into a new reusable Draft
// with fresh step IDs, remapped predecessor references, and no locked baseline.
let planClonePlanAsDraft = (
  state: AppState.t,
  ~sourcePlanId: string,
  ~newPlanId: string,
  ~makeStepId: string => string,
  ~eventId: string,
  ~now: timestamp,
): result<planMutation, domainError> =>
  switch state.plans->Array.find(p => p.id == sourcePlanId) {
  | None => Error(PlanNotFound(sourcePlanId))
  | Some(source) =>
    let stepIdMap = Map.make()
    source.steps->Array.forEach(s => Map.set(stepIdMap, s.id, makeStepId(s.id)))
    let clonedSteps = source.steps->Array.map(s => {
      ...s,
      id: Map.get(stepIdMap, s.id)->Option.getUnsafe,
      predecessorIds: s.predecessorIds->Array.filterMap(pid => Map.get(stepIdMap, pid)),
    })
    let cloneName = `${source.name} (Copy)`
    Plan.createDraft(
      ~id=newPlanId,
      ~projectId=source.projectId,
      ~name=cloneName,
      ~description=source.description,
      ~steps=clonedSteps,
      ~now,
    )->Result.map(cloned => {
      plan: cloned,
      event: makeEvent(
        ~eventId,
        ~entityId=cloned.id,
        ~eventType=PlanCreated,
        ~occurredAt=now,
        ~metadata=`Cloned plan "${source.name}" as Draft "${cloned.name}"`,
      ),
    })
  }

// Moves a task directly to targetIndex within an ordered slice (used by drag-and-drop reorder)
// and compacts sortOrder 0..N-1.
let planMoveTaskToIndex = (
  ~orderedTasks: array<task>,
  ~taskId: string,
  ~targetIndex: int,
  ~eventId: string,
  ~now: timestamp,
): result<batchTaskMutation, domainError> => {
  let fromIdx = orderedTasks->Array.findIndex(t => t.id == taskId)
  if fromIdx < 0 {
    Error(TaskNotFound(taskId))
  } else {
    let clampedTarget = if targetIndex < 0 {
      0
    } else if targetIndex >= Array.length(orderedTasks) {
      Array.length(orderedTasks) - 1
    } else {
      targetIndex
    }
    if clampedTarget == fromIdx {
      Ok({
        tasks: [],
        event: makeEvent(
          ~eventId,
          ~entityId=taskId,
          ~eventType=TaskUpdated,
          ~occurredAt=now,
          ~metadata="Order unchanged",
        ),
      })
    } else {
      let moved = orderedTasks->Array.getUnsafe(fromIdx)
      let without = orderedTasks->Array.filter(t => t.id != taskId)
      let before = without->Array.slice(~start=0, ~end=clampedTarget)
      let after = without->Array.slice(~start=clampedTarget, ~end=Array.length(without))
      let reordered = Array.concat(Array.concat(before, [moved]), after)
      let updated = reordered->Array.mapWithIndex((t, i) => {...t, sortOrder: i, updatedAt: now})
      Ok({
        tasks: updated,
        event: makeEvent(
          ~eventId,
          ~entityId=taskId,
          ~eventType=TaskUpdated,
          ~occurredAt=now,
          ~metadata=`Moved "${moved.title}" to position ${Int.toString(clampedTarget + 1)}`,
        ),
      })
    }
  }
}

// Atomically shifts a root task and all its scheduled downstream dependents by shiftDays.
let planCascadeShiftTasks = (
  state: AppState.t,
  ~rootTaskId: string,
  ~shiftDays: int,
  ~eventId: string,
  ~now: timestamp,
): result<batchTaskMutation, domainError> =>
  switch state.tasks->Array.find(t => t.id == rootTaskId) {
  | None => Error(TaskNotFound(rootTaskId))
  | Some(rootTask) =>
    let items = Scheduling.computeCascadeShift(
      state.tasks,
      ~dependencies=state.dependencies,
      ~rootTaskId,
      ~shiftDays,
    )
    if Array.length(items) == 0 {
      Ok({
        tasks: [],
        event: makeEvent(
          ~eventId,
          ~entityId=rootTaskId,
          ~eventType=TaskScheduled,
          ~occurredAt=now,
          ~metadata="No scheduled tasks shifted",
        ),
      })
    } else {
      let updatedTasks = items->Array.map(item => {
        ...item.task,
        scheduledDate: Some(item.newDate),
        updatedAt: now,
      })
      let sign = shiftDays > 0 ? `+${Int.toString(shiftDays)}` : Int.toString(shiftDays)
      Ok({
        tasks: updatedTasks,
        event: makeEvent(
          ~eventId,
          ~entityId=rootTaskId,
          ~eventType=TaskScheduled,
          ~occurredAt=now,
          ~metadata=`Cascade shifted "${rootTask.title}" and ${Int.toString(Array.length(updatedTasks) - 1)} downstream task(s) by ${sign}d`,
        ),
      })
    }
  }

// When a recurring task is marked Done, spawns its next occurrence with reset checklist items.
let planSpawnRecurringTask = (
  state: AppState.t,
  ~completedTask: task,
  ~newTaskId: string,
  ~eventId: string,
  ~now: timestamp,
): option<taskMutation> =>
  switch completedTask.recurrence {
  | NoRepeat => None
  | rule =>
    let baseDate = completedTask.scheduledDate->Option.getOr(state.today)
    let nextSched = Task.advanceByRecurrence(baseDate, rule)
    let nextDue = completedTask.dueDate->Option.map(d => Task.advanceByRecurrence(d, rule))
    let resetChecklist = completedTask.checklist->Array.mapWithIndex((item, i) => {
      id: `${newTaskId}-cl-${Int.toString(i)}`,
      title: item.title,
      done: false,
    })
    switch Task.create(
      {
        id: newTaskId,
        title: completedTask.title,
        description: completedTask.description,
        projectId: completedTask.projectId,
        planId: None,
        planStepId: None,
        status: Todo,
        priority: completedTask.priority,
        scheduledDate: Some(nextSched),
        dueDate: nextDue,
        estimatedMinutes: completedTask.estimatedMinutes,
        tags: completedTask.tags,
        checklist: resetChecklist,
        recurrence: rule,
        sortOrder: Array.length(state.tasks),
      },
      ~now,
    ) {
    | Error(_) => None
    | Ok(nextTask) =>
      Some({
        task: nextTask,
        event: makeEvent(
          ~eventId,
          ~entityId=nextTask.id,
          ~eventType=TaskCreated,
          ~occurredAt=now,
          ~metadata=`Scheduled next ${recurrenceLabel(rule)->String.toLowerCase} occurrence of "${nextTask.title}" for ${DateOnly.toString(nextSched)}`,
        ),
      })
    }
  }


