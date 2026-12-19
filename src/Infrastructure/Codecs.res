// Strict JSON encoders and decoders for persisted IndexedDB records and backups.

open Types

let getString = (obj: dict<JSON.t>, key: string): result<string, string> =>
  switch Dict.get(obj, key) {
  | Some(v) =>
    switch JSON.Decode.string(v) {
    | Some(s) => Ok(s)
    | None => Error(`Field "${key}" must be a string.`)
    }
  | None => Error(`Missing required field "${key}".`)
  }

let getOptString = (obj: dict<JSON.t>, key: string): result<option<string>, string> =>
  switch Dict.get(obj, key) {
  | None => Ok(None)
  | Some(v) =>
    switch JSON.Decode.null(v) {
    | Some(_) => Ok(None)
    | None =>
      switch JSON.Decode.string(v) {
      | Some(s) => Ok(Some(s))
      | None => Error(`Field "${key}" must be a string or null.`)
      }
    }
  }

let getFloat = (obj: dict<JSON.t>, key: string): result<float, string> =>
  switch Dict.get(obj, key) {
  | Some(v) =>
    switch JSON.Decode.float(v) {
    | Some(n) => Ok(n)
    | None => Error(`Field "${key}" must be a number.`)
    }
  | None => Error(`Missing required field "${key}".`)
  }

let getOptFloat = (obj: dict<JSON.t>, key: string): result<option<float>, string> =>
  switch Dict.get(obj, key) {
  | None => Ok(None)
  | Some(v) =>
    switch JSON.Decode.null(v) {
    | Some(_) => Ok(None)
    | None =>
      switch JSON.Decode.float(v) {
      | Some(n) => Ok(Some(n))
      | None => Error(`Field "${key}" must be a number or null.`)
      }
    }
  }

let getInt = (obj: dict<JSON.t>, key: string): result<int, string> =>
  getFloat(obj, key)->Result.map(Float.toInt)

let getOptInt = (obj: dict<JSON.t>, key: string): result<option<int>, string> =>
  getOptFloat(obj, key)->Result.map(opt => opt->Option.map(Float.toInt))

let getOptDate = (obj: dict<JSON.t>, key: string): result<option<dateOnly>, string> =>
  switch getOptString(obj, key) {
  | Error(e) => Error(e)
  | Ok(None) => Ok(None)
  | Ok(Some(raw)) => DateOnly.fromString(raw)->Result.map(d => Some(d))->Result.mapError(domainErrorToString)
  }

let getStringArray = (obj: dict<JSON.t>, key: string): result<array<string>, string> =>
  switch Dict.get(obj, key) {
  | None => Ok([])
  | Some(v) =>
    switch JSON.Decode.array(v) {
    | None => Error(`Field "${key}" must be an array.`)
    | Some(items) =>
      let out = []
      let err = ref(None)
      items->Array.forEach(item => {
        if Option.isNone(err.contents) {
          switch JSON.Decode.string(item) {
          | Some(s) => Array.push(out, s)
          | None => err := Some(`Field "${key}" must contain only strings.`)
          }
        }
      })
      switch err.contents {
      | Some(e) => Error(e)
      | None => Ok(out)
      }
    }
  }

let optStrToJson = (opt: option<string>): JSON.t =>
  switch opt {
  | Some(s) => JSON.Encode.string(s)
  | None => JSON.Encode.null
  }

let optIntToJson = (opt: option<int>): JSON.t =>
  switch opt {
  | Some(n) => JSON.Encode.float(Int.toFloat(n))
  | None => JSON.Encode.null
  }

let optFloatToJson = (opt: option<float>): JSON.t =>
  switch opt {
  | Some(n) => JSON.Encode.float(n)
  | None => JSON.Encode.null
  }

let optDateToJson = (opt: option<dateOnly>): JSON.t =>
  switch opt {
  | Some(d) => JSON.Encode.string(DateOnly.toString(d))
  | None => JSON.Encode.null
  }

let encodeChecklistItem = (item: checklistItem): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("id", JSON.Encode.string(item.id)),
      ("title", JSON.Encode.string(item.title)),
      ("done", JSON.Encode.bool(item.done)),
    ]),
  )

let encodeTask = (task: task): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("id", JSON.Encode.string(task.id)),
      ("title", JSON.Encode.string(task.title)),
      ("description", JSON.Encode.string(task.description)),
      ("projectId", optStrToJson(task.projectId)),
      ("planId", optStrToJson(task.planId)),
      ("planStepId", optStrToJson(task.planStepId)),
      ("status", JSON.Encode.string(taskStatusToString(task.status))),
      ("priority", JSON.Encode.string(priorityToString(task.priority))),
      ("scheduledDate", optDateToJson(task.scheduledDate)),
      ("dueDate", optDateToJson(task.dueDate)),
      ("estimatedMinutes", optIntToJson(task.estimatedMinutes)),
      ("tags", JSON.Encode.array(task.tags->Array.map(JSON.Encode.string))),
      ("checklist", JSON.Encode.array(task.checklist->Array.map(encodeChecklistItem))),
      ("recurrence", JSON.Encode.string(recurrenceToString(task.recurrence))),
      ("sortOrder", JSON.Encode.float(Int.toFloat(task.sortOrder))),
      ("createdAt", JSON.Encode.float(task.createdAt)),
      ("updatedAt", JSON.Encode.float(task.updatedAt)),
      ("completedAt", optFloatToJson(task.completedAt)),
    ]),
  )

let decodeTask = (json: JSON.t): result<task, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Task record must be an object.")
  | Some(obj) =>
    switch (
      getString(obj, "id"),
      getString(obj, "title"),
      getOptString(obj, "description"),
      getOptString(obj, "projectId"),
      getOptString(obj, "planId"),
      getOptString(obj, "planStepId"),
      getString(obj, "status")->Result.flatMap(s =>
        taskStatusFromString(s)->Result.mapError(domainErrorToString)
      ),
      getString(obj, "priority")->Result.flatMap(p =>
        priorityFromString(p)->Result.mapError(domainErrorToString)
      ),
    ) {
    | (
        Ok(id),
        Ok(title),
        Ok(descOpt),
        Ok(projectId),
        Ok(planId),
        Ok(planStepId),
        Ok(status),
        Ok(priority),
      ) =>
      switch (
        getOptDate(obj, "scheduledDate"),
        getOptDate(obj, "dueDate"),
        getOptInt(obj, "estimatedMinutes"),
        getStringArray(obj, "tags"),
        getInt(obj, "sortOrder"),
        getFloat(obj, "createdAt"),
        getFloat(obj, "updatedAt"),
        getOptFloat(obj, "completedAt"),
      ) {
      | (
          Ok(scheduledDate),
          Ok(dueDate),
          Ok(estimatedMinutes),
          Ok(tags),
          Ok(sortOrder),
          Ok(createdAt),
          Ok(updatedAt),
          Ok(completedAt),
        ) =>
        let checklist = switch Dict.get(obj, "checklist") {
        | Some(cj) =>
          switch JSON.Decode.array(cj) {
          | None => []
          | Some(items) =>
            items->Array.filterMap(item =>
              switch JSON.Decode.object(item) {
              | None => None
              | Some(io) =>
                switch (
                  Dict.get(io, "id")->Option.flatMap(JSON.Decode.string),
                  Dict.get(io, "title")->Option.flatMap(JSON.Decode.string),
                  Dict.get(io, "done")->Option.flatMap(JSON.Decode.bool),
                ) {
                | (Some(cid), Some(ctitle), Some(cdone)) => Some({id: cid, title: ctitle, done: cdone})
                | _ => None
                }
              }
            )
          }
        | None => []
        }
        let recurrence =
          getOptString(obj, "recurrence")
          ->Result.getOr(None)
          ->Option.mapOr(NoRepeat, recurrenceFromString)
        Ok({
          id,
          title,
          description: descOpt->Option.getOr(""),
          projectId,
          planId,
          planStepId,
          status,
          priority,
          scheduledDate,
          dueDate,
          estimatedMinutes,
          tags,
          checklist,
          recurrence,
          sortOrder,
          createdAt,
          updatedAt,
          completedAt,
        })
      | (Error(e), _, _, _, _, _, _, _)
      | (_, Error(e), _, _, _, _, _, _)
      | (_, _, Error(e), _, _, _, _, _)
      | (_, _, _, Error(e), _, _, _, _)
      | (_, _, _, _, Error(e), _, _, _)
      | (_, _, _, _, _, Error(e), _, _)
      | (_, _, _, _, _, _, Error(e), _)
      | (_, _, _, _, _, _, _, Error(e)) =>
        Error(e)
      }
    | (Error(e), _, _, _, _, _, _, _)
    | (_, Error(e), _, _, _, _, _, _)
    | (_, _, Error(e), _, _, _, _, _)
    | (_, _, _, Error(e), _, _, _, _)
    | (_, _, _, _, Error(e), _, _, _)
    | (_, _, _, _, _, Error(e), _, _)
    | (_, _, _, _, _, _, Error(e), _)
    | (_, _, _, _, _, _, _, Error(e)) =>
      Error(e)
    }
  }

let encodeActivityEvent = (event: activityEvent): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("id", JSON.Encode.string(event.id)),
      ("entityId", JSON.Encode.string(event.entityId)),
      ("eventType", JSON.Encode.string(activityEventTypeToString(event.eventType))),
      ("occurredAt", JSON.Encode.float(event.occurredAt)),
      ("metadata", JSON.Encode.string(event.metadata)),
    ]),
  )

let activityEventTypeFromString = (raw: string): activityEventType =>
  switch raw {
  | "TaskCreated" => TaskCreated
  | "TaskUpdated" => TaskUpdated
  | "TaskStatusChanged" => TaskStatusChanged
  | "TaskScheduled" => TaskScheduled
  | "TaskDeleted" => TaskDeleted
  | "ProjectCreated" => ProjectCreated
  | "ProjectUpdated" => ProjectUpdated
  | "PlanCreated" => PlanCreated
  | "PlanActivated" => PlanActivated
  | "PlanUpdated" => PlanUpdated
  | "DependencyAdded" => DependencyAdded
  | "DependencyRemoved" => DependencyRemoved
  | "WorkSessionLogged" => WorkSessionLogged
  | _ => BackupImported
  }

let decodeActivityEvent = (json: JSON.t): result<activityEvent, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("ActivityEvent record must be an object.")
  | Some(obj) =>
    switch (
      getString(obj, "id"),
      getString(obj, "entityId"),
      getString(obj, "eventType"),
      getFloat(obj, "occurredAt"),
      getOptString(obj, "metadata"),
    ) {
    | (Ok(id), Ok(entityId), Ok(eventTypeStr), Ok(occurredAt), Ok(metaOpt)) =>
      Ok({
        id,
        entityId,
        eventType: activityEventTypeFromString(eventTypeStr),
        occurredAt,
        metadata: metaOpt->Option.getOr(""),
      })
    | (Error(e), _, _, _, _)
    | (_, Error(e), _, _, _)
    | (_, _, Error(e), _, _)
    | (_, _, _, Error(e), _)
    | (_, _, _, _, Error(e)) =>
      Error(e)
    }
  }

let encodeMetadataRecord = (~key: string, ~value: JSON.t): JSON.t =>
  JSON.Encode.object(Dict.fromArray([("key", JSON.Encode.string(key)), ("value", value)]))

let getBool = (obj: dict<JSON.t>, key: string): result<bool, string> =>
  switch Dict.get(obj, key) {
  | Some(v) =>
    switch JSON.Decode.bool(v) {
    | Some(b) => Ok(b)
    | None => Error(`Field "${key}" must be a boolean.`)
    }
  | None => Error(`Missing required field "${key}".`)
  }

let encodeProject = (project: project): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("id", JSON.Encode.string(project.id)),
      ("name", JSON.Encode.string(project.name)),
      ("description", JSON.Encode.string(project.description)),
      ("color", JSON.Encode.string(project.color)),
      ("archived", JSON.Encode.bool(project.archived)),
      ("createdAt", JSON.Encode.float(project.createdAt)),
      ("updatedAt", JSON.Encode.float(project.updatedAt)),
    ]),
  )

let decodeProject = (json: JSON.t): result<project, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Project record must be an object.")
  | Some(obj) =>
    switch (
      getString(obj, "id"),
      getString(obj, "name"),
      getOptString(obj, "description"),
      getOptString(obj, "color"),
      getBool(obj, "archived"),
      getFloat(obj, "createdAt"),
      getFloat(obj, "updatedAt"),
    ) {
    | (
        Ok(id),
        Ok(name),
        Ok(descOpt),
        Ok(colorOpt),
        Ok(archived),
        Ok(createdAt),
        Ok(updatedAt),
      ) =>
      Ok({
        id,
        name,
        description: descOpt->Option.getOr(""),
        color: Validation.validateHexColor(colorOpt->Option.getOr("#1D4ED8")),
        archived,
        createdAt,
        updatedAt,
      })
    | (Error(e), _, _, _, _, _, _)
    | (_, Error(e), _, _, _, _, _)
    | (_, _, Error(e), _, _, _, _)
    | (_, _, _, Error(e), _, _, _)
    | (_, _, _, _, Error(e), _, _)
    | (_, _, _, _, _, Error(e), _)
    | (_, _, _, _, _, _, Error(e)) =>
      Error(e)
    }
  }

let encodeDependency = (dep: dependency): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("id", JSON.Encode.string(dep.id)),
      ("predecessorId", JSON.Encode.string(dep.predecessorId)),
      ("successorId", JSON.Encode.string(dep.successorId)),
      ("lagDays", JSON.Encode.float(Int.toFloat(dep.lagDays))),
    ]),
  )

let decodeDependency = (json: JSON.t): result<dependency, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Dependency record must be an object.")
  | Some(obj) =>
    switch (
      getString(obj, "id"),
      getString(obj, "predecessorId"),
      getString(obj, "successorId"),
      getInt(obj, "lagDays"),
    ) {
    | (Ok(id), Ok(predecessorId), Ok(successorId), Ok(lagDays)) =>
      if predecessorId == successorId {
        Error(`Self-dependency detected on "${predecessorId}".`)
      } else if lagDays < 0 {
        Error(`Dependency lagDays cannot be negative (got ${Int.toString(lagDays)}).`)
      } else {
        Ok({id, predecessorId, successorId, lagDays})
      }
    | (Error(e), _, _, _) | (_, Error(e), _, _) | (_, _, Error(e), _) | (_, _, _, Error(e)) =>
      Error(e)
    }
  }

let encodePlanStep = (step: planStep): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("id", JSON.Encode.string(step.id)),
      ("title", JSON.Encode.string(step.title)),
      ("description", JSON.Encode.string(step.description)),
      ("estimatedMinutes", optIntToJson(step.estimatedMinutes)),
      ("priority", JSON.Encode.string(priorityToString(step.priority))),
      ("predecessorIds", JSON.Encode.array(step.predecessorIds->Array.map(JSON.Encode.string))),
      ("dayOffset", JSON.Encode.float(Int.toFloat(step.dayOffset))),
      ("sortOrder", JSON.Encode.float(Int.toFloat(step.sortOrder))),
    ]),
  )

let decodePlanStep = (json: JSON.t): result<planStep, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("PlanStep record must be an object.")
  | Some(obj) =>
    switch (
      getString(obj, "id"),
      getString(obj, "title"),
      getOptString(obj, "description"),
      getOptInt(obj, "estimatedMinutes"),
      getString(obj, "priority")->Result.flatMap(p =>
        priorityFromString(p)->Result.mapError(domainErrorToString)
      ),
      getStringArray(obj, "predecessorIds"),
      getInt(obj, "dayOffset"),
      getInt(obj, "sortOrder"),
    ) {
    | (
        Ok(id),
        Ok(title),
        Ok(descOpt),
        Ok(estimatedMinutes),
        Ok(priority),
        Ok(predecessorIds),
        Ok(dayOffset),
        Ok(sortOrder),
      ) =>
      Ok({
        id,
        title,
        description: descOpt->Option.getOr(""),
        estimatedMinutes,
        priority,
        predecessorIds,
        dayOffset,
        sortOrder,
      })
    | (Error(e), _, _, _, _, _, _, _)
    | (_, Error(e), _, _, _, _, _, _)
    | (_, _, Error(e), _, _, _, _, _)
    | (_, _, _, Error(e), _, _, _, _)
    | (_, _, _, _, Error(e), _, _, _)
    | (_, _, _, _, _, Error(e), _, _)
    | (_, _, _, _, _, _, Error(e), _)
    | (_, _, _, _, _, _, _, Error(e)) =>
      Error(e)
    }
  }

let encodeBaselineEntry = (entry: baselineEntry): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("stepId", JSON.Encode.string(entry.stepId)),
      ("plannedDate", JSON.Encode.string(DateOnly.toString(entry.plannedDate))),
    ]),
  )

let decodeBaselineEntry = (json: JSON.t): result<baselineEntry, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("BaselineEntry must be an object.")
  | Some(obj) =>
    switch (
      getString(obj, "stepId"),
      getString(obj, "plannedDate")->Result.flatMap(s =>
        DateOnly.fromString(s)->Result.mapError(domainErrorToString)
      ),
    ) {
    | (Ok(stepId), Ok(plannedDate)) => Ok({stepId, plannedDate})
    | (Error(e), _) | (_, Error(e)) => Error(e)
    }
  }

let decodeArrayWith = (
  json: JSON.t,
  decoder: JSON.t => result<'a, string>,
  label: string,
): result<array<'a>, string> =>
  switch JSON.Decode.array(json) {
  | None => Error(`Field "${label}" must be an array.`)
  | Some(items) =>
    let out = []
    let err = ref(None)
    items->Array.forEachWithIndex((item, idx) => {
      if Option.isNone(err.contents) {
        switch decoder(item) {
        | Ok(v) => Array.push(out, v)
        | Error(msg) => err := Some(`Invalid ${label}[${Int.toString(idx)}]: ${msg}`)
        }
      }
    })
    switch err.contents {
    | Some(e) => Error(e)
    | None => Ok(out)
    }
  }

let encodeBaseline = (bl: planBaseline): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("activatedAt", JSON.Encode.float(bl.activatedAt)),
      ("startDate", JSON.Encode.string(DateOnly.toString(bl.startDate))),
      ("entries", JSON.Encode.array(bl.entries->Array.map(encodeBaselineEntry))),
    ]),
  )

let decodeBaseline = (json: JSON.t): result<planBaseline, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("PlanBaseline must be an object.")
  | Some(obj) =>
    switch (
      getFloat(obj, "activatedAt"),
      getString(obj, "startDate")->Result.flatMap(s =>
        DateOnly.fromString(s)->Result.mapError(domainErrorToString)
      ),
      Dict.get(obj, "entries"),
    ) {
    | (Ok(activatedAt), Ok(startDate), Some(entriesJson)) =>
      decodeArrayWith(entriesJson, decodeBaselineEntry, "entries")->Result.map(entries => {
        activatedAt,
        startDate,
        entries,
      })
    | (_, _, None) => Error("PlanBaseline missing entries array.")
    | (Error(e), _, _) | (_, Error(e), _) => Error(e)
    }
  }

let encodePlan = (plan: plan): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("id", JSON.Encode.string(plan.id)),
      ("projectId", optStrToJson(plan.projectId)),
      ("name", JSON.Encode.string(plan.name)),
      ("description", JSON.Encode.string(plan.description)),
      ("status", JSON.Encode.string(planStatusToString(plan.status))),
      ("steps", JSON.Encode.array(plan.steps->Array.map(encodePlanStep))),
      (
        "baseline",
        switch plan.baseline {
        | None => JSON.Encode.null
        | Some(bl) => encodeBaseline(bl)
        },
      ),
      ("createdAt", JSON.Encode.float(plan.createdAt)),
      ("activatedAt", optFloatToJson(plan.activatedAt)),
    ]),
  )

let decodePlan = (json: JSON.t): result<plan, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Plan record must be an object.")
  | Some(obj) =>
    let baselineRes = switch Dict.get(obj, "baseline") {
    | None => Ok(None)
    | Some(v) =>
      switch JSON.Decode.null(v) {
      | Some(_) => Ok(None)
      | None => decodeBaseline(v)->Result.map(b => Some(b))
      }
    }
    let stepsRes = switch Dict.get(obj, "steps") {
    | None => Ok([])
    | Some(sj) => decodeArrayWith(sj, decodePlanStep, "steps")
    }
    switch (
      getString(obj, "id"),
      getOptString(obj, "projectId"),
      getString(obj, "name"),
      getOptString(obj, "description"),
      getString(obj, "status")->Result.flatMap(s =>
        planStatusFromString(s)->Result.mapError(domainErrorToString)
      ),
      stepsRes,
      baselineRes,
      getFloat(obj, "createdAt"),
    ) {
    | (
        Ok(id),
        Ok(projectId),
        Ok(name),
        Ok(descOpt),
        Ok(status),
        Ok(steps),
        Ok(baseline),
        Ok(createdAt),
      ) =>
      getOptFloat(obj, "activatedAt")->Result.map(activatedAt => {
        id,
        projectId,
        name,
        description: descOpt->Option.getOr(""),
        status,
        steps,
        baseline,
        createdAt,
        activatedAt,
      })
    | (Error(e), _, _, _, _, _, _, _)
    | (_, Error(e), _, _, _, _, _, _)
    | (_, _, Error(e), _, _, _, _, _)
    | (_, _, _, Error(e), _, _, _, _)
    | (_, _, _, _, Error(e), _, _, _)
    | (_, _, _, _, _, Error(e), _, _)
    | (_, _, _, _, _, _, Error(e), _)
    | (_, _, _, _, _, _, _, Error(e)) =>
      Error(e)
    }
  }

let encodeWorkSession = (session: workSession): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("id", JSON.Encode.string(session.id)),
      ("taskId", JSON.Encode.string(session.taskId)),
      ("startedAt", JSON.Encode.float(session.startedAt)),
      ("endedAt", JSON.Encode.float(session.endedAt)),
      ("note", optStrToJson(session.note)),
    ]),
  )

let decodeWorkSession = (json: JSON.t): result<workSession, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("WorkSession record must be an object.")
  | Some(obj) =>
    switch (
      getString(obj, "id"),
      getString(obj, "taskId"),
      getFloat(obj, "startedAt"),
      getFloat(obj, "endedAt"),
      getOptString(obj, "note"),
    ) {
    | (Ok(id), Ok(taskId), Ok(startedAt), Ok(endedAt), Ok(note)) =>
      if endedAt < startedAt {
        Error("WorkSession endedAt cannot be before startedAt.")
      } else {
        Ok({id, taskId, startedAt, endedAt, note})
      }
    | (Error(e), _, _, _, _)
    | (_, Error(e), _, _, _)
    | (_, _, Error(e), _, _)
    | (_, _, _, Error(e), _)
    | (_, _, _, _, Error(e)) =>
      Error(e)
    }
  }

let encodeFocusTimer = (timer: focusTimerState): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("taskId", JSON.Encode.string(timer.taskId)),
      ("mode", JSON.Encode.string(timerModeToString(timer.mode))),
      ("targetMinutes", JSON.Encode.float(Int.toFloat(timer.targetMinutes))),
      ("running", JSON.Encode.bool(timer.running)),
      ("startedAtMs", optFloatToJson(timer.startedAtMs)),
      ("accumulatedMs", JSON.Encode.float(timer.accumulatedMs)),
    ]),
  )

let decodeFocusTimer = (json: JSON.t): option<focusTimerState> =>
  switch JSON.Decode.object(json) {
  | None => None
  | Some(obj) =>
    switch (
      getString(obj, "taskId"),
      getString(obj, "mode"),
      getInt(obj, "targetMinutes"),
      getBool(obj, "running"),
      getOptFloat(obj, "startedAtMs"),
      getFloat(obj, "accumulatedMs"),
    ) {
    | (Ok(taskId), Ok(modeStr), Ok(targetMinutes), Ok(running), Ok(startedAtMs), Ok(accumulatedMs)) =>
      Some({
        taskId,
        mode: timerModeFromString(modeStr),
        targetMinutes: targetMinutes < 1 ? 25 : targetMinutes,
        running,
        startedAtMs,
        accumulatedMs: accumulatedMs < 0.0 ? 0.0 : accumulatedMs,
      })
    | _ => None
    }
  }

let encodeSavedView = (view: savedFilterView): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("id", JSON.Encode.string(view.id)),
      ("name", JSON.Encode.string(view.name)),
      ("statusFilter", optStrToJson(view.statusFilter->Option.map(taskStatusToString))),
      ("projectIdFilter", optStrToJson(view.projectIdFilter)),
      ("tagFilter", optStrToJson(view.tagFilter)),
      ("dateFrom", optDateToJson(view.dateFrom)),
      ("dateTo", optDateToJson(view.dateTo)),
      ("search", JSON.Encode.string(view.search)),
    ]),
  )

let decodeSavedView = (json: JSON.t): option<savedFilterView> =>
  switch JSON.Decode.object(json) {
  | None => None
  | Some(obj) =>
    switch (
      getString(obj, "id"),
      getString(obj, "name"),
      getOptString(obj, "statusFilter"),
      getOptString(obj, "projectIdFilter"),
      getOptString(obj, "tagFilter"),
      getOptDate(obj, "dateFrom"),
      getOptDate(obj, "dateTo"),
      getOptString(obj, "search"),
    ) {
    | (
        Ok(id),
        Ok(name),
        Ok(stOpt),
        Ok(projectIdFilter),
        Ok(tagFilter),
        Ok(dateFrom),
        Ok(dateTo),
        Ok(searchOpt),
      ) =>
      let statusFilter = stOpt->Option.flatMap(s =>
        switch taskStatusFromString(s) {
        | Ok(st) => Some(st)
        | Error(_) => None
        }
      )
      Some({
        id,
        name,
        statusFilter,
        projectIdFilter,
        tagFilter,
        dateFrom,
        dateTo,
        search: searchOpt->Option.getOr(""),
      })
    | _ => None
    }
  }

