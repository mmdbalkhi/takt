// Phase 6 — Conflict inspection & resolution helpers.
//
// Presents open conflicts as side-by-side field diffs and turns the user's choice
// (keep local, keep remote, or enter a new value) into a journaled resolution
// operation via SyncEngine.resolveConflict, then materializes the workspace.

open SyncTypes

type resolutionChoice =
  | KeepLocal
  | KeepRemote
  | NewValue(string)

type conflictFieldView = {
  field: string,
  label: string,
  localText: string,
  remoteText: string,
}

type conflictView = {
  id: string,
  entityKind: entityKind,
  entityId: string,
  entityKindLabel: string,
  kindLabel: string,
  field: option<string>,
  localText: string,
  remoteText: string,
  fields: array<conflictFieldView>,
  detectedAt: Types.timestamp,
}

type resolveResult = {
  conflictId: string,
  operationId: string,
  remainingOpenConflicts: int,
}

let fieldLabel = (field: string): string =>
  switch field {
  | "title" => "Title"
  | "description" => "Description"
  | "projectId" => "Project"
  | "planId" => "Plan"
  | "planStepId" => "Plan step"
  | "status" => "Status"
  | "priority" => "Priority"
  | "scheduledDate" => "Scheduled date"
  | "dueDate" => "Due date"
  | "estimatedMinutes" => "Estimate (minutes)"
  | "tags" => "Tags"
  | "checklist" => "Checklist"
  | "recurrence" => "Recurrence"
  | "sortOrder" => "Sort order"
  | "completedAt" => "Completed at"
  | "name" => "Name"
  | "color" => "Color"
  | "archived" => "Archived"
  | "steps" => "Steps"
  | "baseline" => "Baseline"
  | "activatedAt" => "Activated at"
  | "predecessorId" => "Predecessor"
  | "successorId" => "Successor"
  | "lagDays" => "Lag (days)"
  | "taskId" => "Task"
  | "startedAt" => "Started at"
  | "endedAt" => "Ended at"
  | "note" => "Note"
  | other => other
  }

let formatJson = (value: JSON.t): string =>
  switch JSON.Decode.null(value) {
  | Some(_) => "(none)"
  | None =>
    switch JSON.Decode.string(value) {
    | Some(s) => s
    | None => JSON.stringify(value)
    }
  }

let formatPayloadSummary = (value: JSON.t): string =>
  switch JSON.Decode.object(value) {
  | None => formatJson(value)
  | Some(obj) =>
    switch (Dict.get(obj, "data"), Dict.get(obj, "patch")) {
    | (Some(data), _) => `Edited: ${formatJson(data)}`
    | (_, Some(patch)) => `Edited fields: ${JSON.stringify(patch)}`
    | _ => `Edited: ${JSON.stringify(value)}`
    }
  }

let viewFromConflict = (conflict: conflictRecord): conflictView =>
  switch conflict.kind {
  | ConcurrentSameField({field}) =>
    let localText = conflict.localValue->Option.mapOr("(none)", formatJson)
    let remoteText = conflict.remoteValue->Option.mapOr("(none)", formatJson)
    {
      id: conflict.id,
      entityKind: conflict.entityKind,
      entityId: conflict.entityId,
      entityKindLabel: entityKindToString(conflict.entityKind),
      kindLabel: `Field conflict: ${fieldLabel(field)}`,
      field: Some(field),
      localText,
      remoteText,
      fields: [
        {
          field,
          label: fieldLabel(field),
          localText,
          remoteText,
        },
      ],
      detectedAt: conflict.detectedAt,
    }
  | DeleteVsEdit =>
    let localText = conflict.localValue->Option.mapOr("Deleted", formatPayloadSummary)
    let remoteText = conflict.remoteValue->Option.mapOr("Deleted", formatPayloadSummary)
    {
      id: conflict.id,
      entityKind: conflict.entityKind,
      entityId: conflict.entityId,
      entityKindLabel: entityKindToString(conflict.entityKind),
      kindLabel: "Delete vs edit",
      field: None,
      localText,
      remoteText,
      fields: [
        {
          field: "entity",
          label: "Entity",
          localText,
          remoteText,
        },
      ],
      detectedAt: conflict.detectedAt,
    }
  | StructuralConstraint({message}) =>
    let text = `Structural conflict: ${message}`
    {
      id: conflict.id,
      entityKind: conflict.entityKind,
      entityId: conflict.entityId,
      entityKindLabel: entityKindToString(conflict.entityKind),
      kindLabel: "Structural constraint",
      field: None,
      localText: text,
      remoteText: text,
      fields: [
        {
          field: "constraint",
          label: "Constraint",
          localText: text,
          remoteText: text,
        },
      ],
      detectedAt: conflict.detectedAt,
    }
  }

let listOpenConflictViews = async (storage: Storage.t): result<
  array<conflictView>,
  string,
> =>
  switch await SyncStorage.loadOpenConflicts(storage) {
  | Error(e) => Error(Storage.storageErrorToString(e))
  | Ok(conflicts) => Ok(conflicts->Array.map(viewFromConflict))
  }

// --- New-value parsing by field type ---

let isNoneText = (raw: string): bool => {
  let t = String.toLowerCase(String.trim(raw))
  t == "" || t == "none" || t == "(none)" || t == "null"
}

let parseJsonText = (raw: string): result<JSON.t, string> =>
  try {
    Ok(JSON.parseOrThrow(raw))
  } catch {
  | JsExn(_) => Error("Value is not valid JSON.")
  }

let parseNullableString = (raw: string): result<JSON.t, string> =>
  if isNoneText(raw) {
    Ok(JSON.Encode.null)
  } else {
    Ok(JSON.Encode.string(String.trim(raw)))
  }

let parseNullableDate = (raw: string): result<JSON.t, string> =>
  if isNoneText(raw) {
    Ok(JSON.Encode.null)
  } else {
    switch DateOnly.fromString(String.trim(raw)) {
    | Ok(d) => Ok(JSON.Encode.string(DateOnly.toString(d)))
    | Error(e) => Error(Types.domainErrorToString(e))
    }
  }

let parseRequiredInt = (raw: string): result<JSON.t, string> =>
  switch Int.fromString(String.trim(raw)) {
  | Some(n) => Ok(JSON.Encode.float(Int.toFloat(n)))
  | None => Error(`"${raw}" is not a whole number.`)
  }

let parseNullableInt = (raw: string): result<JSON.t, string> =>
  if isNoneText(raw) {
    Ok(JSON.Encode.null)
  } else {
    parseRequiredInt(raw)
  }

let parseNullableFloat = (raw: string): result<JSON.t, string> =>
  if isNoneText(raw) {
    Ok(JSON.Encode.null)
  } else {
    switch parseJsonText(String.trim(raw)) {
    | Error(_) => Error(`"${raw}" is not a number.`)
    | Ok(json) =>
      switch JSON.Decode.float(json) {
      | Some(n) => Ok(JSON.Encode.float(n))
      | None => Error(`"${raw}" is not a number.`)
      }
    }
  }

let parseBool = (raw: string): result<JSON.t, string> =>
  switch String.toLowerCase(String.trim(raw)) {
  | "true" | "1" | "yes" => Ok(JSON.Encode.bool(true))
  | "false" | "0" | "no" => Ok(JSON.Encode.bool(false))
  | _ => Error("Enter true or false.")
  }

let parseTags = (raw: string): result<JSON.t, string> => {
  let t = String.trim(raw)
  if String.length(t) == 0 {
    Ok(JSON.Encode.array([]))
  } else if String.startsWith(t, "[") {
    parseJsonText(t)
  } else {
    let items =
      String.split(t, ",")
      ->Array.map(s => String.trim(s))
      ->Array.filter(s => String.length(s) > 0)
    Ok(JSON.Encode.array(items->Array.map(JSON.Encode.string)))
  }
}

let parseRecurrence = (raw: string): result<JSON.t, string> =>
  switch String.trim(raw) {
  | "None" | "NoRepeat" => Ok(JSON.Encode.string("None"))
  | "Daily" | "Weekdays" | "Weekly" | "Biweekly" | "Monthly" =>
    Ok(JSON.Encode.string(String.trim(raw)))
  | _ =>
    Error("Recurrence must be None, Daily, Weekdays, Weekly, Biweekly, or Monthly.")
  }

let parseNewValue = (entityKind: entityKind, field: string, raw: string): result<
  JSON.t,
  string,
> =>
  switch entityKind {
  | TaskEntity =>
    switch field {
    | "title" | "description" => Ok(JSON.Encode.string(String.trim(raw)))
    | "projectId" | "planId" | "planStepId" => parseNullableString(raw)
    | "status" =>
      switch Types.taskStatusFromString(String.trim(raw)) {
      | Ok(status) => Ok(JSON.Encode.string(Types.taskStatusToString(status)))
      | Error(e) => Error(Types.domainErrorToString(e))
      }
    | "priority" =>
      switch Types.priorityFromString(String.trim(raw)) {
      | Ok(priority) => Ok(JSON.Encode.string(Types.priorityToString(priority)))
      | Error(e) => Error(Types.domainErrorToString(e))
      }
    | "scheduledDate" | "dueDate" => parseNullableDate(raw)
    | "estimatedMinutes" => parseNullableInt(raw)
    | "tags" => parseTags(raw)
    | "recurrence" => parseRecurrence(raw)
    | "sortOrder" => parseRequiredInt(raw)
    | "completedAt" => parseNullableFloat(raw)
    | "checklist" => parseJsonText(raw)
    | other => Error(`Unsupported task field "${other}" for manual editing.`)
    }
  | ProjectEntity =>
    switch field {
    | "name" | "description" | "color" => Ok(JSON.Encode.string(String.trim(raw)))
    | "archived" => parseBool(raw)
    | other => Error(`Unsupported project field "${other}" for manual editing.`)
    }
  | PlanEntity =>
    switch field {
    | "projectId" => parseNullableString(raw)
    | "name" | "description" => Ok(JSON.Encode.string(String.trim(raw)))
    | "status" =>
      switch Types.planStatusFromString(String.trim(raw)) {
      | Ok(status) => Ok(JSON.Encode.string(Types.planStatusToString(status)))
      | Error(e) => Error(Types.domainErrorToString(e))
      }
    | "steps" | "baseline" => parseJsonText(raw)
    | "activatedAt" => parseNullableFloat(raw)
    | other => Error(`Unsupported plan field "${other}" for manual editing.`)
    }
  | DependencyEntity =>
    switch field {
    | "predecessorId" | "successorId" => Ok(JSON.Encode.string(String.trim(raw)))
    | "lagDays" => parseRequiredInt(raw)
    | other => Error(`Unsupported dependency field "${other}" for manual editing.`)
    }
  | WorkSessionEntity =>
    switch field {
    | "taskId" => Ok(JSON.Encode.string(String.trim(raw)))
    | "startedAt" | "endedAt" => parseNullableFloat(raw)
    | "note" => parseNullableString(raw)
    | other => Error(`Unsupported work session field "${other}" for manual editing.`)
    }
  | SavedViewEntity | UnknownEntity(_) => parseJsonText(raw)
  }

let newValueHint = (entityKind: entityKind, field: string): string =>
  switch (entityKind, field) {
  | (TaskEntity, "status") => "Inbox, Todo, InProgress, Done, Cancelled"
  | (TaskEntity, "priority") => "Low, Medium, High, Urgent"
  | (TaskEntity, "recurrence") => "None, Daily, Weekdays, Weekly, Biweekly, Monthly"
  | (TaskEntity, "scheduledDate") => "YYYY-MM-DD or empty"
  | (TaskEntity, "dueDate") => "YYYY-MM-DD or empty"
  | (TaskEntity, "tags") => "tag1, tag2"
  | (TaskEntity, "projectId") => "Project id or empty"
  | (TaskEntity, "planId") => "Plan id or empty"
  | (TaskEntity, "planStepId") => "Plan step id or empty"
  | (TaskEntity, "estimatedMinutes") => "Minutes or empty"
  | (TaskEntity, "completedAt") => "Unix timestamp in ms or empty"
  | (TaskEntity, "sortOrder") => "Whole number"
  | (TaskEntity, "checklist") => "JSON checklist array"
  | (ProjectEntity, "archived") => "true or false"
  | (PlanEntity, "status") => "Draft, Active, Completed, Archived"
  | (PlanEntity, "steps") => "JSON steps array"
  | (PlanEntity, "baseline") => "JSON baseline or null"
  | (PlanEntity, "activatedAt") => "Unix timestamp in ms or empty"
  | (DependencyEntity, "lagDays") => "Whole number of days"
  | (WorkSessionEntity, "startedAt") => "Unix timestamp in ms"
  | (WorkSessionEntity, "endedAt") => "Unix timestamp in ms"
  | _ => "New value"
  }

// --- Resolution ---

let choiceToResolution = (
  conflict: conflictRecord,
  choice: resolutionChoice,
): result<SyncCausality.conflictResolution, string> =>
  switch choice {
  | KeepLocal => Ok(SyncCausality.KeepLocal)
  | KeepRemote => Ok(SyncCausality.KeepRemote)
  | NewValue(raw) =>
    switch conflict.kind {
    | ConcurrentSameField({field}) =>
      parseNewValue(conflict.entityKind, field, raw)->Result.map(v =>
        SyncCausality.MergeFields(v)
      )
    | DeleteVsEdit =>
      Error("A new value only applies to field conflicts; choose keep local or keep remote.")
    | StructuralConstraint({message}) =>
      Error(`Structural conflict cannot be edited: ${message}`)
    }
  }

let resolve = async (
  storage: Storage.t,
  ~deviceId: DeviceId.t,
  ~conflictId: string,
  ~choice: resolutionChoice,
  ~now: Types.timestamp,
): result<resolveResult, string> =>
  switch await SyncEngine.hydrate(storage, ~deviceId) {
  | Error(e) => Error(Storage.storageErrorToString(e))
  | Ok(engine) =>
    switch Map.get(engine.conflictsById, conflictId) {
    | None => Error(`Conflict "${conflictId}" not found.`)
    | Some(conflict) =>
      switch choiceToResolution(conflict, choice) {
      | Error(e) => Error(e)
      | Ok(resolution) =>
        switch await SyncEngine.resolveConflict(engine, ~conflictId, ~resolution, ~now) {
        | Error(e) => Error(e)
        | Ok(op) =>
          switch await SyncSettings.materializeWorkspace(storage) {
          | Error(e) => Error(Storage.storageErrorToString(e))
          | Ok() =>
            switch await SyncSettings.unresolvedConflictCount(storage) {
            | Error(e) => Error(Storage.storageErrorToString(e))
            | Ok(remainingOpenConflicts) =>
              Ok({
                conflictId,
                operationId: OperationId.toString(op.id),
                remainingOpenConflicts,
              })
            }
          }
        }
      }
    }
  }
