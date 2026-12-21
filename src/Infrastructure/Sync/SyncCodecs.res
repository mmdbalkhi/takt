// Strict JSON codecs for Phase 1 synchronization journal, snapshots, devices,
// sync_state, conflicts, and settings records.
// Preserves unknown future operation types and unknown top-level fields.

open SyncTypes

// Deterministic synchronous checksum (dual 32-bit FNV-1a = 16 hex chars) for
// snapshot corruption detection. Cryptographic integrity (SHA-256) lives in Phase 4.
let computeChecksum: string => string = %raw(`function (input) {
  let h1 = 0x811c9dc5;
  let h2 = 0x9e3779b1;
  for (let i = 0; i < input.length; i++) {
    const ch = input.charCodeAt(i);
    h1 ^= ch;
    h1 = Math.imul(h1, 0x01000193);
    h2 ^= ch + (i & 0xff);
    h2 = Math.imul(h2, 0x85ebca6b);
  }
  const hex1 = (h1 >>> 0).toString(16).padStart(8, '0');
  const hex2 = (h2 >>> 0).toString(16).padStart(8, '0');
  return 'fnv1a64:' + hex1 + hex2;
}`)

let encodeVersionVector = (vv: versionVector): JSON.t => {
  let out = Dict.make()
  vv->Dict.forEachWithKey((seq, devId) => Dict.set(out, devId, JSON.Encode.float(Int.toFloat(seq))))
  JSON.Encode.object(out)
}

let decodeVersionVector = (json: JSON.t): result<versionVector, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Version vector must be a JSON object.")
  | Some(obj) =>
    let out = Dict.make()
    let err = ref(None)
    obj->Dict.forEachWithKey((v, k) => {
      if Option.isNone(err.contents) {
        switch JSON.Decode.float(v) {
        | Some(n) if n >= 0.0 => Dict.set(out, k, Float.toInt(n))
        | _ => err := Some(`Version vector entry "${k}" must be a non-negative integer.`)
        }
      }
    })
    switch err.contents {
    | Some(e) => Error(e)
    | None => Ok(out)
    }
  }

let encodeDevice = (dev: device): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("id", JSON.Encode.string(DeviceId.toString(dev.id))),
      ("displayName", JSON.Encode.string(dev.displayName)),
      ("createdAt", JSON.Encode.float(dev.createdAt)),
      ("lastSeenAt", JSON.Encode.float(dev.lastSeenAt)),
      ("lastKnownSequence", JSON.Encode.float(Int.toFloat(dev.lastKnownSequence))),
      ("revokedAt", Codecs.optFloatToJson(dev.revokedAt)),
      ("metadata", dev.metadata->Option.getOr(JSON.Encode.null)),
    ]),
  )

let decodeDevice = (json: JSON.t): result<device, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Device record must be an object.")
  | Some(obj) =>
    switch (
      Codecs.getString(obj, "id")->Result.flatMap(DeviceId.fromString),
      Codecs.getString(obj, "displayName"),
      Codecs.getFloat(obj, "createdAt"),
      Codecs.getFloat(obj, "lastSeenAt"),
      Codecs.getInt(obj, "lastKnownSequence"),
      Codecs.getOptFloat(obj, "revokedAt"),
    ) {
    | (
        Ok(id),
        Ok(displayName),
        Ok(createdAt),
        Ok(lastSeenAt),
        Ok(lastKnownSequence),
        Ok(revokedAt),
      ) =>
      let metadata = switch Dict.get(obj, "metadata") {
      | None => None
      | Some(v) =>
        switch JSON.Decode.null(v) {
        | Some(_) => None
        | None => Some(v)
        }
      }
      Ok({
        id,
        displayName,
        createdAt,
        lastSeenAt,
        lastKnownSequence,
        revokedAt,
        metadata,
      })
    | (Error(e), _, _, _, _, _)
    | (_, Error(e), _, _, _, _)
    | (_, _, Error(e), _, _, _)
    | (_, _, _, Error(e), _, _)
    | (_, _, _, _, Error(e), _)
    | (_, _, _, _, _, Error(e)) =>
      Error(e)
    }
  }

let setField = (arr: array<(string, JSON.t)>, key: string, patch: fieldPatch<'a>, enc: 'a => JSON.t) =>
  switch patch {
  | Unchanged => ()
  | Set(v) => Array.push(arr, (key, enc(v)))
  }

let decodeField = (
  obj: dict<JSON.t>,
  key: string,
  dec: JSON.t => result<'a, string>,
): result<fieldPatch<'a>, string> =>
  switch Dict.get(obj, key) {
  | None => Ok(Unchanged)
  | Some(v) => dec(v)->Result.map(parsed => Set(parsed))
  }

let decodeNullableString = (v: JSON.t): result<option<string>, string> =>
  switch JSON.Decode.null(v) {
  | Some(_) => Ok(None)
  | None =>
    switch JSON.Decode.string(v) {
    | Some(s) => Ok(Some(s))
    | None => Error("Expected string or null.")
    }
  }

let decodeNullableDate = (v: JSON.t): result<option<Types.dateOnly>, string> =>
  switch JSON.Decode.null(v) {
  | Some(_) => Ok(None)
  | None =>
    switch JSON.Decode.string(v) {
    | Some(raw) => DateOnly.fromString(raw)->Result.map(d => Some(d))->Result.mapError(Types.domainErrorToString)
    | None => Error("Expected date string or null.")
    }
  }

let decodeNullableInt = (v: JSON.t): result<option<int>, string> =>
  switch JSON.Decode.null(v) {
  | Some(_) => Ok(None)
  | None =>
    switch JSON.Decode.float(v) {
    | Some(n) => Ok(Some(Float.toInt(n)))
    | None => Error("Expected integer or null.")
    }
  }

let decodeNullableFloat = (v: JSON.t): result<option<float>, string> =>
  switch JSON.Decode.null(v) {
  | Some(_) => Ok(None)
  | None =>
    switch JSON.Decode.float(v) {
    | Some(n) => Ok(Some(n))
    | None => Error("Expected number or null.")
    }
  }

let decodeStr = (v: JSON.t): result<string, string> =>
  JSON.Decode.string(v)->Option.mapOr(Error("Expected string."), s => Ok(s))

let decodeIntVal = (v: JSON.t): result<int, string> =>
  JSON.Decode.float(v)->Option.mapOr(Error("Expected number."), n => Ok(Float.toInt(n)))

let decodeFloatVal = (v: JSON.t): result<float, string> =>
  JSON.Decode.float(v)->Option.mapOr(Error("Expected number."), n => Ok(n))

let decodeBoolVal = (v: JSON.t): result<bool, string> =>
  JSON.Decode.bool(v)->Option.mapOr(Error("Expected boolean."), b => Ok(b))

let decodeStringArrVal = (v: JSON.t): result<array<string>, string> =>
  switch JSON.Decode.array(v) {
  | None => Error("Expected string array.")
  | Some(items) =>
    let out = []
    let err = ref(None)
    items->Array.forEach(item => {
      if Option.isNone(err.contents) {
        switch JSON.Decode.string(item) {
        | Some(s) => Array.push(out, s)
        | None => err := Some("Expected only strings in array.")
        }
      }
    })
    switch err.contents {
    | Some(e) => Error(e)
    | None => Ok(out)
    }
  }

let decodeChecklistArrVal = (v: JSON.t): result<array<Types.checklistItem>, string> =>
  switch JSON.Decode.array(v) {
  | None => Error("Expected checklist array.")
  | Some(items) =>
    let out = []
    let err = ref(None)
    items->Array.forEach(item => {
      if Option.isNone(err.contents) {
        switch JSON.Decode.object(item) {
        | None => err := Some("Checklist item must be an object.")
        | Some(io) =>
          switch (Codecs.getString(io, "id"), Codecs.getString(io, "title"), Codecs.getBool(io, "done")) {
          | (Ok(id), Ok(title), Ok(done)) =>
            let item: Types.checklistItem = {id, title, done}
            Array.push(out, item)
          | (Error(e), _, _) | (_, Error(e), _) | (_, _, Error(e)) => err := Some(e)
          }
        }
      }
    })
    switch err.contents {
    | Some(e) => Error(e)
    | None => Ok(out)
    }
  }

let encodeTaskPatch = (patch: taskPatch): JSON.t => {
  let out = []
  setField(out, "title", patch.title, JSON.Encode.string)
  setField(out, "description", patch.description, JSON.Encode.string)
  setField(out, "projectId", patch.projectId, Codecs.optStrToJson)
  setField(out, "planId", patch.planId, Codecs.optStrToJson)
  setField(out, "planStepId", patch.planStepId, Codecs.optStrToJson)
  setField(out, "status", patch.status, s => JSON.Encode.string(Types.taskStatusToString(s)))
  setField(out, "priority", patch.priority, p => JSON.Encode.string(Types.priorityToString(p)))
  setField(out, "scheduledDate", patch.scheduledDate, Codecs.optDateToJson)
  setField(out, "dueDate", patch.dueDate, Codecs.optDateToJson)
  setField(out, "estimatedMinutes", patch.estimatedMinutes, Codecs.optIntToJson)
  setField(out, "tags", patch.tags, ts => JSON.Encode.array(ts->Array.map(JSON.Encode.string)))
  setField(out, "checklist", patch.checklist, cl =>
    JSON.Encode.array(cl->Array.map(Codecs.encodeChecklistItem))
  )
  setField(out, "recurrence", patch.recurrence, r => JSON.Encode.string(Types.recurrenceToString(r)))
  setField(out, "sortOrder", patch.sortOrder, n => JSON.Encode.float(Int.toFloat(n)))
  setField(out, "completedAt", patch.completedAt, Codecs.optFloatToJson)
  setField(out, "position", patch.position, JSON.Encode.string)
  setField(out, "containerKey", patch.containerKey, JSON.Encode.string)
  JSON.Encode.object(Dict.fromArray(out))
}

let decodeTaskPatch = (obj: dict<JSON.t>): result<taskPatch, string> => {
  let r1 = (
    decodeField(obj, "title", decodeStr),
    decodeField(obj, "description", decodeStr),
    decodeField(obj, "projectId", decodeNullableString),
    decodeField(obj, "planId", decodeNullableString),
    decodeField(obj, "planStepId", decodeNullableString),
    decodeField(obj, "status", v =>
      decodeStr(v)->Result.flatMap(s => Types.taskStatusFromString(s)->Result.mapError(Types.domainErrorToString))
    ),
    decodeField(obj, "priority", v =>
      decodeStr(v)->Result.flatMap(p => Types.priorityFromString(p)->Result.mapError(Types.domainErrorToString))
    ),
    decodeField(obj, "scheduledDate", decodeNullableDate),
  )
  let r2 = (
    decodeField(obj, "dueDate", decodeNullableDate),
    decodeField(obj, "estimatedMinutes", decodeNullableInt),
    decodeField(obj, "tags", decodeStringArrVal),
    decodeField(obj, "checklist", decodeChecklistArrVal),
    decodeField(obj, "recurrence", v => decodeStr(v)->Result.map(Types.recurrenceFromString)),
    decodeField(obj, "sortOrder", decodeIntVal),
    decodeField(obj, "completedAt", decodeNullableFloat),
    decodeField(obj, "position", decodeStr),
    decodeField(obj, "containerKey", decodeStr),
  )
  switch (r1, r2) {
  | (
      (
        Ok(title),
        Ok(description),
        Ok(projectId),
        Ok(planId),
        Ok(planStepId),
        Ok(status),
        Ok(priority),
        Ok(scheduledDate),
      ),
      (
        Ok(dueDate),
        Ok(estimatedMinutes),
        Ok(tags),
        Ok(checklist),
        Ok(recurrence),
        Ok(sortOrder),
        Ok(completedAt),
        Ok(position),
        Ok(containerKey),
      ),
    ) =>
    Ok({
      title,
      description,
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
      completedAt,
      position,
      containerKey,
    })
  | ((Error(e), _, _, _, _, _, _, _), _)
  | ((_, Error(e), _, _, _, _, _, _), _)
  | ((_, _, Error(e), _, _, _, _, _), _)
  | ((_, _, _, Error(e), _, _, _, _), _)
  | ((_, _, _, _, Error(e), _, _, _), _)
  | ((_, _, _, _, _, Error(e), _, _), _)
  | ((_, _, _, _, _, _, Error(e), _), _)
  | ((_, _, _, _, _, _, _, Error(e)), _)
  | (_, (Error(e), _, _, _, _, _, _, _, _))
  | (_, (_, Error(e), _, _, _, _, _, _, _))
  | (_, (_, _, Error(e), _, _, _, _, _, _))
  | (_, (_, _, _, Error(e), _, _, _, _, _))
  | (_, (_, _, _, _, Error(e), _, _, _, _))
  | (_, (_, _, _, _, _, Error(e), _, _, _))
  | (_, (_, _, _, _, _, _, Error(e), _, _))
  | (_, (_, _, _, _, _, _, _, Error(e), _))
  | (_, (_, _, _, _, _, _, _, _, Error(e))) =>
    Error(e)
  }
}

let encodeProjectPatch = (patch: projectPatch): JSON.t => {
  let out = []
  setField(out, "name", patch.name, JSON.Encode.string)
  setField(out, "description", patch.description, JSON.Encode.string)
  setField(out, "color", patch.color, JSON.Encode.string)
  setField(out, "archived", patch.archived, JSON.Encode.bool)
  setField(out, "position", patch.position, JSON.Encode.string)
  JSON.Encode.object(Dict.fromArray(out))
}

let decodeProjectPatch = (obj: dict<JSON.t>): result<projectPatch, string> =>
  switch (
    decodeField(obj, "name", decodeStr),
    decodeField(obj, "description", decodeStr),
    decodeField(obj, "color", decodeStr),
    decodeField(obj, "archived", decodeBoolVal),
    decodeField(obj, "position", decodeStr),
  ) {
  | (Ok(name), Ok(description), Ok(color), Ok(archived), Ok(position)) =>
    Ok({name, description, color, archived, position})
  | (Error(e), _, _, _, _)
  | (_, Error(e), _, _, _)
  | (_, _, Error(e), _, _)
  | (_, _, _, Error(e), _)
  | (_, _, _, _, Error(e)) =>
    Error(e)
  }

let encodePlanPatch = (patch: planPatch): JSON.t => {
  let out = []
  setField(out, "projectId", patch.projectId, Codecs.optStrToJson)
  setField(out, "name", patch.name, JSON.Encode.string)
  setField(out, "description", patch.description, JSON.Encode.string)
  setField(out, "status", patch.status, s => JSON.Encode.string(Types.planStatusToString(s)))
  setField(out, "steps", patch.steps, ss => JSON.Encode.array(ss->Array.map(Codecs.encodePlanStep)))
  setField(out, "baseline", patch.baseline, bl =>
    switch bl {
    | None => JSON.Encode.null
    | Some(b) => Codecs.encodeBaseline(b)
    }
  )
  setField(out, "activatedAt", patch.activatedAt, Codecs.optFloatToJson)
  JSON.Encode.object(Dict.fromArray(out))
}

let decodePlanPatch = (obj: dict<JSON.t>): result<planPatch, string> =>
  switch (
    decodeField(obj, "projectId", decodeNullableString),
    decodeField(obj, "name", decodeStr),
    decodeField(obj, "description", decodeStr),
    decodeField(obj, "status", v =>
      decodeStr(v)->Result.flatMap(s => Types.planStatusFromString(s)->Result.mapError(Types.domainErrorToString))
    ),
    decodeField(obj, "steps", v => Codecs.decodeArrayWith(v, Codecs.decodePlanStep, "steps")),
    decodeField(obj, "baseline", v =>
      switch JSON.Decode.null(v) {
      | Some(_) => Ok(None)
      | None => Codecs.decodeBaseline(v)->Result.map(b => Some(b))
      }
    ),
    decodeField(obj, "activatedAt", decodeNullableFloat),
  ) {
  | (
      Ok(projectId),
      Ok(name),
      Ok(description),
      Ok(status),
      Ok(steps),
      Ok(baseline),
      Ok(activatedAt),
    ) =>
    Ok({projectId, name, description, status, steps, baseline, activatedAt})
  | (Error(e), _, _, _, _, _, _)
  | (_, Error(e), _, _, _, _, _)
  | (_, _, Error(e), _, _, _, _)
  | (_, _, _, Error(e), _, _, _)
  | (_, _, _, _, Error(e), _, _)
  | (_, _, _, _, _, Error(e), _)
  | (_, _, _, _, _, _, Error(e)) =>
    Error(e)
  }

let encodeDependencyPatch = (patch: dependencyPatch): JSON.t => {
  let out = []
  setField(out, "predecessorId", patch.predecessorId, JSON.Encode.string)
  setField(out, "successorId", patch.successorId, JSON.Encode.string)
  setField(out, "lagDays", patch.lagDays, n => JSON.Encode.float(Int.toFloat(n)))
  JSON.Encode.object(Dict.fromArray(out))
}

let decodeDependencyPatch = (obj: dict<JSON.t>): result<dependencyPatch, string> =>
  switch (
    decodeField(obj, "predecessorId", decodeStr),
    decodeField(obj, "successorId", decodeStr),
    decodeField(obj, "lagDays", decodeIntVal),
  ) {
  | (Ok(predecessorId), Ok(successorId), Ok(lagDays)) =>
    Ok({predecessorId, successorId, lagDays})
  | (Error(e), _, _) | (_, Error(e), _) | (_, _, Error(e)) => Error(e)
  }

let encodeWorkSessionPatch = (patch: workSessionPatch): JSON.t => {
  let out = []
  setField(out, "taskId", patch.taskId, JSON.Encode.string)
  setField(out, "startedAt", patch.startedAt, JSON.Encode.float)
  setField(out, "endedAt", patch.endedAt, JSON.Encode.float)
  setField(out, "note", patch.note, Codecs.optStrToJson)
  JSON.Encode.object(Dict.fromArray(out))
}

let decodeWorkSessionPatch = (obj: dict<JSON.t>): result<workSessionPatch, string> =>
  switch (
    decodeField(obj, "taskId", decodeStr),
    decodeField(obj, "startedAt", decodeFloatVal),
    decodeField(obj, "endedAt", decodeFloatVal),
    decodeField(obj, "note", decodeNullableString),
  ) {
  | (Ok(taskId), Ok(startedAt), Ok(endedAt), Ok(note)) =>
    Ok({taskId, startedAt, endedAt, note})
  | (Error(e), _, _, _) | (_, Error(e), _, _) | (_, _, Error(e), _) | (_, _, _, Error(e)) =>
    Error(e)
  }

let encodeEntityPatch = (patch: entityPatch): JSON.t =>
  switch patch {
  | TaskPatch(p) => encodeTaskPatch(p)
  | ProjectPatch(p) => encodeProjectPatch(p)
  | PlanPatch(p) => encodePlanPatch(p)
  | DependencyPatch(p) => encodeDependencyPatch(p)
  | WorkSessionPatch(p) => encodeWorkSessionPatch(p)
  | RawPatch(raw) => JSON.Encode.object(raw)
  }

let decodeEntityPatch = (kind: entityKind, json: JSON.t): result<entityPatch, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Entity patch must be a JSON object.")
  | Some(obj) =>
    switch kind {
    | TaskEntity => decodeTaskPatch(obj)->Result.map(p => TaskPatch(p))
    | ProjectEntity => decodeProjectPatch(obj)->Result.map(p => ProjectPatch(p))
    | PlanEntity => decodePlanPatch(obj)->Result.map(p => PlanPatch(p))
    | DependencyEntity => decodeDependencyPatch(obj)->Result.map(p => DependencyPatch(p))
    | WorkSessionEntity => decodeWorkSessionPatch(obj)->Result.map(p => WorkSessionPatch(p))
    | SavedViewEntity | UnknownEntity(_) => Ok(RawPatch(obj))
    }
  }

let encodeOperationPayload = (payload: operationPayload): JSON.t =>
  switch payload {
  | EntityCreate({entityKind, entityId, data, position, containerKey}) =>
    JSON.Encode.object(
      Dict.fromArray([
        ("entityKind", JSON.Encode.string(entityKindToString(entityKind))),
        ("entityId", JSON.Encode.string(entityId)),
        ("data", data),
        ("position", Codecs.optStrToJson(position)),
        ("containerKey", Codecs.optStrToJson(containerKey)),
      ]),
    )
  | EntityUpdate({entityKind, entityId, patch}) =>
    JSON.Encode.object(
      Dict.fromArray([
        ("entityKind", JSON.Encode.string(entityKindToString(entityKind))),
        ("entityId", JSON.Encode.string(entityId)),
        ("patch", encodeEntityPatch(patch)),
      ]),
    )
  | EntityDelete({entityKind, entityId, reason}) =>
    JSON.Encode.object(
      Dict.fromArray([
        ("entityKind", JSON.Encode.string(entityKindToString(entityKind))),
        ("entityId", JSON.Encode.string(entityId)),
        ("reason", Codecs.optStrToJson(reason)),
      ]),
    )
  | EntityRestore({entityKind, entityId}) =>
    JSON.Encode.object(
      Dict.fromArray([
        ("entityKind", JSON.Encode.string(entityKindToString(entityKind))),
        ("entityId", JSON.Encode.string(entityId)),
      ]),
    )
  | EntityMove({entityKind, entityId, fromContainer, toContainer, position}) =>
    JSON.Encode.object(
      Dict.fromArray([
        ("entityKind", JSON.Encode.string(entityKindToString(entityKind))),
        ("entityId", JSON.Encode.string(entityId)),
        ("fromContainer", Codecs.optStrToJson(fromContainer)),
        ("toContainer", Codecs.optStrToJson(toContainer)),
        ("position", Codecs.optStrToJson(position)),
      ]),
    )
  | EntityReorder({entityKind, entityId, containerKey, position}) =>
    JSON.Encode.object(
      Dict.fromArray([
        ("entityKind", JSON.Encode.string(entityKindToString(entityKind))),
        ("entityId", JSON.Encode.string(entityId)),
        ("containerKey", JSON.Encode.string(containerKey)),
        ("position", JSON.Encode.string(position)),
      ]),
    )
  | UnknownOperation({rawPayload, _}) => rawPayload
  }

let decodeOperationPayload = (
  ~opType: string,
  ~entityKindHint: option<string>,
  ~entityIdHint: option<string>,
  ~payloadJson: JSON.t,
): result<operationPayload, string> =>
  switch opType {
  | "entity.create" =>
    switch JSON.Decode.object(payloadJson) {
    | None => Error("entity.create payload must be an object.")
    | Some(obj) =>
      switch (
        Codecs.getString(obj, "entityKind"),
        Codecs.getString(obj, "entityId"),
        Dict.get(obj, "data"),
        Codecs.getOptString(obj, "position"),
        Codecs.getOptString(obj, "containerKey"),
      ) {
      | (Ok(kindStr), Ok(entityId), Some(data), Ok(position), Ok(containerKey)) =>
        Ok(
          EntityCreate({
            entityKind: entityKindFromString(kindStr),
            entityId,
            data,
            position,
            containerKey,
          }),
        )
      | (_, _, None, _, _) => Error("entity.create payload missing \"data\".")
      | (Error(e), _, _, _, _)
      | (_, Error(e), _, _, _)
      | (_, _, _, Error(e), _)
      | (_, _, _, _, Error(e)) =>
        Error(e)
      }
    }
  | "entity.update" =>
    switch JSON.Decode.object(payloadJson) {
    | None => Error("entity.update payload must be an object.")
    | Some(obj) =>
      switch (
        Codecs.getString(obj, "entityKind"),
        Codecs.getString(obj, "entityId"),
        Dict.get(obj, "patch"),
      ) {
      | (Ok(kindStr), Ok(entityId), Some(patchJson)) =>
        let entityKind = entityKindFromString(kindStr)
        decodeEntityPatch(entityKind, patchJson)->Result.map(patch =>
          EntityUpdate({entityKind, entityId, patch})
        )
      | (_, _, None) => Error("entity.update payload missing \"patch\".")
      | (Error(e), _, _) | (_, Error(e), _) => Error(e)
      }
    }
  | "entity.delete" =>
    switch JSON.Decode.object(payloadJson) {
    | None => Error("entity.delete payload must be an object.")
    | Some(obj) =>
      switch (
        Codecs.getString(obj, "entityKind"),
        Codecs.getString(obj, "entityId"),
        Codecs.getOptString(obj, "reason"),
      ) {
      | (Ok(kindStr), Ok(entityId), Ok(reason)) =>
        Ok(EntityDelete({entityKind: entityKindFromString(kindStr), entityId, reason}))
      | (Error(e), _, _) | (_, Error(e), _) | (_, _, Error(e)) => Error(e)
      }
    }
  | "entity.restore" =>
    switch JSON.Decode.object(payloadJson) {
    | None => Error("entity.restore payload must be an object.")
    | Some(obj) =>
      switch (Codecs.getString(obj, "entityKind"), Codecs.getString(obj, "entityId")) {
      | (Ok(kindStr), Ok(entityId)) =>
        Ok(EntityRestore({entityKind: entityKindFromString(kindStr), entityId}))
      | (Error(e), _) | (_, Error(e)) => Error(e)
      }
    }
  | "entity.move" =>
    switch JSON.Decode.object(payloadJson) {
    | None => Error("entity.move payload must be an object.")
    | Some(obj) =>
      switch (
        Codecs.getString(obj, "entityKind"),
        Codecs.getString(obj, "entityId"),
        Codecs.getOptString(obj, "fromContainer"),
        Codecs.getOptString(obj, "toContainer"),
        Codecs.getOptString(obj, "position"),
      ) {
      | (Ok(kindStr), Ok(entityId), Ok(fromContainer), Ok(toContainer), Ok(position)) =>
        Ok(
          EntityMove({
            entityKind: entityKindFromString(kindStr),
            entityId,
            fromContainer,
            toContainer,
            position,
          }),
        )
      | (Error(e), _, _, _, _)
      | (_, Error(e), _, _, _)
      | (_, _, Error(e), _, _)
      | (_, _, _, Error(e), _)
      | (_, _, _, _, Error(e)) =>
        Error(e)
      }
    }
  | "entity.reorder" =>
    switch JSON.Decode.object(payloadJson) {
    | None => Error("entity.reorder payload must be an object.")
    | Some(obj) =>
      switch (
        Codecs.getString(obj, "entityKind"),
        Codecs.getString(obj, "entityId"),
        Codecs.getString(obj, "containerKey"),
        Codecs.getString(obj, "position"),
      ) {
      | (Ok(kindStr), Ok(entityId), Ok(containerKey), Ok(position)) =>
        Ok(
          EntityReorder({
            entityKind: entityKindFromString(kindStr),
            entityId,
            containerKey,
            position,
          }),
        )
      | (Error(e), _, _, _) | (_, Error(e), _, _) | (_, _, Error(e), _) | (_, _, _, Error(e)) =>
        Error(e)
      }
    }
  | futureOpType =>
    // Forward compatibility (Phase 4): preserve unknown future operation types verbatim.
    Ok(
      UnknownOperation({
        opType: futureOpType,
        entityKind: entityKindHint,
        entityId: entityIdHint,
        rawPayload: payloadJson,
      }),
    )
  }

let knownOpFields = [
  "id",
  "deviceId",
  "sequence",
  "protocolVersion",
  "schemaVersion",
  "timestamp",
  "causalContext",
  "opType",
  "entityKind",
  "entityId",
  "payload",
]

let encodeJournalOperation = (op: journalOperation): JSON.t => {
  let (kindOpt, entityIdOpt) = operationEntityMeta(op.payload)
  let out = Dict.fromArray([
    ("id", JSON.Encode.string(OperationId.toString(op.id))),
    ("deviceId", JSON.Encode.string(DeviceId.toString(op.deviceId))),
    ("sequence", JSON.Encode.float(Int.toFloat(op.sequence))),
    ("protocolVersion", JSON.Encode.float(Int.toFloat(op.protocolVersion))),
    ("schemaVersion", JSON.Encode.float(Int.toFloat(op.schemaVersion))),
    ("timestamp", JSON.Encode.float(op.timestamp)),
    ("causalContext", encodeVersionVector(op.causalContext)),
    ("opType", JSON.Encode.string(operationTypeString(op.payload))),
    ("entityKind", Codecs.optStrToJson(kindOpt)),
    ("entityId", Codecs.optStrToJson(entityIdOpt)),
    ("payload", encodeOperationPayload(op.payload)),
  ])
  switch op.unknownFields {
  | None => ()
  | Some(extra) =>
    extra->Dict.forEachWithKey((v, k) => {
      if !(knownOpFields->Array.includes(k)) {
        Dict.set(out, k, v)
      }
    })
  }
  JSON.Encode.object(out)
}

let decodeJournalOperation = (json: JSON.t): result<journalOperation, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Journal operation must be a JSON object.")
  | Some(obj) =>
    switch (
      Codecs.getString(obj, "id")->Result.flatMap(OperationId.parse),
      Codecs.getString(obj, "deviceId")->Result.flatMap(DeviceId.fromString),
      Codecs.getInt(obj, "sequence"),
      Codecs.getInt(obj, "protocolVersion"),
      Codecs.getInt(obj, "schemaVersion"),
      Codecs.getFloat(obj, "timestamp"),
      Dict.get(obj, "causalContext")->Option.mapOr(Error("Missing \"causalContext\"."), decodeVersionVector),
      Codecs.getString(obj, "opType"),
      Codecs.getOptString(obj, "entityKind"),
      Codecs.getOptString(obj, "entityId"),
      Dict.get(obj, "payload"),
    ) {
    | (
        Ok(id),
        Ok(deviceId),
        Ok(sequence),
        Ok(protocolVersion),
        Ok(schemaVersion),
        Ok(timestamp),
        Ok(causalContext),
        Ok(opType),
        Ok(entityKindHint),
        Ok(entityIdHint),
        Some(payloadJson),
      ) =>
      if !DeviceId.equals(id.deviceId, deviceId) || id.sequence != sequence {
        Error("Operation id does not match deviceId and sequence fields.")
      } else {
        decodeOperationPayload(~opType, ~entityKindHint, ~entityIdHint, ~payloadJson)->Result.map(
          payload => {
            let extra = Dict.make()
            let hasExtra = ref(false)
            obj->Dict.forEachWithKey((v, k) => {
              if !(knownOpFields->Array.includes(k)) {
                Dict.set(extra, k, v)
                hasExtra := true
              }
            })
            {
              id,
              deviceId,
              sequence,
              protocolVersion,
              schemaVersion,
              timestamp,
              causalContext,
              payload,
              unknownFields: hasExtra.contents ? Some(extra) : None,
            }
          },
        )
      }
    | (_, _, _, _, _, _, _, _, _, _, None) => Error("Missing \"payload\".")
    | (Error(e), _, _, _, _, _, _, _, _, _, _)
    | (_, Error(e), _, _, _, _, _, _, _, _, _)
    | (_, _, Error(e), _, _, _, _, _, _, _, _)
    | (_, _, _, Error(e), _, _, _, _, _, _, _)
    | (_, _, _, _, Error(e), _, _, _, _, _, _)
    | (_, _, _, _, _, Error(e), _, _, _, _, _)
    | (_, _, _, _, _, _, Error(e), _, _, _, _)
    | (_, _, _, _, _, _, _, Error(e), _, _, _)
    | (_, _, _, _, _, _, _, _, Error(e), _, _)
    | (_, _, _, _, _, _, _, _, _, Error(e), _) =>
      Error(e)
    }
  }

let encodeTombstone = (tb: tombstone): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("entityKind", JSON.Encode.string(entityKindToString(tb.entityKind))),
      ("entityId", JSON.Encode.string(tb.entityId)),
      ("deletedBy", JSON.Encode.string(OperationId.toString(tb.deletedBy))),
      ("deletedAt", JSON.Encode.float(tb.deletedAt)),
      ("reason", Codecs.optStrToJson(tb.reason)),
      ("restoredBy", Codecs.optStrToJson(tb.restoredBy->Option.map(OperationId.toString))),
    ]),
  )

let decodeTombstone = (json: JSON.t): result<tombstone, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Tombstone must be an object.")
  | Some(obj) =>
    switch (
      Codecs.getString(obj, "entityKind"),
      Codecs.getString(obj, "entityId"),
      Codecs.getString(obj, "deletedBy")->Result.flatMap(OperationId.parse),
      Codecs.getFloat(obj, "deletedAt"),
      Codecs.getOptString(obj, "reason"),
      Codecs.getOptString(obj, "restoredBy"),
    ) {
    | (Ok(kindStr), Ok(entityId), Ok(deletedBy), Ok(deletedAt), Ok(reason), Ok(restoredByOpt)) =>
      let restoredByRes = switch restoredByOpt {
      | None => Ok(None)
      | Some(raw) => OperationId.parse(raw)->Result.map(id => Some(id))
      }
      restoredByRes->Result.map(restoredBy => {
        entityKind: entityKindFromString(kindStr),
        entityId,
        deletedBy,
        deletedAt,
        reason,
        restoredBy,
      })
    | (Error(e), _, _, _, _, _)
    | (_, Error(e), _, _, _, _)
    | (_, _, Error(e), _, _, _)
    | (_, _, _, Error(e), _, _)
    | (_, _, _, _, Error(e), _)
    | (_, _, _, _, _, Error(e)) =>
      Error(e)
    }
  }

let encodePositionEntry = (entry: positionEntry): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("containerKey", JSON.Encode.string(entry.containerKey)),
      ("position", JSON.Encode.string(entry.position)),
    ]),
  )

let decodePositionEntry = (json: JSON.t): result<positionEntry, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("PositionEntry must be an object.")
  | Some(obj) =>
    switch (Codecs.getString(obj, "containerKey"), Codecs.getString(obj, "position")) {
    | (Ok(containerKey), Ok(position)) => Ok({containerKey, position})
    | (Error(e), _) | (_, Error(e)) => Error(e)
    }
  }

let encodeSnapshot = (snap: snapshot): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("id", JSON.Encode.string(snap.id)),
      ("schemaVersion", JSON.Encode.float(Int.toFloat(snap.schemaVersion))),
      ("protocolVersion", JSON.Encode.float(Int.toFloat(snap.protocolVersion))),
      ("createdAt", JSON.Encode.float(snap.createdAt)),
      ("coveredVector", encodeVersionVector(snap.coveredVector)),
      ("checksum", JSON.Encode.string(snap.checksum)),
      ("state", snap.state),
    ]),
  )

let decodeSnapshot = (json: JSON.t): result<snapshot, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Snapshot record must be an object.")
  | Some(obj) =>
    switch (
      Codecs.getString(obj, "id"),
      Codecs.getInt(obj, "schemaVersion"),
      Codecs.getInt(obj, "protocolVersion"),
      Codecs.getFloat(obj, "createdAt"),
      Dict.get(obj, "coveredVector")->Option.mapOr(Error("Missing \"coveredVector\"."), decodeVersionVector),
      Codecs.getString(obj, "checksum"),
      Dict.get(obj, "state"),
    ) {
    | (
        Ok(id),
        Ok(schemaVersion),
        Ok(protocolVersion),
        Ok(createdAt),
        Ok(coveredVector),
        Ok(checksum),
        Some(state),
      ) =>
      Ok({id, schemaVersion, protocolVersion, createdAt, coveredVector, checksum, state})
    | (_, _, _, _, _, _, None) => Error("Missing \"state\".")
    | (Error(e), _, _, _, _, _, _)
    | (_, Error(e), _, _, _, _, _)
    | (_, _, Error(e), _, _, _, _)
    | (_, _, _, Error(e), _, _, _)
    | (_, _, _, _, Error(e), _, _)
    | (_, _, _, _, _, Error(e), _) =>
      Error(e)
    }
  }

let encodeConflictKind = (kind: conflictKind): JSON.t =>
  switch kind {
  | ConcurrentSameField({field}) =>
    JSON.Encode.object(
      Dict.fromArray([
        ("kind", JSON.Encode.string("concurrent_same_field")),
        ("field", JSON.Encode.string(field)),
      ]),
    )
  | DeleteVsEdit =>
    JSON.Encode.object(Dict.fromArray([("kind", JSON.Encode.string("delete_vs_edit"))]))
  | StructuralConstraint({message}) =>
    JSON.Encode.object(
      Dict.fromArray([
        ("kind", JSON.Encode.string("structural_constraint")),
        ("message", JSON.Encode.string(message)),
      ]),
    )
  }

let decodeConflictKind = (json: JSON.t): result<conflictKind, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("ConflictKind must be an object.")
  | Some(obj) =>
    switch Codecs.getString(obj, "kind") {
    | Error(e) => Error(e)
    | Ok("concurrent_same_field") =>
      Codecs.getString(obj, "field")->Result.map(field => ConcurrentSameField({field: field}))
    | Ok("delete_vs_edit") => Ok(DeleteVsEdit)
    | Ok("structural_constraint") =>
      Codecs.getString(obj, "message")->Result.map(message =>
        StructuralConstraint({message: message})
      )
    | Ok(other) => Error(`Unknown conflict kind "${other}".`)
    }
  }

let encodeConflict = (c: conflictRecord): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("id", JSON.Encode.string(c.id)),
      ("entityKind", JSON.Encode.string(entityKindToString(c.entityKind))),
      ("entityId", JSON.Encode.string(c.entityId)),
      ("kind", encodeConflictKind(c.kind)),
      ("localOpId", JSON.Encode.string(OperationId.toString(c.localOpId))),
      ("remoteOpId", JSON.Encode.string(OperationId.toString(c.remoteOpId))),
      ("localValue", c.localValue->Option.getOr(JSON.Encode.null)),
      ("remoteValue", c.remoteValue->Option.getOr(JSON.Encode.null)),
      ("status", JSON.Encode.string(c.status == Open ? "open" : "resolved")),
      ("detectedAt", JSON.Encode.float(c.detectedAt)),
      ("resolvedAt", Codecs.optFloatToJson(c.resolvedAt)),
      ("resolutionOpId", Codecs.optStrToJson(c.resolutionOpId->Option.map(OperationId.toString))),
    ]),
  )

let decodeConflict = (json: JSON.t): result<conflictRecord, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Conflict record must be an object.")
  | Some(obj) =>
    switch (
      Codecs.getString(obj, "id"),
      Codecs.getString(obj, "entityKind"),
      Codecs.getString(obj, "entityId"),
      Dict.get(obj, "kind")->Option.mapOr(Error("Missing \"kind\"."), decodeConflictKind),
      Codecs.getString(obj, "localOpId")->Result.flatMap(OperationId.parse),
      Codecs.getString(obj, "remoteOpId")->Result.flatMap(OperationId.parse),
      Codecs.getString(obj, "status"),
      Codecs.getFloat(obj, "detectedAt"),
      Codecs.getOptFloat(obj, "resolvedAt"),
      Codecs.getOptString(obj, "resolutionOpId"),
    ) {
    | (
        Ok(id),
        Ok(kindStr),
        Ok(entityId),
        Ok(kind),
        Ok(localOpId),
        Ok(remoteOpId),
        Ok(statusStr),
        Ok(detectedAt),
        Ok(resolvedAt),
        Ok(resolutionOpIdOpt),
      ) =>
      let resOpRes = switch resolutionOpIdOpt {
      | None => Ok(None)
      | Some(raw) => OperationId.parse(raw)->Result.map(x => Some(x))
      }
      let optJson = (k: string): option<JSON.t> =>
        switch Dict.get(obj, k) {
        | None => None
        | Some(v) => Option.isSome(JSON.Decode.null(v)) ? None : Some(v)
        }
      resOpRes->Result.map(resolutionOpId => {
        id,
        entityKind: entityKindFromString(kindStr),
        entityId,
        kind,
        localOpId,
        remoteOpId,
        localValue: optJson("localValue"),
        remoteValue: optJson("remoteValue"),
        status: statusStr == "resolved" ? Resolved : Open,
        detectedAt,
        resolvedAt,
        resolutionOpId,
      })
    | (Error(e), _, _, _, _, _, _, _, _, _)
    | (_, Error(e), _, _, _, _, _, _, _, _)
    | (_, _, Error(e), _, _, _, _, _, _, _)
    | (_, _, _, Error(e), _, _, _, _, _, _)
    | (_, _, _, _, Error(e), _, _, _, _, _)
    | (_, _, _, _, _, Error(e), _, _, _, _)
    | (_, _, _, _, _, _, Error(e), _, _, _)
    | (_, _, _, _, _, _, _, Error(e), _, _)
    | (_, _, _, _, _, _, _, _, Error(e), _)
    | (_, _, _, _, _, _, _, _, _, Error(e)) =>
      Error(e)
    }
  }

let encodeProviderSyncState = (s: providerSyncState): JSON.t => {
  let lastError = switch s.status {
  | ErrorStatus(msg) => Some(msg)
  | _ => s.lastError
  }
  JSON.Encode.object(
    Dict.fromArray([
      ("providerId", JSON.Encode.string(s.providerId)),
      ("observedVector", encodeVersionVector(s.observedVector)),
      ("acknowledgedVector", encodeVersionVector(s.acknowledgedVector)),
      ("lastSuccessfulSync", Codecs.optFloatToJson(s.lastSuccessfulSync)),
      ("status", JSON.Encode.string(providerSyncStatusToString(s.status))),
      ("lastError", Codecs.optStrToJson(lastError)),
      ("cursor", Codecs.optStrToJson(s.cursor)),
    ]),
  )
}

let decodeProviderSyncState = (json: JSON.t): result<providerSyncState, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("ProviderSyncState record must be an object.")
  | Some(obj) =>
    switch (
      Codecs.getString(obj, "providerId"),
      Dict.get(obj, "observedVector")->Option.mapOr(
        Error("Missing \"observedVector\"."),
        decodeVersionVector,
      ),
      Dict.get(obj, "acknowledgedVector")->Option.mapOr(
        Error("Missing \"acknowledgedVector\"."),
        decodeVersionVector,
      ),
      Codecs.getOptFloat(obj, "lastSuccessfulSync"),
      Codecs.getString(obj, "status"),
      Codecs.getOptString(obj, "lastError"),
      Codecs.getOptString(obj, "cursor"),
    ) {
    | (
        Ok(providerId),
        Ok(observedVector),
        Ok(acknowledgedVector),
        Ok(lastSuccessfulSync),
        Ok(statusStr),
        Ok(lastError),
        Ok(cursor),
      ) =>
      let status = switch (statusStr, lastError) {
      | ("error", Some(msg)) => ErrorStatus(msg)
      | (s, _) => providerSyncStatusFromString(s)
      }
      Ok({
        providerId,
        observedVector,
        acknowledgedVector,
        lastSuccessfulSync,
        status,
        lastError,
        cursor,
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

let encodeSyncSetting = (s: syncSetting): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([("key", JSON.Encode.string(s.key)), ("value", s.value)]),
  )

let decodeSyncSetting = (json: JSON.t): result<syncSetting, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("SyncSetting record must be an object.")
  | Some(obj) =>
    switch (Codecs.getString(obj, "key"), Dict.get(obj, "value")) {
    | (Ok(key), Some(value)) => Ok({key, value})
    | (Error(e), _) => Error(e)
    | (_, None) => Error("SyncSetting missing \"value\".")
    }
  }
