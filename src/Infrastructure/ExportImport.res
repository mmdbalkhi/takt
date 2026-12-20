// Validated JSON backup export and import for yatl (projects, tasks, plans, dependencies, activityEvents).

open Types

type backupPayload = {
  schemaVersion: int,
  exportedAt: timestamp,
  projects: array<project>,
  tasks: array<task>,
  plans: array<plan>,
  dependencies: array<dependency>,
  workSessions: array<workSession>,
  activityEvents: array<activityEvent>,
  savedViews: array<savedFilterView>,
  theme: option<string>,
  calendarSystem: option<string>,
}

let exportJson = (
  ~projects: array<project>=[],
  ~tasks: array<task>,
  ~plans: array<plan>=[],
  ~dependencies: array<dependency>=[],
  ~workSessions: array<workSession>=[],
  ~activityEvents: array<activityEvent>,
  ~savedViews: array<savedFilterView>=[],
  ~theme: option<string>=None,
  ~calendarSystem: option<string>=None,
  ~now: timestamp,
): string => {
  let entries = [
    ("app", JSON.Encode.string("yatl")),
    ("schemaVersion", JSON.Encode.float(Int.toFloat(Migrations.currentVersion))),
    ("exportedAt", JSON.Encode.float(now)),
    ("projects", JSON.Encode.array(projects->Array.map(Codecs.encodeProject))),
    ("tasks", JSON.Encode.array(tasks->Array.map(Codecs.encodeTask))),
    ("plans", JSON.Encode.array(plans->Array.map(Codecs.encodePlan))),
    ("dependencies", JSON.Encode.array(dependencies->Array.map(Codecs.encodeDependency))),
    ("workSessions", JSON.Encode.array(workSessions->Array.map(Codecs.encodeWorkSession))),
    ("activityEvents", JSON.Encode.array(activityEvents->Array.map(Codecs.encodeActivityEvent))),
    ("savedViews", JSON.Encode.array(savedViews->Array.map(Codecs.encodeSavedView))),
  ]
  switch theme {
  | Some(t) => Array.push(entries, ("theme", JSON.Encode.string(t)))
  | None => ()
  }
  switch calendarSystem {
  | Some(c) => Array.push(entries, ("calendarSystem", JSON.Encode.string(c)))
  | None => ()
  }
  let obj = Dict.fromArray(entries)
  JSON.stringifyAny(obj, ~space=2)->Option.getOr("{}")
}

let decodeArray = (
  json: JSON.t,
  decoder: JSON.t => result<'a, string>,
  fieldName: string,
): result<array<'a>, string> =>
  switch JSON.Decode.array(json) {
  | None => Error(`Backup field "${fieldName}" must be an array.`)
  | Some(items) =>
    let out = []
    let err = ref(None)
    items->Array.forEachWithIndex((item, idx) => {
      if Option.isNone(err.contents) {
        switch decoder(item) {
        | Ok(v) => Array.push(out, v)
        | Error(msg) => err := Some(`Invalid ${fieldName}[${Int.toString(idx)}]: ${msg}`)
        }
      }
    })
    switch err.contents {
    | Some(e) => Error(e)
    | None => Ok(out)
    }
  }

let findDuplicateId = (ids: array<string>): option<string> => {
  let seen = Set.make()
  let dup = ref(None)
  ids->Array.forEach(id => {
    if Set.has(seen, id) && Option.isNone(dup.contents) {
      dup := Some(id)
    } else {
      Set.add(seen, id)
    }
  })
  dup.contents
}

let parseImportJson = (raw: string): result<backupPayload, string> => {
  let parsed = try {
    Ok(JSON.parseOrThrow(raw))
  } catch {
  | JsExn(_) => Error("Backup file is not valid JSON.")
  }

  switch parsed {
  | Error(e) => Error(e)
  | Ok(json) =>
    switch JSON.Decode.object(json) {
    | None => Error("Backup root must be a JSON object.")
    | Some(obj) =>
      let appRes = Codecs.getString(obj, "app")
      let verRes = Codecs.getInt(obj, "schemaVersion")
      let expRes = Codecs.getFloat(obj, "exportedAt")
      switch (appRes, verRes, expRes, Dict.get(obj, "tasks"), Dict.get(obj, "activityEvents")) {
      | (Error(e), _, _, _, _) => Error(e)
      | (_, Error(e), _, _, _) => Error(e)
      | (_, _, Error(e), _, _) => Error(e)
      | (Ok(other), _, _, _, _) if other != "yatl" =>
        Error(`Expected app "yatl", got "${other}".`)
      | (_, _, _, None, _) => Error("Backup is missing required \"tasks\" array.")
      | (_, _, _, _, None) => Error("Backup is missing required \"activityEvents\" array.")
      | (Ok(_), Ok(schemaVersion), Ok(exportedAt), Some(tasksJson), Some(eventsJson)) =>
        if schemaVersion > Migrations.currentVersion {
          Error(
            `Backup schema version ${Int.toString(schemaVersion)} is newer than supported version ${Int.toString(Migrations.currentVersion)}.`,
          )
        } else {
          let projectsRes = switch Dict.get(obj, "projects") {
          | None => Ok([])
          | Some(pj) => decodeArray(pj, Codecs.decodeProject, "projects")
          }
          let plansRes = switch Dict.get(obj, "plans") {
          | None => Ok([])
          | Some(pj) => decodeArray(pj, Codecs.decodePlan, "plans")
          }
          let depsRes = switch Dict.get(obj, "dependencies") {
          | None => Ok([])
          | Some(dj) => decodeArray(dj, Codecs.decodeDependency, "dependencies")
          }
          let sessionsRes = switch Dict.get(obj, "workSessions") {
          | None => Ok([])
          | Some(sj) => decodeArray(sj, Codecs.decodeWorkSession, "workSessions")
          }
          switch (
            projectsRes,
            decodeArray(tasksJson, Codecs.decodeTask, "tasks"),
            plansRes,
            depsRes,
            sessionsRes,
            decodeArray(eventsJson, Codecs.decodeActivityEvent, "activityEvents"),
          ) {
          | (
              Ok(projects),
              Ok(tasks),
              Ok(plans),
              Ok(dependencies),
              Ok(workSessions),
              Ok(activityEvents),
            ) =>
            switch findDuplicateId(projects->Array.map(p => p.id)) {
            | Some(id) => Error(`Backup contains duplicate project ID "${id}".`)
            | None =>
              switch findDuplicateId(tasks->Array.map(t => t.id)) {
              | Some(id) => Error(`Backup contains duplicate task ID "${id}".`)
              | None =>
                switch findDuplicateId(plans->Array.map(p => p.id)) {
                | Some(id) => Error(`Backup contains duplicate plan ID "${id}".`)
                | None =>
                  switch findDuplicateId(workSessions->Array.map(s => s.id)) {
                  | Some(id) => Error(`Backup contains duplicate work session ID "${id}".`)
                  | None =>
                    let knownProjectIds = Set.make()
                    projects->Array.forEach(p => Set.add(knownProjectIds, p.id))
                    let danglingTask = tasks->Array.find(t =>
                      switch t.projectId {
                      | Some(pid) => !Set.has(knownProjectIds, pid)
                      | None => false
                      }
                    )
                    switch danglingTask {
                    | Some(t) =>
                      Error(
                        `Task "${t.title}" references missing project "${t.projectId->Option.getOr("")}".`,
                      )
                    | None =>
                      let taskIds = tasks->Array.map(t => t.id)
                      let knownTaskIds = Set.make()
                      taskIds->Array.forEach(id => Set.add(knownTaskIds, id))
                      let danglingSession = workSessions->Array.find(s =>
                        !Set.has(knownTaskIds, s.taskId)
                      )
                      switch danglingSession {
                      | Some(s) =>
                        Error(
                          `Work session "${s.id}" references missing task "${s.taskId}".`,
                        )
                      | None =>
                        switch Dependency.validateDependencies(taskIds, dependencies) {
                        | Error(err) =>
                          Error(`Backup dependencies invalid: ${domainErrorToString(err)}`)
                        | Ok(_) =>
                          let savedViews = switch Dict.get(obj, "savedViews") {
                          | Some(vj) =>
                            JSON.Decode.array(vj)
                            ->Option.mapOr([], items => items->Array.filterMap(Codecs.decodeSavedView))
                          | None => []
                          }
                          let theme =
                            Dict.get(obj, "theme")->Option.flatMap(JSON.Decode.string)
                          let calendarSystem =
                            Dict.get(obj, "calendarSystem")->Option.flatMap(JSON.Decode.string)
                          Ok({
                            schemaVersion,
                            exportedAt,
                            projects,
                            tasks,
                            plans,
                            dependencies,
                            workSessions,
                            activityEvents,
                            savedViews,
                            theme,
                            calendarSystem,
                          })
                        }
                      }
                    }
                  }
                }
              }
            }
          | (Error(e), _, _, _, _, _)
          | (_, Error(e), _, _, _, _)
          | (_, _, Error(e), _, _, _)
          | (_, _, _, Error(e), _, _)
          | (_, _, _, _, Error(e), _)
          | (_, _, _, _, _, Error(e)) =>
            Error(e)
          }
        }
      }
    }
  }
}

let exportReviewMarkdown = (review: Queries.weeklyReview, ~tasks: array<task>): string => {
  let taskTitleById = Map.make()
  tasks->Array.forEach(t => Map.set(taskTitleById, t.id, t.title))
  let lines = [
    `# yatl Weekly Review (${DateOnly.toString(review.weekStart)} to ${DateOnly.toString(review.weekEnd)})`,
    "",
    `- Completed tasks: ${Int.toString(Array.length(review.completedTasks))}`,
    `- Scheduled tasks: ${Int.toString(Array.length(review.scheduledTasks))}`,
    `- Logged focus time: ${Int.toString(review.totalLoggedMinutes)} minutes`,
    `- Overdue: ${Int.toString(Array.length(review.overdueTasks))} | Blocked: ${Int.toString(Array.length(review.blockedTasks))}`,
    "",
    "## Completed This Week",
  ]

  if Array.length(review.completedTasks) == 0 {
    Array.push(lines, "- None")
  } else {
    review.completedTasks->Array.forEach(t => {
      let doneDate =
        t.completedAt
        ->Option.map(ts => DateOnly.toString(DateOnly.fromLocalTimestamp(ts)))
        ->Option.getOr("—")
      Array.push(lines, `- [x] ${t.title} (${doneDate})`)
    })
  }

  Array.push(lines, "")
  Array.push(lines, "## Active & Completed Plan Deviations")
  if Array.length(review.planSummaries) == 0 {
    Array.push(lines, "- None")
  } else {
    review.planSummaries->Array.forEach(ps => {
      Array.push(
        lines,
        `### ${ps.plan.name} (${planStatusToString(ps.plan.status)} — ${Int.toString(ps.doneSteps)}/${Int.toString(ps.totalSteps)} done)`,
      )
      ps.rows->Array.forEach(r => {
        let sched = r.report.scheduledDate->Option.mapOr("—", DateOnly.toString)
        Array.push(
          lines,
          `- ${r.stepTitle}: baseline ${DateOnly.toString(r.plannedDate)}, scheduled ${sched} — ${r.summary}`,
        )
      })
    })
  }

  Array.push(lines, "")
  Array.push(lines, "## Work Sessions")
  if Array.length(review.weekSessions) == 0 {
    Array.push(lines, "- None")
  } else {
    review.weekSessions->Array.forEach(s => {
      let mins = Queries.sessionDurationMinutes(s)
      let title = Map.get(taskTitleById, s.taskId)->Option.getOr(s.taskId)
      let dateStr = DateOnly.toString(DateOnly.fromLocalTimestamp(s.startedAt))
      let note = s.note->Option.mapOr("", n => ` — ${n}`)
      Array.push(lines, `- ${dateStr} · ${Int.toString(mins)}m · ${title}${note}`)
    })
  }

  Array.push(lines, "")
  Array.push(lines, "## Overdue & Blocked")
  if Array.length(review.overdueTasks) == 0 && Array.length(review.blockedTasks) == 0 {
    Array.push(lines, "- None")
  } else {
    review.overdueTasks->Array.forEach(t => Array.push(lines, `- Overdue: ${t.title}`))
    review.blockedTasks->Array.forEach(t => Array.push(lines, `- Blocked: ${t.title}`))
  }

  Array.join(lines, "\n")
}

