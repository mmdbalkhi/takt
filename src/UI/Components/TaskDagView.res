// Live Task Dependency Graph (DAG) view:
// renders all task dependencies across the workspace, highlights the critical path,
// blocked/overdue/conflict nodes, and provides explicit cascade shift previews.

open Types

type nodePos = {
  task: task,
  x: int,
  y: int,
  layer: int,
}

let nodeWidth = 204
let nodeHeight = 72
let colGap = 64
let rowGap = 24
let padX = 28
let padY = 28

let computeLayout = (
  tasks: array<task>,
  ~dependencies: array<dependency>,
): result<(array<nodePos>, int, int), domainError> =>
  Scheduling.computeTaskLayers(tasks, ~dependencies)->Result.map(layered => {
    let byLayer: Map.t<int, array<task>> = Map.make()
    let maxLayer = ref(0)
    layered->Array.forEach(((t, layer)) => {
      if layer > maxLayer.contents {
        maxLayer := layer
      }
      let bucket = switch Map.get(byLayer, layer) {
      | Some(arr) => arr
      | None =>
        let arr = []
        Map.set(byLayer, layer, arr)
        arr
      }
      Array.push(bucket, t)
    })

    let maxRows = ref(1)
    let positions = []
    for l in 0 to maxLayer.contents {
      let bucket = Map.get(byLayer, l)->Option.getOr([])
      if Array.length(bucket) > maxRows.contents {
        maxRows := Array.length(bucket)
      }
      bucket->Array.forEachWithIndex((t, rIdx) => {
        let x = padX + l * (nodeWidth + colGap)
        let y = padY + rIdx * (nodeHeight + rowGap)
        Array.push(positions, {task: t, x, y, layer: l})
      })
    }

    let svgWidth = padX * 2 + (maxLayer.contents + 1) * nodeWidth + maxLayer.contents * colGap
    let svgHeight = padY * 2 + maxRows.contents * nodeHeight + (maxRows.contents - 1) * rowGap
    (positions, svgWidth, svgHeight)
  })

@react.component
let make = (
  ~appState: AppState.t,
  ~derivationsMap: Map.t<string, taskDerivation>,
  ~busy: bool,
  ~onEditTask: task => unit,
  ~onAddDependency: (~predecessorId: string, ~successorId: string, ~lagDays: int) => unit,
  ~onCascadeShift: (~rootTaskId: string, ~shiftDays: int) => unit,
) => {
  let (projectFilterId, setProjectFilterId) = React.useState(() => (None: option<string>))
  let (connectedOnly, setConnectedOnly) = React.useState(() => true)
  let (selectedTaskId, setSelectedTaskId) = React.useState(() => (None: option<string>))
  let (shiftDaysStr, setShiftDaysStr) = React.useState(() => "2")
  let (addPredId, setAddPredId) = React.useState(() => "")
  let (addLagStr, setAddLagStr) = React.useState(() => "0")

  let sortedProjects = Queries.sortedProjects(appState)

  let projectFilteredTasks = switch projectFilterId {
  | None => appState.tasks
  | Some("__none__") => appState.tasks->Array.filter(t => Option.isNone(t.projectId))
  | Some(pid) => appState.tasks->Array.filter(t => t.projectId == Some(pid))
  }

  let projTaskIds = Set.make()
  projectFilteredTasks->Array.forEach(t => Set.add(projTaskIds, t.id))

  let scopedDeps =
    appState.dependencies->Array.filter(d =>
      Set.has(projTaskIds, d.predecessorId) && Set.has(projTaskIds, d.successorId)
    )

  let connectedIds = Set.make()
  scopedDeps->Array.forEach(d => {
    Set.add(connectedIds, d.predecessorId)
    Set.add(connectedIds, d.successorId)
  })

  let visibleTasks = connectedOnly
    ? projectFilteredTasks->Array.filter(t => Set.has(connectedIds, t.id))
    : projectFilteredTasks

  let visibleIds = Set.make()
  visibleTasks->Array.forEach(t => Set.add(visibleIds, t.id))
  let visibleDeps =
    scopedDeps->Array.filter(d =>
      Set.has(visibleIds, d.predecessorId) && Set.has(visibleIds, d.successorId)
    )

  let criticalList = Scheduling.computeCriticalPath(visibleTasks, ~dependencies=visibleDeps)
  let criticalSet = Set.make()
  criticalList->Array.forEach(id => Set.add(criticalSet, id))
  let criticalEdgeSet = Set.make()
  criticalList->Array.forEachWithIndex((id, idx) => {
    if idx < Array.length(criticalList) - 1 {
      let nextId = criticalList->Array.getUnsafe(idx + 1)
      Set.add(criticalEdgeSet, `${id}->${nextId}`)
    }
  })

  let layoutRes = computeLayout(visibleTasks, ~dependencies=visibleDeps)
  let selectedTask = selectedTaskId->Option.flatMap(id => appState.tasks->Array.find(t => t.id == id))
  let shiftDays = Int.fromString(shiftDaysStr)->Option.getOr(0)
  let cascadePreview = switch selectedTask {
  | Some(t) =>
    Scheduling.computeCascadeShift(
      appState.tasks,
      ~dependencies=appState.dependencies,
      ~rootTaskId=t.id,
      ~shiftDays,
    )
  | None => []
  }

  <>
    <div className="filter-bar">
      <div className="segmented" role="tablist" ariaLabel="Task graph scope">
        <button
          type_="button"
          role="tab"
          ariaSelected={connectedOnly}
          className={connectedOnly ? "seg-btn is-active" : "seg-btn"}
          onClick={_ => setConnectedOnly(_ => true)}
        >
          {React.string(`Connected (${Int.toString(Set.size(connectedIds))})`)}
        </button>
        <button
          type_="button"
          role="tab"
          ariaSelected={!connectedOnly}
          className={!connectedOnly ? "seg-btn is-active" : "seg-btn"}
          onClick={_ => setConnectedOnly(_ => false)}
        >
          {React.string(`All Tasks (${Int.toString(Array.length(projectFilteredTasks))})`)}
        </button>
      </div>

      <div className="filter-controls-right">
        <select
          className="project-filter-select"
          ariaLabel="Filter graph by project"
          value={projectFilterId->Option.getOr("")}
          onChange={e => {
            let v: string = ReactEvent.Form.target(e)["value"]
            setProjectFilterId(_ => String.length(v) == 0 ? None : Some(v))
          }}
        >
          <option value=""> {React.string("All projects")} </option>
          <option value="__none__"> {React.string("No project")} </option>
          {sortedProjects
          ->Array.map(p => <option key={p.id} value={p.id}> {React.string(p.name)} </option>)
          ->React.array}
        </select>

        <span className="summary-meta mono">
          {React.string(
            Array.length(criticalList) > 0
              ? `Critical path: ${Int.toString(Array.length(criticalList))} tasks`
              : "No dependency chains",
          )}
        </span>
      </div>
    </div>

    <div className="dag-legend">
      <span className="dag-legend-item">
        <span className="dag-swatch swatch-critical" />
        {React.string("Critical Path")}
      </span>
      <span className="dag-legend-item">
        <span className="dag-swatch swatch-blocked" />
        {React.string("Blocked")}
      </span>
      <span className="dag-legend-item">
        <span className="dag-swatch swatch-conflict" />
        {React.string("Overdue / Conflict")}
      </span>
      <span className="dag-legend-item">
        <span className="dag-swatch swatch-done" />
        {React.string("Done")}
      </span>
    </div>

    {if Array.length(visibleTasks) == 0 {
      <div className="list-surface">
        <div className="empty-state">
          <h3 className="empty-title"> {React.string("No task dependencies to graph")} </h3>
          <p className="empty-copy">
            {React.string("Activate a Draft plan or add predecessor dependencies inside Edit Task to inspect the live DAG and critical path.")}
          </p>
          {if connectedOnly && Array.length(projectFilteredTasks) > 0 {
            <button
              type_="button"
              className="btn btn-secondary"
              onClick={_ => setConnectedOnly(_ => false)}
            >
              {React.string("Show All Tasks")}
            </button>
          } else {
            React.null
          }}
        </div>
      </div>
    } else {
      switch layoutRes {
      | Error(err) =>
        <div className="banner banner-error" role="alert">
          <span> {React.string(`Graph validation error: ${domainErrorToString(err)}`)} </span>
        </div>
      | Ok((positions, svgWidth, svgHeight)) =>
        let posById = Map.make()
        positions->Array.forEach(p => Map.set(posById, p.task.id, p))

        <div className="dag-scroll">
          <svg
            className="dag-svg"
            width={Int.toString(svgWidth)}
            height={Int.toString(svgHeight)}
            viewBox={`0 0 ${Int.toString(svgWidth)} ${Int.toString(svgHeight)}`}
            role="img"
            ariaLabel="Live task dependency graph"
          >
            <defs>
              <marker
                id="takt-task-arrow"
                markerWidth="8"
                markerHeight="8"
                refX="7"
                refY="4"
                orient="auto"
              >
                <path d="M0,1 L7,4 L0,7 Z" fill="var(--svg-text-muted)" />
              </marker>
              <marker
                id="takt-crit-arrow"
                markerWidth="8"
                markerHeight="8"
                refX="7"
                refY="4"
                orient="auto"
              >
                <path d="M0,1 L7,4 L0,7 Z" fill="var(--accent)" />
              </marker>
            </defs>

            {visibleDeps
            ->Array.map(dep =>
              switch (Map.get(posById, dep.predecessorId), Map.get(posById, dep.successorId)) {
              | (Some(src), Some(dst)) =>
                let x1 = src.x + nodeWidth
                let y1 = src.y + nodeHeight / 2
                let x2 = dst.x - 2
                let y2 = dst.y + nodeHeight / 2
                let cx = (x1 + x2) / 2
                let isCrit = Set.has(criticalEdgeSet, `${dep.predecessorId}->${dep.successorId}`)
                let pathD = `M ${Int.toString(x1)} ${Int.toString(y1)} C ${Int.toString(cx)} ${Int.toString(y1)}, ${Int.toString(cx)} ${Int.toString(y2)}, ${Int.toString(x2)} ${Int.toString(y2)}`
                let midX = cx
                let midY = (y1 + y2) / 2 - 6
                <g key={dep.id}>
                  <path
                    d={pathD}
                    fill="none"
                    stroke={isCrit ? "var(--accent)" : "var(--svg-edge)"}
                    strokeWidth={isCrit ? "2.5" : "1.5"}
                    markerEnd={isCrit ? "url(#takt-crit-arrow)" : "url(#takt-task-arrow)"}
                  />
                  {if dep.lagDays > 0 {
                    <text
                      x={Int.toString(midX)}
                      y={Int.toString(midY)}
                      textAnchor="middle"
                      fontSize="10"
                      fill={isCrit ? "var(--accent)" : "var(--svg-text-muted)"}
                      fontFamily="JetBrains Mono, monospace"
                    >
                      {React.string(`+${Int.toString(dep.lagDays)}d`)}
                    </text>
                  } else {
                    React.null
                  }}
                </g>
              | _ => React.null
              }
            )
            ->React.array}

            {positions
            ->Array.map(pos => {
              let t = pos.task
              let drv = Map.get(derivationsMap, t.id)
              let isBlocked = drv->Option.mapOr(false, d => d.isBlocked)
              let isOverdue = drv->Option.mapOr(false, d => d.isOverdue)
              let hasConflict = drv->Option.mapOr(false, Queries.hasScheduleConflict)
              let isCrit = Set.has(criticalSet, t.id)
              let isSelected = selectedTaskId == Some(t.id)

              let (fill, stroke) = if t.status == Done {
                ("var(--status-done-bg)", "var(--status-done-border)")
              } else if isOverdue || hasConflict {
                ("var(--status-danger-bg)", "var(--status-danger-border)")
              } else if isBlocked {
                ("var(--status-progress-bg)", "var(--status-progress-border)")
              } else if isCrit {
                ("var(--accent-soft)", "var(--accent)")
              } else {
                ("var(--svg-node-bg)", "var(--svg-node-border)")
              }

              let strokeWidth = if isSelected {
                "2.5"
              } else if isCrit {
                "2"
              } else {
                "1"
              }
              let titleText =
                String.length(t.title) > 22 ? `${String.slice(t.title, ~start=0, ~end=21)}…` : t.title
              let dateStr = t.scheduledDate->Option.mapOr("Unscheduled", DateOnly.toString)
              let stateTag = if t.status == Done {
                "Done"
              } else if hasConflict {
                "Conflict"
              } else if isOverdue {
                "Overdue"
              } else if isBlocked {
                "Blocked"
              } else if isCrit {
                "Critical"
              } else {
                taskStatusLabel(t.status)
              }

              <g
                key={t.id}
                className="dag-node"
                transform={`translate(${Int.toString(pos.x)}, ${Int.toString(pos.y)})`}
                onClick={_ => setSelectedTaskId(_ => Some(t.id))}
              >
                <rect
                  width={Int.toString(nodeWidth)}
                  height={Int.toString(nodeHeight)}
                  rx="8"
                  fill={fill}
                  stroke={isSelected ? "var(--ink-primary)" : stroke}
                  strokeWidth={strokeWidth}
                />
                <text
                  x="12"
                  y="26"
                  fontSize="13"
                  fontWeight="600"
                  fill="var(--svg-text)"
                  fontFamily="Plus Jakarta Sans, sans-serif"
                >
                  {React.string(titleText)}
                </text>
                <text
                  x="12"
                  y="45"
                  fontSize="11"
                  fill="var(--ink-secondary)"
                  fontFamily="JetBrains Mono, monospace"
                >
                  {React.string(dateStr)}
                </text>
                <text
                  x="12"
                  y="61"
                  fontSize="10"
                  fill="var(--svg-text-muted)"
                  fontFamily="Plus Jakarta Sans, sans-serif"
                >
                  {React.string(
                    `${stateTag}${t.estimatedMinutes->Option.mapOr("", m => ` · ${Int.toString(m)}m`)}`,
                  )}
                </text>
              </g>
            })
            ->React.array}
          </svg>
        </div>
      }
    }}

    {switch selectedTask {
    | None => React.null
    | Some(task) =>
      let otherTasks = appState.tasks->Array.filter(t => t.id != task.id)
      <div className="editor-panel">
        <div className="editor-header">
          <div>
            <h2 className="editor-title"> {React.string(task.title)} </h2>
            <span className="summary-meta mono">
              {React.string(
                `${taskStatusLabel(task.status)} · ${task.scheduledDate->Option.mapOr("Unscheduled", DateOnly.toString)}`,
              )}
            </span>
          </div>
          <div className="task-actions">
            <button type_="button" className="btn btn-secondary" onClick={_ => onEditTask(task)}>
              {React.string("Open in Editor")}
            </button>
            <button
              type_="button"
              className="btn btn-ghost"
              onClick={_ => setSelectedTaskId(_ => None)}
            >
              {React.string("Close")}
            </button>
          </div>
        </div>

        <div className="dep-section">
          <h3 className="dep-heading"> {React.string("Cascade Shift Downstream")} </h3>
          <div className="dep-add-row">
            <span className="summary-meta"> {React.string("Shift by")} </span>
            <input
              type_="number"
              className="form-input mono step-num-input"
              ariaLabel="Cascade shift days"
              value={shiftDaysStr}
              onChange={e => {
                let v = ReactEvent.Form.target(e)["value"]
                setShiftDaysStr(_ => v)
              }}
            />
            <span className="summary-meta"> {React.string("days")} </span>
            <button
              type_="button"
              className="btn btn-ghost"
              onClick={_ => setShiftDaysStr(_ => "1")}
            >
              {React.string("+1d")}
            </button>
            <button
              type_="button"
              className="btn btn-ghost"
              onClick={_ => setShiftDaysStr(_ => "2")}
            >
              {React.string("+2d")}
            </button>
            <button
              type_="button"
              className="btn btn-ghost"
              onClick={_ => setShiftDaysStr(_ => "7")}
            >
              {React.string("+7d")}
            </button>
            <button
              type_="button"
              className="btn btn-primary"
              disabled={busy || Array.length(cascadePreview) == 0}
              onClick={_ => onCascadeShift(~rootTaskId=task.id, ~shiftDays)}
            >
              {React.string(`Apply Shift (${Int.toString(Array.length(cascadePreview))})`)}
            </button>
          </div>

          {if Array.length(cascadePreview) == 0 {
            <p className="summary-meta">
              {React.string("Schedule this task (or pick a non-zero offset) to preview downstream date shifts.")}
            </p>
          } else {
            <div className="dep-list">
              {cascadePreview
              ->Array.map(item =>
                <div key={item.task.id} className="dep-item">
                  <span>
                    {React.string(item.isRoot ? `${item.task.title} (selected)` : item.task.title)}
                  </span>
                  <span className="mono summary-meta">
                    {React.string(
                      `${DateOnly.toString(item.oldDate)} → ${DateOnly.toString(item.newDate)}`,
                    )}
                  </span>
                  <span className="summary-meta">
                    {React.string(taskStatusLabel(item.task.status))}
                  </span>
                </div>
              )
              ->React.array}
            </div>
          }}
        </div>

        {if Array.length(otherTasks) > 0 {
          <div className="dep-section">
            <h3 className="dep-heading"> {React.string("Add Predecessor Edge")} </h3>
            <div className="dep-add-row">
              <select
                className="form-select dep-select"
                ariaLabel="Predecessor task for graph edge"
                value={addPredId}
                onChange={e => {
                  let v = ReactEvent.Form.target(e)["value"]
                  setAddPredId(_ => v)
                }}
              >
                <option value=""> {React.string("Select predecessor...")} </option>
                {otherTasks
                ->Array.map(t => <option key={t.id} value={t.id}> {React.string(t.title)} </option>)
                ->React.array}
              </select>
              <input
                type_="number"
                min="0"
                className="form-input mono step-num-input"
                ariaLabel="Lag days for graph edge"
                value={addLagStr}
                onChange={e => {
                  let v = ReactEvent.Form.target(e)["value"]
                  setAddLagStr(_ => v)
                }}
              />
              <span className="summary-meta"> {React.string("lag days")} </span>
              <button
                type_="button"
                className="btn btn-secondary"
                disabled={busy || String.length(addPredId) == 0}
                onClick={_ => {
                  let lag = Int.fromString(addLagStr)->Option.getOr(0)
                  onAddDependency(~predecessorId=addPredId, ~successorId=task.id, ~lagDays=lag)
                  setAddPredId(_ => "")
                  setAddLagStr(_ => "0")
                }}
              >
                {React.string("Link Edge")}
              </button>
            </div>
          </div>
        } else {
          React.null
        }}
      </div>
    }}
  </>
}
