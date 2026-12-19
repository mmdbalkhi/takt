// Visual Plan Designer: create/edit Draft plans and steps, configure multi-parent DAG
// dependencies and day offsets, detect cycles live, render SVG DAG, and preview schedule.

open Types

type nodePos = {
  step: planStep,
  x: int,
  y: int,
  layer: int,
}

let nodeWidth = 188
let nodeHeight = 64
let colGap = 56
let rowGap = 24
let padX = 24
let padY = 24

let computeGraphLayout = (steps: array<planStep>): result<(array<nodePos>, int, int), domainError> =>
  Plan.computeStepLayers(steps)->Result.map(layered => {
    let byLayer: Map.t<int, array<planStep>> = Map.make()
    let maxLayer = ref(0)
    layered->Array.forEach(((step, layer)) => {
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
      Array.push(bucket, step)
    })

    let maxRows = ref(1)
    let positions = []
    for l in 0 to maxLayer.contents {
      let bucket = Map.get(byLayer, l)->Option.getOr([])
      if Array.length(bucket) > maxRows.contents {
        maxRows := Array.length(bucket)
      }
      bucket->Array.forEachWithIndex((step, rIdx) => {
        let x = padX + l * (nodeWidth + colGap)
        let y = padY + rIdx * (nodeHeight + rowGap)
        Array.push(positions, {step, x, y, layer: l})
      })
    }

    let svgWidth = padX * 2 + (maxLayer.contents + 1) * nodeWidth + maxLayer.contents * colGap
    let svgHeight = padY * 2 + maxRows.contents * nodeHeight + (maxRows.contents - 1) * rowGap
    (positions, svgWidth, svgHeight)
  })

let makeDraftStep = (~id: string, ~sortOrder: int): planStep => {
  id,
  title: "",
  description: "",
  estimatedMinutes: Some(30),
  priority: Medium,
  predecessorIds: [],
  dayOffset: 0,
  sortOrder,
}

@react.component
let make = (
  ~appState: AppState.t,
  ~plans: array<plan>,
  ~projects: array<project>,
  ~today: dateOnly,
  ~busy: bool,
  ~onCreatePlan: (~name: string, ~description: string, ~projectId: option<string>, ~onCreated: plan => unit) => unit,
  ~onSaveDraftPlan: (~planId: string, ~name: string, ~description: string, ~projectId: option<string>, ~steps: array<planStep>, ~onSaved: unit => unit) => unit,
  ~onActivatePlan: (~planId: string, ~startDate: dateOnly, ~onActivated: unit => unit) => unit,
  ~onTransitionPlanStatus: (~planId: string, ~nextStatus: planStatus) => unit,
  ~onClonePlan: (~planId: string, ~onCloned: plan => unit) => unit,
  ~onDeletePlan: (~planId: string, ~onDeleted: unit => unit) => unit,
  ~onEditTask: task => unit,
) => {
  let (selectedPlanId, setSelectedPlanId) = React.useState(() =>
    plans->Array.get(0)->Option.map(p => p.id)
  )
  let (creatingNew, setCreatingNew) = React.useState(() => false)
  let (newName, setNewName) = React.useState(() => "")
  let (newDesc, setNewDesc) = React.useState(() => "")
  let (newProjId, setNewProjId) = React.useState(() => "")

  let selectedPlan =
    selectedPlanId->Option.flatMap(id => plans->Array.find(p => p.id == id))

  let (draftName, setDraftName) = React.useState(() => "")
  let (draftDesc, setDraftDesc) = React.useState(() => "")
  let (draftProjId, setDraftProjId) = React.useState(() => "")
  let (draftSteps, setDraftSteps) = React.useState(() => ([]: array<planStep>))
  let (previewStartStr, setPreviewStartStr) = React.useState(() => DateOnly.toString(today))
  let (confirmDeleteId, setConfirmDeleteId) = React.useState(() => (None: option<string>))
  let (confirmActivateId, setConfirmActivateId) = React.useState(() => (None: option<string>))
  let (stepDirty, setStepDirty) = React.useState(() => false)
  let (linkingSourceId, setLinkingSourceId) = React.useState(() => (None: option<string>))
  let (edgeError, setEdgeError) = React.useState(() => (None: option<string>))

  React.useEffect1(() => {
    switch selectedPlan {
    | Some(p) =>
      setDraftName(_ => p.name)
      setDraftDesc(_ => p.description)
      setDraftProjId(_ => p.projectId->Option.getOr(""))
      setDraftSteps(_ => p.steps)
      setStepDirty(_ => false)
      setConfirmActivateId(_ => None)
      setConfirmDeleteId(_ => None)
      setLinkingSourceId(_ => None)
      setEdgeError(_ => None)
      switch p.baseline {
      | Some(bl) => setPreviewStartStr(_ => DateOnly.toString(bl.startDate))
      | None => ()
      }
    | None => ()
    }
    None
  }, [selectedPlanId])

  let handleCreateSubmit = (evt: ReactEvent.Form.t) => {
    ReactEvent.Form.preventDefault(evt)
    let pid = String.length(String.trim(newProjId)) == 0 ? None : Some(newProjId)
    onCreatePlan(~name=newName, ~description=newDesc, ~projectId=pid, ~onCreated=created => {
      setSelectedPlanId(_ => Some(created.id))
      setDraftName(_ => created.name)
      setDraftDesc(_ => created.description)
      setDraftProjId(_ => created.projectId->Option.getOr(""))
      setDraftSteps(_ => created.steps)
      setCreatingNew(_ => false)
      setNewName(_ => "")
      setNewDesc(_ => "")
      setNewProjId(_ => "")
      setStepDirty(_ => false)
    })
  }

  let updateStep = (stepId: string, updater: planStep => planStep) => {
    setDraftSteps(prev => prev->Array.map(s => s.id == stepId ? updater(s) : s))
    setStepDirty(_ => true)
  }

  let removeStep = (stepId: string) => {
    setDraftSteps(prev =>
      prev
      ->Array.filter(s => s.id != stepId)
      ->Array.mapWithIndex((s, i) => {
        ...s,
        sortOrder: i,
        predecessorIds: s.predecessorIds->Array.filter(pid => pid != stepId),
      })
    )
    setStepDirty(_ => true)
  }

  let addStep = () => {
    let id = Browser.generateId()
    setDraftSteps(prev => Array.concat(prev, [makeDraftStep(~id, ~sortOrder=Array.length(prev))]))
    setStepDirty(_ => true)
  }

  let togglePredecessor = (stepId: string, predId: string) => {
    setEdgeError(_ => None)
    updateStep(stepId, s => {
      let exists = s.predecessorIds->Array.some(id => id == predId)
      let nextPreds = exists
        ? s.predecessorIds->Array.filter(id => id != predId)
        : Array.concat(s.predecessorIds, [predId])
      {...s, predecessorIds: nextPreds}
    })
  }

  let tryLinkEdgeOnCanvas = (sourceId: string, targetId: string) => {
    if sourceId == targetId {
      setLinkingSourceId(_ => None)
    } else {
      let candidateSteps = draftSteps->Array.map(s =>
        if s.id == targetId {
          let exists = s.predecessorIds->Array.some(id => id == sourceId)
          exists ? s : {...s, predecessorIds: Array.concat(s.predecessorIds, [sourceId])}
        } else {
          s
        }
      )
      switch Plan.computeStepLayers(candidateSteps) {
      | Error(err) =>
        setEdgeError(_ => Some(`Cannot link edge: ${domainErrorToString(err)}`))
        setLinkingSourceId(_ => None)
      | Ok(_) =>
        setEdgeError(_ => None)
        setDraftSteps(_ => candidateSteps)
        setStepDirty(_ => true)
        setLinkingSourceId(_ => None)
      }
    }
  }

  let previewStart = DateOnly.fromString(previewStartStr)->Result.getOr(today)
  let previewPlan: plan = {
    id: selectedPlanId->Option.getOr("preview"),
    projectId: String.length(draftProjId) == 0 ? None : Some(draftProjId),
    name: draftName,
    description: draftDesc,
    status: Draft,
    steps: draftSteps,
    baseline: None,
    createdAt: 0.0,
    activatedAt: None,
  }

  let scheduleRes = Plan.calculateSchedule(previewPlan, ~startDate=previewStart)
  let layoutRes = computeGraphLayout(draftSteps)

  let plannedById = Map.make()
  switch scheduleRes {
  | Ok(entries) => entries->Array.forEach(e => Map.set(plannedById, e.stepId, e.plannedDate))
  | Error(_) => ()
  }

  let renderDagSvg = (~editable: bool) =>
    switch layoutRes {
    | Error(err) =>
      <div className="banner banner-error" role="alert">
        <span> {React.string(`DAG validation error: ${domainErrorToString(err)}`)} </span>
      </div>
    | Ok((positions, svgWidth, svgHeight)) =>
      let posById = Map.make()
      positions->Array.forEach(pos => Map.set(posById, pos.step.id, pos))

      <>
        {switch edgeError {
        | Some(msg) =>
          <div className="banner banner-error" role="alert">
            <span> {React.string(msg)} </span>
            <button type_="button" className="btn btn-ghost" onClick={_ => setEdgeError(_ => None)}>
              {React.string("Dismiss")}
            </button>
          </div>
        | None => React.null
        }}
        {if editable {
          <div className="dag-hint-row">
            <span className="summary-meta">
              {switch linkingSourceId {
              | Some(srcId) =>
                let srcTitle =
                  draftSteps
                  ->Array.find(s => s.id == srcId)
                  ->Option.mapOr("step", s =>
                    String.length(String.trim(s.title)) == 0 ? "Untitled step" : s.title
                  )
                React.string(`Linking from "${srcTitle}" — click a target node to connect, or click Cancel.`)
              | None =>
                React.string("Tip: click the right connector dot on any node to draw a dependency edge directly.")
              }}
            </span>
            {if Option.isSome(linkingSourceId) {
              <button
                type_="button"
                className="btn btn-ghost"
                onClick={_ => setLinkingSourceId(_ => None)}
              >
                {React.string("Cancel Link")}
              </button>
            } else {
              React.null
            }}
          </div>
        } else {
          React.null
        }}

      <div className="dag-scroll">
        <svg
          className="dag-svg"
          width={Int.toString(svgWidth)}
          height={Int.toString(svgHeight)}
          viewBox={`0 0 ${Int.toString(svgWidth)} ${Int.toString(svgHeight)}`}
          role="img"
          ariaLabel="Plan dependency graph"
        >
          <defs>
            <marker
              id="takt-arrow"
              markerWidth="8"
              markerHeight="8"
              refX="7"
              refY="4"
              orient="auto"
            >
              <path d="M0,1 L7,4 L0,7 Z" fill="var(--svg-text-muted)" />
            </marker>
          </defs>

          {positions
          ->Array.map(target =>
            target.step.predecessorIds
            ->Array.map(predId =>
              switch Map.get(posById, predId) {
              | None => React.null
              | Some(src) =>
                let x1 = src.x + nodeWidth
                let y1 = src.y + nodeHeight / 2
                let x2 = target.x - 2
                let y2 = target.y + nodeHeight / 2
                let cx = (x1 + x2) / 2
                let d = `M ${Int.toString(x1)} ${Int.toString(y1)} C ${Int.toString(cx)} ${Int.toString(y1)}, ${Int.toString(cx)} ${Int.toString(y2)}, ${Int.toString(x2)} ${Int.toString(y2)}`
                <path
                  key={`${predId}->${target.step.id}`}
                  d={d}
                  fill="none"
                  stroke="var(--svg-edge)"
                  strokeWidth="1.5"
                  markerEnd="url(#takt-arrow)"
                />
              }
            )
            ->React.array
          )
          ->React.array}

          {positions
          ->Array.map(pos => {
            let titleText =
              String.length(String.trim(pos.step.title)) == 0
                ? "Untitled step"
                : String.slice(pos.step.title, ~start=0, ~end=22)
            let plannedStr =
              Map.get(plannedById, pos.step.id)->Option.mapOr("—", DateOnly.toString)
            let subtitle = `+${Int.toString(pos.step.dayOffset)}d · ${plannedStr}`

            let isSource = linkingSourceId == Some(pos.step.id)
            let isTargetCandidate =
              editable && Option.isSome(linkingSourceId) && linkingSourceId != Some(pos.step.id)

            <g
              key={pos.step.id}
              className={editable ? "dag-node" : ""}
              transform={`translate(${Int.toString(pos.x)}, ${Int.toString(pos.y)})`}
              onClick={_ =>
                switch linkingSourceId {
                | Some(srcId) if editable => tryLinkEdgeOnCanvas(srcId, pos.step.id)
                | _ => ()
                }
              }
            >
              <rect
                width={Int.toString(nodeWidth)}
                height={Int.toString(nodeHeight)}
                rx="8"
                fill={isSource ? "var(--accent-soft)" : "var(--svg-node-bg)"}
                stroke={isSource ? "var(--accent)" : isTargetCandidate ? "var(--status-done)" : "var(--svg-node-border)"}
                strokeWidth={isSource || isTargetCandidate ? "2" : "1"}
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
                y="46"
                fontSize="11"
                fill="var(--svg-text-muted)"
                fontFamily="JetBrains Mono, monospace"
              >
                {React.string(subtitle)}
              </text>
              {if editable {
                <circle
                  cx={Int.toString(nodeWidth)}
                  cy={Int.toString(nodeHeight / 2)}
                  r="6"
                  fill={isSource ? "var(--accent)" : "var(--svg-node-bg)"}
                  stroke="var(--accent)"
                  strokeWidth="1.5"
                  className="dag-port"
                  onClick={e => {
                    ReactEvent.Mouse.stopPropagation(e)
                    setLinkingSourceId(prev =>
                      prev == Some(pos.step.id) ? None : Some(pos.step.id)
                    )
                  }}
                />
              } else {
                React.null
              }}
            </g>
          })
          ->React.array}
        </svg>
      </div>
      </>
    }

  <>
    <div className="filter-bar">
      <span className="summary-meta tabular">
        {React.string(`${Int.toString(Array.length(plans))} plan(s)`)}
      </span>
      <button
        type_="button"
        className="btn btn-secondary"
        disabled={busy}
        onClick={_ => setCreatingNew(prev => !prev)}
      >
        {React.string(creatingNew ? "Close" : "New Draft Plan")}
      </button>
    </div>

    {if creatingNew {
      <form className="editor-panel" onSubmit={handleCreateSubmit}>
        <div className="editor-header">
          <h2 className="editor-title"> {React.string("New Draft Plan")} </h2>
        </div>
        <div className="form-grid">
          <div className="form-field">
            <label className="form-label" htmlFor="new-plan-name">
              {React.string("Plan name")}
            </label>
            <input
              id="new-plan-name"
              className="form-input"
              type_="text"
              required={true}
              autoFocus={true}
              placeholder="e.g. v1.0 Release Checklist"
              value={newName}
              onChange={e => {
                let v = ReactEvent.Form.target(e)["value"]
                setNewName(_ => v)
              }}
            />
          </div>
          <div className="form-field">
            <label className="form-label" htmlFor="new-plan-project">
              {React.string("Project (optional)")}
            </label>
            <select
              id="new-plan-project"
              className="form-select"
              value={newProjId}
              onChange={e => {
                let v = ReactEvent.Form.target(e)["value"]
                setNewProjId(_ => v)
              }}
            >
              <option value=""> {React.string("No project")} </option>
              {projects
              ->Array.filter(p => !p.archived)
              ->Array.map(p => <option key={p.id} value={p.id}> {React.string(p.name)} </option>)
              ->React.array}
            </select>
          </div>
          <div className="form-field form-field-full">
            <label className="form-label" htmlFor="new-plan-desc">
              {React.string("Description")}
            </label>
            <input
              id="new-plan-desc"
              className="form-input"
              type_="text"
              placeholder="Reusable schedule template with DAG step dependencies"
              value={newDesc}
              onChange={e => {
                let v = ReactEvent.Form.target(e)["value"]
                setNewDesc(_ => v)
              }}
            />
          </div>
        </div>
        <div className="form-actions">
          <button
            type_="button"
            className="btn btn-secondary"
            onClick={_ => setCreatingNew(_ => false)}
          >
            {React.string("Cancel")}
          </button>
          <button type_="submit" className="btn btn-primary" disabled={busy}>
            {React.string("Create Plan")}
          </button>
        </div>
      </form>
    } else {
      React.null
    }}

    {if Array.length(plans) == 0 {
      <div className="list-surface">
        <div className="empty-state">
          <h3 className="empty-title"> {React.string("No plans yet")} </h3>
          <p className="empty-copy">
            {React.string("Create a Draft plan to design multi-step DAG dependencies, check for cycles, and preview scheduled dates.")}
          </p>
          <button type_="button" className="btn btn-primary" onClick={_ => setCreatingNew(_ => true)}>
            {React.string("Create First Plan")}
          </button>
        </div>
      </div>
    } else {
      <div className="plan-layout">
        <aside className="plan-sidebar">
          {plans
          ->Array.map(p => {
            let active = selectedPlanId == Some(p.id)
            <button
              key={p.id}
              type_="button"
              className={active ? "plan-list-item is-active" : "plan-list-item"}
              onClick={_ => {
                setSelectedPlanId(_ => Some(p.id))
                setConfirmDeleteId(_ => None)
              }}
            >
              <span className="plan-list-name"> {React.string(p.name)} </span>
              <span className="plan-list-meta tabular">
                {React.string(
                  `${planStatusToString(p.status)} · ${Int.toString(Array.length(p.steps))} steps`,
                )}
              </span>
            </button>
          })
          ->React.array}
        </aside>

        <section className="plan-editor-main">
          {switch selectedPlan {
          | None =>
            <div className="list-surface">
              <div className="empty-state">
                <p className="empty-copy"> {React.string("Select a plan to edit its steps.")} </p>
              </div>
            </div>
          | Some(plan) =>
            let isEditable = plan.status == Draft
            let isConfirmingDel = confirmDeleteId == Some(plan.id)
            let isConfirmingActivate = confirmActivateId == Some(plan.id)
            let canActivate = isEditable && !stepDirty && Result.isOk(scheduleRes)
            let statusMeta = switch (plan.status, plan.baseline) {
            | (Draft, _) => "Draft · Editable until activated"
            | (st, Some(bl)) =>
              `${planStatusToString(st)} · Baseline locked from ${DateOnly.toString(bl.startDate)}`
            | (st, None) => planStatusToString(st)
            }

            <>
              <div className="editor-panel">
                <div className="editor-header">
                  <div>
                    <h2 className="editor-title"> {React.string(plan.name)} </h2>
                    <span className="summary-meta"> {React.string(statusMeta)} </span>
                  </div>

                  <div className="task-actions">
                    {if isConfirmingDel {
                      <div className="confirm-inline">
                        <span className="confirm-text"> {React.string("Delete plan?")} </span>
                        <button
                          type_="button"
                          className="btn btn-danger-ghost"
                          disabled={busy}
                          onClick={_ =>
                            onDeletePlan(~planId=plan.id, ~onDeleted=() => {
                              setConfirmDeleteId(_ => None)
                              let remaining = plans->Array.filter(x => x.id != plan.id)
                              setSelectedPlanId(_ => remaining->Array.get(0)->Option.map(x => x.id))
                            })
                          }
                        >
                          {React.string("Confirm")}
                        </button>
                        <button
                          type_="button"
                          className="btn btn-ghost"
                          onClick={_ => setConfirmDeleteId(_ => None)}
                        >
                          {React.string("Cancel")}
                        </button>
                      </div>
                    } else if isConfirmingActivate {
                      <div className="confirm-inline">
                        <span className="summary-meta mono">
                          {React.string(
                            `Lock ${Int.toString(Array.length(plan.steps))} steps from ${DateOnly.toString(previewStart)}?`,
                          )}
                        </span>
                        <button
                          type_="button"
                          className="btn btn-primary"
                          disabled={busy}
                          onClick={_ =>
                            onActivatePlan(~planId=plan.id, ~startDate=previewStart, ~onActivated=() =>
                              setConfirmActivateId(_ => None)
                            )
                          }
                        >
                          {React.string("Confirm Activate")}
                        </button>
                        <button
                          type_="button"
                          className="btn btn-ghost"
                          onClick={_ => setConfirmActivateId(_ => None)}
                        >
                          {React.string("Cancel")}
                        </button>
                      </div>
                    } else {
                      <>
                        {if isEditable {
                          <>
                            <button
                              type_="button"
                              className="btn btn-secondary"
                              disabled={busy || !stepDirty}
                              onClick={_ => {
                                let pid =
                                  String.length(String.trim(draftProjId)) == 0
                                    ? None
                                    : Some(draftProjId)
                                onSaveDraftPlan(
                                  ~planId=plan.id,
                                  ~name=draftName,
                                  ~description=draftDesc,
                                  ~projectId=pid,
                                  ~steps=draftSteps,
                                  ~onSaved=() => setStepDirty(_ => false),
                                )
                              }}
                            >
                              {React.string(stepDirty ? "Save Draft" : "Saved")}
                            </button>
                            <button
                              type_="button"
                              className="btn btn-primary"
                              disabled={busy || !canActivate}
                              title={stepDirty
                                ? "Save draft changes before activating"
                                : "Lock baseline and create tasks"}
                              onClick={_ => setConfirmActivateId(_ => Some(plan.id))}
                            >
                              {React.string("Activate Plan")}
                            </button>
                          </>
                        } else if plan.status == Active {
                          <>
                            <button
                              type_="button"
                              className="btn btn-secondary"
                              disabled={busy}
                              onClick={_ =>
                                onTransitionPlanStatus(~planId=plan.id, ~nextStatus=Completed)
                              }
                            >
                              {React.string("Mark Completed")}
                            </button>
                            <button
                              type_="button"
                              className="btn btn-ghost"
                              disabled={busy}
                              onClick={_ =>
                                onTransitionPlanStatus(~planId=plan.id, ~nextStatus=Archived)
                              }
                            >
                              {React.string("Archive")}
                            </button>
                          </>
                        } else if plan.status == Completed {
                          <button
                            type_="button"
                            className="btn btn-ghost"
                            disabled={busy}
                            onClick={_ =>
                              onTransitionPlanStatus(~planId=plan.id, ~nextStatus=Archived)
                            }
                          >
                            {React.string("Archive")}
                          </button>
                        } else {
                          React.null
                        }}
                        <button
                          type_="button"
                          className="btn btn-secondary"
                          disabled={busy}
                          onClick={_ =>
                            onClonePlan(~planId=plan.id, ~onCloned=cloned => {
                              setSelectedPlanId(_ => Some(cloned.id))
                              setConfirmDeleteId(_ => None)
                              setConfirmActivateId(_ => None)
                            })
                          }
                        >
                          {React.string("Duplicate as Draft")}
                        </button>
                        <button
                          type_="button"
                          className="btn btn-danger-ghost"
                          disabled={busy}
                          onClick={_ => setConfirmDeleteId(_ => Some(plan.id))}
                        >
                          {React.string("Delete")}
                        </button>
                      </>
                    }}
                  </div>
                </div>

                <div className="form-grid">
                  <div className="form-field">
                    <label className="form-label" htmlFor="edit-plan-name">
                      {React.string("Plan name")}
                    </label>
                    <input
                      id="edit-plan-name"
                      className="form-input"
                      type_="text"
                      disabled={!isEditable}
                      value={draftName}
                      onChange={e => {
                        let v = ReactEvent.Form.target(e)["value"]
                        setDraftName(_ => v)
                        setStepDirty(_ => true)
                      }}
                    />
                  </div>
                  <div className="form-field">
                    <label className="form-label" htmlFor="edit-plan-project">
                      {React.string("Project")}
                    </label>
                    <select
                      id="edit-plan-project"
                      className="form-select"
                      disabled={!isEditable}
                      value={draftProjId}
                      onChange={e => {
                        let v = ReactEvent.Form.target(e)["value"]
                        setDraftProjId(_ => v)
                        setStepDirty(_ => true)
                      }}
                    >
                      <option value=""> {React.string("No project")} </option>
                      {projects
                      ->Array.filter(p => !p.archived || p.id == draftProjId)
                      ->Array.map(p =>
                        <option key={p.id} value={p.id}> {React.string(p.name)} </option>
                      )
                      ->React.array}
                    </select>
                  </div>
                  <div className="form-field form-field-full">
                    <label className="form-label" htmlFor="edit-plan-desc">
                      {React.string("Description")}
                    </label>
                    <input
                      id="edit-plan-desc"
                      className="form-input"
                      type_="text"
                      disabled={!isEditable}
                      value={draftDesc}
                      onChange={e => {
                        let v = ReactEvent.Form.target(e)["value"]
                        setDraftDesc(_ => v)
                        setStepDirty(_ => true)
                      }}
                    />
                  </div>
                </div>
              </div>

              <div className="section-heading-row">
                <h3 className="section-heading"> {React.string("Steps & Dependencies")} </h3>
                {if isEditable {
                  <button type_="button" className="btn btn-secondary" onClick={_ => addStep()}>
                    {React.string("Add Step")}
                  </button>
                } else {
                  React.null
                }}
              </div>

              {if Array.length(draftSteps) == 0 {
                <div className="list-surface">
                  <div className="empty-state">
                    <p className="empty-copy">
                      {React.string("Add at least one step to build the dependency graph and preview dates.")}
                    </p>
                  </div>
                </div>
              } else {
                <div className="list-surface">
                  {draftSteps
                  ->Array.mapWithIndex((step, idx) => {
                    let otherSteps = draftSteps->Array.filter(s => s.id != step.id)
                    <div key={step.id} className="step-row">
                      <div className="step-row-head">
                        <span className="step-index mono">
                          {React.string(`${Int.toString(idx + 1)}.`)}
                        </span>
                        <input
                          type_="text"
                          className="form-input step-title-input"
                          placeholder="Step title"
                          disabled={!isEditable}
                          value={step.title}
                          onChange={e => {
                            let v = ReactEvent.Form.target(e)["value"]
                            updateStep(step.id, s => {...s, title: v})
                          }}
                        />
                        <label className="step-inline-field">
                          <span className="summary-meta"> {React.string("Offset (d)")} </span>
                          <input
                            type_="number"
                            min="0"
                            className="form-input mono step-num-input"
                            disabled={!isEditable}
                            value={Int.toString(step.dayOffset)}
                            onChange={e => {
                              let raw: string = ReactEvent.Form.target(e)["value"]
                              let parsed = Int.fromString(raw)->Option.getOr(0)
                              updateStep(step.id, s => {...s, dayOffset: parsed < 0 ? 0 : parsed})
                            }}
                          />
                        </label>
                        <select
                          className="status-select"
                          disabled={!isEditable}
                          value={priorityToString(step.priority)}
                          onChange={e => {
                            let raw = ReactEvent.Form.target(e)["value"]
                            switch priorityFromString(raw) {
                            | Ok(pr) => updateStep(step.id, s => {...s, priority: pr})
                            | Error(_) => ()
                            }
                          }}
                        >
                          <option value="Low"> {React.string("Low")} </option>
                          <option value="Medium"> {React.string("Medium")} </option>
                          <option value="High"> {React.string("High")} </option>
                          <option value="Urgent"> {React.string("Urgent")} </option>
                        </select>
                        {if isEditable {
                          <button
                            type_="button"
                            className="btn btn-danger-ghost"
                            onClick={_ => removeStep(step.id)}
                          >
                            {React.string("Remove")}
                          </button>
                        } else {
                          React.null
                        }}
                      </div>

                      {if Array.length(otherSteps) > 0 {
                        <div className="step-preds">
                          <span className="summary-meta"> {React.string("Depends on:")} </span>
                          {otherSteps
                          ->Array.map(candidate => {
                            let checked = step.predecessorIds->Array.some(id => id == candidate.id)
                            let label =
                              String.length(String.trim(candidate.title)) == 0
                                ? `Step ${Int.toString(candidate.sortOrder + 1)}`
                                : candidate.title
                            <label key={candidate.id} className="pred-checkbox">
                              <input
                                type_="checkbox"
                                checked={checked}
                                disabled={!isEditable}
                                onChange={_ => togglePredecessor(step.id, candidate.id)}
                              />
                              <span> {React.string(label)} </span>
                            </label>
                          })
                          ->React.array}
                        </div>
                      } else {
                        React.null
                      }}
                    </div>
                  })
                  ->React.array}
                </div>
              }}

              <div className="section-heading-row">
                <h3 className="section-heading">
                  {React.string(
                    isEditable
                      ? "Dependency Graph & Schedule Preview"
                      : "Immutable Baseline vs. Actual Progress",
                  )}
                </h3>
                {if isEditable {
                  <label className="step-inline-field">
                    <span className="summary-meta"> {React.string("Start / activation date")} </span>
                    <input
                      type_="date"
                      className="quick-add-date"
                      value={previewStartStr}
                      onChange={e => {
                        let v = ReactEvent.Form.target(e)["value"]
                        setPreviewStartStr(_ => v)
                      }}
                    />
                  </label>
                } else {
                  switch plan.baseline {
                  | Some(bl) =>
                    <span className="summary-meta mono">
                      {React.string(`Baseline start ${DateOnly.toString(bl.startDate)}`)}
                    </span>
                  | None => React.null
                  }
                }}
              </div>

              {if isEditable {
                <>
                  {if Array.length(draftSteps) > 0 {
                    renderDagSvg(~editable=true)
                  } else {
                    React.null
                  }}

                  {switch scheduleRes {
                  | Ok(entries) if Array.length(entries) > 0 =>
                    <div className="list-surface">
                      <div className="preview-table-head">
                        <span> {React.string("Step")} </span>
                        <span> {React.string("Predecessors")} </span>
                        <span className="mono"> {React.string("Offset")} </span>
                        <span className="mono"> {React.string("Calculated date")} </span>
                      </div>
                      {entries
                      ->Array.map(entry => {
                        switch draftSteps->Array.find(s => s.id == entry.stepId) {
                        | None => React.null
                        | Some(s) =>
                          let predNames =
                            s.predecessorIds->Array.map(pid =>
                              draftSteps
                              ->Array.find(x => x.id == pid)
                              ->Option.mapOr(pid, x =>
                                String.length(String.trim(x.title)) == 0 ? "Untitled" : x.title
                              )
                            )
                          <div key={entry.stepId} className="preview-table-row">
                            <span className="event-type">
                              {React.string(
                                String.length(String.trim(s.title)) == 0 ? "Untitled step" : s.title,
                              )}
                            </span>
                            <span className="event-meta">
                              {React.string(
                                Array.length(predNames) == 0
                                  ? "None (root)"
                                  : Array.join(predNames, ", "),
                              )}
                            </span>
                            <span className="mono">
                              {React.string(`+${Int.toString(s.dayOffset)}d`)}
                            </span>
                            <span className="mono">
                              {React.string(DateOnly.toString(entry.plannedDate))}
                            </span>
                          </div>
                        }
                      })
                      ->React.array}
                    </div>
                  | _ => React.null
                  }}
                </>
              } else {
                <>
                  {if Array.length(draftSteps) > 0 {
                    renderDagSvg(~editable=false)
                  } else {
                    React.null
                  }}

                  {switch Queries.buildPlanReviewSummary(appState, plan) {
                  | None => React.null
                  | Some(summary) =>
                    <div className="list-surface">
                      <div className="deviation-summary-bar">
                        <span className="summary-meta tabular">
                          {React.string(
                            `${Int.toString(summary.doneSteps)}/${Int.toString(summary.totalSteps)} completed · ${Int.toString(summary.shiftedSteps)} shifted · ${Int.toString(summary.overdueSteps)} overdue`,
                          )}
                        </span>
                      </div>
                      <div className="deviation-table-head">
                        <span> {React.string("Step / Task")} </span>
                        <span className="mono"> {React.string("Baseline")} </span>
                        <span className="mono"> {React.string("Scheduled")} </span>
                        <span> {React.string("Status")} </span>
                        <span> {React.string("Deviation")} </span>
                      </div>
                      {summary.rows
                      ->Array.map(row => {
                        let devClass = switch (row.report.overdueDays, row.report.scheduleShiftDays, row.report.completionShiftDays) {
                        | (Some(d), _, _) if d > 0 => "meta-overdue"
                        | (_, _, Some(d)) if d > 0 => "meta-progress"
                        | (_, _, Some(d)) if d <= 0 => "meta-done"
                        | (_, Some(d), _) if d != 0 => "meta-progress"
                        | _ => "summary-meta"
                        }
                        <div key={row.stepId} className="deviation-table-row">
                          <span>
                            {switch row.task {
                            | Some(t) =>
                              <button
                                type_="button"
                                className="inline-link-btn"
                                onClick={_ => onEditTask(t)}
                              >
                                {React.string(t.title)}
                              </button>
                            | None =>
                              <span className="event-type"> {React.string(row.stepTitle)} </span>
                            }}
                          </span>
                          <span className="mono">
                            {React.string(DateOnly.toString(row.plannedDate))}
                          </span>
                          <span className="mono">
                            {React.string(
                              row.report.scheduledDate->Option.mapOr("—", DateOnly.toString),
                            )}
                          </span>
                          <span className="summary-meta">
                            {React.string(
                              row.task->Option.mapOr("Removed", t => taskStatusLabel(t.status)),
                            )}
                          </span>
                          <span className={devClass}> {React.string(row.summary)} </span>
                        </div>
                      })
                      ->React.array}
                    </div>
                  }}
                </>
              }}
            </>
          }}
        </section>
      </div>
    }}
  </>
}
