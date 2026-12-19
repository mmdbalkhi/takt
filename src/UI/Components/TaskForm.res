// Task creation and editing form component.

open Types

type formValues = {
  title: string,
  description: string,
  projectId: string,
  status: taskStatus,
  priority: priority,
  scheduledDate: string,
  dueDate: string,
  estimatedMinutes: string,
  tagsText: string,
  checklist: array<checklistItem>,
  recurrence: recurrenceRule,
}

let valuesFromTask = (task: task): formValues => {
  title: task.title,
  description: task.description,
  projectId: task.projectId->Option.getOr(""),
  status: task.status,
  priority: task.priority,
  scheduledDate: task.scheduledDate->Option.mapOr("", DateOnly.toString),
  dueDate: task.dueDate->Option.mapOr("", DateOnly.toString),
  estimatedMinutes: task.estimatedMinutes->Option.mapOr("", m => Int.toString(m)),
  tagsText: Array.join(task.tags, ", "),
  checklist: task.checklist,
  recurrence: task.recurrence,
}

let emptyValues = (
  ~defaultStatus: taskStatus,
  ~defaultDate: string="",
  ~defaultProjectId: string="",
): formValues => {
  title: "",
  description: "",
  projectId: defaultProjectId,
  status: defaultStatus,
  priority: Medium,
  scheduledDate: defaultDate,
  dueDate: "",
  estimatedMinutes: "",
  tagsText: "",
  checklist: [],
  recurrence: NoRepeat,
}

@react.component
let make = (
  ~heading: string,
  ~submitLabel: string,
  ~initialValues: formValues,
  ~projects: array<project>,
  ~editingTask: option<task>,
  ~allTasks: array<task>=[],
  ~dependencies: array<dependency>=[],
  ~workSessions: array<workSession>=[],
  ~deviation: option<deviationReport>,
  ~loggedMinutes: int=0,
  ~onAddDependency: option<(~predecessorId: string, ~successorId: string, ~lagDays: int) => unit>,
  ~onRemoveDependency: option<string => unit>,
  ~onLogWorkSession: option<(~taskId: string, ~minutes: int, ~dateStr: string, ~note: string) => unit>,
  ~onDeleteWorkSession: option<string => unit>,
  ~onStartGlobalFocus: option<(~task: task, ~mode: timerMode, ~targetMinutes: int) => unit>,
  ~onCascadeShift: option<(~rootTaskId: string, ~shiftDays: int) => unit>,
  ~busy: bool,
  ~onSubmit: formValues => unit,
  ~onCancel: unit => unit,
) => {
  let editingTaskId = editingTask->Option.map(t => t.id)
  let (values, setValues) = React.useState(() => initialValues)
  let (newChecklistTitle, setNewChecklistTitle) = React.useState(() => "")
  let (depPredId, setDepPredId) = React.useState(() => "")
  let (depLagStr, setDepLagStr) = React.useState(() => "0")
  let (shiftDaysStr, setShiftDaysStr) = React.useState(() => "2")
  let (sessionDateStr, setSessionDateStr) = React.useState(() =>
    DateOnly.toString(Browser.localToday())
  )
  let (sessionMinutesStr, setSessionMinutesStr) = React.useState(() => "30")
  let (sessionNote, setSessionNote) = React.useState(() => "")

  React.useEffect1(() => {
    setValues(_ => initialValues)
    setNewChecklistTitle(_ => "")
    setDepPredId(_ => "")
    setDepLagStr(_ => "0")
    setShiftDaysStr(_ => "2")
    setSessionMinutesStr(_ => "30")
    setSessionNote(_ => "")
    None
  }, [
    editingTaskId->Option.getOr("__new__"),
    initialValues.title,
    initialValues.scheduledDate,
    initialValues.dueDate,
    initialValues.projectId,
  ])

  let handleSubmit = (evt: ReactEvent.Form.t) => {
    ReactEvent.Form.preventDefault(evt)
    onSubmit(values)
  }

  let addChecklistItem = () => {
    let trimmed = String.trim(newChecklistTitle)
    if String.length(trimmed) > 0 {
      let item: checklistItem = {
        id: Browser.generateId(),
        title: trimmed,
        done: false,
      }
      setValues(prev => {...prev, checklist: Array.concat(prev.checklist, [item])})
      setNewChecklistTitle(_ => "")
    }
  }

  let toggleChecklistItem = (id: string) => {
    setValues(prev => {
      ...prev,
      checklist: prev.checklist->Array.map(item =>
        item.id == id ? {...item, done: !item.done} : item
      ),
    })
  }

  let removeChecklistItem = (id: string) => {
    setValues(prev => {
      ...prev,
      checklist: prev.checklist->Array.filter(item => item.id != id),
    })
  }

  let statusValue = taskStatusToString(values.status)
  let priorityValue = priorityToString(values.priority)
  let recurrenceValue = recurrenceToString(values.recurrence)
  let checklistDone = values.checklist->Array.filter(c => c.done)->Array.length
  let checklistTotal = Array.length(values.checklist)

  let shiftDays = Int.fromString(shiftDaysStr)->Option.getOr(0)
  let cascadePreview = switch editingTask {
  | Some(t) =>
    let allDown = Dependency.computeDownstream(t.id, dependencies)
    if Array.length(allDown) == 0 {
      []
    } else {
      Scheduling.computeCascadeShift(allTasks, ~dependencies, ~rootTaskId=t.id, ~shiftDays)
    }
  | None => []
  }
  let hasDownstream = switch editingTask {
  | Some(t) => Array.length(Dependency.computeDownstream(t.id, dependencies)) > 0
  | None => false
  }

  <div className="editor-panel">
    <form onSubmit={handleSubmit}>
      <div className="editor-header">
        <h2 className="editor-title"> {React.string(heading)} </h2>
        <button type_="button" className="btn btn-ghost" onClick={_ => onCancel()}>
          {React.string("Close")}
        </button>
      </div>

      <div className="form-grid">
        <div className="form-field form-field-full">
          <label className="form-label" htmlFor="task-title">
            {React.string("Title")}
          </label>
          <input
            id="task-title"
            className="form-input"
            type_="text"
            value={values.title}
            placeholder="What needs to get done?"
            required={true}
            autoFocus={true}
            onChange={e => {
              let v = ReactEvent.Form.target(e)["value"]
              setValues(prev => {...prev, title: v})
            }}
          />
        </div>

        <div className="form-field form-field-full">
          <label className="form-label" htmlFor="task-description">
            {React.string("Notes")}
          </label>
          <textarea
            id="task-description"
            className="form-textarea"
            value={values.description}
            placeholder="Optional context or details"
            onChange={e => {
              let v = ReactEvent.Form.target(e)["value"]
              setValues(prev => {...prev, description: v})
            }}
          />
        </div>

        <div className="form-field">
          <label className="form-label" htmlFor="task-project">
            {React.string("Project")}
          </label>
          <select
            id="task-project"
            className="form-select"
            value={values.projectId}
            onChange={e => {
              let v = ReactEvent.Form.target(e)["value"]
              setValues(prev => {...prev, projectId: v})
            }}
          >
            <option value=""> {React.string("No project")} </option>
            {projects
            ->Array.filter(p => !p.archived || p.id == values.projectId)
            ->Array.map(p =>
              <option key={p.id} value={p.id}>
                {React.string(p.archived ? `${p.name} (Archived)` : p.name)}
              </option>
            )
            ->React.array}
          </select>
        </div>

        <div className="form-field">
          <label className="form-label" htmlFor="task-status">
            {React.string("Status")}
          </label>
          <select
            id="task-status"
            className="form-select"
            value={statusValue}
            onChange={e => {
              let raw = ReactEvent.Form.target(e)["value"]
              switch taskStatusFromString(raw) {
              | Ok(s) => setValues(prev => {...prev, status: s})
              | Error(_) => ()
              }
            }}
          >
            <option value="Inbox"> {React.string("Inbox")} </option>
            <option value="Todo"> {React.string("Todo")} </option>
            <option value="InProgress"> {React.string("In Progress")} </option>
            <option value="Done"> {React.string("Done")} </option>
            <option value="Cancelled"> {React.string("Cancelled")} </option>
          </select>
        </div>

        <div className="form-field">
          <label className="form-label" htmlFor="task-priority">
            {React.string("Priority")}
          </label>
          <select
            id="task-priority"
            className="form-select"
            value={priorityValue}
            onChange={e => {
              let raw = ReactEvent.Form.target(e)["value"]
              switch priorityFromString(raw) {
              | Ok(p) => setValues(prev => {...prev, priority: p})
              | Error(_) => ()
              }
            }}
          >
            <option value="Low"> {React.string("Low")} </option>
            <option value="Medium"> {React.string("Medium")} </option>
            <option value="High"> {React.string("High")} </option>
            <option value="Urgent"> {React.string("Urgent")} </option>
          </select>
        </div>

        <div className="form-field">
          <label className="form-label" htmlFor="task-recurrence">
            {React.string("Recurrence")}
          </label>
          <select
            id="task-recurrence"
            className="form-select"
            value={recurrenceValue}
            onChange={e => {
              let raw = ReactEvent.Form.target(e)["value"]
              setValues(prev => {...prev, recurrence: recurrenceFromString(raw)})
            }}
          >
            <option value="None"> {React.string("Does not repeat")} </option>
            <option value="Daily"> {React.string("Daily")} </option>
            <option value="Weekdays"> {React.string("Weekdays (Mon–Fri)")} </option>
            <option value="Weekly"> {React.string("Weekly")} </option>
            <option value="Biweekly"> {React.string("Biweekly")} </option>
            <option value="Monthly"> {React.string("Monthly")} </option>
          </select>
        </div>

        <div className="form-field">
          <label className="form-label" htmlFor="task-scheduled">
            {React.string("Scheduled date")}
          </label>
          <input
            id="task-scheduled"
            className="form-input mono"
            type_="date"
            value={values.scheduledDate}
            onChange={e => {
              let v = ReactEvent.Form.target(e)["value"]
              setValues(prev => {...prev, scheduledDate: v})
            }}
          />
        </div>

        <div className="form-field">
          <label className="form-label" htmlFor="task-due">
            {React.string("Due date")}
          </label>
          <input
            id="task-due"
            className="form-input mono"
            type_="date"
            value={values.dueDate}
            onChange={e => {
              let v = ReactEvent.Form.target(e)["value"]
              setValues(prev => {...prev, dueDate: v})
            }}
          />
        </div>

        <div className="form-field">
          <label className="form-label" htmlFor="task-estimate">
            {React.string("Estimate (minutes)")}
          </label>
          <input
            id="task-estimate"
            className="form-input mono"
            type_="number"
            min="0"
            step={5.0}
            placeholder="30"
            value={values.estimatedMinutes}
            onChange={e => {
              let v = ReactEvent.Form.target(e)["value"]
              setValues(prev => {...prev, estimatedMinutes: v})
            }}
          />
        </div>

        <div className="form-field">
          <label className="form-label" htmlFor="task-tags">
            {React.string("Tags (comma separated)")}
          </label>
          <input
            id="task-tags"
            className="form-input"
            type_="text"
            placeholder="planning, deep-work"
            value={values.tagsText}
            onChange={e => {
              let v = ReactEvent.Form.target(e)["value"]
              setValues(prev => {...prev, tagsText: v})
            }}
          />
        </div>

        <div className="form-field form-field-full">
          <div className="section-heading-row">
            <label className="form-label" htmlFor="task-checklist-input">
              {React.string("Checklist / Subtasks")}
            </label>
            {if checklistTotal > 0 {
              <span className="summary-meta mono">
                {React.string(`${Int.toString(checklistDone)}/${Int.toString(checklistTotal)} done`)}
              </span>
            } else {
              React.null
            }}
          </div>
          <div className="checklist-editor">
            {if checklistTotal > 0 {
              <div className="dep-list">
                {values.checklist
                ->Array.map(item =>
                  <div key={item.id} className="checklist-row">
                    <label className="checklist-label">
                      <input
                        type_="checkbox"
                        checked={item.done}
                        onChange={_ => toggleChecklistItem(item.id)}
                      />
                      <span className={item.done ? "task-title is-done" : "checklist-text"}>
                        {React.string(item.title)}
                      </span>
                    </label>
                    <button
                      type_="button"
                      className="btn btn-danger-ghost"
                      onClick={_ => removeChecklistItem(item.id)}
                    >
                      {React.string("Remove")}
                    </button>
                  </div>
                )
                ->React.array}
              </div>
            } else {
              React.null
            }}
            <div className="dep-add-row">
              <input
                id="task-checklist-input"
                type_="text"
                className="form-input dep-select"
                placeholder="Add a subtask step..."
                value={newChecklistTitle}
                onKeyDown={e => {
                  if ReactEvent.Keyboard.key(e) == "Enter" {
                    ReactEvent.Keyboard.preventDefault(e)
                    addChecklistItem()
                  }
                }}
                onChange={e => {
                  let v = ReactEvent.Form.target(e)["value"]
                  setNewChecklistTitle(_ => v)
                }}
              />
              <button
                type_="button"
                className="btn btn-secondary"
                disabled={String.length(String.trim(newChecklistTitle)) == 0}
                onClick={_ => addChecklistItem()}
              >
                {React.string("Add Step")}
              </button>
            </div>
          </div>
        </div>
      </div>

      <div className="form-actions">
        <button type_="button" className="btn btn-secondary" onClick={_ => onCancel()}>
          {React.string("Cancel")}
        </button>
        <button type_="submit" className="btn btn-primary" disabled={busy}>
          {React.string(busy ? "Saving..." : submitLabel)}
        </button>
      </div>
    </form>

    {switch (editingTaskId, onAddDependency, onRemoveDependency) {
    | (Some(succId), Some(addDep), Some(remDep)) =>
      let incoming = dependencies->Array.filter(d => d.successorId == succId)
      let candidates = allTasks->Array.filter(t => t.id != succId)
      <div className="dep-section">
        <h3 className="dep-heading"> {React.string("Predecessor Dependencies")} </h3>
        {if Array.length(incoming) == 0 {
          <p className="summary-meta">
            {React.string("No predecessors. This task is not blocked by any other task.")}
          </p>
        } else {
          <div className="dep-list">
            {incoming
            ->Array.map(dep => {
              let predTask = allTasks->Array.find(t => t.id == dep.predecessorId)
              let label = predTask->Option.mapOr(dep.predecessorId, t =>
                `${t.title} (${taskStatusLabel(t.status)})`
              )
              <div key={dep.id} className="dep-item">
                <span> {React.string(label)} </span>
                <span className="mono summary-meta">
                  {React.string(`+${Int.toString(dep.lagDays)}d lag`)}
                </span>
                <button
                  type_="button"
                  className="btn btn-danger-ghost"
                  disabled={busy}
                  onClick={_ => remDep(dep.id)}
                >
                  {React.string("Remove")}
                </button>
              </div>
            })
            ->React.array}
          </div>
        }}

        {if Array.length(candidates) > 0 {
          <div className="dep-add-row">
            <select
              className="form-select dep-select"
              ariaLabel="Select predecessor task"
              value={depPredId}
              onChange={e => {
                let v = ReactEvent.Form.target(e)["value"]
                setDepPredId(_ => v)
              }}
            >
              <option value=""> {React.string("Select predecessor...")} </option>
              {candidates
              ->Array.map(t =>
                <option key={t.id} value={t.id}>
                  {React.string(t.title)}
                </option>
              )
              ->React.array}
            </select>
            <input
              type_="number"
              min="0"
              className="form-input mono step-num-input"
              ariaLabel="Lag days"
              value={depLagStr}
              onChange={e => {
                let v = ReactEvent.Form.target(e)["value"]
                setDepLagStr(_ => v)
              }}
            />
            <span className="summary-meta"> {React.string("lag days")} </span>
            <button
              type_="button"
              className="btn btn-secondary"
              disabled={busy || String.length(depPredId) == 0}
              onClick={_ => {
                let lag = Int.fromString(depLagStr)->Option.getOr(0)
                addDep(~predecessorId=depPredId, ~successorId=succId, ~lagDays=lag)
                setDepPredId(_ => "")
                setDepLagStr(_ => "0")
              }}
            >
              {React.string("Add")}
            </button>
          </div>
        } else {
          React.null
        }}
      </div>
    | _ => React.null
    }}

    {switch (editingTask, onCascadeShift) {
    | (Some(task), Some(applyCascade)) if hasDownstream =>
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
            className="btn btn-secondary"
            disabled={busy || Array.length(cascadePreview) == 0}
            onClick={_ => applyCascade(~rootTaskId=task.id, ~shiftDays)}
          >
            {React.string(`Apply Cascade (${Int.toString(Array.length(cascadePreview))})`)}
          </button>
        </div>
        {if Array.length(cascadePreview) > 0 {
          <div className="dep-list">
            {cascadePreview
            ->Array.map(item =>
              <div key={item.task.id} className="dep-item">
                <span>
                  {React.string(item.isRoot ? `${item.task.title} (this task)` : item.task.title)}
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
        } else {
          <p className="summary-meta">
            {React.string("Set a scheduled date and non-zero shift to preview downstream moves.")}
          </p>
        }}
      </div>
    | _ => React.null
    }}

    {switch deviation {
    | Some(rep) =>
      <div className="dep-section">
        <h3 className="dep-heading"> {React.string("Plan Baseline")} </h3>
        <p className="summary-meta mono">
          {React.string(
            `Planned ${rep.plannedDate->Option.mapOr("—", DateOnly.toString)} · Scheduled ${rep.scheduledDate->Option.mapOr("—", DateOnly.toString)} · ${Deviation.summarize(rep)}`,
          )}
        </p>
      </div>
    | None => React.null
    }}

    {switch (editingTask, onLogWorkSession, onDeleteWorkSession) {
    | (Some(task), Some(logSession), Some(delSession)) =>
      let tid = task.id
      let taskSessions = workSessions->Array.filter(s => s.taskId == tid)
      taskSessions->Array.sort((a, b) => Float.compare(b.startedAt, a.startedAt))
      let estLabel = switch task.estimatedMinutes {
      | Some(est) => `${Int.toString(loggedMinutes)}m / ${Int.toString(est)}m est`
      | None => `${Int.toString(loggedMinutes)}m logged`
      }
      <div className="dep-section">
        <div className="section-heading-row">
          <h3 className="dep-heading"> {React.string("Focus Timer & Sessions")} </h3>
          <span className="summary-meta mono"> {React.string(estLabel)} </span>
        </div>

        {switch onStartGlobalFocus {
        | Some(startFocus) =>
          <div className="timer-strip">
            <span className="summary-meta">
              {React.string("Run timer")}
            </span>
            <div className="task-actions">
              <button
                type_="button"
                className="btn btn-secondary"
                disabled={busy}
                onClick={_ => startFocus(~task, ~mode=Stopwatch, ~targetMinutes=25)}
              >
                {React.string("Stopwatch")}
              </button>
              <button
                type_="button"
                className="btn btn-secondary"
                disabled={busy}
                onClick={_ => startFocus(~task, ~mode=Countdown, ~targetMinutes=25)}
              >
                {React.string("25m Focus")}
              </button>
              <button
                type_="button"
                className="btn btn-secondary"
                disabled={busy}
                onClick={_ => startFocus(~task, ~mode=Countdown, ~targetMinutes=45)}
              >
                {React.string("45m Focus")}
              </button>
            </div>
          </div>
        | None => React.null
        }}

        {if Array.length(taskSessions) == 0 {
          <p className="summary-meta"> {React.string("No work sessions logged yet.")} </p>
        } else {
          <div className="dep-list">
            {taskSessions
            ->Array.map(s => {
              let mins = Float.toInt(Math.round((s.endedAt -. s.startedAt) /. 60000.0))
              let dateStr = DateOnly.toString(DateOnly.fromLocalTimestamp(s.startedAt))
              let noteStr = s.note->Option.getOr("Work session")
              <div key={s.id} className="dep-item">
                <span> {React.string(noteStr)} </span>
                <span className="mono summary-meta">
                  {React.string(`${dateStr} · ${Int.toString(mins)}m`)}
                </span>
                <button
                  type_="button"
                  className="btn btn-danger-ghost"
                  disabled={busy}
                  onClick={_ => delSession(s.id)}
                >
                  {React.string("Remove")}
                </button>
              </div>
            })
            ->React.array}
          </div>
        }}

        <div className="dep-add-row">
          <input
            type_="date"
            className="quick-add-date"
            ariaLabel="Work session date"
            value={sessionDateStr}
            onChange={e => {
              let v = ReactEvent.Form.target(e)["value"]
              setSessionDateStr(_ => v)
            }}
          />
          <input
            type_="number"
            min="1"
            step={5.0}
            className="form-input mono step-num-input"
            ariaLabel="Work session minutes"
            value={sessionMinutesStr}
            onChange={e => {
              let v = ReactEvent.Form.target(e)["value"]
              setSessionMinutesStr(_ => v)
            }}
          />
          <span className="summary-meta"> {React.string("min")} </span>
          <input
            type_="text"
            className="form-input dep-select"
            ariaLabel="Work session note"
            placeholder="Optional session note"
            value={sessionNote}
            onChange={e => {
              let v = ReactEvent.Form.target(e)["value"]
              setSessionNote(_ => v)
            }}
          />
          <button
            type_="button"
            className="btn btn-secondary"
            disabled={busy}
            onClick={_ => {
              let mins = Int.fromString(sessionMinutesStr)->Option.getOr(0)
              logSession(~taskId=tid, ~minutes=mins, ~dateStr=sessionDateStr, ~note=sessionNote)
              setSessionNote(_ => "")
            }}
          >
            {React.string("Log")}
          </button>
        </div>
      </div>
    | _ => React.null
    }}
  </div>
}
