// Compact TaskRow component using unboxed metadata with typographic separators.

open Types

@react.component
let make = (
  ~task: task,
  ~projectName: option<string>,
  ~derivation: option<taskDerivation>,
  ~deviation: option<deviationReport>,
  ~loggedMinutes: int=0,
  ~calendarSystem: calendarSystem=Gregorian,
  ~busy: bool,
  ~draggable: bool=false,
  ~isDropTarget: bool=false,
  ~onDragStartTask: option<ReactEvent.Mouse.t => unit>,
  ~onDragOverTask: option<ReactEvent.Mouse.t => unit>,
  ~onDropOnTask: option<ReactEvent.Mouse.t => unit>,
  ~onDragEndTask: option<unit => unit>,
  ~onMoveUp: option<task => unit>,
  ~onMoveDown: option<task => unit>,
  ~onStartFocus: option<task => unit>,
  ~onToggleDone: task => unit,
  ~onChangeStatus: (task, taskStatus) => unit,
  ~onEdit: task => unit,
  ~onDelete: task => unit,
) => {
  let isDone = task.status == Done
  let isCancelled = task.status == Cancelled

  let titleClass = if isDone {
    "task-title-btn is-done"
  } else if isCancelled {
    "task-title-btn is-cancelled"
  } else {
    "task-title-btn"
  }

  let statusClass = switch task.status {
  | Done => "meta-done"
  | InProgress => "meta-progress"
  | _ => ""
  }

  let sep = <span className="meta-sep" ariaHidden={true}> {React.string("·")} </span>
  let rowClass = isDropTarget
    ? "task-row is-drop-target"
    : draggable
    ? "task-row is-draggable"
    : "task-row"
  let checklistProg = Queries.checklistProgress(task)

  <div
    className={rowClass}
    draggable={draggable && !busy}
    onDragStart=?onDragStartTask
    onDragOver=?onDragOverTask
    onDrop=?onDropOnTask
    onDragEnd={_ =>
      switch onDragEndTask {
      | Some(fn) => fn()
      | None => ()
      }
    }
  >
    <button
      type_="button"
      className={isDone ? "check-btn is-done" : "check-btn"}
      ariaLabel={isDone ? `Mark "${task.title}" as Todo` : `Mark "${task.title}" as Done`}
      disabled={busy}
      onClick={_ => onToggleDone(task)}
    >
      {React.string(isDone ? "✓" : "")}
    </button>

    <div className="task-body">
      <button
        type_="button"
        className={titleClass}
        disabled={busy}
        onClick={_ => onEdit(task)}
      >
        {React.string(task.title)}
      </button>
      {if String.length(task.description) > 0 {
        <p className="task-desc"> {React.string(task.description)} </p>
      } else {
        React.null
      }}

      <div className="task-meta">
        <span className={statusClass}> {React.string(taskStatusLabel(task.status))} </span>

        {switch task.priority {
        | Medium => React.null
        | High | Urgent =>
          <>
            {sep}
            <span className="meta-priority-high">
              {React.string(priorityToString(task.priority))}
            </span>
          </>
        | Low =>
          <>
            {sep}
            <span> {React.string("Low")} </span>
          </>
        }}

        {switch projectName {
        | Some(name) =>
          <>
            {sep}
            <span className="meta-project"> {React.string(name)} </span>
          </>
        | None => React.null
        }}

        {switch task.scheduledDate {
        | Some(d) =>
          <>
            {sep}
            <span className="mono"> {React.string(Jalali.formatDate(d, calendarSystem))} </span>
          </>
        | None => React.null
        }}

        {switch task.dueDate {
        | Some(d) =>
          <>
            {sep}
            <span className="mono"> {React.string(`Due ${Jalali.formatDate(d, calendarSystem)}`)} </span>
          </>
        | None => React.null
        }}

        {switch derivation {
        | Some(drv) =>
          let hasConflict = drv.conflicts->Array.some(c =>
            switch c {
            | BeforeEarliestEligible(_) | CancelledPredecessor(_) => true
            | UnscheduledPredecessor(_) => false
            }
          )
          <>
            {if drv.isBlocked {
              <>
                {sep}
                <span className="meta-progress"> {React.string("Blocked")} </span>
              </>
            } else {
              React.null
            }}
            {if hasConflict {
              <>
                {sep}
                <span className="meta-overdue"> {React.string("Conflict")} </span>
              </>
            } else {
              React.null
            }}
            {if drv.isOverdue {
              <>
                {sep}
                <span className="meta-overdue tabular">
                  {React.string(`Overdue ${Int.toString(drv.overdueDays)}d`)}
                </span>
              </>
            } else {
              React.null
            }}
          </>
        | None => React.null
        }}

        {switch deviation {
        | Some(rep) =>
          let label = Deviation.summarize(rep)
          let cls = switch (rep.completionShiftDays, rep.scheduleShiftDays, rep.overdueDays) {
          | (Some(d), _, _) if d <= 0 => "meta-done"
          | (Some(d), _, _) if d > 0 => "meta-progress"
          | (_, _, Some(d)) if d > 0 => "meta-overdue"
          | (_, Some(d), _) if d != 0 => "meta-progress"
          | _ => ""
          }
          <>
            {sep}
            <span className={cls}> {React.string(label)} </span>
          </>
        | None => React.null
        }}

        {switch (task.estimatedMinutes, loggedMinutes) {
        | (Some(est), logged) if logged > 0 =>
          <>
            {sep}
            <span className={logged > est ? "mono meta-progress" : "mono"}>
              {React.string(`${Int.toString(logged)}/${Int.toString(est)}m`)}
            </span>
          </>
        | (Some(est), _) =>
          <>
            {sep}
            <span className="mono"> {React.string(`${Int.toString(est)}m`)} </span>
          </>
        | (None, logged) if logged > 0 =>
          <>
            {sep}
            <span className="mono"> {React.string(`${Int.toString(logged)}m logged`)} </span>
          </>
        | _ => React.null
        }}

        {switch checklistProg {
        | Some((doneCount, totalCount)) =>
          <>
            {sep}
            <span className={doneCount == totalCount ? "mono meta-done" : "mono"}>
              {React.string(`${Int.toString(doneCount)}/${Int.toString(totalCount)}`)}
            </span>
          </>
        | None => React.null
        }}

        {switch task.recurrence {
        | NoRepeat => React.null
        | rule =>
          <>
            {sep}
            <span> {React.string(recurrenceToString(rule))} </span>
          </>
        }}

        {if Array.length(task.tags) > 0 {
          <>
            {sep}
            <span> {React.string(Array.join(task.tags, ", "))} </span>
          </>
        } else {
          React.null
        }}
      </div>
    </div>

    <div className="task-actions">
      {switch onStartFocus {
      | Some(handler) if !isTerminalStatus(task.status) =>
        <button
          type_="button"
          className="btn btn-ghost task-focus-btn"
          ariaLabel={`Start focus timer for "${task.title}"`}
          disabled={busy}
          onClick={_ => handler(task)}
        >
          {React.string("Focus")}
        </button>
      | _ => React.null
      }}

      <div className="task-secondary-actions">
        {switch onMoveUp {
        | Some(handler) =>
          <button
            type_="button"
            className="btn btn-ghost reorder-btn"
            ariaLabel={`Move "${task.title}" up`}
            disabled={busy}
            onClick={_ => handler(task)}
          >
            {React.string("↑")}
          </button>
        | None => React.null
        }}

        {switch onMoveDown {
        | Some(handler) =>
          <button
            type_="button"
            className="btn btn-ghost reorder-btn"
            ariaLabel={`Move "${task.title}" down`}
            disabled={busy}
            onClick={_ => handler(task)}
          >
            {React.string("↓")}
          </button>
        | None => React.null
        }}

        <select
          className="status-select"
          ariaLabel={`Status for ${task.title}`}
          value={taskStatusToString(task.status)}
          disabled={busy}
          onChange={e => {
            let raw = ReactEvent.Form.target(e)["value"]
            switch taskStatusFromString(raw) {
            | Ok(nextStatus) if nextStatus != task.status => onChangeStatus(task, nextStatus)
            | _ => ()
            }
          }}
        >
          <option value="Inbox"> {React.string("Inbox")} </option>
          <option value="Todo"> {React.string("Todo")} </option>
          <option value="InProgress"> {React.string("In Progress")} </option>
          <option value="Done"> {React.string("Done")} </option>
          <option value="Cancelled"> {React.string("Cancelled")} </option>
        </select>

        <button type_="button" className="btn btn-ghost" disabled={busy} onClick={_ => onEdit(task)}>
          {React.string("Edit")}
        </button>

        <button
          type_="button"
          className="btn btn-danger-ghost"
          disabled={busy}
          onClick={_ => onDelete(task)}
        >
          {React.string("Delete")}
        </button>
      </div>
    </div>
  </div>
}
