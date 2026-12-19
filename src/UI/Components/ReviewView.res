// Weekly Review view: completed tasks, scheduled load, overdue/blocked alerts,
// active plan baseline deviations, and logged work sessions for a Monday-first week.

open Types

let formatMinutes = (total: int): string =>
  if total < 60 {
    `${Int.toString(total)}m`
  } else {
    let hrs = total / 60
    let rem = mod(total, 60)
    rem == 0 ? `${Int.toString(hrs)}h` : `${Int.toString(hrs)}h ${Int.toString(rem)}m`
  }

@react.component
let make = (
  ~appState: AppState.t,
  ~calendarSystem: calendarSystem=Gregorian,
  ~busy: bool,
  ~onEditTask: task => unit,
  ~onLogWorkSession: (~taskId: string, ~minutes: int, ~dateStr: string, ~note: string) => unit,
  ~onDeleteWorkSession: string => unit,
) => {
  let (weekStart, setWeekStart) = React.useState(() =>
    Jalali.weekStartForDate(appState.today, calendarSystem)
  )
  let (logTaskId, setLogTaskId) = React.useState(() => "")
  let (logDateStr, setLogDateStr) = React.useState(() => DateOnly.toString(appState.today))
  let (logMinutesStr, setLogMinutesStr) = React.useState(() => "30")
  let (logNote, setLogNote) = React.useState(() => "")

  React.useEffect1(() => {
    setWeekStart(prev => Jalali.weekStartForDate(prev, calendarSystem))
    None
  }, [calendarSystem])

  let review = Queries.buildWeeklyReview(appState, ~weekStart)
  let taskById = Map.make()
  appState.tasks->Array.forEach(t => Map.set(taskById, t.id, t))

  let handleLogSubmit = (evt: ReactEvent.Form.t) => {
    ReactEvent.Form.preventDefault(evt)
    let mins = Int.fromString(logMinutesStr)->Option.getOr(0)
    if String.length(logTaskId) > 0 && mins > 0 {
      onLogWorkSession(~taskId=logTaskId, ~minutes=mins, ~dateStr=logDateStr, ~note=logNote)
      setLogNote(_ => "")
    }
  }

  <>
    <div className="cal-toolbar">
      <div className="cal-nav">
        <button
          type_="button"
          className="btn btn-secondary"
          onClick={_ => setWeekStart(prev => DateOnly.addDays(prev, -7))}
        >
          {React.string("Prev Week")}
        </button>
        <button
          type_="button"
          className="btn btn-secondary"
          onClick={_ => setWeekStart(_ => Jalali.weekStartForDate(appState.today, calendarSystem))}
        >
          {React.string("This Week")}
        </button>
        <button
          type_="button"
          className="btn btn-secondary"
          onClick={_ => setWeekStart(prev => DateOnly.addDays(prev, 7))}
        >
          {React.string("Next Week")}
        </button>
        <h2 className="cal-period-label tabular">
          {React.string(
            `${Jalali.formatShortDate(review.weekStart, calendarSystem)} – ${Jalali.formatShortDate(review.weekEnd, calendarSystem)}`,
          )}
        </h2>
      </div>

      <button
        type_="button"
        className="btn btn-secondary"
        onClick={_ => {
          let md = ExportImport.exportReviewMarkdown(review, ~tasks=appState.tasks)
          Browser.downloadText(
            `takt-review-${DateOnly.toString(review.weekStart)}.md`,
            "text/markdown;charset=utf-8",
            md,
          )
        }}
      >
        {React.string("Export Markdown")}
      </button>
    </div>

    <div className="review-stats-grid">
      <div className="review-stat-cell">
        <span className="review-stat-label"> {React.string("Completed this week")} </span>
        <span className="review-stat-value mono">
          {React.string(Int.toString(Array.length(review.completedTasks)))}
        </span>
      </div>
      <div className="review-stat-cell">
        <span className="review-stat-label"> {React.string("Scheduled this week")} </span>
        <span className="review-stat-value mono">
          {React.string(Int.toString(Array.length(review.scheduledTasks)))}
        </span>
      </div>
      <div className="review-stat-cell">
        <span className="review-stat-label"> {React.string("Logged focus time")} </span>
        <span className="review-stat-value mono">
          {React.string(formatMinutes(review.totalLoggedMinutes))}
        </span>
      </div>
      <div className="review-stat-cell">
        <span className="review-stat-label"> {React.string("Overdue / Blocked")} </span>
        <span className="review-stat-value mono">
          {React.string(
            `${Int.toString(Array.length(review.overdueTasks))} / ${Int.toString(Array.length(review.blockedTasks))}`,
          )}
        </span>
      </div>
    </div>

    <div className="section-heading-row">
      <h3 className="section-heading"> {React.string("Active & Completed Plan Deviations")} </h3>
      <span className="summary-meta tabular">
        {React.string(`${Int.toString(Array.length(review.planSummaries))} plan(s)`)}
      </span>
    </div>

    {if Array.length(review.planSummaries) == 0 {
      <div className="list-surface">
        <div className="empty-state">
          <p className="empty-copy">
            {React.string("Activate a Draft plan in the Plans tab to freeze its baseline and track planned vs. actual deviations here.")}
          </p>
        </div>
      </div>
    } else {
      <div className="review-stack">
        {review.planSummaries
        ->Array.map(summary =>
          <div key={summary.plan.id} className="list-surface">
            <div className="deviation-summary-bar">
              <strong className="event-type"> {React.string(summary.plan.name)} </strong>
              <span className="summary-meta tabular">
                {React.string(
                  `${planStatusToString(summary.plan.status)} · ${Int.toString(summary.doneSteps)}/${Int.toString(summary.totalSteps)} done · ${Int.toString(summary.shiftedSteps)} shifted · ${Int.toString(summary.overdueSteps)} overdue`,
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
              let devClass = switch (
                row.report.overdueDays,
                row.report.scheduleShiftDays,
                row.report.completionShiftDays,
              ) {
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
                  | None => <span className="event-type"> {React.string(row.stepTitle)} </span>
                  }}
                </span>
                <span className="mono">
                  {React.string(Jalali.formatDate(row.plannedDate, calendarSystem))}
                </span>
                <span className="mono">
                  {React.string(
                    row.report.scheduledDate->Option.mapOr("—", d =>
                      Jalali.formatDate(d, calendarSystem)
                    ),
                  )}
                </span>
                <span className="summary-meta">
                  {React.string(row.task->Option.mapOr("Removed", t => taskStatusLabel(t.status)))}
                </span>
                <span className={devClass}> {React.string(row.summary)} </span>
              </div>
            })
            ->React.array}
          </div>
        )
        ->React.array}
      </div>
    }}

    <div className="section-heading-row">
      <h3 className="section-heading"> {React.string("Work Sessions Logged This Week")} </h3>
      <span className="summary-meta mono">
        {React.string(
          `${Int.toString(Array.length(review.weekSessions))} session(s) · ${formatMinutes(review.totalLoggedMinutes)}`,
        )}
      </span>
    </div>

    {if Array.length(appState.tasks) > 0 {
      <form className="editor-panel review-log-form" onSubmit={handleLogSubmit}>
        <select
          className="form-select dep-select"
          ariaLabel="Task for work session"
          value={logTaskId}
          onChange={e => {
            let v = ReactEvent.Form.target(e)["value"]
            setLogTaskId(_ => v)
          }}
        >
          <option value=""> {React.string("Select task to log time...")} </option>
          {appState.tasks
          ->Array.map(t => <option key={t.id} value={t.id}> {React.string(t.title)} </option>)
          ->React.array}
        </select>
        <input
          type_="date"
          className="quick-add-date"
          ariaLabel="Session date"
          value={logDateStr}
          onChange={e => {
            let v = ReactEvent.Form.target(e)["value"]
            setLogDateStr(_ => v)
          }}
        />
        <input
          type_="number"
          min="1"
          step={5.0}
          className="form-input mono step-num-input"
          ariaLabel="Session minutes"
          value={logMinutesStr}
          onChange={e => {
            let v = ReactEvent.Form.target(e)["value"]
            setLogMinutesStr(_ => v)
          }}
        />
        <span className="summary-meta"> {React.string("min")} </span>
        <input
          type_="text"
          className="form-input dep-select"
          ariaLabel="Session note"
          placeholder="Optional note"
          value={logNote}
          onChange={e => {
            let v = ReactEvent.Form.target(e)["value"]
            setLogNote(_ => v)
          }}
        />
        <button
          type_="submit"
          className="btn btn-secondary"
          disabled={busy || String.length(logTaskId) == 0}
        >
          {React.string("Log Session")}
        </button>
      </form>
    } else {
      React.null
    }}

    {if Array.length(review.weekSessions) == 0 {
      <div className="list-surface">
        <div className="empty-state">
          <p className="empty-copy"> {React.string("No work sessions logged during this week.")} </p>
        </div>
      </div>
    } else {
      <div className="list-surface">
        {review.weekSessions
        ->Array.map(s => {
          let mins = Queries.sessionDurationMinutes(s)
          let taskTitle = Map.get(taskById, s.taskId)->Option.mapOr(s.taskId, t => t.title)
          let dateStr = Jalali.formatDate(DateOnly.fromLocalTimestamp(s.startedAt), calendarSystem)
          <div key={s.id} className="review-session-row">
            <span className="event-time mono"> {React.string(`${dateStr} · ${Int.toString(mins)}m`)} </span>
            <span className="event-type"> {React.string(taskTitle)} </span>
            <span className="event-meta"> {React.string(s.note->Option.getOr("—"))} </span>
            <button
              type_="button"
              className="btn btn-danger-ghost"
              disabled={busy}
              onClick={_ => onDeleteWorkSession(s.id)}
            >
              {React.string("Remove")}
            </button>
          </div>
        })
        ->React.array}
      </div>
    }}

    <div className="review-two-col">
      <div>
        <div className="section-heading-row">
          <h3 className="section-heading"> {React.string("Completed This Week")} </h3>
          <span className="summary-meta mono">
            {React.string(Int.toString(Array.length(review.completedTasks)))}
          </span>
        </div>
        <div className="list-surface">
          {if Array.length(review.completedTasks) == 0 {
            <p className="review-empty-line"> {React.string("No tasks completed this week.")} </p>
          } else {
            review.completedTasks
            ->Array.map(t => {
              let doneDate =
                t.completedAt
                ->Option.map(ts =>
                  Jalali.formatDate(DateOnly.fromLocalTimestamp(ts), calendarSystem)
                )
                ->Option.getOr("—")
              <div key={t.id} className="review-mini-row">
                <button
                  type_="button"
                  className="inline-link-btn"
                  onClick={_ => onEditTask(t)}
                >
                  {React.string(t.title)}
                </button>
                <span className="mono summary-meta"> {React.string(doneDate)} </span>
              </div>
            })
            ->React.array
          }}
        </div>
      </div>

      <div>
        <div className="section-heading-row">
          <h3 className="section-heading"> {React.string("Overdue & Blocked Attention")} </h3>
          <span className="summary-meta mono">
            {React.string(
              Int.toString(
                Array.length(review.overdueTasks) + Array.length(review.blockedTasks),
              ),
            )}
          </span>
        </div>
        <div className="list-surface">
          {if (
            Array.length(review.overdueTasks) == 0 && Array.length(review.blockedTasks) == 0
          ) {
            <p className="review-empty-line"> {React.string("No overdue or blocked tasks.")} </p>
          } else {
            <>
              {review.overdueTasks
              ->Array.map(t =>
                <div key={`ov-${t.id}`} className="review-mini-row">
                  <button
                    type_="button"
                    className="inline-link-btn"
                    onClick={_ => onEditTask(t)}
                  >
                    {React.string(t.title)}
                  </button>
                  <span className="meta-overdue summary-meta"> {React.string("Overdue")} </span>
                </div>
              )
              ->React.array}
              {review.blockedTasks
              ->Array.map(t =>
                <div key={`bl-${t.id}`} className="review-mini-row">
                  <button
                    type_="button"
                    className="inline-link-btn"
                    onClick={_ => onEditTask(t)}
                  >
                    {React.string(t.title)}
                  </button>
                  <span className="meta-progress summary-meta"> {React.string("Blocked")} </span>
                </div>
              )
              ->React.array}
            </>
          }}
        </div>
      </div>
    </div>
  </>
}
