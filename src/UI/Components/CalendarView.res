// Calendar view with Month (default) and Week modes, priority ordering,
// derived Blocked/Overdue/Conflict states, quick add per date, and HTML5 drag-and-drop.

open Types

type calendarMode =
  | MonthMode
  | WeekMode

let gregorianWeekdayLabels = ["Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"]
let jalaliWeekdayLabels = ["Sat", "Sun", "Mon", "Tue", "Wed", "Thu", "Fri"]

let monthName = (m: int): string =>
  switch m {
  | 1 => "January"
  | 2 => "February"
  | 3 => "March"
  | 4 => "April"
  | 5 => "May"
  | 6 => "June"
  | 7 => "July"
  | 8 => "August"
  | 9 => "September"
  | 10 => "October"
  | 11 => "November"
  | 12 => "December"
  | _ => ""
  }

let priorityShort = (p: priority): string =>
  switch p {
  | Urgent => "Urgent"
  | High => "High"
  | Medium => "Med"
  | Low => "Low"
  }

let stepMonth = (year: int, month: int, delta: int): (int, int) => {
  let total = year * 12 + (month - 1) + delta
  let nextYear = total / 12
  let nextMonth = mod(total, 12) + 1
  (nextYear, nextMonth)
}

@react.component
let make = (
  ~appState: AppState.t,
  ~derivationsMap: Map.t<string, taskDerivation>,
  ~projectById: Map.t<string, project>,
  ~calendarSystem: calendarSystem,
  ~onSelectCalendarSystem: calendarSystem => unit,
  ~busy: bool,
  ~onScheduleTask: (string, dateOnly) => unit,
  ~onReorderDay: (array<task>, string, int) => unit,
  ~onMoveInDay: (array<task>, string, int) => unit,
  ~onQuickAddOnDate: (string, dateOnly) => unit,
  ~onToggleDone: task => unit,
  ~onEditTask: task => unit,
) => {
  let todayJalali = Jalali.gregorianToJalali(appState.today)
  let (mode, setMode) = React.useState(() => MonthMode)
  let (viewYear, setViewYear) = React.useState(() => appState.today.year)
  let (viewMonth, setViewMonth) = React.useState(() => appState.today.month)
  let (jViewYear, setJViewYear) = React.useState(() => todayJalali.year)
  let (jViewMonth, setJViewMonth) = React.useState(() => todayJalali.month)
  let (weekStart, setWeekStart) = React.useState(() =>
    Jalali.weekStartForDate(appState.today, calendarSystem)
  )
  let (dragTaskId, setDragTaskId) = React.useState(() => (None: option<string>))
  let (dropDateKey, setDropDateKey) = React.useState(() => (None: option<string>))
  let (quickDateKey, setQuickDateKey) = React.useState(() => (None: option<string>))
  let (quickTitle, setQuickTitle) = React.useState(() => "")
  let (attentionFilter, setAttentionFilter) = React.useState(() => Queries.AllItems)
  let (projectFilterId, setProjectFilterId) = React.useState(() => (None: option<string>))

  React.useEffect1(() => {
    setWeekStart(prev => Jalali.weekStartForDate(prev, calendarSystem))
    None
  }, [calendarSystem])

  let weekdayLabels = switch calendarSystem {
  | Gregorian => gregorianWeekdayLabels
  | Jalali => jalaliWeekdayLabels
  }

  let jumpToToday = () => {
    let tj = Jalali.gregorianToJalali(appState.today)
    setViewYear(_ => appState.today.year)
    setViewMonth(_ => appState.today.month)
    setJViewYear(_ => tj.year)
    setJViewMonth(_ => tj.month)
    setWeekStart(_ => Jalali.weekStartForDate(appState.today, calendarSystem))
  }

  let handlePrev = () =>
    switch mode {
    | MonthMode =>
      switch calendarSystem {
      | Gregorian =>
        let (ny, nm) = stepMonth(viewYear, viewMonth, -1)
        setViewYear(_ => ny)
        setViewMonth(_ => nm)
      | Jalali =>
        let (ny, nm) = Jalali.stepJalaliMonth(jViewYear, jViewMonth, -1)
        setJViewYear(_ => ny)
        setJViewMonth(_ => nm)
      }
    | WeekMode => setWeekStart(prev => DateOnly.addDays(prev, -7))
    }

  let handleNext = () =>
    switch mode {
    | MonthMode =>
      switch calendarSystem {
      | Gregorian =>
        let (ny, nm) = stepMonth(viewYear, viewMonth, 1)
        setViewYear(_ => ny)
        setViewMonth(_ => nm)
      | Jalali =>
        let (ny, nm) = Jalali.stepJalaliMonth(jViewYear, jViewMonth, 1)
        setJViewYear(_ => ny)
        setJViewMonth(_ => nm)
      }
    | WeekMode => setWeekStart(prev => DateOnly.addDays(prev, 7))
    }

  let handleDropOnDate = (evt: ReactEvent.Mouse.t, targetDate: dateOnly) => {
    ReactEvent.Mouse.preventDefault(evt)
    let getData: ReactEvent.Mouse.t => string = %raw(`function (e) {
      return (e && e.dataTransfer && e.dataTransfer.getData('text/plain')) || '';
    }`)
    let fromTransfer = getData(evt)
    let taskId = String.length(fromTransfer) > 0 ? Some(fromTransfer) : dragTaskId
    setDropDateKey(_ => None)
    setDragTaskId(_ => None)
    switch taskId {
    | Some(id) if !busy => onScheduleTask(id, targetDate)
    | _ => ()
    }
  }

  let startDrag = (evt: ReactEvent.Mouse.t, taskId: string) => {
    let setData: (ReactEvent.Mouse.t, string) => unit = %raw(`function (e, id) {
      if (e && e.dataTransfer) {
        e.dataTransfer.setData('text/plain', id);
        e.dataTransfer.effectAllowed = 'move';
      }
    }`)
    setData(evt, taskId)
    setDragTaskId(_ => Some(taskId))
  }

  let submitQuickAdd = (evt: ReactEvent.Form.t, date: dateOnly) => {
    ReactEvent.Form.preventDefault(evt)
    if String.length(String.trim(quickTitle)) > 0 {
      onQuickAddOnDate(quickTitle, date)
      setQuickTitle(_ => "")
      setQuickDateKey(_ => None)
    }
  }

  let renderTaskCard = (
    task: task,
    ~compact: bool,
    ~dayTasks: array<task>=[],
    ~idx: int=0,
  ) => {
    let drv = Map.get(derivationsMap, task.id)
    let isBlocked = drv->Option.mapOr(false, d => d.isBlocked)
    let isOverdue = drv->Option.mapOr(false, d => d.isOverdue)
    let hasConflict = drv->Option.mapOr(false, d =>
      d.conflicts->Array.some(c =>
        switch c {
        | BeforeEarliestEligible(_) | CancelledPredecessor(_) => true
        | UnscheduledPredecessor(_) => false
        }
      )
    )
    let earliestStr =
      drv->Option.flatMap(d =>
        d.earliestEligibleDate->Option.map(ed => Jalali.formatDate(ed, calendarSystem))
      )
    let projectName =
      task.projectId
      ->Option.flatMap(pid => Map.get(projectById, pid))
      ->Option.map(p => p.name)
    let isDone = task.status == Done
    let sep = <span className="meta-sep" ariaHidden={true}> {React.string("·")} </span>

    let allowReorder =
      !compact && attentionFilter == Queries.AllItems && Option.isNone(projectFilterId)
    let canMoveUp = allowReorder && !isTerminalStatus(task.status) && idx > 0
    let canMoveDown =
      allowReorder &&
      !isTerminalStatus(task.status) &&
      idx < Array.length(dayTasks) - 1 &&
      !isTerminalStatus((dayTasks->Array.getUnsafe(idx + 1)).status)

    let cardClass = if hasConflict {
      "cal-task is-conflict"
    } else if isOverdue {
      "cal-task is-overdue"
    } else if isBlocked {
      "cal-task is-blocked"
    } else if isDone {
      "cal-task is-done"
    } else {
      "cal-task"
    }

    <div
      key={task.id}
      className={cardClass}
      draggable={!busy}
      onDragStart={evt => startDrag(evt, task.id)}
      onDragOver={evt => {
        if allowReorder {
          ReactEvent.Mouse.preventDefault(evt)
        }
      }}
      onDrop={evt => {
        if allowReorder {
          let getData: ReactEvent.Mouse.t => string = %raw(`function (e) {
            return (e && e.dataTransfer && e.dataTransfer.getData('text/plain')) || '';
          }`)
          let srcId = {
            let v = getData(evt)
            String.length(v) > 0 ? Some(v) : dragTaskId
          }
          switch srcId {
          | Some(id) if id != task.id && dayTasks->Array.some(t => t.id == id) =>
            ReactEvent.Mouse.preventDefault(evt)
            ReactEvent.Mouse.stopPropagation(evt)
            setDropDateKey(_ => None)
            setDragTaskId(_ => None)
            onMoveInDay(dayTasks, id, idx)
          | _ => ()
          }
        }
      }}
      onDragEnd={_ => {
        setDragTaskId(_ => None)
        setDropDateKey(_ => None)
      }}
    >
      <div className="cal-task-top">
        <button
          type_="button"
          className={isDone ? "cal-check is-done" : "cal-check"}
          ariaLabel={isDone ? `Mark "${task.title}" Todo` : `Mark "${task.title}" Done`}
          onClick={e => {
            ReactEvent.Mouse.stopPropagation(e)
            onToggleDone(task)
          }}
        >
          {React.string(isDone ? "✓" : "")}
        </button>

        <button
          type_="button"
          className={isDone ? "cal-task-title is-done" : "cal-task-title"}
          onClick={_ => onEditTask(task)}
        >
          {React.string(task.title)}
        </button>
      </div>

      <div className="cal-task-meta">
        <span> {React.string(priorityShort(task.priority))} </span>
        {if isBlocked {
          <>
            {sep}
            <span className="meta-progress"> {React.string("Blocked")} </span>
          </>
        } else {
          React.null
        }}
        {if isOverdue {
          <>
            {sep}
            <span className="meta-overdue"> {React.string("Overdue")} </span>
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
        {if !compact {
          switch projectName {
          | Some(name) =>
            <>
              {sep}
              <span> {React.string(name)} </span>
            </>
          | None => React.null
          }
        } else {
          React.null
        }}
      </div>

      {if !compact {
        switch earliestStr {
        | Some(es) if isBlocked || hasConflict =>
          <div className="cal-task-earliest mono">
            {React.string(`Eligible >= ${es}`)}
          </div>
        | _ => React.null
        }
      } else {
        React.null
      }}

      {if canMoveUp || canMoveDown {
        <div className="cal-task-reorder">
          <button
            type_="button"
            className="cal-mini-btn"
            ariaLabel={`Move "${task.title}" up`}
            disabled={!canMoveUp || busy}
            onClick={_ => onReorderDay(dayTasks, task.id, -1)}
          >
            {React.string("↑")}
          </button>
          <button
            type_="button"
            className="cal-mini-btn"
            ariaLabel={`Move "${task.title}" down`}
            disabled={!canMoveDown || busy}
            onClick={_ => onReorderDay(dayTasks, task.id, 1)}
          >
            {React.string("↓")}
          </button>
        </div>
      } else {
        React.null
      }}
    </div>
  }

  let renderQuickInline = (date: dateOnly, key: string) =>
    if quickDateKey == Some(key) {
      <form className="cal-quick-form" onSubmit={evt => submitQuickAdd(evt, date)}>
        <input
          type_="text"
          className="cal-quick-input"
          autoFocus={true}
          placeholder="New task..."
          value={quickTitle}
          onChange={e => {
            let v = ReactEvent.Form.target(e)["value"]
            setQuickTitle(_ => v)
          }}
          onKeyDown={e => {
            if ReactEvent.Keyboard.key(e) == "Escape" {
              setQuickDateKey(_ => None)
              setQuickTitle(_ => "")
            }
          }}
        />
        <div className="cal-quick-actions">
          <button type_="submit" className="cal-mini-btn is-primary" disabled={busy}>
            {React.string("Add")}
          </button>
          <button
            type_="button"
            className="cal-mini-btn"
            onClick={_ => {
              setQuickDateKey(_ => None)
              setQuickTitle(_ => "")
            }}
          >
            {React.string("Cancel")}
          </button>
        </div>
      </form>
    } else {
      React.null
    }

  let periodLabel = switch mode {
  | MonthMode =>
    switch calendarSystem {
    | Gregorian => `${monthName(viewMonth)} ${Int.toString(viewYear)}`
    | Jalali => `${Jalali.monthName(jViewMonth)} ${Int.toString(jViewYear)}`
    }
  | WeekMode =>
    let weekEnd = DateOnly.addDays(weekStart, 6)
    `${Jalali.formatShortDate(weekStart, calendarSystem)} – ${Jalali.formatShortDate(weekEnd, calendarSystem)}`
  }

  let unscheduledRaw = Queries.unscheduledTasks(appState)
  let unscheduled = Queries.filterCalendarTasks(
    unscheduledRaw,
    ~derivationsMap,
    ~projectIdFilter=projectFilterId,
    ~attention=attentionFilter,
  )
  let filterProjects = {
    let list = Array.copy(appState.projects)
    list->Array.sort((a, b) =>
      String.compare(String.toLowerCase(a.name), String.toLowerCase(b.name))
    )
    list
  }
  let attentionItems: array<(string, Queries.calendarAttention)> = [
    ("All", Queries.AllItems),
    ("Overdue", Queries.OverdueOnly),
    ("Blocked", Queries.BlockedOnly),
    ("Conflicts", Queries.ConflictsOnly),
  ]

  <>
    <div className="cal-toolbar">
      <div className="cal-nav">
        <button type_="button" className="btn btn-secondary" onClick={_ => handlePrev()}>
          {React.string("Prev")}
        </button>
        <button type_="button" className="btn btn-secondary" onClick={_ => jumpToToday()}>
          {React.string("Today")}
        </button>
        <button type_="button" className="btn btn-secondary" onClick={_ => handleNext()}>
          {React.string("Next")}
        </button>
        <h2 className="cal-period-label tabular"> {React.string(periodLabel)} </h2>
      </div>

      <div className="cal-toolbar-controls">
        <div className="segmented" role="tablist" ariaLabel="Calendar system">
          <button
            type_="button"
            role="tab"
            ariaSelected={calendarSystem == Gregorian}
            className={calendarSystem == Gregorian ? "seg-btn is-active" : "seg-btn"}
            onClick={_ => onSelectCalendarSystem(Gregorian)}
          >
            {React.string("Gregorian")}
          </button>
          <button
            type_="button"
            role="tab"
            ariaSelected={calendarSystem == Jalali}
            className={calendarSystem == Jalali ? "seg-btn is-active" : "seg-btn"}
            onClick={_ => onSelectCalendarSystem(Jalali)}
          >
            {React.string("Jalali")}
          </button>
        </div>

        <div className="segmented" role="tablist" ariaLabel="Calendar view mode">
          <button
            type_="button"
            role="tab"
            ariaSelected={mode == MonthMode}
            className={mode == MonthMode ? "seg-btn is-active" : "seg-btn"}
            onClick={_ => setMode(_ => MonthMode)}
          >
            {React.string("Month")}
          </button>
          <button
            type_="button"
            role="tab"
            ariaSelected={mode == WeekMode}
            className={mode == WeekMode ? "seg-btn is-active" : "seg-btn"}
            onClick={_ => {
              setMode(_ => WeekMode)
              setWeekStart(_ => Jalali.weekStartForDate(appState.today, calendarSystem))
            }}
          >
            {React.string("Week")}
          </button>
        </div>
      </div>
    </div>

    <div className="cal-filter-bar">
      <div className="segmented" role="tablist" ariaLabel="Filter calendar by attention state">
        {attentionItems
        ->Array.map(((label, att)) => {
          let active = attentionFilter == att
          <button
            key={label}
            type_="button"
            role="tab"
            ariaSelected={active}
            className={active ? "seg-btn is-active" : "seg-btn"}
            onClick={_ => setAttentionFilter(_ => att)}
          >
            {React.string(label)}
          </button>
        })
        ->React.array}
      </div>

      <div className="filter-controls-right">
        <select
          className="project-filter-select"
          ariaLabel="Filter calendar by project"
          value={projectFilterId->Option.getOr("")}
          onChange={e => {
            let v: string = ReactEvent.Form.target(e)["value"]
            setProjectFilterId(_ => String.length(v) == 0 ? None : Some(v))
          }}
        >
          <option value=""> {React.string("All projects")} </option>
          <option value="__none__"> {React.string("No project")} </option>
          {filterProjects
          ->Array.map(p =>
            <option key={p.id} value={p.id}>
              {React.string(p.archived ? `${p.name} (Archived)` : p.name)}
            </option>
          )
          ->React.array}
        </select>
        {if attentionFilter != Queries.AllItems || Option.isSome(projectFilterId) {
          <button
            type_="button"
            className="btn btn-ghost"
            onClick={_ => {
              setAttentionFilter(_ => Queries.AllItems)
              setProjectFilterId(_ => None)
            }}
          >
            {React.string("Clear")}
          </button>
        } else {
          React.null
        }}
      </div>
    </div>

    {switch mode {
    | MonthMode =>
      let cells = switch calendarSystem {
      | Gregorian => Scheduling.buildMonthGrid(~year=viewYear, ~month=viewMonth)->Result.getOr([])
      | Jalali => Jalali.buildJalaliMonthGrid(~jYear=jViewYear, ~jMonth=jViewMonth)
      }
      <div className="cal-surface">
        <div className="cal-weekday-row">
          {weekdayLabels
          ->Array.map(label =>
            <div key={label} className="cal-weekday-head">
              {React.string(label)}
            </div>
          )
          ->React.array}
        </div>
        <div className="cal-month-grid">
          {cells
          ->Array.map(cell => {
            let key = DateOnly.toString(cell.date)
            let isToday = DateOnly.equals(cell.date, appState.today)
            let isDropTarget = dropDateKey == Some(key)
            let dayTasks = Queries.filterCalendarTasks(
              Queries.tasksOnDate(appState, ~date=cell.date),
              ~derivationsMap,
              ~projectIdFilter=projectFilterId,
              ~attention=attentionFilter,
            )
            let cellClass = if isDropTarget {
              "cal-cell is-drop-target"
            } else if !cell.inCurrentMonth {
              "cal-cell is-outside"
            } else if isToday {
              "cal-cell is-today"
            } else {
              "cal-cell"
            }

            <div
              key={key}
              className={cellClass}
              onDragOver={evt => {
                ReactEvent.Mouse.preventDefault(evt)
                if dropDateKey != Some(key) {
                  setDropDateKey(_ => Some(key))
                }
              }}
              onDragLeave={_ => {
                if dropDateKey == Some(key) {
                  setDropDateKey(_ => None)
                }
              }}
              onDrop={evt => handleDropOnDate(evt, cell.date)}
            >
              <div className="cal-cell-head">
                <span className={isToday ? "cal-day-num is-today mono" : "cal-day-num mono"}>
                  {React.string(
                    Int.toString(
                      switch calendarSystem {
                      | Gregorian => cell.date.day
                      | Jalali => Jalali.gregorianToJalali(cell.date).day
                      },
                    ),
                  )}
                </span>
                <button
                  type_="button"
                  className="cal-add-btn"
                  ariaLabel={`Quick add task on ${key}`}
                  onClick={_ => {
                    setQuickDateKey(_ => Some(key))
                    setQuickTitle(_ => "")
                  }}
                >
                  {React.string("+")}
                </button>
              </div>

              {renderQuickInline(cell.date, key)}

              <div className="cal-cell-tasks">
                {dayTasks->Array.map(t => renderTaskCard(t, ~compact=true))->React.array}
              </div>
            </div>
          })
          ->React.array}
        </div>
      </div>
    | WeekMode =>
      let days = Scheduling.buildWeekDays(weekStart)
      <div className="cal-week-scroll">
        <div className="cal-week-grid">
          {days
          ->Array.mapWithIndex((date, dIdx) => {
            let key = DateOnly.toString(date)
            let isToday = DateOnly.equals(date, appState.today)
            let isDropTarget = dropDateKey == Some(key)
            let dayTasks = Queries.filterCalendarTasks(
              Queries.tasksOnDate(appState, ~date),
              ~derivationsMap,
              ~projectIdFilter=projectFilterId,
              ~attention=attentionFilter,
            )
            let colClass = if isDropTarget {
              "cal-week-col is-drop-target"
            } else if isToday {
              "cal-week-col is-today"
            } else {
              "cal-week-col"
            }
            let dayName = weekdayLabels->Array.get(dIdx)->Option.getOr("")

            <div
              key={key}
              className={colClass}
              onDragOver={evt => {
                ReactEvent.Mouse.preventDefault(evt)
                if dropDateKey != Some(key) {
                  setDropDateKey(_ => Some(key))
                }
              }}
              onDragLeave={_ => {
                if dropDateKey == Some(key) {
                  setDropDateKey(_ => None)
                }
              }}
              onDrop={evt => handleDropOnDate(evt, date)}
            >
              <div className="cal-week-head">
                <div>
                  <div className="cal-week-dayname"> {React.string(dayName)} </div>
                  <div className={isToday ? "cal-day-num is-today mono" : "cal-day-num mono"}>
                    {React.string({
                      let dDisplay = switch calendarSystem {
                      | Gregorian => date
                      | Jalali => Jalali.gregorianToJalali(date)
                      }
                      `${Int.toString(dDisplay.month)}/${Int.toString(dDisplay.day)}`
                    })}
                  </div>
                </div>
                <button
                  type_="button"
                  className="cal-add-btn"
                  ariaLabel={`Quick add task on ${key}`}
                  onClick={_ => {
                    setQuickDateKey(_ => Some(key))
                    setQuickTitle(_ => "")
                  }}
                >
                  {React.string("+")}
                </button>
              </div>

              {renderQuickInline(date, key)}

              <div className="cal-week-tasks">
                {if Array.length(dayTasks) == 0 {
                  <p className="cal-empty-day"> {React.string("No tasks")} </p>
                } else {
                  dayTasks
                  ->Array.mapWithIndex((t, idx) =>
                    renderTaskCard(t, ~compact=false, ~dayTasks, ~idx)
                  )
                  ->React.array
                }}
              </div>
            </div>
          })
          ->React.array}
        </div>
      </div>
    }}

    {if Array.length(unscheduled) > 0 {
      <div className="unscheduled-tray">
        <div className="unscheduled-head">
          <h3 className="section-heading"> {React.string("Unscheduled Tasks")} </h3>
          <span className="summary-meta">
            {React.string("Drag onto any day above to schedule")}
          </span>
        </div>
        <div className="unscheduled-list">
          {unscheduled
          ->Array.map(t =>
            <div
              key={t.id}
              className="cal-task is-unscheduled"
              draggable={!busy}
              onDragStart={evt => startDrag(evt, t.id)}
              onDragEnd={_ => {
                setDragTaskId(_ => None)
                setDropDateKey(_ => None)
              }}
              onClick={_ => onEditTask(t)}
            >
              <span className="cal-task-title"> {React.string(t.title)} </span>
              <span className="summary-meta"> {React.string(priorityShort(t.priority))} </span>
            </div>
          )
          ->React.array}
        </div>
      </div>
    } else {
      React.null
    }}
  </>
}
