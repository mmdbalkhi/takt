// Persistent global focus timer bar (Stopwatch & Countdown) with Pause/Resume,
// estimate comparison, and reload-safe elapsed calculation.

open Types

let formatClock = (totalSeconds: int): string => {
  let clamped = totalSeconds < 0 ? 0 : totalSeconds
  let hrs = clamped / 3600
  let mins = mod(clamped, 3600) / 60
  let secs = mod(clamped, 60)
  let pad = n => n < 10 ? `0${Int.toString(n)}` : Int.toString(n)
  if hrs > 0 {
    `${Int.toString(hrs)}:${pad(mins)}:${pad(secs)}`
  } else {
    `${pad(mins)}:${pad(secs)}`
  }
}

let elapsedMsFor = (timer: focusTimerState, ~nowMs: float): float =>
  switch (timer.running, timer.startedAtMs) {
  | (true, Some(startMs)) =>
    let live = nowMs -. startMs
    timer.accumulatedMs +. (live < 0.0 ? 0.0 : live)
  | _ => timer.accumulatedMs
  }

@react.component
let make = (
  ~timer: focusTimerState,
  ~task: option<task>,
  ~loggedMinutes: int,
  ~busy: bool,
  ~onToggleRunning: unit => unit,
  ~onChangeMode: (timerMode, int) => unit,
  ~onStopAndLog: (~minutes: int, ~note: string) => unit,
  ~onDiscard: unit => unit,
  ~onOpenTask: task => unit,
) => {
  let (nowMs, setNowMs) = React.useState(() => Browser.nowMs())
  let notifiedRef = React.useRef(false)
  let (note, setNote) = React.useState(() => "")
  let (chimeEnabled, setChimeEnabled) = React.useState(() => Browser.getChimeEnabled())

  React.useEffect1(() => {
    notifiedRef.current = false
    None
  }, [timer.taskId, timerModeToString(timer.mode), Int.toString(timer.targetMinutes)])

  React.useEffect1(() => {
    if !timer.running {
      None
    } else {
      let setup: (unit => unit) => int = %raw(`function (cb) {
        return window.setInterval(cb, 1000);
      }`)
      let clear: int => unit = %raw(`function (id) {
        window.clearInterval(id);
      }`)
      let tick = () => setNowMs(_ => Browser.nowMs())
      tick()
      let id = setup(tick)
      Some(() => clear(id))
    }
  }, [timer.running])

  let elapsedMs = elapsedMsFor(timer, ~nowMs)
  let elapsedSec = Float.toInt(Math.floor(elapsedMs /. 1000.0))
  let targetSec = timer.targetMinutes * 60
  let remainingSec = targetSec - elapsedSec
  let isFinished = timer.mode == Countdown && remainingSec <= 0

  React.useEffect1(() => {
    if isFinished && timer.running && !notifiedRef.current {
      notifiedRef.current = true
      if chimeEnabled {
        Browser.playTimerChime()
      }
      let title = task->Option.mapOr("Focus task", t => t.title)
      Browser.notifyUser("Takt Focus Complete", `${Int.toString(timer.targetMinutes)}m finished on "${title}"`)
    }
    None
  }, [isFinished])

  let displayClock = switch timer.mode {
  | Stopwatch => formatClock(elapsedSec)
  | Countdown =>
    remainingSec >= 0 ? formatClock(remainingSec) : `+${formatClock(-remainingSec)}`
  }

  let estText = switch task->Option.flatMap(t => t.estimatedMinutes) {
  | Some(est) => `${Int.toString(loggedMinutes)}m / ${Int.toString(est)}m est`
  | None => `${Int.toString(loggedMinutes)}m logged`
  }

  let taskLabel = task->Option.mapOr("Task removed", t => t.title)
  let modeClass = isFinished ? "focus-timer-bar is-finished" : "focus-timer-bar"

  <div className={modeClass} role="region" ariaLabel="Active focus timer">
    <div className="focus-timer-left">
      <span className="focus-clock mono"> {React.string(displayClock)} </span>
      <div className="focus-task-info">
        {switch task {
        | Some(t) =>
          <button type_="button" className="inline-link-btn" onClick={_ => onOpenTask(t)}>
            {React.string(taskLabel)}
          </button>
        | None => <span className="event-type"> {React.string(taskLabel)} </span>
        }}
        <span className="summary-meta mono">
          {React.string(`${timer.running ? "Running" : "Paused"} · ${estText}`)}
        </span>
      </div>
    </div>

    <div className="focus-timer-controls">
      <div className="segmented" role="tablist" ariaLabel="Timer mode">
        <button
          type_="button"
          role="tab"
          ariaSelected={timer.mode == Stopwatch}
          className={timer.mode == Stopwatch ? "seg-btn is-active" : "seg-btn"}
          onClick={_ => onChangeMode(Stopwatch, timer.targetMinutes)}
        >
          {React.string("Stopwatch")}
        </button>
        <button
          type_="button"
          role="tab"
          ariaSelected={timer.mode == Countdown && timer.targetMinutes == 25}
          className={timer.mode == Countdown && timer.targetMinutes == 25
            ? "seg-btn is-active"
            : "seg-btn"}
          onClick={_ => onChangeMode(Countdown, 25)}
        >
          {React.string("25m")}
        </button>
        <button
          type_="button"
          role="tab"
          ariaSelected={timer.mode == Countdown && timer.targetMinutes == 45}
          className={timer.mode == Countdown && timer.targetMinutes == 45
            ? "seg-btn is-active"
            : "seg-btn"}
          onClick={_ => onChangeMode(Countdown, 45)}
        >
          {React.string("45m")}
        </button>
      </div>

      <input
        type_="text"
        className="focus-note-input"
        ariaLabel="Focus session note"
        placeholder="Session note..."
        value={note}
        onChange={e => {
          let v = ReactEvent.Form.target(e)["value"]
          setNote(_ => v)
        }}
      />

      <button type_="button" className="btn btn-secondary" onClick={_ => onToggleRunning()}>
        {React.string(timer.running ? "Pause" : "Resume")}
      </button>

      <button
        type_="button"
        className="btn btn-primary"
        disabled={busy}
        onClick={_ => {
          let rawMins = Float.toInt(Math.round(elapsedMs /. 60000.0))
          let clampedMins = rawMins < 1 ? 1 : rawMins
          let finalNote =
            String.length(String.trim(note)) == 0
              ? timer.mode == Countdown ? "Focus session" : "Timed session"
              : note
          onStopAndLog(~minutes=clampedMins, ~note=finalNote)
          setNote(_ => "")
        }}
      >
        {React.string("Stop & Log")}
      </button>

      <button
        type_="button"
        className="btn btn-ghost"
        ariaPressed={chimeEnabled ? #"true" : #"false"}
        ariaLabel={chimeEnabled ? "Mute completion chime" : "Enable completion chime"}
        onClick={_ => {
          let next = !chimeEnabled
          setChimeEnabled(_ => next)
          Browser.setChimeEnabled(next)
          if next {
            Browser.playTimerChime()
          }
        }}
      >
        {React.string(chimeEnabled ? "Chime" : "Muted")}
      </button>

      <button type_="button" className="btn btn-ghost" onClick={_ => onDiscard()}>
        {React.string("Discard")}
      </button>
    </div>
  </div>
}
