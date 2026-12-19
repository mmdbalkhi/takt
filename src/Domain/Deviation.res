// Pure deviation tracking comparing baseline planned date, current scheduled date,
// and actual completion date using local calendar days.

open Types

let calculate = (
  ~plannedDate: option<dateOnly>,
  ~scheduledDate: option<dateOnly>,
  ~completedAt: option<timestamp>,
  ~status: taskStatus,
  ~today: dateOnly,
): deviationReport => {
  let actualCompletedDate = completedAt->Option.map(DateOnly.fromLocalTimestamp)

  let scheduleShiftDays = switch (plannedDate, scheduledDate) {
  | (Some(planned), Some(scheduled)) => Some(DateOnly.diffDays(scheduled, planned))
  | _ => None
  }

  let completionShiftDays = switch (plannedDate, actualCompletedDate) {
  | (Some(planned), Some(actual)) => Some(DateOnly.diffDays(actual, planned))
  | _ => None
  }

  let overdueDays = if isTerminalStatus(status) {
    None
  } else {
    let refDate = switch (scheduledDate, plannedDate) {
    | (Some(s), _) => Some(s)
    | (None, Some(p)) => Some(p)
    | (None, None) => None
    }
    switch refDate {
    | Some(d) if DateOnly.isBefore(d, today) => Some(DateOnly.diffDays(today, d))
    | _ => None
    }
  }

  {
    plannedDate,
    scheduledDate,
    actualCompletedDate,
    scheduleShiftDays,
    completionShiftDays,
    overdueDays,
  }
}

let formatDaysLabel = (days: int, ~earlyWord: string, ~lateWord: string, ~zeroLabel: string): string =>
  if days == 0 {
    zeroLabel
  } else if days > 0 {
    let unit = days == 1 ? "day" : "days"
    `${lateWord} ${Int.toString(days)} ${unit} later`
  } else {
    let absDays = -days
    let unit = absDays == 1 ? "day" : "days"
    `${earlyWord} ${Int.toString(absDays)} ${unit} earlier`
  }

let summarize = (report: deviationReport): string =>
  switch report.completionShiftDays {
  | Some(days) =>
    formatDaysLabel(
      days,
      ~earlyWord="Completed",
      ~lateWord="Completed",
      ~zeroLabel="Completed on planned date",
    )
  | None =>
    switch report.overdueDays {
    | Some(days) if days > 0 =>
      let unit = days == 1 ? "day" : "days"
      `Overdue by ${Int.toString(days)} ${unit}`
    | _ =>
      switch report.scheduleShiftDays {
      | Some(days) =>
        formatDaysLabel(
          days,
          ~earlyWord="Moved",
          ~lateWord="Moved",
          ~zeroLabel="Schedule unchanged",
        )
      | None => "No baseline date"
      }
    }
  }
