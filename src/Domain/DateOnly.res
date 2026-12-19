// DST-safe civil calendar date arithmetic ("YYYY-MM-DD").
// Uses integer proleptic Gregorian day numbers (Howard Hinnant's algorithm)
// instead of elapsed 24-hour durations.

open Types

let isLeapYear = (year: int): bool =>
  (mod(year, 4) == 0 && mod(year, 100) != 0) || mod(year, 400) == 0

let daysInMonth = (year: int, month: int): int =>
  switch month {
  | 1 | 3 | 5 | 7 | 8 | 10 | 12 => 31
  | 4 | 6 | 9 | 11 => 30
  | 2 => isLeapYear(year) ? 29 : 28
  | _ => 0
  }

let make = (year: int, month: int, day: int): result<dateOnly, domainError> => {
  let maxDay = daysInMonth(year, month)
  if year < 1970 || year > 9999 || month < 1 || month > 12 || day < 1 || day > maxDay {
    let raw = `${Int.toString(year)}-${Int.toString(month)}-${Int.toString(day)}`
    Error(InvalidDate(raw))
  } else {
    Ok({year, month, day})
  }
}

let pad2 = (n: int): string => n < 10 ? `0${Int.toString(n)}` : Int.toString(n)

let pad4 = (n: int): string => {
  if n < 10 {
    `000${Int.toString(n)}`
  } else if n < 100 {
    `00${Int.toString(n)}`
  } else if n < 1000 {
    `0${Int.toString(n)}`
  } else {
    Int.toString(n)
  }
}

let toString = (d: dateOnly): string => `${pad4(d.year)}-${pad2(d.month)}-${pad2(d.day)}`

let isAllDigits = (s: string): bool => {
  let len = String.length(s)
  if len == 0 {
    false
  } else {
    let ok = ref(true)
    for i in 0 to len - 1 {
      switch String.charCodeAt(s, i) {
      | Some(code) if code >= 48 && code <= 57 => ()
      | _ => ok := false
      }
    }
    ok.contents
  }
}

let fromString = (raw: string): result<dateOnly, domainError> => {
  let trimmed = String.trim(raw)
  let parts = String.split(trimmed, "-")
  if Array.length(parts) != 3 {
    Error(InvalidDate(raw))
  } else {
    let yStr = parts->Array.getUnsafe(0)
    let mStr = parts->Array.getUnsafe(1)
    let dStr = parts->Array.getUnsafe(2)
    if (
      String.length(yStr) != 4 ||
      String.length(mStr) != 2 ||
      String.length(dStr) != 2 ||
      !isAllDigits(yStr) ||
      !isAllDigits(mStr) ||
      !isAllDigits(dStr)
    ) {
      Error(InvalidDate(raw))
    } else {
      switch (Int.fromString(yStr), Int.fromString(mStr), Int.fromString(dStr)) {
      | (Some(y), Some(m), Some(d)) => make(y, m, d)
      | _ => Error(InvalidDate(raw))
      }
    }
  }
}

// Floor division for integers (handles negative numerators cleanly).
let floorDiv = (a: int, b: int): int => {
  let q = a / b
  let r = mod(a, b)
  if r != 0 && ((r < 0) != (b < 0)) {
    q - 1
  } else {
    q
  }
}

// Convert civil date to days since 1970-01-01.
let toEpochDay = (d: dateOnly): int => {
  let y = d.month <= 2 ? d.year - 1 : d.year
  let era = floorDiv(y, 400)
  let yoe = y - era * 400
  let mp = d.month + (d.month > 2 ? -3 : 9)
  let doy = (153 * mp + 2) / 5 + d.day - 1
  let doe = yoe * 365 + yoe / 4 - yoe / 100 + doy
  era * 146097 + doe - 719468
}

// Convert days since 1970-01-01 back to civil date.
let fromEpochDay = (z: int): dateOnly => {
  let zShifted = z + 719468
  let era = floorDiv(zShifted, 146097)
  let doe = zShifted - era * 146097
  let yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
  let y = yoe + era * 400
  let doy = doe - (365 * yoe + yoe / 4 - yoe / 100)
  let mp = (5 * doy + 2) / 153
  let day = doy - (153 * mp + 2) / 5 + 1
  let month = mp + (mp < 10 ? 3 : -9)
  let year = y + (month <= 2 ? 1 : 0)
  {year, month, day}
}

let addDays = (d: dateOnly, days: int): dateOnly => fromEpochDay(toEpochDay(d) + days)

// Signed calendar days: (a - b). Positive if a is later than b.
let diffDays = (a: dateOnly, b: dateOnly): int => toEpochDay(a) - toEpochDay(b)

let compare = (a: dateOnly, b: dateOnly): int => diffDays(a, b)

let equals = (a: dateOnly, b: dateOnly): bool => toEpochDay(a) == toEpochDay(b)

let isBefore = (a: dateOnly, b: dateOnly): bool => toEpochDay(a) < toEpochDay(b)

let isAfter = (a: dateOnly, b: dateOnly): bool => toEpochDay(a) > toEpochDay(b)

let max = (a: dateOnly, b: dateOnly): dateOnly => isBefore(a, b) ? b : a

let min = (a: dateOnly, b: dateOnly): dateOnly => isAfter(a, b) ? b : a

// Map an epoch timestamp to the local calendar DateOnly.
let fromLocalTimestamp = (ts: timestamp): dateOnly => {
  let dt = Date.fromTime(ts)
  {
    year: Date.getFullYear(dt),
    month: Date.getMonth(dt) + 1,
    day: Date.getDate(dt),
  }
}

// ISO weekday: 0 = Monday .. 6 = Sunday (1970-01-01 was Thursday = 3).
let weekdayMondayFirst = (d: dateOnly): int => {
  let raw = mod(toEpochDay(d) + 3, 7)
  raw < 0 ? raw + 7 : raw
}

let formatShort = (d: dateOnly): string => {
  let monthName = switch d.month {
  | 1 => "Jan"
  | 2 => "Feb"
  | 3 => "Mar"
  | 4 => "Apr"
  | 5 => "May"
  | 6 => "Jun"
  | 7 => "Jul"
  | 8 => "Aug"
  | 9 => "Sep"
  | 10 => "Oct"
  | 11 => "Nov"
  | 12 => "Dec"
  | _ => ""
  }
  `${monthName} ${Int.toString(d.day)}, ${Int.toString(d.year)}`
}
