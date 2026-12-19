// Pure Jalali (Solar Hijri / Persian) calendar conversion and formatting.
// Canonical stored/serialized dates remain Gregorian DateOnly ("YYYY-MM-DD").
// Uses the Borkowski / jalaali-js algorithm (valid across 1800–2256+ CE).

open Types

let breaks: array<int> = [
  -61, 9, 38, 199, 426, 686, 756, 818, 1111, 1181, 1210, 1635, 2060, 2097, 2192, 2262, 2324, 2394,
  2456, 3178,
]

type jalCalResult = {
  leap: int,
  gy: int,
  march: int,
}

let jalCal = (jy: int): jalCalResult => {
  let bl = Array.length(breaks)
  let gy = jy + 621
  let leapJ = ref(-14)
  let jp = ref(breaks->Array.getUnsafe(0))
  let jump = ref(0)
  let stopped = ref(false)
  let i = ref(1)

  while i.contents < bl && !stopped.contents {
    let jm = breaks->Array.getUnsafe(i.contents)
    jump := jm - jp.contents
    if jy < jm {
      stopped := true
    } else {
      leapJ := leapJ.contents + jump.contents / 33 * 8 + mod(jump.contents, 33) / 4
      jp := jm
    }
    i := i.contents + 1
  }

  let n = ref(jy - jp.contents)
  leapJ := leapJ.contents + n.contents / 33 * 8 + (mod(n.contents, 33) + 3) / 4
  if mod(jump.contents, 33) == 4 && jump.contents - n.contents == 4 {
    leapJ := leapJ.contents + 1
  }

  let leapG = gy / 4 - (gy / 100 + 1) * 3 / 4 - 150
  let march = 20 + leapJ.contents - leapG

  if jump.contents - n.contents < 6 {
    n := n.contents - jump.contents + (jump.contents + 4) / 33 * 33
  }
  let rawLeap = mod(mod(n.contents + 1, 33) - 1, 4)
  let leap = rawLeap < 0 ? rawLeap + 4 : rawLeap

  {leap, gy, march}
}

let isLeapJalaliYear = (jy: int): bool => jalCal(jy).leap == 0

let daysInJalaliMonth = (jy: int, jm: int): int =>
  if jm >= 1 && jm <= 6 {
    31
  } else if jm >= 7 && jm <= 11 {
    30
  } else if jm == 12 {
    isLeapJalaliYear(jy) ? 30 : 29
  } else {
    0
  }

let monthName = (jm: int): string =>
  switch jm {
  | 1 => "Farvardin"
  | 2 => "Ordibehesht"
  | 3 => "Khordad"
  | 4 => "Tir"
  | 5 => "Mordad"
  | 6 => "Shahrivar"
  | 7 => "Mehr"
  | 8 => "Aban"
  | 9 => "Azar"
  | 10 => "Dey"
  | 11 => "Bahman"
  | 12 => "Esfand"
  | _ => ""
  }

let monthShortName = (jm: int): string =>
  switch jm {
  | 1 => "Far"
  | 2 => "Ord"
  | 3 => "Kho"
  | 4 => "Tir"
  | 5 => "Mor"
  | 6 => "Sha"
  | 7 => "Meh"
  | 8 => "Aba"
  | 9 => "Aza"
  | 10 => "Dey"
  | 11 => "Bah"
  | 12 => "Esf"
  | _ => ""
  }

let jalaliToEpochDay = (jy: int, jm: int, jd: int): int => {
  let r = jalCal(jy)
  let marchEpoch = DateOnly.toEpochDay({year: r.gy, month: 3, day: r.march})
  marchEpoch + (jm - 1) * 31 - jm / 7 * (jm - 7) + jd - 1
}

let jalaliToGregorian = (jy: int, jm: int, jd: int): dateOnly =>
  DateOnly.fromEpochDay(jalaliToEpochDay(jy, jm, jd))

let gregorianToJalali = (d: dateOnly): dateOnly => {
  let jdn = DateOnly.toEpochDay(d)
  let gy = d.year
  let jy = gy - 621
  let r = jalCal(jy)
  let jdn1f = DateOnly.toEpochDay({year: gy, month: 3, day: r.march})
  let k = jdn - jdn1f

  if k >= 0 {
    if k <= 185 {
      let jm = 1 + k / 31
      let jd = mod(k, 31) + 1
      {year: jy, month: jm, day: jd}
    } else {
      let k2 = k - 186
      let jm = 7 + k2 / 30
      let jd = mod(k2, 30) + 1
      {year: jy, month: jm, day: jd}
    }
  } else {
    let kPrev = k + 179 + (r.leap == 1 ? 1 : 0)
    let jm = 7 + kPrev / 30
    let jd = mod(kPrev, 30) + 1
    {year: jy - 1, month: jm, day: jd}
  }
}

let stepJalaliMonth = (jYear: int, jMonth: int, delta: int): (int, int) => {
  let total = jYear * 12 + (jMonth - 1) + delta
  let nextYear = DateOnly.floorDiv(total, 12)
  let r = mod(total, 12)
  let nextMonth = (r < 0 ? r + 12 : r) + 1
  (nextYear, nextMonth)
}

// Saturday-first weekday index: 0 = Sat, 1 = Sun, 2 = Mon .. 6 = Fri.
let weekdaySaturdayFirst = (d: dateOnly): int => {
  let monIdx = DateOnly.weekdayMondayFirst(d)
  mod(monIdx + 2, 7)
}

let weekStartForDate = (date: dateOnly, system: calendarSystem): dateOnly =>
  switch system {
  | Gregorian => Scheduling.weekStartForDate(date)
  | Jalali => DateOnly.addDays(date, -weekdaySaturdayFirst(date))
  }

// Builds a Saturday-first calendar matrix covering an entire Jalali month.
// Each cell carries its canonical Gregorian dateOnly for storage and scheduling.
let buildJalaliMonthGrid = (~jYear: int, ~jMonth: int): array<Scheduling.calendarDay> => {
  let firstOfMonth = jalaliToGregorian(jYear, jMonth, 1)
  let lead = weekdaySaturdayFirst(firstOfMonth)
  let dim = daysInJalaliMonth(jYear, jMonth)
  let totalUsed = lead + dim
  let cellCount = mod(totalUsed, 7) == 0 ? totalUsed : totalUsed + (7 - mod(totalUsed, 7))
  let gridStart = DateOnly.addDays(firstOfMonth, -lead)
  let cells = []
  for i in 0 to cellCount - 1 {
    let gDate = DateOnly.addDays(gridStart, i)
    let jDate = gregorianToJalali(gDate)
    Array.push(
      cells,
      {
        Scheduling.date: gDate,
        inCurrentMonth: jDate.year == jYear && jDate.month == jMonth,
      },
    )
  }
  cells
}

let formatNumeric = (d: dateOnly): string => {
  let j = gregorianToJalali(d)
  `${DateOnly.pad4(j.year)}/${DateOnly.pad2(j.month)}/${DateOnly.pad2(j.day)}`
}

let formatShort = (d: dateOnly): string => {
  let j = gregorianToJalali(d)
  `${Int.toString(j.day)} ${monthShortName(j.month)} ${Int.toString(j.year)}`
}

let formatDate = (d: dateOnly, system: calendarSystem): string =>
  switch system {
  | Gregorian => DateOnly.toString(d)
  | Jalali => formatNumeric(d)
  }

let formatShortDate = (d: dateOnly, system: calendarSystem): string =>
  switch system {
  | Gregorian => DateOnly.formatShort(d)
  | Jalali => formatShort(d)
  }

let formatTimestamp = (ts: timestamp, system: calendarSystem): string => {
  let dt = Date.fromTime(ts)
  let datePart = formatDate(DateOnly.fromLocalTimestamp(ts), system)
  let hh = DateOnly.pad2(Date.getHours(dt))
  let mm = DateOnly.pad2(Date.getMinutes(dt))
  `${datePart} ${hh}:${mm}`
}
