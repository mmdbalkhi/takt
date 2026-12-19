// Pure domain validation rules.

open Types

let maxTitleLength = 500
let maxDescriptionLength = 4000
let maxTagLength = 64

let validateRequiredText = (raw: string, field: string, maxLen: int): result<
  string,
  domainError,
> => {
  let trimmed = String.trim(raw)
  if String.length(trimmed) == 0 {
    Error(EmptyField(field))
  } else if String.length(trimmed) > maxLen {
    Error(FieldTooLong({field, maxLength: maxLen}))
  } else {
    Ok(trimmed)
  }
}

let validateOptionalDescription = (raw: string): result<string, domainError> => {
  let trimmed = String.trim(raw)
  if String.length(trimmed) > maxDescriptionLength {
    Error(FieldTooLong({field: "Description", maxLength: maxDescriptionLength}))
  } else {
    Ok(trimmed)
  }
}

let validateTaskTitle = (title: string): result<string, domainError> =>
  validateRequiredText(title, "Task title", maxTitleLength)

let validateProjectName = (name: string): result<string, domainError> =>
  validateRequiredText(name, "Project name", maxTitleLength)

let validatePlanName = (name: string): result<string, domainError> =>
  validateRequiredText(name, "Plan name", maxTitleLength)

let validateEstimatedMinutes = (minutes: option<int>): result<option<int>, domainError> =>
  switch minutes {
  | None => Ok(None)
  | Some(m) if m < 0 => Error(NegativeValue({field: "Estimated minutes", value: m}))
  | Some(m) => Ok(Some(m))
  }

let normalizeTags = (tags: array<string>): array<string> => {
  let seen = Set.make()
  let result = []
  tags->Array.forEach(tag => {
    let clean = String.trim(tag)->String.toLowerCase
    if (
      String.length(clean) > 0 &&
      String.length(clean) <= maxTagLength &&
      !Set.has(seen, clean)
    ) {
      Set.add(seen, clean)
      Array.push(result, clean)
    }
  })
  result
}

// Explicit task state transition policy:
// - Any active state (Inbox/Todo/InProgress) can transition to any other state.
// - Done can reopen to Todo or InProgress (or remain Done).
// - Cancelled can reopen to Inbox or Todo (or remain Cancelled).
// - Direct Done <-> Cancelled jumps are disallowed (must reopen first for clear audit trail).
let validateTaskTransition = (from: taskStatus, to: taskStatus): result<unit, domainError> =>
  switch (from, to) {
  | (a, b) if a == b => Ok()
  | (Inbox | Todo | InProgress, _) => Ok()
  | (Done, Todo | InProgress) => Ok()
  | (Cancelled, Inbox | Todo) => Ok()
  | _ => Error(InvalidStatusTransition({from, to}))
  }

let validatePlanTransition = (from: planStatus, to: planStatus): result<unit, domainError> =>
  switch (from, to) {
  | (a, b) if a == b => Ok()
  | (Draft, Active | Archived) => Ok()
  | (Active, Completed | Archived) => Ok()
  | (Completed, Archived) => Ok()
  | _ => Error(InvalidPlanTransition({from, to}))
  }

let validateWorkSession = (startedAt: timestamp, endedAt: timestamp): result<unit, domainError> =>
  if endedAt < startedAt {
    Error(InvalidDuration)
  } else {
    Ok()
  }

let validateLagDays = (lagDays: int): result<int, domainError> =>
  if lagDays < 0 {
    Error(NegativeLagDays(lagDays))
  } else {
    Ok(lagDays)
  }

let validateHexColor = (color: string): string => {
  let trimmed = String.trim(color)
  let len = String.length(trimmed)
  if len == 7 && String.startsWith(trimmed, "#") {
    trimmed
  } else {
    "#335C67"
  }
}
