// Pure Project domain operations.

open Types

let create = (
  ~id: string,
  ~name: string,
  ~description: string="",
  ~color: string="#2563EB",
  ~now: timestamp,
): result<project, domainError> =>
  switch (
    Validation.validateProjectName(name),
    Validation.validateOptionalDescription(description),
  ) {
  | (Error(e), _) => Error(e)
  | (_, Error(e)) => Error(e)
  | (Ok(cleanName), Ok(cleanDesc)) =>
    Ok({
      id,
      name: cleanName,
      description: cleanDesc,
      color: Validation.validateHexColor(color),
      archived: false,
      createdAt: now,
      updatedAt: now,
    })
  }

let rename = (project: project, ~name: string, ~now: timestamp): result<project, domainError> =>
  Validation.validateProjectName(name)->Result.map(cleanName => {
    ...project,
    name: cleanName,
    updatedAt: now,
  })

let update = (
  project: project,
  ~name: string,
  ~description: string,
  ~color: string,
  ~archived: bool,
  ~now: timestamp,
): result<project, domainError> =>
  switch (
    Validation.validateProjectName(name),
    Validation.validateOptionalDescription(description),
  ) {
  | (Error(e), _) => Error(e)
  | (_, Error(e)) => Error(e)
  | (Ok(cleanName), Ok(cleanDesc)) =>
    Ok({
      ...project,
      name: cleanName,
      description: cleanDesc,
      color: Validation.validateHexColor(color),
      archived,
      updatedAt: now,
    })
  }

let setArchived = (project: project, ~archived: bool, ~now: timestamp): project => {
  ...project,
  archived,
  updatedAt: now,
}
