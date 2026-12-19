// Pure Plan lifecycle, DAG step scheduling, and immutable baseline snapshots.

open Types

let validatePlanSteps = (steps: array<planStep>): result<array<string>, domainError> =>
  if Array.length(steps) == 0 {
    Error(EmptyPlanSteps)
  } else {
    let nodeIds = steps->Array.map(s => s.id)
    let edges = []
    let validationError = ref(None)
    steps->Array.forEach(step => {
      if Option.isNone(validationError.contents) {
        switch Validation.validateTaskTitle(step.title) {
        | Error(e) => validationError := Some(e)
        | Ok(_) =>
          if step.dayOffset < 0 {
            validationError := Some(NegativeValue({field: "Day offset", value: step.dayOffset}))
          } else {
            step.predecessorIds->Array.forEach(predId => Array.push(edges, (predId, step.id)))
          }
        }
      }
    })
    switch validationError.contents {
    | Some(err) => Error(err)
    | None => Dependency.topologicalSort(nodeIds, edges)
    }
  }

// Computes planned calendar dates for every step in a validated DAG.
// Root steps start at startDate + dayOffset.
// Dependent steps start at max(predecessorDate) + dayOffset.
let calculateSchedule = (plan: plan, ~startDate: dateOnly): result<
  array<baselineEntry>,
  domainError,
> =>
  validatePlanSteps(plan.steps)->Result.map(order => {
    let stepById: Map.t<string, planStep> = Map.make()
    plan.steps->Array.forEach(s => Map.set(stepById, s.id, s))

    let plannedById: Map.t<string, dateOnly> = Map.make()
    let entries = []

    order->Array.forEach(stepId => {
      let step = Map.get(stepById, stepId)->Option.getUnsafe
      let plannedDate = if Array.length(step.predecessorIds) == 0 {
        DateOnly.addDays(startDate, step.dayOffset)
      } else {
        let latestParent = ref(None)
        step.predecessorIds->Array.forEach(predId => {
          switch Map.get(plannedById, predId) {
          | None => ()
          | Some(pd) =>
            latestParent := switch latestParent.contents {
            | None => Some(pd)
            | Some(curr) => Some(DateOnly.max(curr, pd))
            }
          }
        })
        let anchor = latestParent.contents->Option.getOr(startDate)
        DateOnly.addDays(anchor, step.dayOffset)
      }
      Map.set(plannedById, step.id, plannedDate)
      Array.push(entries, {stepId: step.id, plannedDate})
    })

    entries
  })

let createDraft = (
  ~id: string,
  ~projectId: option<string>,
  ~name: string,
  ~description: string="",
  ~steps: array<planStep>=[],
  ~now: timestamp,
): result<plan, domainError> =>
  switch (Validation.validatePlanName(name), Validation.validateOptionalDescription(description)) {
  | (Error(e), _) => Error(e)
  | (_, Error(e)) => Error(e)
  | (Ok(cleanName), Ok(cleanDesc)) =>
    Ok({
      id,
      projectId,
      name: cleanName,
      description: cleanDesc,
      status: Draft,
      steps,
      baseline: None,
      createdAt: now,
      activatedAt: None,
    })
  }

// Activates a Draft plan by validating its DAG, computing planned dates,
// freezing an immutable baseline snapshot, and marking status Active.
let activate = (plan: plan, ~startDate: dateOnly, ~now: timestamp): result<plan, domainError> =>
  switch (plan.status, plan.baseline) {
  | (_, Some(_)) => Error(BaselineImmutable)
  | (Active | Completed | Archived, None) =>
    Error(InvalidPlanTransition({from: plan.status, to: Active}))
  | (Draft, None) =>
    calculateSchedule(plan, ~startDate)->Result.map(entries => {
      ...plan,
      status: Active,
      baseline: Some({
        activatedAt: now,
        startDate,
        entries,
      }),
      activatedAt: Some(now),
    })
  }

let findBaselineDate = (plan: plan, stepId: string): option<dateOnly> =>
  switch plan.baseline {
  | None => None
  | Some(bl) =>
    bl.entries
    ->Array.find(entry => entry.stepId == stepId)
    ->Option.map(entry => entry.plannedDate)
  }

let transitionStatus = (plan: plan, nextStatus: planStatus): result<plan, domainError> =>
  Validation.validatePlanTransition(plan.status, nextStatus)->Result.map(_ => {
    ...plan,
    status: nextStatus,
  })

// Computes topological column depth (longest predecessor path) for SVG DAG rendering.
let computeStepLayers = (steps: array<planStep>): result<array<(planStep, int)>, domainError> =>
  validatePlanSteps(steps)->Result.map(order => {
    let stepById = Map.make()
    steps->Array.forEach(s => Map.set(stepById, s.id, s))
    let depthById = Map.make()
    order->Array.forEach(stepId => {
      let step = Map.get(stepById, stepId)->Option.getUnsafe
      let maxPredDepth = ref(-1)
      step.predecessorIds->Array.forEach(predId => {
        switch Map.get(depthById, predId) {
        | Some(d) if d > maxPredDepth.contents => maxPredDepth := d
        | _ => ()
        }
      })
      Map.set(depthById, step.id, maxPredDepth.contents + 1)
    })
    steps->Array.map(s => (s, Map.get(depthById, s.id)->Option.getOr(0)))
  })
