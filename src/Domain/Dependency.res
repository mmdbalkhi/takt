// Pure DAG validation and topological sorting (Kahn's algorithm).

open Types

let makeDependencyId = (predecessorId: string, successorId: string): string =>
  `${predecessorId}->${successorId}`

let makeDependency = (~predecessorId: string, ~successorId: string, ~lagDays: int=0): result<
  dependency,
  domainError,
> =>
  if predecessorId == successorId {
    Error(SelfDependency(predecessorId))
  } else {
    Validation.validateLagDays(lagDays)->Result.map(validLag => {
      id: makeDependencyId(predecessorId, successorId),
      predecessorId,
      successorId,
      lagDays: validLag,
    })
  }

// Validates a generic DAG given node IDs and directed edges (predecessor -> successor).
// Returns a deterministic topological ordering of node IDs on success.
let topologicalSort = (
  nodeIds: array<string>,
  edges: array<(string, string)>,
): result<array<string>, domainError> => {
  let idSet: Set.t<string> = Set.make()
  let duplicateError = ref(None)

  nodeIds->Array.forEach(id => {
    if Set.has(idSet, id) && Option.isNone(duplicateError.contents) {
      duplicateError := Some(DuplicateId(id))
    } else {
      Set.add(idSet, id)
    }
  })

  switch duplicateError.contents {
  | Some(err) => Error(err)
  | None =>
    let indegree: Map.t<string, int> = Map.make()
    let children: Map.t<string, array<string>> = Map.make()
    nodeIds->Array.forEach(id => {
      Map.set(indegree, id, 0)
      Map.set(children, id, [])
    })

    let edgeError = ref(None)
    edges->Array.forEach(((pred, succ)) => {
      if Option.isNone(edgeError.contents) {
        if pred == succ {
          edgeError := Some(SelfDependency(pred))
        } else if !Set.has(idSet, pred) {
          edgeError := Some(MissingPredecessor(pred))
        } else if !Set.has(idSet, succ) {
          edgeError := Some(MissingPredecessor(succ))
        } else {
          let currIn = Map.get(indegree, succ)->Option.getOr(0)
          Map.set(indegree, succ, currIn + 1)
          let kids = Map.get(children, pred)->Option.getOr([])
          Array.push(kids, succ)
        }
      }
    })

    switch edgeError.contents {
    | Some(err) => Error(err)
    | None =>
      let queue = []
      nodeIds->Array.forEach(id => {
        if Map.get(indegree, id)->Option.getOr(0) == 0 {
          Array.push(queue, id)
        }
      })

      let order = []
      let head = ref(0)
      while head.contents < Array.length(queue) {
        let curr = queue->Array.getUnsafe(head.contents)
        head := head.contents + 1
        Array.push(order, curr)

        let kids = Map.get(children, curr)->Option.getOr([])
        kids->Array.forEach(child => {
          let nextDeg = Map.get(indegree, child)->Option.getOr(0) - 1
          Map.set(indegree, child, nextDeg)
          if nextDeg == 0 {
            Array.push(queue, child)
          }
        })
      }

      if Array.length(order) != Array.length(nodeIds) {
        Error(DependencyCycle)
      } else {
        Ok(order)
      }
    }
  }
}

let validateDependencies = (
  taskIds: array<string>,
  dependencies: array<dependency>,
): result<array<string>, domainError> => {
  let lagErr = ref(None)
  let edges = []
  dependencies->Array.forEach(dep => {
    if Option.isNone(lagErr.contents) {
      if dep.lagDays < 0 {
        lagErr := Some(NegativeLagDays(dep.lagDays))
      } else {
        Array.push(edges, (dep.predecessorId, dep.successorId))
      }
    }
  })

  switch lagErr.contents {
  | Some(err) => Error(err)
  | None => topologicalSort(taskIds, edges)
  }
}

let canAddDependency = (
  taskIds: array<string>,
  existing: array<dependency>,
  candidate: dependency,
): result<array<dependency>, domainError> =>
  if candidate.predecessorId == candidate.successorId {
    Error(SelfDependency(candidate.predecessorId))
  } else if candidate.lagDays < 0 {
    Error(NegativeLagDays(candidate.lagDays))
  } else {
    let alreadyExists = existing->Array.some(d =>
      d.predecessorId == candidate.predecessorId && d.successorId == candidate.successorId
    )
    let next = alreadyExists ? existing : Array.concat(existing, [candidate])
    validateDependencies(taskIds, next)->Result.map(_ => next)
  }

// Returns all transitive downstream successor task IDs reachable from rootId (BFS order).
let computeDownstream = (rootId: string, dependencies: array<dependency>): array<string> => {
  let childrenByPred: Map.t<string, array<string>> = Map.make()
  dependencies->Array.forEach(dep => {
    let bucket = switch Map.get(childrenByPred, dep.predecessorId) {
    | Some(arr) => arr
    | None =>
      let arr = []
      Map.set(childrenByPred, dep.predecessorId, arr)
      arr
    }
    Array.push(bucket, dep.successorId)
  })

  let visited: Set.t<string> = Set.make()
  Set.add(visited, rootId)
  let queue = [rootId]
  let downstream = []
  let head = ref(0)
  while head.contents < Array.length(queue) {
    let curr = queue->Array.getUnsafe(head.contents)
    head := head.contents + 1
    let kids = Map.get(childrenByPred, curr)->Option.getOr([])
    kids->Array.forEach(child => {
      if !Set.has(visited, child) {
        Set.add(visited, child)
        Array.push(queue, child)
        Array.push(downstream, child)
      }
    })
  }
  downstream
}
