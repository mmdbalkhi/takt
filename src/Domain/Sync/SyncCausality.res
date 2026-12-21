// Phase 2 Skeleton — Causality, Version Vectors, Conflict Policy & Per-Provider Sync Lock.
//
// `VersionVector` is implemented here because Phase 1 journal entries carry `causalContext`.
// Conflict resolution algorithms and the sync engine state machine are intentionally scoped
// to Phase 2 and left as clean type/signature boundaries.

open SyncTypes

module VersionVector = {
  let empty = (): versionVector => Dict.make()

  let copy = (vv: versionVector): versionVector => {
    let out = Dict.make()
    vv->Dict.forEachWithKey((seq, devId) => Dict.set(out, devId, seq))
    out
  }

  let get = (vv: versionVector, deviceId: DeviceId.t): int =>
    Dict.get(vv, DeviceId.toString(deviceId))->Option.getOr(0)

  let set = (vv: versionVector, deviceId: DeviceId.t, sequence: int): versionVector => {
    let out = copy(vv)
    let key = DeviceId.toString(deviceId)
    let current = Dict.get(out, key)->Option.getOr(0)
    if sequence > current {
      Dict.set(out, key, sequence)
    }
    out
  }

  let increment = (vv: versionVector, deviceId: DeviceId.t): (versionVector, int) => {
    let nextSeq = get(vv, deviceId) + 1
    let out = set(vv, deviceId, nextSeq)
    (out, nextSeq)
  }

  let merge = (a: versionVector, b: versionVector): versionVector => {
    let out = copy(a)
    b->Dict.forEachWithKey((seqB, devId) => {
      let seqA = Dict.get(out, devId)->Option.getOr(0)
      if seqB > seqA {
        Dict.set(out, devId, seqB)
      }
    })
    out
  }

  let allKeys = (a: versionVector, b: versionVector): array<string> => {
    let seen = Set.make()
    Dict.keysToArray(a)->Array.forEach(k => Set.add(seen, k))
    Dict.keysToArray(b)->Array.forEach(k => Set.add(seen, k))
    Set.values(seen)->Array.fromIterator
  }

  // Returns true iff every entry in `a` <= corresponding entry in `b`.
  let isLessOrEqual = (a: versionVector, b: versionVector): bool =>
    allKeys(a, b)->Array.every(k => {
      let seqA = Dict.get(a, k)->Option.getOr(0)
      let seqB = Dict.get(b, k)->Option.getOr(0)
      seqA <= seqB
    })

  let isEqual = (a: versionVector, b: versionVector): bool =>
    isLessOrEqual(a, b) && isLessOrEqual(b, a)

  // Strict causal precedence: a < b (a strictly happened before b).
  let happensBefore = (a: versionVector, b: versionVector): bool =>
    isLessOrEqual(a, b) && !isLessOrEqual(b, a)

  // Concurrent updates: neither happened before the other.
  let areConcurrent = (a: versionVector, b: versionVector): bool =>
    !isLessOrEqual(a, b) && !isLessOrEqual(b, a)

  // Computes total entries missing in `known` relative to `target`.
  let pendingOperationCount = (~observed: versionVector, ~acknowledged: versionVector): int => {
    let total = ref(0)
    allKeys(observed, acknowledged)->Array.forEach(k => {
      let obs = Dict.get(observed, k)->Option.getOr(0)
      let ack = Dict.get(acknowledged, k)->Option.getOr(0)
      if obs > ack {
        total := total.contents + (obs - ack)
      }
    })
    total.contents
  }
}

// Phase 2: Explicit conflict resolution strategies.
// Material conflicts (concurrent same-field edits or delete-vs-edit) are NEVER silently
// resolved with naive Last-Write-Wins. Resolving a conflict always emits a NEW operation.
type conflictResolution =
  | KeepLocal
  | KeepRemote
  | MergeFields(JSON.t)
  | RestoreEntity
  | KeepDeleted

type ingestOutcome =
  | Applied
  | DuplicateSkipped
  | BufferedOutOfOrder({expectedSequence: int, receivedSequence: int})
  | AutoMergedDisjoint
  | ConflictRecorded(conflictRecord)
  | PreservedUnknown

// Phase 2: Per-provider mutex/lock boundary.
// Local journal writes MUST NEVER block on a held provider sync lock.
module type SyncLock = {
  type token
  let tryAcquire: (~providerId: string) => option<token>
  let release: token => unit
  let isLocked: (~providerId: string) => bool
}

// Phase 2: Engine contract (to be implemented once Phase 1 storage is signed off).
module type SyncEngineContract = {
  type t
  let classifyCausality: (
    ~localOp: journalOperation,
    ~remoteOp: journalOperation,
  ) => [#LocalNewer | #RemoteNewer | #Concurrent | #Duplicate]
  let ingestRemoteOperation: (t, journalOperation) => promise<result<ingestOutcome, string>>
  let resolveConflict: (
    t,
    ~conflictId: string,
    ~resolution: conflictResolution,
  ) => promise<result<journalOperation, string>>
}
