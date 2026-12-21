// Core types for Takt/YATL local-first synchronization architecture (v0.1).
// Phase 1 domain primitives: identity, protocol/schema versions, semantic operations,
// field-level patches, tombstones, snapshots, and sync metadata records.

open Types

let currentProtocolVersion = 1
let currentSyncSchemaVersion = 2

// Type-safe persistent device identifier (UUID format, never contains ':').
module DeviceId: {
  type t
  let fromString: string => result<t, string>
  let makeUnchecked: string => t
  let toString: t => string
  let equals: (t, t) => bool
  let compare: (t, t) => Ordering.t
} = {
  type t = string

  let uuidPattern = %re("/^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$/")

  let fromString = (raw: string): result<t, string> => {
    let trimmed = String.trim(raw)
    if String.length(trimmed) == 0 {
      Error("DeviceId cannot be empty.")
    } else if String.includes(trimmed, ":") {
      Error("DeviceId must not contain ':'.")
    } else if !RegExp.test(uuidPattern, trimmed) {
      Error(`DeviceId must be a valid UUID string (got "${trimmed}").`)
    } else {
      Ok(String.toLowerCase(trimmed))
    }
  }

  let makeUnchecked = (raw: string): t => String.toLowerCase(String.trim(raw))
  let toString = (id: t): string => id
  let equals = (a: t, b: t): bool => a == b
  let compare = (a: t, b: t): Ordering.t => String.compare(a, b)
}

// Type-safe globally unique OperationId formatted as "<device_id>:<sequence>".
// Sequences are strictly positive monotonic integers allocated per device.
module OperationId: {
  type t = {
    deviceId: DeviceId.t,
    sequence: int,
  }
  let make: (~deviceId: DeviceId.t, ~sequence: int) => result<t, string>
  let toString: t => string
  let parse: string => result<t, string>
  let equals: (t, t) => bool
  let compare: (t, t) => Ordering.t
} = {
  type t = {
    deviceId: DeviceId.t,
    sequence: int,
  }

  let make = (~deviceId: DeviceId.t, ~sequence: int): result<t, string> =>
    if sequence < 1 {
      Error(`Operation sequence must be >= 1 (got ${Int.toString(sequence)}).`)
    } else {
      Ok({deviceId, sequence})
    }

  let toString = (id: t): string =>
    `${DeviceId.toString(id.deviceId)}:${Int.toString(id.sequence)}`

  let parse = (raw: string): result<t, string> => {
    let idx = String.lastIndexOf(raw, ":")
    if idx <= 0 || idx >= String.length(raw) - 1 {
      Error(`Invalid OperationId "${raw}". Expected "<device_id>:<sequence>".`)
    } else {
      let devRaw = String.slice(raw, ~start=0, ~end=idx)
      let seqRaw = String.slice(raw, ~start=idx + 1)
      switch (DeviceId.fromString(devRaw), Int.fromString(seqRaw)) {
      | (Error(e), _) => Error(e)
      | (_, None) => Error(`Invalid OperationId sequence "${seqRaw}".`)
      | (Ok(deviceId), Some(sequence)) =>
        if Int.toString(sequence) != seqRaw {
          Error(`OperationId sequence must be canonical integer digits (got "${seqRaw}").`)
        } else {
          make(~deviceId, ~sequence)
        }
      }
    }
  }

  let equals = (a: t, b: t): bool =>
    DeviceId.equals(a.deviceId, b.deviceId) && a.sequence == b.sequence

  let compare = (a: t, b: t): Ordering.t => {
    let dCmp = DeviceId.compare(a.deviceId, b.deviceId)
    dCmp != Ordering.equal ? dCmp : Int.compare(a.sequence, b.sequence)
  }
}

type protocolVersion = int
type syncSchemaVersion = int
type versionVector = dict<int>

// Device identity is permanently decoupled from mutable displayName.
type device = {
  id: DeviceId.t,
  displayName: string,
  createdAt: timestamp,
  lastSeenAt: timestamp,
  lastKnownSequence: int,
  revokedAt: option<timestamp>,
  metadata: option<JSON.t>,
}

type entityKind =
  | TaskEntity
  | ProjectEntity
  | PlanEntity
  | DependencyEntity
  | WorkSessionEntity
  | SavedViewEntity
  | UnknownEntity(string)

let entityKindToString = (kind: entityKind): string =>
  switch kind {
  | TaskEntity => "task"
  | ProjectEntity => "project"
  | PlanEntity => "plan"
  | DependencyEntity => "dependency"
  | WorkSessionEntity => "work_session"
  | SavedViewEntity => "saved_view"
  | UnknownEntity(raw) => raw
  }

let entityKindFromString = (raw: string): entityKind =>
  switch raw {
  | "task" => TaskEntity
  | "project" => ProjectEntity
  | "plan" => PlanEntity
  | "dependency" => DependencyEntity
  | "work_session" => WorkSessionEntity
  | "saved_view" => SavedViewEntity
  | other => UnknownEntity(other)
  }

// Distinguishes omitted fields (Unchanged) from explicit clears (Set(None)).
type fieldPatch<'a> =
  | Unchanged
  | Set('a)

// Field-level patches prevent accidental whole-entity overwrites during sync.
type taskPatch = {
  title: fieldPatch<string>,
  description: fieldPatch<string>,
  projectId: fieldPatch<option<string>>,
  planId: fieldPatch<option<string>>,
  planStepId: fieldPatch<option<string>>,
  status: fieldPatch<taskStatus>,
  priority: fieldPatch<priority>,
  scheduledDate: fieldPatch<option<dateOnly>>,
  dueDate: fieldPatch<option<dateOnly>>,
  estimatedMinutes: fieldPatch<option<int>>,
  tags: fieldPatch<array<string>>,
  checklist: fieldPatch<array<checklistItem>>,
  recurrence: fieldPatch<recurrenceRule>,
  sortOrder: fieldPatch<int>,
  completedAt: fieldPatch<option<timestamp>>,
  position: fieldPatch<string>,
  containerKey: fieldPatch<string>,
}

let emptyTaskPatch: taskPatch = {
  title: Unchanged,
  description: Unchanged,
  projectId: Unchanged,
  planId: Unchanged,
  planStepId: Unchanged,
  status: Unchanged,
  priority: Unchanged,
  scheduledDate: Unchanged,
  dueDate: Unchanged,
  estimatedMinutes: Unchanged,
  tags: Unchanged,
  checklist: Unchanged,
  recurrence: Unchanged,
  sortOrder: Unchanged,
  completedAt: Unchanged,
  position: Unchanged,
  containerKey: Unchanged,
}

type projectPatch = {
  name: fieldPatch<string>,
  description: fieldPatch<string>,
  color: fieldPatch<string>,
  archived: fieldPatch<bool>,
  position: fieldPatch<string>,
}

let emptyProjectPatch: projectPatch = {
  name: Unchanged,
  description: Unchanged,
  color: Unchanged,
  archived: Unchanged,
  position: Unchanged,
}

type planPatch = {
  projectId: fieldPatch<option<string>>,
  name: fieldPatch<string>,
  description: fieldPatch<string>,
  status: fieldPatch<planStatus>,
  steps: fieldPatch<array<planStep>>,
  baseline: fieldPatch<option<planBaseline>>,
  activatedAt: fieldPatch<option<timestamp>>,
}

let emptyPlanPatch: planPatch = {
  projectId: Unchanged,
  name: Unchanged,
  description: Unchanged,
  status: Unchanged,
  steps: Unchanged,
  baseline: Unchanged,
  activatedAt: Unchanged,
}

type dependencyPatch = {
  predecessorId: fieldPatch<string>,
  successorId: fieldPatch<string>,
  lagDays: fieldPatch<int>,
}

let emptyDependencyPatch: dependencyPatch = {
  predecessorId: Unchanged,
  successorId: Unchanged,
  lagDays: Unchanged,
}

type workSessionPatch = {
  taskId: fieldPatch<string>,
  startedAt: fieldPatch<timestamp>,
  endedAt: fieldPatch<timestamp>,
  note: fieldPatch<option<string>>,
}

let emptyWorkSessionPatch: workSessionPatch = {
  taskId: Unchanged,
  startedAt: Unchanged,
  endedAt: Unchanged,
  note: Unchanged,
}

type entityPatch =
  | TaskPatch(taskPatch)
  | ProjectPatch(projectPatch)
  | PlanPatch(planPatch)
  | DependencyPatch(dependencyPatch)
  | WorkSessionPatch(workSessionPatch)
  | RawPatch(dict<JSON.t>)

// Semantic operations in the append-only journal.
// UnknownOperation preserves future client op types without silently dropping them.
type operationPayload =
  | EntityCreate({
      entityKind: entityKind,
      entityId: string,
      data: JSON.t,
      position: option<string>,
      containerKey: option<string>,
    })
  | EntityUpdate({
      entityKind: entityKind,
      entityId: string,
      patch: entityPatch,
    })
  | EntityDelete({
      entityKind: entityKind,
      entityId: string,
      reason: option<string>,
    })
  | EntityRestore({
      entityKind: entityKind,
      entityId: string,
    })
  | EntityMove({
      entityKind: entityKind,
      entityId: string,
      fromContainer: option<string>,
      toContainer: option<string>,
      position: option<string>,
    })
  | EntityReorder({
      entityKind: entityKind,
      entityId: string,
      containerKey: string,
      position: string,
    })
  | UnknownOperation({
      opType: string,
      entityKind: option<string>,
      entityId: option<string>,
      rawPayload: JSON.t,
    })

let operationTypeString = (payload: operationPayload): string =>
  switch payload {
  | EntityCreate(_) => "entity.create"
  | EntityUpdate(_) => "entity.update"
  | EntityDelete(_) => "entity.delete"
  | EntityRestore(_) => "entity.restore"
  | EntityMove(_) => "entity.move"
  | EntityReorder(_) => "entity.reorder"
  | UnknownOperation({opType, _}) => opType
  }

let operationEntityMeta = (payload: operationPayload): (option<string>, option<string>) =>
  switch payload {
  | EntityCreate({entityKind, entityId, _})
  | EntityUpdate({entityKind, entityId, _})
  | EntityDelete({entityKind, entityId, _})
  | EntityRestore({entityKind, entityId})
  | EntityMove({entityKind, entityId, _})
  | EntityReorder({entityKind, entityId, _}) => (Some(entityKindToString(entityKind)), Some(entityId))
  | UnknownOperation({entityKind, entityId, _}) => (entityKind, entityId)
  }

// Immutable append-only journal entry.
// `timestamp` is informational metadata only; causality uses `causalContext` and (deviceId, sequence).
type journalOperation = {
  id: OperationId.t,
  deviceId: DeviceId.t,
  sequence: int,
  protocolVersion: protocolVersion,
  schemaVersion: syncSchemaVersion,
  timestamp: timestamp,
  causalContext: versionVector,
  payload: operationPayload,
  unknownFields: option<dict<JSON.t>>,
}

type tombstone = {
  entityKind: entityKind,
  entityId: string,
  deletedBy: OperationId.t,
  deletedAt: timestamp,
  reason: option<string>,
  restoredBy: option<OperationId.t>,
}

type positionEntry = {
  containerKey: string,
  position: string,
}

// Replay optimization snapshot (never a replacement for the append-only journal).
type snapshot = {
  id: string,
  schemaVersion: syncSchemaVersion,
  protocolVersion: protocolVersion,
  createdAt: timestamp,
  coveredVector: versionVector,
  checksum: string,
  state: JSON.t,
}

type conflictKind =
  | ConcurrentSameField({field: string})
  | DeleteVsEdit
  | StructuralConstraint({message: string})

type conflictStatus =
  | Open
  | Resolved

type conflictRecord = {
  id: string,
  entityKind: entityKind,
  entityId: string,
  kind: conflictKind,
  localOpId: OperationId.t,
  remoteOpId: OperationId.t,
  localValue: option<JSON.t>,
  remoteValue: option<JSON.t>,
  status: conflictStatus,
  detectedAt: timestamp,
  resolvedAt: option<timestamp>,
  resolutionOpId: option<OperationId.t>,
}

type providerSyncStatus =
  | Idle
  | Syncing
  | ErrorStatus(string)
  | Offline
  | Disabled

let providerSyncStatusToString = (status: providerSyncStatus): string =>
  switch status {
  | Idle => "idle"
  | Syncing => "syncing"
  | ErrorStatus(_) => "error"
  | Offline => "offline"
  | Disabled => "disabled"
  }

let providerSyncStatusFromString = (raw: string): providerSyncStatus =>
  switch raw {
  | "syncing" => Syncing
  | "error" => ErrorStatus("Sync error")
  | "offline" => Offline
  | "disabled" => Disabled
  | _ => Idle
  }

type providerSyncState = {
  providerId: string,
  observedVector: versionVector,
  acknowledgedVector: versionVector,
  lastSuccessfulSync: option<timestamp>,
  status: providerSyncStatus,
  lastError: option<string>,
  cursor: option<string>,
}

type syncSetting = {
  key: string,
  value: JSON.t,
}

let entityCompositeKey = (kind: entityKind, entityId: string): string =>
  `${entityKindToString(kind)}:${entityId}`

let taskContainerKey = (scheduledDate: option<dateOnly>): string =>
  switch scheduledDate {
  | Some(d) => `date:${DateOnly.toString(d)}`
  | None => "unscheduled"
  }
