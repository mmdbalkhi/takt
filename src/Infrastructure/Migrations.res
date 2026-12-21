// Versioned IndexedDB schema definitions and migration runner.
// v1: Core task/project/plan/dependency/workSession/activityEvent/metadata stores.
// v2: Sync architecture stores (operations, snapshots, devices, sync_state, conflicts, settings).

let dbName = "yatl"
let currentVersion = 2

module Stores = {
  let projects = "projects"
  let tasks = "tasks"
  let plans = "plans"
  let dependencies = "dependencies"
  let workSessions = "workSessions"
  let activityEvents = "activityEvents"
  let metadata = "metadata"

  // Phase 1 sync stores (added in schema v2).
  let operations = "operations"
  let snapshots = "snapshots"
  let devices = "devices"
  let syncState = "sync_state"
  let conflicts = "conflicts"
  let settings = "settings"

  let allV1 = [projects, tasks, plans, dependencies, workSessions, activityEvents, metadata]
  let allV2Sync = [operations, snapshots, devices, syncState, conflicts, settings]
  let all = Array.concat(allV1, allV2Sync)
}

type storeSpec = {
  name: string,
  keyPath: string,
  indexes: array<IndexedDB.indexSpec>,
}

let v1Stores: array<storeSpec> = [
  {
    name: Stores.projects,
    keyPath: "id",
    indexes: [
      IndexedDB.stringIndex(~name="archived", ~keyPath="archived"),
      IndexedDB.stringIndex(~name="name", ~keyPath="name"),
    ],
  },
  {
    name: Stores.tasks,
    keyPath: "id",
    indexes: [
      IndexedDB.stringIndex(~name="status", ~keyPath="status"),
      IndexedDB.stringIndex(~name="projectId", ~keyPath="projectId"),
      IndexedDB.stringIndex(~name="scheduledDate", ~keyPath="scheduledDate"),
      IndexedDB.stringIndex(~name="dueDate", ~keyPath="dueDate"),
    ],
  },
  {
    name: Stores.plans,
    keyPath: "id",
    indexes: [
      IndexedDB.stringIndex(~name="status", ~keyPath="status"),
      IndexedDB.stringIndex(~name="projectId", ~keyPath="projectId"),
    ],
  },
  {
    name: Stores.dependencies,
    keyPath: "id",
    indexes: [
      IndexedDB.stringIndex(~name="predecessorId", ~keyPath="predecessorId"),
      IndexedDB.stringIndex(~name="successorId", ~keyPath="successorId"),
    ],
  },
  {
    name: Stores.workSessions,
    keyPath: "id",
    indexes: [
      IndexedDB.stringIndex(~name="taskId", ~keyPath="taskId"),
      IndexedDB.stringIndex(~name="startedAt", ~keyPath="startedAt"),
    ],
  },
  {
    name: Stores.activityEvents,
    keyPath: "id",
    indexes: [
      IndexedDB.stringIndex(~name="entityId", ~keyPath="entityId"),
      IndexedDB.stringIndex(~name="occurredAt", ~keyPath="occurredAt"),
      IndexedDB.stringIndex(~name="eventType", ~keyPath="eventType"),
    ],
  },
  {
    name: Stores.metadata,
    keyPath: "key",
    indexes: [],
  },
]

let v2SyncStores: array<storeSpec> = [
  {
    // Append-only immutable operation journal. Entries are never deleted on entity removal.
    name: Stores.operations,
    keyPath: "id",
    indexes: [
      IndexedDB.stringIndex(~name="deviceId", ~keyPath="deviceId"),
      IndexedDB.stringIndex(~name="sequence", ~keyPath="sequence"),
      IndexedDB.stringIndex(~name="entityId", ~keyPath="entityId"),
      IndexedDB.stringIndex(~name="entityKind", ~keyPath="entityKind"),
      IndexedDB.stringIndex(~name="opType", ~keyPath="opType"),
      IndexedDB.stringIndex(~name="timestamp", ~keyPath="timestamp"),
      IndexedDB.compoundIndex(
        ~name="deviceId_sequence",
        ~keyPaths=["deviceId", "sequence"],
        ~unique=true,
      ),
    ],
  },
  {
    // Replay optimization snapshots (never a replacement for the journal).
    name: Stores.snapshots,
    keyPath: "id",
    indexes: [
      IndexedDB.stringIndex(~name="createdAt", ~keyPath="createdAt"),
      IndexedDB.stringIndex(~name="schemaVersion", ~keyPath="schemaVersion"),
    ],
  },
  {
    // Persistent device identities decoupled from mutable display names.
    name: Stores.devices,
    keyPath: "id",
    indexes: [
      IndexedDB.stringIndex(~name="displayName", ~keyPath="displayName"),
      IndexedDB.stringIndex(~name="revokedAt", ~keyPath="revokedAt"),
    ],
  },
  {
    // Independent replication state per sync provider.
    name: Stores.syncState,
    keyPath: "providerId",
    indexes: [
      IndexedDB.stringIndex(~name="status", ~keyPath="status"),
      IndexedDB.stringIndex(~name="lastSuccessfulSync", ~keyPath="lastSuccessfulSync"),
    ],
  },
  {
    // Explicit conflict records (never silently resolved by naive LWW).
    name: Stores.conflicts,
    keyPath: "id",
    indexes: [
      IndexedDB.stringIndex(~name="entityId", ~keyPath="entityId"),
      IndexedDB.stringIndex(~name="status", ~keyPath="status"),
      IndexedDB.stringIndex(~name="detectedAt", ~keyPath="detectedAt"),
    ],
  },
  {
    // Sync configuration, local device ID pointer, and atomic local sequence counter.
    name: Stores.settings,
    keyPath: "key",
    indexes: [],
  },
]

let applyMigrations = (db: IndexedDB.db, tx: IndexedDB.rawTx, oldVersion: int, _newVersion: int): unit => {
  // v0 -> v1: Create all core object stores and indexes idempotently.
  if oldVersion < 1 {
    v1Stores->Array.forEach(spec => {
      IndexedDB.ensureObjectStore(db, tx, spec.name, spec.keyPath, spec.indexes)
    })
  }
  // v1 -> v2: Add local-first sync journal and supporting stores without touching v1 data.
  if oldVersion < 2 {
    v2SyncStores->Array.forEach(spec => {
      IndexedDB.ensureObjectStore(db, tx, spec.name, spec.keyPath, spec.indexes)
    })
  }
}
