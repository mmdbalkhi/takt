// Versioned IndexedDB schema definitions and migration runner.

let dbName = "yatl"
let currentVersion = 1

module Stores = {
  let projects = "projects"
  let tasks = "tasks"
  let plans = "plans"
  let dependencies = "dependencies"
  let workSessions = "workSessions"
  let activityEvents = "activityEvents"
  let metadata = "metadata"

  let all = [projects, tasks, plans, dependencies, workSessions, activityEvents, metadata]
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
      {name: "archived", keyPath: "archived", unique: false},
      {name: "name", keyPath: "name", unique: false},
    ],
  },
  {
    name: Stores.tasks,
    keyPath: "id",
    indexes: [
      {name: "status", keyPath: "status", unique: false},
      {name: "projectId", keyPath: "projectId", unique: false},
      {name: "scheduledDate", keyPath: "scheduledDate", unique: false},
      {name: "dueDate", keyPath: "dueDate", unique: false},
    ],
  },
  {
    name: Stores.plans,
    keyPath: "id",
    indexes: [
      {name: "status", keyPath: "status", unique: false},
      {name: "projectId", keyPath: "projectId", unique: false},
    ],
  },
  {
    name: Stores.dependencies,
    keyPath: "id",
    indexes: [
      {name: "predecessorId", keyPath: "predecessorId", unique: false},
      {name: "successorId", keyPath: "successorId", unique: false},
    ],
  },
  {
    name: Stores.workSessions,
    keyPath: "id",
    indexes: [
      {name: "taskId", keyPath: "taskId", unique: false},
      {name: "startedAt", keyPath: "startedAt", unique: false},
    ],
  },
  {
    name: Stores.activityEvents,
    keyPath: "id",
    indexes: [
      {name: "entityId", keyPath: "entityId", unique: false},
      {name: "occurredAt", keyPath: "occurredAt", unique: false},
      {name: "eventType", keyPath: "eventType", unique: false},
    ],
  },
  {
    name: Stores.metadata,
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
}
