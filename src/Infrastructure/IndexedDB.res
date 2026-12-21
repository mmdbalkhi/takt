// Typed ReScript bindings over ./IndexedDB.js.

type db
type rawTx

type indexSpec = {
  name: string,
  keyPath: JSON.t,
  unique: bool,
}

let stringIndex = (~name: string, ~keyPath: string, ~unique: bool=false): indexSpec => {
  name,
  keyPath: JSON.Encode.string(keyPath),
  unique,
}

let compoundIndex = (~name: string, ~keyPaths: array<string>, ~unique: bool=false): indexSpec => {
  name,
  keyPath: JSON.Encode.array(keyPaths->Array.map(JSON.Encode.string)),
  unique,
}

type batchOp = {
  kind: string,
  store: string,
  value?: JSON.t,
  key?: string,
}

type journaledPlan = {
  journalOps: array<JSON.t>,
  stateOps: array<batchOp>,
  nextSequence: int,
  timestamp?: float,
  error?: string,
}

@module("./IndexedDB.js")
external openDatabase: (
  string,
  int,
  (db, rawTx, int, int) => unit,
) => promise<db> = "openDatabase"

@module("./IndexedDB.js")
external closeDatabase: db => unit = "closeDatabase"

@module("./IndexedDB.js")
external ensureObjectStore: (db, rawTx, string, string, array<indexSpec>) => unit =
  "ensureObjectStore"

@module("./IndexedDB.js")
external getAll: (db, string) => promise<array<JSON.t>> = "getAll"

@module("./IndexedDB.js")
external getByKey: (db, string, string) => promise<Nullable.t<JSON.t>> = "getByKey"

@module("./IndexedDB.js")
external getByIndex: (db, string, string, JSON.t) => promise<array<JSON.t>> = "getByIndex"

@module("./IndexedDB.js")
external addIfAbsent: (db, string, string, JSON.t) => promise<bool> = "addIfAbsent"

@module("./IndexedDB.js")
external commitBatch: (db, array<string>, array<batchOp>) => promise<unit> = "commitBatch"

@module("./IndexedDB.js")
external commitJournaledTransaction: (
  db,
  array<string>,
  string,
  string,
  string,
  string,
  string,
  int => journaledPlan,
) => promise<array<JSON.t>> = "commitJournaledTransaction"

@module("./IndexedDB.js")
external deleteDatabase: string => promise<unit> = "deleteDatabase"

let putOp = (store: string, value: JSON.t): batchOp => {
  kind: "put",
  store,
  value,
}

let addOp = (store: string, value: JSON.t): batchOp => {
  kind: "add",
  store,
  value,
}

let deleteOp = (store: string, key: string): batchOp => {
  kind: "delete",
  store,
  key,
}

let clearOp = (store: string): batchOp => {
  kind: "clear",
  store,
}
