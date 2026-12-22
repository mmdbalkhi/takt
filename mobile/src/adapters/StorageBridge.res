// Abstract native storage bridge for mobile (React Native Android).
//
// A concrete bridge is implemented over SQLite (journal + atomic txn),
// AsyncStorage (settings), or React Native Keychain (secure secrets).
// `MobileStorage` is built on this bridge, keeping the sync layer
// storage-agnostic. `InMemory` below is used by unit tests so the adapter
// layer is verifiable without a native toolchain.
//
// `t` is the opaque db handle owned by the concrete bridge.
// ReScript's `Map` is mutable (JS Map backed): `Map.set` mutates and returns
// `unit`.

type batchOp = {
  kind: string, // "put" | "add" | "delete" | "clear"
  store: string,
  value: option<JSON.t>,
  key: option<string>,
}

module type Bridge = {
  type t
  let openStore: unit => promise<result<t, string>>
  let close: t => unit
  let getItem: (t, string, string) => promise<result<option<JSON.t>, string>>
  let setItem: (t, string, string, JSON.t) => promise<result<unit, string>>
  let removeItem: (t, string, string) => promise<result<unit, string>>
  let getAll: (t, string) => promise<result<array<(string, JSON.t)>, string>>
  let addIfAbsent: (t, string, string, JSON.t) => promise<result<bool, string>>
  let commitBatch: (t, array<string>, array<batchOp>) => promise<result<array<JSON.t>, string>>
  let deleteDatabase: string => promise<result<unit, string>>
}

// --- In-memory bridge (tests only) ---

module InMemory: Bridge = {
  type t = ref<Map.t<string, Map.t<string, JSON.t>>>

  let openStore = (_: unit) => {
    Promise.resolve(Ok(ref(Map.make())))
  }

  let close = (_db: t) => ()

  let getItem = (db: t, store: string, key: string) => {
    switch Map.get(db.contents, store) {
    | None => Promise.resolve(Ok(None))
    | Some(items) => Promise.resolve(Ok(Map.get(items, key)))
    }
  }

  let setItem = (db: t, store: string, key: string, value: JSON.t) => {
    switch Map.get(db.contents, store) {
    | None =>
      let items = Map.make()
      Map.set(items, key, value)
      Map.set(db.contents, store, items)
    | Some(items) =>
      Map.set(items, key, value)
    }
    Promise.resolve(Ok(()))
  }

  let removeItem = (db: t, store: string, key: string) => {
    switch Map.get(db.contents, store) {
    | None => ()
    | Some(items) => Map.delete(items, key)->ignore
    }
    Promise.resolve(Ok(()))
  }

  let getAll = (db: t, store: string) => {
    switch Map.get(db.contents, store) {
    | None => Promise.resolve(Ok([]))
    | Some(items) =>
      let out = []
      Map.forEachWithKey(items, (value, key) => Array.push(out, (key, value)))
      Promise.resolve(Ok(out))
    }
  }

  let addIfAbsent = (db: t, store: string, key: string, value: JSON.t) => {
    let inserted = ref(false)
    switch Map.get(db.contents, store) {
    | None =>
      let items = Map.make()
      Map.set(items, key, value)
      Map.set(db.contents, store, items)
      inserted := true
    | Some(items) =>
      switch Map.get(items, key) {
      | None =>
        Map.set(items, key, value)
        inserted := true
      | Some(_) => ()
      }
    }
    Promise.resolve(Ok(inserted.contents))
  }

  let commitBatch = (db: t, _stores: array<string>, ops: array<batchOp>) => {
    let results = []
    ops->Array.forEach(op => {
      switch op.kind {
      | "put" =>
        switch (op.key, op.value) {
        | (Some(key), Some(value)) =>
          let items = switch Map.get(db.contents, op.store) {
          | None =>
            let m = Map.make()
            Map.set(db.contents, op.store, m)
            m
          | Some(m) => m
          }
          Map.set(items, key, value)
          Array.push(results, value)
        | _ =>
          Array.push(results, JSON.Encode.null)
        }
      | "add" =>
        switch (op.key, op.value) {
        | (Some(key), Some(value)) =>
          let items = switch Map.get(db.contents, op.store) {
          | None =>
            let m = Map.make()
            Map.set(db.contents, op.store, m)
            m
          | Some(m) => m
          }
          switch Map.get(items, key) {
          | None => Map.set(items, key, value)
          | Some(_) => ()
          }
          Array.push(results, value)
        | _ =>
          Array.push(results, JSON.Encode.null)
        }
      | "delete" =>
        switch op.key {
        | Some(key) =>
          switch Map.get(db.contents, op.store) {
          | None => ()
          | Some(items) => Map.delete(items, key)->ignore
          }
          Array.push(results, JSON.Encode.null)
        | None => Array.push(results, JSON.Encode.null)
        }
      | "clear" =>
        Map.set(db.contents, op.store, Map.make())
        Array.push(results, JSON.Encode.null)
      | _ =>
        Array.push(results, JSON.Encode.null)
      }
    })
    Promise.resolve(Ok(results))
  }

  let deleteDatabase = (_name: string) => {
    Promise.resolve(Ok(()))
  }
}
