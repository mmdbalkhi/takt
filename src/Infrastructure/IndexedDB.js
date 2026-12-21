// Minimal Promise-based IndexedDB wrapper (FFI boundary for browser persistence).
// Domain logic, validation, and serialization live strictly in ReScript.

export function openDatabase(dbName, version, onUpgrade) {
  return new Promise((resolve, reject) => {
    if (typeof indexedDB === "undefined") {
      reject(new Error("IndexedDB is not available in this environment."));
      return;
    }

    const request = indexedDB.open(dbName, version);

    request.onupgradeneeded = (event) => {
      try {
        const db = event.target.result;
        const tx = event.target.transaction;
        onUpgrade(db, tx, event.oldVersion, event.newVersion ?? version);
      } catch (err) {
        reject(err);
      }
    };

    request.onsuccess = () => {
      const db = request.result;
      db.onversionchange = () => {
        db.close();
      };
      resolve(db);
    };

    request.onerror = () => {
      reject(request.error ?? new Error("Failed to open IndexedDB database."));
    };

    request.onblocked = () => {
      reject(new Error("Database upgrade is blocked by another open tab."));
    };
  });
}

export function closeDatabase(db) {
  if (db && typeof db.close === "function") {
    db.close();
  }
}

export function ensureObjectStore(db, tx, name, keyPath, indexes) {
  const store = db.objectStoreNames.contains(name)
    ? tx.objectStore(name)
    : db.createObjectStore(name, { keyPath });

  for (const idx of indexes) {
    if (!store.indexNames.contains(idx.name)) {
      store.createIndex(idx.name, idx.keyPath, { unique: Boolean(idx.unique) });
    }
  }
}

export function getAll(db, storeName) {
  return new Promise((resolve, reject) => {
    const tx = db.transaction([storeName], "readonly");
    const store = tx.objectStore(storeName);
    const req = store.getAll();
    req.onsuccess = () => resolve(req.result ?? []);
    req.onerror = () => reject(req.error ?? new Error(`Failed reading store ${storeName}.`));
  });
}

export function getByKey(db, storeName, key) {
  return new Promise((resolve, reject) => {
    const tx = db.transaction([storeName], "readonly");
    const store = tx.objectStore(storeName);
    const req = store.get(key);
    req.onsuccess = () => resolve(req.result === undefined ? null : req.result);
    req.onerror = () => reject(req.error ?? new Error(`Failed reading key from ${storeName}.`));
  });
}

export function getByIndex(db, storeName, indexName, value) {
  return new Promise((resolve, reject) => {
    const tx = db.transaction([storeName], "readonly");
    const store = tx.objectStore(storeName);
    const idx = store.index(indexName);
    const req = idx.getAll(value);
    req.onsuccess = () => resolve(req.result ?? []);
    req.onerror = () =>
      reject(req.error ?? new Error(`Failed querying index ${indexName} on ${storeName}.`));
  });
}

// Atomically inserts a record only if its key does not already exist.
// Resolves true if inserted, false if skipped (duplicate). Never overwrites.
export function addIfAbsent(db, storeName, key, value) {
  return new Promise((resolve, reject) => {
    let inserted = false;
    const tx = db.transaction([storeName], "readwrite");
    const store = tx.objectStore(storeName);

    tx.oncomplete = () => resolve(inserted);
    tx.onerror = () => reject(tx.error ?? new Error(`Failed insert-if-absent in ${storeName}.`));
    tx.onabort = () => reject(tx.error ?? new Error(`Insert-if-absent aborted in ${storeName}.`));

    const checkReq = store.get(key);
    checkReq.onerror = () => {
      try {
        tx.abort();
      } catch (_) {}
    };
    checkReq.onsuccess = () => {
      if (checkReq.result === undefined) {
        inserted = true;
        store.add(value);
      }
    };
  });
}

// Executes sequence allocation, append-only journal insert(s) (via store.add),
// device sequence update, and materialized state mutations inside ONE atomic
// readwrite IndexedDB transaction. Any failure aborts and rolls back everything.
export function commitJournaledTransaction(
  db,
  storeNames,
  settingsStoreName,
  clockKey,
  devicesStoreName,
  deviceId,
  operationsStoreName,
  buildPlan,
) {
  return new Promise((resolve, reject) => {
    let tx;
    let failure = null;
    let resultOps = [];

    try {
      tx = db.transaction(storeNames, "readwrite");
    } catch (err) {
      reject(err);
      return;
    }

    const abortWith = (err) => {
      if (failure === null) {
        failure = err instanceof Error ? err : new Error(String(err));
      }
      try {
        tx.abort();
      } catch (_) {
        // Ignore if transaction already aborted/finished.
      }
    };

    tx.oncomplete = () => resolve(resultOps);
    tx.onerror = () =>
      reject(failure ?? tx.error ?? new Error("Journaled IndexedDB transaction failed."));
    tx.onabort = () =>
      reject(failure ?? tx.error ?? new Error("Journaled IndexedDB transaction was aborted."));

    try {
      const settingsStore = tx.objectStore(settingsStoreName);
      const devicesStore = tx.objectStore(devicesStoreName);
      const operationsStore = tx.objectStore(operationsStoreName);

      const clockReq = settingsStore.get(clockKey);
      clockReq.onerror = () =>
        abortWith(clockReq.error ?? new Error("Failed reading local sequence counter."));

      clockReq.onsuccess = () => {
        try {
          const clockRecord = clockReq.result;
          const currentSeq =
            clockRecord && typeof clockRecord.value === "number" ? clockRecord.value : 0;

          const deviceReq = devicesStore.get(deviceId);
          deviceReq.onerror = () =>
            abortWith(deviceReq.error ?? new Error("Failed reading local device record."));

          deviceReq.onsuccess = () => {
            try {
              const existingDevice = deviceReq.result ?? null;
              const deviceSeq =
                existingDevice && typeof existingDevice.lastKnownSequence === "number"
                  ? existingDevice.lastKnownSequence
                  : 0;
              const baseSeq = Math.max(currentSeq, deviceSeq);

              const plan = buildPlan(baseSeq);
              if (plan.error) {
                abortWith(new Error(plan.error));
                return;
              }

              const journalOps = plan.journalOps ?? [];
              const stateOps = plan.stateOps ?? [];
              const nextSeq = plan.nextSequence;

              if (typeof nextSeq !== "number" || nextSeq < baseSeq) {
                abortWith(new Error("Sequence counter must be monotonically non-decreasing."));
                return;
              }

              settingsStore.put({ key: clockKey, value: nextSeq });

              if (existingDevice) {
                existingDevice.lastKnownSequence = nextSeq;
                existingDevice.lastSeenAt = plan.timestamp ?? existingDevice.lastSeenAt;
                devicesStore.put(existingDevice);
              }

              // Append-only: use store.add() so duplicate OperationId aborts the transaction.
              for (const jop of journalOps) {
                operationsStore.add(jop);
              }

              for (const op of stateOps) {
                const store = tx.objectStore(op.store);
                if (op.kind === "put") {
                  store.put(op.value);
                } else if (op.kind === "add") {
                  store.add(op.value);
                } else if (op.kind === "delete") {
                  store.delete(op.key);
                } else if (op.kind === "clear") {
                  store.clear();
                } else {
                  throw new Error(`Unknown IndexedDB batch operation: ${op.kind}`);
                }
              }

              resultOps = journalOps;
            } catch (err) {
              abortWith(err);
            }
          };
        } catch (err) {
          abortWith(err);
        }
      };
    } catch (err) {
      abortWith(err);
    }
  });
}

// Executes a batch of puts and deletes inside a single atomic readwrite transaction.
// If any operation fails, the browser rolls back the entire transaction.
export function commitBatch(db, storeNames, operations) {
  return new Promise((resolve, reject) => {
    let tx;
    try {
      tx = db.transaction(storeNames, "readwrite");
    } catch (err) {
      reject(err);
      return;
    }

    tx.oncomplete = () => resolve();
    tx.onerror = () => reject(tx.error ?? new Error("IndexedDB transaction failed."));
    tx.onabort = () => reject(tx.error ?? new Error("IndexedDB transaction was aborted."));

    try {
      for (const op of operations) {
        const store = tx.objectStore(op.store);
        if (op.kind === "put") {
          store.put(op.value);
        } else if (op.kind === "delete") {
          store.delete(op.key);
        } else if (op.kind === "clear") {
          store.clear();
        } else {
          throw new Error(`Unknown IndexedDB batch operation: ${op.kind}`);
        }
      }
    } catch (err) {
      try {
        tx.abort();
      } catch (_) {
        // Ignore if already aborting.
      }
      reject(err);
    }
  });
}

export function deleteDatabase(dbName) {
  return new Promise((resolve, reject) => {
    if (typeof indexedDB === "undefined") {
      resolve();
      return;
    }
    const req = indexedDB.deleteDatabase(dbName);
    req.onsuccess = () => resolve();
    req.onerror = () => reject(req.error ?? new Error(`Failed deleting database ${dbName}.`));
    req.onblocked = () => reject(new Error(`Deleting database ${dbName} is blocked.`));
  });
}
