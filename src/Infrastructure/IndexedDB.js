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
