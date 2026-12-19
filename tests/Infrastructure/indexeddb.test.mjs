// Milestone 2 persistence tests: real IndexedDB code (src/Infrastructure) executed
// against fake-indexeddb (test-only dev dependency), including the Milestone 1
// vertical slice: create -> persist -> reload -> retrieve -> update -> delete.

import "fake-indexeddb/auto";
import { test, describe } from "node:test";
import assert from "node:assert/strict";
import * as Storage from "../../src/Infrastructure/Storage.res.mjs";
import * as Migrations from "../../src/Infrastructure/Migrations.res.mjs";
import { openDb, put, getAll, runTransaction } from "../../src/Infrastructure/IndexedDB.js";
import { isOk, unwrap, unwrapErr, errTag, localDate, taskFixture } from "../helpers.mjs";

// Each test opens its own database name so tests stay isolated.
const freshDb = async (name) => {
  const res = await Storage.openDatabase(name);
  if (!isOk(res)) throw new Error(`openDatabase failed: ${JSON.stringify(unwrapErr(res))}`);
  return unwrap(res);
};

describe("Migrations (schema v1)", () => {
  test("creates all seven stores with expected key paths", async () => {
    const db = await openDb("takt-test-migrations", Migrations.currentVersion, Migrations.migrations);
    try {
      assert.deepEqual(
        Array.from(db.objectStoreNames).sort(),
        ["activityEvents", "dependencies", "metadata", "plans", "projects", "tasks", "workSessions"],
      );
      assert.equal(db.transaction("metadata").objectStore("metadata").keyPath, "key");
      assert.deepEqual(db.transaction("dependencies").objectStore("dependencies").keyPath, [
        "predecessorId",
        "successorId",
      ]);
    } finally {
      db.close();
    }
  });

  test("tasks store has status, project, scheduledDate and sortOrder indexes", async () => {
    const db = await openDb("takt-test-indexes", Migrations.currentVersion, Migrations.migrations);
    try {
      assert.deepEqual(
        Array.from(db.transaction("tasks").objectStore("tasks").indexNames).sort(),
        ["by_project", "by_scheduledDate", "by_sortOrder", "by_status"],
      );
    } finally {
      db.close();
    }
  });

  test("opening records the schema version in metadata", async () => {
    const db = await freshDb("takt-test-metadata");
    try {
      const rows = await getAll(db, Migrations.Stores.metadata);
      const record = rows.find((r) => r.key === "schemaVersion");
      assert.ok(record, "schemaVersion metadata missing");
      assert.equal(record.value, Migrations.currentVersion);
    } finally {
      Storage.closeDatabase(db);
    }
  });
});

describe("Task persistence (vertical slice)", () => {
  const fullTask = taskFixture({
    id: "slice-1",
    title: "Persisted task",
    description: "round trip me",
    projectId: "proj-9",
    status: "Todo",
    priority: "High",
    scheduledDate: localDate("2026-12-20"),
    dueDate: localDate("2026-12-25"),
    estimatedMinutes: 45,
    tags: ["work", "deep"],
    sortOrder: 3,
    createdAt: 1000,
    updatedAt: 1500,
    completedAt: undefined,
  });

  test("create -> persist -> retrieve returns an identical task", async () => {
    const db = await freshDb("takt-test-crud");
    try {
      assert.ok(isOk(await Storage.saveTask(db, fullTask)));
      const fetched = unwrap(await Storage.getTask(db, "slice-1"));
      assert.deepEqual(fetched, fullTask);
    } finally {
      Storage.closeDatabase(db);
    }
  });

  test("reload (new connection) still retrieves the task", async () => {
    // Simulates an application refresh: close the connection and open a new one.
    const db1 = await freshDb("takt-test-reload");
    assert.ok(isOk(await Storage.saveTask(db1, fullTask)));
    Storage.closeDatabase(db1);

    const db2 = await freshDb("takt-test-reload");
    try {
      const fetched = unwrap(await Storage.getTask(db2, "slice-1"));
      assert.deepEqual(fetched, fullTask);
    } finally {
      Storage.closeDatabase(db2);
    }
  });

  test("listTasks returns all persisted tasks", async () => {
    const db = await freshDb("takt-test-list");
    try {
      assert.ok(isOk(await Storage.saveTask(db, fullTask)));
      assert.ok(
        isOk(
          await Storage.saveTask(
            db,
            taskFixture({ id: "slice-2", title: "Second task", status: "Inbox" }),
          ),
        ),
      );
      const tasks = unwrap(await Storage.listTasks(db));
      assert.equal(tasks.length, 2);
      assert.deepEqual(
        tasks.map((t) => t.id).sort(),
        ["slice-1", "slice-2"],
      );
    } finally {
      Storage.closeDatabase(db);
    }
  });

  test("update (overwrite same id) then delete round trip", async () => {
    const db = await freshDb("takt-test-update-delete");
    try {
      assert.ok(isOk(await Storage.saveTask(db, fullTask)));
      const updated = { ...fullTask, title: "Updated title", updatedAt: 9999 };
      assert.ok(isOk(await Storage.saveTask(db, updated)));

      const fetched = unwrap(await Storage.getTask(db, "slice-1"));
      assert.equal(fetched.title, "Updated title");
      assert.equal(fetched.updatedAt, 9999);

      assert.ok(isOk(await Storage.deleteTask(db, "slice-1")));
      assert.equal(unwrap(await Storage.getTask(db, "slice-1")), undefined);
      assert.deepEqual(unwrap(await Storage.listTasks(db)), []);
    } finally {
      Storage.closeDatabase(db);
    }
  });

  test("getTask on an unknown id returns None, not an error", async () => {
    const db = await freshDb("takt-test-missing");
    try {
      assert.equal(unwrap(await Storage.getTask(db, "does-not-exist")), undefined);
    } finally {
      Storage.closeDatabase(db);
    }
  });
});

describe("Persistence error handling", () => {
  test("corrupt records surface as explicit errors instead of silent data loss", async () => {
    const db = await freshDb("takt-test-corrupt");
    try {
      // A record missing required fields (title, status, ...).
      await put(db, Migrations.Stores.tasks, { id: "corrupt-1", tags: [] });
      assert.equal(errTag(await Storage.getTask(db, "corrupt-1")), "StorageError");

      // A record with an unknown status enum value.
      await put(
        db,
        Migrations.Stores.tasks,
        taskFixture({ id: "corrupt-2", status: "Bogus" }),
      );
      assert.equal(errTag(await Storage.getTask(db, "corrupt-2")), "StorageError");

      // listTasks must fail loudly when any row is undecodable.
      assert.equal(errTag(await Storage.listTasks(db)), "StorageError");
    } finally {
      Storage.closeDatabase(db);
    }
  });
});

describe("Transaction atomicity", () => {
  test("a failed operation aborts the whole transaction (no partial writes)", async () => {
    const db = await freshDb("takt-test-atomic");
    try {
      await assert.rejects(
        runTransaction(db, [Migrations.Stores.tasks], "readwrite", async (ops) => {
          await ops.put(Migrations.Stores.tasks, { id: "ok-1", title: "first" });
          // Missing keyPath value -> IndexedDB DataError -> transaction aborts.
          await ops.put(Migrations.Stores.tasks, { title: "no id" });
        }),
        /DataError|abort|failed/i,
      );
      // The first put must have been rolled back with the second.
      assert.deepEqual(await getAll(db, Migrations.Stores.tasks), []);
    } finally {
      Storage.closeDatabase(db);
    }
  });

  test("a successful transaction commits and resolves with the callback result", async () => {
    const db = await freshDb("takt-test-atomic-ok");
    try {
      const result = await runTransaction(db, [Migrations.Stores.tasks], "readwrite", async (ops) => {
        await ops.put(Migrations.Stores.tasks, { id: "ok-1", title: "first" });
        await ops.put(Migrations.Stores.tasks, { id: "ok-2", title: "second" });
        return "committed";
      });
      assert.equal(result, "committed");
      const rows = await getAll(db, Migrations.Stores.tasks);
      assert.deepEqual(
        rows.map((r) => r.id).sort(),
        ["ok-1", "ok-2"],
      );
    } finally {
      Storage.closeDatabase(db);
    }
  });
});