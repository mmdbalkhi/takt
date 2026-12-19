// Milestone 1 application-layer tests: pure commands and queries over app state.

import { test, describe } from "node:test";
import assert from "node:assert/strict";
import * as AppState from "../../src/Application/AppState.res.mjs";
import * as Commands from "../../src/Application/Commands.res.mjs";
import * as Queries from "../../src/Application/Queries.res.mjs";
import * as Task from "../../src/Domain/Task.res.mjs";
import { isOk, isError, unwrap, unwrapErr, errTag } from "../helpers.mjs";

const createInput = (overrides = {}) => ({
  id: "t-1",
  title: "Task one",
  description: "",
  projectId: undefined,
  status: "Inbox",
  priority: "Medium",
  scheduledDate: undefined,
  dueDate: undefined,
  estimatedMinutes: undefined,
  tags: [],
  sortOrder: 0,
  now: 1000,
  ...overrides,
});

const makeTask = (overrides = {}) => unwrap(Task.create(createInput(overrides)));

describe("AppState", () => {
  test("initial state is empty and loading", () => {
    const s = AppState.initial;
    assert.deepEqual(s.tasks, []);
    // Nullary variants compile to plain strings in ReScript 12.
    assert.equal(s.loadStatus, "Loading");
    assert.equal(s.lastError, undefined);
  });

  test("upsertTask appends new tasks and replaces existing ones", () => {
    const a = makeTask({ id: "a" });
    const b = makeTask({ id: "b" });
    let s = AppState.upsertTask(AppState.initial, a);
    s = AppState.upsertTask(s, b);
    assert.equal(s.tasks.length, 2);
    const a2 = makeTask({ id: "a", title: "replaced" });
    s = AppState.upsertTask(s, a2);
    assert.equal(s.tasks.length, 2);
    assert.equal(
      s.tasks.find((t) => t.id === "a").title,
      "replaced",
    );
  });

  test("removeTask filters by id", () => {
    let s = AppState.upsertTask(AppState.initial, makeTask({ id: "a" }));
    s = AppState.removeTask(s, "a");
    assert.deepEqual(s.tasks, []);
  });
});

describe("Queries", () => {
  const task = (id, overrides) => makeTask({ id, ...overrides });

  test("sortTasks orders by sortOrder, then priority, then newest first", () => {
    const tasks = [
      task("low-order", { sortOrder: 0, priority: "Low", createdAt: 500 }),
      task("urgent-first", { sortOrder: 0, priority: "Urgent", createdAt: 100 }),
      task("later-order", { sortOrder: 5, priority: "Urgent", createdAt: 100 }),
      task("medium", { sortOrder: 0, priority: "Medium", createdAt: 900 }),
      task("medium-older", { sortOrder: 0, priority: "Medium", createdAt: 200 }),
    ];
    const sorted = Queries.sortTasks(tasks).map((t) => t.id);
    assert.deepEqual(sorted, [
      "urgent-first", // sortOrder 0, best priority
      "medium", // sortOrder 0, Medium, newest
      "medium-older", // sortOrder 0, Medium, oldest
      "low-order", // sortOrder 0, Low
      "later-order", // sortOrder 5
    ]);
  });

  test("sortTasks does not mutate its input", () => {
    const tasks = [
      task("z", { sortOrder: 1 }),
      task("a", { sortOrder: 0 }),
    ];
    const before = tasks.map((t) => t.id);
    Queries.sortTasks(tasks);
    assert.deepEqual(
      tasks.map((t) => t.id),
      before,
    );
  });

  test("nextSortOrder is max + 1, or 0 when empty", () => {
    assert.equal(Queries.nextSortOrder(AppState.initial), 0);
    let s = AppState.upsertTask(AppState.initial, task("a", { sortOrder: 3 }));
    s = AppState.upsertTask(s, task("b", { sortOrder: 7 }));
    assert.equal(Queries.nextSortOrder(s), 8);
  });

  test("getTask finds by id", () => {
    const s = AppState.upsertTask(AppState.initial, task("a"));
    assert.equal(Queries.getTask(s, "a").id, "a");
    assert.equal(Queries.getTask(s, "missing"), undefined);
  });
});

describe("Commands.execute", () => {
  test("CreateTask updates state and emits a PersistTask effect", () => {
    const res = Commands.execute(AppState.initial, { TAG: "CreateTask", _0: createInput({ id: "new-1" }) });
    const [state, effect] = unwrap(res);
    assert.equal(state.tasks.length, 1);
    assert.equal(state.tasks[0].id, "new-1");
    assert.equal(effect.TAG, "PersistTask");
    assert.equal(effect._0.id, "new-1");
  });

  test("CreateTask with invalid input fails without touching state", () => {
    const res = Commands.execute(AppState.initial, { TAG: "CreateTask", _0: createInput({ title: "" }) });
    assert.equal(errTag(res), "EmptyField");
  });

  test("UpdateTask edits an existing task", () => {
    let state = AppState.upsertTask(AppState.initial, makeTask({ id: "a" }));
    // Inline record payloads are flattened onto the variant object.
    const res = Commands.execute(state, {
      TAG: "UpdateTask",
      id: "a",
      input: {
        title: "Edited",
        description: "",
        projectId: undefined,
        priority: "High",
        scheduledDate: undefined,
        dueDate: undefined,
        estimatedMinutes: undefined,
        tags: [],
        now: 2000,
      },
    });
    const [nextState, effect] = unwrap(res);
    assert.equal(nextState.tasks[0].title, "Edited");
    assert.equal(effect.TAG, "PersistTask");
  });

  test("UpdateTask on a missing id reports TaskNotFound", () => {
    const res = Commands.execute(AppState.initial, {
      TAG: "UpdateTask",
      id: "ghost",
      input: {
        title: "x",
        description: "",
        projectId: undefined,
        priority: "Low",
        scheduledDate: undefined,
        dueDate: undefined,
        estimatedMinutes: undefined,
        tags: [],
        now: 2000,
      },
    });
    assert.equal(errTag(res), "TaskNotFound");
  });

  test("ChangeTaskStatus enforces domain transitions", () => {
    let state = AppState.upsertTask(AppState.initial, makeTask({ id: "a", status: "Done", now: 1000 }));
    const bad = Commands.execute(state, { TAG: "ChangeTaskStatus", id: "a", status: "Inbox", now: 2000 });
    assert.equal(errTag(bad), "InvalidTransition");

    const good = Commands.execute(state, { TAG: "ChangeTaskStatus", id: "a", status: "Todo", now: 2000 });
    const [nextState, effect] = unwrap(good);
    assert.equal(nextState.tasks[0].status, "Todo");
    assert.equal(nextState.tasks[0].completedAt, undefined);
    assert.equal(effect.TAG, "PersistTask");
  });

  test("DeleteTask removes the task and emits DeleteTaskRecord", () => {
    let state = AppState.upsertTask(AppState.initial, makeTask({ id: "a" }));
    const res = Commands.execute(state, { TAG: "DeleteTask", id: "a" });
    const [nextState, effect] = unwrap(res);
    assert.deepEqual(nextState.tasks, []);
    assert.equal(effect.TAG, "DeleteTaskRecord");
    assert.equal(effect._0, "a");
  });

  test("DeleteTask on a missing id reports TaskNotFound", () => {
    const res = Commands.execute(AppState.initial, { TAG: "DeleteTask", id: "ghost" });
    assert.equal(errTag(res), "TaskNotFound");
  });
});