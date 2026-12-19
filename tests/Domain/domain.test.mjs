// Milestone 1 domain tests: validation invariants, date parsing, task operations.
// Runs against the compiled ReScript output (src/**/*.res.mjs) via Node's test runner.

import { test, describe } from "node:test";
import assert from "node:assert/strict";
import * as Validation from "../../src/Domain/Validation.res.mjs";
import * as Task from "../../src/Domain/Task.res.mjs";
import * as Types from "../../src/Domain/Types.res.mjs";
import { isOk, isError, unwrap, unwrapErr, errTag, localDate } from "../helpers.mjs";

const createInput = (overrides = {}) => ({
  id: "t-1",
  title: "Ship it",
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

describe("Validation.validateNonEmpty", () => {
  test("trims surrounding whitespace", () => {
    assert.equal(unwrap(Validation.validateNonEmpty("  hi  ", "Title")), "hi");
  });

  test("rejects empty and whitespace-only values", () => {
    assert.equal(errTag(Validation.validateNonEmpty("", "Title")), "EmptyField");
    assert.equal(errTag(Validation.validateNonEmpty("   ", "Title")), "EmptyField");
  });

  test("rejects values longer than the max length", () => {
    const long = "x".repeat(501);
    const err = unwrapErr(Validation.validateNonEmpty(long, "Title"));
    assert.equal(err.TAG, "FieldTooLong");
    assert.equal(err.maxLength, 500);
  });

  test("respects a custom max length", () => {
    assert.equal(errTag(Validation.validateNonEmpty("abcdef", "Name", 5)), "FieldTooLong");
  });
});

describe("Validation.parseLocalDate", () => {
  test("accepts valid calendar dates", () => {
    assert.deepEqual(unwrap(Validation.parseLocalDate("2026-12-19")), localDate("2026-12-19"));
    assert.deepEqual(unwrap(Validation.parseLocalDate("2026-01-31")), localDate("2026-01-31"));
    assert.deepEqual(unwrap(Validation.parseLocalDate("2026-12-31")), localDate("2026-12-31"));
  });

  test("accepts leap days in leap years", () => {
    assert.ok(isOk(Validation.parseLocalDate("2024-02-29"))); // divisible by 4
    assert.ok(isOk(Validation.parseLocalDate("2000-02-29"))); // divisible by 400
  });

  test("rejects leap days in non-leap years", () => {
    assert.equal(errTag(Validation.parseLocalDate("2026-02-29")), "InvalidDate"); // not a leap year
    assert.equal(errTag(Validation.parseLocalDate("1900-02-29")), "InvalidDate"); // century non-leap
    assert.equal(errTag(Validation.parseLocalDate("2100-02-29")), "InvalidDate");
  });

  test("rejects invalid months, days and formats", () => {
    assert.equal(errTag(Validation.parseLocalDate("2026-13-01")), "InvalidDate");
    assert.equal(errTag(Validation.parseLocalDate("2026-00-10")), "InvalidDate");
    assert.equal(errTag(Validation.parseLocalDate("2026-04-31")), "InvalidDate"); // April has 30 days
    assert.equal(errTag(Validation.parseLocalDate("2026-02-30")), "InvalidDate");
    assert.equal(errTag(Validation.parseLocalDate("2026-1-1")), "InvalidDate"); // unpadded
    assert.equal(errTag(Validation.parseLocalDate("26-01-01")), "InvalidDate"); // short year
    assert.equal(errTag(Validation.parseLocalDate("20260101")), "InvalidDate"); // no separators
    assert.equal(errTag(Validation.parseLocalDate("not-a-date")), "InvalidDate");
    assert.equal(errTag(Validation.parseLocalDate("")), "InvalidDate");
  });
});

describe("Validation.parseOptionalLocalDate", () => {
  test("None and blank inputs map to None", () => {
    assert.equal(unwrap(Validation.parseOptionalLocalDate(undefined)), undefined);
    assert.equal(unwrap(Validation.parseOptionalLocalDate("")), undefined);
    assert.equal(unwrap(Validation.parseOptionalLocalDate("   ")), undefined);
  });

  test("valid dates map to Some(LocalDate)", () => {
    assert.deepEqual(unwrap(Validation.parseOptionalLocalDate("2026-03-05")), localDate("2026-03-05"));
  });

  test("invalid dates are rejected, not silently dropped", () => {
    assert.equal(errTag(Validation.parseOptionalLocalDate("2026-02-30")), "InvalidDate");
  });
});

describe("Validation.validateEstimatedMinutes", () => {
  test("accepts None and positive values", () => {
    assert.equal(unwrap(Validation.validateEstimatedMinutes(undefined)), undefined);
    assert.equal(unwrap(Validation.validateEstimatedMinutes(30)), 30);
  });

  test("rejects zero and negative values", () => {
    assert.equal(errTag(Validation.validateEstimatedMinutes(0)), "InvalidDuration");
    assert.equal(errTag(Validation.validateEstimatedMinutes(-5)), "InvalidDuration");
  });
});

describe("Validation.validateWorkSessionRange", () => {
  test("accepts sessions where end is after start", () => {
    assert.ok(isOk(Validation.validateWorkSessionRange(1000, 2000)));
  });

  test("rejects equal or reversed timestamps", () => {
    assert.equal(errTag(Validation.validateWorkSessionRange(2000, 2000)), "InvalidTimestampRange");
    assert.equal(errTag(Validation.validateWorkSessionRange(2000, 1000)), "InvalidTimestampRange");
  });
});

describe("Validation.normalizeTags", () => {
  test("trims, drops empties and deduplicates while preserving order", () => {
    assert.deepEqual(Validation.normalizeTags([" b ", "a", "", "b", " a "]), ["b", "a"]);
    assert.deepEqual(Validation.normalizeTags([]), []);
  });
});

describe("Validation status transitions", () => {
  test("Done and Cancelled cannot regress directly to Inbox", () => {
    assert.equal(errTag(Validation.validateStatusTransition("Done", "Inbox")), "InvalidTransition");
    assert.equal(errTag(Validation.validateStatusTransition("Cancelled", "Inbox")), "InvalidTransition");
  });

  test("other transitions are allowed, including re-opening via intermediate states", () => {
    assert.equal(unwrap(Validation.validateStatusTransition("Done", "Todo")), "Todo");
    assert.equal(unwrap(Validation.validateStatusTransition("Cancelled", "Todo")), "Todo");
    assert.equal(unwrap(Validation.validateStatusTransition("Todo", "Done")), "Done");
    assert.equal(unwrap(Validation.validateStatusTransition("InProgress", "Done")), "Done");
  });

  test("same-state transitions are no-ops", () => {
    assert.equal(unwrap(Validation.validateStatusTransition("Done", "Done")), "Done");
  });
});

describe("Task.create", () => {
  test("builds a validated task record", () => {
    const task = unwrap(
      Task.create(
        createInput({
          title: "  Real title  ",
          tags: [" work ", "work", ""],
          scheduledDate: "2026-12-20",
          estimatedMinutes: 45,
          now: 5000,
        }),
      ),
    );
    assert.equal(task.title, "Real title");
    assert.deepEqual(task.tags, ["work"]);
    assert.deepEqual(task.scheduledDate, localDate("2026-12-20"));
    assert.equal(task.estimatedMinutes, 45);
    assert.equal(task.createdAt, 5000);
    assert.equal(task.updatedAt, 5000);
    assert.equal(task.status, "Inbox");
    assert.equal(task.completedAt, undefined);
  });

  test("tasks created directly as Done record completedAt", () => {
    const task = unwrap(Task.create(createInput({ status: "Done", now: 7000 })));
    assert.equal(task.completedAt, 7000);
  });

  test("rejects empty titles, bad dates and bad durations", () => {
    assert.equal(errTag(Task.create(createInput({ title: "  " }))), "EmptyField");
    assert.equal(errTag(Task.create(createInput({ scheduledDate: "2026-02-30" }))), "InvalidDate");
    assert.equal(errTag(Task.create(createInput({ dueDate: "nope" }))), "InvalidDate");
    assert.equal(errTag(Task.create(createInput({ estimatedMinutes: 0 }))), "InvalidDuration");
  });
});

describe("Task.update", () => {
  const base = unwrap(Task.create(createInput({ now: 1000 })));

  test("applies edits and bumps updatedAt while preserving identity fields", () => {
    const updateInput = {
      title: "Renamed",
      description: "new notes",
      projectId: undefined,
      priority: "High",
      scheduledDate: "2026-12-21",
      dueDate: undefined,
      estimatedMinutes: 20,
      tags: ["x"],
      now: 9000,
    };
    const updated = unwrap(Task.update(base, updateInput));
    assert.equal(updated.id, base.id);
    assert.equal(updated.createdAt, 1000);
    assert.equal(updated.title, "Renamed");
    assert.equal(updated.priority, "High");
    assert.deepEqual(updated.scheduledDate, localDate("2026-12-21"));
    assert.equal(updated.updatedAt, 9000);
  });

  test("is pure: invalid input leaves the original task untouched", () => {
    const before = JSON.stringify(base);
    const res = Task.update(base, {
      title: "",
      description: "",
      projectId: undefined,
      priority: "Low",
      scheduledDate: undefined,
      dueDate: undefined,
      estimatedMinutes: undefined,
      tags: [],
      now: 9000,
    });
    assert.equal(errTag(res), "EmptyField");
    assert.equal(JSON.stringify(base), before);
  });
});

describe("Task.setStatus", () => {
  const base = unwrap(Task.create(createInput({ status: "Todo", now: 1000 })));

  test("entering Done stamps completedAt", () => {
    const done = unwrap(Task.setStatus(base, "Done", 2000));
    assert.equal(done.status, "Done");
    assert.equal(done.completedAt, 2000);
    assert.equal(done.updatedAt, 2000);
  });

  test("leaving Done clears completedAt", () => {
    const done = unwrap(Task.setStatus(base, "Done", 2000));
    const reopened = unwrap(Task.setStatus(done, "Todo", 3000));
    assert.equal(reopened.completedAt, undefined);
    assert.equal(reopened.updatedAt, 3000);
  });

  test("Done -> Inbox is rejected", () => {
    const done = unwrap(Task.setStatus(base, "Done", 2000));
    assert.equal(errTag(Task.setStatus(done, "Inbox", 3000)), "InvalidTransition");
  });
});

describe("Types enums and messages", () => {
  test("priorityRank orders Urgent first", () => {
    assert.ok(Types.priorityRank("Urgent") < Types.priorityRank("High"));
    assert.ok(Types.priorityRank("High") < Types.priorityRank("Medium"));
    assert.ok(Types.priorityRank("Medium") < Types.priorityRank("Low"));
  });

  test("status and priority enums round trip", () => {
    for (const s of ["Inbox", "Todo", "InProgress", "Done", "Cancelled"]) {
      assert.equal(unwrap(Types.taskStatusFromString(s)), s);
      assert.equal(Types.taskStatusToString(unwrap(Types.taskStatusFromString(s))), s);
    }
    for (const p of ["Low", "Medium", "High", "Urgent"]) {
      assert.equal(unwrap(Types.priorityFromString(p)), p);
    }
  });

  test("unknown enum values are explicit errors", () => {
    assert.equal(errTag(Types.taskStatusFromString("Bogus")), "StorageError");
    assert.equal(errTag(Types.priorityFromString("Bogus")), "StorageError");
  });

  test("error messages are human readable", () => {
    assert.match(Types.errorToMessage({ TAG: "EmptyField", _0: "Title" }), /Title cannot be empty/);
    assert.match(
      Types.errorToMessage({ TAG: "InvalidTransition", from: "Done", to: "Inbox" }),
      /Done to Inbox/,
    );
    assert.match(Types.errorToMessage("CycleDetected"), /cycle/i);
  });
});