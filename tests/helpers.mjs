// Shared helpers for tests running against ReScript's compiled .res.mjs output.
//
// ReScript 12.3.1 runtime encoding (verified against compiled output):
//   result<a, e>  -> {TAG: "Ok" | "Error", _0: value}   (None payloads are absent)
//   option<a>     -> a | undefined                      (None === undefined)
//   nullary variant -> plain string, e.g. "Done"
//   payload variant -> {TAG: "LocalDate", _0: "2026-01-01"}
//   record payload on a variant is flattened: {TAG: "InvalidTransition", from, to}

import assert from "node:assert/strict";

export const isOk = (r) => r !== null && typeof r === "object" && r.TAG === "Ok";
export const isError = (r) => r !== null && typeof r === "object" && r.TAG === "Error";

export const unwrap = (r) => {
  // Message stays lazy: results can wrap non-serializable values (e.g. a db handle).
  assert.ok(isOk(r), `expected Ok, got ${r === undefined ? "undefined" : r.TAG}`);
  return r._0;
};

export const unwrapErr = (r) => {
  assert.ok(isError(r), `expected Error, got ${r === undefined ? "undefined" : r.TAG}`);
  return r._0;
};

export const errTag = (r) => unwrapErr(r).TAG;

export const localDate = (s) => ({ TAG: "LocalDate", _0: s });

// Full task record shape (all keys present; optional fields undefined when None),
// matching what Storage.decodeTask produces after a persistence round trip.
export const taskFixture = (overrides = {}) => ({
  id: "task-1",
  title: "Write tests",
  description: "",
  projectId: undefined,
  status: "Todo",
  priority: "Medium",
  scheduledDate: undefined,
  dueDate: undefined,
  estimatedMinutes: undefined,
  tags: [],
  sortOrder: 0,
  createdAt: 1000,
  updatedAt: 1000,
  completedAt: undefined,
  ...overrides,
});