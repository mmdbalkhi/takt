// Application state snapshot.

open Types

type taskFilter =
  | AllTasks
  | InboxView
  | TodayView
  | ProjectView(string)
  | StatusFilter(taskStatus)

type t = {
  tasks: array<task>,
  projects: array<project>,
  plans: array<plan>,
  dependencies: array<dependency>,
  workSessions: array<workSession>,
  activityEvents: array<activityEvent>,
  today: dateOnly,
}

let empty = (~today: dateOnly): t => {
  tasks: [],
  projects: [],
  plans: [],
  dependencies: [],
  workSessions: [],
  activityEvents: [],
  today,
}
