// Pure, user-triggered sample workspace builder for exploring yatl features.
// Never auto-loaded on startup.

open Types

type workspaceSeed = {
  projects: array<project>,
  tasks: array<task>,
  plans: array<plan>,
  dependencies: array<dependency>,
  workSessions: array<workSession>,
  activityEvents: array<activityEvent>,
}

let localTimeMs = (d: dateOnly, ~hours: int, ~minutes: int): timestamp =>
  Date.makeWithYMDHM(~year=d.year, ~month=d.month - 1, ~day=d.day, ~hours, ~minutes)->Date.getTime

let build = (~today: dateOnly, ~now: timestamp): workspaceSeed => {
  let projLaunch: project = {
    id: "sample-proj-launch",
    name: "Product Launch",
    description: "Coordinated release checklist and readiness tasks.",
    color: "#1D4ED8",
    archived: false,
    createdAt: now -. 5.0 *. 86400000.0,
    updatedAt: now,
  }
  let projWriting: project = {
    id: "sample-proj-writing",
    name: "Writing",
    description: "Essays, documentation, and weekly release notes.",
    color: "#0F766E",
    archived: false,
    createdAt: now -. 4.0 *. 86400000.0,
    updatedAt: now,
  }

  let launchSteps: array<planStep> = [
    {
      id: "sample-step-spec",
      title: "Freeze launch scope",
      description: "Confirm core features and cut non-essential items.",
      estimatedMinutes: Some(45),
      priority: High,
      predecessorIds: [],
      dayOffset: 0,
      sortOrder: 0,
    },
    {
      id: "sample-step-qa",
      title: "Run QA checklist",
      description: "Verify critical flows and edge cases across browsers.",
      estimatedMinutes: Some(90),
      priority: High,
      predecessorIds: ["sample-step-spec"],
      dayOffset: 1,
      sortOrder: 1,
    },
    {
      id: "sample-step-notes",
      title: "Draft release notes",
      description: "Summarize changes and migration notes clearly.",
      estimatedMinutes: Some(60),
      priority: Medium,
      predecessorIds: ["sample-step-spec"],
      dayOffset: 2,
      sortOrder: 2,
    },
    {
      id: "sample-step-ship",
      title: "Publish v1.0 release",
      description: "Tag release, deploy build, and send announcement.",
      estimatedMinutes: Some(30),
      priority: Urgent,
      predecessorIds: ["sample-step-qa", "sample-step-notes"],
      dayOffset: 1,
      sortOrder: 3,
    },
  ]

  let launchDraft: plan = {
    id: "sample-plan-launch",
    projectId: Some(projLaunch.id),
    name: "v1.0 Launch Checklist",
    description: "Active release template with an immutable baseline snapshot.",
    status: Draft,
    steps: launchSteps,
    baseline: None,
    createdAt: now -. 3.0 *. 86400000.0,
    activatedAt: None,
  }

  let contentDraft: plan = {
    id: "sample-plan-content",
    projectId: Some(projWriting.id),
    name: "Weekly Content Cycle",
    description: "Reusable draft plan for researching, drafting, and editing posts.",
    status: Draft,
    steps: [
      {
        id: "sample-c-outline",
        title: "Outline key thesis",
        description: "Capture three supporting points and examples.",
        estimatedMinutes: Some(30),
        priority: Medium,
        predecessorIds: [],
        dayOffset: 0,
        sortOrder: 0,
      },
      {
        id: "sample-c-draft",
        title: "Write first draft",
        description: "Draft straight through without premature editing.",
        estimatedMinutes: Some(75),
        priority: High,
        predecessorIds: ["sample-c-outline"],
        dayOffset: 1,
        sortOrder: 1,
      },
      {
        id: "sample-c-publish",
        title: "Edit and publish",
        description: "Trim fluff, check links, and schedule publication.",
        estimatedMinutes: Some(45),
        priority: Medium,
        predecessorIds: ["sample-c-draft"],
        dayOffset: 2,
        sortOrder: 2,
      },
    ],
    baseline: None,
    createdAt: now -. 2.0 *. 86400000.0,
    activatedAt: None,
  }

  let startDate = DateOnly.addDays(today, -2)
  let baseState: AppState.t = {
    ...AppState.empty(~today),
    projects: [projLaunch, projWriting],
    plans: [launchDraft, contentDraft],
  }

  let (activePlans, launchTasks, launchDeps, activationEvents) = switch Commands.planActivatePlan(
    baseState,
    ~planId=launchDraft.id,
    ~startDate,
    ~makeTaskId=sid => `sample-task-${sid}`,
    ~eventId="sample-evt-activate",
    ~now=now -. 2.0 *. 86400000.0,
  ) {
  | Ok(act) =>
    // Mark first step Done on baseline date and shift final step +2d to showcase deviation tracking.
    let updatedTasks = act.tasks->Array.map(t =>
      if t.planStepId == Some("sample-step-spec") {
        {
          ...t,
          status: Done,
          completedAt: Some(localTimeMs(startDate, ~hours=14, ~minutes=30)),
          updatedAt: now -. 86400000.0,
        }
      } else if t.planStepId == Some("sample-step-ship") {
        let shifted = t.scheduledDate->Option.map(d => DateOnly.addDays(d, 2))
        {
          ...t,
          scheduledDate: shifted,
          updatedAt: now,
        }
      } else {
        t
      }
    )
    ([act.plan, contentDraft], updatedTasks, act.dependencies, [act.event])
  | Error(_) => ([launchDraft, contentDraft], [], [], [])
  }

  let overdueTask: task = {
    id: "sample-task-overdue",
    title: "Audit key event tracking",
    description: "Confirm core onboarding steps record expected local counts.",
    projectId: Some(projLaunch.id),
    planId: None,
    planStepId: None,
    status: Todo,
    priority: High,
    scheduledDate: Some(DateOnly.addDays(today, -1)),
    dueDate: Some(today),
    estimatedMinutes: Some(30),
    tags: ["qa", "release"],
    checklist: [
      {id: "sample-cl-1", title: "Verify task creation and quick add", done: true},
      {id: "sample-cl-2", title: "Check dependency conflict blocking", done: false},
      {id: "sample-cl-3", title: "Test JSON export and restore", done: false},
    ],
    recurrence: Weekly,
    sortOrder: Array.length(launchTasks),
    createdAt: now -. 3.0 *. 86400000.0,
    updatedAt: now,
    completedAt: None,
  }

  let inboxTask: task = {
    id: "sample-task-inbox",
    title: "Collect early reader notes",
    description: "Pull recurring questions into the next content outline.",
    projectId: Some(projWriting.id),
    planId: None,
    planStepId: None,
    status: Inbox,
    priority: Medium,
    scheduledDate: None,
    dueDate: None,
    estimatedMinutes: Some(20),
    tags: ["writing"],
    checklist: [],
    recurrence: NoRepeat,
    sortOrder: Array.length(launchTasks) + 1,
    createdAt: now -. 86400000.0,
    updatedAt: now,
    completedAt: None,
  }

  let allTasks = Array.concat(launchTasks, [overdueTask, inboxTask])

  let ws1Start = localTimeMs(today, ~hours=9, ~minutes=0)
  let ws2Start = localTimeMs(today, ~hours=10, ~minutes=30)
  let workSessions: array<workSession> = [
    {
      id: "sample-ws-1",
      taskId: "sample-task-sample-step-spec",
      startedAt: ws1Start,
      endedAt: ws1Start +. 45.0 *. 60000.0,
      note: Some("Confirmed scope and locked release steps"),
    },
    {
      id: "sample-ws-2",
      taskId: overdueTask.id,
      startedAt: ws2Start,
      endedAt: ws2Start +. 30.0 *. 60000.0,
      note: Some("Checked task creation and calendar drag flows"),
    },
  ]

  let seedEvent: activityEvent = {
    id: "sample-evt-seed",
    entityId: "sample",
    eventType: BackupImported,
    occurredAt: now,
    metadata: `Loaded sample workspace (2 projects, ${Int.toString(Array.length(allTasks))} tasks, 2 plans, ${Int.toString(Array.length(launchDeps))} deps, 2 sessions)`,
  }

  {
    projects: [projLaunch, projWriting],
    tasks: allTasks,
    plans: activePlans,
    dependencies: launchDeps,
    workSessions,
    activityEvents: Array.concat(activationEvents, [seedEvent]),
  }
}
