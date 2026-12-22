// yatl application shell — Phase 6:
// Calendar (Month default / Week with drag-and-drop), Today, Inbox/All (tags, dates, saved views),
// Projects, Plans (visual DAG designer + Draft-to-Active baseline locking + SVG edge creation),
// Graph (live task DAG + critical path + cascade shift), Review, Activity & JSON Backup,
// Settings (Sync, Encryption, Devices, Conflicts, Encrypted Backup),
// persistent global Focus Timer, checklists, recurring tasks, opt-in reminders, and Undo/Redo.

open Types

type activeView =
  | CalendarTab
  | TodayTab
  | InboxTab
  | ProjectsTab
  | PlansTab
  | GraphTab
  | ReviewTab
  | ActivityTab
  | SettingsTab

type undoSnapshot = {
  label: string,
  projects: array<project>,
  tasks: array<task>,
  plans: array<plan>,
  dependencies: array<dependency>,
  workSessions: array<workSession>,
  activityEvents: array<activityEvent>,
}

type inboxMode =
  | InboxOnly
  | AllMode

type editorMode =
  | Closed
  | Creating
  | Editing(task)

type loadState =
  | Loading
  | Ready
  | Failed(string)

type settingsViewProps = {
  storage: Storage.t,
  sessionEncryption: option<SyncProvider.encryptionConfig>,
  autoSyncEnabled: bool,
  periodicSnapshotsEnabled: bool,
  calendarSystem: calendarSystem,
  busy: bool,
  onEncryptionChange: option<SyncProvider.encryptionConfig> => unit,
  onAutoSyncChange: bool => unit,
  onPeriodicSnapshotsChange: bool => unit,
  onWorkspaceChanged: unit => unit,
}

// SettingsView (and the sync engine it pulls in) is loaded on demand so the
// initial workspace bundle stays small.
let loadSettingsView: unit => promise<React.component<settingsViewProps>> = %raw(`function () {
  return import('./Components/SettingsView.res.mjs').then(m => m.make);
}`)

module LazySettingsView = {
  let make = React.lazy_(loadSettingsView)
}

type syncRuntimeFlags = {
  autoSync: bool,
  periodicSnapshots: bool,
}

// Auto sync and periodic snapshots live in the lazy sync chunk as well.
let loadSyncFlags: Storage.t => promise<syncRuntimeFlags> = %raw(`function (storage) {
  return import('../Application/Sync/SyncAppRuntime.res.mjs').then(m => m.loadFlags(storage));
}`)

let runAutoSyncTick: (Storage.t, SyncProvider.encryptionConfig, float) => promise<
  result<bool, string>,
> = %raw(`function (storage, encryption, now) {
  return import('../Application/Sync/SyncAppRuntime.res.mjs').then(m => m.runAutoSync(storage, encryption, now));
}`)

let runPeriodicSnapshot: (Storage.t, string, float) => promise<result<bool, string>> = %raw(`function (storage, id, now) {
  return import('../Application/Sync/SyncAppRuntime.res.mjs').then(m => m.maybeCreatePeriodicSnapshot(storage, id, now));
}`)

let parseOptionalDate = (raw: string, fieldName: string): result<option<dateOnly>, string> => {
  let trimmed = String.trim(raw)
  if String.length(trimmed) == 0 {
    Ok(None)
  } else {
    DateOnly.fromString(trimmed)
    ->Result.map(d => Some(d))
    ->Result.mapError(_ => `${fieldName} must be a valid YYYY-MM-DD date.`)
  }
}

let parseOptionalMinutes = (raw: string): result<option<int>, string> => {
  let trimmed = String.trim(raw)
  if String.length(trimmed) == 0 {
    Ok(None)
  } else {
    switch Int.fromString(trimmed) {
    | Some(n) if n >= 0 => Ok(Some(n))
    | _ => Error("Estimate must be a non-negative integer number of minutes.")
    }
  }
}

let parseOptionalProjectId = (raw: string): option<string> => {
  let trimmed = String.trim(raw)
  String.length(trimmed) == 0 ? None : Some(trimmed)
}

let parseTags = (raw: string): array<string> =>
  raw
  ->String.split(",")
  ->Array.map(String.trim)
  ->Array.filter(s => String.length(s) > 0)

let formatTimestamp: float => string = %raw(`function (ts) {
  const d = new Date(ts);
  const pad = (n) => String(n).padStart(2, '0');
  return d.getFullYear() + '-' + pad(d.getMonth() + 1) + '-' + pad(d.getDate()) +
    ' ' + pad(d.getHours()) + ':' + pad(d.getMinutes());
}`)

let localNoonTimestamp: (int, int, int) => float = %raw(`function (y, m, d) {
  return new Date(y, m - 1, d, 12, 0, 0, 0).getTime();
}`)

let readFileText: 'file => promise<string> = %raw(`function (file) {
  return file.text();
}`)

let clearFileInput: ReactEvent.Form.t => unit = %raw(`function (evt) {
  if (evt && evt.target) evt.target.value = '';
}`)

@react.component
let make = () => {
  let (storageRef, setStorageRef) = React.useState(() => (None: option<Storage.t>))
  let (journalRef, setJournalRef) = React.useState(() => (None: option<LocalMutations.t>))
  let (appState, setAppState) = React.useState(() => AppState.empty(~today=Browser.localToday()))
  let (loadState, setLoadState) = React.useState(() => Loading)
  let (busy, setBusy) = React.useState(() => false)
  let (errorMsg, setErrorMsg) = React.useState(() => (None: option<string>))

  let (activeView, setActiveView) = React.useState(() => CalendarTab)
  let (inboxMode, setInboxMode) = React.useState(() => InboxOnly)
  let (statusSubFilter, setStatusSubFilter) = React.useState(() => (None: option<taskStatus>))
  let (projectFilterId, setProjectFilterId) = React.useState(() => (None: option<string>))
  let (selectedProjectId, setSelectedProjectId) = React.useState(() => (None: option<string>))
  let (searchQuery, setSearchQuery) = React.useState(() => "")
  let (editorMode, setEditorMode) = React.useState(() => Closed)

  let (quickTitle, setQuickTitle) = React.useState(() => "")
  let (quickDate, setQuickDate) = React.useState(() => "")

  let (eventCategoryFilter, setEventCategoryFilter) = React.useState(() => Queries.AllEvents)
  let (eventSearch, setEventSearch) = React.useState(() => "")
  let (showShortcuts, setShowShortcuts) = React.useState(() => false)
  let (confirmSampleLoad, setConfirmSampleLoad) = React.useState(() => false)

  let (focusTimer, setFocusTimer) = React.useState(() => (None: option<focusTimerState>))
  let (savedViews, setSavedViews) = React.useState(() => ([] : array<savedFilterView>))
  let (tagFilter, setTagFilter) = React.useState(() => (None: option<string>))
  let (dateFromStr, setDateFromStr) = React.useState(() => "")
  let (dateToStr, setDateToStr) = React.useState(() => "")
  let (newViewName, setNewViewName) = React.useState(() => "")
  let (dragRowTaskId, setDragRowTaskId) = React.useState(() => (None: option<string>))
  let (dropRowTaskId, setDropRowTaskId) = React.useState(() => (None: option<string>))
  let (undoStack, setUndoStack) = React.useState(() => ([] : array<undoSnapshot>))
  let (redoStack, setRedoStack) = React.useState(() => ([] : array<undoSnapshot>))
  let (noticeToast, setNoticeToast) = React.useState(() => (None: option<(string, bool)>))
  let (notifPerm, setNotifPerm) = React.useState(() => Browser.notificationPermission())
  let (activeTheme, setActiveTheme) = React.useState(() =>
    Browser.getStoredTheme()->Option.mapOr(Theme.defaultTheme, Theme.fromString)
  )
  let (calendarSystem, setCalendarSystem) = React.useState(() =>
    Browser.getStoredCalendarSystem()->Option.mapOr(Gregorian, calendarSystemFromString)
  )
  let (showDisplayMenu, setShowDisplayMenu) = React.useState(() => false)
  let (showTimerLauncher, setShowTimerLauncher) = React.useState(() => false)
  let (quickFocusTaskId, setQuickFocusTaskId) = React.useState(() => "")
  let (showAdvancedFilters, setShowAdvancedFilters) = React.useState(() => false)
  let (sessionEncryption, setSessionEncryption) = React.useState(() =>
    (None: option<SyncProvider.encryptionConfig>)
  )
  let (autoSyncEnabled, setAutoSyncEnabled) = React.useState(() => false)
  let (periodicSnapshotsEnabled, setPeriodicSnapshotsEnabled) = React.useState(() => false)

  let fileInputRef = React.useRef(Nullable.null)
  let undoRef = React.useRef(() => ())
  let redoRef = React.useRef(() => ())
  let toggleCalendarRef = React.useRef(() => ())
  let toggleFocusRef = React.useRef(() => ())
  let togglePauseRef = React.useRef(() => ())

  let showNotice = (msg: string, ~canUndo: bool=false) => {
    setNoticeToast(_ => Some((msg, canUndo)))
  }

  let makeSnapshot = (label: string, state: AppState.t): undoSnapshot => {
    label,
    projects: state.projects,
    tasks: state.tasks,
    plans: state.plans,
    dependencies: state.dependencies,
    workSessions: state.workSessions,
    activityEvents: state.activityEvents,
  }

  let pushUndoSnapshot = (label: string) => {
    let snap = makeSnapshot(label, appState)
    setUndoStack(prev => {
      let next = Array.concat(prev, [snap])
      Array.length(next) > 25 ? next->Array.slice(~start=Array.length(next) - 25, ~end=Array.length(next)) : next
    })
    setRedoStack(_ => [])
  }

  // Global keyboard shortcuts (ignored when typing in inputs/textareas/selects, except Ctrl/Cmd+Z undo/redo).
  React.useEffect0(() => {
    let bindKeydown: (string => unit) => unit => unit = %raw(`function (onKey) {
      function handler(e) {
        const target = e.target;
        const tag = target && target.tagName ? target.tagName.toUpperCase() : '';
        const isEditable = tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT' || (target && target.isContentEditable);
        if ((e.metaKey || e.ctrlKey) && !e.altKey) {
          if (!isEditable) {
            const k = e.key.toLowerCase();
            if (k === 'z' && e.shiftKey) {
              e.preventDefault();
              onKey('REDO');
              return;
            }
            if (k === 'z') {
              e.preventDefault();
              onKey('UNDO');
              return;
            }
            if (k === 'y') {
              e.preventDefault();
              onKey('REDO');
              return;
            }
          }
          return;
        }
        if (e.altKey) return;
        if (e.key === 'Escape') {
          if (!e.defaultPrevented && !isEditable) {
            onKey('Escape');
          }
          return;
        }
        if (isEditable) return;
        if (e.key === '/') {
          const input = document.querySelector('.search-input');
          if (input) {
            e.preventDefault();
            input.focus();
          }
          return;
        }
        onKey(e.key);
      }
      window.addEventListener('keydown', handler);
      return function () { window.removeEventListener('keydown', handler); };
    }`)
    let cleanup = bindKeydown(key =>
      switch key {
      | "UNDO" => undoRef.current()
      | "REDO" => redoRef.current()
      | "1" => setActiveView(_ => CalendarTab)
      | "2" =>
        setActiveView(_ => TodayTab)
        setStatusSubFilter(_ => None)
      | "3" => setActiveView(_ => InboxTab)
      | "4" => setActiveView(_ => ProjectsTab)
      | "5" => setActiveView(_ => PlansTab)
      | "6" => setActiveView(_ => GraphTab)
      | "7" => setActiveView(_ => ReviewTab)
      | "8" => setActiveView(_ => ActivityTab)
      | "9" => setActiveView(_ => SettingsTab)
      | "n" | "N" =>
        setErrorMsg(_ => None)
        setEditorMode(_ => Creating)
      | "j" | "J" => toggleCalendarRef.current()
      | "f" | "F" => toggleFocusRef.current()
      | "p" | "P" => togglePauseRef.current()
      | "?" => setShowShortcuts(prev => !prev)
      | "Escape" =>
        setShowShortcuts(_ => false)
        setShowDisplayMenu(_ => false)
        setShowTimerLauncher(_ => false)
        setEditorMode(_ => Closed)
      | _ => ()
      }
    )
    Some(cleanup)
  })

  // Open IndexedDB and hydrate all stores including workSessions, focusTimer & savedViews.
  React.useEffect0(() => {
    let cancelled = ref(false)
    let openedDb = ref(None)

    let init = async () => {
      switch await Storage.openStore() {
      | Error(err) =>
        if !cancelled.contents {
          setLoadState(_ => Failed(Storage.storageErrorToString(err)))
        }
      | Ok(storage) =>
        if cancelled.contents {
          Storage.close(storage)
        } else {
          openedDb := Some(storage)
          switch await Storage.loadFullWorkspace(storage) {
          | Error(err) => setLoadState(_ => Failed(Storage.storageErrorToString(err)))
          | Ok((projects, tasks, plans, dependencies, workSessions, activityEvents)) =>
            let loadedTimer = switch await Storage.loadFocusTimer(storage) {
            | Ok(opt) => opt
            | Error(_) => None
            }
            let loadedViews = switch await Storage.loadSavedViews(storage) {
            | Ok(arr) => arr
            | Error(_) => []
            }
            let loadedTheme = switch await Storage.loadTheme(storage) {
            | Ok(Some(key)) =>
              let t = Theme.fromString(key)
              Browser.applyTheme(Theme.toString(t), Theme.isDark(t))
              Some(t)
            | _ => None
            }
            let loadedCalendar = switch await Storage.loadCalendarSystem(storage) {
            | Ok(Some(key)) =>
              let cs = calendarSystemFromString(key)
              Browser.setStoredCalendarSystem(calendarSystemToString(cs))
              Some(cs)
            | _ => None
            }
            let flags = await loadSyncFlags(storage)
            setStorageRef(_ => Some(storage))
            setFocusTimer(_ => loadedTimer)
            setSavedViews(_ => loadedViews)
            setAutoSyncEnabled(_ => flags.autoSync)
            setPeriodicSnapshotsEnabled(_ => flags.periodicSnapshots)
            switch loadedTheme {
            | Some(t) => setActiveTheme(_ => t)
            | None => ()
            }
            switch loadedCalendar {
            | Some(cs) => setCalendarSystem(_ => cs)
            | None => ()
            }
            switch await LocalMutations.connect(
              ~storage,
              ~generateUuid=Browser.generateId,
              ~now=Browser.nowMs(),
            ) {
            | Error(err) => setLoadState(_ => Failed(Storage.storageErrorToString(err)))
            | Ok(journal) =>
              switch await LocalMutations.bootstrap(
                journal,
                ~tasks,
                ~projects,
                ~now=Browser.nowMs(),
              ) {
              | Error(err) => setLoadState(_ => Failed(Storage.storageErrorToString(err)))
              | Ok() =>
                let orderedTasks = await LocalMutations.orderTasks(journal, ~tasks)
                setJournalRef(_ => Some(journal))
                setAppState(_ => {
                  ...AppState.empty(~today=Browser.localToday()),
                  projects,
                  tasks: orderedTasks,
                  plans,
                  dependencies,
                  workSessions,
                  activityEvents,
                })
                setLoadState(_ => Ready)
              }
            }
          }
        }
      }
    }

    init()->ignore

    Some(
      () => {
        cancelled := true
        switch openedDb.contents {
        | Some(s) => Storage.close(s)
        | None => ()
        }
      },
    )
  })

  let reloadFromDb = async (storage: Storage.t) => {
    switch await Storage.loadFullWorkspace(storage) {
    | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
    | Ok((projects, tasks, plans, dependencies, workSessions, activityEvents)) =>
      let loadedViews = switch await Storage.loadSavedViews(storage) {
      | Ok(arr) => arr
      | Error(_) => []
      }
      let loadedTheme = switch await Storage.loadTheme(storage) {
      | Ok(Some(key)) =>
        let t = Theme.fromString(key)
        Browser.applyTheme(Theme.toString(t), Theme.isDark(t))
        Some(t)
      | _ => None
      }
      let loadedCalendar = switch await Storage.loadCalendarSystem(storage) {
      | Ok(Some(key)) =>
        let cs = calendarSystemFromString(key)
        Browser.setStoredCalendarSystem(calendarSystemToString(cs))
        Some(cs)
      | _ => None
      }
      setSavedViews(_ => loadedViews)
      switch loadedTheme {
      | Some(t) => setActiveTheme(_ => t)
      | None => ()
      }
      switch loadedCalendar {
      | Some(cs) => setCalendarSystem(_ => cs)
      | None => ()
      }
      switch await LocalMutations.connect(
        ~storage,
        ~generateUuid=Browser.generateId,
        ~now=Browser.nowMs(),
      ) {
      | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
      | Ok(journal) =>
        switch await LocalMutations.bootstrap(
          journal,
          ~tasks,
          ~projects,
          ~now=Browser.nowMs(),
        ) {
        | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
        | Ok() =>
          let orderedTasks = await LocalMutations.orderTasks(journal, ~tasks)
          setJournalRef(_ => Some(journal))
          setAppState(_ => {
            AppState.projects: projects,
            tasks: orderedTasks,
            plans,
            dependencies,
            workSessions,
            activityEvents,
            today: Browser.localToday(),
          })
        }
      }
    }
  }

  // Auto Sync: periodically push/pull with the primary provider while the vault is unlocked.
  React.useEffect3(() => {
    if loadState != Ready || !autoSyncEnabled {
      None
    } else {
      switch (storageRef, sessionEncryption) {
      | (Some(storage), Some(encryption)) =>
        let running = ref(false)
        let tick = async () => {
          if !running.contents {
            running := true
            switch await runAutoSyncTick(storage, encryption, Browser.nowMs()) {
            | Ok(true) => await reloadFromDb(storage)
            | Ok(false) | Error(_) => ()
            }
            running := false
          }
        }
        tick()->ignore
        let setup: (unit => unit) => int = %raw(`function (cb) {
          return window.setInterval(cb, 60000);
        }`)
        let clear: int => unit = %raw(`function (id) {
          window.clearInterval(id);
        }`)
        let id = setup(() => tick()->ignore)
        Some(() => clear(id))
      | _ => None
      }
    }
  }, (loadState == Ready, autoSyncEnabled, sessionEncryption))

  // Periodic local journal snapshots (gated to every 15 minutes by SyncBackup).
  React.useEffect2(() => {
    if loadState != Ready || !periodicSnapshotsEnabled {
      None
    } else {
      switch storageRef {
      | None => None
      | Some(storage) =>
        let tick = () => {
          let exec = async () => {
            let _ = await runPeriodicSnapshot(
              storage,
              `snapshot-${Browser.generateId()}`,
              Browser.nowMs(),
            )
            ()
          }
          exec()->ignore
        }
        tick()
        let setup: (unit => unit) => int = %raw(`function (cb) {
          return window.setInterval(cb, 60000);
        }`)
        let clear: int => unit = %raw(`function (id) {
          window.clearInterval(id);
        }`)
        let id = setup(tick)
        Some(() => clear(id))
      }
    }
  }, (loadState == Ready, periodicSnapshotsEnabled))

  let commitUndoRestore = async (snap: undoSnapshot) => {
    switch storageRef {
    | None => ()
    | Some(storage) =>
      setBusy(_ => true)
      setErrorMsg(_ => None)
      switch await Storage.replaceFullWorkspace(
        storage,
        ~projects=snap.projects,
        ~tasks=snap.tasks,
        ~plans=snap.plans,
        ~dependencies=snap.dependencies,
        ~workSessions=snap.workSessions,
        ~events=snap.activityEvents,
      ) {
      | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
      | Ok() =>
        setAppState(_ => {
          AppState.projects: snap.projects,
          tasks: snap.tasks,
          plans: snap.plans,
          dependencies: snap.dependencies,
          workSessions: snap.workSessions,
          activityEvents: snap.activityEvents,
          today: Browser.localToday(),
        })
        setEditorMode(_ => Closed)
      }
      setBusy(_ => false)
    }
  }

  let runUndo = () => {
    if Array.length(undoStack) > 0 && !busy {
      let target = undoStack->Array.getUnsafe(Array.length(undoStack) - 1)
      let currentSnap = makeSnapshot(target.label, appState)
      setUndoStack(prev => prev->Array.slice(~start=0, ~end=Array.length(prev) - 1))
      setRedoStack(prev => Array.concat(prev, [currentSnap]))
      showNotice(`Undid: ${target.label}`)
      commitUndoRestore(target)->ignore
    }
  }

  let runRedo = () => {
    if Array.length(redoStack) > 0 && !busy {
      let target = redoStack->Array.getUnsafe(Array.length(redoStack) - 1)
      let currentSnap = makeSnapshot(target.label, appState)
      setRedoStack(prev => prev->Array.slice(~start=0, ~end=Array.length(prev) - 1))
      setUndoStack(prev => Array.concat(prev, [currentSnap]))
      showNotice(`Redid: ${target.label}`)
      commitUndoRestore(target)->ignore
    }
  }

  undoRef.current = runUndo
  redoRef.current = runRedo

  let maybeSpawnRecurring = async (journal: LocalMutations.t, prevTask: task, updatedTask: task) => {
    if prevTask.status != Done && updatedTask.status == Done && updatedTask.recurrence != NoRepeat {
      switch Commands.planSpawnRecurringTask(
        appState,
        ~completedTask=updatedTask,
        ~newTaskId=Browser.generateId(),
        ~eventId=Browser.generateId(),
        ~now=Browser.nowMs(),
      ) {
      | None => ()
      | Some(spawnMut) =>
        switch await LocalMutations.saveTaskMutation(journal, spawnMut, ~prev=None) {
        | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
        | Ok() =>
          setAppState(prev => {
            ...prev,
            tasks: Array.concat(prev.tasks, [spawnMut.task]),
            activityEvents: Array.concat(prev.activityEvents, [spawnMut.event]),
          })
          let nextDateStr = spawnMut.task.scheduledDate->Option.mapOr("upcoming", DateOnly.toString)
          showNotice(`Scheduled next occurrence for ${nextDateStr}`, ~canUndo=true)
        }
      }
    }
  }

  let runCreateTask = async (
    ~title: string,
    ~description: string="",
    ~projectId: option<string>=None,
    ~status: taskStatus=Inbox,
    ~priority: priority=Medium,
    ~scheduledDate: option<dateOnly>=None,
    ~dueDate: option<dateOnly>=None,
    ~estimatedMinutes: option<int>=None,
    ~tags: array<string>=[],
    ~checklist: array<checklistItem>=[],
    ~recurrence: recurrenceRule=NoRepeat,
    ~onSuccess: unit => unit=() => (),
  ) => {
    switch journalRef {
    | None => setErrorMsg(_ => Some("Local database is not ready yet."))
    | Some(journal) =>
      let now = Browser.nowMs()
      switch Commands.planCreateTask(
        appState,
        ~taskId=Browser.generateId(),
        ~eventId=Browser.generateId(),
        ~title,
        ~description,
        ~projectId,
        ~status,
        ~priority,
        ~scheduledDate,
        ~dueDate,
        ~estimatedMinutes,
        ~tags,
        ~checklist,
        ~recurrence,
        ~now,
      ) {
      | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
      | Ok(mutation) =>
        pushUndoSnapshot(`Create "${mutation.task.title}"`)
        setBusy(_ => true)
        setErrorMsg(_ => None)
        switch await LocalMutations.saveTaskMutation(journal, mutation, ~prev=None) {
        | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
        | Ok() =>
          setAppState(prev => {
            ...prev,
            tasks: Array.concat(prev.tasks, [mutation.task]),
            activityEvents: Array.concat(prev.activityEvents, [mutation.event]),
          })
          onSuccess()
        }
        setBusy(_ => false)
      }
    }
  }

  let runUpdateTask = async (
    ~taskId: string,
    ~patch: Task.updateTaskInput,
    ~onSuccess: unit => unit=() => (),
  ) => {
    switch journalRef {
    | None => setErrorMsg(_ => Some("Local database is not ready yet."))
    | Some(journal) =>
      let prevTaskOpt = appState.tasks->Array.find(t => t.id == taskId)
      let now = Browser.nowMs()
      switch Commands.planUpdateTask(
        appState,
        ~taskId,
        ~eventId=Browser.generateId(),
        ~patch,
        ~now,
      ) {
      | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
      | Ok(mutation) =>
        pushUndoSnapshot(`Update "${mutation.task.title}"`)
        setBusy(_ => true)
        setErrorMsg(_ => None)
        switch await LocalMutations.saveTaskMutation(journal, mutation, ~prev=prevTaskOpt) {
        | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
        | Ok() =>
          setAppState(prev => {
            ...prev,
            tasks: prev.tasks->Array.map(t => t.id == taskId ? mutation.task : t),
            activityEvents: Array.concat(prev.activityEvents, [mutation.event]),
          })
          switch prevTaskOpt {
          | Some(prevTask) => await maybeSpawnRecurring(journal, prevTask, mutation.task)
          | None => ()
          }
          onSuccess()
        }
        setBusy(_ => false)
      }
    }
  }

  let runDeleteTask = async (taskId: string) => {
    switch (storageRef, journalRef) {
    | (Some(storage), Some(journal)) =>
      let deletedTitle =
        appState.tasks->Array.find(t => t.id == taskId)->Option.mapOr("task", t => t.title)
      let now = Browser.nowMs()
      switch Commands.planDeleteTask(appState, ~taskId, ~eventId=Browser.generateId(), ~now) {
      | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
      | Ok(deletion) =>
        pushUndoSnapshot(`Delete "${deletedTitle}"`)
        setBusy(_ => true)
        setErrorMsg(_ => None)
        switch await LocalMutations.commitTaskDeletion(journal, deletion) {
        | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
        | Ok() =>
          let removedDeps = Set.make()
          deletion.removedDependencyIds->Array.forEach(id => Set.add(removedDeps, id))
          let removedSessions = Set.make()
          deletion.removedWorkSessionIds->Array.forEach(id => Set.add(removedSessions, id))
          setAppState(prev => {
            ...prev,
            tasks: prev.tasks->Array.filter(t => t.id != taskId),
            dependencies: prev.dependencies->Array.filter(d => !Set.has(removedDeps, d.id)),
            workSessions: prev.workSessions->Array.filter(s => !Set.has(removedSessions, s.id)),
            activityEvents: Array.concat(prev.activityEvents, [deletion.event]),
          })
          switch focusTimer {
          | Some(ft) if ft.taskId == taskId =>
            setFocusTimer(_ => None)
            let _ = await Storage.clearFocusTimer(storage)
          | _ => ()
          }
          switch editorMode {
          | Editing(editing) if editing.id == taskId => setEditorMode(_ => Closed)
          | _ => ()
          }
          showNotice(`Deleted "${deletedTitle}"`, ~canUndo=true)
        }
        setBusy(_ => false)
      }
    | _ => setErrorMsg(_ => Some("Local database is not ready yet."))
    }
  }

  let runReorderTasks = async (orderedTasks: array<task>, taskId: string, direction: int) => {
    switch journalRef {
    | None => setErrorMsg(_ => Some("Local database is not ready yet."))
    | Some(journal) =>
      let now = Browser.nowMs()
      switch Commands.planReorderWithinList(
        ~orderedTasks,
        ~taskId,
        ~direction,
        ~eventId=Browser.generateId(),
        ~now,
      ) {
      | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
      | Ok(batch) =>
        if Array.length(batch.tasks) > 0 {
          pushUndoSnapshot("Reorder tasks")
          setBusy(_ => true)
          setErrorMsg(_ => None)
          let targetIndex = orderedTasks->Array.findIndex(t => t.id == taskId) + direction
          switch await LocalMutations.reorderTask(
            journal,
            ~orderedTasks,
            ~taskId,
            ~targetIndex,
            ~now,
          ) {
          | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
          | Ok() =>
            let updatedById = Map.make()
            batch.tasks->Array.forEach(t => Map.set(updatedById, t.id, t))
            setAppState(prev => {
              ...prev,
              tasks: prev.tasks->Array.map(t =>
                switch Map.get(updatedById, t.id) {
                | Some(next) => next
                | None => t
                }
              ),
              activityEvents: Array.concat(prev.activityEvents, [batch.event]),
            })
          }
          setBusy(_ => false)
        }
      }
    }
  }

  let runMoveTaskToIndex = async (orderedTasks: array<task>, taskId: string, targetIndex: int) => {
    switch journalRef {
    | None => setErrorMsg(_ => Some("Local database is not ready yet."))
    | Some(journal) =>
      let now = Browser.nowMs()
      switch Commands.planMoveTaskToIndex(
        ~orderedTasks,
        ~taskId,
        ~targetIndex,
        ~eventId=Browser.generateId(),
        ~now,
      ) {
      | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
      | Ok(batch) =>
        if Array.length(batch.tasks) > 0 {
          pushUndoSnapshot("Reorder tasks")
          setBusy(_ => true)
          setErrorMsg(_ => None)
          switch await LocalMutations.reorderTask(
            journal,
            ~orderedTasks,
            ~taskId,
            ~targetIndex,
            ~now,
          ) {
          | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
          | Ok() =>
            let updatedById = Map.make()
            batch.tasks->Array.forEach(t => Map.set(updatedById, t.id, t))
            setAppState(prev => {
              ...prev,
              tasks: prev.tasks->Array.map(t =>
                switch Map.get(updatedById, t.id) {
                | Some(next) => next
                | None => t
                }
              ),
              activityEvents: Array.concat(prev.activityEvents, [batch.event]),
            })
          }
          setBusy(_ => false)
        }
      }
    }
  }

  let runCascadeShift = (~rootTaskId: string, ~shiftDays: int) => {
    let exec = async () => {
      switch journalRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(journal) =>
        let now = Browser.nowMs()
        switch Commands.planCascadeShiftTasks(
          appState,
          ~rootTaskId,
          ~shiftDays,
          ~eventId=Browser.generateId(),
          ~now,
        ) {
        | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
        | Ok(batch) =>
          if Array.length(batch.tasks) > 0 {
            pushUndoSnapshot("Cascade shift tasks")
            setBusy(_ => true)
            setErrorMsg(_ => None)
            switch await LocalMutations.saveTaskBatch(journal, batch, ~prevTasks=appState.tasks) {
            | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
            | Ok() =>
              let updatedById = Map.make()
              batch.tasks->Array.forEach(t => Map.set(updatedById, t.id, t))
              setAppState(prev => {
                ...prev,
                tasks: prev.tasks->Array.map(t =>
                  switch Map.get(updatedById, t.id) {
                  | Some(next) => next
                  | None => t
                  }
                ),
                activityEvents: Array.concat(prev.activityEvents, [batch.event]),
              })
              let sign = shiftDays > 0 ? `+${Int.toString(shiftDays)}` : Int.toString(shiftDays)
              showNotice(
                `Shifted ${Int.toString(Array.length(batch.tasks))} task(s) by ${sign}d`,
                ~canUndo=true,
              )
            }
            setBusy(_ => false)
          }
        }
      }
    }
    exec()->ignore
  }

  let runAddDependency = (~predecessorId: string, ~successorId: string, ~lagDays: int) => {
    let exec = async () => {
      switch storageRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(storage) =>
        let now = Browser.nowMs()
        switch Commands.planAddDependency(
          appState,
          ~predecessorId,
          ~successorId,
          ~lagDays,
          ~eventId=Browser.generateId(),
          ~now,
        ) {
        | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
        | Ok(mutation) =>
          pushUndoSnapshot("Add dependency")
          setBusy(_ => true)
          setErrorMsg(_ => None)
          switch await Storage.saveDependencyMutation(storage, mutation) {
          | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
          | Ok() =>
            setAppState(prev => {
              ...prev,
              dependencies: Array.concat(
                prev.dependencies->Array.filter(d => d.id != mutation.dependency.id),
                [mutation.dependency],
              ),
              activityEvents: Array.concat(prev.activityEvents, [mutation.event]),
            })
          }
          setBusy(_ => false)
        }
      }
    }
    exec()->ignore
  }

  let runRemoveDependency = (dependencyId: string) => {
    let exec = async () => {
      switch storageRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(storage) =>
        let now = Browser.nowMs()
        switch Commands.planRemoveDependency(
          appState,
          ~dependencyId,
          ~eventId=Browser.generateId(),
          ~now,
        ) {
        | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
        | Ok(deletion) =>
          pushUndoSnapshot("Remove dependency")
          setBusy(_ => true)
          setErrorMsg(_ => None)
          switch await Storage.commitDependencyDeletion(storage, deletion) {
          | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
          | Ok() =>
            setAppState(prev => {
              ...prev,
              dependencies: prev.dependencies->Array.filter(d => d.id != dependencyId),
              activityEvents: Array.concat(prev.activityEvents, [deletion.event]),
            })
          }
          setBusy(_ => false)
        }
      }
    }
    exec()->ignore
  }

  let runLogWorkSession = (
    ~taskId: string,
    ~minutes: int,
    ~dateStr: string,
    ~note: string,
  ) => {
    let exec = async () => {
      switch storageRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(storage) =>
        if minutes <= 0 {
          setErrorMsg(_ => Some("Work session duration must be at least 1 minute."))
        } else {
          switch DateOnly.fromString(String.trim(dateStr)) {
          | Error(_) => setErrorMsg(_ => Some("Session date must be a valid YYYY-MM-DD date."))
          | Ok(d) =>
            let startedAt = localNoonTimestamp(d.year, d.month, d.day)
            let endedAt = startedAt +. Int.toFloat(minutes) *. 60000.0
            let now = Browser.nowMs()
            switch Commands.planLogWorkSession(
              appState,
              ~sessionId=Browser.generateId(),
              ~taskId,
              ~startedAt,
              ~endedAt,
              ~note,
              ~eventId=Browser.generateId(),
              ~now,
            ) {
            | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
            | Ok(mutation) =>
              pushUndoSnapshot("Log work session")
              setBusy(_ => true)
              setErrorMsg(_ => None)
              switch await Storage.saveWorkSessionMutation(storage, mutation) {
              | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
              | Ok() =>
                setAppState(prev => {
                  ...prev,
                  workSessions: Array.concat(prev.workSessions, [mutation.session]),
                  activityEvents: Array.concat(prev.activityEvents, [mutation.event]),
                })
              }
              setBusy(_ => false)
            }
          }
        }
      }
    }
    exec()->ignore
  }

  let runDeleteWorkSession = (sessionId: string) => {
    let exec = async () => {
      switch storageRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(storage) =>
        let now = Browser.nowMs()
        switch Commands.planDeleteWorkSession(
          appState,
          ~sessionId,
          ~eventId=Browser.generateId(),
          ~now,
        ) {
        | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
        | Ok(deletion) =>
          pushUndoSnapshot("Delete work session")
          setBusy(_ => true)
          setErrorMsg(_ => None)
          switch await Storage.commitWorkSessionDeletion(storage, deletion) {
          | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
          | Ok() =>
            setAppState(prev => {
              ...prev,
              workSessions: prev.workSessions->Array.filter(s => s.id != sessionId),
              activityEvents: Array.concat(prev.activityEvents, [deletion.event]),
            })
          }
          setBusy(_ => false)
        }
      }
    }
    exec()->ignore
  }

  let runCreatePlan = (
    ~name: string,
    ~description: string,
    ~projectId: option<string>,
    ~onCreated: plan => unit,
  ) => {
    let exec = async () => {
      switch storageRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(storage) =>
        let now = Browser.nowMs()
        switch Commands.planCreatePlan(
          ~planId=Browser.generateId(),
          ~projectId,
          ~name,
          ~description,
          ~eventId=Browser.generateId(),
          ~now,
        ) {
        | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
        | Ok(mutation) =>
          pushUndoSnapshot("Create plan")
          setBusy(_ => true)
          setErrorMsg(_ => None)
          switch await Storage.savePlanMutation(storage, mutation) {
          | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
          | Ok() =>
            setAppState(prev => {
              ...prev,
              plans: Array.concat(prev.plans, [mutation.plan]),
              activityEvents: Array.concat(prev.activityEvents, [mutation.event]),
            })
            onCreated(mutation.plan)
          }
          setBusy(_ => false)
        }
      }
    }
    exec()->ignore
  }

  let runSaveDraftPlan = (
    ~planId: string,
    ~name: string,
    ~description: string,
    ~projectId: option<string>,
    ~steps: array<planStep>,
    ~onSaved: unit => unit,
  ) => {
    let exec = async () => {
      switch storageRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(storage) =>
        let now = Browser.nowMs()
        switch Commands.planUpdateDraftPlan(
          appState,
          ~planId,
          ~name,
          ~description,
          ~projectId,
          ~steps,
          ~eventId=Browser.generateId(),
          ~now,
        ) {
        | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
        | Ok(mutation) =>
          pushUndoSnapshot("Update draft plan")
          setBusy(_ => true)
          setErrorMsg(_ => None)
          switch await Storage.savePlanMutation(storage, mutation) {
          | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
          | Ok() =>
            setAppState(prev => {
              ...prev,
              plans: prev.plans->Array.map(p => p.id == planId ? mutation.plan : p),
              activityEvents: Array.concat(prev.activityEvents, [mutation.event]),
            })
            onSaved()
          }
          setBusy(_ => false)
        }
      }
    }
    exec()->ignore
  }

  let runActivatePlan = (~planId: string, ~startDate: dateOnly, ~onActivated: unit => unit) => {
    let exec = async () => {
      switch storageRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(storage) =>
        let now = Browser.nowMs()
        switch Commands.planActivatePlan(
          appState,
          ~planId,
          ~startDate,
          ~makeTaskId=_ => Browser.generateId(),
          ~eventId=Browser.generateId(),
          ~now,
        ) {
        | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
        | Ok(activation) =>
          pushUndoSnapshot("Activate plan")
          setBusy(_ => true)
          setErrorMsg(_ => None)
          switch await Storage.commitPlanActivation(storage, activation) {
          | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
          | Ok() =>
            setAppState(prev => {
              ...prev,
              plans: prev.plans->Array.map(p => p.id == planId ? activation.plan : p),
              tasks: Array.concat(prev.tasks, activation.tasks),
              dependencies: Array.concat(prev.dependencies, activation.dependencies),
              activityEvents: Array.concat(prev.activityEvents, [activation.event]),
            })
            onActivated()
          }
          setBusy(_ => false)
        }
      }
    }
    exec()->ignore
  }

  let runTransitionPlanStatus = (~planId: string, ~nextStatus: planStatus) => {
    let exec = async () => {
      switch storageRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(storage) =>
        let now = Browser.nowMs()
        switch Commands.planTransitionStatus(
          appState,
          ~planId,
          ~nextStatus,
          ~eventId=Browser.generateId(),
          ~now,
        ) {
        | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
        | Ok(mutation) =>
          pushUndoSnapshot("Change plan status")
          setBusy(_ => true)
          setErrorMsg(_ => None)
          switch await Storage.savePlanMutation(storage, mutation) {
          | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
          | Ok() =>
            setAppState(prev => {
              ...prev,
              plans: prev.plans->Array.map(p => p.id == planId ? mutation.plan : p),
              activityEvents: Array.concat(prev.activityEvents, [mutation.event]),
            })
          }
          setBusy(_ => false)
        }
      }
    }
    exec()->ignore
  }

  let runClonePlan = (~planId: string, ~onCloned: plan => unit) => {
    let exec = async () => {
      switch storageRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(storage) =>
        let now = Browser.nowMs()
        switch Commands.planClonePlanAsDraft(
          appState,
          ~sourcePlanId=planId,
          ~newPlanId=Browser.generateId(),
          ~makeStepId=_ => Browser.generateId(),
          ~eventId=Browser.generateId(),
          ~now,
        ) {
        | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
        | Ok(mutation) =>
          pushUndoSnapshot("Clone plan")
          setBusy(_ => true)
          setErrorMsg(_ => None)
          switch await Storage.savePlanMutation(storage, mutation) {
          | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
          | Ok() =>
            setAppState(prev => {
              ...prev,
              plans: Array.concat(prev.plans, [mutation.plan]),
              activityEvents: Array.concat(prev.activityEvents, [mutation.event]),
            })
            onCloned(mutation.plan)
          }
          setBusy(_ => false)
        }
      }
    }
    exec()->ignore
  }

  let runDeletePlan = (~planId: string, ~onDeleted: unit => unit) => {
    let exec = async () => {
      switch storageRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(storage) =>
        let now = Browser.nowMs()
        switch Commands.planDeletePlan(appState, ~planId, ~eventId=Browser.generateId(), ~now) {
        | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
        | Ok(deletion) =>
          pushUndoSnapshot("Delete plan")
          setBusy(_ => true)
          setErrorMsg(_ => None)
          switch await Storage.commitPlanDeletion(storage, deletion) {
          | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
          | Ok() =>
            setAppState(prev => {
              ...prev,
              plans: prev.plans->Array.filter(p => p.id != planId),
              activityEvents: Array.concat(prev.activityEvents, [deletion.event]),
            })
            onDeleted()
          }
          setBusy(_ => false)
        }
      }
    }
    exec()->ignore
  }

  let runCreateProject = (
    ~name: string,
    ~description: string,
    ~color: string,
    ~onSuccess: unit => unit,
  ) => {
    let exec = async () => {
      switch journalRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(journal) =>
        let now = Browser.nowMs()
        switch Commands.planCreateProject(
          ~projectId=Browser.generateId(),
          ~eventId=Browser.generateId(),
          ~name,
          ~description,
          ~color,
          ~now,
        ) {
        | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
        | Ok(mutation) =>
          pushUndoSnapshot("Create project")
          setBusy(_ => true)
          setErrorMsg(_ => None)
          switch await LocalMutations.saveProjectMutation(journal, mutation) {
          | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
          | Ok() =>
            setAppState(prev => {
              ...prev,
              projects: Array.concat(prev.projects, [mutation.project]),
              activityEvents: Array.concat(prev.activityEvents, [mutation.event]),
            })
            onSuccess()
          }
          setBusy(_ => false)
        }
      }
    }
    exec()->ignore
  }

  let runUpdateProject = (
    ~projectId: string,
    ~name: string,
    ~description: string,
    ~color: string,
    ~archived: bool,
    ~onSuccess: unit => unit,
  ) => {
    let exec = async () => {
      switch journalRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(journal) =>
        let now = Browser.nowMs()
        switch Commands.planUpdateProject(
          appState,
          ~projectId,
          ~eventId=Browser.generateId(),
          ~name,
          ~description,
          ~color,
          ~archived,
          ~now,
        ) {
        | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
        | Ok(mutation) =>
          pushUndoSnapshot("Update project")
          setBusy(_ => true)
          setErrorMsg(_ => None)
          switch await LocalMutations.saveProjectMutation(journal, mutation) {
          | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
          | Ok() =>
            setAppState(prev => {
              ...prev,
              projects: prev.projects->Array.map(p => p.id == projectId ? mutation.project : p),
              activityEvents: Array.concat(prev.activityEvents, [mutation.event]),
            })
            onSuccess()
          }
          setBusy(_ => false)
        }
      }
    }
    exec()->ignore
  }

  let runDeleteProject = (~projectId: string, ~onSuccess: unit => unit) => {
    let exec = async () => {
      switch journalRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(journal) =>
        let now = Browser.nowMs()
        switch Commands.planDeleteProject(
          appState,
          ~projectId,
          ~eventId=Browser.generateId(),
          ~now,
        ) {
        | Error(domainErr) => setErrorMsg(_ => Some(domainErrorToString(domainErr)))
        | Ok(deletion) =>
          pushUndoSnapshot("Delete project")
          setBusy(_ => true)
          setErrorMsg(_ => None)
          switch await LocalMutations.commitProjectDeletion(
            journal,
            deletion,
            ~prevTasks=appState.tasks,
          ) {
          | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
          | Ok() =>
            let unlinkedById = Map.make()
            deletion.unlinkedTasks->Array.forEach(t => Map.set(unlinkedById, t.id, t))
            setAppState(prev => {
              ...prev,
              projects: prev.projects->Array.filter(p => p.id != projectId),
              tasks: prev.tasks->Array.map(t =>
                switch Map.get(unlinkedById, t.id) {
                | Some(next) => next
                | None => t
                }
              ),
              activityEvents: Array.concat(prev.activityEvents, [deletion.event]),
            })
            if projectFilterId == Some(projectId) {
              setProjectFilterId(_ => None)
            }
            onSuccess()
          }
          setBusy(_ => false)
        }
      }
    }
    exec()->ignore
  }

  let handleScheduleTask = (taskId: string, targetDate: dateOnly) => {
    let patch: Task.updateTaskInput = {
      ...Task.emptyPatch,
      scheduledDate: Some(Some(targetDate)),
    }
    runUpdateTask(~taskId, ~patch)->ignore
  }

  let handleQuickAddOnDate = (title: string, targetDate: dateOnly) => {
    runCreateTask(~title, ~status=Todo, ~scheduledDate=Some(targetDate))->ignore
  }

  let handleQuickAddSubmit = (evt: ReactEvent.Form.t) => {
    ReactEvent.Form.preventDefault(evt)
    let rawDate =
      String.length(String.trim(quickDate)) > 0
        ? quickDate
        : activeView == TodayTab
        ? DateOnly.toString(appState.today)
        : ""

    switch parseOptionalDate(rawDate, "Scheduled date") {
    | Error(msg) => setErrorMsg(_ => Some(msg))
    | Ok(scheduledDate) =>
      let defaultStatus = switch (activeView, inboxMode, scheduledDate) {
      | (InboxTab, InboxOnly, _) => Inbox
      | (TodayTab, _, _) => Todo
      | (_, _, Some(_)) => Todo
      | (_, _, None) => Inbox
      }
      let defaultProjectId = switch activeView {
      | ProjectsTab => selectedProjectId
      | InboxTab if inboxMode == AllMode =>
        switch projectFilterId {
        | Some("__none__") | None => None
        | Some(pid) => Some(pid)
        }
      | _ => None
      }
      runCreateTask(
        ~title=quickTitle,
        ~projectId=defaultProjectId,
        ~status=defaultStatus,
        ~scheduledDate,
        ~onSuccess=() => {
          setQuickTitle(_ => "")
          setQuickDate(_ => "")
        },
      )->ignore
    }
  }

  let persistFocusTimer = (next: option<focusTimerState>) => {
    setFocusTimer(_ => next)
    switch storageRef {
    | None => ()
    | Some(storage) =>
      switch next {
      | Some(timer) => Storage.saveFocusTimer(storage, timer)->ignore
      | None => Storage.clearFocusTimer(storage)->ignore
      }
    }
  }

  let startFocusTimer = (~task: task, ~mode: timerMode=Stopwatch, ~targetMinutes: int=25) => {
    let next: focusTimerState = {
      taskId: task.id,
      mode,
      targetMinutes,
      running: true,
      startedAtMs: Some(Browser.nowMs()),
      accumulatedMs: 0.0,
    }
    setShowTimerLauncher(_ => false)
    persistFocusTimer(Some(next))
  }

  let selectTheme = (nextTheme: Theme.id) => {
    let key = Theme.toString(nextTheme)
    setActiveTheme(_ => nextTheme)
    Browser.applyTheme(key, Theme.isDark(nextTheme))
    switch storageRef {
    | Some(storage) => Storage.saveTheme(storage, key)->ignore
    | None => ()
    }
  }

  let selectCalendarSystem = (nextSystem: calendarSystem) => {
    let key = calendarSystemToString(nextSystem)
    setCalendarSystem(_ => nextSystem)
    Browser.setStoredCalendarSystem(key)
    switch storageRef {
    | Some(storage) => Storage.saveCalendarSystem(storage, key)->ignore
    | None => ()
    }
  }

  let toggleCalendarSystem = () => {
    let next = switch calendarSystem {
    | Gregorian => Jalali
    | Jalali => Gregorian
    }
    selectCalendarSystem(next)
    showNotice(
      switch next {
      | Jalali => "Calendar: Jalali (Solar Hijri)"
      | Gregorian => "Calendar: Gregorian"
      },
    )
  }

  toggleCalendarRef.current = toggleCalendarSystem

  let toggleFocusTimerRunning = () => {
    switch focusTimer {
    | None => ()
    | Some(timer) =>
      let now = Browser.nowMs()
      let next = if timer.running {
        let elapsed = FocusTimerBar.elapsedMsFor(timer, ~nowMs=now)
        {
          ...timer,
          running: false,
          startedAtMs: None,
          accumulatedMs: elapsed,
        }
      } else {
        {
          ...timer,
          running: true,
          startedAtMs: Some(now),
        }
      }
      persistFocusTimer(Some(next))
    }
  }

  togglePauseRef.current = toggleFocusTimerRunning
  toggleFocusRef.current = () => {
    if Option.isNone(focusTimer) {
      setShowDisplayMenu(_ => false)
      setShowTimerLauncher(prev => !prev)
    }
  }

  let changeFocusTimerMode = (mode: timerMode, targetMinutes: int) => {
    switch focusTimer {
    | None => ()
    | Some(timer) =>
      let next: focusTimerState = {
        ...timer,
        mode,
        targetMinutes,
      }
      persistFocusTimer(Some(next))
    }
  }

  let stopAndLogFocusTimer = (~minutes: int, ~note: string) => {
    switch focusTimer {
    | None => ()
    | Some(timer) =>
      runLogWorkSession(
        ~taskId=timer.taskId,
        ~minutes,
        ~dateStr=DateOnly.toString(Browser.localToday()),
        ~note,
      )
      persistFocusTimer(None)
      showNotice(`Logged ${Int.toString(minutes)}m focus session`)
    }
  }

  let discardFocusTimer = () => {
    persistFocusTimer(None)
  }

  let handleSaveCurrentView = (evt: ReactEvent.Form.t) => {
    ReactEvent.Form.preventDefault(evt)
    let trimmed = String.trim(newViewName)
    if String.length(trimmed) > 0 {
      let optFrom = switch parseOptionalDate(dateFromStr, "From date") {
      | Ok(d) => d
      | Error(_) => None
      }
      let optTo = switch parseOptionalDate(dateToStr, "To date") {
      | Ok(d) => d
      | Error(_) => None
      }
      let view: savedFilterView = {
        id: Browser.generateId(),
        name: trimmed,
        statusFilter: statusSubFilter,
        projectIdFilter: projectFilterId,
        tagFilter,
        dateFrom: optFrom,
        dateTo: optTo,
        search: searchQuery,
      }
      let next = Array.concat(savedViews, [view])
      setSavedViews(_ => next)
      setNewViewName(_ => "")
      switch storageRef {
      | Some(storage) => Storage.saveSavedViews(storage, next)->ignore
      | None => ()
      }
    }
  }

  let handleLoadSavedView = (view: savedFilterView) => {
    setActiveView(_ => InboxTab)
    setInboxMode(_ => AllMode)
    setStatusSubFilter(_ => view.statusFilter)
    setProjectFilterId(_ => view.projectIdFilter)
    setTagFilter(_ => view.tagFilter)
    setDateFromStr(_ => view.dateFrom->Option.mapOr("", DateOnly.toString))
    setDateToStr(_ => view.dateTo->Option.mapOr("", DateOnly.toString))
    setSearchQuery(_ => view.search)
  }

  let handleDeleteSavedView = (id: string) => {
    let next = savedViews->Array.filter(v => v.id != id)
    setSavedViews(_ => next)
    switch storageRef {
    | Some(storage) => Storage.saveSavedViews(storage, next)->ignore
    | None => ()
    }
  }

  let notifyDueSummary = () => {
    let derivs = Queries.derivations(appState)
    let overdueCount =
      appState.tasks->Array.filter(t =>
        Map.get(derivs, t.id)->Option.mapOr(false, d => d.isOverdue)
      )->Array.length
    let todayCount =
      appState.tasks->Array.filter(t =>
        !isTerminalStatus(t.status) &&
        t.scheduledDate->Option.mapOr(false, d => DateOnly.equals(d, appState.today))
      )->Array.length
    let body = `${Int.toString(todayCount)} scheduled today, ${Int.toString(overdueCount)} overdue.`
    Browser.notifyUser("yatl Reminders", body)
    showNotice(`Reminders: ${body}`)
  }

  let handleEnableReminders = () => {
    let exec = async () => {
      let perm = await Browser.requestNotificationPermission()
      setNotifPerm(_ => perm)
      if perm == "granted" {
        notifyDueSummary()
      } else {
        showNotice(
          perm == "unsupported"
            ? "Browser notifications are not supported in this environment."
            : "Notifications were not granted by the browser.",
        )
      }
    }
    exec()->ignore
  }

  let handleFormSubmit = (values: TaskForm.formValues) => {
    switch (
      parseOptionalDate(values.scheduledDate, "Scheduled date"),
      parseOptionalDate(values.dueDate, "Due date"),
      parseOptionalMinutes(values.estimatedMinutes),
    ) {
    | (Error(msg), _, _) | (_, Error(msg), _) | (_, _, Error(msg)) =>
      setErrorMsg(_ => Some(msg))
    | (Ok(scheduledDate), Ok(dueDate), Ok(estimatedMinutes)) =>
      let projectId = parseOptionalProjectId(values.projectId)
      let tags = parseTags(values.tagsText)
      switch editorMode {
      | Creating =>
        runCreateTask(
          ~title=values.title,
          ~description=values.description,
          ~projectId,
          ~status=values.status,
          ~priority=values.priority,
          ~scheduledDate,
          ~dueDate,
          ~estimatedMinutes,
          ~tags,
          ~checklist=values.checklist,
          ~recurrence=values.recurrence,
          ~onSuccess=() => setEditorMode(_ => Closed),
        )->ignore
      | Editing(existing) =>
        let patch: Task.updateTaskInput = {
          ...Task.emptyPatch,
          title: Some(values.title),
          description: Some(values.description),
          projectId: Some(projectId),
          status: Some(values.status),
          priority: Some(values.priority),
          scheduledDate: Some(scheduledDate),
          dueDate: Some(dueDate),
          estimatedMinutes: Some(estimatedMinutes),
          tags: Some(tags),
          checklist: Some(values.checklist),
          recurrence: Some(values.recurrence),
        }
        runUpdateTask(
          ~taskId=existing.id,
          ~patch,
          ~onSuccess=() => setEditorMode(_ => Closed),
        )->ignore
      | Closed => ()
      }
    }
  }

  let handleToggleDone = (task: task) => {
    let nextStatus = task.status == Done ? Todo : Done
    let patch: Task.updateTaskInput = {...Task.emptyPatch, status: Some(nextStatus)}
    runUpdateTask(~taskId=task.id, ~patch)->ignore
  }

  let handleChangeStatus = (task: task, nextStatus: taskStatus) => {
    let patch: Task.updateTaskInput = {...Task.emptyPatch, status: Some(nextStatus)}
    runUpdateTask(~taskId=task.id, ~patch)->ignore
  }

  let handleExportBackup = () => {
    let now = Browser.nowMs()
    let json = ExportImport.exportJson(
      ~projects=appState.projects,
      ~tasks=appState.tasks,
      ~plans=appState.plans,
      ~dependencies=appState.dependencies,
      ~workSessions=appState.workSessions,
      ~activityEvents=appState.activityEvents,
      ~savedViews,
      ~theme=Some(Theme.toString(activeTheme)),
      ~calendarSystem=Some(calendarSystemToString(calendarSystem)),
      ~now,
    )
    let stamp = DateOnly.toString(appState.today)
    Browser.downloadJson(`yatl-backup-${stamp}.json`, json)
  }

  let handleImportFile = (evt: ReactEvent.Form.t) => {
    let files = ReactEvent.Form.target(evt)["files"]
    if Array.length(files) > 0 {
      let file = files->Array.getUnsafe(0)
      let importTask = async () => {
        switch storageRef {
        | None => setErrorMsg(_ => Some("Local database is not ready yet."))
        | Some(storage) =>
          setBusy(_ => true)
          setErrorMsg(_ => None)
          let text = await readFileText(file)
          switch ExportImport.parseImportJson(text) {
          | Error(msg) => setErrorMsg(_ => Some(`Import failed: ${msg}`))
          | Ok(payload) =>
            let importEvent: activityEvent = {
              id: Browser.generateId(),
              entityId: "backup",
              eventType: BackupImported,
              occurredAt: Browser.nowMs(),
              metadata: `Imported ${Int.toString(Array.length(payload.projects))} projects, ${Int.toString(Array.length(payload.tasks))} tasks, ${Int.toString(Array.length(payload.plans))} plans, ${Int.toString(Array.length(payload.dependencies))} deps, ${Int.toString(Array.length(payload.workSessions))} sessions (schema v${Int.toString(payload.schemaVersion)})`,
            }
            let nextEvents = Array.concat(payload.activityEvents, [importEvent])
            switch await Storage.replaceFullWorkspace(
              storage,
              ~projects=payload.projects,
              ~tasks=payload.tasks,
              ~plans=payload.plans,
              ~dependencies=payload.dependencies,
              ~workSessions=payload.workSessions,
              ~events=nextEvents,
            ) {
            | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
            | Ok() =>
              if Array.length(payload.savedViews) > 0 {
                setSavedViews(_ => payload.savedViews)
                Storage.saveSavedViews(storage, payload.savedViews)->ignore
              }
              switch payload.theme {
              | Some(tKey) => selectTheme(Theme.fromString(tKey))
              | None => ()
              }
              switch payload.calendarSystem {
              | Some(cKey) => selectCalendarSystem(calendarSystemFromString(cKey))
              | None => ()
              }
              setSelectedProjectId(_ => None)
              setProjectFilterId(_ => None)
              await reloadFromDb(storage)
            }
          }
          setBusy(_ => false)
        }
      }
      importTask()->ignore
    }
    clearFileInput(evt)
  }

  let handleLoadSampleWorkspace = () => {
    let exec = async () => {
      switch storageRef {
      | None => setErrorMsg(_ => Some("Local database is not ready yet."))
      | Some(storage) =>
        setBusy(_ => true)
        setErrorMsg(_ => None)
        let seed = SampleWorkspace.build(~today=Browser.localToday(), ~now=Browser.nowMs())
        switch await Storage.replaceFullWorkspace(
          storage,
          ~projects=seed.projects,
          ~tasks=seed.tasks,
          ~plans=seed.plans,
          ~dependencies=seed.dependencies,
          ~workSessions=seed.workSessions,
          ~events=seed.activityEvents,
        ) {
        | Error(err) => setErrorMsg(_ => Some(Storage.storageErrorToString(err)))
        | Ok() =>
          setSelectedProjectId(_ => None)
          setProjectFilterId(_ => None)
          setConfirmSampleLoad(_ => false)
          setEditorMode(_ => Closed)
          await reloadFromDb(storage)
        }
        setBusy(_ => false)
      }
    }
    exec()->ignore
  }

  let counts = Queries.countTasks(appState)
  let derivationsMap = Queries.derivations(appState)
  let projectById = Queries.projectMap(appState)
  let orderedProjects = Queries.sortedProjects(appState)
  let orderedPlans = Queries.sortedPlans(appState)
  let availableTags = Queries.allTags(appState)
  let loggedMinsByTask = Queries.loggedMinutesMap(appState)

  let activeFilter: AppState.taskFilter = switch activeView {
  | TodayTab => TodayView
  | InboxTab =>
    switch inboxMode {
    | InboxOnly => InboxView
    | AllMode =>
      switch statusSubFilter {
      | Some(s) => StatusFilter(s)
      | None => AllTasks
      }
    }
  | ProjectsTab =>
    switch selectedProjectId {
    | Some(pid) => ProjectView(pid)
    | None => AllTasks
    }
  | CalendarTab | PlansTab | GraphTab | ReviewTab | ActivityTab | SettingsTab => AllTasks
  }

  let isAllMode = activeView == InboxTab && inboxMode == AllMode
  let effectiveProjectFilter = isAllMode ? projectFilterId : None
  let effectiveTagFilter = isAllMode ? tagFilter : None
  let effectiveDateFrom = isAllMode
    ? switch DateOnly.fromString(String.trim(dateFromStr)) {
      | Ok(d) => Some(d)
      | Error(_) => None
      }
    : None
  let effectiveDateTo = isAllMode
    ? switch DateOnly.fromString(String.trim(dateToStr)) {
      | Ok(d) => Some(d)
      | Error(_) => None
      }
    : None
  let visibleTasks = Queries.filterTasks(
    appState,
    ~filter=activeFilter,
    ~projectIdFilter=effectiveProjectFilter,
    ~tagFilter=effectiveTagFilter,
    ~dateFrom=effectiveDateFrom,
    ~dateTo=effectiveDateTo,
    ~search=searchQuery,
  )
  let recentEvents = Queries.filterEvents(
    appState,
    ~category=eventCategoryFilter,
    ~search=eventSearch,
    ~limit=100,
  )

  let (pageTitle, pageSubtitle) = switch activeView {
  | CalendarTab => (
      "Calendar",
      "Drag tasks onto dates to schedule them.",
    )
  | TodayTab => (
      "Today",
      `${Jalali.formatShortDate(appState.today, calendarSystem)} · Scheduled and overdue tasks.`,
    )
  | InboxTab =>
    switch inboxMode {
    | InboxOnly => (
        "Inbox",
        "Capture new items before scheduling.",
      )
    | AllMode => (
        "All Tasks",
        "Browse and filter across your workspace.",
      )
    }
  | ProjectsTab => (
      "Projects",
      "Group related tasks and plans.",
    )
  | PlansTab => (
      "Plans",
      "Build reusable DAG templates and lock baselines.",
    )
  | GraphTab => (
      "Task Graph",
      "Live dependencies, critical path, and cascade shifts.",
    )
  | ReviewTab => (
      "Review",
      "Weekly progress, logged sessions, and deviations.",
    )
  | ActivityTab => (
      "Activity & Backup",
      "Change history, reminders, and local JSON backups.",
    )
  | SettingsTab => (
      "Settings",
      "Synchronization, encryption, devices, conflict resolution, and backup & restore.",
    )
  }

  let openNewTask = () => {
    setErrorMsg(_ => None)
    setEditorMode(_ => Creating)
  }

  let renderTaskList = (~allowReorder: bool=false, ~emptyCopy: string="") =>
    switch loadState {
    | Loading =>
      <div className="list-surface" ariaBusy={true}>
        <div className="skeleton-row">
          <div className="skeleton-bar skeleton-title" />
          <div className="skeleton-bar skeleton-meta" />
        </div>
        <div className="skeleton-row">
          <div className="skeleton-bar skeleton-title" />
          <div className="skeleton-bar skeleton-meta" />
        </div>
        <div className="skeleton-row">
          <div className="skeleton-bar skeleton-title" />
          <div className="skeleton-bar skeleton-meta" />
        </div>
      </div>
    | Failed(msg) =>
      <div className="list-surface">
        <div className="empty-state">
          <h3 className="empty-title"> {React.string("Database unavailable")} </h3>
          <p className="empty-copy"> {React.string(msg)} </p>
        </div>
      </div>
    | Ready =>
      if Array.length(visibleTasks) == 0 {
        let isFiltered =
          String.length(String.trim(searchQuery)) > 0 ||
          Option.isSome(statusSubFilter) ||
          Option.isSome(effectiveProjectFilter) ||
          Option.isSome(effectiveTagFilter) ||
          Option.isSome(effectiveDateFrom) ||
          Option.isSome(effectiveDateTo)
        <div className="list-surface">
          <div className="empty-state">
            <h3 className="empty-title">
              {React.string(isFiltered ? "No matching tasks" : "No tasks yet")}
            </h3>
            <p className="empty-copy">
              {React.string(
                if String.length(emptyCopy) > 0 && !isFiltered {
                  emptyCopy
                } else if isFiltered {
                  "Adjust your search or filters to see more tasks."
                } else {
                  "Add a task above to persist it directly to your browser's IndexedDB."
                },
              )}
            </p>
            {if isFiltered {
              <button
                type_="button"
                className="btn btn-secondary"
                onClick={_ => {
                  setSearchQuery(_ => "")
                  setStatusSubFilter(_ => None)
                  setProjectFilterId(_ => None)
                  setTagFilter(_ => None)
                  setDateFromStr(_ => "")
                  setDateToStr(_ => "")
                }}
              >
                {React.string("Clear Filters")}
              </button>
            } else {
              <button type_="button" className="btn btn-primary" onClick={_ => openNewTask()}>
                {React.string("Create First Task")}
              </button>
            }}
          </div>
        </div>
      } else {
        <div className="list-surface">
          {visibleTasks
          ->Array.mapWithIndex((task, idx) => {
            let projectName =
              task.projectId
              ->Option.flatMap(pid => Map.get(projectById, pid))
              ->Option.map(p => p.name)
            let canReorderRow = allowReorder && !isTerminalStatus(task.status)
            let canMoveUp = canReorderRow && idx > 0
            let canMoveDown =
              canReorderRow &&
              idx < Array.length(visibleTasks) - 1 &&
              !isTerminalStatus((visibleTasks->Array.getUnsafe(idx + 1)).status)
            let setDataTransfer: (ReactEvent.Mouse.t, string) => unit = %raw(`function (e, id) {
              if (e.dataTransfer) {
                e.dataTransfer.setData('text/plain', id);
                e.dataTransfer.effectAllowed = 'move';
              }
            }`)
            let preventDrop: ReactEvent.Mouse.t => unit = %raw(`function (e) {
              e.preventDefault();
              if (e.dataTransfer) e.dataTransfer.dropEffect = 'move';
            }`)
            let getDraggedId: ReactEvent.Mouse.t => string = %raw(`function (e) {
              return e.dataTransfer ? e.dataTransfer.getData('text/plain') : '';
            }`)
            let loggedMins = Map.get(loggedMinsByTask, task.id)->Option.getOr(0)

            <TaskRow
              key={task.id}
              task={task}
              projectName={activeView == ProjectsTab ? None : projectName}
              derivation={Map.get(derivationsMap, task.id)}
              deviation={Queries.taskDeviation(appState, task)}
              loggedMinutes={loggedMins}
              calendarSystem={calendarSystem}
              busy={busy}
              draggable={canReorderRow}
              isDropTarget={canReorderRow && dropRowTaskId == Some(task.id) && dragRowTaskId != Some(task.id)}
              onDragStartTask={canReorderRow
                ? Some(e => {
                    setDataTransfer(e, task.id)
                    setDragRowTaskId(_ => Some(task.id))
                  })
                : None}
              onDragOverTask={canReorderRow
                ? Some(e => {
                    preventDrop(e)
                    if dropRowTaskId != Some(task.id) {
                      setDropRowTaskId(_ => Some(task.id))
                    }
                  })
                : None}
              onDropOnTask={canReorderRow
                ? Some(e => {
                    preventDrop(e)
                    let droppedId = getDraggedId(e)
                    let srcId = String.length(droppedId) > 0
                      ? droppedId
                      : dragRowTaskId->Option.getOr("")
                    setDragRowTaskId(_ => None)
                    setDropRowTaskId(_ => None)
                    if String.length(srcId) > 0 && srcId != task.id {
                      runMoveTaskToIndex(visibleTasks, srcId, idx)->ignore
                    }
                  })
                : None}
              onDragEndTask={canReorderRow
                ? Some(() => {
                    setDragRowTaskId(_ => None)
                    setDropRowTaskId(_ => None)
                  })
                : None}
              onMoveUp={canMoveUp
                ? Some(t => runReorderTasks(visibleTasks, t.id, -1)->ignore)
                : None}
              onMoveDown={canMoveDown
                ? Some(t => runReorderTasks(visibleTasks, t.id, 1)->ignore)
                : None}
              onStartFocus={Some(t => startFocusTimer(~task=t, ~mode=Stopwatch, ~targetMinutes=25))}
              onToggleDone={handleToggleDone}
              onChangeStatus={handleChangeStatus}
              onEdit={t => {
                setErrorMsg(_ => None)
                setEditorMode(_ => Editing(t))
              }}
              onDelete={t => runDeleteTask(t.id)->ignore}
            />
          })
          ->React.array}
        </div>
      }
    }

  let renderInboxModeSwitch = () =>
    <div className="filter-bar">
      <div className="segmented" role="tablist" ariaLabel="Inbox scope">
        <button
          type_="button"
          role="tab"
          ariaSelected={inboxMode == InboxOnly}
          className={inboxMode == InboxOnly ? "seg-btn is-active" : "seg-btn"}
          onClick={_ => {
            setInboxMode(_ => InboxOnly)
            setStatusSubFilter(_ => None)
          }}
        >
          {React.string(`Inbox (${Int.toString(counts.inbox)})`)}
        </button>
        <button
          type_="button"
          role="tab"
          ariaSelected={inboxMode == AllMode}
          className={inboxMode == AllMode ? "seg-btn is-active" : "seg-btn"}
          onClick={_ => setInboxMode(_ => AllMode)}
        >
          {React.string(`All Tasks (${Int.toString(counts.total)})`)}
        </button>
      </div>

      <span className="summary-meta tabular">
        {React.string(
          `${Int.toString(Array.length(visibleTasks))} shown · ${Int.toString(counts.active)} open · ${Int.toString(counts.doneCount)} done`,
        )}
      </span>
    </div>

  let renderStatusFilterBar = () => {
    let items: array<(string, option<taskStatus>)> = [
      ("All", None),
      ("Inbox", Some(Inbox)),
      ("Todo", Some(Todo)),
      ("In Progress", Some(InProgress)),
      ("Done", Some(Done)),
      ("Cancelled", Some(Cancelled)),
    ]

    let extraFilterCount =
      (Option.isSome(tagFilter) ? 1 : 0) +
      (String.length(String.trim(dateFromStr)) > 0 ? 1 : 0) +
      (String.length(String.trim(dateToStr)) > 0 ? 1 : 0)
    let filtersBtnLabel =
      extraFilterCount > 0
        ? `Filters & Views (${Int.toString(extraFilterCount)})`
        : "Filters & Views"

    <>
      <div className="filter-bar">
        <div className="segmented" role="tablist" ariaLabel="Filter tasks by status">
          {items
          ->Array.map(((label, optStatus)) => {
            let active = statusSubFilter == optStatus
            <button
              key={label}
              type_="button"
              role="tab"
              ariaSelected={active}
              className={active ? "seg-btn is-active" : "seg-btn"}
              onClick={_ => setStatusSubFilter(_ => optStatus)}
            >
              {React.string(label)}
            </button>
          })
          ->React.array}
        </div>

        <div className="filter-controls-right">
          <select
            className="project-filter-select"
            ariaLabel="Filter tasks by project"
            value={projectFilterId->Option.getOr("")}
            onChange={e => {
              let v: string = ReactEvent.Form.target(e)["value"]
              setProjectFilterId(_ => String.length(v) == 0 ? None : Some(v))
            }}
          >
            <option value=""> {React.string("All projects")} </option>
            <option value="__none__"> {React.string("No project")} </option>
            {orderedProjects
            ->Array.map(p =>
              <option key={p.id} value={p.id}>
                {React.string(p.archived ? `${p.name} (Archived)` : p.name)}
              </option>
            )
            ->React.array}
          </select>

          <button
            type_="button"
            className={showAdvancedFilters || extraFilterCount > 0
              ? "btn btn-secondary filter-toggle-btn is-active"
              : "btn btn-secondary filter-toggle-btn"}
            ariaExpanded={showAdvancedFilters}
            onClick={_ => setShowAdvancedFilters(prev => !prev)}
          >
            {React.string(filtersBtnLabel)}
          </button>
        </div>
      </div>

      {if showAdvancedFilters {
        <div className="filters-drawer">
          <div className="filters-drawer-row">
            <select
              className="project-filter-select"
              ariaLabel="Filter tasks by tag"
              value={tagFilter->Option.getOr("")}
              onChange={e => {
                let v: string = ReactEvent.Form.target(e)["value"]
                setTagFilter(_ => String.length(v) == 0 ? None : Some(v))
              }}
            >
              <option value=""> {React.string("All tags")} </option>
              {availableTags
              ->Array.map(tag => <option key={tag} value={tag}> {React.string(`#${tag}`)} </option>)
              ->React.array}
            </select>

            <input
              type_="date"
              className="quick-add-date"
              ariaLabel="Filter from date"
              title="Scheduled or due on/after"
              value={dateFromStr}
              onChange={e => {
                let v = ReactEvent.Form.target(e)["value"]
                setDateFromStr(_ => v)
              }}
            />
            <span className="summary-meta"> {React.string("to")} </span>
            <input
              type_="date"
              className="quick-add-date"
              ariaLabel="Filter to date"
              title="Scheduled or due on/before"
              value={dateToStr}
              onChange={e => {
                let v = ReactEvent.Form.target(e)["value"]
                setDateToStr(_ => v)
              }}
            />
          </div>

          <div className="popover-divider" />

          <div className="filters-drawer-row">
            <div className="saved-views-list">
              <span className="summary-meta"> {React.string("Saved views:")} </span>
              {if Array.length(savedViews) == 0 {
                <span className="summary-meta"> {React.string("None yet")} </span>
              } else {
                savedViews
                ->Array.map(v =>
                  <span key={v.id} className="saved-view-chip">
                    <button
                      type_="button"
                      className="saved-view-chip-btn"
                      onClick={_ => handleLoadSavedView(v)}
                    >
                      {React.string(v.name)}
                    </button>
                    <button
                      type_="button"
                      className="saved-view-chip-del"
                      ariaLabel={`Delete saved view ${v.name}`}
                      onClick={_ => handleDeleteSavedView(v.id)}
                    >
                      {React.string("×")}
                    </button>
                  </span>
                )
                ->React.array
              }}
            </div>

            <form className="saved-view-save-form" onSubmit={handleSaveCurrentView}>
              <input
                type_="text"
                className="saved-view-input"
                ariaLabel="New saved view name"
                placeholder="Save view as..."
                value={newViewName}
                onChange={e => {
                  let v = ReactEvent.Form.target(e)["value"]
                  setNewViewName(_ => v)
                }}
              />
              <button
                type_="submit"
                className="btn btn-secondary filter-toggle-btn"
                disabled={String.length(String.trim(newViewName)) == 0}
              >
                {React.string("Save")}
              </button>
            </form>
          </div>
        </div>
      } else {
        React.null
      }}
    </>
  }

  let renderQuickAdd = (~placeholder: string) =>
    <form className="quick-add-form" onSubmit={handleQuickAddSubmit}>
      <input
        type_="text"
        className="quick-add-input"
        ariaLabel="Quick add task title"
        placeholder={placeholder}
        value={quickTitle}
        disabled={loadState != Ready || busy}
        onChange={e => {
          let v = ReactEvent.Form.target(e)["value"]
          setQuickTitle(_ => v)
        }}
      />
      <input
        type_="date"
        className="quick-add-date"
        ariaLabel="Optional scheduled date"
        value={quickDate}
        disabled={loadState != Ready || busy}
        onChange={e => {
          let v = ReactEvent.Form.target(e)["value"]
          setQuickDate(_ => v)
        }}
      />
      <button
        type_="submit"
        className="btn btn-secondary"
        disabled={loadState != Ready || busy || String.length(String.trim(quickTitle)) == 0}
      >
        {React.string("Add")}
      </button>
    </form>

  let renderActivityView = () => {
    let catItems: array<(string, Queries.eventCategory)> = [
      ("All", Queries.AllEvents),
      ("Tasks", Queries.TaskEvents),
      ("Projects", Queries.ProjectEvents),
      ("Plans", Queries.PlanEvents),
      ("Deps", Queries.DependencyEvents),
      ("Sessions", Queries.SessionEvents),
      ("Backups", Queries.BackupEvents),
    ]
    let workspaceHasData =
      Array.length(appState.tasks) > 0 || Array.length(appState.plans) > 0

    <>
      <div className="backup-bar">
        <div>
          <h2 className="editor-title"> {React.string("Local JSON Backup")} </h2>
          <p className="page-subtitle">
            {React.string(
              `Database "yatl" (schema v${Int.toString(Migrations.currentVersion)}) · ${Int.toString(Array.length(appState.projects))} projects · ${Int.toString(counts.total)} tasks · ${Int.toString(counts.planCount)} plans · ${Int.toString(Array.length(appState.dependencies))} deps · ${Int.toString(Array.length(appState.workSessions))} sessions · ${Int.toString(Array.length(appState.activityEvents))} events`,
            )}
          </p>
        </div>

        <div className="backup-actions">
          {if notifPerm == "granted" {
            <button
              type_="button"
              className="btn btn-ghost"
              disabled={loadState != Ready}
              onClick={_ => notifyDueSummary()}
            >
              {React.string("Notify Due Today")}
            </button>
          } else {
            <button
              type_="button"
              className="btn btn-ghost"
              disabled={loadState != Ready}
              onClick={_ => handleEnableReminders()}
            >
              {React.string("Enable Reminders")}
            </button>
          }}

          {if confirmSampleLoad {
            <div className="confirm-inline">
              <span className="confirm-text"> {React.string("Replace local data?")} </span>
              <button
                type_="button"
                className="btn btn-danger-ghost"
                disabled={busy || loadState != Ready}
                onClick={_ => handleLoadSampleWorkspace()}
              >
                {React.string("Confirm")}
              </button>
              <button
                type_="button"
                className="btn btn-ghost"
                onClick={_ => setConfirmSampleLoad(_ => false)}
              >
                {React.string("Cancel")}
              </button>
            </div>
          } else {
            <button
              type_="button"
              className="btn btn-ghost"
              disabled={busy || loadState != Ready}
              onClick={_ =>
                if workspaceHasData {
                  setConfirmSampleLoad(_ => true)
                } else {
                  handleLoadSampleWorkspace()
                }
              }
            >
              {React.string("Load Sample Data")}
            </button>
          }}

          <button
            type_="button"
            className="btn btn-secondary"
            disabled={busy || loadState != Ready}
            onClick={_ => handleExportBackup()}
          >
            {React.string("Export JSON")}
          </button>

          <input
            ref={ReactDOM.Ref.domRef(fileInputRef)}
            type_="file"
            accept="application/json,.json"
            className="file-input-hidden"
            onChange={handleImportFile}
          />
          <button
            type_="button"
            className="btn btn-secondary"
            disabled={busy || loadState != Ready}
            onClick={_ => {
              switch Nullable.toOption(fileInputRef.current) {
              | Some(el) =>
                let click: Dom.element => unit = %raw(`function (node) { node.click(); }`)
                click(el)
              | None => ()
              }
            }}
          >
            {React.string("Import JSON")}
          </button>
        </div>
      </div>

      <div className="filter-bar">
        <div className="segmented" role="tablist" ariaLabel="Filter activity events">
          {catItems
          ->Array.map(((label, cat)) => {
            let active = eventCategoryFilter == cat
            <button
              key={label}
              type_="button"
              role="tab"
              ariaSelected={active}
              className={active ? "seg-btn is-active" : "seg-btn"}
              onClick={_ => setEventCategoryFilter(_ => cat)}
            >
              {React.string(label)}
            </button>
          })
          ->React.array}
        </div>

        <input
          type_="search"
          className="search-input"
          ariaLabel="Search activity log"
          placeholder="Filter event log..."
          value={eventSearch}
          onChange={e => {
            let v = ReactEvent.Form.target(e)["value"]
            setEventSearch(_ => v)
          }}
        />
      </div>

      {if Array.length(recentEvents) == 0 {
        <div className="list-surface">
          <div className="empty-state">
            <h3 className="empty-title">
              {React.string(
                eventCategoryFilter == Queries.AllEvents && String.length(String.trim(eventSearch)) == 0
                  ? "No activity recorded yet"
                  : "No matching events",
              )}
            </h3>
            <p className="empty-copy">
              {React.string(
                eventCategoryFilter == Queries.AllEvents && String.length(String.trim(eventSearch)) == 0
                  ? "Creating, updating, activating plans, logging work sessions, or deleting records writes atomic activity events."
                  : "Try clearing the category or search filter.",
              )}
            </p>
            {if (
              eventCategoryFilter != Queries.AllEvents || String.length(String.trim(eventSearch)) > 0
            ) {
              <button
                type_="button"
                className="btn btn-secondary"
                onClick={_ => {
                  setEventCategoryFilter(_ => Queries.AllEvents)
                  setEventSearch(_ => "")
                }}
              >
                {React.string("Clear Filters")}
              </button>
            } else {
              React.null
            }}
          </div>
        </div>
      } else {
        <div className="list-surface">
          {recentEvents
          ->Array.map(evt =>
            <div key={evt.id} className="event-row">
              <span className="event-time mono">
                {React.string(Jalali.formatTimestamp(evt.occurredAt, calendarSystem))}
              </span>
              <span className="event-type"> {React.string(activityEventTypeToString(evt.eventType))} </span>
              <span className="event-meta"> {React.string(evt.metadata)} </span>
            </div>
          )
          ->React.array}
        </div>
      }}
    </>
  }

  let selectedProject =
    selectedProjectId->Option.flatMap(pid => Map.get(projectById, pid))
  let workspaceClass =
    activeView == CalendarTab ||
    activeView == PlansTab ||
    activeView == GraphTab ||
    activeView == ReviewTab ||
    activeView == SettingsTab
      ? "workspace workspace-wide"
      : "workspace"
  let showSearch =
    activeView == TodayTab || activeView == InboxTab

  <div className="app-shell">
    <header className="topbar">
      <div className="topbar-inner">
          <a
            href="https://github.com/mmdbalkhi/yatl"
            target="_blank"
            rel="noopener noreferrer"
            ariaLabel="View source on GitHub"
            className="github-btn"
          >
            <svg viewBox="0 0 24 24" ariaHidden={true}>
              <path d="M12 0C5.37 0 0 5.37 0 12c0 5.31 3.435 9.795 8.205 11.385.6.105.825-.255.825-.57 0-.285-.015-1.23-.015-2.235-3.015.555-3.795-.735-4.035-1.41-.135-.345-.72-1.41-1.23-1.695-.42-.225-1.02-.78-.015-.795.945-.015 1.62.87 1.845 1.23 1.08 1.815 2.805 1.305 3.495.99.105-.78.42-1.305.765-1.605-2.67-.3-5.46-1.335-5.46-5.925 0-1.305.465-2.385 1.23-3.225-.12-.3-.54-1.53.12-3.18 0 0 1.005-.315 3.3 1.23.96-.27 1.98-.405 3-.405s2.04.135 3 .405c2.295-1.56 3.3-1.23 3.3-1.23.66 1.65.24 2.88.12 3.18.765.84 1.23 1.905 1.23 3.225 0 4.605-2.805 5.625-5.475 5.925.435.375.81 1.095.81 2.22 0 1.605-.015 2.895-.015 3.3 0 .315.225.69.825.57A12.02 12.02 0 0024 12c0-6.63-5.37-12-12-12z" />
            </svg>
          </a>
        <button type_="button" className="brand-mark" onClick={_ => setActiveView(_ => CalendarTab)}>
          {React.string("yatl")}
        </button>

        <nav className="topnav" ariaLabel="Primary navigation">
          <button
            type_="button"
            className={activeView == CalendarTab ? "nav-link is-active" : "nav-link"}
            onClick={_ => setActiveView(_ => CalendarTab)}
          >
            {React.string("Calendar")}
          </button>

          <button
            type_="button"
            className={activeView == TodayTab ? "nav-link is-active" : "nav-link"}
            onClick={_ => {
              setActiveView(_ => TodayTab)
              setStatusSubFilter(_ => None)
            }}
          >
            {React.string("Today")}
            <span className="nav-count"> {React.string(Int.toString(counts.today))} </span>
          </button>

          <button
            type_="button"
            className={activeView == InboxTab ? "nav-link is-active" : "nav-link"}
            onClick={_ => setActiveView(_ => InboxTab)}
          >
            {React.string("Inbox")}
            <span className="nav-count"> {React.string(Int.toString(counts.inbox))} </span>
          </button>

          <button
            type_="button"
            className={activeView == ProjectsTab ? "nav-link is-active" : "nav-link"}
            onClick={_ => setActiveView(_ => ProjectsTab)}
          >
            {React.string("Projects")}
          </button>

          <button
            type_="button"
            className={activeView == PlansTab ? "nav-link is-active" : "nav-link"}
            onClick={_ => setActiveView(_ => PlansTab)}
          >
            {React.string("Plans")}
          </button>

          <button
            type_="button"
            className={activeView == GraphTab ? "nav-link is-active" : "nav-link"}
            onClick={_ => setActiveView(_ => GraphTab)}
          >
            {React.string("Graph")}
          </button>

          <button
            type_="button"
            className={activeView == ReviewTab ? "nav-link is-active" : "nav-link"}
            onClick={_ => setActiveView(_ => ReviewTab)}
          >
            {React.string("Review")}
          </button>

          <button
            type_="button"
            className={activeView == ActivityTab ? "nav-link is-active" : "nav-link"}
            onClick={_ => setActiveView(_ => ActivityTab)}
          >
            {React.string("Activity")}
          </button>

          <button
            type_="button"
            className={activeView == SettingsTab ? "nav-link is-active" : "nav-link"}
            onClick={_ => setActiveView(_ => SettingsTab)}
          >
            {React.string("Settings")}
          </button>
        </nav>

        <div className="topbar-actions">
          {if Option.isNone(focusTimer) {
            <button
              type_="button"
              className={showTimerLauncher ? "btn btn-secondary" : "btn btn-ghost"}
              ariaExpanded={showTimerLauncher}
              disabled={loadState != Ready}
              onClick={_ => {
                setShowDisplayMenu(_ => false)
                setShowTimerLauncher(prev => !prev)
              }}
            >
              {React.string("Focus")}
            </button>
          } else {
            React.null
          }}

          <div className="topbar-menu-wrap">
            <button
              type_="button"
              className="btn btn-ghost topbar-display-btn"
              ariaLabel="Theme and tools"
              ariaExpanded={showDisplayMenu}
              onClick={_ => {
                setShowTimerLauncher(_ => false)
                setShowDisplayMenu(prev => !prev)
              }}
            >
              <span className="theme-dot-inline" ariaHidden={true} />
              {React.string(Theme.label(activeTheme))}
            </button>

            {if showDisplayMenu {
              <>
                <div
                  className="popover-backdrop"
                  ariaHidden={true}
                  onClick={_ => setShowDisplayMenu(_ => false)}
                />
                <div className="display-popover" role="dialog" ariaLabel="Theme and tools">
                  <div className="popover-header">
                    <h2 className="popover-title"> {React.string("Persian Landscapes")} </h2>
                    <span className="popover-sub"> {React.string("8 themes")} </span>
                  </div>

                  <div className="theme-grid">
                    {Theme.families
                    ->Array.map(((familyName, lightId, darkId)) => {
                      let lightKey = Theme.toString(lightId)
                      let darkKey = Theme.toString(darkId)
                      <div key={familyName} className="theme-family-row">
                        <span className="theme-family-label"> {React.string(familyName)} </span>
                        <button
                          type_="button"
                          className={activeTheme == lightId
                            ? "theme-option is-active"
                            : "theme-option"}
                          ariaPressed={activeTheme == lightId ? #"true" : #"false"}
                          onClick={_ => selectTheme(lightId)}
                        >
                          <span className="theme-swatch-pair" ariaHidden={true}>
                            <span className={`theme-swatch-dot theme-swatch-${lightKey}-bg`} />
                            <span className={`theme-swatch-dot theme-swatch-${lightKey}-ac`} />
                          </span>
                          <span> {React.string("Light")} </span>
                        </button>
                        <button
                          type_="button"
                          className={activeTheme == darkId
                            ? "theme-option is-active"
                            : "theme-option"}
                          ariaPressed={activeTheme == darkId ? #"true" : #"false"}
                          onClick={_ => selectTheme(darkId)}
                        >
                          <span className="theme-swatch-pair" ariaHidden={true}>
                            <span className={`theme-swatch-dot theme-swatch-${darkKey}-bg`} />
                            <span className={`theme-swatch-dot theme-swatch-${darkKey}-ac`} />
                          </span>
                          <span> {React.string("Dark")} </span>
                        </button>
                      </div>
                    })
                    ->React.array}
                  </div>

                  <div className="popover-divider" />

                  <div className="popover-cal-row">
                    <span className="theme-family-label"> {React.string("Calendar")} </span>
                    <div className="segmented" role="tablist" ariaLabel="Calendar system">
                      <button
                        type_="button"
                        role="tab"
                        ariaSelected={calendarSystem == Gregorian}
                        className={calendarSystem == Gregorian ? "seg-btn is-active" : "seg-btn"}
                        onClick={_ => selectCalendarSystem(Gregorian)}
                      >
                        {React.string("Gregorian")}
                      </button>
                      <button
                        type_="button"
                        role="tab"
                        ariaSelected={calendarSystem == Jalali}
                        className={calendarSystem == Jalali ? "seg-btn is-active" : "seg-btn"}
                        onClick={_ => selectCalendarSystem(Jalali)}
                      >
                        {React.string("Jalali")}
                      </button>
                    </div>
                  </div>

                  <div className="popover-divider" />

                  <div className="popover-actions">
                    <div className="task-actions">
                      <button
                        type_="button"
                        className="btn btn-ghost"
                        disabled={Array.length(undoStack) == 0 || busy}
                        onClick={_ => {
                          setShowDisplayMenu(_ => false)
                          runUndo()
                        }}
                      >
                        {React.string("Undo")}
                      </button>
                      <button
                        type_="button"
                        className="btn btn-ghost"
                        disabled={Array.length(redoStack) == 0 || busy}
                        onClick={_ => {
                          setShowDisplayMenu(_ => false)
                          runRedo()
                        }}
                      >
                        {React.string("Redo")}
                      </button>
                    </div>
                    <button
                      type_="button"
                      className="btn btn-ghost"
                      onClick={_ => {
                        setShowDisplayMenu(_ => false)
                        setShowShortcuts(_ => true)
                      }}
                    >
                      {React.string("Shortcuts (?)")}
                    </button>
                  </div>
                </div>
              </>
            } else {
              React.null
            }}
          </div>

          <button
            type_="button"
            className="btn btn-primary"
            disabled={loadState != Ready}
            onClick={_ => openNewTask()}
          >
            {React.string("New Task")}
          </button>
        </div>
      </div>
    </header>

    {switch focusTimer {
    | Some(timer) =>
      let focusTask = appState.tasks->Array.find(t => t.id == timer.taskId)
      let loggedMins = Map.get(loggedMinsByTask, timer.taskId)->Option.getOr(0)
      <FocusTimerBar
        timer={timer}
        task={focusTask}
        loggedMinutes={loggedMins}
        busy={busy}
        onToggleRunning={toggleFocusTimerRunning}
        onChangeMode={changeFocusTimerMode}
        onStopAndLog={stopAndLogFocusTimer}
        onDiscard={discardFocusTimer}
        onOpenTask={t => {
          setErrorMsg(_ => None)
          setEditorMode(_ => Editing(t))
        }}
      />
    | None =>
      if showTimerLauncher {
        let openTasks = appState.tasks->Array.filter(t => !isTerminalStatus(t.status))
        let defaultTaskOpt =
          openTasks->Array.find(t =>
            t.scheduledDate->Option.mapOr(false, d => DateOnly.equals(d, appState.today))
          )->Option.orElse(openTasks->Array.get(0))
        let selectedTaskOpt =
          String.length(quickFocusTaskId) > 0
            ? openTasks->Array.find(t => t.id == quickFocusTaskId)->Option.orElse(defaultTaskOpt)
            : defaultTaskOpt
        let selectValue = selectedTaskOpt->Option.mapOr("", t => t.id)
        <div className="quick-focus-bar" role="region" ariaLabel="Start focus timer">
          <div className="quick-focus-inner">
            {if Array.length(openTasks) == 0 {
              <span className="summary-meta">
                {React.string("Add a task first to start a focus timer.")}
              </span>
            } else {
              <>
                <select
                  className="quick-focus-select"
                  ariaLabel="Task for focus timer"
                  value={selectValue}
                  onChange={e => {
                    let v = ReactEvent.Form.target(e)["value"]
                    setQuickFocusTaskId(_ => v)
                  }}
                >
                  {openTasks
                  ->Array.map(t =>
                    <option key={t.id} value={t.id}> {React.string(t.title)} </option>
                  )
                  ->React.array}
                </select>
                <div className="task-actions">
                  <button
                    type_="button"
                    className="btn btn-secondary"
                    disabled={Option.isNone(selectedTaskOpt)}
                    onClick={_ =>
                      switch selectedTaskOpt {
                      | Some(t) => startFocusTimer(~task=t, ~mode=Stopwatch, ~targetMinutes=25)
                      | None => ()
                      }
                    }
                  >
                    {React.string("Stopwatch")}
                  </button>
                  <button
                    type_="button"
                    className="btn btn-primary"
                    disabled={Option.isNone(selectedTaskOpt)}
                    onClick={_ =>
                      switch selectedTaskOpt {
                      | Some(t) => startFocusTimer(~task=t, ~mode=Countdown, ~targetMinutes=25)
                      | None => ()
                      }
                    }
                  >
                    {React.string("25m Focus")}
                  </button>
                  <button
                    type_="button"
                    className="btn btn-secondary"
                    disabled={Option.isNone(selectedTaskOpt)}
                    onClick={_ =>
                      switch selectedTaskOpt {
                      | Some(t) => startFocusTimer(~task=t, ~mode=Countdown, ~targetMinutes=45)
                      | None => ()
                      }
                    }
                  >
                    {React.string("45m Focus")}
                  </button>
                  <button
                    type_="button"
                    className="btn btn-ghost"
                    onClick={_ => setShowTimerLauncher(_ => false)}
                  >
                    {React.string("Close")}
                  </button>
                </div>
              </>
            }}
          </div>
        </div>
      } else {
        React.null
      }
    }}

    <main className={workspaceClass}>
      <div className="page-header">
        <div>
          <h1 className="page-title"> {React.string(pageTitle)} </h1>
          <p className="page-subtitle"> {React.string(pageSubtitle)} </p>
        </div>

        {if showSearch {
          <input
            type_="search"
            className="search-input"
            ariaLabel="Search tasks"
            placeholder="Search tasks or tags"
            value={searchQuery}
            onChange={e => {
              let v = ReactEvent.Form.target(e)["value"]
              setSearchQuery(_ => v)
            }}
          />
        } else {
          React.null
        }}
      </div>

      {switch errorMsg {
      | None => React.null
      | Some(msg) =>
        <div className="banner banner-error" role="alert">
          <span> {React.string(msg)} </span>
          <button type_="button" className="btn btn-ghost" onClick={_ => setErrorMsg(_ => None)}>
            {React.string("Dismiss")}
          </button>
        </div>
      }}

      {switch editorMode {
      | Closed => React.null
      | Creating =>
        <TaskForm
          heading="New Task"
          submitLabel="Create Task"
          projects={orderedProjects}
          editingTask={None}
          deviation={None}
          loggedMinutes={0}
          onAddDependency={None}
          onRemoveDependency={None}
          onLogWorkSession={None}
          onDeleteWorkSession={None}
          onStartGlobalFocus={None}
          onCascadeShift={None}
          initialValues={TaskForm.emptyValues(
            ~defaultStatus=activeView == TodayTab || activeView == CalendarTab ? Todo : Inbox,
            ~defaultDate=activeView == TodayTab ? DateOnly.toString(appState.today) : "",
            ~defaultProjectId=switch activeView {
            | ProjectsTab => selectedProjectId->Option.getOr("")
            | InboxTab if inboxMode == AllMode =>
              switch projectFilterId {
              | Some("__none__") | None => ""
              | Some(pid) => pid
              }
            | _ => ""
            },
          )}
          busy={busy}
          onSubmit={handleFormSubmit}
          onCancel={() => setEditorMode(_ => Closed)}
        />
      | Editing(task) =>
        let loggedMins = Map.get(loggedMinsByTask, task.id)->Option.getOr(0)
        <TaskForm
          heading="Edit Task"
          submitLabel="Save Changes"
          projects={orderedProjects}
          editingTask={Some(task)}
          allTasks={appState.tasks}
          dependencies={appState.dependencies}
          workSessions={appState.workSessions}
          deviation={Queries.taskDeviation(appState, task)}
          loggedMinutes={loggedMins}
          onAddDependency={Some(runAddDependency)}
          onRemoveDependency={Some(runRemoveDependency)}
          onLogWorkSession={Some(runLogWorkSession)}
          onDeleteWorkSession={Some(runDeleteWorkSession)}
          onStartGlobalFocus={Some((~task, ~mode, ~targetMinutes) =>
            startFocusTimer(~task, ~mode, ~targetMinutes)
          )}
          onCascadeShift={Some(runCascadeShift)}
          initialValues={TaskForm.valuesFromTask(task)}
          busy={busy}
          onSubmit={handleFormSubmit}
          onCancel={() => setEditorMode(_ => Closed)}
        />
      }}

      {switch activeView {
      | CalendarTab =>
        switch loadState {
        | Loading =>
          <div className="list-surface" ariaBusy={true}>
            <div className="skeleton-row">
              <div className="skeleton-bar skeleton-title" />
              <div className="skeleton-bar skeleton-meta" />
            </div>
          </div>
        | Failed(msg) =>
          <div className="list-surface">
            <div className="empty-state">
              <h3 className="empty-title"> {React.string("Database unavailable")} </h3>
              <p className="empty-copy"> {React.string(msg)} </p>
            </div>
          </div>
        | Ready =>
          <>
            {if Array.length(appState.tasks) == 0 && Array.length(appState.plans) == 0 {
              <div className="backup-bar">
                <div>
                  <h2 className="editor-title"> {React.string("Start with a blank slate or sample data")} </h2>
                  <p className="page-subtitle">
                    {React.string("Create a task or click + on any date, or load an optional sample workspace to explore DAG plans, deviations, and work sessions.")}
                  </p>
                </div>
                <div className="backup-actions">
                  <button
                    type_="button"
                    className="btn btn-secondary"
                    disabled={busy}
                    onClick={_ => handleLoadSampleWorkspace()}
                  >
                    {React.string("Load Sample Data")}
                  </button>
                </div>
              </div>
            } else {
              React.null
            }}
            <CalendarView
              appState={appState}
              derivationsMap={derivationsMap}
              projectById={projectById}
              calendarSystem={calendarSystem}
              onSelectCalendarSystem={selectCalendarSystem}
              busy={busy}
              onScheduleTask={handleScheduleTask}
              onReorderDay={(dayTasks, taskId, dir) => runReorderTasks(dayTasks, taskId, dir)->ignore}
              onMoveInDay={(dayTasks, taskId, targetIdx) =>
                runMoveTaskToIndex(dayTasks, taskId, targetIdx)->ignore
              }
              onQuickAddOnDate={handleQuickAddOnDate}
              onToggleDone={handleToggleDone}
              onEditTask={t => {
                setErrorMsg(_ => None)
                setEditorMode(_ => Editing(t))
              }}
            />
          </>
        }
      | PlansTab =>
        switch loadState {
        | Loading =>
          <div className="list-surface" ariaBusy={true}>
            <div className="skeleton-row">
              <div className="skeleton-bar skeleton-title" />
              <div className="skeleton-bar skeleton-meta" />
            </div>
          </div>
        | Failed(msg) =>
          <div className="list-surface">
            <div className="empty-state">
              <h3 className="empty-title"> {React.string("Database unavailable")} </h3>
              <p className="empty-copy"> {React.string(msg)} </p>
            </div>
          </div>
        | Ready =>
          <PlanDesigner
            appState={appState}
            plans={orderedPlans}
            projects={orderedProjects}
            today={appState.today}
            busy={busy}
            onCreatePlan={runCreatePlan}
            onSaveDraftPlan={runSaveDraftPlan}
            onActivatePlan={runActivatePlan}
            onTransitionPlanStatus={runTransitionPlanStatus}
            onClonePlan={runClonePlan}
            onDeletePlan={runDeletePlan}
            onEditTask={t => {
              setErrorMsg(_ => None)
              setEditorMode(_ => Editing(t))
            }}
          />
        }
      | GraphTab =>
        switch loadState {
        | Loading =>
          <div className="list-surface" ariaBusy={true}>
            <div className="skeleton-row">
              <div className="skeleton-bar skeleton-title" />
              <div className="skeleton-bar skeleton-meta" />
            </div>
          </div>
        | Failed(msg) =>
          <div className="list-surface">
            <div className="empty-state">
              <h3 className="empty-title"> {React.string("Database unavailable")} </h3>
              <p className="empty-copy"> {React.string(msg)} </p>
            </div>
          </div>
        | Ready =>
          <TaskDagView
            appState={appState}
            derivationsMap={derivationsMap}
            busy={busy}
            onEditTask={t => {
              setErrorMsg(_ => None)
              setEditorMode(_ => Editing(t))
            }}
            onAddDependency={runAddDependency}
            onCascadeShift={runCascadeShift}
          />
        }
      | ReviewTab =>
        switch loadState {
        | Loading =>
          <div className="list-surface" ariaBusy={true}>
            <div className="skeleton-row">
              <div className="skeleton-bar skeleton-title" />
              <div className="skeleton-bar skeleton-meta" />
            </div>
          </div>
        | Failed(msg) =>
          <div className="list-surface">
            <div className="empty-state">
              <h3 className="empty-title"> {React.string("Database unavailable")} </h3>
              <p className="empty-copy"> {React.string(msg)} </p>
            </div>
          </div>
        | Ready =>
          <ReviewView
            appState={appState}
            calendarSystem={calendarSystem}
            busy={busy}
            onEditTask={t => {
              setErrorMsg(_ => None)
              setEditorMode(_ => Editing(t))
            }}
            onLogWorkSession={runLogWorkSession}
            onDeleteWorkSession={runDeleteWorkSession}
          />
        }
      | ActivityTab => renderActivityView()
      | SettingsTab =>
        switch loadState {
        | Loading =>
          <div className="list-surface" ariaBusy={true}>
            <div className="skeleton-row">
              <div className="skeleton-bar skeleton-title" />
              <div className="skeleton-bar skeleton-meta" />
            </div>
          </div>
        | Failed(msg) =>
          <div className="list-surface">
            <div className="empty-state">
              <h3 className="empty-title"> {React.string("Database unavailable")} </h3>
              <p className="empty-copy"> {React.string(msg)} </p>
            </div>
          </div>
        | Ready =>
          switch storageRef {
          | None =>
            <div className="list-surface">
              <div className="empty-state">
                <h3 className="empty-title"> {React.string("Settings unavailable")} </h3>
                <p className="empty-copy"> {React.string("Local database is not ready yet.")} </p>
              </div>
            </div>
          | Some(storage) =>
            <React.Suspense
              fallback={
                <div className="list-surface" ariaBusy={true}>
                  <div className="skeleton-row">
                    <div className="skeleton-bar skeleton-title" />
                    <div className="skeleton-bar skeleton-meta" />
                  </div>
                </div>
              }
            >
              <LazySettingsView
                storage={storage}
                sessionEncryption={sessionEncryption}
                autoSyncEnabled={autoSyncEnabled}
                periodicSnapshotsEnabled={periodicSnapshotsEnabled}
                calendarSystem={calendarSystem}
                busy={busy}
                onEncryptionChange={next => setSessionEncryption(_ => next)}
                onAutoSyncChange={enabled => setAutoSyncEnabled(_ => enabled)}
                onPeriodicSnapshotsChange={enabled => setPeriodicSnapshotsEnabled(_ => enabled)}
                onWorkspaceChanged={() => reloadFromDb(storage)->ignore}
              />
            </React.Suspense>
          }
        }
      | ProjectsTab =>
        <>
          <ProjectPanel
            projects={orderedProjects}
            appState={appState}
            selectedProjectId={selectedProjectId}
            busy={busy}
            onSelectProject={nextId => {
              setSelectedProjectId(_ => nextId)
              setSearchQuery(_ => "")
            }}
            onCreateProject={runCreateProject}
            onUpdateProject={runUpdateProject}
            onDeleteProject={runDeleteProject}
          />

          {switch selectedProject {
          | None => React.null
          | Some(project) =>
            <>
              <div className="section-heading-row">
                <h2 className="section-heading">
                  {React.string(`Tasks in ${project.name}`)}
                </h2>
                <span className="summary-meta tabular">
                  {React.string(`${Int.toString(Array.length(visibleTasks))} linked`)}
                </span>
              </div>
              {renderQuickAdd(~placeholder=`Add a task to ${project.name} and press Enter`)}
              {renderTaskList(~emptyCopy=`No tasks assigned to "${project.name}" yet.`)}
            </>
          }}
        </>
      | TodayTab =>
        <>
          {renderQuickAdd(~placeholder=`Quick add for today (${DateOnly.toString(appState.today)}) and press Enter`)}
          {renderTaskList(~allowReorder=true, ~emptyCopy="Nothing scheduled for today.")}
        </>
      | InboxTab =>
        <>
          {renderInboxModeSwitch()}
          {renderQuickAdd(
            ~placeholder=inboxMode == InboxOnly
              ? "Capture to Inbox and press Enter"
              : "Quick add a task and press Enter",
          )}
          {inboxMode == AllMode ? renderStatusFilterBar() : React.null}
          {renderTaskList(
            ~emptyCopy=inboxMode == InboxOnly ? "Inbox is clear." : "No tasks yet.",
          )}
        </>
      }}
    </main>

    {switch noticeToast {
    | None => React.null
    | Some((msg, canUndo)) =>
      <div className="undo-toast" role="status">
        <span> {React.string(msg)} </span>
        <div className="task-actions">
          {if canUndo && Array.length(undoStack) > 0 {
            <button type_="button" className="btn btn-ghost" onClick={_ => runUndo()}>
              {React.string("Undo")}
            </button>
          } else {
            React.null
          }}
          <button
            type_="button"
            className="btn btn-ghost"
            ariaLabel="Dismiss notice"
            onClick={_ => setNoticeToast(_ => None)}
          >
            {React.string("×")}
          </button>
        </div>
      </div>
    }}

    {if showShortcuts {
      <div
        className="shortcuts-backdrop"
        role="dialog"
        ariaModal={true}
        ariaLabel="Keyboard shortcuts"
        onClick={_ => setShowShortcuts(_ => false)}
      >
        <div
          className="shortcuts-modal"
          onClick={e => ReactEvent.Mouse.stopPropagation(e)}
        >
          <div className="editor-header">
            <h2 className="editor-title"> {React.string("Keyboard Shortcuts")} </h2>
            <button
              type_="button"
              className="btn btn-ghost"
              onClick={_ => setShowShortcuts(_ => false)}
            >
              {React.string("Close")}
            </button>
          </div>
          <div className="shortcuts-list">
            <div className="shortcuts-row">
              <span className="summary-meta"> {React.string("New task")} </span>
              <kbd className="kbd-key"> {React.string("n")} </kbd>
            </div>
            <div className="shortcuts-row">
              <span className="summary-meta"> {React.string("Focus search input")} </span>
              <kbd className="kbd-key"> {React.string("/")} </kbd>
            </div>
            <div className="shortcuts-row">
              <span className="summary-meta"> {React.string("Switch views (Calendar to Settings)")} </span>
              <kbd className="kbd-key"> {React.string("1 – 9")} </kbd>
            </div>
            <div className="shortcuts-row">
              <span className="summary-meta"> {React.string("Toggle Gregorian / Jalali calendar")} </span>
              <kbd className="kbd-key"> {React.string("j")} </kbd>
            </div>
            <div className="shortcuts-row">
              <span className="summary-meta"> {React.string("Open Focus timer launcher")} </span>
              <kbd className="kbd-key"> {React.string("f")} </kbd>
            </div>
            <div className="shortcuts-row">
              <span className="summary-meta"> {React.string("Pause / resume active timer")} </span>
              <kbd className="kbd-key"> {React.string("p")} </kbd>
            </div>
            <div className="shortcuts-row">
              <span className="summary-meta"> {React.string("Undo last action")} </span>
              <kbd className="kbd-key"> {React.string("Ctrl+Z")} </kbd>
            </div>
            <div className="shortcuts-row">
              <span className="summary-meta"> {React.string("Redo last undone action")} </span>
              <kbd className="kbd-key"> {React.string("Ctrl+Shift+Z")} </kbd>
            </div>
            <div className="shortcuts-row">
              <span className="summary-meta"> {React.string("Toggle this help modal")} </span>
              <kbd className="kbd-key"> {React.string("?")} </kbd>
            </div>
            <div className="shortcuts-row">
              <span className="summary-meta"> {React.string("Close modal or task editor")} </span>
              <kbd className="kbd-key"> {React.string("Esc")} </kbd>
            </div>
          </div>
        </div>
      </div>
    } else {
      React.null
    }}
  </div>
}
