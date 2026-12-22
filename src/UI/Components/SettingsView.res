// Phase 6 — Synchronization Settings, conflict resolution & encrypted backup UI.
//
// Synchronization and Backup & Restore are deliberately separate sections:
// sync exchanges encrypted journal operations with a provider, while backups
// export/restore the full materialized workspace and vault metadata.

open SyncTypes

let readFileText: 'file => promise<string> = %raw(`function (file) {
  return file.text();
}`)

let clearFileInput: ReactEvent.Form.t => unit = %raw(`function (evt) {
  if (evt && evt.target) evt.target.value = '';
}`)

let clickElement: Dom.element => unit = %raw(`function (node) { node.click(); }`)

let storageErrorToString = (err: Storage.storageError): string =>
  Storage.storageErrorToString(err)

let kindFromString = (raw: string): SyncProvider.providerKind =>
  switch raw {
  | "localhost" => SyncProvider.LocalhostKind
  | "remote_http" => SyncProvider.RemoteHttpKind
  | _ => SyncProvider.WebDAVKind
  }

let providerKindLabel = (kind: SyncProvider.providerKind): string =>
  SyncSettings.providerKindLabel(kind)

@react.component
let make = (
  ~storage: Storage.t,
  ~sessionEncryption: option<SyncProvider.encryptionConfig>,
  ~autoSyncEnabled: bool,
  ~periodicSnapshotsEnabled: bool,
  ~calendarSystem: Types.calendarSystem,
  ~busy: bool,
  ~onEncryptionChange: option<SyncProvider.encryptionConfig> => unit,
  ~onAutoSyncChange: bool => unit,
  ~onPeriodicSnapshotsChange: bool => unit,
  ~onWorkspaceChanged: unit => unit,
) => {
  let (providers, setProviders) = React.useState(() => ([] : array<SyncSettings.providerConfig>))
  let (primaryId, setPrimaryId) = React.useState(() => (None : option<string>))
  let (devices, setDevices) = React.useState(() => ([] : array<device>))
  let (localDevice, setLocalDevice) = React.useState(() => (None : option<device>))
  let (status, setStatus) = React.useState(() => (None : option<SyncSettings.syncStatusSnapshot>))
  let (conflicts, setConflicts) = React.useState(() => ([] : array<ConflictResolver.conflictView>))
  let (snapshots, setSnapshots) = React.useState(() => ([] : array<snapshot>))
  let (vault, setVault) = React.useState(() => (None : option<SyncSettings.vaultMetadata>))
  let (selectedConflictId, setSelectedConflictId) = React.useState(() => (None : option<string>))
  let (newValueText, setNewValueText) = React.useState(() => "")
  let (loading, setLoading) = React.useState(() => true)
  let (busyLocal, setBusyLocal) = React.useState(() => false)
  let (feedback, setFeedback) = React.useState(() => (None : option<(string, bool)>))

  // Provider form state.
  let (showProviderForm, setShowProviderForm) = React.useState(() => false)
  let (editingProviderId, setEditingProviderId) = React.useState(() => (None : option<string>))
  let (formKind, setFormKind) = React.useState(() => (SyncProvider.WebDAVKind : SyncProvider.providerKind))
  let (formName, setFormName) = React.useState(() => "")
  let (formUrl, setFormUrl) = React.useState(() => "https://")
  let (formUser, setFormUser) = React.useState(() => "")
  let (formPass, setFormPass) = React.useState(() => "")
  let (formRoot, setFormRoot) = React.useState(() => "/takt")
  let (formEnabled, setFormEnabled) = React.useState(() => true)
  let (formEncrypted, setFormEncrypted) = React.useState(() => true)

  // Vault controls.
  let (setupPassphrase, setSetupPassphrase) = React.useState(() => "")
  let (unlockPassphrase, setUnlockPassphrase) = React.useState(() => "")
  let (oldPassphrase, setOldPassphrase) = React.useState(() => "")
  let (newPassphrase, setNewPassphrase) = React.useState(() => "")
  let (recoveryOutput, setRecoveryOutput) = React.useState(() => (None : option<string>))
  let (recoveryImportText, setRecoveryImportText) = React.useState(() => "")
  let (recoveryNewPassphrase, setRecoveryNewPassphrase) = React.useState(() => "")

  // Device rename.
  let (deviceNameInput, setDeviceNameInput) = React.useState(() => "")

  // Encrypted backup restore.
  let (backupBundleText, setBackupBundleText) = React.useState(() => "")
  let (backupPassphrase, setBackupPassphrase) = React.useState(() => "")

  let backupFileRef = React.useRef(Nullable.null)
  let recoveryFileRef = React.useRef(Nullable.null)

  let setMessage = (msg: string, isError: bool) => setFeedback(_ => Some((msg, isError)))
  let clearMessage = () => setFeedback(_ => None)

  let refreshStatus = async () => {
    switch await SyncSettings.statusSnapshot(storage) {
    | Ok(st) => setStatus(_ => Some(st))
    | Error(e) => setMessage(storageErrorToString(e), true)
    }
  }

  let refreshConflicts = async () => {
    switch await ConflictResolver.listOpenConflictViews(storage) {
    | Ok(cs) =>
      setConflicts(_ => cs)
      setSelectedConflictId(prev =>
        switch prev {
        | Some(id) if cs->Array.some(c => c.id == id) => Some(id)
        | _ => cs->Array.get(0)->Option.map(c => c.id)
        }
      )
    | Error(e) => setMessage(e, true)
    }
  }

  let refreshSnapshots = async () => {
    switch await SyncBackup.listLocalSnapshots(storage) {
    | Ok(snaps) => setSnapshots(_ => snaps)
    | Error(e) => setMessage(e, true)
    }
  }

  let refreshVault = async () => {
    switch await SyncSettings.loadVault(storage) {
    | Ok(v) => setVault(_ => v)
    | Error(e) => setMessage(storageErrorToString(e), true)
    }
  }

  let refreshDevices = async () => {
    switch await SyncSettings.listDevices(storage) {
    | Ok(list) => setDevices(_ => list)
    | Error(e) => setMessage(storageErrorToString(e), true)
    }
    switch await SyncSettings.loadLocalDevice(storage) {
    | Ok(Some(dev)) =>
      setLocalDevice(_ => Some(dev))
      setDeviceNameInput(prev => String.length(String.trim(prev)) == 0 ? dev.displayName : prev)
    | Ok(None) => setLocalDevice(_ => None)
    | Error(e) => setMessage(storageErrorToString(e), true)
    }
  }

  let refreshAll = async () => {
    switch await SyncSettings.loadProviders(storage) {
    | Ok(list) => setProviders(_ => list)
    | Error(e) => setMessage(storageErrorToString(e), true)
    }
    switch await SyncSettings.loadPrimaryProviderId(storage) {
    | Ok(id) => setPrimaryId(_ => id)
    | Error(e) => setMessage(storageErrorToString(e), true)
    }
    await refreshDevices()
    await refreshVault()
    await refreshStatus()
    await refreshConflicts()
    await refreshSnapshots()
    setLoading(_ => false)
  }

  let refreshLive = async () => {
    await refreshStatus()
    await refreshConflicts()
    await refreshSnapshots()
  }

  React.useEffect0(() => {
    refreshAll()->ignore
    let setup: (unit => unit) => int = %raw(`function (cb) {
      return window.setInterval(cb, 5000);
    }`)
    let clear: int => unit = %raw(`function (id) {
      window.clearInterval(id);
    }`)
    let id = setup(() => refreshLive()->ignore)
    Some(() => clear(id))
  })

  // --- Provider actions ---

  let openNewProvider = () => {
    clearMessage()
    setEditingProviderId(_ => None)
    setFormKind(_ => SyncProvider.WebDAVKind)
    setFormName(_ => "")
    setFormUrl(_ => "https://")
    setFormUser(_ => "")
    setFormPass(_ => "")
    setFormRoot(_ => "/takt")
    setFormEnabled(_ => true)
    setFormEncrypted(_ => true)
    setShowProviderForm(_ => true)
  }

  let openEditProvider = (p: SyncSettings.providerConfig) => {
    clearMessage()
    setEditingProviderId(_ => Some(p.id))
    setFormKind(_ => p.kind)
    setFormName(_ => p.name)
    setFormUrl(_ => p.baseUrl)
    setFormUser(_ => p.username)
    setFormPass(_ => p.password)
    setFormRoot(_ => p.rootPath)
    setFormEnabled(_ => p.enabled)
    setFormEncrypted(_ => p.encrypted)
    setShowProviderForm(_ => true)
  }

  let saveProvider = () => {
    let trimmedName = String.trim(formName)
    if String.length(trimmedName) == 0 {
      setMessage("Provider name is required.", true)
    } else {
      let exec = async () => {
        setBusyLocal(_ => true)
        let available = SyncSettings.providerKindAvailable(formKind)
        let enabled = available ? formEnabled : false
        let encrypted = formKind == SyncProvider.WebDAVKind ? formEncrypted : false
        let result = switch editingProviderId {
        | Some(id) =>
          switch providers->Array.find(p => p.id == id) {
          | Some(existing) =>
            let updated: SyncSettings.providerConfig = {
              ...existing,
              name: trimmedName,
              baseUrl: String.trim(formUrl),
              username: String.trim(formUser),
              password: formPass,
              rootPath: String.trim(formRoot),
              enabled,
              encrypted,
            }
            (await SyncSettings.updateProvider(storage, updated))->Result.map(_ => "Provider updated.")
          | None => Error(Storage.DecodeFailed("Provider to edit was not found."))
          }
        | None =>
          let created: SyncSettings.providerConfig = SyncSettings.defaultProviderConfig(
            ~id=`provider-${Browser.generateId()}`,
            ~name=trimmedName,
            ~kind=formKind,
            ~baseUrl=String.trim(formUrl),
            ~username=String.trim(formUser),
            ~password=formPass,
            ~rootPath=String.trim(formRoot),
            ~enabled,
            ~encrypted,
          )
          (await SyncSettings.addProvider(storage, created))->Result.map(_ => "Provider added.")
        }
        switch result {
        | Ok(msg) =>
          setShowProviderForm(_ => false)
          setMessage(msg, false)
          await refreshAll()
        | Error(e) => setMessage(storageErrorToString(e), true)
        }
        setBusyLocal(_ => false)
      }
      exec()->ignore
    }
  }

  let toggleProviderEnabled = (p: SyncSettings.providerConfig) => {
    let exec = async () => {
      setBusyLocal(_ => true)
      switch await SyncSettings.setProviderEnabled(storage, ~providerId=p.id, ~enabled=!p.enabled) {
      | Ok() =>
        setMessage(`Provider "${p.name}" ${p.enabled ? "disabled" : "enabled"}.`, false)
        await refreshAll()
      | Error(e) => setMessage(storageErrorToString(e), true)
      }
      setBusyLocal(_ => false)
    }
    exec()->ignore
  }

  let makePrimary = (p: SyncSettings.providerConfig) => {
    let exec = async () => {
      setBusyLocal(_ => true)
      switch await SyncSettings.setPrimaryProvider(storage, ~providerId=p.id) {
      | Ok() =>
        setMessage(`"${p.name}" is now the primary sync provider.`, false)
        await refreshAll()
      | Error(e) => setMessage(storageErrorToString(e), true)
      }
      setBusyLocal(_ => false)
    }
    exec()->ignore
  }

  let removeProvider = (p: SyncSettings.providerConfig) => {
    let exec = async () => {
      setBusyLocal(_ => true)
      switch await SyncSettings.removeProvider(storage, ~providerId=p.id) {
      | Ok() =>
        setMessage(`Provider "${p.name}" removed.`, false)
        await refreshAll()
      | Error(e) => setMessage(storageErrorToString(e), true)
      }
      setBusyLocal(_ => false)
    }
    exec()->ignore
  }

  let testConnection = (p: SyncSettings.providerConfig) => {
    let exec = async () => {
      setBusyLocal(_ => true)
      switch await SyncSettings.testProviderConnection(
        storage,
        ~providerId=p.id,
        ~encryption=sessionEncryption,
      ) {
      | Ok(msg) => setMessage(`${p.name}: ${msg}`, false)
      | Error(e) => setMessage(`${p.name}: ${SyncSettings.humanizeError(e)}`, true)
      }
      setBusyLocal(_ => false)
    }
    exec()->ignore
  }

  let runSyncNow = () => {
    switch localDevice {
    | None => setMessage("Local device is not ready yet.", true)
    | Some(dev) =>
      let exec = async () => {
        setBusyLocal(_ => true)
        switch await SyncSettings.syncNow(
          storage,
          ~deviceId=dev.id,
          ~now=Browser.nowMs(),
          ~encryption=sessionEncryption,
        ) {
        | Ok(r) =>
          setMessage(
            `Sync complete: pushed ${Int.toString(r.pushedOperations)} op(s) in ${Int.toString(r.pushedBatches)} batch(es), pulled ${Int.toString(r.pulledBatches)} batch(es). ${Int.toString(r.openConflicts)} open conflict(s), ${Int.toString(r.pendingOperations)} pending.`,
            false,
          )
          onWorkspaceChanged()
          await refreshAll()
        | Error(e) =>
          setMessage(SyncSettings.humanizeError(e), true)
          await refreshStatus()
        }
        setBusyLocal(_ => false)
      }
      exec()->ignore
    }
  }

  let toggleAutoSync = (enabled: bool) => {
    let exec = async () => {
      switch await SyncSettings.saveAutoSyncEnabled(storage, enabled) {
      | Ok() =>
        onAutoSyncChange(enabled)
        setMessage(
          enabled
            ? "Auto Sync enabled. It runs periodically while the vault is unlocked."
            : "Auto Sync disabled.",
          false,
        )
      | Error(e) => setMessage(storageErrorToString(e), true)
      }
    }
    exec()->ignore
  }

  // --- Vault actions ---

  let setupPassphraseAction = () => {
    let exec = async () => {
      setBusyLocal(_ => true)
      switch await SyncSettings.setupVault(
        storage,
        ~passphrase=setupPassphrase,
        ~keyId=`vault-${Browser.generateId()}`,
      ) {
      | Error(e) => setMessage(SyncSettings.humanizeError(e), true)
      | Ok(_) =>
        switch await SyncSettings.unlockVault(storage, ~passphrase=setupPassphrase) {
        | Error(e) => setMessage(SyncSettings.humanizeError(e), true)
        | Ok(enc) =>
          onEncryptionChange(Some(enc))
          setSetupPassphrase(_ => "")
          setMessage("Encryption vault created and unlocked for this session.", false)
          await refreshAll()
        }
      }
      setBusyLocal(_ => false)
    }
    exec()->ignore
  }

  let unlockVaultAction = () => {
    let exec = async () => {
      setBusyLocal(_ => true)
      switch await SyncSettings.unlockVault(storage, ~passphrase=unlockPassphrase) {
      | Error(e) => setMessage(SyncSettings.humanizeError(e), true)
      | Ok(enc) =>
        onEncryptionChange(Some(enc))
        setUnlockPassphrase(_ => "")
        setMessage("Vault unlocked for this session.", false)
      }
      setBusyLocal(_ => false)
    }
    exec()->ignore
  }

  let changePassphraseAction = () => {
    let exec = async () => {
      setBusyLocal(_ => true)
      switch await SyncSettings.changePassphrase(
        storage,
        ~oldPassphrase,
        ~newPassphrase,
        ~newWrapKeyId=`wrap-${Browser.generateId()}`,
      ) {
      | Error(e) => setMessage(SyncSettings.humanizeError(e), true)
      | Ok(_) =>
        setOldPassphrase(_ => "")
        setNewPassphrase(_ => "")
        setMessage("Passphrase changed. Only the key wrapper was re-encrypted; existing data is untouched.", false)
        await refreshVault()
      }
      setBusyLocal(_ => false)
    }
    exec()->ignore
  }

  let generateRecoveryAction = () => {
    switch sessionEncryption {
    | None => setMessage("Unlock the vault before generating a recovery key.", true)
    | Some(enc) =>
      let exec = async () => {
        setBusyLocal(_ => true)
        switch await SyncSettings.generateRecoveryKey(
          storage,
          ~encryption=enc,
          ~recoveryKeyId=`recovery-${Browser.generateId()}`,
          ~now=Browser.nowMs(),
        ) {
        | Error(e) => setMessage(SyncSettings.humanizeError(e), true)
        | Ok(rk) =>
          let bundle = SyncSettings.exportRecoveryKeyBundle(rk, ~dekKeyId=enc.keyId)
          setRecoveryOutput(_ => Some(bundle))
          setMessage("Recovery key generated. Export and store it somewhere safe.", false)
          await refreshVault()
        }
        setBusyLocal(_ => false)
      }
      exec()->ignore
    }
  }

  let handleRecoveryFile = (evt: ReactEvent.Form.t) => {
    let files = ReactEvent.Form.target(evt)["files"]
    if Array.length(files) > 0 {
      let file = files->Array.getUnsafe(0)
      let readTask = async () => {
        let text = await readFileText(file)
        setRecoveryImportText(_ => text)
        setMessage("Recovery key file loaded.", false)
      }
      readTask()->ignore
    }
    clearFileInput(evt)
  }

  let recoverFromBundleAction = () => {
    let exec = async () => {
      setBusyLocal(_ => true)
      switch await SyncSettings.recoverVaultFromBundle(
        storage,
        ~rawBundle=recoveryImportText,
        ~newPassphrase=recoveryNewPassphrase,
        ~newWrapKeyId=`wrap-${Browser.generateId()}`,
      ) {
      | Error(e) => setMessage(SyncSettings.humanizeError(e), true)
      | Ok((_, enc)) =>
        onEncryptionChange(Some(enc))
        setRecoveryImportText(_ => "")
        setRecoveryNewPassphrase(_ => "")
        setMessage("Vault recovered from recovery key and unlocked for this session.", false)
        await refreshAll()
      }
      setBusyLocal(_ => false)
    }
    exec()->ignore
  }

  // --- Device actions ---

  let renameDeviceAction = () => {
    switch localDevice {
    | None => setMessage("Local device is not ready yet.", true)
    | Some(dev) =>
      let trimmed = String.trim(deviceNameInput)
      if String.length(trimmed) == 0 {
        setMessage("Device name cannot be empty.", true)
      } else {
        let exec = async () => {
          setBusyLocal(_ => true)
          switch await SyncSettings.renameLocalDevice(
            storage,
            ~deviceId=dev.id,
            ~displayName=trimmed,
            ~now=Browser.nowMs(),
          ) {
          | Ok(updated) =>
            setDeviceNameInput(_ => updated.displayName)
            setMessage(`Renamed device to "${updated.displayName}". Device ID is unchanged.`, false)
            await refreshDevices()
          | Error(e) => setMessage(storageErrorToString(e), true)
          }
          setBusyLocal(_ => false)
        }
        exec()->ignore
      }
    }
  }

  // --- Conflict actions ---

  let resolveSelected = (choice: ConflictResolver.resolutionChoice) => {
    switch (selectedConflictId, localDevice) {
    | (None, _) => setMessage("Select a conflict first.", true)
    | (_, None) => setMessage("Local device is not ready yet.", true)
    | (Some(conflictId), Some(dev)) =>
      let exec = async () => {
        setBusyLocal(_ => true)
        switch await ConflictResolver.resolve(
          storage,
          ~deviceId=dev.id,
          ~conflictId,
          ~choice,
          ~now=Browser.nowMs(),
        ) {
        | Ok(res) =>
          setNewValueText(_ => "")
          setMessage(
            `Conflict resolved and journaled. ${Int.toString(res.remainingOpenConflicts)} open conflict(s) remaining.`,
            false,
          )
          onWorkspaceChanged()
          await refreshAll()
        | Error(e) => setMessage(SyncSettings.humanizeError(e), true)
        }
        setBusyLocal(_ => false)
      }
      exec()->ignore
    }
  }

  // --- Backup actions ---

  let exportEncryptedBackupAction = () => {
    switch sessionEncryption {
    | None => setMessage("Unlock the vault before exporting an encrypted backup.", true)
    | Some(enc) =>
      let exec = async () => {
        setBusyLocal(_ => true)
        switch await SyncBackup.exportEncryptedBackup(storage, ~encryption=enc, ~now=Browser.nowMs()) {
        | Error(e) => setMessage(SyncSettings.humanizeError(e), true)
        | Ok(raw) =>
          let stamp = DateOnly.toString(Browser.localToday())
          Browser.downloadJson(`yatl-encrypted-backup-${stamp}.json`, raw)
          setMessage("Encrypted backup exported. Keep the file and passphrase safe.", false)
        }
        setBusyLocal(_ => false)
      }
      exec()->ignore
    }
  }

  let handleBackupFile = (evt: ReactEvent.Form.t) => {
    let files = ReactEvent.Form.target(evt)["files"]
    if Array.length(files) > 0 {
      let file = files->Array.getUnsafe(0)
      let readTask = async () => {
        let text = await readFileText(file)
        setBackupBundleText(_ => text)
        setMessage("Encrypted backup file loaded. Enter its passphrase and restore.", false)
      }
      readTask()->ignore
    }
    clearFileInput(evt)
  }

  let restoreEncryptedBackupAction = () => {
    let exec = async () => {
      setBusyLocal(_ => true)
      switch await SyncBackup.restoreEncryptedBackup(
        storage,
        ~rawBundle=backupBundleText,
        ~passphrase=backupPassphrase,
        ~now=Browser.nowMs(),
        ~generateUuid=Browser.generateId,
      ) {
      | Error(e) => setMessage(SyncSettings.humanizeError(e), true)
      | Ok(summary) =>
        setBackupBundleText(_ => "")
        setBackupPassphrase(_ => "")
        setMessage(
          `Backup restored: ${Int.toString(summary.projects)} project(s), ${Int.toString(summary.tasks)} task(s), ${Int.toString(summary.plans)} plan(s), ${Int.toString(summary.workSessions)} session(s), ${Int.toString(summary.savedViews)} saved view(s).`,
          false,
        )
        onWorkspaceChanged()
        await refreshAll()
      }
      setBusyLocal(_ => false)
    }
    exec()->ignore
  }

  let togglePeriodicSnapshots = (enabled: bool) => {
    let exec = async () => {
      switch await SyncBackup.savePeriodicSnapshotsEnabled(storage, enabled) {
      | Ok() =>
        onPeriodicSnapshotsChange(enabled)
        setMessage(
          enabled
            ? "Periodic local snapshots enabled (every 15 minutes)."
            : "Periodic local snapshots disabled.",
          false,
        )
      | Error(e) => setMessage(storageErrorToString(e), true)
      }
    }
    exec()->ignore
  }

  let createSnapshotAction = () => {
    let exec = async () => {
      setBusyLocal(_ => true)
      switch await SyncBackup.createLocalSnapshot(
        storage,
        ~id=`snapshot-${Browser.generateId()}`,
        ~now=Browser.nowMs(),
      ) {
      | Error(e) => setMessage(e, true)
      | Ok(_) =>
        setMessage("Local snapshot created.", false)
        await refreshSnapshots()
      }
      setBusyLocal(_ => false)
    }
    exec()->ignore
  }

  let selectedConflict =
    selectedConflictId->Option.flatMap(id => conflicts->Array.find(c => c.id == id))

  let disabled = busy || busyLocal || loading

  <div className="settings-view">
    {switch feedback {
    | None => React.null
    | Some((msg, isError)) =>
      <div className={isError ? "settings-feedback is-error" : "settings-feedback"} role="status">
        <span> {React.string(msg)} </span>
        <button type_="button" className="btn btn-ghost" onClick={_ => clearMessage()}>
          {React.string("Dismiss")}
        </button>
      </div>
    }}

    <section className="settings-section">
      <div className="settings-section-header">
        <div>
          <h2 className="settings-title"> {React.string("Synchronization")} </h2>
          <p className="settings-subtitle">
            {React.string("Sync encrypted journal operations with WebDAV. Localhost and Takt Remote providers are planned for Phase 5.")}
          </p>
        </div>
        <div className="settings-inline">
          <label className="settings-checkbox">
            <input
              type_="checkbox"
              checked={autoSyncEnabled}
              disabled={disabled}
              onChange={e => {
                let checked: bool = ReactEvent.Form.target(e)["checked"]
                toggleAutoSync(checked)
              }}
            />
            <span> {React.string("Auto Sync")} </span>
          </label>
          <button
            type_="button"
            className="btn btn-primary"
            disabled={disabled || Option.isNone(localDevice)}
            onClick={_ => runSyncNow()}
          >
            {React.string("Sync now")}
          </button>
        </div>
      </div>

      {switch status {
      | None =>
        <div className="settings-meta"> {React.string("Loading sync status…")} </div>
      | Some(st) =>
        <>
          <div className="settings-stats">
            <div className="settings-stat">
              <span className="settings-stat-label"> {React.string("Connection status")} </span>
              <span className="settings-stat-value"> {React.string(st.connectionStatus)} </span>
            </div>
            <div className="settings-stat">
              <span className="settings-stat-label"> {React.string("Last successful sync")} </span>
              <span className="settings-stat-value">
                {React.string(
                  st.lastSuccessfulSync->Option.mapOr(
                    "Never",
                    ts => Jalali.formatTimestamp(ts, calendarSystem),
                  ),
                )}
              </span>
            </div>
            <div className="settings-stat">
              <span className="settings-stat-label"> {React.string("Pending operations")} </span>
              <span className="settings-stat-value mono"> {React.string(Int.toString(st.pendingOperations))} </span>
            </div>
            <div className="settings-stat">
              <span className="settings-stat-label"> {React.string("Unresolved conflicts")} </span>
              <span className="settings-stat-value mono"> {React.string(Int.toString(st.openConflicts))} </span>
            </div>
            <div className="settings-stat">
              <span className="settings-stat-label"> {React.string("Primary provider")} </span>
              <span className="settings-stat-value">
                {React.string(st.providerName->Option.getOr("None"))}
              </span>
            </div>
            <div className="settings-stat">
              <span className="settings-stat-label"> {React.string("Providers enabled")} </span>
              <span className="settings-stat-value mono">
                {React.string(`${Int.toString(st.enabledProviders)} / ${Int.toString(st.totalProviders)}`)}
              </span>
            </div>
          </div>
          {switch st.lastError {
          | Some(err) =>
            <div className="settings-warning" role="alert">
              {React.string(SyncSettings.humanizeError(err))}
            </div>
          | None => React.null
          }}
        </>
      }}

      <div className="settings-section-header">
        <div>
          <h3 className="settings-title"> {React.string("Sync providers")} </h3>
          <p className="settings-subtitle">
            {React.string("Add a WebDAV server, choose the primary provider, and test connectivity.")}
          </p>
        </div>
        <button
          type_="button"
          className="btn btn-secondary"
          disabled={disabled}
          onClick={_ => openNewProvider()}
        >
          {React.string("Add provider")}
        </button>
      </div>

      {if showProviderForm {
        <div className="settings-card">
          <div className="form-grid">
            <div className="form-field">
              <label className="form-label" htmlFor="sync-provider-kind">
                {React.string("Kind")}
              </label>
              <select
                id="sync-provider-kind"
                className="form-select"
                value={SyncSettings.providerKindToString(formKind)}
                disabled={Option.isSome(editingProviderId)}
                onChange={e => {
                  let raw: string = ReactEvent.Form.target(e)["value"]
                  let nextKind = kindFromString(raw)
                  setFormKind(_ => nextKind)
                  if !SyncSettings.providerKindAvailable(nextKind) {
                    setFormEnabled(_ => false)
                  }
                }}
              >
                <option value="webdav"> {React.string("WebDAV (available)")} </option>
                <option value="localhost"> {React.string("Localhost (planned)")} </option>
                <option value="remote_http"> {React.string("Takt Remote (planned)")} </option>
              </select>
            </div>
            <div className="form-field">
              <label className="form-label" htmlFor="sync-provider-name">
                {React.string("Name")}
              </label>
              <input
                id="sync-provider-name"
                className="form-input"
                value={formName}
                placeholder="Home NAS"
                onChange={e => {
                  let v: string = ReactEvent.Form.target(e)["value"]
                  setFormName(_ => v)
                }}
              />
            </div>
            <div className="form-field">
              <label className="form-label" htmlFor="sync-provider-url">
                {React.string("WebDAV base URL")}
              </label>
              <input
                id="sync-provider-url"
                className="form-input"
                value={formUrl}
                placeholder="https://dav.example.com"
                disabled={formKind != SyncProvider.WebDAVKind}
                onChange={e => {
                  let v: string = ReactEvent.Form.target(e)["value"]
                  setFormUrl(_ => v)
                }}
              />
            </div>
            <div className="form-field">
              <label className="form-label" htmlFor="sync-provider-root">
                {React.string("Root path")}
              </label>
              <input
                id="sync-provider-root"
                className="form-input mono"
                value={formRoot}
                disabled={formKind != SyncProvider.WebDAVKind}
                onChange={e => {
                  let v: string = ReactEvent.Form.target(e)["value"]
                  setFormRoot(_ => v)
                }}
              />
            </div>
            <div className="form-field">
              <label className="form-label" htmlFor="sync-provider-user">
                {React.string("Username")}
              </label>
              <input
                id="sync-provider-user"
                className="form-input"
                value={formUser}
                autoComplete="off"
                disabled={formKind != SyncProvider.WebDAVKind}
                onChange={e => {
                  let v: string = ReactEvent.Form.target(e)["value"]
                  setFormUser(_ => v)
                }}
              />
            </div>
            <div className="form-field">
              <label className="form-label" htmlFor="sync-provider-pass">
                {React.string("Password / app password")}
              </label>
              <input
                id="sync-provider-pass"
                className="form-input"
                type_="password"
                value={formPass}
                autoComplete="off"
                disabled={formKind != SyncProvider.WebDAVKind}
                onChange={e => {
                  let v: string = ReactEvent.Form.target(e)["value"]
                  setFormPass(_ => v)
                }}
              />
            </div>
            <div className="form-field form-field-full">
              <div className="settings-inline">
                <label className="settings-checkbox">
                  <input
                    type_="checkbox"
                    checked={formKind == SyncProvider.WebDAVKind && formEnabled}
                    disabled={formKind != SyncProvider.WebDAVKind}
                    onChange={e => {
                      let checked: bool = ReactEvent.Form.target(e)["checked"]
                      setFormEnabled(_ => checked)
                    }}
                  />
                  <span> {React.string("Enabled")} </span>
                </label>
                {if formKind == SyncProvider.WebDAVKind {
                  <label className="settings-checkbox">
                    <input
                      type_="checkbox"
                      checked={formEncrypted}
                      onChange={e => {
                        let checked: bool = ReactEvent.Form.target(e)["checked"]
                        setFormEncrypted(_ => checked)
                      }}
                    />
                    <span> {React.string("Encrypt sync data (recommended)")} </span>
                  </label>
                } else {
                  <span className="settings-meta">
                    {React.string("This provider kind is planned and cannot be enabled yet.")}
                  </span>
                }}
              </div>
            </div>
          </div>
          <div className="settings-inline">
            <button
              type_="button"
              className="btn btn-primary"
              disabled={disabled || String.length(String.trim(formName)) == 0}
              onClick={_ => saveProvider()}
            >
              {React.string(Option.isSome(editingProviderId) ? "Save provider" : "Add provider")}
            </button>
            <button
              type_="button"
              className="btn btn-ghost"
              disabled={busyLocal}
              onClick={_ => setShowProviderForm(_ => false)}
            >
              {React.string("Cancel")}
            </button>
          </div>
        </div>
      } else {
        React.null
      }}

      {if Array.length(providers) == 0 {
        <div className="settings-meta">
          {React.string("No sync providers configured yet. Add a WebDAV provider to start syncing.")}
        </div>
      } else {
        <div className="settings-list">
          {providers
          ->Array.map(p => {
            let isPrimary = primaryId == Some(p.id)
            let available = SyncSettings.providerKindAvailable(p.kind)
            <div key={p.id} className="settings-card">
              <div className="settings-row">
                <div className="settings-inline">
                  <strong> {React.string(p.name)} </strong>
                  <span className="settings-badge"> {React.string(providerKindLabel(p.kind))} </span>
                  {if isPrimary {
                    <span className="settings-badge is-done"> {React.string("Primary")} </span>
                  } else {
                    React.null
                  }}
                  {if p.enabled {
                    <span className="settings-badge is-done"> {React.string("Enabled")} </span>
                  } else {
                    <span className="settings-badge is-warn"> {React.string("Disabled")} </span>
                  }}
                  {if !available {
                    <span className="settings-badge is-warn"> {React.string("Unavailable")} </span>
                  } else {
                    React.null
                  }}
                  {if p.kind == SyncProvider.WebDAVKind && p.encrypted {
                    <span className="settings-badge"> {React.string("Encrypted")} </span>
                  } else {
                    React.null
                  }}
                </div>
                <div className="settings-inline">
                  <button
                    type_="button"
                    className="btn btn-ghost"
                    disabled={disabled}
                    onClick={_ => openEditProvider(p)}
                  >
                    {React.string("Edit")}
                  </button>
                  <button
                    type_="button"
                    className="btn btn-ghost"
                    disabled={disabled || isPrimary || !available}
                    onClick={_ => makePrimary(p)}
                  >
                    {React.string(isPrimary ? "Primary" : "Set primary")}
                  </button>
                  <button
                    type_="button"
                    className="btn btn-ghost"
                    disabled={disabled || !available}
                    onClick={_ => toggleProviderEnabled(p)}
                  >
                    {React.string(p.enabled ? "Disable" : "Enable")}
                  </button>
                  {if available {
                    <button
                      type_="button"
                      className="btn btn-ghost"
                      disabled={disabled}
                      onClick={_ => testConnection(p)}
                    >
                      {React.string("Test")}
                    </button>
                  } else {
                    React.null
                  }}
                  <button
                    type_="button"
                    className="btn btn-danger-ghost"
                    disabled={disabled}
                    onClick={_ => removeProvider(p)}
                  >
                    {React.string("Remove")}
                  </button>
                </div>
              </div>
              <div className="settings-meta settings-code">
                {React.string(
                  p.kind == SyncProvider.WebDAVKind
                    ? `${p.baseUrl}${p.rootPath}`
                    : "Planned for Phase 5 — remote server not available yet.",
                )}
              </div>
            </div>
          })
          ->React.array}
        </div>
      }}
    </section>

    <section className="settings-section">
      <div className="settings-section-header">
        <div>
          <h2 className="settings-title"> {React.string("Encryption")} </h2>
          <p className="settings-subtitle">
            {React.string("Your passphrase unlocks a device key (DEK) that encrypts sync manifests, batches, and backups. The server only stores ciphertext.")}
          </p>
        </div>
        <div className="settings-inline">
          {switch (vault, sessionEncryption) {
          | (None, _) => <span className="settings-badge is-warn"> {React.string("Not configured")} </span>
          | (Some(_), None) => <span className="settings-badge is-warn"> {React.string("Locked")} </span>
          | (Some(_), Some(enc)) =>
            <span className="settings-badge is-done">
              {React.string(`Unlocked · ${enc.keyId}`)}
            </span>
          }}
        </div>
      </div>

      <div className="settings-warning">
        {React.string("Important: lost passphrases cannot be recovered by the server. If you forget your passphrase and lose your recovery key, your encrypted data is permanently unreadable.")}
      </div>

      {switch vault {
      | None =>
        <div className="settings-card">
          <div className="form-grid">
            <div className="form-field">
              <label className="form-label" htmlFor="sync-setup-pass">
                {React.string("Create a passphrase")}
              </label>
              <input
                id="sync-setup-pass"
                className="form-input"
                type_="password"
                value={setupPassphrase}
                autoComplete="new-password"
                onChange={e => {
                  let v: string = ReactEvent.Form.target(e)["value"]
                  setSetupPassphrase(_ => v)
                }}
              />
            </div>
            <div className="form-field">
              <span className="form-label"> {React.string("Action")} </span>
              <button
                type_="button"
                className="btn btn-primary"
                disabled={disabled || String.length(setupPassphrase) == 0}
                onClick={_ => setupPassphraseAction()}
              >
                {React.string("Set up encryption")}
              </button>
            </div>
          </div>
        </div>
      | Some(v) =>
        <>
          <div className="settings-card">
            <div className="settings-row">
              <div>
                <strong> {React.string("Vault")} </strong>
                <div className="settings-meta settings-code">
                  {React.string(`DEK key id: ${v.keyId}`)}
                </div>
                <div className="settings-meta">
                  {React.string(
                    switch v.recovery {
                    | Some(desc) => `Recovery key active (id ${desc.keyId})`
                    | None => "No recovery key generated yet."
                    },
                  )}
                </div>
              </div>
              {switch sessionEncryption {
              | Some(_) =>
                <button
                  type_="button"
                  className="btn btn-ghost"
                  disabled={busyLocal}
                  onClick={_ => {
                    onEncryptionChange(None)
                    setMessage("Vault locked for this session. Auto Sync and encrypted exports need unlocking again.", false)
                  }}
                >
                  {React.string("Lock vault")}
                </button>
              | None => React.null
              }}
            </div>
            {switch sessionEncryption {
            | Some(_) =>
              <div className="settings-meta">
                {React.string("Vault is unlocked for this session. You can sync, generate recovery keys, and export encrypted backups.")}
              </div>
            | None =>
              <div className="settings-inline">
                <input
                  className="form-input"
                  type_="password"
                  placeholder="Enter passphrase to unlock"
                  value={unlockPassphrase}
                  autoComplete="current-password"
                  onChange={e => {
                    let v: string = ReactEvent.Form.target(e)["value"]
                    setUnlockPassphrase(_ => v)
                  }}
                />
                <button
                  type_="button"
                  className="btn btn-primary"
                  disabled={disabled || String.length(unlockPassphrase) == 0}
                  onClick={_ => unlockVaultAction()}
                >
                  {React.string("Unlock")}
                </button>
              </div>
            }}
          </div>

          <div className="settings-card">
            <strong> {React.string("Change passphrase")} </strong>
            <div className="settings-meta">
              {React.string("Re-wraps the same device key with a new passphrase. Existing encrypted data does not need re-encryption.")}
            </div>
            <div className="settings-inline">
              <input
                className="form-input"
                type_="password"
                placeholder="Current passphrase"
                value={oldPassphrase}
                autoComplete="current-password"
                onChange={e => {
                  let v: string = ReactEvent.Form.target(e)["value"]
                  setOldPassphrase(_ => v)
                }}
              />
              <input
                className="form-input"
                type_="password"
                placeholder="New passphrase"
                value={newPassphrase}
                autoComplete="new-password"
                onChange={e => {
                  let v: string = ReactEvent.Form.target(e)["value"]
                  setNewPassphrase(_ => v)
                }}
              />
              <button
                type_="button"
                className="btn btn-secondary"
                disabled={
                  disabled ||
                  String.length(oldPassphrase) == 0 ||
                  String.length(newPassphrase) == 0
                }
                onClick={_ => changePassphraseAction()}
              >
                {React.string("Change passphrase")}
              </button>
            </div>
          </div>
        </>
      }}

      <div className="settings-card">
        <strong> {React.string("Recovery key")} </strong>
        <div className="settings-meta">
          {React.string("Generate a recovery key to regain access if you forget your passphrase. Export it now; only its descriptor is stored in the vault.")}
        </div>
        <div className="settings-inline">
          <button
            type_="button"
            className="btn btn-secondary"
            disabled={disabled || Option.isNone(sessionEncryption)}
            onClick={_ => generateRecoveryAction()}
          >
            {React.string("Generate recovery key")}
          </button>
          {switch recoveryOutput {
          | Some(bundle) =>
            <button
              type_="button"
              className="btn btn-ghost"
              onClick={_ => Browser.downloadJson("yatl-recovery-key.json", bundle)}
            >
              {React.string("Download recovery key")}
            </button>
          | None => React.null
          }}
        </div>
        {switch recoveryOutput {
        | Some(bundle) =>
          <textarea
            className="form-textarea mono"
            readOnly={true}
            value={bundle}
            ariaLabel="Generated recovery key bundle"
          />
        | None => React.null
        }}
        <div className="settings-meta">
          {React.string("Import a recovery key on a new device or after losing a passphrase, then set a new passphrase:")}
        </div>
        <textarea
          className="form-textarea mono"
          placeholder="Paste recovery key JSON here"
          value={recoveryImportText}
          onChange={e => {
            let v: string = ReactEvent.Form.target(e)["value"]
            setRecoveryImportText(_ => v)
          }}
        />
        <div className="settings-inline">
          <input
            ref={ReactDOM.Ref.domRef(recoveryFileRef)}
            type_="file"
            accept="application/json,.json"
            className="file-input-hidden"
            onChange={handleRecoveryFile}
          />
          <button
            type_="button"
            className="btn btn-ghost"
            disabled={busyLocal}
            onClick={_ => {
              switch Nullable.toOption(recoveryFileRef.current) {
              | Some(el) => clickElement(el)
              | None => ()
              }
            }}
          >
            {React.string("Load recovery file")}
          </button>
          <input
            className="form-input"
            type_="password"
            placeholder="New passphrase"
            value={recoveryNewPassphrase}
            autoComplete="new-password"
            onChange={e => {
              let v: string = ReactEvent.Form.target(e)["value"]
              setRecoveryNewPassphrase(_ => v)
            }}
          />
          <button
            type_="button"
            className="btn btn-secondary"
            disabled={
              disabled ||
              String.length(String.trim(recoveryImportText)) == 0 ||
              String.length(recoveryNewPassphrase) == 0
            }
            onClick={_ => recoverFromBundleAction()}
          >
            {React.string("Recover vault from key")}
          </button>
        </div>
      </div>
    </section>

    <section className="settings-section">
      <div className="settings-section-header">
        <div>
          <h2 className="settings-title"> {React.string("Devices")} </h2>
          <p className="settings-subtitle">
            {React.string("Rename this device's display name. Its DeviceId never changes, so sync history stays intact.")}
          </p>
        </div>
      </div>
      {switch localDevice {
      | None =>
        <div className="settings-meta"> {React.string("Local device is not initialized yet.")} </div>
      | Some(dev) =>
        <div className="settings-card">
          <div className="settings-meta settings-code">
            {React.string(`This device ID: ${DeviceId.toString(dev.id)}`)}
          </div>
          <div className="settings-inline">
            <input
              className="form-input"
              value={deviceNameInput}
              placeholder="Device display name"
              onChange={e => {
                let v: string = ReactEvent.Form.target(e)["value"]
                setDeviceNameInput(_ => v)
              }}
            />
            <button
              type_="button"
              className="btn btn-secondary"
              disabled={disabled || String.length(String.trim(deviceNameInput)) == 0}
              onClick={_ => renameDeviceAction()}
            >
              {React.string("Save name")}
            </button>
          </div>
        </div>
      }}
      {if Array.length(devices) > 0 {
        <div className="settings-list">
          {devices
          ->Array.map(d => {
            let isLocal = localDevice->Option.mapOr(false, ld => DeviceId.equals(ld.id, d.id))
            <div key={DeviceId.toString(d.id)} className="settings-card">
              <div className="settings-row">
                <div className="settings-inline">
                  <strong> {React.string(d.displayName)} </strong>
                  {if isLocal {
                    <span className="settings-badge is-done"> {React.string("This device")} </span>
                  } else {
                    React.null
                  }}
                  {switch d.revokedAt {
                  | Some(_) => <span className="settings-badge is-danger"> {React.string("Revoked")} </span>
                  | None => React.null
                  }}
                </div>
                <span className="settings-meta">
                  {React.string(`Last seen ${Jalali.formatTimestamp(d.lastSeenAt, calendarSystem)}`)}
                </span>
              </div>
              <div className="settings-meta settings-code">
                {React.string(DeviceId.toString(d.id))}
              </div>
            </div>
          })
          ->React.array}
        </div>
      } else {
        React.null
      }}
    </section>

    <section className="settings-section">
      <div className="settings-section-header">
        <div>
          <h2 className="settings-title"> {React.string("Conflict resolution")} </h2>
          <p className="settings-subtitle">
            {React.string("Inspect concurrent edits side by side and resolve them. Resolutions are journaled as new causally newer operations.")}
          </p>
        </div>
        <span className={Array.length(conflicts) > 0 ? "settings-badge is-danger" : "settings-badge is-done"}>
          {React.string(`${Int.toString(Array.length(conflicts))} open`)}
        </span>
      </div>

      {if Array.length(conflicts) == 0 {
        <div className="settings-meta">
          {React.string("No open conflicts. Conflicts appear when two devices edit the same field concurrently.")}
        </div>
      } else {
        <>
          <div className="settings-list">
            {conflicts
            ->Array.map(c => {
              let isSelected = selectedConflictId == Some(c.id)
              <div key={c.id} className={isSelected ? "settings-card is-selected" : "settings-card"}>
                <div className="settings-row">
                  <div className="settings-inline">
                    <strong> {React.string(c.kindLabel)} </strong>
                    <span className="settings-badge"> {React.string(c.entityKindLabel)} </span>
                    <span className="settings-meta settings-code"> {React.string(c.entityId)} </span>
                  </div>
                  <button
                    type_="button"
                    className="btn btn-ghost"
                    onClick={_ => setSelectedConflictId(_ => Some(c.id))}
                  >
                    {React.string(isSelected ? "Selected" : "Inspect")}
                  </button>
                </div>
                <div className="settings-meta">
                  {React.string(`Local: ${c.localText} · Remote: ${c.remoteText}`)}
                </div>
              </div>
            })
            ->React.array}
          </div>

          {switch selectedConflict {
          | None => React.null
          | Some(c) =>
            <div className="settings-card is-selected">
              <div className="settings-row">
                <strong> {React.string(`${c.kindLabel} · ${c.entityKindLabel} ${c.entityId}`)} </strong>
                <span className="settings-meta">
                  {React.string(`Detected ${Jalali.formatTimestamp(c.detectedAt, calendarSystem)}`)}
                </span>
              </div>
              {c.fields
              ->Array.map(f =>
                <div key={f.field} className="settings-diff">
                  <div className="settings-diff-col">
                    <div className="settings-diff-label">
                      {React.string(`${f.label} · Local`)}
                    </div>
                    <div className="settings-diff-value"> {React.string(f.localText)} </div>
                  </div>
                  <div className="settings-diff-col">
                    <div className="settings-diff-label">
                      {React.string(`${f.label} · Remote`)}
                    </div>
                    <div className="settings-diff-value"> {React.string(f.remoteText)} </div>
                  </div>
                </div>
              )
              ->React.array}
              <div className="settings-inline">
                <button
                  type_="button"
                  className="btn btn-secondary"
                  disabled={disabled}
                  onClick={_ => resolveSelected(ConflictResolver.KeepLocal)}
                >
                  {React.string("Keep local")}
                </button>
                <button
                  type_="button"
                  className="btn btn-secondary"
                  disabled={disabled}
                  onClick={_ => resolveSelected(ConflictResolver.KeepRemote)}
                >
                  {React.string("Keep remote")}
                </button>
              </div>
              {switch c.field {
              | Some(field) =>
                <>
                  <div className="settings-meta">
                    {React.string(`New value hint: ${ConflictResolver.newValueHint(c.entityKind, field)}`)}
                  </div>
                  <div className="settings-inline">
                    <input
                      className="form-input"
                      placeholder="Enter a new value"
                      value={newValueText}
                      onChange={e => {
                        let v: string = ReactEvent.Form.target(e)["value"]
                        setNewValueText(_ => v)
                      }}
                    />
                    <button
                      type_="button"
                      className="btn btn-primary"
                      disabled={disabled || String.length(String.trim(newValueText)) == 0}
                      onClick={_ =>
                        resolveSelected(ConflictResolver.NewValue(newValueText))
                      }
                    >
                      {React.string("Use new value")}
                    </button>
                  </div>
                </>
              | None =>
                <div className="settings-meta">
                  {React.string("A new value is only available for field conflicts. Choose keep local or keep remote.")}
                </div>
              }}
            </div>
          }}
        </>
      }}
    </section>

    <section className="settings-section">
      <div className="settings-section-header">
        <div>
          <h2 className="settings-title"> {React.string("Backup & Restore")} </h2>
          <p className="settings-subtitle">
            {React.string("Backups are separate from Sync. They capture the full workspace and settings as one encrypted file or local snapshot.")}
          </p>
        </div>
      </div>

      <div className="settings-card">
        <strong> {React.string("Encrypted full backup")} </strong>
        <div className="settings-meta">
          {React.string("Exports projects, tasks, plans, dependencies, work sessions, activity, saved views, theme, calendar preference, and vault metadata as a single encrypted JSON file.")}
        </div>
        <div className="settings-inline">
          <button
            type_="button"
            className="btn btn-secondary"
            disabled={disabled || Option.isNone(sessionEncryption)}
            onClick={_ => exportEncryptedBackupAction()}
          >
            {React.string("Export encrypted backup")}
          </button>
          {if Option.isNone(sessionEncryption) {
            <span className="settings-meta">
              {React.string("Unlock the vault in Encryption to export.")}
            </span>
          } else {
            React.null
          }}
        </div>
      </div>

      <div className="settings-card">
        <strong> {React.string("Restore encrypted backup")} </strong>
        <div className="settings-warning">
          {React.string("Restoring replaces the current local workspace with the backup contents. Prefer restoring onto a fresh device or export first.")}
        </div>
        <div className="settings-inline">
          <input
            ref={ReactDOM.Ref.domRef(backupFileRef)}
            type_="file"
            accept="application/json,.json"
            className="file-input-hidden"
            onChange={handleBackupFile}
          />
          <button
            type_="button"
            className="btn btn-ghost"
            disabled={busyLocal}
            onClick={_ => {
              switch Nullable.toOption(backupFileRef.current) {
              | Some(el) => clickElement(el)
              | None => ()
              }
            }}
          >
            {React.string("Choose backup file")}
          </button>
          {if String.length(backupBundleText) > 0 {
            <span className="settings-badge is-done"> {React.string("Backup loaded")} </span>
          } else {
            <span className="settings-meta"> {React.string("No backup file loaded")} </span>
          }}
        </div>
        <div className="settings-inline">
          <input
            className="form-input"
            type_="password"
            placeholder="Backup passphrase"
            value={backupPassphrase}
            autoComplete="current-password"
            onChange={e => {
              let v: string = ReactEvent.Form.target(e)["value"]
              setBackupPassphrase(_ => v)
            }}
          />
          <button
            type_="button"
            className="btn btn-danger-ghost"
            disabled={
              disabled ||
              String.length(String.trim(backupBundleText)) == 0 ||
              String.length(backupPassphrase) == 0
            }
            onClick={_ => restoreEncryptedBackupAction()}
          >
            {React.string("Restore backup")}
          </button>
        </div>
      </div>

      <div className="settings-card">
        <strong> {React.string("Local snapshots")} </strong>
        <div className="settings-meta">
          {React.string("Journal snapshots are a local replay optimization and never replace the append-only journal.")}
        </div>
        <div className="settings-inline">
          <label className="settings-checkbox">
            <input
              type_="checkbox"
              checked={periodicSnapshotsEnabled}
              disabled={disabled}
              onChange={e => {
                let checked: bool = ReactEvent.Form.target(e)["checked"]
                togglePeriodicSnapshots(checked)
              }}
            />
            <span> {React.string("Periodic snapshots (every 15 minutes)")} </span>
          </label>
          <button
            type_="button"
            className="btn btn-secondary"
            disabled={disabled}
            onClick={_ => createSnapshotAction()}
          >
            {React.string("Create snapshot now")}
          </button>
        </div>
        {if Array.length(snapshots) == 0 {
          <div className="settings-meta"> {React.string("No local snapshots yet.")} </div>
        } else {
          <div className="settings-list">
            {snapshots
            ->Array.slice(~start=0, ~end=5)
            ->Array.map(s =>
              <div key={s.id} className="settings-row">
                <span className="settings-meta">
                  {React.string(Jalali.formatTimestamp(s.createdAt, calendarSystem))}
                </span>
                <span className="settings-meta settings-code"> {React.string(s.id)} </span>
              </div>
            )
            ->React.array}
          </div>
        }}
      </div>

      <div className="settings-meta">
        {React.string("Plain JSON export/import remains available in Activity → Local JSON Backup. Encrypted backups above include the vault metadata so a new device can restore with your passphrase.")}
      </div>
    </section>
  </div>
}
