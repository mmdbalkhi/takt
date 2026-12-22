// Phase 6 — Encrypted full backup, restore-on-new-device & local snapshots.
//
// Separate from sync transport: the full workspace (including saved views, theme,
// and calendar preference) is exported as a validated JSON payload and encrypted
// with the vault DEK under a backup-specific AAD. The bundle embeds the vault's
// wrapped key so a fresh device can restore with the same passphrase or recovery key.

open SyncTypes

type backupSummary = {
  projects: int,
  tasks: int,
  plans: int,
  dependencies: int,
  workSessions: int,
  activityEvents: int,
  savedViews: int,
  vaultRestored: bool,
}

type encryptedBackupBundle = {
  exportedAt: Types.timestamp,
  vault: SyncSettings.vaultMetadata,
  envelope: SyncCrypto.encryptedEnvelope,
}

let backupBundleKind = "encrypted-backup"
let backupAad = "takt-backup-v1"
let backupBundleVersion = 1
let periodicSnapshotsSettingKey = "backup.periodicSnapshotsEnabled"
let defaultSnapshotIntervalMs = 900000.0

let exportEncryptedBackup = async (
  storage: Storage.t,
  ~encryption: SyncProvider.encryptionConfig,
  ~now: Types.timestamp,
): result<string, string> =>
  switch await SyncSettings.loadVault(storage) {
  | Error(e) => Error(SyncSettings.storageErrorToString(e))
  | Ok(None) =>
    Error("No encryption vault configured. Set up encryption before exporting an encrypted backup.")
  | Ok(Some(vault)) if vault.keyId != encryption.keyId =>
    Error("Unlocked encryption key does not match the stored vault.")
  | Ok(Some(vault)) =>
    switch (
      await Storage.loadFullWorkspace(storage),
      await Storage.loadSavedViews(storage),
      await Storage.loadTheme(storage),
      await Storage.loadCalendarSystem(storage),
    ) {
    | (Error(e), _, _, _) | (_, Error(e), _, _) | (_, _, Error(e), _) | (_, _, _, Error(e)) =>
      Error(SyncSettings.storageErrorToString(e))
    | (
        Ok((projects, tasks, plans, dependencies, workSessions, activityEvents)),
        Ok(savedViews),
        Ok(theme),
        Ok(calendarSystem),
      ) =>
      let plaintext = ExportImport.exportJson(
        ~projects,
        ~tasks,
        ~plans,
        ~dependencies,
        ~workSessions,
        ~activityEvents,
        ~savedViews,
        ~theme,
        ~calendarSystem,
        ~now,
      )
      switch await SyncCrypto.encrypt(
        ~dek=encryption.dek,
        ~keyId=encryption.keyId,
        ~plaintext,
        ~aad=Some(backupAad),
      ) {
      | Error(e) => Error(SyncCrypto.cryptoErrorToString(e))
      | Ok(envelope) =>
        let bundle = JSON.Encode.object(
          Dict.fromArray([
            ("app", JSON.Encode.string("yatl")),
            ("kind", JSON.Encode.string(backupBundleKind)),
            ("bundleVersion", JSON.Encode.float(Int.toFloat(backupBundleVersion))),
            ("exportedAt", JSON.Encode.float(now)),
            ("vault", SyncSettings.encodeVaultMetadata(vault)),
            ("envelope", JSON.parseOrThrow(SyncCrypto.encodeEnvelope(envelope))),
          ]),
        )
        Ok(JSON.stringifyAny(bundle, ~space=2)->Option.getOr("{}"))
      }
    }
  }

let decodeEncryptedBackupBundle = (raw: string): result<encryptedBackupBundle, string> => {
  let parsed = try {
    Ok(JSON.parseOrThrow(raw))
  } catch {
  | JsExn(_) => Error("Backup file is not valid JSON.")
  }
  switch parsed {
  | Error(e) => Error(e)
  | Ok(json) =>
    switch JSON.Decode.object(json) {
    | None => Error("Encrypted backup root must be a JSON object.")
    | Some(obj) =>
      switch (
        Codecs.getString(obj, "app"),
        Codecs.getString(obj, "kind"),
        Codecs.getInt(obj, "bundleVersion"),
        Codecs.getFloat(obj, "exportedAt"),
        Dict.get(obj, "vault"),
        Dict.get(obj, "envelope"),
      ) {
      | (Ok(app), Ok(kind), Ok(version), Ok(exportedAt), Some(vaultJson), Some(envelopeJson)) =>
        if app != "yatl" || kind != backupBundleKind {
          Error("File is not a yatl encrypted backup.")
        } else if version > backupBundleVersion {
          Error(`Unsupported encrypted backup version ${Int.toString(version)}.`)
        } else {
          switch (
            SyncSettings.decodeVaultMetadata(vaultJson),
            SyncCrypto.decodeEnvelope(JSON.stringify(envelopeJson)),
          ) {
          | (Ok(vault), Ok(envelope)) => Ok({exportedAt, vault, envelope})
          | (Error(e), _) => Error(e)
          | (_, Error(e)) => Error(SyncCrypto.cryptoErrorToString(e))
          }
        }
      | (Error(e), _, _, _, _, _)
      | (_, Error(e), _, _, _, _)
      | (_, _, Error(e), _, _, _)
      | (_, _, _, Error(e), _, _) =>
        Error(e)
      | (_, _, _, _, None, _) | (_, _, _, _, _, None) =>
        Error("Encrypted backup is missing required fields.")
      }
    }
  }
}

let decryptEncryptedBackup = async (
  ~rawBundle: string,
  ~passphrase: string,
): result<(encryptedBackupBundle, ExportImport.backupPayload), string> =>
  switch decodeEncryptedBackupBundle(rawBundle) {
  | Error(e) => Error(e)
  | Ok(bundle) =>
    if bundle.envelope.keyId != bundle.vault.keyId {
      Error("Backup encryption key id does not match the bundled vault.")
    } else {
      switch await SyncCrypto.unlockWithPassphrase(
        ~wrapped=bundle.vault.wrappedKey,
        ~passphrase,
      ) {
      | Error(e) => Error(SyncCrypto.cryptoErrorToString(e))
      | Ok(dek) =>
        switch await SyncCrypto.decrypt(~dek, ~envelope=bundle.envelope) {
        | Error(e) => Error(SyncCrypto.cryptoErrorToString(e))
        | Ok(plaintext) =>
          switch ExportImport.parseImportJson(plaintext) {
          | Error(e) => Error(e)
          | Ok(payload) => Ok((bundle, payload))
          }
        }
      }
    }
  }

let restorePayload = async (
  storage: Storage.t,
  ~payload: ExportImport.backupPayload,
  ~vault: option<SyncSettings.vaultMetadata>,
  ~now: Types.timestamp,
  ~generateUuid: unit => string,
): result<backupSummary, string> =>
  switch await Storage.replaceFullWorkspace(
    storage,
    ~projects=payload.projects,
    ~tasks=payload.tasks,
    ~plans=payload.plans,
    ~dependencies=payload.dependencies,
    ~workSessions=payload.workSessions,
    ~events=payload.activityEvents,
  ) {
  | Error(e) => Error(SyncSettings.storageErrorToString(e))
  | Ok() =>
    let viewsRes = await Storage.saveSavedViews(storage, payload.savedViews)
    let themeRes = switch payload.theme {
    | Some(theme) => await Storage.saveTheme(storage, theme)
    | None => Ok()
    }
    let calendarRes = switch payload.calendarSystem {
    | Some(system) => await Storage.saveCalendarSystem(storage, system)
    | None => Ok()
    }
    let vaultRes = switch vault {
    | Some(v) => await SyncSettings.saveVault(storage, v)
    | None => Ok()
    }
    switch (viewsRes, themeRes, calendarRes, vaultRes) {
    | (Error(e), _, _, _) | (_, Error(e), _, _) | (_, _, Error(e), _) | (_, _, _, Error(e)) =>
      Error(SyncSettings.storageErrorToString(e))
    | (Ok(), Ok(), Ok(), Ok()) =>
      switch await LocalMutations.connect(~storage, ~generateUuid, ~now) {
      | Error(e) => Error(SyncSettings.storageErrorToString(e))
      | Ok(journal) =>
        switch await LocalMutations.bootstrap(
          journal,
          ~tasks=payload.tasks,
          ~projects=payload.projects,
          ~now,
        ) {
        | Error(e) => Error(SyncSettings.storageErrorToString(e))
        | Ok() =>
          Ok({
            projects: Array.length(payload.projects),
            tasks: Array.length(payload.tasks),
            plans: Array.length(payload.plans),
            dependencies: Array.length(payload.dependencies),
            workSessions: Array.length(payload.workSessions),
            activityEvents: Array.length(payload.activityEvents),
            savedViews: Array.length(payload.savedViews),
            vaultRestored: Option.isSome(vault),
          })
        }
      }
    }
  }

// Restores materialized tables and bootstraps the journal for a fresh database.
// shortcut: restoring over a non-empty journal keeps existing ops; intended for new devices.
let restoreEncryptedBackup = async (
  storage: Storage.t,
  ~rawBundle: string,
  ~passphrase: string,
  ~now: Types.timestamp,
  ~generateUuid: unit => string,
): result<backupSummary, string> =>
  switch await decryptEncryptedBackup(~rawBundle, ~passphrase) {
  | Error(e) => Error(e)
  | Ok((bundle, payload)) =>
    await restorePayload(
      storage,
      ~payload,
      ~vault=Some(bundle.vault),
      ~now,
      ~generateUuid,
    )
  }

// --- Local journal snapshots (optimization; never replace the journal) ---

let loadPeriodicSnapshotsEnabled = async (storage: Storage.t): result<
  bool,
  Storage.storageError,
> =>
  switch await SyncStorage.loadSetting(storage, ~key=periodicSnapshotsSettingKey) {
  | Error(e) => Error(e)
  | Ok(None) => Ok(false)
  | Ok(Some(json)) => Ok(JSON.Decode.bool(json)->Option.getOr(false))
  }

let savePeriodicSnapshotsEnabled = async (
  storage: Storage.t,
  enabled: bool,
): result<unit, Storage.storageError> =>
  await SyncStorage.saveSetting(
    storage,
    ~key=periodicSnapshotsSettingKey,
    ~value=JSON.Encode.bool(enabled),
  )

let createLocalSnapshot = async (
  storage: Storage.t,
  ~id: string,
  ~now: Types.timestamp,
): result<snapshot, string> =>
  switch await SyncStorage.replayWorkspace(storage) {
  | Error(e) => Error(SyncSettings.storageErrorToString(e))
  | Ok(state) =>
    let snap = SyncJournal.buildSnapshot(state, ~id, ~now)
    switch await SyncStorage.saveSnapshot(storage, snap) {
    | Error(e) => Error(SyncSettings.storageErrorToString(e))
    | Ok() => Ok(snap)
    }
  }

let maybeCreatePeriodicSnapshot = async (
  storage: Storage.t,
  ~id: string,
  ~now: Types.timestamp,
  ~minIntervalMs: float=defaultSnapshotIntervalMs,
): result<option<snapshot>, string> =>
  switch await loadPeriodicSnapshotsEnabled(storage) {
  | Error(e) => Error(SyncSettings.storageErrorToString(e))
  | Ok(false) => Ok(None)
  | Ok(true) =>
    switch await SyncStorage.loadLatestSnapshot(storage) {
    | Error(e) => Error(SyncSettings.storageErrorToString(e))
    | Ok(Some(latest)) if now -. latest.createdAt < minIntervalMs => Ok(None)
    | Ok(_) =>
      let created = await createLocalSnapshot(storage, ~id, ~now)
      created->Result.map(s => Some(s))
    }
  }

let listLocalSnapshots = async (storage: Storage.t): result<
  array<snapshot>,
  string,
> =>
  switch await SyncStorage.loadAllSnapshots(storage) {
  | Error(e) => Error(SyncSettings.storageErrorToString(e))
  | Ok(snaps) => Ok(snaps)
  }
