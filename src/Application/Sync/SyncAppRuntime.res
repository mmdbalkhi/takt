// App-level bridge for auto sync and periodic snapshots.
// Kept in its own module so the shell can lazy-load the sync subsystem.

type syncRuntimeFlags = {
  autoSync: bool,
  periodicSnapshots: bool,
}

let loadFlags = async (storage: Storage.t): syncRuntimeFlags => {
  let autoSync = switch await SyncSettings.loadAutoSyncEnabled(storage) {
  | Ok(enabled) => enabled
  | Error(_) => false
  }
  let periodicSnapshots = switch await SyncBackup.loadPeriodicSnapshotsEnabled(storage) {
  | Ok(enabled) => enabled
  | Error(_) => false
  }
  {autoSync, periodicSnapshots}
}

let runAutoSync = async (
  storage: Storage.t,
  encryption: SyncProvider.encryptionConfig,
  now: Types.timestamp,
): result<bool, string> =>
  switch await SyncSettings.loadLocalDevice(storage) {
  | Error(e) => Error(SyncSettings.storageErrorToString(e))
  | Ok(None) => Ok(false)
  | Ok(Some(dev)) =>
    switch await SyncSettings.syncNow(
      storage,
      ~deviceId=dev.id,
      ~now,
      ~encryption=Some(encryption),
    ) {
    | Ok(_) => Ok(true)
    | Error(e) => Error(e)
    }
  }

let maybeCreatePeriodicSnapshot = async (
  storage: Storage.t,
  id: string,
  now: Types.timestamp,
): result<bool, string> =>
  switch await SyncBackup.maybeCreatePeriodicSnapshot(storage, ~id, ~now) {
  | Ok(Some(_)) => Ok(true)
  | Ok(None) => Ok(false)
  | Error(e) => Error(e)
  }
