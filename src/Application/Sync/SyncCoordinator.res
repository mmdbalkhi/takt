// Phase 3 — Multi-Provider Sync Registry & Fault-Isolated Coordinator.
//
// Depends strictly on the transport-agnostic SyncProvider.adapter interface and SyncEngine.
// Zero HTTP, WebDAV, or localhost logic lives here.
//
// Invariants:
// - Each registered provider has independent ProviderSyncState and independent lock.
// - A failing provider NEVER blocks other providers or wipes/mutates the local journal.
// - Unacknowledged operations are pushed in immutable batches (never one-file-per-op).
// - Manifest updates use conditional writes and retry cleanly on PreconditionFailed.

open SyncTypes
open SyncCausality

type providerSyncOutcome = {
  providerId: string,
  pulledBatches: int,
  pushedBatches: int,
  pushedOperations: int,
  pulledReport: SyncEngine.batchReport,
  state: providerSyncState,
}

type providerSyncFailure = {
  providerId: string,
  error: SyncEngine.providerSyncError,
}

// Optional client-side encryption boundary for uploaded/downloaded batches.
// When omitted, the legacy plaintext Phase 1-3 path remains available.
type encryptionConfig = {
  dek: SyncCrypto.dek,
  keyId: string,
}

type t = {
  engine: SyncEngine.t,
  providers: Map.t<string, SyncProvider.adapter>,
}

let create = (engine: SyncEngine.t): t => {
  engine,
  providers: Map.make(),
}

let registerProvider = (coord: t, adapter: SyncProvider.adapter): unit =>
  Map.set(coord.providers, adapter.id, adapter)

let unregisterProvider = (coord: t, ~providerId: string): unit =>
  Map.delete(coord.providers, providerId)->ignore

let listProviderIds = (coord: t): array<string> => {
  let ids = []
  coord.providers->Map.forEachWithKey((_, id) => Array.push(ids, id))
  ids->Array.sort(String.compare)
  ids
}

let emptyBatchReport = (): SyncEngine.batchReport => {
  applied: 0,
  autoMerged: 0,
  duplicates: 0,
  buffered: 0,
  conflicts: [],
  preservedUnknown: 0,
  quarantined: [],
}

let mergeBatchReports = (a: SyncEngine.batchReport, b: SyncEngine.batchReport): SyncEngine.batchReport => {
  applied: a.applied + b.applied,
  autoMerged: a.autoMerged + b.autoMerged,
  duplicates: a.duplicates + b.duplicates,
  buffered: a.buffered + b.buffered,
  conflicts: Array.concat(a.conflicts, b.conflicts),
  preservedUnknown: a.preservedUnknown + b.preservedUnknown,
  quarantined: Array.concat(a.quarantined, b.quarantined),
}

// Compute which remote batches could contain operations missing locally.
let selectMissingBatches = (
  ~remoteBatches: array<SyncProvider.remoteBatchRef>,
  ~localContiguous: versionVector,
): array<SyncProvider.remoteBatchRef> => {
  let missing = remoteBatches->Array.filter(b => {
    let localSeq = VersionVector.get(localContiguous, b.deviceId)
    b.toSequence > localSeq
  })
  missing->Array.sort((a, b) => {
    let dCmp = DeviceId.compare(a.deviceId, b.deviceId)
    dCmp != Ordering.equal ? dCmp : Int.compare(a.fromSequence, b.fromSequence)
  })
  missing
}

// Group local operations not yet reflected in `remoteObserved` into immutable batches
// of up to `maxBatchOps` operations per device.
let buildPendingBatches = async (
  ~allLocalOps: array<journalOperation>,
  ~remoteObserved: versionVector,
  ~maxBatchOps: int,
  ~now: Types.timestamp,
  ~encryption: option<encryptionConfig>=None,
): result<(array<(SyncProvider.remoteBatchRef, SyncProvider.opaqueBlob)>, int), string> => {
  let safeMax = maxBatchOps < 1 ? 1 : maxBatchOps
  let byDevice: Map.t<string, array<journalOperation>> = Map.make()

  allLocalOps->Array.forEach(op => {
    let remoteSeq = VersionVector.get(remoteObserved, op.deviceId)
    if op.sequence > remoteSeq {
      let key = DeviceId.toString(op.deviceId)
      let bucket = switch Map.get(byDevice, key) {
      | Some(arr) => arr
      | None =>
        let arr = []
        Map.set(byDevice, key, arr)
        arr
      }
      Array.push(bucket, op)
    }
  })

  let slices: array<(DeviceId.t, array<journalOperation>)> = []
  byDevice->Map.forEach(ops => {
    ops->Array.sort((a, b) => Int.compare(a.sequence, b.sequence))
    let i = ref(0)
    while i.contents < Array.length(ops) {
      let slice = ops->Array.slice(~start=i.contents, ~end=i.contents + safeMax)
      let devId = (slice->Array.getUnsafe(0)).deviceId
      Array.push(slices, (devId, slice))
      i := i.contents + safeMax
    }
  })

  let out = []
  let totalOps = ref(0)
  let errRef = ref(None)

  for idx in 0 to Array.length(slices) - 1 {
    if Option.isNone(errRef.contents) {
      let (devId, slice) = slices->Array.getUnsafe(idx)
      let encoded = switch encryption {
      | None => SyncProvider.encodeOperationBatch(~deviceId=devId, ~ops=slice, ~now)
      | Some(enc) =>
        await SyncProvider.encodeEncryptedOperationBatch(
          ~dek=enc.dek,
          ~keyId=enc.keyId,
          ~deviceId=devId,
          ~ops=slice,
          ~now,
        )
      }
      switch encoded {
      | Error(msg) => errRef := Some(msg)
      | Ok(pair) =>
        Array.push(out, pair)
        totalOps := totalOps.contents + Array.length(slice)
      }
    }
  }

  switch errRef.contents {
  | Some(e) => Error(e)
  | None => Ok((out, totalOps.contents))
  }
}

let mergeBatchRefs = (
  existing: array<SyncProvider.remoteBatchRef>,
  added: array<SyncProvider.remoteBatchRef>,
): array<SyncProvider.remoteBatchRef> => {
  let seen = Set.make()
  let out = []
  existing->Array.forEach(b => {
    if !Set.has(seen, b.batchId) {
      Set.add(seen, b.batchId)
      Array.push(out, b)
    }
  })
  added->Array.forEach(b => {
    if !Set.has(seen, b.batchId) {
      Set.add(seen, b.batchId)
      Array.push(out, b)
    }
  })
  out->Array.sort((a, b) => {
    let dCmp = DeviceId.compare(a.deviceId, b.deviceId)
    dCmp != Ordering.equal ? dCmp : Int.compare(a.fromSequence, b.fromSequence)
  })
  out
}

let syncProvider = async (
  coord: t,
  ~providerId: string,
  ~now: Types.timestamp,
  ~maxBatchOps: int=50,
  ~maxManifestRetries: int=3,
  ~encryption: option<encryptionConfig>=None,
): result<providerSyncOutcome, providerSyncFailure> => {
  switch Map.get(coord.providers, providerId) {
  | None =>
    Error({
      providerId,
      error: SyncEngine.SyncFailed(`Provider "${providerId}" is not registered.`),
    })
  | Some(adapter) =>
    let pulledBatches = ref(0)
    let pushedBatches = ref(0)
    let pushedOperations = ref(0)
    let totalReport = ref(emptyBatchReport())
    let uploadedRefs: Map.t<string, SyncProvider.remoteBatchRef> = Map.make()

    let syncResult = await SyncEngine.runProviderSync(
      coord.engine,
      ~providerId,
      ~now,
      ~syncFn=async _ps => {
        let attempt = ref(0)
        let finalResult = ref(None)

        while Option.isNone(finalResult.contents) && attempt.contents <= maxManifestRetries {
          attempt := attempt.contents + 1

          // 1. Pull remote manifest
          switch await adapter.pullManifest() {
          | Error(err) => finalResult := Some(Error(SyncProvider.providerErrorToMessage(err)))
          | Ok(manifestEnvOpt) =>
            let remoteManifest = manifestEnvOpt->Option.map(env => env.manifest)
            let remoteEtag = manifestEnvOpt->Option.flatMap(env => env.etag)
            let remoteObserved = switch remoteManifest {
            | Some(m) => m.observedVector
            | None => VersionVector.empty()
            }
            let remoteBatches = switch remoteManifest {
            | Some(m) => m.batches
            | None => []
            }

            // 2. Pull any remote immutable batches missing locally
            let missingBatches = selectMissingBatches(
              ~remoteBatches,
              ~localContiguous=coord.engine.contiguousVector,
            )
            let pullErr = ref(None)
            for i in 0 to Array.length(missingBatches) - 1 {
              if Option.isNone(pullErr.contents) {
                let batchRef = missingBatches->Array.getUnsafe(i)
                switch await adapter.pullBatch(batchRef) {
                | Error(err) => pullErr := Some(SyncProvider.providerErrorToMessage(err))
                | Ok(blob) =>
                  let decoded = switch encryption {
                  | None => SyncProvider.decodeOperationBatchRaw(blob)
                  | Some(enc) =>
                    await SyncProvider.decodeEncryptedOperationBatchRaw(~dek=enc.dek, ~raw=blob)
                  }
                  switch decoded {
                  | Error(err) => pullErr := Some(SyncProvider.providerErrorToMessage(err))
                  | Ok(rawOps) =>
                    let r = await SyncEngine.ingestRawJsonBatch(coord.engine, rawOps, ~now)
                    totalReport := mergeBatchReports(totalReport.contents, r)
                    pulledBatches := pulledBatches.contents + 1
                  }
                }
              }
            }

            switch pullErr.contents {
            | Some(msg) => finalResult := Some(Error(msg))
            | None =>
              // 3. Build & upload immutable batches for operations missing remotely
              switch await SyncStorage.loadAllOperations(coord.engine.storage) {
              | Error(se) => finalResult := Some(Error(Storage.storageErrorToString(se)))
              | Ok(allLocalOps) =>
                switch await buildPendingBatches(
                  ~allLocalOps,
                  ~remoteObserved,
                  ~maxBatchOps,
                  ~now,
                  ~encryption,
                ) {
                | Error(msg) => finalResult := Some(Error(msg))
                | Ok((pendingBatches, opsCount)) =>
                  let pushErr = ref(None)
                  let newBatchRefs = []
                  for i in 0 to Array.length(pendingBatches) - 1 {
                    if Option.isNone(pushErr.contents) {
                      let (batchRef, blob) = pendingBatches->Array.getUnsafe(i)
                      switch Map.get(uploadedRefs, batchRef.batchId) {
                      | Some(existingRef) =>
                        // Retry after manifest conflict: keep the first uploaded wire ref
                        // even though re-encryption produced new nonce/ciphertext.
                        Array.push(newBatchRefs, existingRef)
                      | None =>
                        switch await adapter.pushBatch(batchRef, blob) {
                        | Error(err) => pushErr := Some(SyncProvider.providerErrorToMessage(err))
                        | Ok(res) =>
                          Map.set(uploadedRefs, res.batchRef.batchId, res.batchRef)
                          Array.push(newBatchRefs, res.batchRef)
                          if !res.alreadyExisted {
                            pushedBatches := pushedBatches.contents + 1
                          }
                        }
                      }
                    }
                  }

                  switch pushErr.contents {
                  | Some(msg) => finalResult := Some(Error(msg))
                  | None =>
                    if opsCount > pushedOperations.contents {
                      pushedOperations := opsCount
                    }
                    let ackVector = VersionVector.merge(
                      remoteObserved,
                      coord.engine.contiguousVector,
                    )
                    // 4. Push updated manifest conditionally only if something changed or no manifest exists.
                    let needsManifestPush =
                      Option.isNone(remoteManifest) || Array.length(newBatchRefs) > 0

                    if !needsManifestPush {
                      finalResult := Some(Ok((ackVector, remoteEtag)))
                    } else {
                      let nextRevision = switch remoteManifest {
                      | Some(m) => m.revision + 1
                      | None => 1
                      }
                      // Never downgrade a newer remote schema_version: preserve-only mode.
                      let mergedSchemaVersion = switch remoteManifest {
                      | Some(m) if m.schemaVersion > currentSyncSchemaVersion => m.schemaVersion
                      | _ => currentSyncSchemaVersion
                      }
                      let mergedEncryptionKeyId = switch encryption {
                      | Some(enc) => Some(enc.keyId)
                      | None => remoteManifest->Option.flatMap(m => m.encryptionKeyId)
                      }
                      let mergedManifest: SyncProvider.manifest = {
                        protocolVersion: currentProtocolVersion,
                        schemaVersion: mergedSchemaVersion,
                        revision: nextRevision,
                        updatedAt: now,
                        observedVector: ackVector,
                        batches: mergeBatchRefs(remoteBatches, newBatchRefs),
                        latestSnapshot: remoteManifest->Option.flatMap(m => m.latestSnapshot),
                        encryptionKeyId: mergedEncryptionKeyId,
                        unknownFields: remoteManifest->Option.flatMap(m => m.unknownFields),
                      }
                      let write: SyncProvider.conditionalWrite<SyncProvider.manifest> = {
                        payload: mergedManifest,
                        expectedRevision: remoteManifest->Option.map(m => m.revision),
                        ifMatchEtag: remoteEtag,
                      }
                      switch await adapter.pushManifest(write) {
                      | Ok(pushedEnv) =>
                        finalResult := Some(Ok((ackVector, pushedEnv.etag)))
                      | Error(SyncProvider.PreconditionFailed(_)) if attempt.contents <= maxManifestRetries =>
                        // Concurrent manifest edit: loop to re-pull, merge, and retry!
                        ()
                      | Error(err) =>
                        finalResult := Some(Error(SyncProvider.providerErrorToMessage(err)))
                      }
                    }
                  }
                }
              }
            }
          }
        }

        switch finalResult.contents {
        | Some(res) => res
        | None =>
          Error("Manifest update conflicted repeatedly and exceeded retry limit.")
        }
      },
    )

    switch syncResult {
    | Error(err) => Error({providerId, error: err})
    | Ok(state) =>
      Ok({
        providerId,
        pulledBatches: pulledBatches.contents,
        pushedBatches: pushedBatches.contents,
        pushedOperations: pushedOperations.contents,
        pulledReport: totalReport.contents,
        state,
      })
    }
  }
}

// Runs every registered provider independently with strict fault isolation.
// One provider failing (auth, quota, network, version) never blocks other providers.
let syncAllProviders = async (
  coord: t,
  ~now: Types.timestamp,
  ~maxBatchOps: int=50,
  ~maxManifestRetries: int=3,
  ~encryption: option<encryptionConfig>=None,
): array<result<providerSyncOutcome, providerSyncFailure>> => {
  let ids = listProviderIds(coord)
  let results = []
  for i in 0 to Array.length(ids) - 1 {
    let pid = ids->Array.getUnsafe(i)
    let r = await syncProvider(
      coord,
      ~providerId=pid,
      ~now,
      ~maxBatchOps,
      ~maxManifestRetries,
      ~encryption,
    )
    Array.push(results, r)
  }
  results
}
