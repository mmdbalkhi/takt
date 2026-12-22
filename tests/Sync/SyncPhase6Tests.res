// Phase 6 Sync Settings, Conflict Resolution & Encrypted Backup Tests.

open SyncTypes
open SyncCausality

let passed = ref(0)
let failed = ref(0)

let assertTrue = (name: string, cond: bool, detail: string) =>
  if cond {
    passed := passed.contents + 1
    Console.log(`PASS: ${name}`)
  } else {
    failed := failed.contents + 1
    Console.error(`FAIL: ${name} — ${detail}`)
  }

let flipFirstBase64Char = (value: string): string => {
  let first = String.slice(value, ~start=0, ~end=1)
  let replacement = first == "A" ? "B" : "A"
  replacement ++ String.slice(value, ~start=1)
}

let containsIgnoreCase = (haystack: string, needle: string): bool =>
  String.includes(String.toLowerCase(haystack), String.toLowerCase(needle))

let devAUuid = "a1a1a1a1-1111-4111-8111-111111111111"
let devBUuid = "b2b2b2b2-2222-4222-8222-222222222222"
let devCUuid = "c3c3c3c3-3333-4333-8333-333333333333"
let devDUuid = "d4d4d4d4-4444-4444-8444-444444444444"

let fastKdf: SyncCrypto.kdfAlgorithm = SyncCrypto.PBKDF2_SHA256({iterations: 1000})

let makeProject = (~id: string, ~name: string): Types.project => {
  id,
  name,
  description: `Project ${name}`,
  color: "#245A8E",
  archived: false,
  createdAt: 1700000000000.0,
  updatedAt: 1700000000000.0,
}

let makeTask = (~id: string, ~title: string, ~projectId: option<string>=None, ~sortOrder: int=0): Types.task => {
  id,
  title,
  description: `Description for ${title}`,
  projectId,
  planId: None,
  planStepId: None,
  status: Types.Todo,
  priority: Types.Medium,
  scheduledDate: Some({year: 2026, month: 12, day: 20}),
  dueDate: None,
  estimatedMinutes: Some(25),
  tags: ["focus"],
  checklist: [],
  recurrence: Types.NoRepeat,
  sortOrder,
  createdAt: 1700000000000.0,
  updatedAt: 1700000000000.0,
  completedAt: None,
}

let makePlan = (~id: string, ~name: string): Types.plan => {
  id,
  projectId: Some("proj-1"),
  name,
  description: `Plan ${name}`,
  status: Types.Active,
  steps: [],
  baseline: None,
  createdAt: 1700000000000.0,
  activatedAt: None,
}

let makeDependency = (~id: string, ~pred: string, ~succ: string): Types.dependency => {
  id,
  predecessorId: pred,
  successorId: succ,
  lagDays: 1,
}

let makeWorkSession = (~id: string, ~taskId: string): Types.workSession => {
  id,
  taskId,
  startedAt: 1700000000000.0,
  endedAt: 1700000001000.0,
  note: Some("Focused work"),
}

let makeActivityEvent = (~id: string, ~entityId: string): Types.activityEvent => {
  id,
  entityId,
  eventType: Types.TaskCreated,
  occurredAt: 1700000000000.0,
  metadata: "created",
}

let sampleSavedView: Types.savedFilterView = {
  id: "view-1",
  name: "Urgent",
  statusFilter: Some(Types.Todo),
  projectIdFilter: Some("proj-1"),
  tagFilter: Some("focus"),
  dateFrom: None,
  dateTo: None,
  search: "alpha",
}

type mockServer = {
  files: Map.t<string, (string, string)>,
  collections: Set.t<string>,
  requests: array<WebDAVProvider.httpRequest>,
  mutable etagCounter: int,
}

let makeMockServer = (): mockServer => {
  files: Map.make(),
  collections: Set.make(),
  requests: [],
  etagCounter: 0,
}

let urlToPath = (url: string): string => {
  let schemeEnd = String.indexOf(url, "://")
  let afterScheme = schemeEnd >= 0 ? String.slice(url, ~start=schemeEnd + 3) : url
  let slashIdx = String.indexOf(afterScheme, "/")
  slashIdx >= 0 ? String.slice(afterScheme, ~start=slashIdx) : "/"
}

let nextEtag = (srv: mockServer): string => {
  srv.etagCounter = srv.etagCounter + 1
  `"etag-${Int.toString(srv.etagCounter)}"`
}

let makeTransport = (srv: mockServer): WebDAVProvider.transport => async req => {
  Array.push(srv.requests, req)
  let path = urlToPath(req.url)

  switch req.method {
  | PROPFIND => Ok({status: 207, headers: Dict.make(), body: "<multistatus/>"})
  | MKCOL =>
    Set.add(srv.collections, path)
    Ok({status: 201, headers: Dict.make(), body: ""})
  | HEAD =>
    switch Map.get(srv.files, path) {
    | None => Ok({status: 404, headers: Dict.make(), body: ""})
    | Some((_, etag)) =>
      let h = Dict.make()
      Dict.set(h, "etag", etag)
      Ok({status: 200, headers: h, body: ""})
    }
  | GET =>
    switch Map.get(srv.files, path) {
    | None => Ok({status: 404, headers: Dict.make(), body: ""})
    | Some((body, etag)) =>
      let h = Dict.make()
      Dict.set(h, "etag", etag)
      Ok({status: 200, headers: h, body})
    }
  | PUT =>
    let ifMatch = Dict.get(req.headers, "If-Match")
    let ifNoneMatch = Dict.get(req.headers, "If-None-Match")
    let existing = Map.get(srv.files, path)
    let preconditionOk = switch (ifMatch, ifNoneMatch, existing) {
    | (Some(expected), _, Some((_, actual))) => expected == actual
    | (Some(_), _, None) => false
    | (None, Some("*"), Some(_)) => false
    | (None, Some("*"), None) => true
    | _ => true
    }
    if !preconditionOk {
      let h = Dict.make()
      switch existing {
      | Some((_, actual)) => Dict.set(h, "etag", actual)
      | None => ()
      }
      Ok({status: 412, headers: h, body: "Precondition Failed"})
    } else {
      let newTag = nextEtag(srv)
      let body = req.body->Option.getOr("")
      Map.set(srv.files, path, (body, newTag))
      let h = Dict.make()
      Dict.set(h, "etag", newTag)
      Ok({status: Option.isSome(existing) ? 204 : 201, headers: h, body: ""})
    }
  }
}

let openFresh = async (dbName: string, devUuid: string): (Storage.t, DeviceId.t) => {
  let _ = await IndexedDB.deleteDatabase(dbName)
  let store = (await Storage.openStore(~dbName))->Result.getOrThrow
  let dev =
    (await SyncStorage.ensureLocalDevice(
      store,
      ~displayName=`Dev-${String.slice(devUuid, ~start=0, ~end=4)}`,
      ~generateUuid=() => devUuid,
      ~now=1700000000000.0,
    ))->Result.getOrThrow
  (store, dev.id)
}

let makeWebdavProvider = (
  ~id: string,
  ~name: string,
  ~encrypted: bool=true,
): SyncSettings.providerConfig =>
  SyncSettings.defaultProviderConfig(
    ~id,
    ~name,
    ~kind=SyncProvider.WebDAVKind,
    ~baseUrl="https://dav.example.test",
    ~username="alice",
    ~password="secret-password",
    ~rootPath="/takt",
    ~encrypted,
  )

let makeCfg = (~providerId: string): WebDAVProvider.webdavConfig => {
  providerId,
  baseUrl: "https://dav.example.test",
  username: "alice",
  password: "secret-password",
  rootPath: "/takt",
  requireHttps: true,
  allowInsecureHttpForTests: false,
  conditionalUpdateFallback: WebDAVProvider.AbortOnMissingEtag,
}

let makeRemoteOp = (
  ~deviceId: DeviceId.t,
  ~sequence: int,
  ~causalContext: versionVector,
  ~payload: operationPayload,
  ~timestamp: float,
): journalOperation => {
  id: OperationId.make(~deviceId, ~sequence)->Result.getOrThrow,
  deviceId,
  sequence,
  protocolVersion: currentProtocolVersion,
  schemaVersion: currentSyncSchemaVersion,
  timestamp,
  causalContext,
  payload,
  unknownFields: None,
}

let flipEnvelopeCiphertext = (raw: string): string =>
  switch JSON.Decode.object(JSON.parseOrThrow(raw)) {
  | None => raw
  | Some(obj) =>
    switch Dict.get(obj, "ciphertextBase64") {
    | Some(v) =>
      switch JSON.Decode.string(v) {
      | Some(s) =>
        Dict.set(obj, "ciphertextBase64", JSON.Encode.string(flipFirstBase64Char(s)))
        JSON.stringify(JSON.Encode.object(obj))
      | None => raw
      }
    | None => raw
    }
  }

let flipBackupEnvelopeCiphertext = (raw: string): string =>
  switch JSON.Decode.object(JSON.parseOrThrow(raw)) {
  | None => raw
  | Some(obj) =>
    switch Dict.get(obj, "envelope") {
    | Some(envJson) =>
      let flippedEnv = flipEnvelopeCiphertext(JSON.stringify(envJson))
      Dict.set(obj, "envelope", JSON.parseOrThrow(flippedEnv))
      JSON.stringify(JSON.Encode.object(obj))
    | None => raw
    }
  }

let run = async () => {
  passed := 0
  failed := 0

  // 1. Provider CRUD, primary selection, auto-sync, device rename, status, humanized errors
  let (s1, dev1) = await openFresh("yatl_p6_settings", devAUuid)
  let webdav = makeWebdavProvider(~id="webdav-1", ~name="Primary WebDAV")
  let planned =
    SyncSettings.defaultProviderConfig(
      ~id="localhost-1",
      ~name="Localhost",
      ~kind=SyncProvider.LocalhostKind,
    )
  let add1 = await SyncSettings.addProvider(s1, webdav)
  let add2 = await SyncSettings.addProvider(s1, planned)
  let duplicateAdd = await SyncSettings.addProvider(s1, webdav)
  let providersAfterAdd = (await SyncSettings.loadProviders(s1))->Result.getOr([])
  let primaryAfterAdd = (await SyncSettings.loadPrimaryProviderId(s1))->Result.getOr(None)
  let setPrimary = await SyncSettings.setPrimaryProvider(s1, ~providerId="localhost-1")
  let primaryAfterSet = (await SyncSettings.loadPrimaryProviderId(s1))->Result.getOr(None)
  let disable = await SyncSettings.setProviderEnabled(s1, ~providerId="localhost-1", ~enabled=false)
  let disabledProvider = (await SyncSettings.loadProviders(s1))->Result.getOr([])->Array.find(p => p.id == "localhost-1")
  let remove = await SyncSettings.removeProvider(s1, ~providerId="localhost-1")
  let providersAfterRemove = (await SyncSettings.loadProviders(s1))->Result.getOr([])
  let primaryAfterRemove = (await SyncSettings.loadPrimaryProviderId(s1))->Result.getOr(None)
  let autoSave = await SyncSettings.saveAutoSyncEnabled(s1, true)
  let autoLoaded = (await SyncSettings.loadAutoSyncEnabled(s1))->Result.getOr(false)

  assertTrue(
    "Sync provider CRUD persists add/edit/enable/disable/remove and auto-selects primary",
    Result.isOk(add1) &&
    Result.isOk(add2) &&
    Result.isError(duplicateAdd) &&
    Array.length(providersAfterAdd) == 2 &&
    primaryAfterAdd == Some("webdav-1") &&
    Result.isOk(setPrimary) &&
    primaryAfterSet == Some("localhost-1") &&
    Result.isOk(disable) &&
    disabledProvider->Option.mapOr(false, p => !p.enabled) &&
    Result.isOk(remove) &&
    Array.length(providersAfterRemove) == 1 &&
    (providersAfterRemove->Array.get(0))->Option.mapOr("", p => p.id) == "webdav-1" &&
    primaryAfterRemove == Some("webdav-1") &&
    Result.isOk(autoSave) &&
    autoLoaded,
    "provider CRUD/primary/auto-sync mismatch",
  )

  let devBefore = (await SyncSettings.loadLocalDevice(s1))->Result.getOr(None)
  let renamed = await SyncSettings.renameLocalDevice(
    s1,
    ~deviceId=dev1,
    ~displayName="Kitchen Laptop",
    ~now=1700000001000.0,
  )
  let devAfter = (await SyncSettings.loadLocalDevice(s1))->Result.getOr(None)
  let listedDevices = (await SyncSettings.listDevices(s1))->Result.getOr([])
  let emptyRename = await SyncSettings.renameLocalDevice(
    s1,
    ~deviceId=dev1,
    ~displayName="   ",
    ~now=1700000002000.0,
  )
  assertTrue(
    "Renaming the local device changes only displayName and never its DeviceId",
    switch (devBefore, renamed, devAfter, listedDevices) {
    | (Some(before), Ok(updated), Some(after), devices) =>
      DeviceId.equals(before.id, after.id) &&
      DeviceId.equals(before.id, dev1) &&
      before.displayName != "Kitchen Laptop" &&
      after.displayName == "Kitchen Laptop" &&
      updated.displayName == "Kitchen Laptop" &&
      DeviceId.equals(updated.id, dev1) &&
      devices->Array.some(d => DeviceId.equals(d.id, dev1) && d.displayName == "Kitchen Laptop")
    | _ => false
    } &&
    Result.isError(emptyRename),
    "device rename or DeviceId stability failed",
  )

  let eng1 = (await SyncEngine.hydrate(s1, ~deviceId=dev1))->Result.getOrThrow
  let _ = await SyncEngine.appendLocalOperation(
    eng1,
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "status-t1",
      data: Codecs.encodeTask(makeTask(~id="status-t1", ~title="Status task")),
      position: Some("V"),
      containerKey: Some("date:2026-12-20"),
    }),
    ~timestamp=1700000003000.0,
  )
  let pendingAfterOp = (await SyncSettings.pendingOperationCount(s1))->Result.getOr(-1)
  let status1 = await SyncSettings.statusSnapshot(s1)
  let humanized =
    [
      ("Network error: Failed to fetch", "network problem"),
      ("Authentication failed: bad credentials", "authentication failed"),
      ("Remote manifest changed (expected ETag \"a\", got \"b\").", "412 conflict"),
      ("Storage quota exceeded: full", "storage quota"),
      ("Invalid passphrase or key material.", "wrong passphrase"),
      ("Unsupported remote protocol version 9 (max supported 1).", "unsupported sync protocol"),
      ("Vault is locked. Enter your passphrase to sync.", "vault is locked"),
    ]
  assertTrue(
    "Status snapshot reports pending ops, provider state, and humanizeError maps all failure classes",
    pendingAfterOp == 1 &&
    switch status1 {
    | Ok(st) =>
      st.connectionStatus == "Ready (not synced yet)" &&
      st.pendingOperations == 1 &&
      st.openConflicts == 0 &&
      st.totalProviders == 1 &&
      st.enabledProviders == 1 &&
      st.providerName == Some("Primary WebDAV") &&
      Option.isNone(st.lastSuccessfulSync) &&
      Option.isNone(st.lastError)
    | Error(_) => false
    } &&
    humanized->Array.every(((raw, needle)) => containsIgnoreCase(SyncSettings.humanizeError(raw), needle)) &&
    SyncSettings.providerKindAvailable(SyncProvider.WebDAVKind) &&
    !SyncSettings.providerKindAvailable(SyncProvider.LocalhostKind) &&
    !SyncSettings.providerKindAvailable(SyncProvider.RemoteHttpKind),
    "status snapshot or humanizeError mapping mismatch",
  )
  Storage.close(s1)

  // 2. Vault lifecycle: setup, unlock, passphrase change (DEK re-wrap), recovery key
  let (s2, _) = await openFresh("yatl_p6_vault", devBUuid)
  let setupRes = await SyncSettings.setupVault(
    s2,
    ~passphrase="initial-pass",
    ~keyId="vault-dek-1",
    ~kdfAlgorithm=fastKdf,
  )
  let unlockWrong = await SyncSettings.unlockVault(s2, ~passphrase="wrong-pass")
  let unlockRight = await SyncSettings.unlockVault(s2, ~passphrase="initial-pass")
  let changeWrong = await SyncSettings.changePassphrase(
    s2,
    ~oldPassphrase="wrong-pass",
    ~newPassphrase="new-pass",
    ~newWrapKeyId="wrap-slot-2",
    ~kdfAlgorithm=fastKdf,
  )
  let changeOk = await SyncSettings.changePassphrase(
    s2,
    ~oldPassphrase="initial-pass",
    ~newPassphrase="new-pass",
    ~newWrapKeyId="wrap-slot-2",
    ~kdfAlgorithm=fastKdf,
  )
  let unlockOldAfterChange = await SyncSettings.unlockVault(s2, ~passphrase="initial-pass")
  let unlockNewAfterChange = await SyncSettings.unlockVault(s2, ~passphrase="new-pass")
  let vaultAfterChange = (await SyncSettings.loadVault(s2))->Result.getOr(None)

  let encAfterChange = switch unlockNewAfterChange {
  | Ok(e) => Some(e)
  | Error(_) => None
  }
  let recoveryRes = switch encAfterChange {
  | Some(enc) =>
    await SyncSettings.generateRecoveryKey(
      s2,
      ~encryption=enc,
      ~recoveryKeyId="rec-1",
      ~now=1700000010000.0,
    )
  | None => Error("missing unlocked encryption")
  }
  let recoveryBundle = switch recoveryRes {
  | Ok(rk) =>
    let dekKeyId = switch encAfterChange {
    | Some(enc) => enc.keyId
    | None => ""
    }
    SyncSettings.exportRecoveryKeyBundle(rk, ~dekKeyId)
  | Error(_) => ""
  }
  let importedRecovery = SyncSettings.importRecoveryKeyBundle(recoveryBundle)
  let (s3, _) = await openFresh("yatl_p6_vault_recovered", devCUuid)
  let recoverRes = await SyncSettings.recoverVaultFromBundle(
    s3,
    ~rawBundle=recoveryBundle,
    ~newPassphrase="recovered-pass",
    ~newWrapKeyId="wrap-recovered",
    ~kdfAlgorithm=fastKdf,
  )
  let unlockRecovered = await SyncSettings.unlockVault(s3, ~passphrase="recovered-pass")
  let badRecovery = await SyncSettings.recoverVaultFromBundle(
    s3,
    ~rawBundle="not json",
    ~newPassphrase="recovered-pass",
    ~newWrapKeyId="wrap-bad",
    ~kdfAlgorithm=fastKdf,
  )

  assertTrue(
    "Vault setup/unlock/change passphrase re-wraps DEK with stable envelope keyId and rejects wrong passphrases",
    Result.isOk(setupRes) &&
    Result.isError(unlockWrong) &&
    switch (unlockRight, changeWrong, changeOk, unlockOldAfterChange, unlockNewAfterChange, vaultAfterChange) {
    | (Ok(enc1), Error(_), Ok(updated), Error(_), Ok(enc2), Some(vault)) =>
      enc1.keyId == "vault-dek-1" &&
      enc2.keyId == "vault-dek-1" &&
      enc2.dek == enc1.dek &&
      updated.keyId == "vault-dek-1" &&
      updated.wrappedKey.keyId == "wrap-slot-2" &&
      vault.keyId == "vault-dek-1" &&
      vault.wrappedKey.keyId == "wrap-slot-2" &&
      Option.isNone(vault.recovery)
    | _ => false
    },
    "vault passphrase lifecycle mismatch",
  )

  assertTrue(
    "Recovery key bundle restores the exact DEK under a new passphrase with stable keyId and rejects bad bundles",
    switch (recoveryRes, importedRecovery, recoverRes, unlockRecovered) {
    | (Ok(rk), Ok((imported, dekKeyId)), Ok((vault, enc)), Ok(enc2)) =>
      dekKeyId == "vault-dek-1" &&
      imported.descriptor.keyId == "rec-1" &&
      rk.descriptor.keyId == "rec-1" &&
      vault.keyId == "vault-dek-1" &&
      vault.wrappedKey.keyId == "wrap-recovered" &&
      enc.keyId == "vault-dek-1" &&
      enc2.keyId == "vault-dek-1" &&
      enc2.dek == enc.dek &&
      switch (vault.recovery, encAfterChange) {
      | (Some(desc), Some(original)) =>
        desc.keyId == "rec-1" && enc.dek == original.dek
      | _ => false
      }
    | _ => false
    } &&
    Result.isError(badRecovery),
    "recovery key lifecycle mismatch",
  )
  Storage.close(s2)
  Storage.close(s3)

  // 3. Encrypted manifest round-trip through WebDAVProvider + SyncCoordinator
  let srvManifest = makeMockServer()
  let transportManifest = makeTransport(srvManifest)
  let (sMA, devMA) = await openFresh("yatl_p6_manifest_a", devAUuid)
  // Create a vault-backed DEK for this test.
  let _ = await SyncSettings.setupVault(
    sMA,
    ~passphrase="manifest-pass",
    ~keyId="manifest-dek",
    ~kdfAlgorithm=fastKdf,
  )
  let manifestEnc = (await SyncSettings.unlockVault(sMA, ~passphrase="manifest-pass"))->Result.getOrThrow
  let engMA = (await SyncEngine.hydrate(sMA, ~deviceId=devMA))->Result.getOrThrow
  let _ = await SyncEngine.appendLocalOperation(
    engMA,
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "t-enc-manifest",
      data: Codecs.encodeTask(makeTask(~id="t-enc-manifest", ~title="Encrypted manifest secret task")),
      position: Some("V"),
      containerKey: Some("date:2026-12-20"),
    }),
    ~timestamp=20000.0,
  )
  let davMA = WebDAVProvider.create(
    ~config=makeCfg(~providerId="webdav-manifest"),
    ~transport=transportManifest,
    ~encryption=Some(manifestEnc),
  )->Result.getOrThrow
  let coordMA = SyncCoordinator.create(engMA)
  SyncCoordinator.registerProvider(coordMA, WebDAVProvider.asAdapter(davMA))
  let syncMA = await SyncCoordinator.syncProvider(
    coordMA,
    ~providerId="webdav-manifest",
    ~now=20010.0,
    ~encryption=Some(manifestEnc),
  )
  let manifestRawAfterMA = switch Map.get(srvManifest.files, "/takt/manifest.enc") {
  | Some((raw, _)) => raw
  | None => ""
  }
  let plainDecodeAttempt = SyncProvider.decodeManifest(manifestRawAfterMA)
  let encryptedManifestDecode = await SyncProvider.decodeEncryptedManifest(
    ~dek=manifestEnc.dek,
    ~raw=manifestRawAfterMA,
  )
  let wrongDek = (await SyncCrypto.generateDek())->Result.getOrThrow
  let wrongDekManifestDecode = await SyncProvider.decodeEncryptedManifest(
    ~dek=wrongDek,
    ~raw=manifestRawAfterMA,
  )
  let batchBlobRaw = ref("")
  srvManifest.files->Map.forEachWithKey((value, key) => {
    let (body, _) = value
    if (
      batchBlobRaw.contents == "" &&
      String.startsWith(key, `/takt/operations/${DeviceId.toString(devMA)}/`) &&
      String.endsWith(key, ".enc")
    ) {
      batchBlobRaw := body
    }
  })
  let batchBlobRaw = batchBlobRaw.contents
  let (sMB, devMB) = await openFresh("yatl_p6_manifest_b", devBUuid)
  let engMB = (await SyncEngine.hydrate(sMB, ~deviceId=devMB))->Result.getOrThrow
  let davMB = WebDAVProvider.create(
    ~config=makeCfg(~providerId="webdav-manifest"),
    ~transport=transportManifest,
    ~encryption=Some(manifestEnc),
  )->Result.getOrThrow
  let coordMB = SyncCoordinator.create(engMB)
  SyncCoordinator.registerProvider(coordMB, WebDAVProvider.asAdapter(davMB))
  let syncMB = await SyncCoordinator.syncProvider(
    coordMB,
    ~providerId="webdav-manifest",
    ~now=20020.0,
    ~encryption=Some(manifestEnc),
  )
  let manifestRawAfterMB = switch Map.get(srvManifest.files, "/takt/manifest.enc") {
  | Some((raw, _)) => raw
  | None => ""
  }
  assertTrue(
    "Encrypted manifest round-trips through WebDAVProvider + SyncCoordinator without exposing manifest or task plaintext",
    Result.isOk(syncMA) &&
    switch syncMA {
    | Ok(out) => out.pushedBatches == 1 && out.pushedOperations == 1
    | Error(_) => false
    } &&
    Result.isError(plainDecodeAttempt) &&
    switch encryptedManifestDecode {
    | Ok(m) =>
      m.encryptionKeyId == Some("manifest-dek") &&
      Array.length(m.batches) == 1 &&
      m.protocolVersion == currentProtocolVersion &&
      m.schemaVersion == currentSyncSchemaVersion
    | Error(_) => false
    } &&
    Result.isError(wrongDekManifestDecode) &&
    !String.includes(manifestRawAfterMA, "Encrypted manifest secret task") &&
    !String.includes(manifestRawAfterMA, "\"batches\"") &&
    String.length(batchBlobRaw) > 0 &&
    !String.includes(batchBlobRaw, "Encrypted manifest secret task") &&
    !String.includes(batchBlobRaw, "t-enc-manifest") &&
    switch syncMB {
    | Ok(out) => out.pulledBatches == 1 && out.pushedBatches == 0 && out.pulledReport.applied == 1
    | Error(_) => false
    } &&
    Map.get(engMB.replayState.tasks, "t-enc-manifest")->Option.mapOr("", t => t.title) ==
      "Encrypted manifest secret task" &&
    manifestRawAfterMA == manifestRawAfterMB,
    "encrypted manifest round-trip mismatch",
  )
  Storage.close(sMA)
  Storage.close(sMB)

  // 4. SyncSettings.syncNow end-to-end, wrong passphrase & tampered manifest safety
  let srvSync = makeMockServer()
  let transportSync = makeTransport(srvSync)
  let (sSA, devSA) = await openFresh("yatl_p6_sync_a", devAUuid)
  let _ = await SyncSettings.setupVault(
    sSA,
    ~passphrase="sync-pass",
    ~keyId="vault-dek-sync",
    ~kdfAlgorithm=fastKdf,
  )
  let encSA = (await SyncSettings.unlockVault(sSA, ~passphrase="sync-pass"))->Result.getOrThrow
  let providerSync = makeWebdavProvider(~id="webdav-sync", ~name="WebDAV Sync")
  let _ = await SyncSettings.addProvider(sSA, providerSync)
  let connectionTest = await SyncSettings.testProviderConnection(
    sSA,
    ~providerId="webdav-sync",
    ~transport=Some(transportSync),
  )
  let engSA = (await SyncEngine.hydrate(sSA, ~deviceId=devSA))->Result.getOrThrow
  let _ = await SyncEngine.appendLocalOperation(
    engSA,
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "t-sync",
      data: Codecs.encodeTask(makeTask(~id="t-sync", ~title="Sync now secret task")),
      position: Some("V"),
      containerKey: Some("date:2026-12-20"),
    }),
    ~timestamp=30000.0,
  )
  let _ = await SyncSettings.materializeWorkspace(sSA)
  let syncNowA = await SyncSettings.syncNow(
    sSA,
    ~deviceId=devSA,
    ~now=30010.0,
    ~encryption=Some(encSA),
    ~transport=Some(transportSync),
  )
  let statusAfterA = await SyncSettings.statusSnapshot(sSA)
  let manifestRawSync = switch Map.get(srvSync.files, "/takt/manifest.enc") {
  | Some((raw, _)) => raw
  | None => ""
  }
  let manifestDecodeSync = await SyncProvider.decodeEncryptedManifest(
    ~dek=encSA.dek,
    ~raw=manifestRawSync,
  )

  let (sSB, devSB) = await openFresh("yatl_p6_sync_b", devBUuid)
  let vaultFromA = (await SyncSettings.loadVault(sSA))->Result.getOr(None)
  let _ = switch vaultFromA {
  | Some(v) => await SyncSettings.saveVault(sSB, v)
  | None => Error(Storage.ReadFailed("vault missing"))
  }
  let _ = await SyncSettings.addProvider(sSB, providerSync)
  let encSB = (await SyncSettings.unlockVault(sSB, ~passphrase="sync-pass"))->Result.getOrThrow
  let syncNowB = await SyncSettings.syncNow(
    sSB,
    ~deviceId=devSB,
    ~now=30020.0,
    ~encryption=Some(encSB),
    ~transport=Some(transportSync),
  )
  let bWorkspaceTasks = switch (await Storage.loadFullWorkspace(sSB))->Result.getOr(
    ([], [], [], [], [], []),
  ) {
  | (_, tasks, _, _, _, _) => tasks
  }
  let statusAfterB = await SyncSettings.statusSnapshot(sSB)

  assertTrue(
    "Manual syncNow pushes/pulls encrypted manifest and materializes workspace with live status",
    connectionTest == Ok("Connection successful.") &&
    switch syncNowA {
    | Ok(r) =>
      r.pushedBatches == 1 &&
      r.pushedOperations == 1 &&
      r.pendingOperations == 0 &&
      r.openConflicts == 0 &&
      r.lastSuccessfulSync == Some(30010.0)
    | Error(_) => false
    } &&
    switch manifestDecodeSync {
    | Ok(m) => m.encryptionKeyId == Some("vault-dek-sync") && Array.length(m.batches) == 1
    | Error(_) => false
    } &&
    !String.includes(manifestRawSync, "Sync now secret task") &&
    switch statusAfterA {
    | Ok(st) =>
      st.connectionStatus == "Idle (ready)" &&
      st.lastSuccessfulSync == Some(30010.0) &&
      st.pendingOperations == 0
    | Error(_) => false
    } &&
    switch syncNowB {
    | Ok(r) =>
      r.pulledBatches == 1 &&
      r.pushedBatches == 0 &&
      r.pendingOperations == 0 &&
      r.openConflicts == 0 &&
      r.lastSuccessfulSync == Some(30020.0)
    | Error(_) => false
    } &&
    bWorkspaceTasks->Array.some(t => t.id == "t-sync" && t.title == "Sync now secret task") &&
    switch statusAfterB {
    | Ok(st) =>
      st.connectionStatus == "Idle (ready)" &&
      st.lastSuccessfulSync == Some(30020.0) &&
      st.pendingOperations == 0
    | Error(_) => false
    },
    "syncNow end-to-end mismatch",
  )

  // Wrong passphrase fails before any state mutation.
  let wrongPassSync = await SyncSettings.syncNow(
    sSA,
    ~deviceId=devSA,
    ~now=30030.0,
    ~passphrase=Some("wrong-pass"),
    ~transport=Some(transportSync),
  )
  let statusAfterWrongPass = await SyncSettings.statusSnapshot(sSA)
  let manifestAfterWrongPass = switch Map.get(srvSync.files, "/takt/manifest.enc") {
  | Some((raw, _)) => raw
  | None => ""
  }
  assertTrue(
    "Wrong passphrase fails cleanly without changing local workspace, status, or remote manifest",
    switch wrongPassSync {
    | Error(msg) => containsIgnoreCase(msg, "invalid passphrase")
    | Ok(_) => false
    } &&
    switch statusAfterWrongPass {
    | Ok(st) =>
      st.lastSuccessfulSync == Some(30010.0) &&
      st.pendingOperations == 0 &&
      st.connectionStatus == "Idle (ready)"
    | Error(_) => false
    } &&
    manifestAfterWrongPass == manifestRawSync,
    "wrong passphrase safety violated",
  )

  // Tampered manifest fails cleanly without corrupting local state; retry succeeds.
  let tamperedManifest = flipEnvelopeCiphertext(manifestRawSync)
  Map.set(srvSync.files, "/takt/manifest.enc", (tamperedManifest, nextEtag(srvSync)))
  let engSB = (await SyncEngine.hydrate(sSB, ~deviceId=devSB))->Result.getOrThrow
  let _ = await SyncEngine.appendLocalOperation(
    engSB,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "t-sync",
      patch: TaskPatch({...emptyTaskPatch, title: Set("B local edit")}),
    }),
    ~timestamp=30040.0,
  )
  let _ = await SyncSettings.materializeWorkspace(sSB)
  let pendingBeforeTamper = (await SyncSettings.pendingOperationCount(sSB))->Result.getOr(-1)
  let tamperedSync = await SyncSettings.syncNow(
    sSB,
    ~deviceId=devSB,
    ~now=30050.0,
    ~encryption=Some(encSB),
    ~transport=Some(transportSync),
  )
  let statusAfterTamper = await SyncSettings.statusSnapshot(sSB)
  let workspaceAfterTamper = switch (await Storage.loadFullWorkspace(sSB))->Result.getOr(
    ([], [], [], [], [], []),
  ) {
  | (_, tasks, _, _, _, _) => tasks
  }
  let pendingAfterTamper = (await SyncSettings.pendingOperationCount(sSB))->Result.getOr(-1)
  let manifestAfterTamper = switch Map.get(srvSync.files, "/takt/manifest.enc") {
  | Some((raw, _)) => raw
  | None => ""
  }
  assertTrue(
    "Tampered manifest fails without wiping local edits or advancing sync state",
    pendingBeforeTamper == 1 &&
    switch tamperedSync {
    | Error(msg) =>
      containsIgnoreCase(msg, "corrupt remote payload") ||
      containsIgnoreCase(msg, "decryption failed")
    | Ok(_) => false
    } &&
    workspaceAfterTamper->Array.some(t => t.id == "t-sync" && t.title == "B local edit") &&
    pendingAfterTamper == 1 &&
    manifestAfterTamper == tamperedManifest &&
    switch statusAfterTamper {
    | Ok(st) =>
      st.connectionStatus == "Error" &&
      st.lastSuccessfulSync == Some(30020.0) &&
      st.pendingOperations == 1 &&
      Option.isSome(st.lastError)
    | Error(_) => false
    },
    "tampered manifest safety violated",
  )

  // Restore original manifest and retry: pending local edit uploads.
  Map.set(srvSync.files, "/takt/manifest.enc", (manifestRawSync, nextEtag(srvSync)))
  let retrySync = await SyncSettings.syncNow(
    sSB,
    ~deviceId=devSB,
    ~now=30060.0,
    ~encryption=Some(encSB),
    ~transport=Some(transportSync),
  )
  let manifestAfterRetry = switch Map.get(srvSync.files, "/takt/manifest.enc") {
  | Some((raw, _)) => raw
  | None => ""
  }
  let decodedAfterRetry = await SyncProvider.decodeEncryptedManifest(
    ~dek=encSB.dek,
    ~raw=manifestAfterRetry,
  )
  assertTrue(
    "Retry after tampered manifest failure uploads pending local edits and clears error status",
    switch retrySync {
    | Ok(r) =>
      r.pushedBatches == 1 &&
      r.pushedOperations == 1 &&
      r.pendingOperations == 0 &&
      r.lastSuccessfulSync == Some(30060.0)
    | Error(_) => false
    } &&
    switch decodedAfterRetry {
    | Ok(m) => Array.length(m.batches) == 2
    | Error(_) => false
    },
    "retry after tampered manifest mismatch",
  )
  Storage.close(sSA)
  Storage.close(sSB)

  // 5. Conflict resolution controller: views, new value, keep remote, keep local
  let (sC, devC) = await openFresh("yatl_p6_conflict", devCUuid)
  let engC = (await SyncEngine.hydrate(sC, ~deviceId=devC))->Result.getOrThrow
  let taskC = makeTask(~id="c-task", ~title="Original title")
  let _ = await SyncEngine.appendLocalOperation(
    engC,
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "c-task",
      data: Codecs.encodeTask(taskC),
      position: Some("V"),
      containerKey: Some("date:2026-12-20"),
    }),
    ~timestamp=40000.0,
  )
  let baseCtx = VersionVector.set(VersionVector.empty(), devC, 1)
  let _ = await SyncEngine.appendLocalOperation(
    engC,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "c-task",
      patch: TaskPatch({
        ...emptyTaskPatch,
        title: Set("Local title"),
        description: Set("Local desc"),
      }),
    }),
    ~timestamp=40001.0,
  )
  let remoteDevC = DeviceId.fromString(devDUuid)->Result.getOrThrow
  let remoteTitleOp = makeRemoteOp(
    ~deviceId=remoteDevC,
    ~sequence=1,
    ~causalContext=baseCtx,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "c-task",
      patch: TaskPatch({...emptyTaskPatch, title: Set("Remote title")}),
    }),
    ~timestamp=40002.0,
  )
  let _ = await SyncEngine.ingestRemoteOperation(engC, remoteTitleOp, ~now=40003.0)
  let _ = await SyncSettings.materializeWorkspace(sC)
  let openBefore = (await SyncSettings.unresolvedConflictCount(sC))->Result.getOr(-1)
  let viewsBefore = (await ConflictResolver.listOpenConflictViews(sC))->Result.getOr([])
  let opsBeforeResolve = Array.length((await SyncStorage.loadAllOperations(sC))->Result.getOr([]))
  let newValueParse = ConflictResolver.parseNewValue(TaskEntity, "status", "Done")
  let badNewValueParse = ConflictResolver.parseNewValue(TaskEntity, "status", "Bogus")

  let firstResolution = switch viewsBefore->Array.get(0) {
  | Some(view) =>
    let res = await ConflictResolver.resolve(
      sC,
      ~deviceId=devC,
      ~conflictId=view.id,
      ~choice=ConflictResolver.NewValue("Resolved title"),
      ~now=40010.0,
    )
    res
  | None => Error("no conflict view")
  }
  let openAfterFirst = (await SyncSettings.unresolvedConflictCount(sC))->Result.getOr(-1)
  let opsAfterFirst = Array.length((await SyncStorage.loadAllOperations(sC))->Result.getOr([]))
  let tasksAfterFirst = switch (await Storage.loadFullWorkspace(sC))->Result.getOr(
    ([], [], [], [], [], []),
  ) {
  | (_, tasks, _, _, _, _) => tasks
  }
  let hydratedAfterFirst = (await SyncEngine.hydrate(sC, ~deviceId=devC))->Result.getOrThrow
  let allConflictsAfterFirst = SyncEngine.getAllConflicts(hydratedAfterFirst)
  assertTrue(
    "Conflict view shows field diff and NewValue resolution emits journaled op, clears open count, and materializes",
    openBefore == 1 &&
    Array.length(viewsBefore) == 1 &&
    switch viewsBefore->Array.get(0) {
    | Some(view) =>
      view.entityKind == TaskEntity &&
      view.entityId == "c-task" &&
      view.field == Some("title") &&
      containsIgnoreCase(view.kindLabel, "title") &&
      Array.length(view.fields) == 1 &&
      ((view.localText == "Local title" && view.remoteText == "Remote title") ||
        (view.localText == "Remote title" && view.remoteText == "Local title"))
    | None => false
    } &&
    Result.isOk(newValueParse) &&
    Result.isError(badNewValueParse) &&
    switch firstResolution {
    | Ok(res) => res.conflictId == (viewsBefore->Array.get(0)->Option.mapOr("", v => v.id)) &&
      String.length(res.operationId) > 0 &&
      res.remainingOpenConflicts == 0
    | Error(_) => false
    } &&
    openAfterFirst == 0 &&
    opsAfterFirst == opsBeforeResolve + 1 &&
    tasksAfterFirst->Array.some(t => t.id == "c-task" && t.title == "Resolved title") &&
    Array.length(allConflictsAfterFirst) == 1 &&
    (allConflictsAfterFirst->Array.get(0))->Option.mapOr(false, c => c.status == Resolved),
    "conflict NewValue resolution mismatch",
  )

  // Second conflict on description -> KeepRemote
  let engC2 = (await SyncEngine.hydrate(sC, ~deviceId=devC))->Result.getOrThrow
  let _ = await SyncEngine.appendLocalOperation(
    engC2,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "c-task",
      patch: TaskPatch({...emptyTaskPatch, description: Set("Local desc 2")}),
    }),
    ~timestamp=40020.0,
  )
  let remoteDescOp = makeRemoteOp(
    ~deviceId=remoteDevC,
    ~sequence=2,
    ~causalContext=VersionVector.set(baseCtx, remoteDevC, 1),
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "c-task",
      patch: TaskPatch({...emptyTaskPatch, description: Set("Remote desc 2")}),
    }),
    ~timestamp=40021.0,
  )
  let _ = await SyncEngine.ingestRemoteOperation(engC2, remoteDescOp, ~now=40022.0)
  let descViews = (await ConflictResolver.listOpenConflictViews(sC))->Result.getOr([])
  let descResolution = switch descViews->Array.find(v => v.field == Some("description")) {
  | Some(view) =>
    let res = await ConflictResolver.resolve(
      sC,
      ~deviceId=devC,
      ~conflictId=view.id,
      ~choice=ConflictResolver.KeepRemote,
      ~now=40030.0,
    )
    res
  | None => Error("no description conflict view")
  }
  let tasksAfterSecond = switch (await Storage.loadFullWorkspace(sC))->Result.getOr(
    ([], [], [], [], [], []),
  ) {
  | (_, tasks, _, _, _, _) => tasks
  }
  assertTrue(
    "KeepRemote resolution updates materialized description and clears open conflicts",
    switch descResolution {
    | Ok(res) => res.remainingOpenConflicts == 0
    | Error(_) => false
    } &&
    tasksAfterSecond->Array.some(t => t.id == "c-task" && t.description == "Remote desc 2") &&
    (await SyncSettings.unresolvedConflictCount(sC))->Result.getOr(-1) == 0,
    "conflict KeepRemote resolution mismatch",
  )

  // Third conflict on priority -> KeepLocal
  let engC3 = (await SyncEngine.hydrate(sC, ~deviceId=devC))->Result.getOrThrow
  let _ = await SyncEngine.appendLocalOperation(
    engC3,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "c-task",
      patch: TaskPatch({...emptyTaskPatch, priority: Set(Types.High)}),
    }),
    ~timestamp=40040.0,
  )
  let remotePriorityOp = makeRemoteOp(
    ~deviceId=remoteDevC,
    ~sequence=3,
    ~causalContext=VersionVector.set(baseCtx, remoteDevC, 2),
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "c-task",
      patch: TaskPatch({...emptyTaskPatch, priority: Set(Types.Low)}),
    }),
    ~timestamp=40041.0,
  )
  let _ = await SyncEngine.ingestRemoteOperation(engC3, remotePriorityOp, ~now=40042.0)
  let priorityViews = (await ConflictResolver.listOpenConflictViews(sC))->Result.getOr([])
  let priorityResolution = switch priorityViews->Array.find(v => v.field == Some("priority")) {
  | Some(view) =>
    let res = await ConflictResolver.resolve(
      sC,
      ~deviceId=devC,
      ~conflictId=view.id,
      ~choice=ConflictResolver.KeepLocal,
      ~now=40050.0,
    )
    res
  | None => Error("no priority conflict view")
  }
  let tasksAfterThird = switch (await Storage.loadFullWorkspace(sC))->Result.getOr(
    ([], [], [], [], [], []),
  ) {
  | (_, tasks, _, _, _, _) => tasks
  }
  assertTrue(
    "KeepLocal resolution keeps local priority and clears open conflicts",
    switch priorityResolution {
    | Ok(res) => res.remainingOpenConflicts == 0
    | Error(_) => false
    } &&
    tasksAfterThird->Array.some(t => t.id == "c-task" && t.priority == Types.High) &&
    (await SyncSettings.unresolvedConflictCount(sC))->Result.getOr(-1) == 0,
    "conflict KeepLocal resolution mismatch",
  )
  Storage.close(sC)

  // 6. Encrypted backup export & restore onto fresh IndexedDB
  let (sBackupSrc, _) = await openFresh("yatl_p6_backup_src", devAUuid)
  let projects = [makeProject(~id="proj-1", ~name="Backup Project")]
  let tasks = [
    makeTask(~id="task-1", ~title="Secret backup title", ~projectId=Some("proj-1"), ~sortOrder=0),
    makeTask(~id="task-2", ~title="Backup task two", ~projectId=Some("proj-1"), ~sortOrder=1),
  ]
  let plans = [makePlan(~id="plan-1", ~name="Backup Plan")]
  let dependencies = [makeDependency(~id="dep-1", ~pred="task-1", ~succ="task-2")]
  let workSessions = [makeWorkSession(~id="ws-1", ~taskId="task-1")]
  let events = [makeActivityEvent(~id="ev-1", ~entityId="task-1")]
  let _ = await Storage.replaceFullWorkspace(
    sBackupSrc,
    ~projects,
    ~tasks,
    ~plans,
    ~dependencies,
    ~workSessions,
    ~events,
  )
  let _ = await Storage.saveSavedViews(sBackupSrc, [sampleSavedView])
  let _ = await Storage.saveTheme(sBackupSrc, "dark")
  let _ = await Storage.saveCalendarSystem(sBackupSrc, "jalali")
  let _ = await SyncSettings.setupVault(
    sBackupSrc,
    ~passphrase="backup-pass",
    ~keyId="vault-dek-backup",
    ~kdfAlgorithm=fastKdf,
  )
  let encBackup = (await SyncSettings.unlockVault(sBackupSrc, ~passphrase="backup-pass"))->Result.getOrThrow
  let exportRes = await SyncBackup.exportEncryptedBackup(
    sBackupSrc,
    ~encryption=encBackup,
    ~now=50000.0,
  )
  let bundleRaw = switch exportRes {
  | Ok(raw) => raw
  | Error(_) => ""
  }
  let bundleMetaOk = switch JSON.Decode.object(JSON.parseOrThrow(bundleRaw)) {
  | None => false
  | Some(obj) =>
    Codecs.getString(obj, "app") == Ok("yatl") &&
    Codecs.getString(obj, "kind") == Ok("encrypted-backup") &&
    Codecs.getInt(obj, "bundleVersion") == Ok(1) &&
    Codecs.getFloat(obj, "exportedAt") == Ok(50000.0) &&
    Option.isSome(Dict.get(obj, "vault")) &&
    Option.isSome(Dict.get(obj, "envelope"))
  }

  let (sBackupFresh, devFresh) = await openFresh("yatl_p6_backup_fresh", devBUuid)
  let restoreRes = await SyncBackup.restoreEncryptedBackup(
    sBackupFresh,
    ~rawBundle=bundleRaw,
    ~passphrase="backup-pass",
    ~now=50010.0,
    ~generateUuid=() => DeviceId.toString(devFresh),
  )
  let freshWorkspace = (await Storage.loadFullWorkspace(sBackupFresh))->Result.getOr(
    ([], [], [], [], [], []),
  )
  let freshViews = (await Storage.loadSavedViews(sBackupFresh))->Result.getOr([])
  let freshTheme = (await Storage.loadTheme(sBackupFresh))->Result.getOr(None)
  let freshCalendar = (await Storage.loadCalendarSystem(sBackupFresh))->Result.getOr(None)
  let freshVault = (await SyncSettings.loadVault(sBackupFresh))->Result.getOr(None)
  let freshUnlock = await SyncSettings.unlockVault(sBackupFresh, ~passphrase="backup-pass")
  let freshOps = (await SyncStorage.loadAllOperations(sBackupFresh))->Result.getOr([])
  let freshReplay = (await SyncStorage.replayWorkspace(sBackupFresh))->Result.getOrThrow
  let _ = await SyncSettings.materializeWorkspace(sBackupFresh)
  let freshAfterMaterialize = (await Storage.loadFullWorkspace(sBackupFresh))->Result.getOr(
    ([], [], [], [], [], []),
  )
  assertTrue(
    "Encrypted backup export hides plaintext and restores workspace, settings, vault, and journal on a fresh IndexedDB",
    Result.isOk(exportRes) &&
    !String.includes(bundleRaw, "Secret backup title") &&
    !String.includes(bundleRaw, "Backup task two") &&
    bundleMetaOk &&
    switch restoreRes {
    | Ok(summary) =>
      summary.projects == 1 &&
      summary.tasks == 2 &&
      summary.plans == 1 &&
      summary.dependencies == 1 &&
      summary.workSessions == 1 &&
      summary.activityEvents == 1 &&
      summary.savedViews == 1 &&
      summary.vaultRestored
    | Error(_) => false
    } &&
    switch freshWorkspace {
    | (p, t, pl, d, ws, ev) =>
      Array.length(p) == 1 &&
      p->Array.some(x => x.id == "proj-1" && x.name == "Backup Project") &&
      Array.length(t) == 2 &&
      t->Array.some(x => x.id == "task-1" && x.title == "Secret backup title") &&
      t->Array.some(x => x.id == "task-2" && x.title == "Backup task two") &&
      Array.length(pl) == 1 &&
      pl->Array.some(x => x.id == "plan-1" && x.name == "Backup Plan") &&
      Array.length(d) == 1 &&
      d->Array.some(x => x.id == "dep-1" && x.lagDays == 1) &&
      Array.length(ws) == 1 &&
      ws->Array.some(x => x.id == "ws-1" && x.taskId == "task-1") &&
      Array.length(ev) == 1 &&
      ev->Array.some(x => x.id == "ev-1" && x.entityId == "task-1")
    } &&
    Array.length(freshViews) == 1 &&
    (freshViews->Array.get(0))->Option.mapOr("", v => v.id) == "view-1" &&
    freshTheme == Some("dark") &&
    freshCalendar == Some("jalali") &&
    switch (freshVault, freshUnlock) {
    | (Some(vault), Ok(enc)) =>
      vault.keyId == "vault-dek-backup" &&
      enc.keyId == encBackup.keyId &&
      enc.dek == encBackup.dek
    | _ => false
    } &&
    Array.length(freshOps) == 3 &&
    Array.length(SyncJournal.liveTasks(freshReplay)) == 2 &&
    Array.length(SyncJournal.liveProjects(freshReplay)) == 1 &&
    switch freshAfterMaterialize {
    | (_, t, _, _, _, _) =>
      Array.length(t) == 2 &&
      t->Array.some(x => x.id == "task-1" && x.title == "Secret backup title") &&
      t->Array.some(x => x.id == "task-2" && x.title == "Backup task two")
    },
    "encrypted backup restore mismatch",
  )

  // Wrong passphrase & tampered bundle fail before writing to fresh databases.
  let (sBackupWrong, devWrong) = await openFresh("yatl_p6_backup_wrong", devCUuid)
  let wrongRestore = await SyncBackup.restoreEncryptedBackup(
    sBackupWrong,
    ~rawBundle=bundleRaw,
    ~passphrase="wrong-pass",
    ~now=50020.0,
    ~generateUuid=() => DeviceId.toString(devWrong),
  )
  let wrongWorkspace = (await Storage.loadFullWorkspace(sBackupWrong))->Result.getOr(
    ([], [], [], [], [], []),
  )
  let wrongVault = (await SyncSettings.loadVault(sBackupWrong))->Result.getOr(None)
  let tamperedBundle = flipBackupEnvelopeCiphertext(bundleRaw)
  let (sBackupTampered, devTampered) = await openFresh("yatl_p6_backup_tampered", devCUuid)
  let tamperedRestore = await SyncBackup.restoreEncryptedBackup(
    sBackupTampered,
    ~rawBundle=tamperedBundle,
    ~passphrase="backup-pass",
    ~now=50030.0,
    ~generateUuid=() => DeviceId.toString(devTampered),
  )
  let tamperedWorkspace = (await Storage.loadFullWorkspace(sBackupTampered))->Result.getOr(
    ([], [], [], [], [], []),
  )
  assertTrue(
    "Wrong passphrase and tampered encrypted backups fail without writing local state",
    switch wrongRestore {
    | Error(msg) => containsIgnoreCase(msg, "invalid passphrase")
    | Ok(_) => false
    } &&
    switch wrongWorkspace {
    | (_, t, _, _, _, _) => Array.length(t) == 0
    } &&
    Option.isNone(wrongVault) &&
    switch tamperedRestore {
    | Error(msg) =>
      containsIgnoreCase(msg, "decryption failed") || containsIgnoreCase(msg, "corrupt")
    | Ok(_) => false
    } &&
    switch tamperedWorkspace {
    | (_, t, _, _, _, _) => Array.length(t) == 0
    },
    "wrong passphrase/tampered backup safety violated",
  )
  Storage.close(sBackupSrc)
  Storage.close(sBackupFresh)
  Storage.close(sBackupWrong)
  Storage.close(sBackupTampered)

  // 7. Local snapshots: periodic setting, interval gating, checksum verification
  let (sSnap, devSnap) = await openFresh("yatl_p6_snapshots", devAUuid)
  let engSnap = (await SyncEngine.hydrate(sSnap, ~deviceId=devSnap))->Result.getOrThrow
  let _ = await SyncEngine.appendLocalOperation(
    engSnap,
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "snap-t1",
      data: Codecs.encodeTask(makeTask(~id="snap-t1", ~title="Snapshot task")),
      position: Some("V"),
      containerKey: Some("date:2026-12-20"),
    }),
    ~timestamp=60000.0,
  )
  let snapDisabled = await SyncBackup.maybeCreatePeriodicSnapshot(
    sSnap,
    ~id="snap-disabled",
    ~now=60010.0,
    ~minIntervalMs=500.0,
  )
  let _ = await SyncBackup.savePeriodicSnapshotsEnabled(sSnap, true)
  let snap1Res = await SyncBackup.maybeCreatePeriodicSnapshot(
    sSnap,
    ~id="snap-1",
    ~now=60020.0,
    ~minIntervalMs=500.0,
  )
  let snapGated = await SyncBackup.maybeCreatePeriodicSnapshot(
    sSnap,
    ~id="snap-gated",
    ~now=60500.0,
    ~minIntervalMs=500.0,
  )
  let snap2Res = await SyncBackup.maybeCreatePeriodicSnapshot(
    sSnap,
    ~id="snap-2",
    ~now=61000.0,
    ~minIntervalMs=500.0,
  )
  let snapList = (await SyncBackup.listLocalSnapshots(sSnap))->Result.getOr([])
  let _ = await SyncBackup.savePeriodicSnapshotsEnabled(sSnap, false)
  let snapOff = await SyncBackup.maybeCreatePeriodicSnapshot(
    sSnap,
    ~id="snap-off",
    ~now=62000.0,
    ~minIntervalMs=500.0,
  )
  assertTrue(
    "Periodic snapshots respect the setting/interval and produce verifiable snapshots",
    snapDisabled == Ok(None) &&
    switch (snap1Res, snapGated, snap2Res, snapOff) {
    | (Ok(Some(s1)), Ok(None), Ok(Some(s2)), Ok(None)) =>
      s1.id == "snap-1" &&
      s1.createdAt == 60020.0 &&
      s2.id == "snap-2" &&
      s2.createdAt == 61000.0 &&
      switch SyncJournal.verifySnapshot(s1) {
      | Ok(state) =>
        Map.get(state.tasks, "snap-t1")->Option.mapOr("", t => t.title) == "Snapshot task"
      | Error(_) => false
      }
    | _ => false
    } &&
    Array.length(snapList) == 2 &&
    (snapList->Array.get(0))->Option.mapOr("", s => s.id) == "snap-2",
    "periodic snapshot behavior mismatch",
  )
  Storage.close(sSnap)

  {"passed": passed.contents, "failed": failed.contents}
}
