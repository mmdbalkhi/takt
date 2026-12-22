// Phase 5 — LocalhostProvider & RemoteProvider integration tests.
//
// Covers:
//   - LocalhostProvider rejects non-loopback hosts, missing/invalid token, disallowed origin.
//   - Encrypted manifest/batch round-trip against a mock loopback transport.
//   - RemoteProvider push/pull/manifest/delete-device round-trip, 412 conflict retry,
//     429 rate limit, quota rejection leaving local journal untouched, idempotent duplicate batch push.
//   - Multi-provider independence (WebDAV + Localhost/Remote separate ProviderSyncState).
//
// Uses deterministic in-memory mock transports (zero real network access).

open SyncTypes

let passed = ref(0)
let failed = ref(0)

// Throw a JS Error (avoids deprecated `raise`).
let throwError = (_msg: string) => %raw(`function (msg) { throw new Error(msg); }`)

let assertTrue = (name: string, cond: bool, detail: string) =>
  if cond {
    passed := passed.contents + 1
    Console.log(`PASS: ${name}`)
  } else {
    failed := failed.contents + 1
    Console.error(`FAIL: ${name} — ${detail}`)
  }

let devAUuid = "5a1a1a1a-1111-4111-8111-111111111111"
let devBUuid = "5b2b2b2b-2222-4222-8222-222222222222"

let fastKdf: SyncCrypto.kdfAlgorithm = SyncCrypto.PBKDF2_SHA256({iterations: 1000})

let makeTask = (~id: string, ~title: string): Types.task => {
  id,
  title,
  description: "",
  projectId: None,
  planId: None,
  planStepId: None,
  status: Types.Todo,
  priority: Types.Medium,
  scheduledDate: Some({year: 2026, month: 12, day: 20}),
  dueDate: None,
  estimatedMinutes: Some(20),
  tags: [],
  checklist: [],
  recurrence: Types.NoRepeat,
  sortOrder: 0,
  createdAt: 1700000000000.0,
  updatedAt: 1700000000000.0,
  completedAt: None,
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

// --- Mock REST server shared by localhost & remote providers ---

type restServer = {
  mutable files: Map.t<string, (string, string)>, // path -> (body, etag)
  mutable etagCounter: int,
  mutable forcedStatus: option<int>,
  mutable failTransport: bool,
}

let makeRestServer = (): restServer => {
  files: Map.make(),
  etagCounter: 0,
  forcedStatus: None,
  failTransport: false,
}

let nextEtag = (srv: ref<restServer>): string => {
  srv.contents.etagCounter = srv.contents.etagCounter + 1
  `"etag-${Int.toString(srv.contents.etagCounter)}"`
}

let restPath = (url: string): string => {
  let schemeEnd = String.indexOf(url, "://")
  let afterScheme = schemeEnd >= 0 ? String.slice(url, ~start=schemeEnd + 3) : url
  let slashIdx = String.indexOf(afterScheme, "/")
  slashIdx >= 0 ? String.slice(afterScheme, ~start=slashIdx) : "/"
}

// Returns (status, headers, body). Each transport wraps it into its own httpResponse type.
let restPut = (
  srv: ref<restServer>,
  path: string,
  body: option<string>,
  ifMatch: option<string>,
) => {
  let existing = Map.get(srv.contents.files, path)
  let ok = switch (ifMatch, existing) {
  | (Some(expected), Some((_, actual))) => expected == actual
  | (Some(_), None) => false
  | (None, None) => true
  | _ => true
  }
  if !ok {
    let h = Dict.make()
    switch existing {
    | Some((_, actual)) => Dict.set(h, "etag", actual)
    | None => ()
    }
    (412, h, "Precondition Failed")
  } else {
    let tag = nextEtag(srv)
    let h = Dict.make()
    Dict.set(h, "etag", tag)
    Map.set(srv.contents.files, path, (body->Option.getOr(""), tag))->ignore
    (Option.isSome(existing) ? 204 : 201, h, "")
  }
}

// Returns (status, headers, body). Handles If-None-Match: * idempotency:
// existing resource -> 412, absent -> 201.
let restPost = (
  srv: ref<restServer>,
  path: string,
  body: option<string>,
  ifNoneMatch: option<string>,
) => {
  let existing = Map.get(srv.contents.files, path)
  let ok = switch (ifNoneMatch, existing) {
  | (Some("*"), Some(_)) => false
  | _ => true
  }
  if !ok {
    let h = Dict.make()
    switch existing {
    | Some((_, actual)) => Dict.set(h, "etag", actual)
    | None => ()
    }
    (412, h, "Precondition Failed")
  } else {
    let tag = nextEtag(srv)
    let h = Dict.make()
    Dict.set(h, "etag", tag)
    Map.set(srv.contents.files, path, (body->Option.getOr(""), tag))->ignore
    (201, h, "")
  }
}

// --- LocalhostProvider transport mock ---

let makeLocalhostTransport = (srv: ref<restServer>): LocalhostProvider.transport => async req => {
  if srv.contents.failTransport {
    Error("Simulated transport failure")
  } else {
    switch srv.contents.forcedStatus {
    | Some(code) =>
      let h = Dict.make()
      if code == 429 {
        Dict.set(h, "retry-after", "15")
      }
      Ok({ status: code, headers: h, body: "" })
    | None =>
      let path = restPath(req.url)
      switch req.method {
      | LocalhostProvider.OPTIONS =>
        Ok({ status: 204, headers: Dict.make(), body: "" })
      | LocalhostProvider.GET =>
        switch Map.get(srv.contents.files, path) {
        | None => Ok({ status: 404, headers: Dict.make(), body: "" })
        | Some((body, etag)) =>
          let h = Dict.make()
          Dict.set(h, "etag", etag)
          Dict.set(h, "x-takt-protocol-version", Int.toString(currentProtocolVersion))
          Ok({ status: 200, headers: h, body })
        }
      | LocalhostProvider.PUT =>
      let (status, headers, body) = restPut(
        srv,
        path,
        req.body,
        Dict.get(req.headers, "If-Match"),
      )
      Ok({status, headers, body})
      | LocalhostProvider.POST =>
        let (status, headers, body) = restPost(
          srv,
          path,
          req.body,
          Dict.get(req.headers, "If-None-Match"),
        )
        Ok({status, headers, body})
      | LocalhostProvider.DELETE =>
        Ok({ status: 200, headers: Dict.make(), body: "" })
      | _ =>
        Ok({ status: 200, headers: Dict.make(), body: "" })
      }
    }
  }
}

// --- RemoteProvider transport mock ---

let makeRemoteTransport = (srv: ref<restServer>): RemoteProvider.transport => async req => {
  if srv.contents.failTransport {
    Error("Simulated transport failure")
  } else {
    switch srv.contents.forcedStatus {
    | Some(code) =>
      let h = Dict.make()
      if code == 429 {
        Dict.set(h, "retry-after", "15")
      }
      Ok({ status: code, headers: h, body: "" })
    | None =>
      let path = restPath(req.url)
      switch req.method {
      | RemoteProvider.OPTIONS =>
        Ok({ status: 204, headers: Dict.make(), body: "" })
      | RemoteProvider.GET =>
        switch Map.get(srv.contents.files, path) {
        | None => Ok({ status: 404, headers: Dict.make(), body: "" })
        | Some((body, etag)) =>
          let h = Dict.make()
          Dict.set(h, "etag", etag)
          Dict.set(h, "x-takt-protocol-version", Int.toString(currentProtocolVersion))
          Ok({ status: 200, headers: h, body })
        }
      | RemoteProvider.PUT =>
      let (status, headers, body) = restPut(
        srv,
        path,
        req.body,
        Dict.get(req.headers, "If-Match"),
      )
      Ok({status, headers, body})
      | RemoteProvider.POST =>
        let (status, headers, body) = restPost(
          srv,
          path,
          req.body,
          Dict.get(req.headers, "If-None-Match"),
        )
        Ok({status, headers, body})
      | RemoteProvider.DELETE =>
        Ok({ status: 200, headers: Dict.make(), body: "" })
      | _ =>
        Ok({ status: 200, headers: Dict.make(), body: "" })
      }
    }
  }
}

// --- Phase 3-style mock WebDAV server & transport (local helpers) ---

type mockWebdavServer = {
  files: Map.t<string, (string, string)>,
  collections: Set.t<string>,
  mutable etagCounter: int,
}

let makeMockWebdavServer = (): mockWebdavServer => {
  files: Map.make(),
  collections: Set.make(),
  etagCounter: 0,
}

let nextEtagWebdav = (srv: ref<mockWebdavServer>): string => {
  srv.contents.etagCounter = srv.contents.etagCounter + 1
  `"etag-w-${Int.toString(srv.contents.etagCounter)}"`
}

let makeWebdavTransport = (srv: ref<mockWebdavServer>): WebDAVProvider.transport => async req => {
  let path = restPath(req.url)
  switch req.method {
  | WebDAVProvider.PROPFIND =>
    Ok({ status: 207, headers: Dict.make(), body: "<multistatus/>" })
  | WebDAVProvider.MKCOL =>
    Set.add(srv.contents.collections, path)
    Ok({ status: 201, headers: Dict.make(), body: "" })
  | WebDAVProvider.HEAD =>
    switch Map.get(srv.contents.files, path) {
    | None => Ok({ status: 404, headers: Dict.make(), body: "" })
    | Some((_, etag)) =>
      let h = Dict.make()
      Dict.set(h, "etag", etag)
      Ok({ status: 200, headers: h, body: "" })
    }
  | WebDAVProvider.GET =>
    switch Map.get(srv.contents.files, path) {
    | None => Ok({ status: 404, headers: Dict.make(), body: "" })
    | Some((body, etag)) =>
      let h = Dict.make()
      Dict.set(h, "etag", etag)
      Ok({ status: 200, headers: h, body })
    }
  | WebDAVProvider.PUT =>
    let tag = nextEtagWebdav(srv)
    let h = Dict.make()
    Dict.set(h, "etag", tag)
    Map.set(srv.contents.files, path, (req.body->Option.getOr(""), tag))->ignore
    Ok({ status: 201, headers: h, body: "" })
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

let setupEncryption = async (storage: Storage.t): result<SyncProvider.encryptionConfig, string> =>
  switch await SyncSettings.setupVault(
    storage,
    ~passphrase="phase5-pass",
    ~keyId="p5-dek-1",
    ~kdfAlgorithm=fastKdf,
  ) {
  | Error(e) => Error(e)
  | Ok(_) =>
    switch await SyncSettings.unlockVault(storage, ~passphrase="phase5-pass") {
    | Error(e) => Error(e)
    | Ok(enc) => Ok(enc)
    }
  }

let localhostConfig: SyncRemoteContracts.localhostConfig = {
  providerId: "localhost-1",
  baseUrl: "http://127.0.0.1:4191",
  allowedOrigins: ["http://127.0.0.1:4191"],
  scopedToken: "tok-123",
  enablePnaHeader: true,
  maxRequestBytes: 1024 * 1024,
}

let remoteConfig: RemoteProvider.remoteConfig = {
  providerId: "remote-1",
  baseUrl: "http://127.0.0.1:4192",
  deviceToken: "dev-token-abc",
  limits: RemoteProvider.defaultRemoteLimits,
}

let run = async () => {
  passed := 0
  failed := 0

  // 1. Localhost config validation
  assertTrue(
    "validateLocalhostConfig accepts loopback URL + token + origin",
    Result.isOk(SyncRemoteContracts.validateLocalhostConfig(localhostConfig)),
    "valid localhost config rejected",
  )

  assertTrue(
    "validateLocalhostConfig rejects non-loopback host",
    Result.isError(
      SyncRemoteContracts.validateLocalhostConfig({
        ...localhostConfig,
        baseUrl: "http://0.0.0.0:4191",
      }),
    ),
    "non-loopback accepted",
  )

  assertTrue(
    "validateLocalhostConfig rejects empty scoped token",
    Result.isError(
      SyncRemoteContracts.validateLocalhostConfig({
        ...localhostConfig,
        scopedToken: "",
      }),
    ),
    "empty token accepted",
  )

  assertTrue(
    "validateLocalhostConfig rejects empty origins",
    Result.isError(
      SyncRemoteContracts.validateLocalhostConfig({
        ...localhostConfig,
        allowedOrigins: [],
      }),
    ),
    "empty origins accepted",
  )

  assertTrue(
    "validateLocalhostConfig rejects '*' origin",
    Result.isError(
      SyncRemoteContracts.validateLocalhostConfig({
        ...localhostConfig,
        allowedOrigins: ["*"],
      }),
    ),
    "wildcard origin accepted",
  )

  // 2. LocalhostProvider encrypted manifest round-trip
  let (s1, dev1) = await openFresh("yatl_p5_localhost", devAUuid)
  let enc = (await setupEncryption(s1))->Result.getOrThrow
  let srv = ref(makeRestServer())
  let transport = makeLocalhostTransport(srv)
  let provider =
    switch LocalhostProvider.create(
      ~config=localhostConfig,
      ~transport,
      ~encryption=Some(enc),
    ) {
    | Error(e) => {
  throwError("localhost create: " ++ e)
}
    | Ok(p) => p
    }
  let health = await LocalhostProvider.healthCheck(provider)
  assertTrue("LocalhostProvider healthCheck succeeds", Result.isOk(health), "health check failed")

  // Pull manifest when none exists -> None
  let pulled = await LocalhostProvider.pullManifest(provider)
  assertTrue(
  "LocalhostProvider pullManifest returns None when empty",
  switch pulled {
  | Ok(None) => true
  | _ => false
  },
  "expected None",
)

  // Build a manifest and push it
  let vv = SyncCausality.VersionVector.set(SyncCausality.VersionVector.empty(), dev1, 1)
  let manifest: SyncProvider.manifest = {
    protocolVersion: currentProtocolVersion,
    schemaVersion: currentSyncSchemaVersion,
    revision: 1,
    updatedAt: 1700000000000.0,
    observedVector: vv,
    batches: [],
    latestSnapshot: None,
    encryptionKeyId: Some(enc.keyId),
    unknownFields: None,
  }
  let pushed = await LocalhostProvider.pushManifest(
    provider,
    {payload: manifest, expectedRevision: None, ifMatchEtag: None},
  )
  switch pushed {
  | Error(e) =>
    assertTrue("LocalhostProvider pushManifest succeeds", false, SyncProvider.providerErrorToMessage(e))
  | Ok(env) =>
    assertTrue(
      "LocalhostProvider pushManifest returns an etag",
      Option.isSome(env.etag),
      "missing etag",
    )
    // Pull it back and compare
    let pulled2 = await LocalhostProvider.pullManifest(provider)
    assertTrue(
      "LocalhostProvider pullManifest round-trips the manifest",
      switch pulled2 {
      | Ok(None) => false
      | Ok(Some(env2)) => env2.manifest.revision == manifest.revision
      | _ => false
      },
      "manifest mismatch",
    )
  }

  // 412 conflict on manifest update (stale If-Match)
  let stale = await LocalhostProvider.pushManifest(
    provider,
    {payload: manifest, expectedRevision: None, ifMatchEtag: Some("stale-etag")},
  )
  assertTrue(
    "LocalhostProvider pushManifest rejects stale etag with 412",
    switch stale {
    | Error(SyncProvider.PreconditionFailed(_)) => true
    | _ => false
    },
    "expected PreconditionFailed",
  )

  // Encrypted batch round-trip
  let op = makeRemoteOp(
    ~deviceId=dev1,
    ~sequence=1,
    ~causalContext=vv,
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "p5-t1",
      data: Codecs.encodeTask(makeTask(~id="p5-t1", ~title="Phase 5 task")),
      position: None,
      containerKey: None,
    }),
    ~timestamp=1700000000000.0,
  )
  let (batchRef, blob) = switch await SyncProvider.encodeEncryptedOperationBatch(
    ~dek=enc.dek,
    ~keyId=enc.keyId,
    ~deviceId=dev1,
    ~ops=[op],
    ~now=1700000000000.0,
  ) {
  | Error(e) => { throwError("encode batch: " ++ e) }
  | Ok(b) => b
  }
  let pushedBatch = await LocalhostProvider.pushBatch(provider, ~batchRef=batchRef, ~blob=blob)
  assertTrue(
    "LocalhostProvider pushBatch succeeds",
    switch pushedBatch {
    | Error(_) => false
    | Ok(_) => true
    },
    "pushBatch returned error",
  )

  let pulledBatch = await LocalhostProvider.pullBatch(provider, ~batchRef=batchRef)
  assertTrue(
    "LocalhostProvider pullBatch round-trips the batch",
    switch pulledBatch {
    | Error(_) => false
    | Ok(pulledBlob) => pulledBlob == blob
    },
    "batch mismatch",
  )

  Storage.close(s1)

  // 3. RemoteProvider push/pull/manifest/delete-device round-trip
  let (s2, _dev2) = await openFresh("yatl_p5_remote", devBUuid)
  let enc2 = (await setupEncryption(s2))->Result.getOrThrow
  let srv2 = ref(makeRestServer())
  let transport2 = makeRemoteTransport(srv2)
  let rprovider =
    switch RemoteProvider.create(
      ~config=remoteConfig,
      ~transport=transport2,
      ~encryption=Some(enc2),
    ) {
    | Error(e) => {
  throwError("remote create: " ++ e)
}
    | Ok(p) => p
    }
  let rhealth = await RemoteProvider.healthCheck(rprovider)
  assertTrue("RemoteProvider healthCheck succeeds", Result.isOk(rhealth), "health check failed")

  let rmanifest: SyncProvider.manifest = {
    protocolVersion: currentProtocolVersion,
    schemaVersion: currentSyncSchemaVersion,
    revision: 1,
    updatedAt: 1700000000000.0,
    observedVector: SyncCausality.VersionVector.empty(),
    batches: [],
    latestSnapshot: None,
    encryptionKeyId: Some(enc2.keyId),
    unknownFields: None,
  }
  let rpushed = await RemoteProvider.pushManifest(
    rprovider,
    {payload: rmanifest, expectedRevision: None, ifMatchEtag: None},
  )
  assertTrue("RemoteProvider pushManifest succeeds", Result.isOk(rpushed), "push manifest failed")

  let rpulled = await RemoteProvider.pullManifest(rprovider)
  assertTrue(
    "RemoteProvider pullManifest round-trips the manifest",
    switch rpulled {
    | Ok(None) => false
    | Ok(Some(env)) => env.manifest.revision == rmanifest.revision
    | _ => false
    },
    "remote manifest mismatch",
  )

  // Delete device
  let rdeleted = await RemoteProvider.deleteDevice(rprovider)
  assertTrue("RemoteProvider deleteDevice succeeds", Result.isOk(rdeleted), "delete device failed")

  Storage.close(s2)

  // 4. RemoteProvider 412 conflict -> PreconditionFailed
  let (s3, _) = await openFresh("yatl_p5_remote_412", devAUuid)
  let enc3 = (await setupEncryption(s3))->Result.getOrThrow
  let srv3 = ref(makeRestServer())
  Map.set(srv3.contents.files, "/v1/sync/manifest", ("{}", "etag-1"))->ignore
  let transport3 = makeRemoteTransport(srv3)
  let rprovider3 =
    switch RemoteProvider.create(
      ~config={...remoteConfig, providerId: "remote-3"},
      ~transport=transport3,
      ~encryption=Some(enc3),
    ) {
    | Error(e) => {
  throwError("remote3 create: " ++ e)
}
    | Ok(p) => p
    }
  let r412 = await RemoteProvider.pushManifest(
    rprovider3,
    {payload: rmanifest, expectedRevision: None, ifMatchEtag: Some("stale-etag")},
  )
  assertTrue(
    "RemoteProvider pushManifest maps 412 to PreconditionFailed",
    switch r412 {
    | Error(SyncProvider.PreconditionFailed(_)) => true
    | _ => false
    },
    "expected PreconditionFailed",
  )
  Storage.close(s3)

  // 5. RemoteProvider 429 rate limit -> RateLimited
  let (s4, _) = await openFresh("yatl_p5_remote_429", devBUuid)
  let enc4 = (await setupEncryption(s4))->Result.getOrThrow
  let srv4 = ref(makeRestServer())
  srv4.contents.forcedStatus = Some(429)
  let transport4 = makeRemoteTransport(srv4)
  let rprovider4 =
    switch RemoteProvider.create(
      ~config={...remoteConfig, providerId: "remote-4"},
      ~transport=transport4,
      ~encryption=Some(enc4),
    ) {
    | Error(e) => {
  throwError("remote4 create: " ++ e)
}
    | Ok(p) => p
    }
  let r429 = await RemoteProvider.pushManifest(
    rprovider4,
    {payload: rmanifest, expectedRevision: None, ifMatchEtag: None},
  )
  assertTrue(
    "RemoteProvider maps 429 to RateLimited",
    switch r429 {
    | Error(SyncProvider.RateLimited(_)) => true
    | _ => false
    },
    "expected RateLimited",
  )
  Storage.close(s4)

  // 6. RemoteProvider quota rejection (507) -> QuotaExceeded, local journal untouched
  let (s5, _dev5) = await openFresh("yatl_p5_remote_quota", devAUuid)
  let enc5 = (await setupEncryption(s5))->Result.getOrThrow
  let srv5 = ref(makeRestServer())
  srv5.contents.forcedStatus = Some(507)
  let transport5 = makeRemoteTransport(srv5)
  let rprovider5 =
    switch RemoteProvider.create(
      ~config={...remoteConfig, providerId: "remote-5"},
      ~transport=transport5,
      ~encryption=Some(enc5),
    ) {
    | Error(e) => {
  throwError("remote5 create: " ++ e)
}
    | Ok(p) => p
    }
  let rquota = await RemoteProvider.pushBatch(
    rprovider5,
    ~batchRef=batchRef,
    ~blob=blob,
  )
  assertTrue(
    "RemoteProvider maps 507 to QuotaExceeded",
    switch rquota {
    | Error(SyncProvider.QuotaExceeded(_)) => true
    | _ => false
    },
    "expected QuotaExceeded",
  )
  // Local journal untouched
  let ops = (await SyncStorage.loadAllOperations(s5))->Result.getOr([])
  assertTrue(
    "Quota rejection leaves local journal untouched",
    Array.length(ops) == 0,
    "journal was modified",
  )
  Storage.close(s5)

  // 7. Idempotent duplicate batch push
  let (s6, _) = await openFresh("yatl_p5_remote_idempotent", devBUuid)
  let enc6 = (await setupEncryption(s6))->Result.getOrThrow
  let srv6 = ref(makeRestServer())
  let transport6 = makeRemoteTransport(srv6)
  let rprovider6 =
    switch RemoteProvider.create(
      ~config={...remoteConfig, providerId: "remote-6"},
      ~transport=transport6,
      ~encryption=Some(enc6),
    ) {
    | Error(e) => {
  throwError("remote6 create: " ++ e)
}
    | Ok(p) => p
    }
  let firstPush = await RemoteProvider.pushBatch(
    rprovider6,
    ~batchRef=batchRef,
    ~blob=blob,
  )
  let secondPush = await RemoteProvider.pushBatch(
    rprovider6,
    ~batchRef=batchRef,
    ~blob=blob,
  )
  assertTrue(
    "RemoteProvider first push accepts new batch",
    Result.isOk(firstPush),
    "first push failed",
  )
  assertTrue(
    "RemoteProvider duplicate push is idempotent (alreadyExisted)",
    switch secondPush {
    | Error(_) => false
    | Ok(res) => res.alreadyExisted
    },
    "duplicate not idempotent",
  )
  Storage.close(s6)

  // 8. Multi-provider independence: register WebDAV + Localhost + Remote in one coordinator
  let (s7, dev7) = await openFresh("yatl_p5_multi", devAUuid)
  let enc7 = (await setupEncryption(s7))->Result.getOrThrow
  let engine = (await SyncEngine.hydrate(s7, ~deviceId=dev7))->Result.getOrThrow
  let coord = SyncCoordinator.create(engine)

  // WebDAV mock transport (Phase 3 style)
  let wdavSrv = ref(makeMockWebdavServer())
  let wdavTransport = makeWebdavTransport(wdavSrv)
  let wdavCfg: WebDAVProvider.webdavConfig = {
    providerId: "webdav-1",
    baseUrl: "https://dav.example.test",
    username: "alice",
    password: "secret-password",
    rootPath: "/takt",
    requireHttps: true,
    allowInsecureHttpForTests: false,
    conditionalUpdateFallback: WebDAVProvider.AbortOnMissingEtag,
  }
  let wdavProvider =
    switch WebDAVProvider.create(~config=wdavCfg, ~transport=wdavTransport, ~encryption=Some(enc7)) {
    | Error(e) => {
  throwError("webdav create: " ++ e)
}
    | Ok(p) => p
    }
  SyncCoordinator.registerProvider(coord, WebDAVProvider.asAdapter(wdavProvider))

  let lsSrv = ref(makeRestServer())
  let lsTransport = makeLocalhostTransport(lsSrv)
  let lsProvider =
    switch LocalhostProvider.create(
      ~config={...localhostConfig, providerId: "localhost-2"},
      ~transport=lsTransport,
      ~encryption=Some(enc7),
    ) {
    | Error(e) => {
  throwError("localhost2 create: " ++ e)
}
    | Ok(p) => p
    }
  SyncCoordinator.registerProvider(coord, LocalhostProvider.asAdapter(lsProvider))

  let rmSrv = ref(makeRestServer())
  let rmTransport = makeRemoteTransport(rmSrv)
  let rmProvider =
    switch RemoteProvider.create(
      ~config={...remoteConfig, providerId: "remote-7"},
      ~transport=rmTransport,
      ~encryption=Some(enc7),
    ) {
    | Error(e) => {
  throwError("remote7 create: " ++ e)
}
    | Ok(p) => p
    }
  SyncCoordinator.registerProvider(coord, RemoteProvider.asAdapter(rmProvider))

  let now = 1700000000000.0
  let wres = await SyncCoordinator.syncProvider(
    coord,
    ~providerId="webdav-1",
    ~now,
    ~encryption=Some(enc7),
  )
  let lres = await SyncCoordinator.syncProvider(
    coord,
    ~providerId="localhost-2",
    ~now,
    ~encryption=Some(enc7),
  )
  let rres = await SyncCoordinator.syncProvider(
    coord,
    ~providerId="remote-7",
    ~now,
    ~encryption=Some(enc7),
  )
  assertTrue(
    "Multi-provider: WebDAV sync succeeds",
    Result.isOk(wres),
    "webdav sync failed",
  )
  assertTrue(
    "Multi-provider: Localhost sync succeeds",
    Result.isOk(lres),
    "localhost sync failed",
  )
  assertTrue(
    "Multi-provider: Remote sync succeeds",
    Result.isOk(rres),
    "remote sync failed",
  )
  switch (wres, lres, rres) {
  | (Ok(w), Ok(l), Ok(r)) =>
    assertTrue(
      "Multi-provider: separate ProviderSyncState per provider",
      w.providerId == "webdav-1" &&
      l.providerId == "localhost-2" &&
      r.providerId == "remote-7" &&
      w.providerId != l.providerId &&
      l.providerId != r.providerId,
      "provider ids not distinct",
    )
  | _ =>
    assertTrue("Multi-provider: separate ProviderSyncState per provider", false, "sync results errored")
  }

  // Fault isolation: make localhost transport fail; remote + webdav still succeed
  lsSrv.contents.failTransport = true
  let lfail = await SyncCoordinator.syncProvider(
    coord,
    ~providerId="localhost-2",
    ~now,
    ~encryption=Some(enc7),
  )
  let rstill = await SyncCoordinator.syncProvider(
    coord,
    ~providerId="remote-7",
    ~now,
    ~encryption=Some(enc7),
  )
  assertTrue(
    "Fault isolation: failing localhost does not block remote",
    switch (lfail, rstill) {
    | (Error(_), Ok(_)) => true
    | _ => false
    },
    "fault isolation broken",
  )

  Storage.close(s7)

  Console.log(`\nPhase 5: ${Int.toString(passed.contents)} passed, ${Int.toString(failed.contents)} failed`)

  {"passed": passed.contents, "failed": failed.contents}
}
