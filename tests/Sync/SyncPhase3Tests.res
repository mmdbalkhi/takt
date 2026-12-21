// Phase 3 Sync Provider, WebDAVProvider & Multi-Provider Coordinator Tests.
// Uses a deterministic in-memory mock WebDAV transport (zero real network access).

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

let devAUuid = "10101010-1010-4010-8010-101010101010"
let devBUuid = "20202020-2020-4020-8020-202020202020"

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

type etagMode =
  | StrongEtag
  | NoEtag
  | RejectConditionalHeaders

type mockServer = {
  files: Map.t<string, (string, string)>, // urlPath -> (body, etag)
  collections: Set.t<string>,
  requests: array<WebDAVProvider.httpRequest>,
  mutable etagCounter: int,
  mutable etagMode: etagMode,
  mutable forcedStatus: option<int>,
  mutable failOnBatchPut: bool,
  mutable failBatchPutAfter: option<int>,
  mutable batchPutsSucceeded: int,
  mutable onBeforeManifestPut: option<unit => unit>,
}

let makeMockServer = (~etagMode: etagMode=StrongEtag): mockServer => {
  files: Map.make(),
  collections: Set.make(),
  requests: [],
  etagCounter: 0,
  etagMode,
  forcedStatus: None,
  failOnBatchPut: false,
  failBatchPutAfter: None,
  batchPutsSucceeded: 0,
  onBeforeManifestPut: None,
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

  switch srv.forcedStatus {
  | Some(code) =>
    let h = Dict.make()
    if code == 429 {
      Dict.set(h, "retry-after", "15")
    }
    Ok({status: code, headers: h, body: ""})
  | None =>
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
        if srv.etagMode == StrongEtag {
          Dict.set(h, "etag", etag)
        }
        Ok({status: 200, headers: h, body: ""})
      }
    | GET =>
      switch Map.get(srv.files, path) {
      | None => Ok({status: 404, headers: Dict.make(), body: ""})
      | Some((body, etag)) =>
        let h = Dict.make()
        if srv.etagMode == StrongEtag {
          Dict.set(h, "etag", etag)
        }
        Ok({status: 200, headers: h, body})
      }
    | PUT =>
      let isManifest = String.endsWith(path, "/manifest.enc")
      let isBatch = String.includes(path, "/operations/")
      let batchLimitReached =
        isBatch &&
        srv.failBatchPutAfter->Option.mapOr(false, limit => srv.batchPutsSucceeded >= limit)
      if (srv.failOnBatchPut && isBatch) || batchLimitReached {
        Error("Simulated connection reset during batch upload")
      } else {
        if isManifest {
          switch srv.onBeforeManifestPut {
          | Some(hook) =>
            srv.onBeforeManifestPut = None
            hook()
          | None => ()
          }
        }
        let ifMatch = Dict.get(req.headers, "If-Match")
        let ifNoneMatch = Dict.get(req.headers, "If-None-Match")
        let existing = Map.get(srv.files, path)

        if (
          srv.etagMode == RejectConditionalHeaders &&
          (Option.isSome(ifMatch) || Option.isSome(ifNoneMatch))
        ) {
          Ok({status: 501, headers: Dict.make(), body: "Conditional headers unsupported"})
        } else {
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
            | Some((_, actual)) if srv.etagMode == StrongEtag => Dict.set(h, "etag", actual)
            | _ => ()
            }
            Ok({status: 412, headers: h, body: "Precondition Failed"})
          } else {
            let newTag = nextEtag(srv)
            let body = req.body->Option.getOr("")
            Map.set(srv.files, path, (body, newTag))
            if isBatch {
              srv.batchPutsSucceeded = srv.batchPutsSucceeded + 1
            }
            let h = Dict.make()
            if srv.etagMode == StrongEtag {
              Dict.set(h, "etag", newTag)
            }
            Ok({status: Option.isSome(existing) ? 204 : 201, headers: h, body: ""})
          }
        }
      }
    }
  }
}

let openEngine = async (dbName: string, devUuid: string): (Storage.t, SyncEngine.t, DeviceId.t) => {
  let _ = await IndexedDB.deleteDatabase(dbName)
  let store = (await Storage.openStore(~dbName))->Result.getOrThrow
  let dev =
    (await SyncStorage.ensureLocalDevice(
      store,
      ~displayName=`Dev-${String.slice(devUuid, ~start=0, ~end=4)}`,
      ~generateUuid=() => devUuid,
      ~now=1700000000000.0,
    ))->Result.getOrThrow
  let engine = (await SyncEngine.hydrate(store, ~deviceId=dev.id))->Result.getOrThrow
  (store, engine, dev.id)
}

let makeCfg = (
  ~providerId: string,
  ~baseUrl: string="https://dav.example.test",
  ~fallback: WebDAVProvider.conditionalUpdateFallback=WebDAVProvider.AbortOnMissingEtag,
  ~allowInsecureHttpForTests: bool=false,
): WebDAVProvider.webdavConfig => {
  providerId,
  baseUrl,
  username: "alice",
  password: "secret-password",
  rootPath: "/takt",
  requireHttps: true,
  allowInsecureHttpForTests,
  conditionalUpdateFallback: fallback,
}

let makeManifest = (~revision: int): SyncProvider.manifest => {
  protocolVersion: currentProtocolVersion,
  schemaVersion: currentSyncSchemaVersion,
  revision,
  updatedAt: 2000.0,
  observedVector: VersionVector.empty(),
  batches: [],
  latestSnapshot: None,
  encryptionKeyId: None,
  unknownFields: None,
}

let mkOp = (
  ~deviceId: DeviceId.t,
  ~sequence: int,
  ~payload: operationPayload,
  ~timestamp: float,
): journalOperation => {
  id: OperationId.make(~deviceId, ~sequence)->Result.getOrThrow,
  deviceId,
  sequence,
  protocolVersion: currentProtocolVersion,
  schemaVersion: currentSyncSchemaVersion,
  timestamp,
  causalContext: VersionVector.empty(),
  payload,
  unknownFields: None,
}

let createTaskPayload = (~entityId: string, ~title: string): operationPayload =>
  EntityCreate({
    entityKind: TaskEntity,
    entityId,
    data: Codecs.encodeTask(makeTask(~id=entityId, ~title=title)),
    position: Some("V"),
    containerKey: Some("date:2026-12-20"),
  })

let run = async () => {
  passed := 0
  failed := 0

  // 1. HTTPS enforcement & Basic Auth config validation
  let insecureNonLoopback = WebDAVProvider.create(
    ~config=makeCfg(~providerId="bad-http", ~baseUrl="http://dav.example.test"),
  )
  let loopbackHttp = WebDAVProvider.create(
    ~config=makeCfg(~providerId="local-dav", ~baseUrl="http://127.0.0.1:8080"),
  )
  let validHttps = WebDAVProvider.create(~config=makeCfg(~providerId="https-dav"))
  let testOverride = WebDAVProvider.create(
    ~config=makeCfg(
      ~providerId="test-http",
      ~baseUrl="http://dav.example.test",
      ~allowInsecureHttpForTests=true,
    ),
  )
  assertTrue(
    "WebDAVProvider enforces HTTPS outside loopback unless test override is enabled",
    Result.isError(insecureNonLoopback) &&
    Result.isOk(loopbackHttp) &&
    Result.isOk(validHttps) &&
    Result.isOk(testOverride),
    "HTTPS validation mismatch",
  )

  // 1b. Canonical WebDAV layout (root and /takt)
  let layoutOk =
    WebDAVProvider.WebDAVLayout.normalizeRoot("") == "/takt" &&
    WebDAVProvider.WebDAVLayout.normalizeRoot("takt/") == "/takt" &&
    WebDAVProvider.WebDAVLayout.manifestPath(~rootPath="/takt") == "/takt/manifest.enc" &&
    WebDAVProvider.WebDAVLayout.manifestPath(~rootPath="/") == "/manifest.enc" &&
    WebDAVProvider.WebDAVLayout.operationsDir(~rootPath="/") == "/operations" &&
    WebDAVProvider.WebDAVLayout.snapshotsDir(~rootPath="/") == "/snapshots"
  assertTrue(
    "WebDAVLayout normalizes roots and avoids double slashes",
    layoutOk,
    "layout path mismatch",
  )

  // 1c. Manifest discovery & conditional write success (If-None-Match then If-Match)
  let srvCond = makeMockServer(~etagMode=StrongEtag)
  let davCond = WebDAVProvider.create(
    ~config=makeCfg(~providerId="dav-cond"),
    ~transport=makeTransport(srvCond),
  )->Result.getOrThrow
  let condEmpty = await WebDAVProvider.pullManifest(davCond)
  let condCreate = await WebDAVProvider.pushManifest(
    davCond,
    {payload: makeManifest(~revision=1), expectedRevision: None, ifMatchEtag: None},
  )
  let condAfterCreate = await WebDAVProvider.pullManifest(davCond)
  let condEtag = switch condAfterCreate {
  | Ok(Some(env)) => env.etag
  | _ => None
  }
  let condRevAfterCreate = switch condAfterCreate {
  | Ok(Some(env)) => env.manifest.revision
  | _ => -1
  }
  let condUpdate = switch condEtag {
  | Some(etag) =>
    await WebDAVProvider.pushManifest(
      davCond,
      {
        payload: {...makeManifest(~revision=2), updatedAt: 2001.0},
        expectedRevision: Some(1),
        ifMatchEtag: Some(etag),
      },
    )
  | None => Error(SyncProvider.NetworkError("missing ETag after create"))
  }
  let condStale = switch condEtag {
  | Some(etag) =>
    await WebDAVProvider.pushManifest(
      davCond,
      {
        payload: makeManifest(~revision=3),
        expectedRevision: Some(2),
        ifMatchEtag: Some(etag),
      },
    )
  | None => Error(SyncProvider.NetworkError("missing ETag after create"))
  }
  let condAfterStale = await WebDAVProvider.pullManifest(davCond)
  let condUsedIfNoneMatch = srvCond.requests->Array.some(r =>
    r.method == PUT &&
    String.endsWith(urlToPath(r.url), "/manifest.enc") &&
    Dict.get(r.headers, "If-None-Match") == Some("*")
  )
  let condUsedIfMatch = srvCond.requests->Array.some(r =>
    r.method == PUT && Option.isSome(Dict.get(r.headers, "If-Match"))
  )
  assertTrue(
    "Manifest discovery returns None then Some; If-None-Match create and If-Match update succeed while stale ETag conflicts",
    switch (condEmpty, condCreate, condUpdate, condStale, condAfterStale) {
    | (Ok(None), Ok(_), Ok(_), Error(SyncProvider.PreconditionFailed(_)), Ok(Some(env))) =>
      condRevAfterCreate == 1 &&
      env.manifest.revision == 2 &&
      condUsedIfNoneMatch &&
      condUsedIfMatch
    | _ => false
    },
    "manifest discovery or conditional write mismatch",
  )

  // 1d. Unsupported conditional headers (HTTP 501 on If-Match / If-None-Match)
  let srvReject = makeMockServer(~etagMode=RejectConditionalHeaders)
  let davRejectAbort = WebDAVProvider.create(
    ~config=makeCfg(~providerId="dav-reject-abort", ~fallback=WebDAVProvider.AbortOnMissingEtag),
    ~transport=makeTransport(srvReject),
  )->Result.getOrThrow
  let davRejectVerify = WebDAVProvider.create(
    ~config=makeCfg(~providerId="dav-reject-verify", ~fallback=WebDAVProvider.VerifyThenWrite),
    ~transport=makeTransport(srvReject),
  )->Result.getOrThrow
  let rejectAbortCreate = await WebDAVProvider.pushManifest(
    davRejectAbort,
    {payload: makeManifest(~revision=1), expectedRevision: None, ifMatchEtag: None},
  )
  let rejectNoManifestAfterAbort = Option.isNone(Map.get(srvReject.files, "/takt/manifest.enc"))
  let rejectVerifyCreate = await WebDAVProvider.pushManifest(
    davRejectVerify,
    {payload: makeManifest(~revision=1), expectedRevision: None, ifMatchEtag: None},
  )
  let rejectAbortUpdate = await WebDAVProvider.pushManifest(
    davRejectAbort,
    {payload: makeManifest(~revision=2), expectedRevision: Some(1), ifMatchEtag: None},
  )
  let rejectVerifyUpdate = await WebDAVProvider.pushManifest(
    davRejectVerify,
    {payload: makeManifest(~revision=2), expectedRevision: Some(1), ifMatchEtag: None},
  )
  let rejectVerifyStale = await WebDAVProvider.pushManifest(
    davRejectVerify,
    {payload: makeManifest(~revision=3), expectedRevision: Some(1), ifMatchEtag: None},
  )
  let rejectFinal = await WebDAVProvider.pullManifest(davRejectVerify)
  assertTrue(
    "Unsupported conditional headers: AbortOnMissingEtag never writes; VerifyThenWrite writes only when revision is unchanged",
    rejectNoManifestAfterAbort &&
    switch (
      rejectAbortCreate,
      rejectVerifyCreate,
      rejectAbortUpdate,
      rejectVerifyUpdate,
      rejectVerifyStale,
      rejectFinal,
    ) {
    | (
        Error(SyncProvider.PreconditionFailed(_)),
        Ok(_),
        Error(SyncProvider.PreconditionFailed(_)),
        Ok(_),
        Error(SyncProvider.PreconditionFailed(_)),
        Ok(Some(env)),
      ) =>
      env.manifest.revision == 2
    | _ => false
    },
    "unsupported conditional header fallback mismatch",
  )

  let rejectChecksum = SyncCodecs.computeChecksum("x")
  let rejectBatchRef: SyncProvider.remoteBatchRef = {
    batchId: "batch-reject-test",
    deviceId: DeviceId.fromString(devAUuid)->Result.getOrThrow,
    fromSequence: 1,
    toSequence: 1,
    byteLength: 1,
    checksum: rejectChecksum,
    contentChecksum: rejectChecksum,
    wireChecksum: rejectChecksum,
    uploadedAt: 1.0,
  }
  let rejectBatchPush = await WebDAVProvider.pushBatch(
    davRejectAbort,
    ~batchRef=rejectBatchRef,
    ~blob="x",
  )
  let rejectBatchPath = `/takt/operations/${devAUuid}/batch-reject-test.enc`
  assertTrue(
    "Unsupported conditional batch upload fails explicitly without writing the immutable batch",
    Option.isNone(Map.get(srvReject.files, rejectBatchPath)) &&
    switch rejectBatchPush {
    | Error(SyncProvider.ConditionalWriteUnsupported(_)) => true
    | _ => false
    },
    "unsupported conditional batch upload mismatch",
  )

  // 1e. Manifest IDs are path segments: reject traversal before building URLs
  let unsafeBatchRef: SyncProvider.remoteBatchRef = {...rejectBatchRef, batchId: "../escape"}
  let unsafeSnapshotRef: SyncProvider.remoteSnapshotRef = {
    snapshotId: "../escape",
    coveredVector: VersionVector.empty(),
    schemaVersion: currentSyncSchemaVersion,
    byteLength: 0,
    checksum: "x",
    createdAt: 1.0,
  }
  let unsafePull = await WebDAVProvider.pullBatch(davCond, ~batchRef=unsafeBatchRef)
  assertTrue(
    "Unsafe manifest IDs are rejected before any WebDAV path is built",
    Result.isError(SyncProvider.decodeBatchRef(SyncProvider.encodeBatchRef(unsafeBatchRef))) &&
    Result.isError(SyncProvider.decodeSnapshotRef(SyncProvider.encodeSnapshotRef(unsafeSnapshotRef))) &&
    switch unsafePull {
    | Error(SyncProvider.CorruptPayload(_)) => true
    | _ => false
    },
    "unsafe path segment was not rejected",
  )

  // 1f. Immutable snapshot upload is idempotent and checksum-verified
  let srvSnap = makeMockServer(~etagMode=StrongEtag)
  let davSnap = WebDAVProvider.create(
    ~config=makeCfg(~providerId="dav-snap"),
    ~transport=makeTransport(srvSnap),
  )->Result.getOrThrow
  let snapBlob = "snapshot-bytes-v1"
  let snapRef: SyncProvider.remoteSnapshotRef = {
    snapshotId: "snap-1",
    coveredVector: VersionVector.empty(),
    schemaVersion: currentSyncSchemaVersion,
    byteLength: String.length(snapBlob),
    checksum: SyncCodecs.computeChecksum(snapBlob),
    createdAt: 1.0,
  }
  let snapPush1 = await WebDAVProvider.pushSnapshot(davSnap, ~snapshotRef=snapRef, ~blob=snapBlob)
  let snapPush2 = await WebDAVProvider.pushSnapshot(davSnap, ~snapshotRef=snapRef, ~blob=snapBlob)
  let snapPull = await WebDAVProvider.pullSnapshot(davSnap, ~snapshotRef=snapRef)
  let snapPath = "/takt/snapshots/snap-1.enc"
  Map.set(srvSnap.files, snapPath, ("corrupted", "\"etag-x\""))
  let snapPushCorrupt = await WebDAVProvider.pushSnapshot(
    davSnap,
    ~snapshotRef=snapRef,
    ~blob=snapBlob,
  )
  let snapStillCorrupt =
    Map.get(srvSnap.files, snapPath)->Option.mapOr("", ((body, _)) => body) == "corrupted"
  assertTrue(
    "Immutable snapshot upload is idempotent and refuses to overwrite divergent existing bytes",
    Result.isOk(snapPush1) &&
    Result.isOk(snapPush2) &&
    switch snapPull {
    | Ok(body) => body == snapBlob
    | Error(_) => false
    } &&
    switch snapPushCorrupt {
    | Error(SyncProvider.CorruptPayload(_)) => true
    | _ => false
    } &&
    snapStillCorrupt,
    "immutable snapshot upload mismatch",
  )

  // 2. Manifest discovery, Basic Auth header, canonical /takt/ layout, and batching (>1 op in 1 file)
  let srv1 = makeMockServer(~etagMode=StrongEtag)
  let dav1 = WebDAVProvider.create(
    ~config=makeCfg(~providerId="webdav-main"),
    ~transport=makeTransport(srv1),
  )->Result.getOrThrow
  let (sA, eA, idA) = await openEngine("yatl_p3_a", devAUuid)
  let (sB, eB, _idB) = await openEngine("yatl_p3_b", devBUuid)

  // Create 3 local ops on Device A -> must be uploaded as ONE immutable batch file!
  let _ = await SyncEngine.appendLocalOperation(
    eA,
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "t-1",
      data: Codecs.encodeTask(makeTask(~id="t-1", ~title="One")),
      position: Some("V"),
      containerKey: Some("date:2026-12-20"),
    }),
    ~timestamp=1000.0,
  )
  let _ = await SyncEngine.appendLocalOperation(
    eA,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "t-1",
      patch: TaskPatch({...emptyTaskPatch, title: Set("One updated")}),
    }),
    ~timestamp=1001.0,
  )
  let _ = await SyncEngine.appendLocalOperation(
    eA,
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "t-2",
      data: Codecs.encodeTask(makeTask(~id="t-2", ~title="Two")),
      position: Some("k"),
      containerKey: Some("date:2026-12-20"),
    }),
    ~timestamp=1002.0,
  )

  // 1g. Immutable operation batch codec (deterministic, round-trips, validates inputs)
  let allOpsA = (await SyncStorage.loadAllOperations(sA))->Result.getOrThrow
  let (batchRefA, blobA) = SyncProvider.encodeOperationBatch(
    ~deviceId=idA,
    ~ops=allOpsA,
    ~now=1005.0,
  )->Result.getOrThrow
  let (batchRefA2, blobA2) = SyncProvider.encodeOperationBatch(
    ~deviceId=idA,
    ~ops=allOpsA,
    ~now=1005.0,
  )->Result.getOrThrow
  let decodedIds = switch SyncProvider.decodeOperationBatchRaw(blobA) {
  | Error(_) => []
  | Ok(items) =>
    items->Array.map(item =>
      switch SyncCodecs.decodeJournalOperation(item) {
      | Ok(op) => OperationId.toString(op.id)
      | Error(_) => ""
      }
    )
  }
  let expectedIds = allOpsA->Array.map(op => OperationId.toString(op.id))
  let emptyBatch = SyncProvider.encodeOperationBatch(~deviceId=idA, ~ops=[], ~now=1005.0)
  let duplicateBatch = SyncProvider.encodeOperationBatch(
    ~deviceId=idA,
    ~ops=[allOpsA->Array.getUnsafe(0), allOpsA->Array.getUnsafe(0)],
    ~now=1005.0,
  )
  let otherDevId = DeviceId.fromString(devBUuid)->Result.getOrThrow
  let mixedBatch = SyncProvider.encodeOperationBatch(
    ~deviceId=idA,
    ~ops=[
      mkOp(
        ~deviceId=otherDevId,
        ~sequence=1,
        ~payload=EntityDelete({entityKind: TaskEntity, entityId: "x", reason: None}),
        ~timestamp=1006.0,
      ),
    ],
    ~now=1006.0,
  )
  assertTrue(
    "Immutable operation batch codec is deterministic, round-trips, and rejects empty/duplicate/cross-device input",
    batchRefA.fromSequence == 1 &&
    batchRefA.toSequence == 3 &&
    batchRefA.byteLength == String.length(blobA) &&
    batchRefA.checksum == SyncCodecs.computeChecksum(blobA) &&
    batchRefA.batchId == batchRefA2.batchId &&
    blobA == blobA2 &&
    decodedIds == expectedIds &&
    Result.isError(emptyBatch) &&
    Result.isError(duplicateBatch) &&
    Result.isError(mixedBatch),
    "operation batch codec mismatch",
  )

  let coordA = SyncCoordinator.create(eA)
  SyncCoordinator.registerProvider(coordA, WebDAVProvider.asAdapter(dav1))
  let syncA1 = await SyncCoordinator.syncProvider(coordA, ~providerId="webdav-main", ~now=1010.0)

  let hasBasicAuth = srv1.requests->Array.every(r =>
    Dict.get(r.headers, "Authorization")->Option.mapOr(false, v => String.startsWith(v, "Basic "))
  )
  let batchFilePaths = []
  srv1.files->Map.forEachWithKey((_, k) => {
    if String.startsWith(k, `/takt/operations/${DeviceId.toString(idA)}/`) && String.endsWith(k, ".enc") {
      Array.push(batchFilePaths, k)
    }
  })
  let manifestExists = Option.isSome(Map.get(srv1.files, "/takt/manifest.enc"))
  let usedIfNoneMatch = srv1.requests->Array.some(r =>
    r.method == PUT &&
    String.endsWith(urlToPath(r.url), "/manifest.enc") &&
    Dict.get(r.headers, "If-None-Match") == Some("*")
  )

  assertTrue(
    "Initial sync uploads 3 ops in ONE immutable batch under /takt/operations/<dev>/ and creates /takt/manifest.enc with Basic Auth",
    switch syncA1 {
    | Ok(out) =>
      out.pushedBatches == 1 &&
      out.pushedOperations == 3 &&
      VersionVector.get(out.state.acknowledgedVector, idA) == 3
    | Error(_) => false
    } &&
    hasBasicAuth &&
    Array.length(batchFilePaths) == 1 &&
    manifestExists &&
    usedIfNoneMatch,
    "initial WebDAV push layout or batching mismatch",
  )

  // Device B pulls from shared mock WebDAV server and gets all 3 ops cleanly
  let dav1B = WebDAVProvider.create(
    ~config=makeCfg(~providerId="webdav-main"),
    ~transport=makeTransport(srv1),
  )->Result.getOrThrow
  let coordB = SyncCoordinator.create(eB)
  SyncCoordinator.registerProvider(coordB, WebDAVProvider.asAdapter(dav1B))
  let syncB1 = await SyncCoordinator.syncProvider(coordB, ~providerId="webdav-main", ~now=1020.0)
  // Re-syncing Device B immediately must be idempotent (0 new batches pulled/pushed).
  let syncB2 = await SyncCoordinator.syncProvider(coordB, ~providerId="webdav-main", ~now=1021.0)
  assertTrue(
    "Device B pulls immutable batch, converges with Device A, and repeated sync is idempotent",
    switch (syncB1, syncB2) {
    | (Ok(r1), Ok(r2)) =>
      r1.pulledBatches == 1 &&
      r1.pulledReport.applied == 3 &&
      r2.pulledBatches == 0 &&
      r2.pushedBatches == 0
    | _ => false
    } &&
    Map.get(eB.replayState.tasks, "t-1")->Option.mapOr("", t => t.title) == "One updated" &&
    Option.isSome(Map.get(eB.replayState.tasks, "t-2")),
    "Device B pull or idempotency mismatch",
  )

  // 3. If-Match ETag conflict -> automatic re-pull, merge, and retry convergence!
  let _ = await SyncEngine.appendLocalOperation(
    eB,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "t-2",
      patch: TaskPatch({...emptyTaskPatch, title: Set("Two edited on B")}),
    }),
    ~timestamp=1030.0,
  )
  // Inject a concurrent manifest update by Device A right before Device B pushes its manifest!
  let _ = await SyncEngine.appendLocalOperation(
    eA,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "t-1",
      patch: TaskPatch({...emptyTaskPatch, description: Set("Concurrent A desc")}),
    }),
    ~timestamp=1031.0,
  )
  srv1.onBeforeManifestPut = Some(() => {
    // Bump manifest revision & etag to simulate Device A winning the race first.
    switch Map.get(srv1.files, "/takt/manifest.enc") {
    | Some((raw, _)) =>
      switch SyncProvider.decodeManifest(raw) {
      | Ok(m) =>
        let bumped = {...m, revision: m.revision + 1, updatedAt: 1032.0}
        Map.set(srv1.files, "/takt/manifest.enc", (SyncProvider.encodeManifest(bumped), nextEtag(srv1)))
      | Error(_) => ()
      }
    | None => ()
    }
  })

  let raceSyncB = await SyncCoordinator.syncProvider(coordB, ~providerId="webdav-main", ~now=1035.0)
  let saw412 = srv1.requests->Array.some(r =>
    r.method == PUT &&
    String.endsWith(urlToPath(r.url), "/manifest.enc") &&
    Option.isSome(Dict.get(r.headers, "If-Match"))
  )
  assertTrue(
    "If-Match ETag conflict triggers PreconditionFailed retry and succeeds without clobbering",
    saw412 &&
    switch raceSyncB {
    | Ok(out) =>
      out.pushedBatches == 1 &&
      switch Map.get(srv1.files, "/takt/manifest.enc") {
      | Some((raw, _)) =>
        switch SyncProvider.decodeManifest(raw) {
        | Ok(m) => m.revision == 3 // rev 1 (A) -> rev 2 (race bump) -> rev 3 (B merged)
        | Error(_) => false
        }
      | None => false
      }
    | Error(_) => false
    },
    "ETag conflict retry failed",
  )

  // 4. ETag fallback policies when server omits ETags
  let srvNoEtag = makeMockServer(~etagMode=NoEtag)
  let davAbort = WebDAVProvider.create(
    ~config=makeCfg(~providerId="dav-abort", ~fallback=WebDAVProvider.AbortOnMissingEtag),
    ~transport=makeTransport(srvNoEtag),
  )->Result.getOrThrow
  let davVerify = WebDAVProvider.create(
    ~config=makeCfg(~providerId="dav-verify", ~fallback=WebDAVProvider.VerifyThenWrite),
    ~transport=makeTransport(srvNoEtag),
  )->Result.getOrThrow

  let initialManifest = makeManifest(~revision=1)
  Map.set(srvNoEtag.files, "/takt/manifest.enc", (SyncProvider.encodeManifest(initialManifest), "\"hidden\""))

  let abortRes = await WebDAVProvider.pushManifest(
    davAbort,
    {
      payload: {...initialManifest, revision: 2},
      expectedRevision: Some(1),
      ifMatchEtag: None,
    },
  )
  let verifyOk = await WebDAVProvider.pushManifest(
    davVerify,
    {
      payload: {...initialManifest, revision: 2},
      expectedRevision: Some(1),
      ifMatchEtag: None,
    },
  )
  // Stale expectedRevision (1 vs server's 2) MUST abort even under VerifyThenWrite!
  let verifyConflict = await WebDAVProvider.pushManifest(
    davVerify,
    {
      payload: {...initialManifest, revision: 3},
      expectedRevision: Some(1),
      ifMatchEtag: None,
    },
  )
  assertTrue(
    "Missing ETag obeys explicit fallback: AbortOnMissingEtag rejects, VerifyThenWrite succeeds iff unchanged and aborts on change",
    switch (abortRes, verifyOk, verifyConflict) {
    | (Error(SyncProvider.PreconditionFailed(_)), Ok(_), Error(SyncProvider.PreconditionFailed(_))) => true
    | _ => false
    },
    "ETag fallback semantics mismatch",
  )

  // 5. Corrupt batch checksum detection
  let batchPath = batchFilePaths->Array.getUnsafe(0)
  let originalBatchJson = switch Map.get(srv1.files, batchPath) {
  | Some((body, _)) => body
  | None => ""
  }
  let manifestBeforeCorrupt = switch Map.get(srv1.files, "/takt/manifest.enc") {
  | Some((raw, _)) => SyncProvider.decodeManifest(raw)->Result.getOrThrow
  | None => initialManifest
  }
  let targetRef = manifestBeforeCorrupt.batches->Array.getUnsafe(0)
  // Tamper batch bytes on server
  Map.set(srv1.files, batchPath, (originalBatchJson ++ " ", nextEtag(srv1)))
  let corruptPull = await WebDAVProvider.pullBatch(dav1, ~batchRef=targetRef)
  // Restore valid batch bytes
  Map.set(srv1.files, batchPath, (originalBatchJson, nextEtag(srv1)))
  assertTrue(
    "Corrupt remote batch fails checksum verification with CorruptPayload",
    switch corruptPull {
    | Error(SyncProvider.CorruptPayload(_)) => true
    | _ => false
    },
    "corrupt batch was not detected",
  )

  // 6. Immutable batch re-upload is idempotent (alreadyExisted: true)
  let reupload = await WebDAVProvider.pushBatch(dav1, ~batchRef=targetRef, ~blob=originalBatchJson)
  assertTrue(
    "Re-uploading existing immutable batch reports alreadyExisted=true",
    switch reupload {
    | Ok(res) => res.alreadyExisted == true
    | Error(_) => false
    },
    "expected alreadyExisted=true",
  )

  // 7. Multi-provider fault isolation (Provider 1 fails 401 Auth, Provider 2 succeeds!)
  let srvAuthFail = makeMockServer(~etagMode=StrongEtag)
  srvAuthFail.forcedStatus = Some(401)
  let srvHealthy = makeMockServer(~etagMode=StrongEtag)
  let davFail = WebDAVProvider.create(
    ~config=makeCfg(~providerId="provider-auth-fail"),
    ~transport=makeTransport(srvAuthFail),
  )->Result.getOrThrow
  let davHealthy = WebDAVProvider.create(
    ~config=makeCfg(~providerId="provider-healthy"),
    ~transport=makeTransport(srvHealthy),
  )->Result.getOrThrow

  let coordMulti = SyncCoordinator.create(eA)
  SyncCoordinator.registerProvider(coordMulti, WebDAVProvider.asAdapter(davFail))
  SyncCoordinator.registerProvider(coordMulti, WebDAVProvider.asAdapter(davHealthy))

  let opsBeforeMulti = Array.length((await SyncStorage.loadAllOperations(sA))->Result.getOr([]))
  let multiRes = await SyncCoordinator.syncAllProviders(coordMulti, ~now=3000.0)
  let opsAfterMulti = Array.length((await SyncStorage.loadAllOperations(sA))->Result.getOr([]))

  let failState =
    (await SyncStorage.loadProviderSyncState(sA, ~providerId="provider-auth-fail"))->Result.getOrThrow
  let okState =
    (await SyncStorage.loadProviderSyncState(sA, ~providerId="provider-healthy"))->Result.getOrThrow

  assertTrue(
    "Multi-provider fault isolation: auth failure does not block healthy provider or corrupt local journal",
    Array.length(multiRes) == 2 &&
    Result.isError(multiRes->Array.getUnsafe(0)) &&
    Result.isOk(multiRes->Array.getUnsafe(1)) &&
    opsBeforeMulti == opsAfterMulti &&
    switch (failState, okState) {
    | (Some(fs), Some(os)) =>
      Option.isNone(fs.lastSuccessfulSync) &&
      VersionVector.get(fs.acknowledgedVector, idA) == 0 &&
      os.lastSuccessfulSync == Some(3000.0) &&
      VersionVector.get(os.acknowledgedVector, idA) == 4
    | _ => false
    },
    "multi-provider fault isolation failed",
  )

  // 8. Failed batch push leaves local journal intact & retry succeeds
  let srvDrop = makeMockServer(~etagMode=StrongEtag)
  srvDrop.failOnBatchPut = true
  let davDrop = WebDAVProvider.create(
    ~config=makeCfg(~providerId="provider-drop"),
    ~transport=makeTransport(srvDrop),
  )->Result.getOrThrow
  SyncCoordinator.registerProvider(coordMulti, WebDAVProvider.asAdapter(davDrop))

  let dropFail = await SyncCoordinator.syncProvider(
    coordMulti,
    ~providerId="provider-drop",
    ~now=3100.0,
  )
  let opsAfterDrop = Array.length((await SyncStorage.loadAllOperations(sA))->Result.getOr([]))
  let dropState =
    (await SyncStorage.loadProviderSyncState(sA, ~providerId="provider-drop"))->Result.getOrThrow

  // Recover network & retry
  srvDrop.failOnBatchPut = false
  let dropRetry = await SyncCoordinator.syncProvider(
    coordMulti,
    ~providerId="provider-drop",
    ~now=3110.0,
  )

  assertTrue(
    "Failed batch push keeps local journal intact and retry advances acknowledgedVector",
    Result.isError(dropFail) &&
    opsAfterDrop == opsBeforeMulti &&
    switch dropState {
    | Some(ps) =>
      Option.isNone(ps.lastSuccessfulSync) &&
      VersionVector.get(ps.acknowledgedVector, idA) == 0
    | None => false
    } &&
    switch dropRetry {
    | Ok(out) => VersionVector.get(out.state.acknowledgedVector, idA) == 4
    | Error(_) => false
    },
    "failed push retry safety violated",
  )

  // 9. Interrupted multi-batch push preserves journal and retry uploads only missing batches
  let srvPartial = makeMockServer(~etagMode=StrongEtag)
  srvPartial.failBatchPutAfter = Some(1)
  let davPartial = WebDAVProvider.create(
    ~config=makeCfg(~providerId="provider-partial"),
    ~transport=makeTransport(srvPartial),
  )->Result.getOrThrow
  let (sP, eP, idP) = await openEngine("yatl_p3_partial", devAUuid)
  let _ = await SyncEngine.appendLocalOperation(
    eP,
    ~payload=createTaskPayload(~entityId="p-1", ~title="Partial one"),
    ~timestamp=4000.0,
  )
  let _ = await SyncEngine.appendLocalOperation(
    eP,
    ~payload=createTaskPayload(~entityId="p-2", ~title="Partial two"),
    ~timestamp=4001.0,
  )
  let _ = await SyncEngine.appendLocalOperation(
    eP,
    ~payload=createTaskPayload(~entityId="p-3", ~title="Partial three"),
    ~timestamp=4002.0,
  )
  let coordP = SyncCoordinator.create(eP)
  SyncCoordinator.registerProvider(coordP, WebDAVProvider.asAdapter(davPartial))
  let partialFail = await SyncCoordinator.syncProvider(
    coordP,
    ~providerId="provider-partial",
    ~now=4010.0,
    ~maxBatchOps=1,
  )
  let opsAfterPartialFail = Array.length((await SyncStorage.loadAllOperations(sP))->Result.getOr([]))
  let partialFailState =
    (await SyncStorage.loadProviderSyncState(sP, ~providerId="provider-partial"))->Result.getOrThrow
  let manifestAfterFail = Option.isNone(Map.get(srvPartial.files, "/takt/manifest.enc"))
  let batchFilesAfterFail = ref(0)
  srvPartial.files->Map.forEachWithKey((_, k) => {
    if String.includes(k, "/operations/") && String.endsWith(k, ".enc") {
      batchFilesAfterFail := batchFilesAfterFail.contents + 1
    }
  })

  srvPartial.failBatchPutAfter = None
  let partialRetry = await SyncCoordinator.syncProvider(
    coordP,
    ~providerId="provider-partial",
    ~now=4020.0,
    ~maxBatchOps=1,
  )
  let batchFilesAfterRetry = ref(0)
  srvPartial.files->Map.forEachWithKey((_, k) => {
    if String.includes(k, "/operations/") && String.endsWith(k, ".enc") {
      batchFilesAfterRetry := batchFilesAfterRetry.contents + 1
    }
  })
  let partialRetryState =
    (await SyncStorage.loadProviderSyncState(sP, ~providerId="provider-partial"))->Result.getOrThrow
  assertTrue(
    "Interrupted multi-batch push preserves local journal, keeps provider unacknowledged, and retry uploads only missing batches",
    Result.isError(partialFail) &&
    opsAfterPartialFail == 3 &&
    batchFilesAfterFail.contents == 1 &&
    manifestAfterFail &&
    switch partialFailState {
    | Some(ps) =>
      Option.isNone(ps.lastSuccessfulSync) &&
      VersionVector.get(ps.acknowledgedVector, idP) == 0
    | None => false
    } &&
    switch partialRetry {
    | Ok(out) =>
      out.pushedBatches == 2 &&
      VersionVector.get(out.state.acknowledgedVector, idP) == 3 &&
      batchFilesAfterRetry.contents == 3 &&
      Option.isSome(Map.get(srvPartial.files, "/takt/manifest.enc"))
    | Error(_) => false
    } &&
    switch partialRetryState {
    | Some(ps) =>
      ps.lastSuccessfulSync == Some(4020.0) &&
      VersionVector.get(ps.acknowledgedVector, idP) == 3
    | None => false
    },
    "partial upload retry safety violated",
  )
  Storage.close(sP)

  Storage.close(sA)
  Storage.close(sB)

  {"passed": passed.contents, "failed": failed.contents}
}
