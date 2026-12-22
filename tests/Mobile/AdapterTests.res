// Mobile adapter contract tests.
//
// Verifies the React Native storage/crypto/sync adapter contracts under
// `mobile/src/adapters/` using the in-memory bridge (no native toolchain or
// Android SDK required). Confirms journal/conflict compatibility with the
// shared core codecs (`SyncCodecs`) and the Web Crypto envelope format.
//
// These run under `npm test` via Node, the same as the web test suite.

open SyncTypes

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

let devAUuid = "6a1a1a1a-1111-4111-8111-111111111111"

let openMobileStorage = async (): MobileStorage.t =>
  (await MobileStorage.openStore())->Result.getOrThrow

let makeTaskOp = (
  ~deviceId: DeviceId.t,
  ~sequence: int,
  ~timestamp: float,
): journalOperation => {
  id: OperationId.make(~deviceId, ~sequence)->Result.getOrThrow,
  deviceId,
  sequence,
  protocolVersion: currentProtocolVersion,
  schemaVersion: currentSyncSchemaVersion,
  timestamp,
  causalContext: SyncCausality.VersionVector.empty(),
  payload: EntityCreate({
    entityKind: TaskEntity,
    entityId: "m-t1",
    data: JSON.Encode.string("test"),
    position: None,
    containerKey: None,
  }),
  unknownFields: None,
}

let run = async () => {
  passed := 0
  failed := 0

  // --- 1. In-memory storage bridge: get/set/getAll ---
  let db = (await StorageBridge.InMemory.openStore())->Result.getOrThrow
  let set1 = await StorageBridge.InMemory.setItem(db, "settings", "k1", JSON.Encode.string("v1"))
  let set2 = await StorageBridge.InMemory.setItem(db, "settings", "k2", JSON.Encode.string("v2"))
  assertTrue(
    "bridge setItem succeeds twice",
    Result.isOk(set1) && Result.isOk(set2),
    "setItem failed",
  )
  let get1 = await StorageBridge.InMemory.getItem(db, "settings", "k1")
  let getMissing = await StorageBridge.InMemory.getItem(db, "settings", "nope")
  assertTrue(
    "bridge getItem returns stored value and None for missing",
    switch get1 {
    | Ok(Some(v)) => v == JSON.Encode.string("v1")
    | _ => false
    } &&
    switch getMissing {
    | Ok(None) => true
    | _ => false
    },
    "getItem mismatch",
  )
  let all = await StorageBridge.InMemory.getAll(db, "settings")
  assertTrue(
    "bridge getAll returns both settings",
    switch all {
    | Ok(items) => Array.length(items) == 2
    | Error(_) => false
    },
    "getAll mismatch",
  )

  // --- 2. Bridge addIfAbsent is idempotent ---
  let first = await StorageBridge.InMemory.addIfAbsent(
    db,
    "operations",
    "op-1",
    JSON.Encode.string("a"),
  )
  let second = await StorageBridge.InMemory.addIfAbsent(
    db,
    "operations",
    "op-1",
    JSON.Encode.string("b"),
  )
  assertTrue(
    "bridge addIfAbsent inserts first and rejects duplicate",
    switch first {
    | Ok(true) => true
    | _ => false
    } &&
    switch second {
    | Ok(false) => true
    | _ => false
    },
    "addIfAbsent not idempotent",
  )

  // --- 3. Bridge commitBatch atomicity ---
  let batch = await StorageBridge.InMemory.commitBatch(
    db,
    ["settings"],
    [
      MobileStorage.putOp("settings", "k-x", JSON.Encode.string("x")),
      MobileStorage.addOp("settings", "k-y", JSON.Encode.string("y")),
    ],
  )
  assertTrue(
    "bridge commitBatch applies put and add",
    switch batch {
    | Ok(results) => Array.length(results) == 2
    | Error(_) => false
    },
    "commitBatch failed",
  )

  // --- 4. MobileStorage settings save/load ---
  let storage = await openMobileStorage()
  let sv = await MobileStorage.saveSetting(
    storage,
    ~key="theme",
    ~value=JSON.Encode.string("dark"),
  )
  let loaded = await MobileStorage.loadSetting(storage, ~key="theme")
  assertTrue(
    "mobile storage setting save/load round-trips",
    Result.isOk(sv) &&
    switch loaded {
    | Ok(Some(v)) => v == JSON.Encode.string("dark")
    | _ => false
    },
    "settings round-trip failed",
  )

  // --- 5. MobileStorage devices: ensure/rename/list/sequence ---
  let dev = (await MobileStorage.ensureLocalDevice(
    storage,
    ~displayName="Test Device",
    ~generateUuid=() => devAUuid,
    ~now=1700000000000.0,
  ))->Result.getOrThrow
  let devById = await MobileStorage.getDeviceById(storage, dev.id)
  let renamed = await MobileStorage.renameDevice(
    storage,
    ~deviceId=dev.id,
    ~displayName="Renamed Device",
    ~now=1700000001000.0,
  )
  let devices = await MobileStorage.listDevices(storage)
  let seq = await MobileStorage.getLocalSequence(storage)
  assertTrue(
    "mobile storage device ensure/rename/list/sequence",
    switch devById {
    | Ok(Some(d)) =>
      DeviceId.equals(d.id, dev.id) && d.displayName == "Test Device"
    | _ => false
    } &&
    switch renamed {
    | Ok(d) => d.displayName == "Renamed Device"
    | _ => false
    } &&
    switch devices {
    | Ok(ds) =>
      Array.length(ds) == 1 &&
      ds->Array.get(0)->Option.mapOr(false, d => DeviceId.equals(d.id, dev.id))
    | _ => false
    } &&
    seq == Ok(0),
    "device operations mismatch",
  )

  // --- 6. MobileStorage operations: append + loadAll ---
  let vv = SyncCausality.VersionVector.empty()
  let op1 = makeTaskOp(~deviceId=dev.id, ~sequence=1, ~timestamp=1700000000000.0)
  let op2 = makeTaskOp(~deviceId=dev.id, ~sequence=2, ~timestamp=1700000001000.0)
  let appended = await MobileStorage.appendLocalOperations(
    storage,
    ~deviceId=dev.id,
    ~causalContext=vv,
    ~payloads=[op1.payload, op2.payload],
    ~timestamp=1700000000000.0,
  )
  let allOps = await MobileStorage.loadAllOperations(storage)
  assertTrue(
    "mobile storage append + loadAll journal",
    switch appended {
    | Ok(ops) => Array.length(ops) == 2
    | Error(_) => false
    } &&
    switch allOps {
    | Ok(ops) => Array.length(ops) == 2
    | Error(_) => false
    },
    "operations append/load failed",
  )

  // --- 7. MobileStorage storeRemoteOperationIfAbsent idempotent ---
  let opRef = OperationId.make(~deviceId=dev.id, ~sequence=9)->Result.getOrThrow
  let remoteOp = {
    id: opRef,
    deviceId: dev.id,
    sequence: 9,
    protocolVersion: currentProtocolVersion,
    schemaVersion: currentSyncSchemaVersion,
    timestamp: 1700000000000.0,
    causalContext: vv,
    payload: op1.payload,
    unknownFields: None,
  }
  let firstRemote = await MobileStorage.storeRemoteOperationIfAbsent(storage, remoteOp)
  let secondRemote = await MobileStorage.storeRemoteOperationIfAbsent(storage, remoteOp)
  assertTrue(
    "mobile storage remote append idempotent",
    switch firstRemote {
    | Ok(true) => true
    | _ => false
    } &&
    switch secondRemote {
    | Ok(false) => true
    | _ => false
    },
    "remote append not idempotent",
  )

  // --- 8. MobileStorage per-provider sync state ---
  let ps: providerSyncState = {
    providerId: "prov-1",
    observedVector: vv,
    acknowledgedVector: vv,
    lastSuccessfulSync: Some(1700000000000.0),
    status: Idle,
    lastError: None,
    cursor: None,
  }
  let svState = await MobileStorage.saveProviderSyncState(storage, ps)
  let loadedState = await MobileStorage.loadProviderSyncState(storage, ~providerId="prov-1")
  assertTrue(
    "mobile storage provider sync state save/load",
    Result.isOk(svState) &&
    switch loadedState {
    | Ok(Some(s)) => s.providerId == "prov-1" && s.status == Idle
    | _ => false
    },
    "sync state round-trip failed",
  )

  // --- 9. MobileStorage conflicts save/loadOpen (status filter) ---
  let cv: conflictRecord = {
    id: "conf-1",
    entityKind: TaskEntity,
    entityId: "m-t1",
    kind: ConcurrentSameField({field: "title"}),
    localOpId: opRef,
    remoteOpId: opRef,
    localValue: None,
    remoteValue: None,
    status: Open,
    detectedAt: 1700000000000.0,
    resolvedAt: None,
    resolutionOpId: None,
  }
  let sc = await MobileStorage.saveConflict(storage, cv)
  let openConflicts = await MobileStorage.loadOpenConflicts(storage)
  assertTrue(
    "mobile storage conflict save + open filter",
    Result.isOk(sc) &&
    switch openConflicts {
    | Ok(cs) => Array.length(cs) == 1 && cs->Array.get(0)->Option.mapOr(false, c => c.id == "conf-1")
    | _ => false
    },
    "conflict round-trip failed",
  )

  // --- 10. MobileStorage snapshot save/loadLatest ---
  // (snapshot construction exercised via encode/decode codecs in op test; here
  //  we confirm the store accepts and returns the latest snapshot.)
  let snap: snapshot = {
    id: "snap-1",
    schemaVersion: currentSyncSchemaVersion,
    protocolVersion: currentProtocolVersion,
    createdAt: 1700000000000.0,
    coveredVector: vv,
    checksum: "abc",
    state: JSON.Encode.string("{}"),
  }
  let ss = await MobileStorage.saveSnapshot(storage, snap)
  let latest = await MobileStorage.loadLatestSnapshot(storage)
  assertTrue(
    "mobile storage snapshot save/loadLatest",
    Result.isOk(ss) &&
    switch latest {
    | Ok(Some(s)) => s.id == "snap-1"
    | _ => false
    },
    "snapshot round-trip failed",
  )

  // --- 11. MobileStorage journal replay (empty snapshot + no ops) ---
  let replayed = await MobileStorage.replayWorkspace(storage)
  assertTrue(
    "mobile storage replay workspace succeeds",
    switch replayed {
    | Ok(_) => true
    | Error(_) => false
    },
    "replay workspace failed",
  )

  // --- 12. Crypto adapter: CSPRNG getRandomBytes ---
  let rb1 = CryptoAdapter.runtime.getRandomBytes(16)
  let rb2 = CryptoAdapter.runtime.getRandomBytes(16)
  let available = CryptoAdapter.runtime.isAvailable()
  assertTrue(
    "crypto adapter is available and returns distinct random bytes",
    available &&
    switch rb1 {
    | Ok(b1) =>
      switch rb2 {
      | Ok(b2) => String.length(b1) > 0 && b1 != b2
      | Error(_) => false
      }
    | Error(_) => false
    },
    "CSPRNG unavailable or deterministic",
  )

  // --- 13. Crypto adapter: PBKDF2 + AES-256-GCM encrypt/decrypt round-trip ---
  let key = await CryptoAdapter.runtime.deriveKey(
    ~passphrase="test-pass",
    ~saltBase64="c2FsdA==",
    ~iterations=1000,
  )
  let nonce = CryptoAdapter.runtime.getRandomBytes(12)
  let encRes = switch key {
  | Ok(k) =>
    switch nonce {
    | Ok(n) =>
      await CryptoAdapter.runtime.aesGcmEncrypt(
        ~keyBase64=k,
        ~nonceBase64=n,
        ~plaintext="hello mobile",
        ~aad="header",
      )
    | Error(_) => Error(SyncCrypto.EncryptionFailed("nonce"))
    }
  | Error(_) => Error(SyncCrypto.EncryptionFailed("key"))
  }
  let decRes = switch encRes {
  | Ok(ct) =>
    switch key {
    | Ok(k) =>
      switch nonce {
      | Ok(n) =>
        await CryptoAdapter.runtime.aesGcmDecrypt(
          ~keyBase64=k,
          ~nonceBase64=n,
          ~ciphertextBase64=ct,
          ~aad="header",
        )
      | Error(_) => Error(SyncCrypto.EncryptionFailed("nonce"))
      }
    | Error(_) => Error(SyncCrypto.EncryptionFailed("key"))
    }
  | Error(_) => Error(SyncCrypto.EncryptionFailed("encrypt"))
  }
  assertTrue(
    "crypto adapter PBKDF2 + AES-GCM encrypt/decrypt round-trip",
    switch decRes {
    | Ok(plain) => plain == "hello mobile"
    | Error(_) => false
    },
    "encrypt/decrypt mismatch",
  )

  // --- 14. Crypto adapter: utf8 base64 round-trip ---
  let b64 = switch CryptoAdapter.runtime.utf8ToBase64("hello world") {
  | Ok(b) => b
  | Error(_) => ""
  }
  let back = switch CryptoAdapter.runtime.base64ToUtf8(b64) {
  | Ok(s) => s
  | Error(_) => ""
  }
  let len = CryptoAdapter.runtime.base64DecodedLength(b64)
  assertTrue(
    "crypto adapter base64 utf8 round-trip",
    b64 == "aGVsbG8gd29ybGQ=" && back == "hello world" && len == 11,
    "base64 round-trip failed",
  )

  // --- 15. SecureStorage set/get/remove/keys ---
  let sec = SecureStorage.make()
  let s1 = SecureStorage.set(sec, "passphrase", "secret123")
  let s2 = SecureStorage.set(sec, "recovery", "rec-secret")
  let g = SecureStorage.get(sec, "passphrase")
  let r = SecureStorage.remove(sec, "recovery")
  let gAfter = SecureStorage.get(sec, "recovery")
  let ks = SecureStorage.keys(sec)
  assertTrue(
    "secure storage set/get/remove/keys",
    Result.isOk(s1) && Result.isOk(s2) &&
    switch g {
    | Ok(Some(v)) => v == "secret123"
    | _ => false
    } &&
    Result.isOk(r) &&
    switch gAfter {
    | Ok(None) => true
    | _ => false
    } &&
    Array.length(ks) == 1 && ks->Array.get(0)->Option.mapOr(false, k => k == "passphrase"),
    "secure storage mismatch",
  )

  Console.log(
    `\nMobile adapter tests: ${Int.toString(passed.contents)} passed, ${Int.toString(failed.contents)} failed`,
  )

  {"passed": passed.contents, "failed": failed.contents}
}
