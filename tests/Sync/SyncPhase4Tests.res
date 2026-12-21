// Phase 4 Client-Side E2EE Tests: AES-256-GCM envelopes, KEK->DEK hierarchy,
// passphrase re-wrap, recovery key lifecycle, tamper detection, and forward compatibility.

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

let devAUuid = "40404040-4040-4040-8040-404040404040"
let devBUuid = "50505050-5050-4050-8050-505050505050"
let devCUuid = "60606060-6060-4060-8060-606060606060"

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

type runtimeCounters = {
  random: ref<int>,
  derive: ref<int>,
  encrypt: ref<int>,
  decrypt: ref<int>,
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

  // 1. AES-256-GCM round-trip with fresh unique nonces and envelope codec
  let dekRes = await SyncCrypto.generateDek()
  let dek = switch dekRes {
  | Ok(value) => value
  | Error(_) => ""
  }
  let plaintext = "{\"title\":\"Top secret task\",\"description\":\"Private medical note — مرحبا\",\"tags\":[\"secret\"]}"
  let aad = Some("task:t-1")
  let enc1Res = await SyncCrypto.encrypt(~dek, ~keyId="vault-key-1", ~plaintext, ~aad)
  let enc2Res = await SyncCrypto.encrypt(~dek, ~keyId="vault-key-1", ~plaintext, ~aad)
  let env1 = switch enc1Res {
  | Ok(e) => Some(e)
  | Error(_) => None
  }
  let env2 = switch enc2Res {
  | Ok(e) => Some(e)
  | Error(_) => None
  }
  let dec1Res = switch env1 {
  | Some(e) => await SyncCrypto.decrypt(~dek, ~envelope=e)
  | None => Error(SyncCrypto.DecryptionFailed("no envelope"))
  }
  let codecRoundTrip = switch env1 {
  | Some(e) =>
    switch SyncCrypto.decodeEnvelope(SyncCrypto.encodeEnvelope(e)) {
    | Ok(decoded) => await SyncCrypto.decrypt(~dek, ~envelope=decoded)
    | Error(err) => Error(err)
    }
  | None => Error(SyncCrypto.DecryptionFailed("no envelope"))
  }

  assertTrue(
    "AES-256-GCM encrypt/decrypt round-trips UTF-8 plaintext and envelope JSON",
    Result.isOk(dekRes) &&
    switch (env1, dec1Res, codecRoundTrip) {
    | (Some(_), Ok(pt1), Ok(pt2)) => pt1 == plaintext && pt2 == plaintext
    | _ => false
    },
    "round-trip failed",
  )

  assertTrue(
    "Every encryption uses a fresh 96-bit nonce and distinct ciphertext",
    switch (env1, env2) {
    | (Some(e1), Some(e2)) =>
      e1.envelopeVersion == 1 &&
      e1.protocolVersion == currentProtocolVersion &&
      e1.schemaVersion == currentSyncSchemaVersion &&
      e1.keyId == "vault-key-1" &&
      e1.cipher == SyncCrypto.AES_256_GCM &&
      Option.isSome(e1.aadBase64) &&
      SyncCrypto.defaultRuntime.base64DecodedLength(e1.nonceBase64) == 12 &&
      SyncCrypto.defaultRuntime.base64DecodedLength(e1.ciphertextBase64) ==
        SyncCrypto.defaultRuntime.base64DecodedLength(
          SyncCrypto.defaultRuntime.utf8ToBase64(plaintext)->Result.getOrThrow,
        ) +
        16 &&
      e1.nonceBase64 != e2.nonceBase64 &&
      e1.ciphertextBase64 != e2.ciphertextBase64
    | _ => false
    },
    "nonce/ciphertext reuse or envelope metadata mismatch",
  )

  // 1b. Injected runtime adapter (RN-style) is used for every primitive and stays wire-compatible
  let runtimeCounters: runtimeCounters = {
    random: ref(0),
    derive: ref(0),
    encrypt: ref(0),
    decrypt: ref(0),
  }
  let customRuntime: SyncCrypto.cryptoRuntime = {
    isAvailable: () => SyncCrypto.defaultRuntime.isAvailable(),
    getRandomBytes: n => {
      runtimeCounters.random := runtimeCounters.random.contents + 1
      SyncCrypto.defaultRuntime.getRandomBytes(n)
    },
    deriveKey: (~passphrase, ~saltBase64, ~iterations) => {
      runtimeCounters.derive := runtimeCounters.derive.contents + 1
      SyncCrypto.defaultRuntime.deriveKey(~passphrase, ~saltBase64, ~iterations)
    },
    aesGcmEncrypt: (~keyBase64, ~nonceBase64, ~plaintext, ~aad) => {
      runtimeCounters.encrypt := runtimeCounters.encrypt.contents + 1
      SyncCrypto.defaultRuntime.aesGcmEncrypt(~keyBase64, ~nonceBase64, ~plaintext, ~aad)
    },
    aesGcmDecrypt: (~keyBase64, ~nonceBase64, ~ciphertextBase64, ~aad) => {
      runtimeCounters.decrypt := runtimeCounters.decrypt.contents + 1
      SyncCrypto.defaultRuntime.aesGcmDecrypt(~keyBase64, ~nonceBase64, ~ciphertextBase64, ~aad)
    },
    base64DecodedLength: SyncCrypto.defaultRuntime.base64DecodedLength,
    utf8ToBase64: SyncCrypto.defaultRuntime.utf8ToBase64,
    base64ToUtf8: SyncCrypto.defaultRuntime.base64ToUtf8,
  }
  let fastKdf: SyncCrypto.kdfAlgorithm = SyncCrypto.PBKDF2_SHA256({iterations: 1000})
  let customCreateRes = await SyncCrypto.createWrappedKey(
    ~passphrase="injected runtime passphrase",
    ~keyId="custom-key-1",
    ~kdfAlgorithm=fastKdf,
    ~runtime=customRuntime,
  )
  let customEnvRes = switch customCreateRes {
  | Ok((d, _)) =>
    await SyncCrypto.encrypt(
      ~dek=d,
      ~keyId="custom-key-1",
      ~plaintext="injected runtime plaintext",
      ~aad=Some("custom-aad"),
      ~runtime=customRuntime,
    )
  | Error(e) => Error(e)
  }
  let customDek = switch customCreateRes {
  | Ok((d, _)) => Some(d)
  | Error(_) => None
  }
  let customUnlockRes = switch customCreateRes {
  | Ok((_, w)) =>
    await SyncCrypto.unlockWithPassphrase(
      ~wrapped=w,
      ~passphrase="injected runtime passphrase",
      ~runtime=customRuntime,
    )
  | Error(e) => Error(e)
  }
  let customRoundTripRes = switch (customDek, customEnvRes) {
  | (Some(d), Ok(e)) => await SyncCrypto.decrypt(~dek=d, ~envelope=e, ~runtime=customRuntime)
  | (None, Ok(_)) => Error(SyncCrypto.DecryptionFailed("no custom DEK"))
  | (_, Error(e)) => Error(e)
  }
  let defaultCrossDecryptRes = switch (customDek, customEnvRes) {
  | (Some(d), Ok(e)) => await SyncCrypto.decrypt(~dek=d, ~envelope=e)
  | (None, Ok(_)) => Error(SyncCrypto.DecryptionFailed("no custom DEK"))
  | (_, Error(e)) => Error(e)
  }
  assertTrue(
    "Injected crypto runtime adapter handles wrap/encrypt/decrypt/unlock and cross-decrypts with default WebCrypto",
    Result.isOk(customCreateRes) &&
    runtimeCounters.random.contents >= 3 &&
    runtimeCounters.derive.contents >= 2 &&
    runtimeCounters.encrypt.contents >= 2 &&
    runtimeCounters.decrypt.contents >= 1 &&
    switch (customUnlockRes, customRoundTripRes, defaultCrossDecryptRes) {
    | (Ok(unlocked), Ok(pt1), Ok(pt2)) =>
      switch customCreateRes {
      | Ok((d, _)) =>
        unlocked == d && pt1 == "injected runtime plaintext" && pt2 == "injected runtime plaintext"
      | Error(_) => false
      }
    | _ => false
    },
    "injected runtime was bypassed or incompatible with default runtime",
  )

  // 2. Tamper detection (ciphertext, AAD, keyId, schema version, envelope version, cipher)
  let tamperedCipherRes = switch env1 {
  | Some(e) =>
    await SyncCrypto.decrypt(
      ~dek,
      ~envelope={
        ...e,
        ciphertextBase64: flipFirstBase64Char(e.ciphertextBase64),
      },
    )
  | None => Error(SyncCrypto.DecryptionFailed("no envelope"))
  }
  let tamperedAadRes = switch env1 {
  | Some(e) =>
    let aadValue = switch e.aadBase64 {
    | Some(v) => flipFirstBase64Char(v)
    | None => "AAAA"
    }
    await SyncCrypto.decrypt(~dek, ~envelope={...e, aadBase64: Some(aadValue)})
  | None => Error(SyncCrypto.DecryptionFailed("no envelope"))
  }
  let tamperedKeyIdRes = switch env1 {
  | Some(e) => await SyncCrypto.decrypt(~dek, ~envelope={...e, keyId: "vault-key-2"})
  | None => Error(SyncCrypto.DecryptionFailed("no envelope"))
  }
  let tamperedSchemaRes = switch env1 {
  | Some(e) =>
    await SyncCrypto.decrypt(~dek, ~envelope={...e, schemaVersion: e.schemaVersion + 1})
  | None => Error(SyncCrypto.DecryptionFailed("no envelope"))
  }
  let tamperedProtocolRes = switch env1 {
  | Some(e) =>
    await SyncCrypto.decrypt(~dek, ~envelope={...e, protocolVersion: e.protocolVersion + 1})
  | None => Error(SyncCrypto.DecryptionFailed("no envelope"))
  }
  let otherDek = (await SyncCrypto.generateDek())->Result.getOrThrow
  let wrongKeyDecryptRes = switch env1 {
  | Some(e) => await SyncCrypto.decrypt(~dek=otherDek, ~envelope=e)
  | None => Error(SyncCrypto.DecryptionFailed("no envelope"))
  }
  let unsupportedVersionRes = switch env1 {
  | Some(e) => await SyncCrypto.decrypt(~dek, ~envelope={...e, envelopeVersion: 99})
  | None => Error(SyncCrypto.DecryptionFailed("no envelope"))
  }
  let unsupportedCipherRes = SyncCrypto.decodeEnvelope(
    "{\"envelopeVersion\":1,\"protocolVersion\":1,\"schemaVersion\":2,\"keyId\":\"k\",\"cipher\":\"CHACHA20-POLY1305\",\"nonceBase64\":\"AAAA\",\"aadBase64\":null,\"ciphertextBase64\":\"AAAA\"}",
  )

  assertTrue(
    "Tampering ciphertext, AAD header, keyId, protocol, or schema version fails AES-GCM authentication",
    switch (
      tamperedCipherRes,
      tamperedAadRes,
      tamperedKeyIdRes,
      tamperedSchemaRes,
      tamperedProtocolRes,
      wrongKeyDecryptRes,
    ) {
    | (
        Error(SyncCrypto.DecryptionFailed(_)),
        Error(SyncCrypto.DecryptionFailed(_)),
        Error(SyncCrypto.DecryptionFailed(_)),
        Error(SyncCrypto.DecryptionFailed(_)),
        Error(SyncCrypto.DecryptionFailed(_)),
        Error(SyncCrypto.DecryptionFailed(_)),
      ) => true
    | _ => false
    },
    "tampered envelope was not rejected",
  )

  assertTrue(
    "Unsupported envelope versions and cipher suites fail cleanly",
    switch (unsupportedVersionRes, unsupportedCipherRes) {
    | (Error(SyncCrypto.UnsupportedEnvelopeVersion(99)), Error(SyncCrypto.UnsupportedCipher("CHACHA20-POLY1305"))) =>
      true
    | _ => false
    },
    "unsupported version/cipher handling mismatch",
  )

  // 3. KEK -> DEK hierarchy, wrong passphrase, and re-wrap without journal re-encryption
  let createRes = await SyncCrypto.createWrappedKey(
    ~passphrase="correct horse battery staple",
    ~keyId="key-1",
    ~kdfAlgorithm=fastKdf,
  )
  let createdDek = switch createRes {
  | Ok((value, _)) => Some(value)
  | Error(_) => None
  }
  let wrapped1 = switch createRes {
  | Ok((_, value)) => Some(value)
  | Error(_) => None
  }
  let wrongUnlockRes = switch wrapped1 {
  | Some(w) => await SyncCrypto.unlockWithPassphrase(~wrapped=w, ~passphrase="wrong passphrase")
  | None => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let unlockRes = switch wrapped1 {
  | Some(w) =>
    await SyncCrypto.unlockWithPassphrase(~wrapped=w, ~passphrase="correct horse battery staple")
  | None => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let tamperedWrapUnlockRes = switch wrapped1 {
  | Some(w) =>
    await SyncCrypto.unlockWithPassphrase(
      ~wrapped={...w, wrappedDekBase64: flipFirstBase64Char(w.wrappedDekBase64)},
      ~passphrase="correct horse battery staple",
    )
  | None => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let tamperedWrapKeyIdRes = switch wrapped1 {
  | Some(w) =>
    await SyncCrypto.unlockWithPassphrase(
      ~wrapped={...w, keyId: "key-tampered"},
      ~passphrase="correct horse battery staple",
    )
  | None => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let journalPlaintext = "{\"title\":\"Journal entry encrypted once\"}"
  let journalEnvRes = switch createdDek {
  | Some(d) => await SyncCrypto.encrypt(~dek=d, ~keyId="key-1", ~plaintext=journalPlaintext, ~aad=Some("journal"))
  | None => Error(SyncCrypto.EncryptionFailed("no DEK"))
  }
  let journalEnv = switch journalEnvRes {
  | Ok(e) => Some(e)
  | Error(_) => None
  }
  let changeWrongRes = switch wrapped1 {
  | Some(w) =>
    await SyncCrypto.changePassphrase(
      ~wrapped=w,
      ~oldPassphrase="wrong passphrase",
      ~newPassphrase="new passphrase",
      ~newKeyId="key-2",
      ~kdfAlgorithm=fastKdf,
    )
  | None => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let changeOkRes = switch wrapped1 {
  | Some(w) =>
    await SyncCrypto.changePassphrase(
      ~wrapped=w,
      ~oldPassphrase="correct horse battery staple",
      ~newPassphrase="new passphrase",
      ~newKeyId="key-2",
      ~kdfAlgorithm=fastKdf,
    )
  | None => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let wrapped2 = switch changeOkRes {
  | Ok(w) => Some(w)
  | Error(_) => None
  }
  let unlockNewRes = switch wrapped2 {
  | Some(w) => await SyncCrypto.unlockWithPassphrase(~wrapped=w, ~passphrase="new passphrase")
  | None => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let decryptJournalAfterRewrap = switch (createdDek, journalEnv) {
  | (Some(d), Some(e)) => await SyncCrypto.decrypt(~dek=d, ~envelope=e)
  | _ => Error(SyncCrypto.DecryptionFailed("missing DEK or envelope"))
  }
  let argonRes = await SyncCrypto.deriveKek(
    ~passphrase="pw",
    ~params={
      algorithm: SyncCrypto.Argon2id({memoryKiB: 19456, iterations: 2, parallelism: 1}),
      saltBase64: "AAAAAAAAAAAAAAAAAAAAAA==",
    },
  )

  assertTrue(
    "KEK->DEK wrap unlocks with the right passphrase and rejects the wrong passphrase",
    Result.isOk(createRes) &&
    switch (wrapped1, createdDek, wrongUnlockRes, unlockRes, tamperedWrapUnlockRes, tamperedWrapKeyIdRes) {
    | (
        Some(w),
        Some(d),
        Error(SyncCrypto.InvalidPassphraseOrKey),
        Ok(unlocked),
        Error(SyncCrypto.InvalidPassphraseOrKey),
        Error(SyncCrypto.InvalidPassphraseOrKey),
      ) =>
      w.keyId == "key-1" &&
      w.wrapAlgorithm == SyncCrypto.AES_256_GCM &&
      w.kdfParams.algorithm == fastKdf &&
      w.kdfParams.saltBase64 != "" &&
      w.nonceBase64 != "" &&
      w.wrappedDekBase64 != "" &&
      unlocked == d
    | _ => false
    },
    "KEK/DEK wrap or wrong-passphrase rejection failed",
  )

  assertTrue(
    "Passphrase change re-wraps DEK with a fresh salt/nonce without re-encrypting the journal",
    switch (wrapped1, wrapped2, unlockNewRes, decryptJournalAfterRewrap) {
    | (Some(w1), Some(w2), Ok(unlockedDek), Ok(pt)) =>
      Result.isError(changeWrongRes) &&
      w2.keyId == "key-2" &&
      w2.kdfParams.saltBase64 != w1.kdfParams.saltBase64 &&
      w2.nonceBase64 != w1.nonceBase64 &&
      w2.wrappedDekBase64 != w1.wrappedDekBase64 &&
      switch createdDek {
      | Some(d) => unlockedDek == d
      | None => false
      } &&
      pt == journalPlaintext
    | _ => false
    },
    "passphrase re-wrap corrupted DEK or journal decryption",
  )

  assertTrue(
    "Argon2id is typed but returns a clean unavailable error without locking out the KDF interface",
    switch argonRes {
    | Error(SyncCrypto.EncryptionFailed(msg)) => String.includes(msg, "Argon2id")
    | _ => false
    },
    "Argon2id did not return a clean error",
  )

  // 4. Recovery key generation/export/restore/rotation
  let rk1Res = switch createdDek {
  | Some(d) => await SyncCrypto.generateRecoveryKey(~dek=d, ~keyId="rec-1", ~createdAt=1000.0)
  | None => Error(SyncCrypto.EncryptionFailed("no DEK"))
  }
  let rk1 = switch rk1Res {
  | Ok(rk) => Some(rk)
  | Error(_) => None
  }
  let rk1Secret = switch rk1 {
  | Some(rk) => SyncCrypto.exportRecoveryKey(rk)
  | None => ""
  }
  let restoreRes = switch rk1 {
  | Some(rk) => await SyncCrypto.restoreDekWithRecoveryKey(~secretBase64=rk1Secret, ~descriptor=rk.descriptor)
  | None => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let importedRkRes = switch rk1 {
  | Some(rk) => SyncCrypto.importRecoveryKey(~secretBase64=rk1Secret, ~descriptor=rk.descriptor)
  | None => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let importedRestoreRes = switch importedRkRes {
  | Ok(imported) => await SyncCrypto.restoreDekFromRecoveryKey(~recoveryKey=imported)
  | Error(e) => Error(e)
  }
  let badImportRes = switch rk1 {
  | Some(rk) =>
    SyncCrypto.importRecoveryKey(~secretBase64="AAAA", ~descriptor=rk.descriptor)
  | None => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let wrongRestoreRes = switch rk1 {
  | Some(rk) =>
    await SyncCrypto.restoreDekWithRecoveryKey(
      ~secretBase64=flipFirstBase64Char(rk1Secret),
      ~descriptor=rk.descriptor,
    )
  | None => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let tamperedDescriptorRes = switch rk1 {
  | Some(rk) =>
    await SyncCrypto.restoreDekWithRecoveryKey(
      ~secretBase64=rk1Secret,
      ~descriptor={...rk.descriptor, keyId: "rec-tampered"},
    )
  | None => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let restoredWithNewPassphrase = switch restoreRes {
  | Ok(d) =>
    await SyncCrypto.rewrapDekWithPassphrase(
      ~dek=d,
      ~passphrase="restored passphrase",
      ~keyId="key-restored",
      ~kdfAlgorithm=fastKdf,
    )
  | Error(_) => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let unlockRestoredRes = switch restoredWithNewPassphrase {
  | Ok(w) => await SyncCrypto.unlockWithPassphrase(~wrapped=w, ~passphrase="restored passphrase")
  | Error(_) => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let decryptJournalAfterRestore = switch (unlockRestoredRes, journalEnv) {
  | (Ok(d), Some(e)) => await SyncCrypto.decrypt(~dek=d, ~envelope=e)
  | _ => Error(SyncCrypto.DecryptionFailed("missing restored DEK or envelope"))
  }
  let rk2Res = switch (createdDek, rk1) {
  | (Some(d), Some(rk)) =>
    await SyncCrypto.rotateRecoveryKey(
      ~dek=d,
      ~previous=rk.descriptor,
      ~newKeyId="rec-2",
      ~createdAt=2000.0,
    )
  | _ => Error(SyncCrypto.EncryptionFailed("missing DEK or recovery key"))
  }
  let rk2 = switch rk2Res {
  | Ok(rk) => Some(rk)
  | Error(_) => None
  }
  let rk2Secret = switch rk2 {
  | Some(rk) => SyncCrypto.exportRecoveryKey(rk)
  | None => ""
  }
  let restoreRk2Res = switch rk2 {
  | Some(rk) => await SyncCrypto.restoreDekWithRecoveryKey(~secretBase64=rk2Secret, ~descriptor=rk.descriptor)
  | None => Error(SyncCrypto.InvalidPassphraseOrKey)
  }
  let oldSecretAgainstNewRes = switch rk2 {
  | Some(rk) =>
    await SyncCrypto.restoreDekWithRecoveryKey(
      ~secretBase64=rk1Secret,
      ~descriptor=rk.descriptor,
    )
  | None => Error(SyncCrypto.InvalidPassphraseOrKey)
  }

  assertTrue(
    "Recovery key generation/export/import restores the exact DEK and rejects wrong or tampered material",
    switch (
      rk1,
      createdDek,
      restoreRes,
      importedRkRes,
      importedRestoreRes,
      badImportRes,
      wrongRestoreRes,
      tamperedDescriptorRes,
    ) {
    | (
        Some(rk),
        Some(d),
        Ok(restored),
        Ok(imported),
        Ok(importedRestored),
        Error(SyncCrypto.InvalidPassphraseOrKey),
        Error(SyncCrypto.InvalidPassphraseOrKey),
        Error(SyncCrypto.InvalidPassphraseOrKey),
      ) =>
      rk.keyId == "rec-1" &&
      rk.createdAt == 1000.0 &&
      Option.isNone(rk.rotatedFromKeyId) &&
      rk.descriptor.wrapAlgorithm == SyncCrypto.AES_256_GCM &&
      rk.secretBase64 != "" &&
      rk.secretBase64 != d &&
      rk.descriptor.wrappedDekBase64 != "" &&
      rk.descriptor.nonceBase64 != "" &&
      rk1Secret == rk.secretBase64 &&
      restored == d &&
      importedRestored == d &&
      imported.secretBase64 == rk1Secret &&
      imported.descriptor.keyId == "rec-1"
    | _ => false
    },
    "recovery key restore or rejection failed",
  )

  assertTrue(
    "Recovery key restore can re-wrap DEK under a new passphrase without touching existing ciphertext",
    switch (unlockRestoredRes, decryptJournalAfterRestore) {
    | (Ok(restoredDek), Ok(pt)) =>
      switch createdDek {
      | Some(d) => restoredDek == d && pt == journalPlaintext
      | None => false
      }
    | _ => false
    },
    "recovery-restored DEK could not decrypt existing journal",
  )

  assertTrue(
    "Recovery key rotation links rotatedFromKeyId, invalidates the old secret, and restores the DEK",
    switch (rk1, rk2, restoreRk2Res, oldSecretAgainstNewRes) {
    | (Some(oldRk), Some(newRk), Ok(restored), Error(SyncCrypto.InvalidPassphraseOrKey)) =>
      newRk.descriptor.keyId == "rec-2" &&
      newRk.descriptor.rotatedFromKeyId == Some("rec-1") &&
      newRk.secretBase64 != oldRk.secretBase64 &&
      switch createdDek {
      | Some(d) => restored == d
      | None => false
      }
    | _ => false
    },
    "recovery key rotation mismatch",
  )

  // 5. Forward compatibility: newer schema/protocol are reported as preserve-only
  let newerSchema = SyncCrypto.checkCompatibility(
    ~remoteProtocolVersion=currentProtocolVersion,
    ~remoteSchemaVersion=currentSyncSchemaVersion + 1,
  )
  let newerProtocol = SyncCrypto.checkCompatibility(
    ~remoteProtocolVersion=currentProtocolVersion + 1,
    ~remoteSchemaVersion=currentSyncSchemaVersion,
  )
  let compatible = SyncCrypto.checkCompatibility(
    ~remoteProtocolVersion=currentProtocolVersion,
    ~remoteSchemaVersion=currentSyncSchemaVersion,
  )

  assertTrue(
    "Version compatibility reports preserve-only for newer schema/protocol instead of rejecting",
    newerSchema ==
      SyncCrypto.NewerSchemaPreserveOnly({schemaVersion: currentSyncSchemaVersion + 1}) &&
    newerProtocol ==
      SyncCrypto.NewerProtocolPreserveOnly({protocolVersion: currentProtocolVersion + 1}) &&
    compatible == SyncCrypto.Compatible,
    "version compatibility mismatch",
  )

  // 6. Encrypted provider boundary: batches, future schema/op preservation, snapshots
  let idA = DeviceId.fromString(devAUuid)->Result.getOrThrow
  let idB = DeviceId.fromString(devBUuid)->Result.getOrThrow
  let opsA = [
    mkOp(
      ~deviceId=idA,
      ~sequence=1,
      ~payload=createTaskPayload(~entityId="t-1", ~title="Secret alpha title"),
      ~timestamp=2000.0,
    ),
    mkOp(
      ~deviceId=idA,
      ~sequence=2,
      ~payload=EntityUpdate({
        entityKind: TaskEntity,
        entityId: "t-1",
        patch: TaskPatch({...emptyTaskPatch, title: Set("Secret beta title")}),
      }),
      ~timestamp=2001.0,
    ),
  ]

  let encBatchRes = await SyncProvider.encodeEncryptedOperationBatch(
    ~dek,
    ~keyId="key-1",
    ~deviceId=idA,
    ~ops=opsA,
    ~now=3000.0,
  )
  let (encBatchRef, encBatchBlob) = encBatchRes->Result.getOrThrow
  let encBatchRes2 = await SyncProvider.encodeEncryptedOperationBatch(
    ~dek,
    ~keyId="key-1",
    ~deviceId=idA,
    ~ops=opsA,
    ~now=3000.0,
  )
  let (encBatchRef2, encBatchBlob2) = encBatchRes2->Result.getOrThrow
  let wrongDek = (await SyncCrypto.generateDek())->Result.getOrThrow
  let decodedEncBatch = await SyncProvider.decodeEncryptedOperationBatch(~dek, ~raw=encBatchBlob)
  let wrongKeyBatchDecode = await SyncProvider.decodeEncryptedOperationBatch(
    ~dek=wrongDek,
    ~raw=encBatchBlob,
  )
  let tamperedEncBatchBlob = switch SyncCrypto.decodeEnvelope(encBatchBlob) {
  | Ok(env) =>
    SyncCrypto.encodeEnvelope({
      ...env,
      ciphertextBase64: flipFirstBase64Char(env.ciphertextBase64),
    })
  | Error(_) => ""
  }
  let tamperedBatchDecode = await SyncProvider.decodeEncryptedOperationBatch(
    ~dek,
    ~raw=tamperedEncBatchBlob,
  )
  let emptyEncBatch = await SyncProvider.encodeEncryptedOperationBatch(
    ~dek,
    ~keyId="key-1",
    ~deviceId=idA,
    ~ops=[],
    ~now=3000.0,
  )
  let legacyBatchRefJson = switch JSON.Decode.object(SyncProvider.encodeBatchRef(encBatchRef)) {
  | Some(obj) =>
    Dict.delete(obj, "contentChecksum")->ignore
    Dict.delete(obj, "wireChecksum")->ignore
    JSON.Encode.object(obj)
  | None => JSON.Encode.null
  }
  let legacyBatchRefDecoded = SyncProvider.decodeBatchRef(legacyBatchRefJson)
  let mixedEncBatch = await SyncProvider.encodeEncryptedOperationBatch(
    ~dek,
    ~keyId="key-1",
    ~deviceId=idB,
    ~ops=opsA,
    ~now=3000.0,
  )

  assertTrue(
    "Encrypted operation batch hides plaintext, separates logical batchId/contentChecksum from wireChecksum, round-trips, and rejects wrong key/tamper/empty/cross-device",
    encBatchRef.fromSequence == 1 &&
    encBatchRef.toSequence == 2 &&
    encBatchRef.wireChecksum == SyncCodecs.computeChecksum(encBatchBlob) &&
    encBatchRef.checksum == encBatchRef.wireChecksum &&
    encBatchRef.contentChecksum != encBatchRef.wireChecksum &&
    encBatchRef.byteLength == String.length(encBatchBlob) &&
    encBatchRef.batchId == encBatchRef2.batchId &&
    encBatchRef.contentChecksum == encBatchRef2.contentChecksum &&
    encBatchRef.wireChecksum != encBatchRef2.wireChecksum &&
    encBatchBlob != encBatchBlob2 &&
    !String.includes(encBatchBlob, "Secret alpha title") &&
    !String.includes(encBatchBlob, "Secret beta title") &&
    !String.includes(encBatchBlob, "t-1") &&
    !String.includes(encBatchBlob, "takt-op-batch-v1") &&
    String.includes(encBatchBlob, "\"ciphertextBase64\"") &&
    switch decodedEncBatch {
    | Ok(batch) =>
      batch.deviceId == idA &&
      batch.fromSequence == 1 &&
      batch.toSequence == 2 &&
      Array.length(batch.operations) == 2
    | Error(_) => false
    } &&
    switch wrongKeyBatchDecode {
    | Error(SyncProvider.CorruptPayload(_)) => true
    | _ => false
    } &&
    switch tamperedBatchDecode {
    | Error(SyncProvider.CorruptPayload(_)) => true
    | _ => false
    } &&
    switch legacyBatchRefDecoded {
    | Ok(legacy) =>
      legacy.contentChecksum == encBatchRef.wireChecksum &&
      legacy.wireChecksum == encBatchRef.wireChecksum &&
      legacy.checksum == encBatchRef.wireChecksum
    | Error(_) => false
    } &&
    Result.isError(emptyEncBatch) &&
    Result.isError(mixedEncBatch),
    "encrypted operation batch boundary mismatch",
  )

  // 6b. WebDAV retry: re-encrypted same logical batch reuses existing wire bytes and checksum
  let retrySrv = makeMockServer()
  let retryDav = WebDAVProvider.create(
    ~config=makeCfg(~providerId="webdav-retry"),
    ~transport=makeTransport(retrySrv),
  )->Result.getOrThrow
  let firstPushRes = await WebDAVProvider.pushBatch(
    retryDav,
    ~batchRef=encBatchRef,
    ~blob=encBatchBlob,
  )
  let secondPushRes = await WebDAVProvider.pushBatch(
    retryDav,
    ~batchRef=encBatchRef2,
    ~blob=encBatchBlob2,
  )
  let retryBatchPath = `/takt/operations/${devAUuid}/${encBatchRef.batchId}.enc`
  let storedRetryBlob = switch Map.get(retrySrv.files, retryBatchPath) {
  | Some((body, _)) => body
  | None => ""
  }
  let pulledMergedRes = switch secondPushRes {
  | Ok(res) => await WebDAVProvider.pullBatch(retryDav, ~batchRef=res.batchRef)
  | Error(e) => Error(e)
  }
  let pulledStaleRes = await WebDAVProvider.pullBatch(retryDav, ~batchRef=encBatchRef2)
  let mismatchBlobPush = await WebDAVProvider.pushBatch(
    retryDav,
    ~batchRef=encBatchRef,
    ~blob=encBatchBlob2,
  )
  let decodedPulledRetry = switch pulledMergedRes {
  | Ok(blob) => await SyncProvider.decodeEncryptedOperationBatch(~dek, ~raw=blob)
  | Error(_) => Error(SyncProvider.CorruptPayload("pull failed"))
  }
  assertTrue(
    "WebDAV encrypted retry reports alreadyExisted with stored wireChecksum and verifies wire bytes on upload/pull",
    switch (firstPushRes, secondPushRes) {
    | (Ok(r1), Ok(r2)) =>
      !r1.alreadyExisted &&
      r2.alreadyExisted &&
      r2.batchRef.batchId == encBatchRef.batchId &&
      r2.batchRef.contentChecksum == encBatchRef.contentChecksum &&
      r2.batchRef.wireChecksum == encBatchRef.wireChecksum &&
      r2.batchRef.checksum == encBatchRef.wireChecksum &&
      r2.batchRef.byteLength == String.length(encBatchBlob) &&
      storedRetryBlob == encBatchBlob
    | _ => false
    } &&
    switch (pulledMergedRes, pulledStaleRes, mismatchBlobPush, decodedPulledRetry) {
    | (
        Ok(blob),
        Error(SyncProvider.CorruptPayload(_)),
        Error(SyncProvider.CorruptPayload(_)),
        Ok(batch),
      ) =>
      blob == encBatchBlob &&
      batch.deviceId == idA &&
      Array.length(batch.operations) == 2
    | _ => false
    },
    "WebDAV encrypted retry or wire checksum verification mismatch",
  )

  let futureOp: journalOperation = {
    ...mkOp(
      ~deviceId=idA,
      ~sequence=3,
      ~payload=UnknownOperation({
        opType: "entity.annotate_v99",
        entityKind: Some("task"),
        entityId: Some("t-1"),
        rawPayload: JSON.Encode.object(
          Dict.fromArray([("note", JSON.Encode.string("future payload"))]),
        ),
      }),
      ~timestamp=2002.0,
    ),
    schemaVersion: currentSyncSchemaVersion + 1,
    unknownFields: Some(
      Dict.fromArray([("futureOpHeader", JSON.Encode.string("keep-op"))]),
    ),
  }
  let futureBatch: SyncProvider.operationBatch = {
    format: "takt-op-batch-v1",
    protocolVersion: currentProtocolVersion,
    schemaVersion: currentSyncSchemaVersion + 1,
    deviceId: idA,
    fromSequence: 1,
    toSequence: 3,
    operations: Array.concat(
      opsA->Array.map(SyncCodecs.encodeJournalOperation),
      [SyncCodecs.encodeJournalOperation(futureOp)],
    ),
    unknownFields: Some(
      Dict.fromArray([("futureBatchField", JSON.Encode.string("keep-batch"))]),
    ),
  }
  let futureEncRes = await SyncProvider.encodeEncryptedOperationBatchFromBatch(
    ~dek,
    ~keyId="key-1",
    ~batch=futureBatch,
    ~now=3010.0,
  )
  let (_, futureEncBlob) = futureEncRes->Result.getOrThrow
  let decodedFutureBatch = (
    await SyncProvider.decodeEncryptedOperationBatch(~dek, ~raw=futureEncBlob)
  )->Result.getOrThrow
  let reencodedFutureBatch = SyncProvider.encodeOperationBatchJson(decodedFutureBatch)
  let futureOpDecodedOk = switch SyncCodecs.decodeJournalOperation(
    decodedFutureBatch.operations->Array.getUnsafe(2),
  ) {
  | Ok(op) =>
    op.schemaVersion == currentSyncSchemaVersion + 1 &&
    switch op.unknownFields {
    | Some(extra) => Codecs.getString(extra, "futureOpHeader") == Ok("keep-op")
    | None => false
    } &&
    switch op.payload {
    | UnknownOperation({opType, entityKind, entityId, rawPayload}) =>
      opType == "entity.annotate_v99" &&
      entityKind == Some("task") &&
      entityId == Some("t-1") &&
      String.includes(JSON.stringify(rawPayload), "future payload")
    | _ => false
    }
  | Error(_) => false
  }
  let futureBatchUnknownOk = switch decodedFutureBatch.unknownFields {
  | Some(extra) => Codecs.getString(extra, "futureBatchField") == Ok("keep-batch")
  | None => false
  }

  assertTrue(
    "Encrypted batch round-trip preserves newer schemaVersion, unknown future op type, and unknown fields",
    decodedFutureBatch.schemaVersion == currentSyncSchemaVersion + 1 &&
    decodedFutureBatch.protocolVersion == currentProtocolVersion &&
    futureBatchUnknownOk &&
    futureOpDecodedOk &&
    !String.includes(futureEncBlob, "future payload") &&
    !String.includes(futureEncBlob, "keep-batch") &&
    String.includes(reencodedFutureBatch, "keep-batch") &&
    String.includes(reencodedFutureBatch, "future payload") &&
    String.includes(reencodedFutureBatch, "entity.annotate_v99"),
    "future schema/op preservation through encrypted batch failed",
  )

  // 6c. Manifest boundary: unknown fields/future schema preserved through plaintext & encrypted codecs
  let futureManifestForEnc: SyncProvider.manifest = {
    protocolVersion: currentProtocolVersion,
    schemaVersion: currentSyncSchemaVersion + 1,
    revision: 7,
    updatedAt: 3030.0,
    observedVector: VersionVector.set(VersionVector.empty(), idA, 2),
    batches: [encBatchRef],
    latestSnapshot: None,
    encryptionKeyId: Some("key-1"),
    unknownFields: Some(
      Dict.fromArray([
        ("futureManifestField", JSON.Encode.string("keep-manifest")),
        (
          "futureNested",
          JSON.Encode.object(Dict.fromArray([("version", JSON.Encode.float(99.0))])),
        ),
      ]),
    ),
  }
  let plainManifestRoundTrip = SyncProvider.decodeManifest(
    SyncProvider.encodeManifest(futureManifestForEnc),
  )
  let encManifestRes = await SyncProvider.encodeEncryptedManifest(
    ~dek,
    ~keyId="key-1",
    ~manifest=futureManifestForEnc,
  )
  let encManifestBlob = encManifestRes->Result.getOrThrow
  let decodedEncManifest = await SyncProvider.decodeEncryptedManifest(~dek, ~raw=encManifestBlob)
  let wrongKeyEncManifest = await SyncProvider.decodeEncryptedManifest(
    ~dek=wrongDek,
    ~raw=encManifestBlob,
  )
  let tamperedEncManifestBlob = switch SyncCrypto.decodeEnvelope(encManifestBlob) {
  | Ok(env) =>
    SyncCrypto.encodeEnvelope({
      ...env,
      ciphertextBase64: flipFirstBase64Char(env.ciphertextBase64),
    })
  | Error(_) => ""
  }
  let tamperedEncManifest = await SyncProvider.decodeEncryptedManifest(
    ~dek,
    ~raw=tamperedEncManifestBlob,
  )
  let manifestUnknownOk = (m: SyncProvider.manifest) =>
    m.schemaVersion == currentSyncSchemaVersion + 1 &&
    m.revision == 7 &&
    m.encryptionKeyId == Some("key-1") &&
    switch m.unknownFields {
    | Some(extra) =>
      Codecs.getString(extra, "futureManifestField") == Ok("keep-manifest") &&
      switch Dict.get(extra, "futureNested")->Option.map(v => JSON.stringify(v)) {
      | Some(raw) => String.includes(raw, "99")
      | None => false
      }
    | None => false
    }
  assertTrue(
    "Manifest codecs preserve unknown fields/future schema and encrypted manifest round-trips with tamper rejection",
    switch (plainManifestRoundTrip, decodedEncManifest) {
    | (Ok(plain), Ok(encrypted)) => manifestUnknownOk(plain) && manifestUnknownOk(encrypted)
    | _ => false
    } &&
    !String.includes(encManifestBlob, "keep-manifest") &&
    !String.includes(encManifestBlob, "futureManifestField") &&
    String.includes(SyncProvider.encodeManifest(futureManifestForEnc), "keep-manifest") &&
    switch wrongKeyEncManifest {
    | Error(SyncProvider.CorruptPayload(_)) => true
    | _ => false
    } &&
    switch tamperedEncManifest {
    | Error(SyncProvider.CorruptPayload(_)) => true
    | _ => false
    },
    "manifest unknown-field/encrypted boundary mismatch",
  )

  let snapState = JSON.Encode.object(
    Dict.fromArray([("note", JSON.Encode.string("snapshot secret data"))]),
  )
  let snapStateRaw = JSON.stringify(snapState)
  let snap: snapshot = {
    id: "snap-secret-1",
    schemaVersion: currentSyncSchemaVersion,
    protocolVersion: currentProtocolVersion,
    createdAt: 3020.0,
    coveredVector: VersionVector.set(VersionVector.empty(), idA, 2),
    checksum: SyncCodecs.computeChecksum(snapStateRaw),
    state: snapState,
  }
  let snapEncRes = await SyncProvider.encodeEncryptedSnapshot(
    ~dek,
    ~keyId="key-1",
    ~snap,
    ~now=3020.0,
  )
  let (snapRef, snapBlob) = snapEncRes->Result.getOrThrow
  let decodedSnapRes = await SyncProvider.decodeEncryptedSnapshot(~dek, ~raw=snapBlob)
  let wrongKeySnapRes = await SyncProvider.decodeEncryptedSnapshot(~dek=wrongDek, ~raw=snapBlob)
  let tamperedSnapBlob = switch SyncCrypto.decodeEnvelope(snapBlob) {
  | Ok(env) =>
    SyncCrypto.encodeEnvelope({
      ...env,
      ciphertextBase64: flipFirstBase64Char(env.ciphertextBase64),
    })
  | Error(_) => ""
  }
  let tamperedSnapRes = await SyncProvider.decodeEncryptedSnapshot(
    ~dek,
    ~raw=tamperedSnapBlob,
  )
  let snapshotRoundTripOk = switch decodedSnapRes {
  | Ok(decoded) =>
    decoded.id == snap.id &&
    decoded.schemaVersion == snap.schemaVersion &&
    decoded.protocolVersion == snap.protocolVersion &&
    decoded.createdAt == snap.createdAt &&
    decoded.checksum == snap.checksum &&
    VersionVector.isEqual(decoded.coveredVector, snap.coveredVector) &&
    JSON.stringify(decoded.state) == snapStateRaw
  | Error(_) => false
  }

  assertTrue(
    "Encrypted snapshot round-trips opaque state, derives wire snapshotId, and rejects wrong key/tamper",
    String.startsWith(snapRef.snapshotId, "snap-secret-1-") &&
    snapRef.snapshotId != snap.id &&
    snapRef.checksum == SyncCodecs.computeChecksum(snapBlob) &&
    snapRef.byteLength == String.length(snapBlob) &&
    !String.includes(snapBlob, "snapshot secret data") &&
    !String.includes(snapBlob, "snap-secret-1") &&
    snapshotRoundTripOk &&
    switch wrongKeySnapRes {
    | Error(SyncProvider.CorruptPayload(_)) => true
    | _ => false
    } &&
    switch tamperedSnapRes {
    | Error(SyncProvider.CorruptPayload(_)) => true
    | _ => false
    },
    "encrypted snapshot boundary mismatch",
  )

  // 7. Full encrypted coordinator sync over mock WebDAV, wrong-key safety, schema preservation
  let srv = makeMockServer()
  let davA = WebDAVProvider.create(
    ~config=makeCfg(~providerId="webdav-e2ee"),
    ~transport=makeTransport(srv),
  )->Result.getOrThrow
  let (sA, eA, idAEngine) = await openEngine("yatl_p4_a", devAUuid)
  let (sB, eB, _) = await openEngine("yatl_p4_b", devBUuid)
  let (sC, eC, _) = await openEngine("yatl_p4_c", devCUuid)
  let encConfig: SyncCoordinator.encryptionConfig = {dek, keyId: "key-1"}

  let _ = await SyncEngine.appendLocalOperation(
    eA,
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "t-1",
      data: Codecs.encodeTask(makeTask(~id="t-1", ~title="Encrypted alpha title")),
      position: Some("V"),
      containerKey: Some("date:2026-12-20"),
    }),
    ~timestamp=4000.0,
  )
  let _ = await SyncEngine.appendLocalOperation(
    eA,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "t-1",
      patch: TaskPatch({...emptyTaskPatch, title: Set("Encrypted alpha updated")}),
    }),
    ~timestamp=4001.0,
  )
  let _ = await SyncEngine.appendLocalOperation(
    eA,
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "t-2",
      data: Codecs.encodeTask(makeTask(~id="t-2", ~title="Encrypted beta title")),
      position: Some("k"),
      containerKey: Some("date:2026-12-20"),
    }),
    ~timestamp=4002.0,
  )

  let coordA = SyncCoordinator.create(eA)
  SyncCoordinator.registerProvider(coordA, WebDAVProvider.asAdapter(davA))
  let syncA = await SyncCoordinator.syncProvider(
    coordA,
    ~providerId="webdav-e2ee",
    ~now=4010.0,
    ~encryption=Some(encConfig),
  )
  let batchPaths = []
  srv.files->Map.forEachWithKey((_, k) => {
    if (
      String.startsWith(k, `/takt/operations/${DeviceId.toString(idAEngine)}/`) &&
      String.endsWith(k, ".enc")
    ) {
      Array.push(batchPaths, k)
    }
  })
  let storedBatchBlob = switch batchPaths->Array.get(0)->Option.flatMap(p => Map.get(srv.files, p)) {
  | Some((body, _)) => body
  | None => ""
  }
  let manifestRawAfterA = switch Map.get(srv.files, "/takt/manifest.enc") {
  | Some((body, _)) => body
  | None => ""
  }
  let manifestAfterA = SyncProvider.decodeManifest(manifestRawAfterA)

  assertTrue(
    "Encrypted coordinator pushes one opaque batch and manifest with encryptionKeyId; plaintext never reaches WebDAV",
    switch syncA {
    | Ok(out) =>
      out.pushedBatches == 1 &&
      out.pushedOperations == 3 &&
      VersionVector.get(out.state.acknowledgedVector, idAEngine) == 3
    | Error(_) => false
    } &&
    Array.length(batchPaths) == 1 &&
    String.length(storedBatchBlob) > 0 &&
    !String.includes(storedBatchBlob, "Encrypted alpha title") &&
    !String.includes(storedBatchBlob, "Encrypted beta title") &&
    !String.includes(storedBatchBlob, "t-1") &&
    !String.includes(storedBatchBlob, "takt-op-batch-v1") &&
    String.includes(storedBatchBlob, "\"ciphertextBase64\"") &&
    switch manifestAfterA {
    | Ok(m) =>
      m.encryptionKeyId == Some("key-1") &&
      m.schemaVersion == currentSyncSchemaVersion &&
      Array.length(m.batches) == 1
    | Error(_) => false
    },
    "encrypted coordinator push leaked plaintext or manifest mismatch",
  )

  let davB = WebDAVProvider.create(
    ~config=makeCfg(~providerId="webdav-e2ee"),
    ~transport=makeTransport(srv),
  )->Result.getOrThrow
  let coordB = SyncCoordinator.create(eB)
  SyncCoordinator.registerProvider(coordB, WebDAVProvider.asAdapter(davB))
  let syncB1 = await SyncCoordinator.syncProvider(
    coordB,
    ~providerId="webdav-e2ee",
    ~now=4020.0,
    ~encryption=Some(encConfig),
  )
  let syncB2 = await SyncCoordinator.syncProvider(
    coordB,
    ~providerId="webdav-e2ee",
    ~now=4021.0,
    ~encryption=Some(encConfig),
  )
  assertTrue(
    "Device B decrypts the WebDAV batch, converges, and repeated encrypted sync is idempotent",
    switch (syncB1, syncB2) {
    | (Ok(r1), Ok(r2)) =>
      r1.pulledBatches == 1 &&
      r1.pulledReport.applied == 3 &&
      r2.pulledBatches == 0 &&
      r2.pushedBatches == 0
    | _ => false
    } &&
    Map.get(eB.replayState.tasks, "t-1")->Option.mapOr("", t => t.title) ==
      "Encrypted alpha updated" &&
    Option.isSome(Map.get(eB.replayState.tasks, "t-2")),
    "encrypted Device B pull or idempotency mismatch",
  )

  let _ = await SyncEngine.appendLocalOperation(
    eB,
    ~payload=EntityUpdate({
      entityKind: TaskEntity,
      entityId: "t-2",
      patch: TaskPatch({...emptyTaskPatch, title: Set("B encrypted edit")}),
    }),
    ~timestamp=4030.0,
  )
  // Simulate a future client bumping manifest schemaVersion; B must preserve it.
  switch Map.get(srv.files, "/takt/manifest.enc") {
  | Some((raw, _)) =>
    switch SyncProvider.decodeManifest(raw) {
    | Ok(m) =>
      let futureManifest: SyncProvider.manifest = {
        ...m,
        schemaVersion: currentSyncSchemaVersion + 1,
        revision: m.revision + 1,
        updatedAt: 4035.0,
        unknownFields: Some(
          Dict.fromArray([("futureManifestField", JSON.Encode.string("keep-manifest"))]),
        ),
      }
      Map.set(
        srv.files,
        "/takt/manifest.enc",
        (SyncProvider.encodeManifest(futureManifest), nextEtag(srv)),
      )
    | Error(_) => ()
    }
  | None => ()
  }
  let syncB3 = await SyncCoordinator.syncProvider(
    coordB,
    ~providerId="webdav-e2ee",
    ~now=4040.0,
    ~encryption=Some(encConfig),
  )
  let manifestAfterB3 = switch Map.get(srv.files, "/takt/manifest.enc") {
  | Some((raw, _)) => SyncProvider.decodeManifest(raw)
  | None => Error(SyncProvider.CorruptPayload("manifest missing"))
  }
  let bBatchPaths = []
  srv.files->Map.forEachWithKey((_, k) => {
    if String.startsWith(k, `/takt/operations/${devBUuid}/`) && String.endsWith(k, ".enc") {
      Array.push(bBatchPaths, k)
    }
  })
  let bBatchBlob = switch bBatchPaths->Array.get(0)->Option.flatMap(p => Map.get(srv.files, p)) {
  | Some((body, _)) => body
  | None => ""
  }
  assertTrue(
    "Coordinator preserves newer remote schemaVersion and keeps uploaded B batch encrypted",
    switch syncB3 {
    | Ok(out) => out.pushedBatches == 1 && out.pushedOperations == 1
    | Error(_) => false
    } &&
    Array.length(bBatchPaths) == 1 &&
    String.length(bBatchBlob) > 0 &&
    !String.includes(bBatchBlob, "B encrypted edit") &&
    switch manifestAfterB3 {
    | Ok(m) =>
      m.schemaVersion == currentSyncSchemaVersion + 1 &&
      m.encryptionKeyId == Some("key-1") &&
      Array.length(m.batches) == 2 &&
      m.unknownFields->Option.mapOr(
        false,
        extra => Codecs.getString(extra, "futureManifestField") == Ok("keep-manifest"),
      )
    | Error(_) => false
    } &&
    Map.get(eB.replayState.tasks, "t-2")->Option.mapOr("", t => t.title) == "B encrypted edit",
    "newer schema preservation or encrypted B upload mismatch",
  )

  let davC = WebDAVProvider.create(
    ~config=makeCfg(~providerId="webdav-e2ee"),
    ~transport=makeTransport(srv),
  )->Result.getOrThrow
  let coordC = SyncCoordinator.create(eC)
  SyncCoordinator.registerProvider(coordC, WebDAVProvider.asAdapter(davC))
  let manifestRevBefore = switch manifestAfterB3 {
  | Ok(m) => m.revision
  | Error(_) => -1
  }
  let fileCountBefore = Map.size(srv.files)
  let wrongSyncC = await SyncCoordinator.syncProvider(
    coordC,
    ~providerId="webdav-e2ee",
    ~now=4050.0,
    ~encryption=Some({dek: wrongDek, keyId: "key-1"}),
  )
  let manifestAfterWrong = switch Map.get(srv.files, "/takt/manifest.enc") {
  | Some((raw, _)) => SyncProvider.decodeManifest(raw)
  | None => Error(SyncProvider.CorruptPayload("manifest missing"))
  }
  let providerStateC = await SyncStorage.loadProviderSyncState(sC, ~providerId="webdav-e2ee")
  assertTrue(
    "Wrong DEK fails cleanly without mutating local state, advancing sync metadata, or changing remote storage",
    switch wrongSyncC {
    | Error(failure) =>
      switch failure.error {
      | SyncEngine.SyncFailed(msg) => String.includes(msg, "Decryption failed")
      | _ => false
      }
    | Ok(_) => false
    } &&
    Map.size(eC.replayState.tasks) == 0 &&
    VersionVector.get(eC.contiguousVector, idAEngine) == 0 &&
    Map.size(srv.files) == fileCountBefore &&
    switch manifestAfterWrong {
    | Ok(m) => m.revision == manifestRevBefore
    | Error(_) => false
    } &&
    switch providerStateC {
    | Ok(Some(ps)) =>
      VersionVector.get(ps.acknowledgedVector, idAEngine) == 0 &&
      Option.isNone(ps.lastSuccessfulSync) &&
      switch ps.status {
      | ErrorStatus(_) => true
      | _ => false
      }
    | _ => false
    },
    "wrong-key sync failure safety violated",
  )

  // 8. Encrypted coordinator retry after manifest conflict reuses first uploaded wire ref
  let retryCoordSrv = makeMockServer()
  let baseRetryCoordTransport = makeTransport(retryCoordSrv)
  let rejectFirstManifestPut = ref(true)
  let flakyRetryTransport: WebDAVProvider.transport = async req => {
    let isManifestPut = switch req.method {
    | PUT => urlToPath(req.url) == "/takt/manifest.enc"
    | _ => false
    }
    if isManifestPut && rejectFirstManifestPut.contents {
      rejectFirstManifestPut := false
      Ok({status: 412, headers: Dict.make(), body: "Precondition Failed"})
    } else {
      await baseRetryCoordTransport(req)
    }
  }
  let davRetryCoord = WebDAVProvider.create(
    ~config=makeCfg(~providerId="webdav-retry-coord"),
    ~transport=flakyRetryTransport,
  )->Result.getOrThrow
  let (sRetry, eRetry, _) = await openEngine("yatl_p4_retry_coord", devCUuid)
  let _ = await SyncEngine.appendLocalOperation(
    eRetry,
    ~payload=EntityCreate({
      entityKind: TaskEntity,
      entityId: "t-retry",
      data: Codecs.encodeTask(makeTask(~id="t-retry", ~title="Retry encrypted title")),
      position: Some("V"),
      containerKey: Some("date:2026-12-20"),
    }),
    ~timestamp=4060.0,
  )
  let coordRetry = SyncCoordinator.create(eRetry)
  SyncCoordinator.registerProvider(coordRetry, WebDAVProvider.asAdapter(davRetryCoord))
  let syncRetry = await SyncCoordinator.syncProvider(
    coordRetry,
    ~providerId="webdav-retry-coord",
    ~now=4070.0,
    ~encryption=Some(encConfig),
  )
  let manifestRetryRaw = switch Map.get(retryCoordSrv.files, "/takt/manifest.enc") {
  | Some((raw, _)) => SyncProvider.decodeManifest(raw)
  | None => Error(SyncProvider.CorruptPayload("manifest missing"))
  }
  let retryCoordBatchHeadCount = ref(0)
  retryCoordSrv.requests->Array.forEach(req => {
    let isBatchHead = switch req.method {
    | HEAD => String.includes(req.url, "/operations/")
    | _ => false
    }
    if isBatchHead {
      retryCoordBatchHeadCount := retryCoordBatchHeadCount.contents + 1
    }
  })
  let retryCoordPullRes = switch manifestRetryRaw {
  | Ok(m) if Array.length(m.batches) == 1 =>
    await WebDAVProvider.pullBatch(davRetryCoord, ~batchRef=m.batches->Array.getUnsafe(0))
  | _ => Error(SyncProvider.CorruptPayload("manifest batch missing"))
  }
  let retryCoordDecoded = switch retryCoordPullRes {
  | Ok(blob) => await SyncProvider.decodeEncryptedOperationBatch(~dek, ~raw=blob)
  | Error(_) => Error(SyncProvider.CorruptPayload("pull failed"))
  }
  assertTrue(
    "Encrypted coordinator retry after manifest conflict reuses first uploaded wire ref",
    !rejectFirstManifestPut.contents &&
    switch syncRetry {
    | Ok(out) => out.pushedBatches == 1 && out.pushedOperations == 1
    | Error(_) => false
    } &&
    retryCoordBatchHeadCount.contents == 1 &&
    switch (manifestRetryRaw, retryCoordPullRes, retryCoordDecoded) {
    | (Ok(m), Ok(blob), Ok(batch)) =>
      m.encryptionKeyId == Some("key-1") &&
      (m.batches->Array.getUnsafe(0)).wireChecksum == SyncCodecs.computeChecksum(blob) &&
      batch.deviceId == DeviceId.fromString(devCUuid)->Result.getOrThrow &&
      Array.length(batch.operations) == 1
    | _ => false
    },
    "coordinator encrypted manifest-conflict retry mismatch",
  )
  Storage.close(sRetry)

  Storage.close(sA)
  Storage.close(sB)
  Storage.close(sC)

  {"passed": passed.contents, "failed": failed.contents}
}
