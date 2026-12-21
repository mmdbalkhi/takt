// Phase 4 Client-Side E2EE Tests: AES-256-GCM envelopes, KEK->DEK hierarchy,
// passphrase re-wrap, recovery key lifecycle, tamper detection, and forward compatibility.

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

let flipFirstBase64Char = (value: string): string => {
  let first = String.slice(value, ~start=0, ~end=1)
  let replacement = first == "A" ? "B" : "A"
  replacement ++ String.slice(value, ~start=1)
}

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
      e1.nonceBase64 != e2.nonceBase64 &&
      e1.ciphertextBase64 != e2.ciphertextBase64
    | _ => false
    },
    "nonce/ciphertext reuse or envelope metadata mismatch",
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
  let unsupportedVersionRes = switch env1 {
  | Some(e) => await SyncCrypto.decrypt(~dek, ~envelope={...e, envelopeVersion: 99})
  | None => Error(SyncCrypto.DecryptionFailed("no envelope"))
  }
  let unsupportedCipherRes = SyncCrypto.decodeEnvelope(
    "{\"envelopeVersion\":1,\"protocolVersion\":1,\"schemaVersion\":2,\"keyId\":\"k\",\"cipher\":\"CHACHA20-POLY1305\",\"nonceBase64\":\"AAAA\",\"aadBase64\":null,\"ciphertextBase64\":\"AAAA\"}",
  )

  assertTrue(
    "Tampering ciphertext, AAD, keyId, or schema version fails AES-GCM authentication",
    switch (tamperedCipherRes, tamperedAadRes, tamperedKeyIdRes, tamperedSchemaRes) {
    | (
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
  let fastKdf: SyncCrypto.kdfAlgorithm = SyncCrypto.PBKDF2_SHA256({iterations: 1000})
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
    switch (wrapped1, createdDek, wrongUnlockRes, unlockRes) {
    | (Some(w), Some(d), Error(SyncCrypto.InvalidPassphraseOrKey), Ok(unlocked)) =>
      w.keyId == "key-1" &&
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
    "Recovery key generation/export restores the exact DEK and rejects wrong or tampered material",
    switch (rk1, createdDek, restoreRes, wrongRestoreRes, tamperedDescriptorRes) {
    | (Some(rk), Some(d), Ok(restored), Error(SyncCrypto.InvalidPassphraseOrKey), Error(SyncCrypto.InvalidPassphraseOrKey)) =>
      rk.keyId == "rec-1" &&
      rk.createdAt == 1000.0 &&
      Option.isNone(rk.rotatedFromKeyId) &&
      rk.secretBase64 != "" &&
      rk.secretBase64 != d &&
      rk.descriptor.wrappedDekBase64 != "" &&
      rk.descriptor.nonceBase64 != "" &&
      rk1Secret == rk.secretBase64 &&
      restored == d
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

  {"passed": passed.contents, "failed": failed.contents}
}
