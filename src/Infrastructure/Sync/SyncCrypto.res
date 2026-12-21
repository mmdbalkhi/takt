// Phase 4 — Client-Side E2EE & Forward-Compatible Versioning.
//
// Invariants:
// - All sync payloads (batches, snapshots, sensitive manifest metadata) are encrypted
//   CLIENT-SIDE before transport via Web Crypto API AES-256-GCM with unique random nonces.
// - Key hierarchy separates KEK (Key Encryption Key, derived from passphrase or recovery key)
//   from DEK (Data Encryption Key, randomly generated per vault and wrapped by KEK).
// - KDF is swappable: PBKDF2-SHA256 is the initial Web Crypto implementation while
//   Argon2id remains a typed, cleanly unavailable option until WASM integration is chosen.
// - Servers never see plaintext task titles, descriptions, tags, dates, or domain structure.

open SyncTypes

type cipherSuite =
  | AES_256_GCM

type kdfAlgorithm =
  | PBKDF2_SHA256({iterations: int})
  | Argon2id({memoryKiB: int, iterations: int, parallelism: int})

type kdfParams = {
  algorithm: kdfAlgorithm,
  saltBase64: string,
}

type wrappedKey = {
  keyId: string,
  wrapAlgorithm: cipherSuite,
  kdfParams: kdfParams,
  nonceBase64: string,
  wrappedDekBase64: string,
}

type recoveryKeyDescriptor = {
  keyId: string,
  createdAt: Types.timestamp,
  rotatedFromKeyId: option<string>,
  wrappedDekBase64: string,
  nonceBase64: string,
}

// Wire-level encrypted envelope stored inside immutable batches and snapshots.
type encryptedEnvelope = {
  envelopeVersion: int,
  protocolVersion: protocolVersion,
  schemaVersion: syncSchemaVersion,
  keyId: string,
  cipher: cipherSuite,
  nonceBase64: string, // Unique 96-bit random nonce per encryption
  aadBase64: option<string>, // Authenticated unencrypted context (e.g., keyId, version)
  ciphertextBase64: string,
}

type cryptoError =
  | WebCryptoUnavailable
  | InvalidPassphraseOrKey
  | UnsupportedEnvelopeVersion(int)
  | UnsupportedCipher(string)
  | DecryptionFailed(string)
  | EncryptionFailed(string)

// Raw 256-bit key material encoded as standard base64.
// Never persisted in plaintext outside the client; DEK is wrapped by KEK before storage.
type dek = string

type recoveryKey = {
  keyId: string,
  createdAt: Types.timestamp,
  rotatedFromKeyId: option<string>,
  secretBase64: string, // Exportable 256-bit recovery secret; never uploaded to the server
  descriptor: recoveryKeyDescriptor, // Descriptor is safe to store with wrapped vault metadata
}

let envelopeVersion = 1
let dekByteLength = 32
let nonceByteLength = 12
let saltByteLength = 16
let defaultPbkdf2Iterations = 210000
let defaultKdfAlgorithm: kdfAlgorithm = PBKDF2_SHA256({iterations: defaultPbkdf2Iterations})

// --- Web Crypto raw bindings (real browser/Node subtle implementation) ---

let webCryptoAvailable: unit => bool = %raw(`function () {
  return typeof globalThis !== 'undefined' &&
    !!globalThis.crypto &&
    !!globalThis.crypto.subtle &&
    typeof globalThis.crypto.getRandomValues === 'function';
}`)

let randomBytesBase64: int => string = %raw(`function (byteLength) {
  if (typeof globalThis === 'undefined' || !globalThis.crypto || typeof globalThis.crypto.getRandomValues !== 'function') {
    throw new Error('Web Crypto getRandomValues is unavailable.');
  }
  const bytes = new Uint8Array(byteLength);
  globalThis.crypto.getRandomValues(bytes);
  let bin = '';
  for (let i = 0; i < bytes.length; i++) bin += String.fromCharCode(bytes[i]);
  return btoa(bin);
}`)

let base64DecodedLength: string => int = %raw(`function (b64) {
  if (typeof b64 !== 'string' || b64.length === 0) return -1;
  try {
    return atob(b64).length;
  } catch (_e) {
    return -1;
  }
}`)

let utf8ToBase64: string => string = %raw(`function (input) {
  const bytes = new TextEncoder().encode(input);
  let bin = '';
  for (let i = 0; i < bytes.length; i++) bin += String.fromCharCode(bytes[i]);
  return btoa(bin);
}`)

let base64ToUtf8: string => string = %raw(`function (b64) {
  const bin = atob(b64);
  const bytes = new Uint8Array(bin.length);
  for (let i = 0; i < bin.length; i++) bytes[i] = bin.charCodeAt(i);
  return new TextDecoder().decode(bytes);
}`)

let extractJsError: 'a => string = %raw(`function (err) {
  if (!err) return 'Unknown crypto error';
  if (typeof err === 'string') return err;
  if (err.message) return String(err.message);
  return String(err);
}`)

let derivePbkdf2Sha256BitsBase64: (string, string, int) => promise<string> = %raw(`async function (passphrase, saltBase64, iterations) {
  function b64ToBytes(b64) {
    const bin = atob(b64);
    const out = new Uint8Array(bin.length);
    for (let i = 0; i < bin.length; i++) out[i] = bin.charCodeAt(i);
    return out;
  }
  function bytesToB64(bytes) {
    let bin = '';
    for (let i = 0; i < bytes.length; i++) bin += String.fromCharCode(bytes[i]);
    return btoa(bin);
  }
  const subtle = globalThis.crypto.subtle;
  const enc = new TextEncoder();
  const keyMaterial = await subtle.importKey(
    'raw',
    enc.encode(passphrase),
    'PBKDF2',
    false,
    ['deriveBits']
  );
  const bits = await subtle.deriveBits(
    {
      name: 'PBKDF2',
      hash: 'SHA-256',
      salt: b64ToBytes(saltBase64),
      iterations: iterations,
    },
    keyMaterial,
    256
  );
  return bytesToB64(new Uint8Array(bits));
}`)

let aesGcmEncryptUtf8: (string, string, string, string) => promise<string> = %raw(`async function (keyBase64, nonceBase64, plaintext, aad) {
  function b64ToBytes(b64) {
    const bin = atob(b64);
    const out = new Uint8Array(bin.length);
    for (let i = 0; i < bin.length; i++) out[i] = bin.charCodeAt(i);
    return out;
  }
  function bytesToB64(bytes) {
    let bin = '';
    for (let i = 0; i < bytes.length; i++) bin += String.fromCharCode(bytes[i]);
    return btoa(bin);
  }
  const subtle = globalThis.crypto.subtle;
  const enc = new TextEncoder();
  const key = await subtle.importKey(
    'raw',
    b64ToBytes(keyBase64),
    { name: 'AES-GCM' },
    false,
    ['encrypt']
  );
  const ciphertext = await subtle.encrypt(
    {
      name: 'AES-GCM',
      iv: b64ToBytes(nonceBase64),
      additionalData: enc.encode(aad),
      tagLength: 128,
    },
    key,
    enc.encode(plaintext)
  );
  return bytesToB64(new Uint8Array(ciphertext));
}`)

let aesGcmDecryptUtf8: (string, string, string, string) => promise<string> = %raw(`async function (keyBase64, nonceBase64, ciphertextBase64, aad) {
  function b64ToBytes(b64) {
    const bin = atob(b64);
    const out = new Uint8Array(bin.length);
    for (let i = 0; i < bin.length; i++) out[i] = bin.charCodeAt(i);
    return out;
  }
  const subtle = globalThis.crypto.subtle;
  const enc = new TextEncoder();
  const key = await subtle.importKey(
    'raw',
    b64ToBytes(keyBase64),
    { name: 'AES-GCM' },
    false,
    ['decrypt']
  );
  const plaintext = await subtle.decrypt(
    {
      name: 'AES-GCM',
      iv: b64ToBytes(nonceBase64),
      additionalData: enc.encode(aad),
      tagLength: 128,
    },
    key,
    b64ToBytes(ciphertextBase64)
  );
  return new TextDecoder().decode(new Uint8Array(plaintext));
}`)

// --- Helpers ---

let cipherSuiteToString = (cipher: cipherSuite): string =>
  switch cipher {
  | AES_256_GCM => "AES-256-GCM"
  }

let cipherSuiteFromString = (raw: string): result<cipherSuite, cryptoError> =>
  switch raw {
  | "AES-256-GCM" => Ok(AES_256_GCM)
  | other => Error(UnsupportedCipher(other))
  }

let isValidKeyMaterial = (keyBase64: string): bool =>
  base64DecodedLength(keyBase64) == dekByteLength

let kdfAlgorithmToJson = (algorithm: kdfAlgorithm): JSON.t =>
  switch algorithm {
  | PBKDF2_SHA256({iterations}) =>
    JSON.Encode.object(
      Dict.fromArray([
        ("algorithm", JSON.Encode.string("PBKDF2_SHA256")),
        ("iterations", JSON.Encode.float(Int.toFloat(iterations))),
      ]),
    )
  | Argon2id({memoryKiB, iterations, parallelism}) =>
    JSON.Encode.object(
      Dict.fromArray([
        ("algorithm", JSON.Encode.string("Argon2id")),
        ("memoryKiB", JSON.Encode.float(Int.toFloat(memoryKiB))),
        ("iterations", JSON.Encode.float(Int.toFloat(iterations))),
        ("parallelism", JSON.Encode.float(Int.toFloat(parallelism))),
      ]),
    )
  }

let wrapAad = (~keyId: string, ~params: kdfParams): string =>
  JSON.stringify(
    JSON.Encode.array([
      JSON.Encode.string("takt-kek-wrap-v1"),
      JSON.Encode.string(keyId),
      kdfAlgorithmToJson(params.algorithm),
      JSON.Encode.string(params.saltBase64),
    ]),
  )

let recoveryAad = (~keyId: string, ~rotatedFromKeyId: option<string>): string =>
  JSON.stringify(
    JSON.Encode.array([
      JSON.Encode.string("takt-recovery-wrap-v1"),
      JSON.Encode.string(keyId),
      switch rotatedFromKeyId {
      | None => JSON.Encode.null
      | Some(id) => JSON.Encode.string(id)
      },
    ]),
  )

let envelopeAad = (
  ~keyId: string,
  ~protocolVersion: protocolVersion,
  ~schemaVersion: syncSchemaVersion,
  ~cipher: cipherSuite,
  ~callerAad: option<string>,
): string =>
  JSON.stringify(
    JSON.Encode.array([
      JSON.Encode.string("takt-envelope-v1"),
      JSON.Encode.string(keyId),
      JSON.Encode.float(Int.toFloat(protocolVersion)),
      JSON.Encode.float(Int.toFloat(schemaVersion)),
      JSON.Encode.string(cipherSuiteToString(cipher)),
      switch callerAad {
      | None => JSON.Encode.null
      | Some(aad) => JSON.Encode.string(aad)
      },
    ]),
  )

let cryptoErrorToString = (err: cryptoError): string =>
  switch err {
  | WebCryptoUnavailable => "Web Crypto API is unavailable in this environment."
  | InvalidPassphraseOrKey => "Invalid passphrase or key material."
  | UnsupportedEnvelopeVersion(version) =>
    `Unsupported encrypted envelope version ${Int.toString(version)}.`
  | UnsupportedCipher(cipher) => `Unsupported cipher suite "${cipher}".`
  | DecryptionFailed(msg) => `Decryption failed: ${msg}`
  | EncryptionFailed(msg) => `Encryption failed: ${msg}`
  }

// --- Core crypto implementation ---

let deriveKek = async (
  ~passphrase: string,
  ~params: kdfParams,
): result<dek, cryptoError> => {
  if !webCryptoAvailable() {
    Error(WebCryptoUnavailable)
  } else if String.length(passphrase) == 0 {
    Error(InvalidPassphraseOrKey)
  } else if base64DecodedLength(params.saltBase64) < 8 {
    Error(EncryptionFailed("Invalid KDF salt."))
  } else {
    switch params.algorithm {
    | Argon2id(_) => Error(EncryptionFailed("Argon2id KDF is not available in this runtime yet."))
    | PBKDF2_SHA256({iterations}) =>
      if iterations < 1 {
        Error(EncryptionFailed("PBKDF2 iterations must be >= 1."))
      } else {
        try {
          let derived = await derivePbkdf2Sha256BitsBase64(
            passphrase,
            params.saltBase64,
            iterations,
          )
          if !isValidKeyMaterial(derived) {
            Error(EncryptionFailed("Derived KEK has invalid length."))
          } else {
            Ok(derived)
          }
        } catch {
        | JsExn(e) => Error(EncryptionFailed(extractJsError(e)))
        }
      }
    }
  }
}

let generateDek = async (): result<dek, cryptoError> =>
  if !webCryptoAvailable() {
    Error(WebCryptoUnavailable)
  } else {
    try {
      Ok(randomBytesBase64(dekByteLength))
    } catch {
    | JsExn(e) => Error(EncryptionFailed(extractJsError(e)))
    }
  }

let wrapDek = async (
  ~kek: dek,
  ~dek: dek,
  ~keyId: string,
  ~params: kdfParams,
): result<wrappedKey, cryptoError> => {
  if !webCryptoAvailable() {
    Error(WebCryptoUnavailable)
  } else if String.trim(keyId) == "" {
    Error(EncryptionFailed("Wrapped keyId cannot be empty."))
  } else if !isValidKeyMaterial(kek) || !isValidKeyMaterial(dek) {
    Error(EncryptionFailed("Invalid key material for DEK wrapping."))
  } else {
    try {
      let nonce = randomBytesBase64(nonceByteLength)
      let aad = wrapAad(~keyId, ~params)
      let wrappedDek = await aesGcmEncryptUtf8(kek, nonce, dek, aad)
      Ok({
        keyId,
        wrapAlgorithm: AES_256_GCM,
        kdfParams: params,
        nonceBase64: nonce,
        wrappedDekBase64: wrappedDek,
      })
    } catch {
    | JsExn(e) => Error(EncryptionFailed(extractJsError(e)))
    }
  }
}

let unwrapDek = async (
  ~kek: dek,
  ~wrapped: wrappedKey,
): result<dek, cryptoError> => {
  if !webCryptoAvailable() {
    Error(WebCryptoUnavailable)
  } else if !isValidKeyMaterial(kek) {
    Error(InvalidPassphraseOrKey)
  } else if base64DecodedLength(wrapped.nonceBase64) != nonceByteLength {
    Error(InvalidPassphraseOrKey)
  } else {
    switch wrapped.wrapAlgorithm {
    | AES_256_GCM =>
      try {
        let aad = wrapAad(~keyId=wrapped.keyId, ~params=wrapped.kdfParams)
        let dek = await aesGcmDecryptUtf8(
          kek,
          wrapped.nonceBase64,
          wrapped.wrappedDekBase64,
          aad,
        )
        if !isValidKeyMaterial(dek) {
          Error(InvalidPassphraseOrKey)
        } else {
          Ok(dek)
        }
      } catch {
      | JsExn(_) => Error(InvalidPassphraseOrKey)
      }
    }
  }
}

let encryptWithVersions = async (
  ~dek: dek,
  ~keyId: string,
  ~plaintext: string,
  ~aad: option<string>,
  ~protocolVersion: protocolVersion,
  ~schemaVersion: syncSchemaVersion,
): result<encryptedEnvelope, cryptoError> => {
  if !webCryptoAvailable() {
    Error(WebCryptoUnavailable)
  } else if String.trim(keyId) == "" {
    Error(EncryptionFailed("Encryption keyId cannot be empty."))
  } else if !isValidKeyMaterial(dek) {
    Error(EncryptionFailed("Invalid DEK material."))
  } else {
    try {
      let nonce = randomBytesBase64(nonceByteLength)
      let aadBase64 = switch aad {
      | None => None
      | Some(value) => Some(utf8ToBase64(value))
      }
      let effectiveAad = envelopeAad(
        ~keyId,
        ~protocolVersion,
        ~schemaVersion,
        ~cipher=AES_256_GCM,
        ~callerAad=aad,
      )
      let ciphertext = await aesGcmEncryptUtf8(dek, nonce, plaintext, effectiveAad)
      Ok({
        envelopeVersion,
        protocolVersion,
        schemaVersion,
        keyId,
        cipher: AES_256_GCM,
        nonceBase64: nonce,
        aadBase64,
        ciphertextBase64: ciphertext,
      })
    } catch {
    | JsExn(e) => Error(EncryptionFailed(extractJsError(e)))
    }
  }
}

let encrypt = async (
  ~dek: dek,
  ~keyId: string,
  ~plaintext: string,
  ~aad: option<string>,
): result<encryptedEnvelope, cryptoError> =>
  await encryptWithVersions(
    ~dek,
    ~keyId,
    ~plaintext,
    ~aad,
    ~protocolVersion=currentProtocolVersion,
    ~schemaVersion=currentSyncSchemaVersion,
  )

let decrypt = async (
  ~dek: dek,
  ~envelope: encryptedEnvelope,
): result<string, cryptoError> => {
  if !webCryptoAvailable() {
    Error(WebCryptoUnavailable)
  } else if envelope.envelopeVersion != envelopeVersion {
    Error(UnsupportedEnvelopeVersion(envelope.envelopeVersion))
  } else if !isValidKeyMaterial(dek) {
    Error(DecryptionFailed("Invalid DEK material."))
  } else if base64DecodedLength(envelope.nonceBase64) != nonceByteLength {
    Error(DecryptionFailed("Invalid envelope nonce."))
  } else {
    switch envelope.cipher {
    | AES_256_GCM =>
      let callerAad = switch envelope.aadBase64 {
      | None => Ok(None)
      | Some(encoded) =>
        try {
          Ok(Some(base64ToUtf8(encoded)))
        } catch {
        | JsExn(_) => Error(DecryptionFailed("Invalid envelope AAD encoding."))
        }
      }
      switch callerAad {
      | Error(e) => Error(e)
      | Ok(aad) =>
        try {
          let effectiveAad = envelopeAad(
            ~keyId=envelope.keyId,
            ~protocolVersion=envelope.protocolVersion,
            ~schemaVersion=envelope.schemaVersion,
            ~cipher=envelope.cipher,
            ~callerAad=aad,
          )
          let plaintext = await aesGcmDecryptUtf8(
            dek,
            envelope.nonceBase64,
            envelope.ciphertextBase64,
            effectiveAad,
          )
          Ok(plaintext)
        } catch {
        | JsExn(_) =>
          Error(
            DecryptionFailed(
              "Wrong key, tampered ciphertext, or mismatched authenticated context.",
            ),
          )
        }
      }
    }
  }
}

// Key hierarchy interface (real Web Crypto implementation).
module type CryptoEngine = {
  type dek
  let deriveKek: (~passphrase: string, ~params: kdfParams) => promise<result<dek, cryptoError>>
  let generateDek: unit => promise<result<dek, cryptoError>>
  let wrapDek: (
    ~kek: dek,
    ~dek: dek,
    ~keyId: string,
    ~params: kdfParams,
  ) => promise<result<wrappedKey, cryptoError>>
  let unwrapDek: (~kek: dek, ~wrapped: wrappedKey) => promise<result<dek, cryptoError>>
  let encrypt: (
    ~dek: dek,
    ~keyId: string,
    ~plaintext: string,
    ~aad: option<string>,
  ) => promise<result<encryptedEnvelope, cryptoError>>
  let decrypt: (~dek: dek, ~envelope: encryptedEnvelope) => promise<result<string, cryptoError>>
}

module WebCryptoEngine: CryptoEngine = {
  type dek = string
  let deriveKek = deriveKek
  let generateDek = generateDek
  let wrapDek = wrapDek
  let unwrapDek = unwrapDek
  let encrypt = encrypt
  let decrypt = decrypt
}

// --- High-level vault key lifecycle helpers ---

let unlockWithPassphrase = async (
  ~wrapped: wrappedKey,
  ~passphrase: string,
): result<dek, cryptoError> =>
  switch await deriveKek(~passphrase, ~params=wrapped.kdfParams) {
  | Error(e) => Error(e)
  | Ok(kek) => await unwrapDek(~kek, ~wrapped)
  }

let rewrapDekWithPassphrase = async (
  ~dek: dek,
  ~passphrase: string,
  ~keyId: string,
  ~kdfAlgorithm: kdfAlgorithm=defaultKdfAlgorithm,
): result<wrappedKey, cryptoError> => {
  if !webCryptoAvailable() {
    Error(WebCryptoUnavailable)
  } else if !isValidKeyMaterial(dek) {
    Error(EncryptionFailed("Invalid DEK material."))
  } else {
    try {
      let params: kdfParams = {
        algorithm: kdfAlgorithm,
        saltBase64: randomBytesBase64(saltByteLength),
      }
      switch await deriveKek(~passphrase, ~params) {
      | Error(e) => Error(e)
      | Ok(kek) => await wrapDek(~kek, ~dek, ~keyId, ~params)
      }
    } catch {
    | JsExn(e) => Error(EncryptionFailed(extractJsError(e)))
    }
  }
}

let createWrappedKey = async (
  ~passphrase: string,
  ~keyId: string,
  ~kdfAlgorithm: kdfAlgorithm=defaultKdfAlgorithm,
): result<(dek, wrappedKey), cryptoError> =>
  switch await generateDek() {
  | Error(e) => Error(e)
  | Ok(dek) =>
    switch await rewrapDekWithPassphrase(~dek, ~passphrase, ~keyId, ~kdfAlgorithm) {
    | Error(e) => Error(e)
    | Ok(wrapped) => Ok((dek, wrapped))
    }
  }

let changePassphrase = async (
  ~wrapped: wrappedKey,
  ~oldPassphrase: string,
  ~newPassphrase: string,
  ~newKeyId: string,
  ~kdfAlgorithm: kdfAlgorithm=defaultKdfAlgorithm,
): result<wrappedKey, cryptoError> =>
  switch await unlockWithPassphrase(~wrapped, ~passphrase=oldPassphrase) {
  | Error(e) => Error(e)
  | Ok(dek) =>
    await rewrapDekWithPassphrase(~dek, ~passphrase=newPassphrase, ~keyId=newKeyId, ~kdfAlgorithm)
  }

let generateRecoveryKey = async (
  ~dek: dek,
  ~keyId: string,
  ~createdAt: Types.timestamp,
  ~rotatedFromKeyId: option<string>=None,
): result<recoveryKey, cryptoError> => {
  if !webCryptoAvailable() {
    Error(WebCryptoUnavailable)
  } else if String.trim(keyId) == "" {
    Error(EncryptionFailed("Recovery keyId cannot be empty."))
  } else if !isValidKeyMaterial(dek) {
    Error(EncryptionFailed("Invalid DEK material."))
  } else {
    try {
      let secret = randomBytesBase64(dekByteLength)
      let nonce = randomBytesBase64(nonceByteLength)
      let aad = recoveryAad(~keyId, ~rotatedFromKeyId)
      let wrappedDek = await aesGcmEncryptUtf8(secret, nonce, dek, aad)
      let descriptor: recoveryKeyDescriptor = {
        keyId,
        createdAt,
        rotatedFromKeyId,
        wrappedDekBase64: wrappedDek,
        nonceBase64: nonce,
      }
      Ok({
        keyId,
        createdAt,
        rotatedFromKeyId,
        secretBase64: secret,
        descriptor,
      })
    } catch {
    | JsExn(e) => Error(EncryptionFailed(extractJsError(e)))
    }
  }
}

let exportRecoveryKey = (recoveryKey: recoveryKey): string => recoveryKey.secretBase64

let rotateRecoveryKey = async (
  ~dek: dek,
  ~previous: recoveryKeyDescriptor,
  ~newKeyId: string,
  ~createdAt: Types.timestamp,
): result<recoveryKey, cryptoError> =>
  await generateRecoveryKey(
    ~dek,
    ~keyId=newKeyId,
    ~createdAt,
    ~rotatedFromKeyId=Some(previous.keyId),
  )

let restoreDekWithRecoveryKey = async (
  ~secretBase64: string,
  ~descriptor: recoveryKeyDescriptor,
): result<dek, cryptoError> => {
  if !webCryptoAvailable() {
    Error(WebCryptoUnavailable)
  } else if !isValidKeyMaterial(secretBase64) {
    Error(InvalidPassphraseOrKey)
  } else if base64DecodedLength(descriptor.nonceBase64) != nonceByteLength {
    Error(InvalidPassphraseOrKey)
  } else {
    try {
      let aad = recoveryAad(
        ~keyId=descriptor.keyId,
        ~rotatedFromKeyId=descriptor.rotatedFromKeyId,
      )
      let dek = await aesGcmDecryptUtf8(
        secretBase64,
        descriptor.nonceBase64,
        descriptor.wrappedDekBase64,
        aad,
      )
      if !isValidKeyMaterial(dek) {
        Error(InvalidPassphraseOrKey)
      } else {
        Ok(dek)
      }
    } catch {
    | JsExn(_) => Error(InvalidPassphraseOrKey)
    }
  }
}

// --- Envelope JSON wire codec ---

let encodeEnvelope = (envelope: encryptedEnvelope): string =>
  JSON.stringify(
    JSON.Encode.object(
      Dict.fromArray([
        ("envelopeVersion", JSON.Encode.float(Int.toFloat(envelope.envelopeVersion))),
        ("protocolVersion", JSON.Encode.float(Int.toFloat(envelope.protocolVersion))),
        ("schemaVersion", JSON.Encode.float(Int.toFloat(envelope.schemaVersion))),
        ("keyId", JSON.Encode.string(envelope.keyId)),
        ("cipher", JSON.Encode.string(cipherSuiteToString(envelope.cipher))),
        ("nonceBase64", JSON.Encode.string(envelope.nonceBase64)),
        ("aadBase64", Codecs.optStrToJson(envelope.aadBase64)),
        ("ciphertextBase64", JSON.Encode.string(envelope.ciphertextBase64)),
      ]),
    ),
  )

let decodeEnvelope = (raw: string): result<encryptedEnvelope, cryptoError> => {
  let parsed = try {
    Ok(JSON.parseOrThrow(raw))
  } catch {
  | JsExn(_) => Error(DecryptionFailed("Envelope is not valid JSON."))
  }
  switch parsed {
  | Error(e) => Error(e)
  | Ok(json) =>
    switch JSON.Decode.object(json) {
    | None => Error(DecryptionFailed("Envelope root must be a JSON object."))
    | Some(obj) =>
      switch (
        Codecs.getInt(obj, "envelopeVersion"),
        Codecs.getInt(obj, "protocolVersion"),
        Codecs.getInt(obj, "schemaVersion"),
        Codecs.getString(obj, "keyId"),
        Codecs.getString(obj, "cipher"),
        Codecs.getString(obj, "nonceBase64"),
        Codecs.getOptString(obj, "aadBase64"),
        Codecs.getString(obj, "ciphertextBase64"),
      ) {
      | (
          Ok(envVersion),
          Ok(protocolVersion),
          Ok(schemaVersion),
          Ok(keyId),
          Ok(cipherRaw),
          Ok(nonceBase64),
          Ok(aadBase64),
          Ok(ciphertextBase64),
        ) =>
        switch cipherSuiteFromString(cipherRaw) {
        | Error(e) => Error(e)
        | Ok(cipher) =>
          Ok({
            envelopeVersion: envVersion,
            protocolVersion,
            schemaVersion,
            keyId,
            cipher,
            nonceBase64,
            aadBase64,
            ciphertextBase64,
          })
        }
      | (Error(e), _, _, _, _, _, _, _)
      | (_, Error(e), _, _, _, _, _, _)
      | (_, _, Error(e), _, _, _, _, _)
      | (_, _, _, Error(e), _, _, _, _)
      | (_, _, _, _, Error(e), _, _, _)
      | (_, _, _, _, _, Error(e), _, _)
      | (_, _, _, _, _, _, Error(e), _)
      | (_, _, _, _, _, _, _, Error(e)) =>
        Error(DecryptionFailed(e))
      }
    }
  }
}

// Forward-compatibility check: never drop unknown future schema/op versions.
type versionCompatibility =
  | Compatible
  | NewerSchemaPreserveOnly({schemaVersion: syncSchemaVersion})
  | NewerProtocolPreserveOnly({protocolVersion: protocolVersion})

let checkCompatibility = (
  ~remoteProtocolVersion: protocolVersion,
  ~remoteSchemaVersion: syncSchemaVersion,
): versionCompatibility =>
  if remoteProtocolVersion > currentProtocolVersion {
    NewerProtocolPreserveOnly({protocolVersion: remoteProtocolVersion})
  } else if remoteSchemaVersion > currentSyncSchemaVersion {
    NewerSchemaPreserveOnly({schemaVersion: remoteSchemaVersion})
  } else {
    Compatible
  }
