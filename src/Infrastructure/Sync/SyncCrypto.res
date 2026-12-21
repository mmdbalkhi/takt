// Phase 4 — Client-Side E2EE & Forward-Compatible Versioning.
//
// Invariants:
// - All sync payloads (batches, snapshots, sensitive manifest metadata) are encrypted
//   CLIENT-SIDE before transport via AES-256-GCM with unique 96-bit random nonces.
// - Runtime crypto primitives live behind an injectable CryptoEngine/runtime adapter:
//   Web/Node defaults to WebCrypto (globalThis.crypto.subtle); React Native can inject
//   its own native/polyfill adapter without changing KEK -> DEK logic or envelope codecs.
// - Key hierarchy separates KEK (Key Encryption Key, derived from passphrase or recovery key)
//   from DEK (Data Encryption Key, randomly generated per vault and wrapped by KEK).
// - encryptedEnvelope.keyId identifies the DEK (stable across passphrase re-wraps), never the KEK.
// - KDF is swappable: PBKDF2-SHA256 is the initial implementation while Argon2id remains a
//   typed, cleanly unavailable option until a WASM/native backend is wired.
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

// KEK wrap slot metadata. `keyId` identifies the wrap slot/KEK revision, not the DEK.
type wrappedKey = {
  keyId: string,
  wrapAlgorithm: cipherSuite,
  kdfParams: kdfParams,
  nonceBase64: string,
  wrappedDekBase64: string,
}

// Recovery keys are raw 256-bit random secrets used directly as AES-GCM KEK material,
// so no kdfParams/salt is stored or needed on the descriptor.
type recoveryKeyDescriptor = {
  keyId: string,
  createdAt: Types.timestamp,
  rotatedFromKeyId: option<string>,
  wrapAlgorithm: cipherSuite,
  wrappedDekBase64: string,
  nonceBase64: string,
}

// Wire-level encrypted envelope stored inside immutable batches, snapshots, and manifests.
// `ciphertextBase64` is the Web Crypto AES-GCM layout `ciphertext || 16-byte authTag`
// (128-bit tag appended to the encrypted bytes).
type encryptedEnvelope = {
  envelopeVersion: int,
  protocolVersion: protocolVersion,
  schemaVersion: syncSchemaVersion,
  keyId: string, // DEK key id (stable across passphrase re-wraps)
  cipher: cipherSuite,
  nonceBase64: string, // Unique 96-bit (12-byte) random nonce per encryption
  aadBase64: option<string>, // Base64 canonical AAD binding envelopeVersion/protocolVersion/schemaVersion/keyId/cipher/caller context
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

// Injectable runtime adapter for all crypto primitives and byte/UTF-8 encoding helpers.
// A React Native client can provide the same record backed by native modules/polyfills.
type cryptoRuntime = {
  isAvailable: unit => bool,
  getRandomBytes: int => result<string, cryptoError>, // returns standard base64 bytes
  deriveKey: (
    ~passphrase: string,
    ~saltBase64: string,
    ~iterations: int,
  ) => promise<result<string, cryptoError>>,
  aesGcmEncrypt: (
    ~keyBase64: string,
    ~nonceBase64: string,
    ~plaintext: string,
    ~aad: string,
  ) => promise<result<string, cryptoError>>,
  aesGcmDecrypt: (
    ~keyBase64: string,
    ~nonceBase64: string,
    ~ciphertextBase64: string,
    ~aad: string,
  ) => promise<result<string, cryptoError>>,
  base64DecodedLength: string => int,
  utf8ToBase64: string => result<string, cryptoError>,
  base64ToUtf8: string => result<string, cryptoError>,
}

let envelopeVersion = 1
let dekByteLength = 32
let nonceByteLength = 12
let saltByteLength = 16
let defaultPbkdf2Iterations = 210000
let defaultKdfAlgorithm: kdfAlgorithm = PBKDF2_SHA256({iterations: defaultPbkdf2Iterations})

// --- Web Crypto raw bindings (real browser/Node subtle implementation) ---

let webCryptoAvailableRaw: unit => bool = %raw(`function () {
  return typeof globalThis !== 'undefined' &&
    !!globalThis.crypto &&
    !!globalThis.crypto.subtle &&
    typeof globalThis.crypto.getRandomValues === 'function';
}`)

let randomBytesBase64Raw: int => string = %raw(`function (byteLength) {
  if (typeof globalThis === 'undefined' || !globalThis.crypto || typeof globalThis.crypto.getRandomValues !== 'function') {
    throw new Error('Web Crypto getRandomValues is unavailable.');
  }
  const bytes = new Uint8Array(byteLength);
  globalThis.crypto.getRandomValues(bytes);
  let bin = '';
  for (let i = 0; i < bytes.length; i++) bin += String.fromCharCode(bytes[i]);
  return btoa(bin);
}`)

let base64DecodedLengthRaw: string => int = %raw(`function (b64) {
  if (typeof b64 !== 'string' || b64.length === 0) return -1;
  try {
    return atob(b64).length;
  } catch (_e) {
    return -1;
  }
}`)

let utf8ToBase64Raw: string => string = %raw(`function (input) {
  const bytes = new TextEncoder().encode(input);
  let bin = '';
  for (let i = 0; i < bytes.length; i++) bin += String.fromCharCode(bytes[i]);
  return btoa(bin);
}`)

let base64ToUtf8Raw: string => string = %raw(`function (b64) {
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

let derivePbkdf2Sha256BitsBase64Raw: (string, string, int) => promise<string> = %raw(`async function (passphrase, saltBase64, iterations) {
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

// Returns base64 of Web Crypto AES-GCM output: ciphertext || 16-byte auth tag.
let aesGcmEncryptUtf8Raw: (string, string, string, string) => promise<string> = %raw(`async function (keyBase64, nonceBase64, plaintext, aad) {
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

let aesGcmDecryptUtf8Raw: (string, string, string, string) => promise<string> = %raw(`async function (keyBase64, nonceBase64, ciphertextBase64, aad) {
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

// --- Default Web/Node WebCrypto runtime adapter ---

let defaultGetRandomBytes = (byteLength: int): result<string, cryptoError> =>
  if !webCryptoAvailableRaw() {
    Error(WebCryptoUnavailable)
  } else if byteLength <= 0 {
    Error(EncryptionFailed("Random byte length must be positive."))
  } else {
    try {
      Ok(randomBytesBase64Raw(byteLength))
    } catch {
    | JsExn(e) => Error(EncryptionFailed(extractJsError(e)))
    }
  }

let defaultDeriveKey = async (
  ~passphrase: string,
  ~saltBase64: string,
  ~iterations: int,
): result<string, cryptoError> =>
  if !webCryptoAvailableRaw() {
    Error(WebCryptoUnavailable)
  } else {
    try {
      let derived = await derivePbkdf2Sha256BitsBase64Raw(passphrase, saltBase64, iterations)
      Ok(derived)
    } catch {
    | JsExn(e) => Error(EncryptionFailed(extractJsError(e)))
    }
  }

let defaultAesGcmEncrypt = async (
  ~keyBase64: string,
  ~nonceBase64: string,
  ~plaintext: string,
  ~aad: string,
): result<string, cryptoError> =>
  if !webCryptoAvailableRaw() {
    Error(WebCryptoUnavailable)
  } else {
    try {
      let ciphertext = await aesGcmEncryptUtf8Raw(keyBase64, nonceBase64, plaintext, aad)
      Ok(ciphertext)
    } catch {
    | JsExn(e) => Error(EncryptionFailed(extractJsError(e)))
    }
  }

let defaultAesGcmDecrypt = async (
  ~keyBase64: string,
  ~nonceBase64: string,
  ~ciphertextBase64: string,
  ~aad: string,
): result<string, cryptoError> =>
  if !webCryptoAvailableRaw() {
    Error(WebCryptoUnavailable)
  } else {
    try {
      let plaintext = await aesGcmDecryptUtf8Raw(keyBase64, nonceBase64, ciphertextBase64, aad)
      Ok(plaintext)
    } catch {
    | JsExn(e) => Error(DecryptionFailed(extractJsError(e)))
    }
  }

let defaultUtf8ToBase64 = (input: string): result<string, cryptoError> =>
  try {
    Ok(utf8ToBase64Raw(input))
  } catch {
  | JsExn(e) => Error(EncryptionFailed(extractJsError(e)))
  }

let defaultBase64ToUtf8 = (b64: string): result<string, cryptoError> =>
  try {
    Ok(base64ToUtf8Raw(b64))
  } catch {
  | JsExn(e) => Error(DecryptionFailed(extractJsError(e)))
  }

let webCryptoRuntime: cryptoRuntime = {
  isAvailable: () => webCryptoAvailableRaw(),
  getRandomBytes: defaultGetRandomBytes,
  deriveKey: defaultDeriveKey,
  aesGcmEncrypt: defaultAesGcmEncrypt,
  aesGcmDecrypt: defaultAesGcmDecrypt,
  base64DecodedLength: base64DecodedLengthRaw,
  utf8ToBase64: defaultUtf8ToBase64,
  base64ToUtf8: defaultBase64ToUtf8,
}

let defaultRuntime = webCryptoRuntime

module type CryptoEngine = {
  let runtime: cryptoRuntime
}

module WebCryptoEngine: CryptoEngine = {
  let runtime = webCryptoRuntime
}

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

let isValidKeyMaterial = (runtime: cryptoRuntime, keyBase64: string): bool =>
  runtime.base64DecodedLength(keyBase64) == dekByteLength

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

let wrapAad = (~keyId: string, ~wrapAlgorithm: cipherSuite, ~params: kdfParams): string =>
  JSON.stringify(
    JSON.Encode.array([
      JSON.Encode.string("takt-kek-wrap-v1"),
      JSON.Encode.string(keyId),
      JSON.Encode.string(cipherSuiteToString(wrapAlgorithm)),
      kdfAlgorithmToJson(params.algorithm),
      JSON.Encode.string(params.saltBase64),
    ]),
  )

let recoveryAad = (
  ~keyId: string,
  ~wrapAlgorithm: cipherSuite,
  ~rotatedFromKeyId: option<string>,
): string =>
  JSON.stringify(
    JSON.Encode.array([
      JSON.Encode.string("takt-recovery-wrap-v1"),
      JSON.Encode.string(keyId),
      JSON.Encode.string(cipherSuiteToString(wrapAlgorithm)),
      switch rotatedFromKeyId {
      | None => JSON.Encode.null
      | Some(id) => JSON.Encode.string(id)
      },
    ]),
  )

let envelopeAad = (
  ~envelopeVersion: int,
  ~keyId: string,
  ~protocolVersion: protocolVersion,
  ~schemaVersion: syncSchemaVersion,
  ~cipher: cipherSuite,
  ~callerAad: option<string>,
): string =>
  JSON.stringify(
    JSON.Encode.array([
      JSON.Encode.string("takt-envelope-v1"),
      JSON.Encode.float(Int.toFloat(envelopeVersion)),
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

let validateEnvelopeAad = (
  ~envelope: encryptedEnvelope,
  ~rawAad: string,
): result<unit, cryptoError> => {
  let parsed = try {
    Ok(JSON.parseOrThrow(rawAad))
  } catch {
  | JsExn(_) => Error(DecryptionFailed("Invalid envelope AAD JSON."))
  }
  switch parsed {
  | Error(e) => Error(e)
  | Ok(json) =>
    switch JSON.Decode.array(json) {
    | Some(items) if Array.length(items) == 7 =>
      switch (
        JSON.Decode.string(items->Array.getUnsafe(0)),
        JSON.Decode.float(items->Array.getUnsafe(1)),
        JSON.Decode.string(items->Array.getUnsafe(2)),
        JSON.Decode.float(items->Array.getUnsafe(3)),
        JSON.Decode.float(items->Array.getUnsafe(4)),
        JSON.Decode.string(items->Array.getUnsafe(5)),
      ) {
      | (
          Some(domain),
          Some(envVersion),
          Some(keyId),
          Some(protocolVersion),
          Some(schemaVersion),
          Some(cipher),
        ) =>
        if (
          domain == "takt-envelope-v1" &&
          Float.toInt(envVersion) == envelope.envelopeVersion &&
          keyId == envelope.keyId &&
          Float.toInt(protocolVersion) == envelope.protocolVersion &&
          Float.toInt(schemaVersion) == envelope.schemaVersion &&
          cipher == cipherSuiteToString(envelope.cipher)
        ) {
          Ok()
        } else {
          Error(DecryptionFailed("Envelope header does not match authenticated AAD."))
        }
      | _ => Error(DecryptionFailed("Malformed envelope AAD header."))
      }
    | _ => Error(DecryptionFailed("Envelope AAD must be a 7-element array."))
    }
  }
}

let cryptoErrorToString = (err: cryptoError): string =>
  switch err {
  | WebCryptoUnavailable => "Crypto runtime is unavailable in this environment."
  | InvalidPassphraseOrKey => "Invalid passphrase or key material."
  | UnsupportedEnvelopeVersion(version) =>
    `Unsupported encrypted envelope version ${Int.toString(version)}.`
  | UnsupportedCipher(cipher) => `Unsupported cipher suite "${cipher}".`
  | DecryptionFailed(msg) => `Decryption failed: ${msg}`
  | EncryptionFailed(msg) => `Encryption failed: ${msg}`
  }

// --- Core crypto implementation (runtime-injectable) ---

let deriveKek = async (
  ~passphrase: string,
  ~params: kdfParams,
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<dek, cryptoError> => {
  if !runtime.isAvailable() {
    Error(WebCryptoUnavailable)
  } else if String.length(passphrase) == 0 {
    Error(InvalidPassphraseOrKey)
  } else if runtime.base64DecodedLength(params.saltBase64) < 8 {
    Error(EncryptionFailed("Invalid KDF salt."))
  } else {
    switch params.algorithm {
    | Argon2id(_) => Error(EncryptionFailed("Argon2id KDF is not available in this runtime yet."))
    | PBKDF2_SHA256({iterations}) =>
      if iterations < 1 {
        Error(EncryptionFailed("PBKDF2 iterations must be >= 1."))
      } else {
        switch await runtime.deriveKey(
          ~passphrase,
          ~saltBase64=params.saltBase64,
          ~iterations,
        ) {
        | Error(e) => Error(e)
        | Ok(derived) =>
          if !isValidKeyMaterial(runtime, derived) {
            Error(EncryptionFailed("Derived KEK has invalid length."))
          } else {
            Ok(derived)
          }
        }
      }
    }
  }
}

let generateDek = async (~runtime: cryptoRuntime=webCryptoRuntime): result<dek, cryptoError> =>
  if !runtime.isAvailable() {
    Error(WebCryptoUnavailable)
  } else {
    switch runtime.getRandomBytes(dekByteLength) {
    | Error(e) => Error(e)
    | Ok(bytes) =>
      if !isValidKeyMaterial(runtime, bytes) {
        Error(EncryptionFailed("Generated DEK has invalid length."))
      } else {
        Ok(bytes)
      }
    }
  }

let wrapDek = async (
  ~kek: dek,
  ~dek: dek,
  ~keyId: string,
  ~params: kdfParams,
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<wrappedKey, cryptoError> => {
  if !runtime.isAvailable() {
    Error(WebCryptoUnavailable)
  } else if String.trim(keyId) == "" {
    Error(EncryptionFailed("Wrapped keyId cannot be empty."))
  } else if !isValidKeyMaterial(runtime, kek) || !isValidKeyMaterial(runtime, dek) {
    Error(EncryptionFailed("Invalid key material for DEK wrapping."))
  } else {
    switch runtime.getRandomBytes(nonceByteLength) {
    | Error(e) => Error(e)
    | Ok(nonce) =>
      if runtime.base64DecodedLength(nonce) != nonceByteLength {
        Error(EncryptionFailed("Generated nonce has invalid length."))
      } else {
        let aad = wrapAad(~keyId, ~wrapAlgorithm=AES_256_GCM, ~params)
        switch await runtime.aesGcmEncrypt(
          ~keyBase64=kek,
          ~nonceBase64=nonce,
          ~plaintext=dek,
          ~aad,
        ) {
        | Error(e) => Error(e)
        | Ok(wrappedDek) =>
          Ok({
            keyId,
            wrapAlgorithm: AES_256_GCM,
            kdfParams: params,
            nonceBase64: nonce,
            wrappedDekBase64: wrappedDek,
          })
        }
      }
    }
  }
}

let unwrapDek = async (
  ~kek: dek,
  ~wrapped: wrappedKey,
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<dek, cryptoError> => {
  if !runtime.isAvailable() {
    Error(WebCryptoUnavailable)
  } else if !isValidKeyMaterial(runtime, kek) {
    Error(InvalidPassphraseOrKey)
  } else if runtime.base64DecodedLength(wrapped.nonceBase64) != nonceByteLength {
    Error(InvalidPassphraseOrKey)
  } else {
    switch wrapped.wrapAlgorithm {
    | AES_256_GCM =>
      let aad = wrapAad(
        ~keyId=wrapped.keyId,
        ~wrapAlgorithm=wrapped.wrapAlgorithm,
        ~params=wrapped.kdfParams,
      )
      switch await runtime.aesGcmDecrypt(
        ~keyBase64=kek,
        ~nonceBase64=wrapped.nonceBase64,
        ~ciphertextBase64=wrapped.wrappedDekBase64,
        ~aad,
      ) {
      | Error(WebCryptoUnavailable) => Error(WebCryptoUnavailable)
      | Error(_) => Error(InvalidPassphraseOrKey)
      | Ok(dek) =>
        if !isValidKeyMaterial(runtime, dek) {
          Error(InvalidPassphraseOrKey)
        } else {
          Ok(dek)
        }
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
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<encryptedEnvelope, cryptoError> => {
  if !runtime.isAvailable() {
    Error(WebCryptoUnavailable)
  } else if String.trim(keyId) == "" {
    Error(EncryptionFailed("Encryption keyId cannot be empty."))
  } else if !isValidKeyMaterial(runtime, dek) {
    Error(EncryptionFailed("Invalid DEK material."))
  } else {
    switch runtime.getRandomBytes(nonceByteLength) {
    | Error(e) => Error(e)
    | Ok(nonce) =>
      if runtime.base64DecodedLength(nonce) != nonceByteLength {
        Error(EncryptionFailed("Generated nonce has invalid length."))
      } else {
        let effectiveAad = envelopeAad(
          ~envelopeVersion,
          ~keyId,
          ~protocolVersion,
          ~schemaVersion,
          ~cipher=AES_256_GCM,
          ~callerAad=aad,
        )
        switch runtime.utf8ToBase64(effectiveAad) {
        | Error(e) => Error(e)
        | Ok(aadBase64) =>
          switch await runtime.aesGcmEncrypt(
            ~keyBase64=dek,
            ~nonceBase64=nonce,
            ~plaintext,
            ~aad=effectiveAad,
          ) {
          | Error(e) => Error(e)
          | Ok(ciphertext) =>
            Ok({
              envelopeVersion,
              protocolVersion,
              schemaVersion,
              keyId,
              cipher: AES_256_GCM,
              nonceBase64: nonce,
              aadBase64: Some(aadBase64),
              ciphertextBase64: ciphertext,
            })
          }
        }
      }
    }
  }
}

let encrypt = async (
  ~dek: dek,
  ~keyId: string,
  ~plaintext: string,
  ~aad: option<string>,
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<encryptedEnvelope, cryptoError> =>
  await encryptWithVersions(
    ~dek,
    ~keyId,
    ~plaintext,
    ~aad,
    ~protocolVersion=currentProtocolVersion,
    ~schemaVersion=currentSyncSchemaVersion,
    ~runtime,
  )

let decrypt = async (
  ~dek: dek,
  ~envelope: encryptedEnvelope,
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<string, cryptoError> => {
  if !runtime.isAvailable() {
    Error(WebCryptoUnavailable)
  } else if envelope.envelopeVersion != envelopeVersion {
    Error(UnsupportedEnvelopeVersion(envelope.envelopeVersion))
  } else if !isValidKeyMaterial(runtime, dek) {
    Error(DecryptionFailed("Invalid DEK material."))
  } else if runtime.base64DecodedLength(envelope.nonceBase64) != nonceByteLength {
    Error(DecryptionFailed("Invalid envelope nonce."))
  } else {
    switch envelope.cipher {
    | AES_256_GCM =>
      switch envelope.aadBase64 {
      | None => Error(DecryptionFailed("Missing authenticated envelope AAD."))
      | Some(encoded) =>
        switch runtime.base64ToUtf8(encoded) {
        | Error(_) => Error(DecryptionFailed("Invalid envelope AAD encoding."))
        | Ok(rawAad) =>
          switch validateEnvelopeAad(~envelope, ~rawAad) {
          | Error(e) => Error(e)
          | Ok() =>
            switch await runtime.aesGcmDecrypt(
              ~keyBase64=dek,
              ~nonceBase64=envelope.nonceBase64,
              ~ciphertextBase64=envelope.ciphertextBase64,
              ~aad=rawAad,
            ) {
            | Error(WebCryptoUnavailable) => Error(WebCryptoUnavailable)
            | Error(_) =>
              Error(
                DecryptionFailed(
                  "Wrong key, tampered ciphertext, or mismatched authenticated context.",
                ),
              )
            | Ok(plaintext) => Ok(plaintext)
            }
          }
        }
      }
    }
  }
}

// --- High-level vault key lifecycle helpers ---

let unlockWithPassphrase = async (
  ~wrapped: wrappedKey,
  ~passphrase: string,
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<dek, cryptoError> =>
  switch await deriveKek(~passphrase, ~params=wrapped.kdfParams, ~runtime) {
  | Error(e) => Error(e)
  | Ok(kek) => await unwrapDek(~kek, ~wrapped, ~runtime)
  }

let rewrapDekWithPassphrase = async (
  ~dek: dek,
  ~passphrase: string,
  ~keyId: string,
  ~kdfAlgorithm: kdfAlgorithm=defaultKdfAlgorithm,
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<wrappedKey, cryptoError> => {
  if !runtime.isAvailable() {
    Error(WebCryptoUnavailable)
  } else if !isValidKeyMaterial(runtime, dek) {
    Error(EncryptionFailed("Invalid DEK material."))
  } else {
    switch runtime.getRandomBytes(saltByteLength) {
    | Error(e) => Error(e)
    | Ok(saltBase64) =>
      if runtime.base64DecodedLength(saltBase64) != saltByteLength {
        Error(EncryptionFailed("Generated KDF salt has invalid length."))
      } else {
        let params: kdfParams = {algorithm: kdfAlgorithm, saltBase64}
        switch await deriveKek(~passphrase, ~params, ~runtime) {
        | Error(e) => Error(e)
        | Ok(kek) => await wrapDek(~kek, ~dek, ~keyId, ~params, ~runtime)
        }
      }
    }
  }
}

let createWrappedKey = async (
  ~passphrase: string,
  ~keyId: string,
  ~kdfAlgorithm: kdfAlgorithm=defaultKdfAlgorithm,
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<(dek, wrappedKey), cryptoError> =>
  switch await generateDek(~runtime) {
  | Error(e) => Error(e)
  | Ok(dek) =>
    switch await rewrapDekWithPassphrase(
      ~dek,
      ~passphrase,
      ~keyId,
      ~kdfAlgorithm,
      ~runtime,
    ) {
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
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<wrappedKey, cryptoError> =>
  switch await unlockWithPassphrase(~wrapped, ~passphrase=oldPassphrase, ~runtime) {
  | Error(e) => Error(e)
  | Ok(dek) =>
    await rewrapDekWithPassphrase(
      ~dek,
      ~passphrase=newPassphrase,
      ~keyId=newKeyId,
      ~kdfAlgorithm,
      ~runtime,
    )
  }

let generateRecoveryKey = async (
  ~dek: dek,
  ~keyId: string,
  ~createdAt: Types.timestamp,
  ~rotatedFromKeyId: option<string>=None,
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<recoveryKey, cryptoError> => {
  if !runtime.isAvailable() {
    Error(WebCryptoUnavailable)
  } else if String.trim(keyId) == "" {
    Error(EncryptionFailed("Recovery keyId cannot be empty."))
  } else if !isValidKeyMaterial(runtime, dek) {
    Error(EncryptionFailed("Invalid DEK material."))
  } else {
    switch runtime.getRandomBytes(dekByteLength) {
    | Error(e) => Error(e)
    | Ok(secret) =>
      if !isValidKeyMaterial(runtime, secret) {
        Error(EncryptionFailed("Generated recovery secret has invalid length."))
      } else {
        switch runtime.getRandomBytes(nonceByteLength) {
        | Error(e) => Error(e)
        | Ok(nonce) =>
          if runtime.base64DecodedLength(nonce) != nonceByteLength {
            Error(EncryptionFailed("Generated nonce has invalid length."))
          } else {
            let aad = recoveryAad(
              ~keyId,
              ~wrapAlgorithm=AES_256_GCM,
              ~rotatedFromKeyId,
            )
            switch await runtime.aesGcmEncrypt(
              ~keyBase64=secret,
              ~nonceBase64=nonce,
              ~plaintext=dek,
              ~aad,
            ) {
            | Error(e) => Error(e)
            | Ok(wrappedDek) =>
              let descriptor: recoveryKeyDescriptor = {
                keyId,
                createdAt,
                rotatedFromKeyId,
                wrapAlgorithm: AES_256_GCM,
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
            }
          }
        }
      }
    }
  }
}

let exportRecoveryKey = (recoveryKey: recoveryKey): string => recoveryKey.secretBase64

let importRecoveryKey = (
  ~secretBase64: string,
  ~descriptor: recoveryKeyDescriptor,
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<recoveryKey, cryptoError> =>
  if !runtime.isAvailable() {
    Error(WebCryptoUnavailable)
  } else if (
    !isValidKeyMaterial(runtime, secretBase64) ||
    runtime.base64DecodedLength(descriptor.nonceBase64) != nonceByteLength ||
    String.trim(descriptor.keyId) == ""
  ) {
    Error(InvalidPassphraseOrKey)
  } else {
    Ok({
      keyId: descriptor.keyId,
      createdAt: descriptor.createdAt,
      rotatedFromKeyId: descriptor.rotatedFromKeyId,
      secretBase64,
      descriptor,
    })
  }

let rotateRecoveryKey = async (
  ~dek: dek,
  ~previous: recoveryKeyDescriptor,
  ~newKeyId: string,
  ~createdAt: Types.timestamp,
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<recoveryKey, cryptoError> =>
  await generateRecoveryKey(
    ~dek,
    ~keyId=newKeyId,
    ~createdAt,
    ~rotatedFromKeyId=Some(previous.keyId),
    ~runtime,
  )

let restoreDekWithRecoveryKey = async (
  ~secretBase64: string,
  ~descriptor: recoveryKeyDescriptor,
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<dek, cryptoError> => {
  if !runtime.isAvailable() {
    Error(WebCryptoUnavailable)
  } else if (
    !isValidKeyMaterial(runtime, secretBase64) ||
    runtime.base64DecodedLength(descriptor.nonceBase64) != nonceByteLength ||
    String.trim(descriptor.keyId) == ""
  ) {
    Error(InvalidPassphraseOrKey)
  } else {
    switch descriptor.wrapAlgorithm {
    | AES_256_GCM =>
      let aad = recoveryAad(
        ~keyId=descriptor.keyId,
        ~wrapAlgorithm=descriptor.wrapAlgorithm,
        ~rotatedFromKeyId=descriptor.rotatedFromKeyId,
      )
      switch await runtime.aesGcmDecrypt(
        ~keyBase64=secretBase64,
        ~nonceBase64=descriptor.nonceBase64,
        ~ciphertextBase64=descriptor.wrappedDekBase64,
        ~aad,
      ) {
      | Error(WebCryptoUnavailable) => Error(WebCryptoUnavailable)
      | Error(_) => Error(InvalidPassphraseOrKey)
      | Ok(dek) =>
        if !isValidKeyMaterial(runtime, dek) {
          Error(InvalidPassphraseOrKey)
        } else {
          Ok(dek)
        }
      }
    }
  }
}

let restoreDekFromRecoveryKey = async (
  ~recoveryKey: recoveryKey,
  ~runtime: cryptoRuntime=webCryptoRuntime,
): result<dek, cryptoError> =>
  await restoreDekWithRecoveryKey(
    ~secretBase64=recoveryKey.secretBase64,
    ~descriptor=recoveryKey.descriptor,
    ~runtime,
  )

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
