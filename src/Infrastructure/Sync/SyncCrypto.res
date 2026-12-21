// Phase 4 Skeleton — Client-Side E2EE & Forward-Compatible Versioning Contract.
//
// Invariants:
// - All sync payloads (batches, snapshots, sensitive manifest metadata) are encrypted
//   CLIENT-SIDE before transport via Web Crypto API AES-256-GCM with unique random nonces.
// - Key hierarchy separates KEK (Key Encryption Key, derived from passphrase or recovery key)
//   from DEK (Data Encryption Key, randomly generated per vault and wrapped by KEK).
// - KDF is swappable: PBKDF2-SHA256 is acceptable as the initial Web Crypto fallback while
//   Argon2id WASM integration is evaluated for bundle size / CSP compatibility.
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

// Key hierarchy interface (Phase 4 implementation will bind Web Crypto subtle APIs).
module type CryptoEngine = {
  type dek
  let deriveKek: (~passphrase: string, ~params: kdfParams) => promise<result<dek, cryptoError>>
  let generateDek: unit => promise<result<dek, cryptoError>>
  let wrapDek: (~kek: dek, ~dek: dek, ~keyId: string, ~params: kdfParams) => promise<result<wrappedKey, cryptoError>>
  let unwrapDek: (~kek: dek, ~wrapped: wrappedKey) => promise<result<dek, cryptoError>>
  let encrypt: (~dek: dek, ~keyId: string, ~plaintext: string, ~aad: option<string>) => promise<result<encryptedEnvelope, cryptoError>>
  let decrypt: (~dek: dek, ~envelope: encryptedEnvelope) => promise<result<string, cryptoError>>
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
