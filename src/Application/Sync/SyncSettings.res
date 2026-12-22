// Phase 6 — Sync Settings, Provider Registry, Vault Lifecycle & Status.
//
// Owns user-facing synchronization configuration persisted in the sync settings store:
// provider CRUD/primary selection, auto-sync preference, E2EE vault metadata (DEK wrapped
// by KEK + recovery descriptor), device rename wrappers, status snapshots, human-readable
// error mapping, and manual sync orchestration over WebDAVProvider + SyncCoordinator.

open SyncTypes

type providerConfig = {
  id: string,
  name: string,
  kind: SyncProvider.providerKind,
  enabled: bool,
  baseUrl: string,
  username: string,
  password: string,
  rootPath: string,
  conditionalUpdateFallback: WebDAVProvider.conditionalUpdateFallback,
  encrypted: bool,
}

type vaultMetadata = {
  keyId: string,
  wrappedKey: SyncCrypto.wrappedKey,
  recovery: option<SyncCrypto.recoveryKeyDescriptor>,
}

type syncStatusSnapshot = {
  providerId: option<string>,
  providerName: option<string>,
  connectionStatus: string,
  lastSuccessfulSync: option<Types.timestamp>,
  pendingOperations: int,
  openConflicts: int,
  lastError: option<string>,
  totalProviders: int,
  enabledProviders: int,
}

type syncNowResult = {
  providerId: string,
  pulledBatches: int,
  pushedBatches: int,
  pushedOperations: int,
  openConflicts: int,
  pendingOperations: int,
  lastSuccessfulSync: option<Types.timestamp>,
}

let providersSettingKey = "sync.providers"
let primaryProviderSettingKey = "sync.primaryProviderId"
let autoSyncSettingKey = "sync.autoSyncEnabled"
let vaultSettingKey = "sync.vault"

let storageErrorToString = (err: Storage.storageError): string => Storage.storageErrorToString(err)
let cryptoErrorToString = (err: SyncCrypto.cryptoError): string => SyncCrypto.cryptoErrorToString(err)

// --- Provider config codecs ---

let providerKindToString = (kind: SyncProvider.providerKind): string =>
  switch kind {
  | SyncProvider.WebDAVKind => "webdav"
  | SyncProvider.LocalhostKind => "localhost"
  | SyncProvider.RemoteHttpKind => "remote_http"
  | SyncProvider.CustomKind(name) => `custom:${name}`
  }

let providerKindFromString = (raw: string): result<SyncProvider.providerKind, string> =>
  switch raw {
  | "webdav" => Ok(SyncProvider.WebDAVKind)
  | "localhost" => Ok(SyncProvider.LocalhostKind)
  | "remote_http" => Ok(SyncProvider.RemoteHttpKind)
  | other if String.startsWith(other, "custom:") =>
    let name = String.slice(other, ~start=7)
    if String.length(String.trim(name)) == 0 {
      Error("Custom provider kind name cannot be empty.")
    } else {
      Ok(SyncProvider.CustomKind(name))
    }
  | other => Error(`Unknown provider kind "${other}".`)
  }

let providerKindLabel = (kind: SyncProvider.providerKind): string =>
  switch kind {
  | SyncProvider.WebDAVKind => "WebDAV"
  | SyncProvider.LocalhostKind => "Localhost"
  | SyncProvider.RemoteHttpKind => "Remote HTTP"
  | SyncProvider.CustomKind(name) => `Custom (${name})`
  }

// Only WebDAV is wired in Phase 6; Localhost/remote server are Phase 5 work.
let providerKindAvailable = (kind: SyncProvider.providerKind): bool =>
  switch kind {
  | SyncProvider.WebDAVKind => true
  | SyncProvider.LocalhostKind => true
  | SyncProvider.RemoteHttpKind => true
  | _ => false
  }

let fallbackToString = (fallback: WebDAVProvider.conditionalUpdateFallback): string =>
  switch fallback {
  | WebDAVProvider.AbortOnMissingEtag => "abort_on_missing_etag"
  | WebDAVProvider.VerifyThenWrite => "verify_then_write"
  }

let fallbackFromString = (raw: string): result<WebDAVProvider.conditionalUpdateFallback, string> =>
  switch raw {
  | "abort_on_missing_etag" => Ok(WebDAVProvider.AbortOnMissingEtag)
  | "verify_then_write" => Ok(WebDAVProvider.VerifyThenWrite)
  | other => Error(`Unknown conditional update fallback "${other}".`)
  }

let encodeProvider = (provider: providerConfig): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("id", JSON.Encode.string(provider.id)),
      ("name", JSON.Encode.string(provider.name)),
      ("kind", JSON.Encode.string(providerKindToString(provider.kind))),
      ("enabled", JSON.Encode.bool(provider.enabled)),
      ("baseUrl", JSON.Encode.string(provider.baseUrl)),
      ("username", JSON.Encode.string(provider.username)),
      ("password", JSON.Encode.string(provider.password)),
      ("rootPath", JSON.Encode.string(provider.rootPath)),
      ("conditionalUpdateFallback", JSON.Encode.string(fallbackToString(provider.conditionalUpdateFallback))),
      ("encrypted", JSON.Encode.bool(provider.encrypted)),
    ]),
  )

let decodeProvider = (json: JSON.t): result<providerConfig, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Provider config must be a JSON object.")
  | Some(obj) =>
    switch (
      Codecs.getString(obj, "id"),
      Codecs.getString(obj, "name"),
      Codecs.getString(obj, "kind")->Result.flatMap(providerKindFromString),
      Codecs.getBool(obj, "enabled"),
      Codecs.getString(obj, "baseUrl"),
      Codecs.getString(obj, "username"),
      Codecs.getString(obj, "password"),
      Codecs.getString(obj, "rootPath"),
      Codecs.getString(obj, "conditionalUpdateFallback")->Result.flatMap(fallbackFromString),
      Codecs.getBool(obj, "encrypted"),
    ) {
    | (
        Ok(id),
        Ok(name),
        Ok(kind),
        Ok(enabled),
        Ok(baseUrl),
        Ok(username),
        Ok(password),
        Ok(rootPath),
        Ok(conditionalUpdateFallback),
        Ok(encrypted),
      ) =>
      if String.length(String.trim(id)) == 0 {
        Error("Provider id cannot be empty.")
      } else if String.length(String.trim(name)) == 0 {
        Error("Provider name cannot be empty.")
      } else {
        Ok({
          id: String.trim(id),
          name: String.trim(name),
          kind,
          enabled,
          baseUrl: String.trim(baseUrl),
          username,
          password,
          rootPath,
          conditionalUpdateFallback,
          encrypted,
        })
      }
    | (Error(e), _, _, _, _, _, _, _, _, _)
    | (_, Error(e), _, _, _, _, _, _, _, _)
    | (_, _, Error(e), _, _, _, _, _, _, _)
    | (_, _, _, Error(e), _, _, _, _, _, _)
    | (_, _, _, _, Error(e), _, _, _, _, _)
    | (_, _, _, _, _, Error(e), _, _, _, _)
    | (_, _, _, _, _, _, Error(e), _, _, _)
    | (_, _, _, _, _, _, _, Error(e), _, _)
    | (_, _, _, _, _, _, _, _, Error(e), _)
    | (_, _, _, _, _, _, _, _, _, Error(e)) =>
      Error(e)
    }
  }

let defaultProviderConfig = (
  ~id: string,
  ~name: string,
  ~kind: SyncProvider.providerKind,
  ~baseUrl: string="",
  ~username: string="",
  ~password: string="",
  ~rootPath: string="/takt",
  ~enabled: bool=true,
  ~encrypted: bool=true,
): providerConfig => {
  id,
  name,
  kind,
  enabled,
  baseUrl,
  username,
  password,
  rootPath,
  conditionalUpdateFallback: WebDAVProvider.AbortOnMissingEtag,
  encrypted,
}

// --- Settings persistence ---

let loadProviders = async (storage: Storage.t): result<
  array<providerConfig>,
  Storage.storageError,
> =>
  switch await SyncStorage.loadSetting(storage, ~key=providersSettingKey) {
  | Error(e) => Error(e)
  | Ok(None) => Ok([])
  | Ok(Some(json)) =>
    switch JSON.Decode.array(json) {
    | None => Error(Storage.DecodeFailed("Stored sync providers must be an array."))
    | Some(items) =>
      let out = []
      let err = ref(None)
      items->Array.forEach(item => {
        if Option.isNone(err.contents) {
          switch decodeProvider(item) {
          | Ok(p) => Array.push(out, p)
          | Error(msg) => err := Some(Storage.DecodeFailed(msg))
          }
        }
      })
      switch err.contents {
      | Some(e) => Error(e)
      | None => Ok(out)
      }
    }
  }

let saveProviders = async (storage: Storage.t, providers: array<providerConfig>): result<
  unit,
  Storage.storageError,
> =>
  await SyncStorage.saveSetting(
    storage,
    ~key=providersSettingKey,
    ~value=JSON.Encode.array(providers->Array.map(encodeProvider)),
  )

let loadPrimaryProviderId = async (storage: Storage.t): result<
  option<string>,
  Storage.storageError,
> =>
  switch await SyncStorage.loadSetting(storage, ~key=primaryProviderSettingKey) {
  | Error(e) => Error(e)
  | Ok(None) => Ok(None)
  | Ok(Some(json)) =>
    switch JSON.Decode.null(json) {
    | Some(_) => Ok(None)
    | None =>
      switch JSON.Decode.string(json) {
      | Some(s) if String.length(String.trim(s)) > 0 => Ok(Some(String.trim(s)))
      | _ => Error(Storage.DecodeFailed("Stored primary provider id must be a string or null."))
      }
    }
  }

let savePrimaryProviderId = async (storage: Storage.t, providerId: option<string>): result<
  unit,
  Storage.storageError,
> =>
  await SyncStorage.saveSetting(
    storage,
    ~key=primaryProviderSettingKey,
    ~value=Codecs.optStrToJson(providerId),
  )

let addProvider = async (storage: Storage.t, provider: providerConfig): result<
  unit,
  Storage.storageError,
> =>
  switch await loadProviders(storage) {
  | Error(e) => Error(e)
  | Ok(providers) =>
    if providers->Array.some(p => p.id == provider.id) {
      Error(Storage.WriteFailed(`Provider "${provider.id}" already exists.`))
    } else {
      switch await saveProviders(storage, Array.concat(providers, [provider])) {
      | Error(e) => Error(e)
      | Ok() =>
        switch await loadPrimaryProviderId(storage) {
        | Error(e) => Error(e)
        | Ok(None) => await savePrimaryProviderId(storage, Some(provider.id))
        | Ok(Some(_)) => Ok()
        }
      }
    }
  }

let updateProvider = async (storage: Storage.t, provider: providerConfig): result<
  unit,
  Storage.storageError,
> =>
  switch await loadProviders(storage) {
  | Error(e) => Error(e)
  | Ok(providers) =>
    let found = ref(false)
    let next = providers->Array.map(existing =>
      if existing.id == provider.id {
        found := true
        provider
      } else {
        existing
      }
    )
    if !found.contents {
      Error(Storage.WriteFailed(`Provider "${provider.id}" was not found.`))
    } else {
      await saveProviders(storage, next)
    }
  }

let setProviderEnabled = async (storage: Storage.t, ~providerId: string, ~enabled: bool): result<
  unit,
  Storage.storageError,
> =>
  switch await loadProviders(storage) {
  | Error(e) => Error(e)
  | Ok(providers) =>
    switch providers->Array.find(p => p.id == providerId) {
    | None => Error(Storage.WriteFailed(`Provider "${providerId}" was not found.`))
    | Some(existing) => await updateProvider(storage, {...existing, enabled})
    }
  }

let setPrimaryProvider = async (storage: Storage.t, ~providerId: string): result<
  unit,
  Storage.storageError,
> =>
  switch await loadProviders(storage) {
  | Error(e) => Error(e)
  | Ok(providers) =>
    if !(providers->Array.some(p => p.id == providerId)) {
      Error(Storage.WriteFailed(`Provider "${providerId}" was not found.`))
    } else {
      await savePrimaryProviderId(storage, Some(providerId))
    }
  }

let removeProvider = async (storage: Storage.t, ~providerId: string): result<
  unit,
  Storage.storageError,
> =>
  switch await loadProviders(storage) {
  | Error(e) => Error(e)
  | Ok(providers) =>
    let remaining = providers->Array.filter(p => p.id != providerId)
    switch await saveProviders(storage, remaining) {
    | Error(e) => Error(e)
    | Ok() =>
      switch await loadPrimaryProviderId(storage) {
      | Error(e) => Error(e)
      | Ok(Some(current)) if current == providerId =>
        let nextPrimary = switch remaining->Array.find(p => p.enabled) {
        | Some(p) => Some(p.id)
        | None => remaining->Array.get(0)->Option.map(p => p.id)
        }
        await savePrimaryProviderId(storage, nextPrimary)
      | Ok(_) => Ok()
      }
    }
  }

let loadAutoSyncEnabled = async (storage: Storage.t): result<bool, Storage.storageError> =>
  switch await SyncStorage.loadSetting(storage, ~key=autoSyncSettingKey) {
  | Error(e) => Error(e)
  | Ok(None) => Ok(false)
  | Ok(Some(json)) => Ok(JSON.Decode.bool(json)->Option.getOr(false))
  }

let saveAutoSyncEnabled = async (storage: Storage.t, enabled: bool): result<
  unit,
  Storage.storageError,
> =>
  await SyncStorage.saveSetting(storage, ~key=autoSyncSettingKey, ~value=JSON.Encode.bool(enabled))

let getPrimaryProvider = async (storage: Storage.t): result<
  option<providerConfig>,
  Storage.storageError,
> =>
  switch (await loadProviders(storage), await loadPrimaryProviderId(storage)) {
  | (Error(e), _) | (_, Error(e)) => Error(e)
  | (Ok(providers), Ok(primaryId)) =>
    let selected = switch primaryId {
    | Some(id) => providers->Array.find(p => p.id == id)
    | None => None
    }
    Ok(
      switch selected {
      | Some(p) => Some(p)
      | None => providers->Array.find(p => p.enabled)->Option.orElse(providers->Array.get(0))
      },
    )
  }

// --- Vault metadata codecs (DEK keyId is stable across passphrase re-wraps) ---

let encodeWrappedKey = (wrapped: SyncCrypto.wrappedKey): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("keyId", JSON.Encode.string(wrapped.keyId)),
      ("wrapAlgorithm", JSON.Encode.string(SyncCrypto.cipherSuiteToString(wrapped.wrapAlgorithm))),
      (
        "kdfParams",
        JSON.Encode.object(
          Dict.fromArray([
            ("algorithm", SyncCrypto.kdfAlgorithmToJson(wrapped.kdfParams.algorithm)),
            ("saltBase64", JSON.Encode.string(wrapped.kdfParams.saltBase64)),
          ]),
        ),
      ),
      ("nonceBase64", JSON.Encode.string(wrapped.nonceBase64)),
      ("wrappedDekBase64", JSON.Encode.string(wrapped.wrappedDekBase64)),
    ]),
  )

let decodeKdfAlgorithm = (json: JSON.t): result<SyncCrypto.kdfAlgorithm, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("KDF algorithm must be an object.")
  | Some(obj) =>
    switch Codecs.getString(obj, "algorithm") {
    | Error(e) => Error(e)
    | Ok("PBKDF2_SHA256") =>
      switch Codecs.getInt(obj, "iterations") {
      | Ok(iterations) =>
        let algorithm: SyncCrypto.kdfAlgorithm = SyncCrypto.PBKDF2_SHA256({
          iterations: iterations,
        })
        Ok(algorithm)
      | Error(e) => Error(e)
      }
    | Ok("Argon2id") =>
      switch (
        Codecs.getInt(obj, "memoryKiB"),
        Codecs.getInt(obj, "iterations"),
        Codecs.getInt(obj, "parallelism"),
      ) {
      | (Ok(memoryKiB), Ok(iterations), Ok(parallelism)) =>
        let algorithm: SyncCrypto.kdfAlgorithm = SyncCrypto.Argon2id({
          memoryKiB,
          iterations,
          parallelism,
        })
        Ok(algorithm)
      | (Error(e), _, _) | (_, Error(e), _) | (_, _, Error(e)) => Error(e)
      }
    | Ok(other) => Error(`Unknown KDF algorithm "${other}".`)
    }
  }

let decodeWrappedKey = (json: JSON.t): result<SyncCrypto.wrappedKey, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Wrapped key must be a JSON object.")
  | Some(obj) =>
    switch (
      Codecs.getString(obj, "keyId"),
      Codecs.getString(obj, "wrapAlgorithm")->Result.flatMap(raw =>
        SyncCrypto.cipherSuiteFromString(raw)->Result.mapError(cryptoErrorToString)
      ),
      Dict.get(obj, "kdfParams")->Option.mapOr(Error("Missing \"kdfParams\"."), kdfJson =>
        switch JSON.Decode.object(kdfJson) {
        | None => Error("kdfParams must be an object.")
        | Some(kdfObj) =>
          switch (
            Dict.get(kdfObj, "algorithm")->Option.mapOr(
              Error("Missing \"algorithm\"."),
              decodeKdfAlgorithm,
            ),
            Codecs.getString(kdfObj, "saltBase64"),
          ) {
          | (Ok(algorithm), Ok(saltBase64)) =>
            let params: SyncCrypto.kdfParams = {algorithm: algorithm, saltBase64: saltBase64}
            Ok(params)
          | (Error(e), _) | (_, Error(e)) => Error(e)
          }
        }
      ),
      Codecs.getString(obj, "nonceBase64"),
      Codecs.getString(obj, "wrappedDekBase64"),
    ) {
    | (Ok(keyId), Ok(wrapAlgorithm), Ok(kdfParams), Ok(nonceBase64), Ok(wrappedDekBase64)) =>
      Ok({keyId, wrapAlgorithm, kdfParams, nonceBase64, wrappedDekBase64})
    | (Error(e), _, _, _, _)
    | (_, Error(e), _, _, _)
    | (_, _, Error(e), _, _)
    | (_, _, _, Error(e), _)
    | (_, _, _, _, Error(e)) =>
      Error(e)
    }
  }

let encodeRecoveryDescriptor = (descriptor: SyncCrypto.recoveryKeyDescriptor): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("keyId", JSON.Encode.string(descriptor.keyId)),
      ("createdAt", JSON.Encode.float(descriptor.createdAt)),
      ("rotatedFromKeyId", Codecs.optStrToJson(descriptor.rotatedFromKeyId)),
      ("wrapAlgorithm", JSON.Encode.string(SyncCrypto.cipherSuiteToString(descriptor.wrapAlgorithm))),
      ("wrappedDekBase64", JSON.Encode.string(descriptor.wrappedDekBase64)),
      ("nonceBase64", JSON.Encode.string(descriptor.nonceBase64)),
    ]),
  )

let decodeRecoveryDescriptor = (json: JSON.t): result<
  SyncCrypto.recoveryKeyDescriptor,
  string,
> =>
  switch JSON.Decode.object(json) {
  | None => Error("Recovery key descriptor must be a JSON object.")
  | Some(obj) =>
    switch (
      Codecs.getString(obj, "keyId"),
      Codecs.getFloat(obj, "createdAt"),
      Codecs.getOptString(obj, "rotatedFromKeyId"),
      Codecs.getString(obj, "wrapAlgorithm")->Result.flatMap(raw =>
        SyncCrypto.cipherSuiteFromString(raw)->Result.mapError(cryptoErrorToString)
      ),
      Codecs.getString(obj, "wrappedDekBase64"),
      Codecs.getString(obj, "nonceBase64"),
    ) {
    | (
        Ok(keyId),
        Ok(createdAt),
        Ok(rotatedFromKeyId),
        Ok(wrapAlgorithm),
        Ok(wrappedDekBase64),
        Ok(nonceBase64),
      ) =>
      Ok({
        keyId,
        createdAt,
        rotatedFromKeyId,
        wrapAlgorithm,
        wrappedDekBase64,
        nonceBase64,
      })
    | (Error(e), _, _, _, _, _)
    | (_, Error(e), _, _, _, _)
    | (_, _, Error(e), _, _, _)
    | (_, _, _, Error(e), _, _)
    | (_, _, _, _, Error(e), _)
    | (_, _, _, _, _, Error(e)) =>
      Error(e)
    }
  }

let encodeVaultMetadata = (vault: vaultMetadata): JSON.t =>
  JSON.Encode.object(
    Dict.fromArray([
      ("version", JSON.Encode.float(1.0)),
      ("keyId", JSON.Encode.string(vault.keyId)),
      ("wrappedKey", encodeWrappedKey(vault.wrappedKey)),
      (
        "recovery",
        switch vault.recovery {
        | Some(d) => encodeRecoveryDescriptor(d)
        | None => JSON.Encode.null
        },
      ),
    ]),
  )

let decodeVaultMetadata = (json: JSON.t): result<vaultMetadata, string> =>
  switch JSON.Decode.object(json) {
  | None => Error("Vault metadata must be a JSON object.")
  | Some(obj) =>
    switch (
      Codecs.getString(obj, "keyId"),
      Dict.get(obj, "wrappedKey")->Option.mapOr(Error("Missing \"wrappedKey\"."), decodeWrappedKey),
      Dict.get(obj, "recovery")->Option.mapOr(Ok(None), recoveryJson =>
        switch JSON.Decode.null(recoveryJson) {
        | Some(_) => Ok(None)
        | None => decodeRecoveryDescriptor(recoveryJson)->Result.map(d => Some(d))
        }
      ),
    ) {
    | (Ok(keyId), Ok(wrappedKey), Ok(recovery)) =>
      if String.length(String.trim(keyId)) == 0 {
        Error("Vault keyId cannot be empty.")
      } else {
        Ok({keyId, wrappedKey, recovery})
      }
    | (Error(e), _, _) | (_, Error(e), _) | (_, _, Error(e)) => Error(e)
    }
  }

let loadVault = async (storage: Storage.t): result<
  option<vaultMetadata>,
  Storage.storageError,
> =>
  switch await SyncStorage.loadSetting(storage, ~key=vaultSettingKey) {
  | Error(e) => Error(e)
  | Ok(None) => Ok(None)
  | Ok(Some(json)) =>
    decodeVaultMetadata(json)
    ->Result.map(v => Some(v))
    ->Result.mapError(msg => Storage.DecodeFailed(msg))
  }

let saveVault = async (storage: Storage.t, vault: vaultMetadata): result<
  unit,
  Storage.storageError,
> =>
  await SyncStorage.saveSetting(
    storage,
    ~key=vaultSettingKey,
    ~value=encodeVaultMetadata(vault),
  )

// --- Vault lifecycle ---

let setupVault = async (
  storage: Storage.t,
  ~passphrase: string,
  ~keyId: string,
  ~kdfAlgorithm: SyncCrypto.kdfAlgorithm=SyncCrypto.defaultKdfAlgorithm,
): result<vaultMetadata, string> => {
  let trimmedPassphrase = passphrase
  if String.length(trimmedPassphrase) == 0 {
    Error("Passphrase cannot be empty.")
  } else {
    switch await SyncCrypto.createWrappedKey(~passphrase=trimmedPassphrase, ~keyId, ~kdfAlgorithm) {
    | Error(e) => Error(cryptoErrorToString(e))
    | Ok((_dek, wrappedKey)) =>
      let vault: vaultMetadata = {keyId, wrappedKey, recovery: None}
      switch await saveVault(storage, vault) {
      | Error(e) => Error(storageErrorToString(e))
      | Ok() => Ok(vault)
      }
    }
  }
}

let unlockVault = async (
  storage: Storage.t,
  ~passphrase: string,
): result<SyncProvider.encryptionConfig, string> =>
  switch await loadVault(storage) {
  | Error(e) => Error(storageErrorToString(e))
  | Ok(None) => Error("No encryption vault configured. Set up a passphrase first.")
  | Ok(Some(vault)) =>
    switch await SyncCrypto.unlockWithPassphrase(~wrapped=vault.wrappedKey, ~passphrase) {
    | Error(e) => Error(cryptoErrorToString(e))
    | Ok(dek) => Ok({dek, keyId: vault.keyId})
    }
  }

// Re-wraps the same DEK under a fresh passphrase; `vault.keyId` (DEK id used in
// encrypted envelopes) stays stable while the wrap slot keyId changes.
let changePassphrase = async (
  storage: Storage.t,
  ~oldPassphrase: string,
  ~newPassphrase: string,
  ~newWrapKeyId: string,
  ~kdfAlgorithm: SyncCrypto.kdfAlgorithm=SyncCrypto.defaultKdfAlgorithm,
): result<vaultMetadata, string> => {
  if String.length(newPassphrase) == 0 {
    Error("New passphrase cannot be empty.")
  } else {
    switch await loadVault(storage) {
    | Error(e) => Error(storageErrorToString(e))
    | Ok(None) => Error("No encryption vault configured. Set up a passphrase first.")
    | Ok(Some(vault)) =>
      switch await SyncCrypto.changePassphrase(
        ~wrapped=vault.wrappedKey,
        ~oldPassphrase,
        ~newPassphrase,
        ~newKeyId=newWrapKeyId,
        ~kdfAlgorithm,
      ) {
      | Error(e) => Error(cryptoErrorToString(e))
      | Ok(wrappedKey) =>
        let updated: vaultMetadata = {...vault, wrappedKey}
        switch await saveVault(storage, updated) {
        | Error(e) => Error(storageErrorToString(e))
        | Ok() => Ok(updated)
        }
      }
    }
  }
}

let generateRecoveryKey = async (
  storage: Storage.t,
  ~encryption: SyncProvider.encryptionConfig,
  ~recoveryKeyId: string,
  ~now: Types.timestamp,
): result<SyncCrypto.recoveryKey, string> =>
  switch await loadVault(storage) {
  | Error(e) => Error(storageErrorToString(e))
  | Ok(None) => Error("No encryption vault configured. Set up a passphrase first.")
  | Ok(Some(vault)) if vault.keyId != encryption.keyId =>
    Error("Unlocked encryption key does not match the stored vault.")
  | Ok(Some(vault)) =>
    let rotatedFromKeyId = vault.recovery->Option.map(r => r.keyId)
    switch await SyncCrypto.generateRecoveryKey(
      ~dek=encryption.dek,
      ~keyId=recoveryKeyId,
      ~createdAt=now,
      ~rotatedFromKeyId,
    ) {
    | Error(e) => Error(cryptoErrorToString(e))
    | Ok(recoveryKey) =>
      let updated: vaultMetadata = {...vault, recovery: Some(recoveryKey.descriptor)}
      switch await saveVault(storage, updated) {
      | Error(e) => Error(storageErrorToString(e))
      | Ok() => Ok(recoveryKey)
      }
    }
  }

let exportRecoveryKeyBundle = (
  recoveryKey: SyncCrypto.recoveryKey,
  ~dekKeyId: string,
): string =>
  JSON.stringify(
    JSON.Encode.object(
      Dict.fromArray([
        ("app", JSON.Encode.string("yatl")),
        ("kind", JSON.Encode.string("recovery-key")),
        ("version", JSON.Encode.float(1.0)),
        ("dekKeyId", JSON.Encode.string(dekKeyId)),
        ("secretBase64", JSON.Encode.string(SyncCrypto.exportRecoveryKey(recoveryKey))),
        ("descriptor", encodeRecoveryDescriptor(recoveryKey.descriptor)),
      ]),
    ),
  )

let importRecoveryKeyBundle = (raw: string): result<
  (SyncCrypto.recoveryKey, string),
  string,
> => {
  let parsed = try {
    Ok(JSON.parseOrThrow(raw))
  } catch {
  | JsExn(_) => Error("Recovery key file is not valid JSON.")
  }
  switch parsed {
  | Error(e) => Error(e)
  | Ok(json) =>
    switch JSON.Decode.object(json) {
    | None => Error("Recovery key bundle root must be a JSON object.")
    | Some(obj) =>
      switch (
        Codecs.getString(obj, "app"),
        Codecs.getString(obj, "kind"),
        Codecs.getInt(obj, "version"),
        Codecs.getString(obj, "dekKeyId"),
        Codecs.getString(obj, "secretBase64"),
        Dict.get(obj, "descriptor")->Option.mapOr(
          Error("Missing \"descriptor\"."),
          decodeRecoveryDescriptor,
        ),
      ) {
      | (Ok(app), Ok(kind), Ok(version), Ok(dekKeyId), Ok(secretBase64), Ok(descriptor)) =>
        if app != "yatl" || kind != "recovery-key" {
          Error("File is not a yatl recovery key bundle.")
        } else if version > 1 {
          Error(`Unsupported recovery key bundle version ${Int.toString(version)}.`)
        } else {
          switch SyncCrypto.importRecoveryKey(~secretBase64, ~descriptor) {
          | Error(e) => Error(cryptoErrorToString(e))
          | Ok(recoveryKey) => Ok((recoveryKey, dekKeyId))
          }
        }
      | (Error(e), _, _, _, _, _)
      | (_, Error(e), _, _, _, _)
      | (_, _, Error(e), _, _, _)
      | (_, _, _, Error(e), _, _)
      | (_, _, _, _, Error(e), _)
      | (_, _, _, _, _, Error(e)) =>
        Error(e)
      }
    }
  }
}

let recoverVaultFromBundle = async (
  storage: Storage.t,
  ~rawBundle: string,
  ~newPassphrase: string,
  ~newWrapKeyId: string,
  ~kdfAlgorithm: SyncCrypto.kdfAlgorithm=SyncCrypto.defaultKdfAlgorithm,
): result<(vaultMetadata, SyncProvider.encryptionConfig), string> =>
  if String.length(newPassphrase) == 0 {
    Error("New passphrase cannot be empty.")
  } else {
    switch importRecoveryKeyBundle(rawBundle) {
    | Error(e) => Error(e)
    | Ok((recoveryKey, dekKeyId)) =>
      switch await SyncCrypto.restoreDekFromRecoveryKey(~recoveryKey) {
      | Error(e) => Error(cryptoErrorToString(e))
      | Ok(dek) =>
        switch await SyncCrypto.rewrapDekWithPassphrase(
          ~dek,
          ~passphrase=newPassphrase,
          ~keyId=newWrapKeyId,
          ~kdfAlgorithm,
        ) {
        | Error(e) => Error(cryptoErrorToString(e))
        | Ok(wrappedKey) =>
          let vault: vaultMetadata = {
            keyId: dekKeyId,
            wrappedKey,
            recovery: Some(recoveryKey.descriptor),
          }
          switch await saveVault(storage, vault) {
          | Error(e) => Error(storageErrorToString(e))
          | Ok() => Ok((vault, {dek, keyId: dekKeyId}))
          }
        }
      }
    }
  }

// --- Device management ---

let listDevices = async (storage: Storage.t): result<
  array<device>,
  Storage.storageError,
> =>
  (await SyncStorage.listDevices(storage))->Result.map(devices => {
    let copy = Array.copy(devices)
    copy->Array.sort((a, b) => String.compare(a.displayName, b.displayName))
    copy
  })

let loadLocalDevice = async (storage: Storage.t): result<
  option<device>,
  Storage.storageError,
> =>
  switch await SyncStorage.loadSetting(storage, ~key=SyncStorage.localDeviceIdSettingKey) {
  | Error(e) => Error(e)
  | Ok(None) => Ok(None)
  | Ok(Some(json)) =>
    switch JSON.Decode.string(json)->Option.mapOr(Error("Stored device ID is not a string."), DeviceId.fromString) {
    | Error(msg) => Error(Storage.DecodeFailed(msg))
    | Ok(deviceId) => await SyncStorage.getDeviceById(storage, deviceId)
    }
  }

let renameLocalDevice = async (
  storage: Storage.t,
  ~deviceId: DeviceId.t,
  ~displayName: string,
  ~now: Types.timestamp,
): result<device, Storage.storageError> =>
  await SyncStorage.renameDevice(storage, ~deviceId, ~displayName, ~now)

// --- Status, pending operations & human-readable errors ---

let humanizeError = (raw: string): string => {
  let msg = String.trim(raw)
  let lower = String.toLowerCase(msg)
  let contains = needle => String.includes(lower, String.toLowerCase(needle))
  if contains("network error") || contains("fetch") || contains("failed to fetch") {
    "Network problem: check your internet connection and the WebDAV server URL."
  } else if contains("authentication failed") || contains("http 401") || contains("http 403") {
    "Authentication failed: check your username and password (or app password)."
  } else if (
    contains("remote manifest changed") ||
    contains("http 412") ||
    contains("precondition")
  ) {
    "Another device updated the server at the same time (412 conflict). Run Sync now to retry."
  } else if contains("storage quota exceeded") || contains("http 507") {
    "The sync server is out of storage quota. Free space on the server and retry."
  } else if (
    contains("decryption failed") ||
    contains("invalid passphrase") ||
    contains("corrupt remote payload")
  ) {
    "Could not decrypt remote data: wrong passphrase or the data was tampered with."
  } else if contains("unsupported remote protocol version") || contains("unsupported") {
    "This server uses an unsupported sync protocol version."
  } else if contains("vault is locked") {
    "Encryption vault is locked. Unlock it with your passphrase to sync."
  } else if String.length(msg) == 0 {
    "Unknown sync error."
  } else {
    msg
  }
}

let pendingOperationCount = async (
  storage: Storage.t,
  ~providerId: option<string>=None,
): result<int, Storage.storageError> => {
  switch (await SyncStorage.loadAllOperations(storage), await loadProviders(storage), await loadPrimaryProviderId(storage)) {
  | (Error(e), _, _) | (_, Error(e), _) | (_, _, Error(e)) => Error(e)
  | (Ok(ops), Ok(providers), Ok(primaryId)) =>
    if Array.length(providers) == 0 {
      Ok(0)
    } else {
      let targetId = switch providerId {
      | Some(id) => Some(id)
      | None =>
        switch primaryId {
        | Some(id) if providers->Array.some(p => p.id == id) => Some(id)
        | _ => providers->Array.find(p => p.enabled)->Option.map(p => p.id)->Option.orElse(providers->Array.get(0)->Option.map(p => p.id))
        }
      }
      switch targetId {
      | None => Ok(0)
      | Some(pid) =>
        switch await SyncStorage.loadProviderSyncState(storage, ~providerId=pid) {
        | Error(e) => Error(e)
        | Ok(None) => Ok(Array.length(ops))
        | Ok(Some(state)) =>
          let pending = ops->Array.filter(op =>
            op.sequence > SyncCausality.VersionVector.get(state.acknowledgedVector, op.deviceId)
          )->Array.length
          Ok(pending)
        }
      }
    }
  }
}

let unresolvedConflictCount = async (storage: Storage.t): result<int, Storage.storageError> =>
  (await SyncStorage.loadOpenConflicts(storage))->Result.map(cs => Array.length(cs))

let statusSnapshot = async (
  storage: Storage.t,
  ~providerId: option<string>=None,
): result<syncStatusSnapshot, Storage.storageError> =>
  switch (await loadProviders(storage), await loadPrimaryProviderId(storage), await unresolvedConflictCount(storage)) {
  | (Error(e), _, _) | (_, Error(e), _) | (_, _, Error(e)) => Error(e)
  | (Ok(providers), Ok(primaryId), Ok(openConflicts)) =>
    let target = switch providerId {
    | Some(id) => providers->Array.find(p => p.id == id)
    | None =>
      switch primaryId->Option.flatMap(id => providers->Array.find(p => p.id == id)) {
      | Some(p) => Some(p)
      | None => providers->Array.find(p => p.enabled)->Option.orElse(providers->Array.get(0))
      }
    }
    switch target {
    | None =>
      Ok({
        providerId: None,
        providerName: None,
        connectionStatus: "Not configured",
        lastSuccessfulSync: None,
        pendingOperations: 0,
        openConflicts,
        lastError: None,
        totalProviders: Array.length(providers),
        enabledProviders: providers->Array.filter(p => p.enabled)->Array.length,
      })
    | Some(provider) =>
      switch (
        await SyncStorage.loadProviderSyncState(storage, ~providerId=provider.id),
        await pendingOperationCount(storage, ~providerId=Some(provider.id)),
      ) {
      | (Error(e), _) | (_, Error(e)) => Error(e)
      | (Ok(stateOpt), Ok(pendingOperations)) =>
        let (connectionStatus, lastSuccessfulSync, lastError) = switch stateOpt {
        | None => (
            provider.enabled ? "Ready (not synced yet)" : "Disabled",
            None,
            None,
          )
        | Some(state) =>
          let statusLabel = switch state.status {
          | Idle => provider.enabled ? "Idle (ready)" : "Disabled"
          | Syncing => "Syncing…"
          | ErrorStatus(_) => "Error"
          | Offline => "Offline"
          | Disabled => "Disabled"
          }
          (statusLabel, state.lastSuccessfulSync, state.lastError)
        }
        Ok({
          providerId: Some(provider.id),
          providerName: Some(provider.name),
          connectionStatus,
          lastSuccessfulSync,
          pendingOperations,
          openConflicts,
          lastError,
          totalProviders: Array.length(providers),
          enabledProviders: providers->Array.filter(p => p.enabled)->Array.length,
        })
      }
    }
  }

// --- Workspace materialization from journal replay ---

// Writes replay-derived tasks/projects (journaled) and merges journaled plans/deps/sessions
// with any pre-existing rows so legacy unjournaled workspace data is never wiped.
let materializeWorkspace = async (storage: Storage.t): result<unit, Storage.storageError> =>
  switch await SyncStorage.replayWorkspace(storage) {
  | Error(e) => Error(e)
  | Ok(state) =>
    switch await Storage.loadFullWorkspace(storage) {
    | Error(e) => Error(e)
    | Ok((existingProjects, existingTasks, existingPlans, existingDeps, existingSessions, events)) =>
      let merge = (existing, live, kind, idOf) => {
        let liveIds = Set.make()
        live->Array.forEach(item => Set.add(liveIds, idOf(item)))
        let kept = existing->Array.filter(item =>
          !Set.has(liveIds, idOf(item)) &&
          !SyncJournal.isEntityDeleted(state, kind, idOf(item))
        )
        Array.concat(kept, live)
      }
      let projects = merge(existingProjects, SyncJournal.liveProjects(state), ProjectEntity, p => p.id)
      let tasksMerged = merge(existingTasks, SyncJournal.liveTasks(state), TaskEntity, t => t.id)
      let tasks = tasksMerged->Array.mapWithIndex((task, index) => {...task, sortOrder: index})
      let plans = merge(existingPlans, SyncJournal.livePlans(state), PlanEntity, p => p.id)
      let dependencies = merge(
        existingDeps,
        SyncJournal.liveDependencies(state),
        DependencyEntity,
        d => d.id,
      )
      let workSessions = merge(
        existingSessions,
        SyncJournal.liveWorkSessions(state),
        WorkSessionEntity,
        ws => ws.id,
      )
      await Storage.replaceFullWorkspace(
        storage,
        ~projects,
        ~tasks,
        ~plans,
        ~dependencies,
        ~workSessions,
        ~events,
      )
    }
  }

// --- WebDAV adapter construction & connection test ---

let toWebDAVConfig = (provider: providerConfig): WebDAVProvider.webdavConfig => {
  providerId: provider.id,
  baseUrl: provider.baseUrl,
  username: provider.username,
  password: provider.password,
  rootPath: provider.rootPath,
  requireHttps: true,
  allowInsecureHttpForTests: false,
  conditionalUpdateFallback: provider.conditionalUpdateFallback,
}

let testProviderConnection = async (
  storage: Storage.t,
  ~providerId: string,
  ~transport: option<WebDAVProvider.transport>=None,
  ~encryption: option<SyncProvider.encryptionConfig>=None,
): result<string, string> =>
  switch await loadProviders(storage) {
  | Error(e) => Error(storageErrorToString(e))
  | Ok(providers) =>
    switch providers->Array.find(p => p.id == providerId) {
    | None => Error(`Provider "${providerId}" was not found.`)
    | Some(provider) =>
      if !providerKindAvailable(provider.kind) {
        Error(`Provider "${provider.name}" is planned and not available yet.`)
      } else {
        let created = switch transport {
        | Some(t) => WebDAVProvider.create(~config=toWebDAVConfig(provider), ~transport=t, ~encryption)
        | None => WebDAVProvider.create(~config=toWebDAVConfig(provider), ~encryption)
        }
        switch created {
        | Error(e) => Error(e)
        | Ok(dav) =>
          switch await WebDAVProvider.healthCheck(dav) {
          | Ok() => Ok("Connection successful.")
          | Error(err) => Error(SyncProvider.providerErrorToMessage(err))
          }
        }
      }
    }
  }

let resolveSyncEncryption = async (
  storage: Storage.t,
  ~provider: providerConfig,
  ~encryption: option<SyncProvider.encryptionConfig>,
  ~passphrase: option<string>,
): result<option<SyncProvider.encryptionConfig>, string> =>
  switch encryption {
  | Some(enc) => Ok(provider.encrypted ? Some(enc) : None)
  | None =>
    if !provider.encrypted {
      Ok(None)
    } else {
      switch passphrase {
      | Some(p) =>
        let unlocked = await unlockVault(storage, ~passphrase=p)
        unlocked->Result.map(e => Some(e))
      | None =>
        switch await loadVault(storage) {
        | Error(e) => Error(storageErrorToString(e))
        | Ok(Some(_)) => Error("Vault is locked. Enter your passphrase to sync.")
        | Ok(None) =>
          Error(
            "Encryption is enabled for this provider, but no passphrase vault is configured. Set up encryption first.",
          )
        }
      }
    }
  }

// Manual sync against one enabled provider (defaults to primary provider).
let syncNow = async (
  storage: Storage.t,
  ~deviceId: DeviceId.t,
  ~now: Types.timestamp,
  ~providerId: option<string>=None,
  ~encryption: option<SyncProvider.encryptionConfig>=None,
  ~passphrase: option<string>=None,
  ~transport: option<WebDAVProvider.transport>=None,
  ~maxBatchOps: int=50,
): result<syncNowResult, string> =>
  switch (await loadProviders(storage), await loadPrimaryProviderId(storage)) {
  | (Error(e), _) | (_, Error(e)) => Error(storageErrorToString(e))
  | (Ok(providers), Ok(primaryId)) =>
    let target = switch providerId {
    | Some(id) => providers->Array.find(p => p.id == id)
    | None =>
      switch primaryId->Option.flatMap(id => providers->Array.find(p => p.id == id)) {
      | Some(p) => Some(p)
      | None => providers->Array.find(p => p.enabled)->Option.orElse(providers->Array.get(0))
      }
    }
    switch target {
    | None => Error("No sync provider configured. Add a WebDAV provider first.")
    | Some(provider) =>
      if !providerKindAvailable(provider.kind) {
        Error(`Provider "${provider.name}" is planned and not available yet.`)
      } else if !provider.enabled {
        Error(`Provider "${provider.name}" is disabled.`)
      } else {
        switch await resolveSyncEncryption(storage, ~provider, ~encryption, ~passphrase) {
        | Error(e) => Error(e)
        | Ok(effectiveEncryption) =>
          let created = switch transport {
          | Some(t) =>
            WebDAVProvider.create(
              ~config=toWebDAVConfig(provider),
              ~transport=t,
              ~encryption=effectiveEncryption,
            )
          | None =>
            WebDAVProvider.create(
              ~config=toWebDAVConfig(provider),
              ~encryption=effectiveEncryption,
            )
          }
          switch created {
          | Error(e) => Error(e)
          | Ok(dav) =>
            switch await SyncEngine.hydrate(storage, ~deviceId) {
            | Error(e) => Error(storageErrorToString(e))
            | Ok(engine) =>
              let coord = SyncCoordinator.create(engine)
              SyncCoordinator.registerProvider(coord, WebDAVProvider.asAdapter(dav))
              switch await SyncCoordinator.syncProvider(
                coord,
                ~providerId=provider.id,
                ~now,
                ~maxBatchOps,
                ~encryption=effectiveEncryption,
              ) {
              | Error(failure) =>
                switch failure.error {
                | SyncEngine.SyncFailed(msg) => Error(msg)
                | SyncEngine.LockBusy(msg) => Error(msg)
                }
              | Ok(outcome) =>
                switch await materializeWorkspace(storage) {
                | Error(e) => Error(storageErrorToString(e))
                | Ok() =>
                  switch (
                    await unresolvedConflictCount(storage),
                    await pendingOperationCount(storage, ~providerId=Some(provider.id)),
                  ) {
                  | (Error(e), _) | (_, Error(e)) => Error(storageErrorToString(e))
                  | (Ok(openConflicts), Ok(pendingOperations)) =>
                    Ok({
                      providerId: provider.id,
                      pulledBatches: outcome.pulledBatches,
                      pushedBatches: outcome.pushedBatches,
                      pushedOperations: outcome.pushedOperations,
                      openConflicts,
                      pendingOperations,
                      lastSuccessfulSync: outcome.state.lastSuccessfulSync,
                    })
                  }
                }
              }
            }
          }
        }
      }
    }
  }
