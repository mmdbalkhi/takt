# React Native Android — Takt/YATL Integration Plan

## Baseline (verified)
- `main` at `f297f21`, 239 tests passing, 0 failures, `npm run build` clean (0 warnings).
- Domain/sync/journal logic is pure ReScript in `src/`: `SyncTypes`, `SyncJournal`, `SyncCausality`, `SyncEngine`, `SyncProvider`, `SyncCrypto`, `SyncCodecs`, `SyncStorage`, `Migrations`.
- Platform boundaries (browser-only):
  - `src/Infrastructure/Browser.res` — `Date.now`, `crypto.randomUUID`/`getRandomValues`, `localStorage`, `window`.
  - `src/Infrastructure/IndexedDB.res` + `IndexedDB.js` — IndexedDB FFI (`commitBatch`, `commitJournaledTransaction`, `getAll`, `getByKey`, `getByIndex`, `addIfAbsent`).
  - `src/Infrastructure/Sync/SyncCrypto.res` — injectable `cryptoRuntime` record (CSPRNG, PBKDF2, AES-256-GCM, base64).
  - `src/Infrastructure/Sync/SyncStorage.res` — hard-bound to IndexedDB (append-only journal, atomic transaction, device/snapshot/syncState/conflict/settings stores).
- `Storage.t = {db: IndexedDB.db}` is concrete to IndexedDB; `SyncEngine.hydrate(storage)` takes `Storage.t`. Reusing `SyncEngine` verbatim on RN requires either abstracting `Storage.t` (out of scope for slice 1) or a mobile `Storage.t`-equivalent that mirrors `SyncStorage`'s signatures over a native bridge.

## Goal (this slice)
Add a minimal React Native / Android foundation under `mobile/` that:
- Reuses domain/sync/journal logic from `src/` (no duplication of conflict or journal rules).
- Provides platform adapters: persistent storage (native bridge → SQLite/AsyncStorage on Android), crypto runtime (CSPRNG + PBKDF2 + AES-256-GCM), secure key storage (Android Keystore / keychain).
- Is verifiable without a full RN toolchain: adapter code compiled by ReScript to `.res.mjs` and unit-tested via node as part of `npm test`.
- Does NOT modify existing web source or break `npm test` / `npm run build`.

## Mobile layout
```
mobile/
  package.json          # React Native project (react-native, expo, react-native-keychain,
                        # react-native-sqlite-storage, expo-crypto) — separate from root.
  metro.config.js       # Metro bundler (resolves .res.mjs, node_modules).
  App.tsx               # Minimal RN entry (scaffolding).
  android/
    build.gradle, settings.gradle, gradle/wrapper, AndroidManifest.xml,
    app/build.gradle, app/src/main/... (MainApplication, MainActivity) — scaffolding only.
  src/
    index.res           # Re-export adapters.
    adapters/
      StorageBridge.res      # Abstract native storage bridge (get/set/transaction) + in-memory impl for tests.
      MobileStorage.res      # MobileStorage.t mirroring SyncStorage's sync surface over the bridge.
      CryptoAdapter.res      # cryptoRuntime record impl (CSPRNG, PBKDF2, AES-GCM, base64).
      SecureStorage.res      # Secure storage interface (get/set/delete), Keystore/keychain wiring note.
  # Compiled by root rescript build (mobile/src added to rescript.json sources) → *.res.mjs committed.
tests/
  Mobile/
    AdapterTests.res        # ReScript tests (compiled as dev, run via node in npm test).
```

## Platform adapters needed (documented)
| Adapter | Web equivalent | RN/Android implementation | Notes |
|---------|---------------|---------------------------|-------|
| Time/UUID | `Browser.res` (`Date.now`, `crypto.randomUUID`) | `Date.now()`, `expo-crypto`/`react-native-get-random-values` + UUID v4 | `generateId` already CSPRNG-safe (Phase 5 fix). |
| Persistent storage | IndexedDB (`IndexedDB.res`) | SQLite (`react-native-sqlite-storage`) for journal/atomic txn; AsyncStorage for settings | `MobileStorage.t` mirrors `SyncStorage` signatures. |
| Crypto runtime | Web Crypto (`SyncCrypto.res`) | `expo-crypto` (`getRandomBytes`, `pbkdf2`, `AES-GCM`) | Same `cryptoRuntime` record shape; interoperable envelope format. |
| Secure key store | `localStorage` (not secure) | `react-native-keychain` (Android Keystore) | Passphrase/recovery/device tokens only. |

## Verification
- `npm test`: 239 prior + new mobile adapter tests, 0 failed.
- `npm run build`: 0 warnings.
- Mobile adapter tests run via node (no RN metro/Android SDK required for CI).

## Assumptions / open questions
- RN toolchain (Android SDK, Xcode) not assumed present in CI; mobile adapter logic tested via node, RN project is scaffolding.
- `mobile/src` added to root `rescript.json` sources so `.res.mjs` are generated/committed per repo convention.
- Full `SyncEngine` wiring to mobile storage deferred to a later slice (requires abstracting `Storage.t`).
