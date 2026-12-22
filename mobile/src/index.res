// Mobile adapter layer public entry point.
//
// Consumers import the adapter modules directly (they are compiled to
// `.res.mjs` by the root rescript build):
//
//   import * as StorageBridge from "./adapters/StorageBridge"
//   import * as MobileStorage from "./adapters/MobileStorage"
//   import * as CryptoAdapter from "./adapters/CryptoAdapter"
//   import * as SecureStorage from "./adapters/SecureStorage"
//
// RN wires them together:
//   - MobileStorage.Make(SQLiteBridge)  (persistent journal/settings)
//   - CryptoAdapter.runtime             (CSPRNG + PBKDF2 + AES-256-GCM)
//   - SecureStorage.make()              (Keychain-backed secret store)
