// Mobile cryptographic runtime adapter.
//
// Reuses the shared Web Crypto runtime from
// `src/Infrastructure/Sync/SyncCrypto.res` (`webCryptoRuntime`):
// CSPRNG (`getRandomValues`), PBKDF2-SHA256, AES-256-GCM, and base64
// helpers. On React Native this is backed by
// `react-native-get-random-values` (CSPRNG) + `expo-crypto` (subtle), which
// polyfill the global `crypto` surface declared as a dependency in
// `mobile/package.json`. The same runtime runs in Node for unit tests, so
// mobile and web share the identical encrypted-envelope format and can
// decrypt each other's data.
//
// See `SecureStorage.res` for the separate keychain-backed secret store.

let runtime: SyncCrypto.cryptoRuntime = SyncCrypto.webCryptoRuntime
