// Secure key/secret storage for mobile (React Native Android).
//
// Holds passphrase, recovery-key, and device-token material that must never
// be written to settings/shared preferences in plaintext.
//
// Production RN implementation: `react-native-keychain` (Android Keystore /
// iOS Keychain) via `Keychain.getGenericPassword` / `setGenericPassword` /
// `resetGenericPassword`. `make` below is an in-memory implementation used by
// unit tests so the contract is verifiable without a native toolchain.

type t = {store: ref<Map.t<string, string>>}

let make = (): t => {store: ref(Map.make())}

let get = (storage: t, key: string): result<option<string>, string> =>
  Ok(Map.get(storage.store.contents, key))

let set = (storage: t, key: string, value: string): result<unit, string> => {
  Map.set(storage.store.contents, key, value)
  Ok(())
}

let remove = (storage: t, key: string): result<unit, string> => {
  Map.delete(storage.store.contents, key)->ignore
  Ok(())
}

let keys = (storage: t): array<string> => {
  let out = []
  Map.forEachWithKey(storage.store.contents, (_value, key) => Array.push(out, key))
  out
}
