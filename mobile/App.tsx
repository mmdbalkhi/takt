/**
 * Takt/YATL — React Native Android client root component.
 *
 * Scaffolding. The domain/sync/journal logic lives in the shared ReScript core
 * (`src/`) and is reused via the mobile adapters in `mobile/src/adapters/`
 * (StorageBridge, MobileStorage, CryptoAdapter, SecureStorage).
 *
 * The ReScript adapter sources are compiled to `.res.mjs` by the root rescript
 * build and consumed by this React Native bundle via Metro.
 */

import { StatusBar } from 'expo-status-bar';
import { StyleSheet, Text, View } from 'react-native';

export default function App() {
  return (
    <View style={styles.container}>
      <Text style={styles.text}>Takt/YATL — React Native Android</Text>
      <StatusBar style="auto" />
    </View>
  );
}

const styles = StyleSheet.create({
  container: {
    flex: 1,
    backgroundColor: '#fff',
    alignItems: 'center',
    justifyContent: 'center',
  },
  text: {
    fontSize: 16,
  },
});
