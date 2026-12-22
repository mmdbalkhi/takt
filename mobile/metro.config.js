const { getDefaultConfig, mergeConfig } = require('@react-native/metro-config');

/**
 * Metro configuration for the YATL React Native Android client.
 *
 * The mobile adapter layer under mobile/src/ is authored in ReScript and compiled
 * to `.res.mjs` (ES modules) by the root rescript build. Metro must resolve and
 * transform those files alongside regular JS/TS so the RN bundle can require them.
 */
const config = mergeConfig(
  getDefaultConfig(__dirname),
  {
    resolver: {
      // Resolve compiled ReScript modules next to their source files.
      sourceExts: ['*.res.mjs', 'js', 'mjs', 'jsx', 'json', 'ts', 'tsx'],
      blockList: [],
    },
    transformer: {
      getTransformOptions: async () => ({
        transform: {
          experimentalImportSupport: false,
          inlineRequires: true,
        },
      }),
    },
  }
);

module.exports = config;
