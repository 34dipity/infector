{-# LANGUAGE TemplateHaskell #-}

-- | The plugin sources shipped with the executable and the fingerprint of their compiler adapter.
module Infector.BundledPlugin (pluginSources, bundledPluginBuild) where

import Data.ByteString (ByteString)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Infector.Adapter.PluginSources (embedPluginSources)
import Infector.Protocol.Digest (Digest)
import Infector.Protocol.SourceTree (sourceTreeDigest)

{- | The plugin's package description and every @.hs@ and @.inc@ file below its @src@, @protocol@, and @ghc-api@ directories.
Each comes with its path in the plugin's package and its bytes.
-}
pluginSources :: [(FilePath, ByteString)]
pluginSources = $(embedPluginSources)

-- | The digest of 'pluginSources', which names the bundled plugin's build in its manifests, its certificates, and its cache.
bundledPluginBuild :: Digest
bundledPluginBuild = sourceTreeDigest (Map.fromList [(Text.pack path, bytes) | (path, bytes) <- pluginSources])
