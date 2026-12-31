{-# LANGUAGE OverloadedStrings #-}

-- | The plugin's identity against facts that the test reads from the package directory, where cabal runs the suite.
module PluginIdentityTests (pluginIdentityTests) where

import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Infector.Plugin (identity)
import Infector.Protocol.Digest (digestOf)
import Infector.Protocol.Manifest (PluginIdentity (pluginBuild, pluginVersion))
import PluginSessions (filesBelow)
import SourceTreeModel (sourceTreeInput)
import System.FilePath (takeExtension)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

pluginIdentityTests :: TestTree
pluginIdentityTests =
    testGroup
        "plugin identity"
        [ testCase "takes its version from the version field of infector-plugin.cabal" $ do
            version <- versionField
            pluginVersion identity @?= version
        , -- A stray .hs file created below these directories after the last build makes this case fail by design.
          -- The splice reads the files only while the public library compiles, and cabal doesn't rebuild that library for a file that no stanza lists.
          testCase "takes its build fingerprint from infector-plugin.cabal and every .hs file below src, protocol, and ghc-api" $ do
            files <- sourceTree
            pluginBuild identity @?= digestOf (sourceTreeInput files)
        , testCase "spells the operator id condition-negation once, in the module that names every operator" $ do
            files <- sourceTree
            [path | (path, bytes) <- Map.toList files, line <- Char8.lines bytes, "condition-negation" `ByteString.isInfixOf` line]
                @?= ["protocol/Infector/Protocol/OperatorCatalog.hs"]
        , testCase "gives no operator its catalog entry through a wildcard, so a new operator stops the compilation" $ do
            catalog <- ByteString.readFile "ghc-api/shared/Infector/Ghc/Catalog.hs"
            filter ("_ ->" `ByteString.isInfixOf`) (Char8.lines catalog) @?= []
        ]

-- | The value of the top-level @version@ field of the package description.
versionField :: IO Text
versionField = do
    bytes <- ByteString.readFile packageDescription
    text <- either (\problem -> assertFailure (packageDescription <> " isn't UTF-8: " <> show problem)) pure (decodeUtf8' bytes)
    case [Text.strip value | line <- Text.lines text, Just value <- [Text.stripPrefix "version:" line]] of
        [version] -> pure version
        found -> assertFailure ("expected one top-level version field in " <> packageDescription <> ", but found " <> show found)

{- | The package description and every file with an extension of @.hs@ or @.inc@ below @src@, @protocol@, and @ghc-api@, with its bytes.
Each file's name is its path relative to the package directory with @/@ between its directories.
-}
sourceTree :: IO (Map Text ByteString.ByteString)
sourceTree = do
    sources <- concatMap (filter ((`elem` [".hs", ".inc"]) . takeExtension)) <$> traverse filesBelow ["src", "protocol", "ghc-api"]
    Map.fromList <$> traverse (\path -> (,) (Text.pack path) <$> ByteString.readFile path) (packageDescription : sources)

packageDescription :: FilePath
packageDescription = "infector-plugin.cabal"
