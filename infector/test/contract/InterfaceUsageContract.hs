{-# LANGUAGE OverloadedStrings #-}

{- | The reader of interface usage over the output of @ghc --show-iface@ from GHC 9.10.3, 9.12.4, and 9.14.2, below @fixtures/interface-usage@.
Each compiler printed the interface of the module @Registered@, which a plugin made depend on the file @witness.txt@.
Each also printed the interface of the module @Forged@, whose rule names print lines like that file's entry after the usage entries.
The section on interface usage in @docs/architecture.md@ says how to regenerate the fixtures.
-}
module InterfaceUsageContract (interfaceUsageTests) where

import Control.Exception (IOException, try)
import Data.ByteString qualified as ByteString
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Infector.Core.InterfaceUsage (InterfaceUsage (InterfaceUsage), UsageLayout (UsagesAfterDependencies, UsagesInHeader), readInterfaceUsage, usageLayout)
import Infector.Protocol.Digest (Digest, fingerprintOf, parseDigest)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

interfaceUsageTests :: TestTree
interfaceUsageTests =
    testGroup
        "interface usage"
        [ testCase "reads the same file entry and source hash from the interfaces of one module that GHC 9.10.3, 9.12.4, and 9.14.2 printed" sameUsage
        , testCase "takes the layout from the field of the usage entries or the spelling of the source hash, and nothing from a header with both" layouts
        , testCase "counts no rule name that prints a file entry after the usage entries, from the start of a line or indented" forgedEntries
        , testCase "accepts spaces in a path and requires the complete file entry on one line" fileBoundaries
        , testCase "counts each file entry from the dependencies to the first line that neither starts nor continues an entry in the layout of GHC 9.12" olderSection
        , testCase "counts no file entry after the dependencies in the layout of GHC 9.14" newerSection
        ]

compilers :: [String]
compilers = ["9.10.3", "9.12.4", "9.14.2"]

-- | The lines that @ghc --show-iface@ of this compiler printed for this module.
shownInterface :: String -> String -> IO [Text]
shownInterface name compiler = do
    let path = "fixtures/interface-usage/" <> name <> "-ghc-" <> compiler <> ".txt"
    result <- try @IOException (ByteString.readFile path)
    either (\problem -> assertFailure ("cannot read the fixture " <> path <> "; run this suite through cabal from the infector package: " <> show problem)) (pure . Text.lines . decodeUtf8) result

-- | The entry that a campaign expects for the witness file, which holds @witness@ and a line feed.
witnessEntry :: Text
witnessEntry = fileEntry "witness" "witness\n"

-- | The entry of a file in the fixtures' directory with this name and these bytes.
fileEntry :: Text -> ByteString.ByteString -> Text
fileEntry name bytes = "addDependentFile \"/tmp/infector-interface-usage/" <> name <> ".txt\" " <> Text.pack (show (fingerprintOf bytes))

sourceDigest :: Text -> IO Digest
sourceDigest = either (assertFailure . show) pure . parseDigest

-- | These lines inserted right after the dependencies, which end with the field @family instance modules:@ and its continuation lines.
afterDependencies :: [Text] -> [Text] -> IO [Text]
afterDependencies inserted shown = case break (Text.isPrefixOf "family instance modules:") shown of
    (before, dependencies : later) | (continuation, rest) <- span (Text.isPrefixOf " ") later -> pure (before <> [dependencies] <> continuation <> inserted <> rest)
    _ -> assertFailure "the interface names no family instance modules"

sameUsage :: Assertion
sameUsage = do
    source <- sourceDigest "05e26617245b8b14"
    usages <- traverse (fmap readInterfaceUsage . shownInterface "registered") compilers
    usages @?= [InterfaceUsage (Just source) (Set.singleton witnessEntry) | _ <- compilers]

layouts :: Assertion
layouts = do
    headers <- traverse (fmap (takeWhile (not . Text.isPrefixOf "exports:")) . shownInterface "registered") compilers
    map usageLayout headers @?= [Just UsagesAfterDependencies, Just UsagesAfterDependencies, Just UsagesInHeader]
    (header, rest) <- break (Text.isPrefixOf "exports:") <$> shownInterface "registered" "9.12.4"
    map usageLayout [header <> ["  usages: []"], filter (not . Text.isPrefixOf "  src_hash:") header] @?= [Nothing, Nothing]
    readInterfaceUsage (header <> ["  usages: []"] <> rest) @?= InterfaceUsage Nothing Set.empty

forgedEntries :: Assertion
forgedEntries = do
    source <- sourceDigest "999f90fc8230b263"
    shown <- traverse (shownInterface "forged") compilers
    [length (filter ((== witnessEntry) . Text.strip) lines') | lines' <- shown] @?= [2 | _ <- compilers]
    map readInterfaceUsage shown @?= [InterfaceUsage (Just source) Set.empty | _ <- compilers]

fileBoundaries :: Assertion
fileBoundaries = do
    source <- sourceDigest "05e26617245b8b14"
    shown <- traverse (fmap Text.unlines . shownInterface "registered") compilers
    let spaced = fileEntry "other file" "other\n"
        split = fileEntry ("other\n" <> witnessEntry <> "\nfile") "other\n"
        edited field = map (readInterfaceUsage . Text.lines . Text.replace witnessEntry field) shown
        rejected = [InterfaceUsage (Just source) Set.empty | _ <- compilers]
    edited spaced @?= [InterfaceUsage (Just source) (Set.singleton spaced) | _ <- compilers]
    edited split @?= rejected
    edited (Text.dropEnd 16 spaced) @?= rejected
    edited (Text.dropEnd 1 spaced <> "x") @?= rejected

-- | Edits of the interface that GHC 9.12.4 printed for @Registered@, where the witness file's entry follows the import of @Helper@ and its two continuation lines.
olderSection :: Assertion
olderSection = do
    source <- sourceDigest "05e26617245b8b14"
    shown <- shownInterface "registered" "9.12.4"
    let other = fileEntry "other" "other\n"
        around :: [Text] -> [Text] -> [Text]
        around before after = concatMap (\line -> if line == witnessEntry then before <> [line] <> after else [line]) shown
    first <- afterDependencies [other] shown
    map
        readInterfaceUsage
        [ first
        , around [] [other]
        , around [] [Text.dropEnd 1 other]
        , around [] ["Warnings:", other]
        , around ["fixities infixl 9 helper"] []
        , map (\line -> if line == witnessEntry then "  " <> line else line) shown
        ]
        @?= [ InterfaceUsage (Just source) (Set.fromList [witnessEntry, other])
            , InterfaceUsage (Just source) (Set.fromList [witnessEntry, other])
            , InterfaceUsage (Just source) Set.empty
            , InterfaceUsage (Just source) (Set.singleton witnessEntry)
            , InterfaceUsage (Just source) Set.empty
            , InterfaceUsage (Just source) Set.empty
            ]

-- | The interface that GHC 9.14.2 printed for @Registered@, with another file's entry from the start of a line right after the dependencies.
newerSection :: Assertion
newerSection = do
    source <- sourceDigest "05e26617245b8b14"
    edited <- afterDependencies [fileEntry "other" "other\n"] =<< shownInterface "registered" "9.14.2"
    readInterfaceUsage edited @?= InterfaceUsage (Just source) (Set.singleton witnessEntry)
