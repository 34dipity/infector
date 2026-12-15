{- | The decoder of interface usage over the responses of GHC 9.10.3, 9.12.4, and 9.14.2, below @fixtures/interface-usage@.
For @Registered@, a plugin registered @witness.txt@ and a second path with quotes and a line feed.
Each also answered it for the module @Forged@, whose rule names resemble that file's entry but record no file dependency.
The section on interface usage in @docs/architecture.md@ says how to regenerate the fixtures.
-}
module InterfaceUsageContract (interfaceUsageTests) where

import Control.Exception (IOException, try)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Bytes
import Data.Char (toUpper)
import Data.Set qualified as Set
import Data.Text qualified as Text
import GHC.Fingerprint (Fingerprint)
import Infector.Core.InterfaceUsage (InterfaceUsage (InterfaceUsage), readInterfaceUsage)
import Infector.Protocol.Digest (Digest, digestOf, fingerprintOf, parseDigest)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

interfaceUsageTests :: TestTree
interfaceUsageTests =
    testGroup
        "interface usage"
        [ testCase "reads both file dependencies and the same source digest across GHC versions" sameUsage
        , testCase "reads no file dependency from an interface whose rule names resemble one" forgedEntries
        , testCase "keeps every character of a path, so a complete entry inside a multiline path neither counts nor hides a real one" exactPaths
        , testCase "reads a response without a source fingerprint or file dependencies" absentFields
        , testCase "rejects the whole response for one malformed fingerprint" malformedFingerprints
        , testCase "rejects an empty, truncated, repeated, or surrounded response" malformedResponses
        ]

compilers :: [String]
compilers = ["9.10.3", "9.12.4", "9.14.2"]

-- | The response of this compiler for this module's interface.
recordedResponse :: String -> String -> IO String
recordedResponse name compiler = do
    let path = "fixtures/interface-usage/" <> name <> "-ghc-" <> compiler <> ".txt"
    result <- try @IOException (ByteString.readFile path)
    either (\problem -> assertFailure ("cannot read the fixture " <> path <> "; run this suite through cabal from the infector package: " <> show problem)) (pure . Bytes.unpack) result

-- | The dependency that a campaign expects for the witness file, which holds @witness@ and a line feed.
witness :: (FilePath, Fingerprint)
witness = ("/tmp/infector-interface-usage/witness.txt", fingerprintOf (Bytes.pack "witness\n"))

-- | A response in the compiler's shape, where each fingerprint is any text.
responseOf :: Maybe String -> [(FilePath, String)] -> String
responseOf source files = show (source, files) <> "\n"

sourceDigest :: String -> IO Digest
sourceDigest = either (assertFailure . show) pure . parseDigest . Text.pack

sameUsage :: Assertion
sameUsage = do
    source <- sourceDigest "05e26617245b8b14"
    helper <- ByteString.readFile "fixtures/interface-usage/Helper.hs"
    let related = ("/tmp/infector-interface-usage/a \"quoted\"\npath.txt", fingerprintOf helper)
    responses <- traverse (recordedResponse "registered") compilers
    map readInterfaceUsage responses @?= [Just (InterfaceUsage (Just source) (Set.fromList [witness, related])) | _ <- compilers]

forgedEntries :: Assertion
forgedEntries = do
    source <- sourceDigest "999f90fc8230b263"
    responses <- traverse (recordedResponse "forged") compilers
    map readInterfaceUsage responses @?= [Just (InterfaceUsage (Just source) Set.empty) | _ <- compilers]

exactPaths :: Assertion
exactPaths = do
    let (path, fingerprint) = witness
        other = fingerprintOf (Bytes.pack "other\n")
        usageOf :: [(FilePath, Fingerprint)] -> Maybe InterfaceUsage
        usageOf files = readInterfaceUsage (responseOf Nothing [(file, show hash) | (file, hash) <- files])
        expected = Just . InterfaceUsage Nothing . Set.fromList
        displayed = ("/tmp/other\naddDependentFile \"" <> path <> "\" " <> show fingerprint <> "\nfile", other)
        encoded = ("/tmp/other\n" <> responseOf Nothing [(path, show fingerprint)], other)
        unusual = [("/tmp/other file", other), ("/tmp/\"quoted\" \\ file", other), ("/tmp/\955\56575\&1", other)]
    usageOf [displayed, encoded] @?= expected [displayed, encoded]
    usageOf [displayed, witness, encoded] @?= expected [displayed, witness, encoded]
    usageOf unusual @?= expected unusual

absentFields :: Assertion
absentFields = do
    let bytes = Bytes.pack "module Registered where\n"
    readInterfaceUsage (responseOf Nothing []) @?= Just (InterfaceUsage Nothing Set.empty)
    readInterfaceUsage (responseOf (Just (show (fingerprintOf bytes))) []) @?= Just (InterfaceUsage (Just (digestOf bytes)) Set.empty)

malformedFingerprints :: Assertion
malformedFingerprints = do
    let (path, fingerprint) = witness
        valid = show fingerprint
        malformed = ["", drop 1 valid, valid <> "0", map toUpper valid, drop 1 valid <> "g", "0x" <> drop 2 valid, ' ' : drop 1 valid]
    [readInterfaceUsage (responseOf (Just valid) [(path, valid), ("/tmp/other", hash)]) | hash <- malformed] @?= [Nothing | _ <- malformed]
    [readInterfaceUsage (responseOf (Just hash) [(path, valid)]) | hash <- malformed] @?= [Nothing | _ <- malformed]

malformedResponses :: Assertion
malformedResponses = do
    let (path, fingerprint) = witness
        valid = responseOf Nothing [(path, show fingerprint)]
        malformed = ["", "\n", take (length valid - 2) valid, valid <> valid, "Loaded package environment\n" <> valid, valid <> "Leaving GHCi.\n"]
    map readInterfaceUsage malformed @?= [Nothing | _ <- malformed]
