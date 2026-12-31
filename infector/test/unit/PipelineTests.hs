{-# LANGUAGE OverloadedStrings #-}

-- | The decisions that the adapter of @infector run@ would otherwise make on its own.
module PipelineTests (pipelineTests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Hedgehog (Gen, assert, cover, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import InertTextTests (steers)
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Core.CabalInvocation (CabalTestRequest (CabalTestRequest, requestBuildDirectory, requestExtraArguments, requestPluginPackageDb, requestPluginUnitId, requestSessionFile, requestTestWrapper))
import Infector.Core.CampaignFailure (CampaignFailure (BuildFailedWithStatus, MissingManifests, ModuleInternalError, MutantWithoutStatus, PathNotAbsolute, PathNotUnicode, PluginProvisionFailed, UnexpectedCaptureEntry, UnreadableFile, UnservedToolchain, UnusableRandomBytes))
import Infector.Core.CampaignProgram (GitCommit (GitCommit), ProjectCompiler (ProjectCompiler), Step (RandomBytes), abortLine)
import Infector.Core.CaptureProtocol (renderSalt, saltFromBytes)
import Infector.Core.CaptureWrapper (unnamedFailureMarker)
import Infector.Core.CommandLine (JournalUse (DiscardJournal, ReuseJournal), PluginLocation (PluginLocation), ReportRequest (JsonReport), UsageError (UnknownCommand), parseMinimumScore, usageText)
import Infector.Core.ExitStatus (ExitStatus (BuildFailed, GatePassed, InconclusiveResults, InfrastructureError, Interrupted, UndetectedMutants, UsageError), exitStatusCode)
import Infector.Core.Interruption (InterruptingSignal (Hangup, Interrupt, Quit, Terminate), Waited (Answered, InterruptedBy))
import Infector.Core.Pipeline (CaptureEntries (CaptureEntries), CompilerSettings (CompilerSettings), InterruptionPoint (BeforeMutantRuns, DuringMutantRuns), MalformedHunkHeader (MalformedHunkHeader), OperatingSystem (OperatingSystem), PluginLibraryFailure (NoSharedLibrary, UnreadableRegistration, UnreportedSettings), RunOutcome (CampaignCompleted, CampaignInterrupted, CampaignStopped, UsageFailed), bundledPluginAbi, bundledPluginUnit, cabalRequest, campaignCompletedWith, candidateLibraries, captureEntries, changedRanges, compilerSettings, currentHashes, interpretedExit, markerLine, namedCommit, outcomeAfterProjectLock, outcomeExit, projectLockWaitLine, protocolPath, relayedError, relayedErrorLimit, renderPluginLibraryFailure, reportTargets, reportedCompiler, reportedFiles, saltOfAnswer, standardErrorBytes, unexpectedFailureExit, untrackedRanges)
import Infector.Core.ProcessEnding (ProcessEnding (ExitedWith, KilledBy), endingOfCode)
import Infector.Core.Result (MutantStatus (Ignored, Killed, NotReached, Pending, Survived, Timeout), summarize)
import Infector.Core.Toolchain (Toolchain (Toolchain))
import Infector.Protocol.Digest (digestOf)
import Infector.Protocol.Manifest (MutantRecord (MutantRecord), mutantRecordId)
import Infector.Protocol.MutantIdentity (MutantId, SourcePath, parseOperatorId, parseSourcePath, sourceSpan)
import Infector.Protocol.Path (parseAbsolutePath)
import Infector.Protocol.Session (session, sessionDigest, sessionFileName)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

pipelineTests :: TestTree
pipelineTests =
    testGroup
        "pipeline"
        [ testGroup
            "process endings"
            [ testCase "reads 0 and a positive code as the status and a negative code as the signal of its absolute value" $
                map endingOfCode [0, 1, 3, 255, -9, -15] @?= [ExitedWith 0, ExitedWith 1, ExitedWith 3, ExitedWith 255, KilledBy 9, KilledBy 15]
            , testProperty "reads every code as the status or the signal" $ property $ do
                code <- forAll (Gen.int (Range.linearFrom 0 (-64) 255))
                endingOfCode code === (if code < 0 then KilledBy (negate code) else ExitedWith code)
            ]
        , testGroup
            "hunk headers"
            [ testCase "takes a missing count as one line and a count of zero as no line, and refuses a malformed header" $
                map changedRanges ["@@ -1 +1 @@\n-a\n+b\n", "@@ -4,2 +3,0 @@\n-a\n-b\n", "@@ -1 +1,2,3 @@\n+a\n+b\n", ""]
                    @?= [Right [(1, 1)], Right [], Left (MalformedHunkHeader "@@ -1 +1,2,3 @@"), Right []]
            , testCase "refuses each header with a first line or a count that holds a sign, parentheses, a foreign digit, or a number beyond an Int, and each with a missing part" $ do
                let unreadable :: [String]
                    unreadable = ["-2", "+2", "(2)", "\1634", "", "9223372036854775808"]
                    malformed :: [String]
                    malformed =
                        concat [["@@ -1 +" <> number <> " @@", "@@ -1 +1," <> number <> " @@", "@@ -" <> number <> " +1 @@", "@@ -1," <> number <> " +1 @@"] | number <- unreadable]
                            <> ["@@ -1 +9223372036854775807,2 @@", "@@ 1 +1 @@", "@@ -1 1 @@", "@@ +1 @@", "@@ -1 +1", "@@ -1 +1 @@text", "@@ "]
                [changedRanges ("@@ -1 +1 @@\n" <> header <> "\n") | header <- malformed] @?= [Left (MalformedHunkHeader header) | header <- malformed]
            , testCase "takes a line and a count up to the largest Int" $
                map changedRanges ["@@ -1 +9223372036854775807 @@", "@@ -1 +1,9223372036854775807 @@"] @?= [Right [(maxBound, maxBound)], Right [(1, maxBound)]]
            , testProperty "gives the ranges of the headers that the property wrote between lines of content" $ property $ do
                hunks <- forAll (Gen.list (Range.linear 0 8) ((,,) <$> writtenRange <*> writtenRange <*> Gen.list (Range.linear 0 4) contentLine))
                heading <- forAll (Gen.element ["", " module Layout where", " @@ -3 +3 @@"])
                let counts = [count | (_, (_, count), _) <- hunks]
                    header before after = "@@ -" <> rangeText before <> " +" <> rangeText after <> " @@" <> heading
                cover 10 "a header has no count" (Nothing `elem` counts)
                cover 10 "a header has a count of zero" (Just 0 `elem` counts)
                cover 10 "a line of content reads as a header after its prefix" (or [drop 1 line == "@@ -9 +9 @@" | (_, _, content) <- hunks, line <- content])
                changedRanges (unlines ("--- a/src/Layout.hs" : "+++ b/src/Layout.hs" : concat [header before after : content | (before, after, content) <- hunks]))
                    === Right [(start, start + fromMaybe 1 count - 1) | (_, (start, count), _) <- hunks, count /= Just 0]
            ]
        , testCase "takes every line of a file that git ls-files names as untracked, and leaves a file with an empty answer to its patch" $
            map untrackedRanges ["src/Layout.hs\0", ""] @?= [Just [(1, maxBound)], Nothing]
        , testCase "names the commit on the one line that git rev-parse prints, and no commit for none or two lines" $
            [(\(GitCommit commit) -> commit) <$> namedCommit output | output <- ["0123456789abcdef0123456789abcdef01234567\n", "", "0123456789abcdef\nfedcba9876543210\n"]]
                @?= [Just "0123456789abcdef0123456789abcdef01234567", Nothing, Nothing]
        , testGroup
            "protocol paths"
            [ testCase "takes an absolute path in Unicode, refuses a path that isn't Unicode before one that isn't absolute, and converts nothing lossily" $ do
                layout <- orFail (parseAbsolutePath "/work/layout")
                lineFeed <- orFail (parseAbsolutePath "/work/a\nb")
                map protocolPath ["/work/layout", "work/layout", "/work/a\xDCFF\&b", "work/a\xDC80", "/work/a\nb"]
                    @?= [Right layout, Left (PathNotAbsolute "work/layout"), Left (PathNotUnicode "/work/a\xDCFF\&b"), Left (PathNotUnicode "work/a\xDC80"), Right lineFeed]
            ]
        , testGroup
            "random bytes"
            [ testCase "makes the salt of 16 bytes and refuses any other count with that count" $ do
                let sixteen = ByteString.pack [1 .. 16]
                salt <- orFail (saltFromBytes sixteen)
                [fmap renderSalt (saltOfAnswer bytes) | bytes <- [sixteen, ByteString.pack [1 .. 8], ByteString.pack [1 .. 17], ""]]
                    @?= [Right (renderSalt salt), Left (UnusableRandomBytes 8), Left (UnusableRandomBytes 17), Left (UnusableRandomBytes 0)]
            ]
        , testGroup
            "bundled plugin"
            [ testCase "takes the binary interface tag of each served toolchain, and refuses another toolchain before a missing tag" $ do
                let served = Toolchain "ghc-9.14.2" "3.18.2.0"
                    olderCabal = Toolchain "ghc-9.12.4" "3.14.2.0"
                    olderGhc = Toolchain "ghc-9.8.4" "3.18.2.0"
                    prerelease = Toolchain "ghc-9.14.0.20250819" "3.18.2.0"
                    firstCabal = Toolchain "ghc-9.14.2" "3.16.0.0"
                map
                    bundledPluginAbi
                    [ ProjectCompiler "/toolchain/ghc" (Toolchain "ghc-9.14.1" "3.16.1.0") (Just "ghc-9.14.1-aaaa")
                    , ProjectCompiler "/toolchain/ghc" served (Just "ghc-9.14.2-bbbb")
                    , ProjectCompiler "/toolchain/ghc" firstCabal Nothing
                    , ProjectCompiler "/toolchain/ghc" (Toolchain "ghc-9.12.4" "3.18.1.0") (Just "ghc-9.12.4-cccc")
                    , ProjectCompiler "/toolchain/ghc" (Toolchain "ghc-9.12.1" "3.16.1.0") (Just "ghc-9.12.1-dddd")
                    , ProjectCompiler "/toolchain/ghc" (Toolchain "ghc-9.10.1" "3.16.1.0") (Just "ghc-9.10.1-gggg")
                    , ProjectCompiler "/toolchain/ghc" olderCabal Nothing
                    , ProjectCompiler "/toolchain/ghc" olderGhc (Just "ghc-9.8.4-eeee")
                    , ProjectCompiler "/toolchain/ghc" prerelease (Just "ghc-9.14.0.20250819-ffff")
                    , ProjectCompiler "/toolchain/ghc" served Nothing
                    ]
                    @?= [ Right "ghc-9.14.1-aaaa"
                        , Right "ghc-9.14.2-bbbb"
                        , Left (UnservedToolchain firstCabal)
                        , Right "ghc-9.12.4-cccc"
                        , Right "ghc-9.12.1-dddd"
                        , Right "ghc-9.10.1-gggg"
                        , Left (UnservedToolchain olderCabal)
                        , Left (UnservedToolchain olderGhc)
                        , Left (UnservedToolchain prerelease)
                        , Left (PluginProvisionFailed "cabal path reported no binary interface tag for ghc-9.14.2")
                        ]
            ]
        , testGroup
            "answer of cabal path"
            [ testCase "reads the compiler, its toolchain, and the tag of its binary interface" $
                fmap parts (reportedCompiler "{\"cabal-version\":\"3.18.2.0\",\"compiler\":{\"id\":\"ghc-9.14.2\",\"path\":\"/toolchain/ghc\",\"abi-tag\":\"ghc-9.14.2-aaaa\"}}\n")
                    @?= Right ("/toolchain/ghc", Toolchain "ghc-9.14.2" "3.18.2.0", Just "ghc-9.14.2-aaaa")
            , testCase "reads a missing tag and a tag of null as no tag" $
                [fmap parts (reportedCompiler ("{\"cabal-version\":\"3.16.0.0\",\"compiler\":{\"id\":\"ghc-9.14.2\",\"path\":\"/toolchain/ghc\"" <> tag <> "}}")) | tag <- ["", ",\"abi-tag\":null"]]
                    @?= replicate 2 (Right ("/toolchain/ghc", Toolchain "ghc-9.14.2" "3.16.0.0", Nothing))
            , testCase "refuses an answer without a compiler, without a path, with a tag that is no string, and in no JSON" $
                [ either (const Nothing) (Just . parts) (reportedCompiler answer)
                | answer <- ["{\"cabal-version\":\"3.18.2.0\"}", "{\"cabal-version\":\"3.18.2.0\",\"compiler\":{\"id\":\"ghc-9.14.2\"}}", "{\"cabal-version\":\"3.18.2.0\",\"compiler\":{\"id\":\"ghc-9.14.2\",\"path\":\"/toolchain/ghc\",\"abi-tag\":1}}", "compiler: ghc\n"]
                ]
                    @?= replicate 4 Nothing
            ]
        , testGroup
            "plan of the plugin's build"
            [ testCase "selects the one local plugin library beside a global one, the plugin's sublibrary and test suite, and another package" $
                bundledPluginUnit (planWith [("infector-plugin-0-protocol", "infector-plugin", "local", "lib:protocol"), pluginLibrary, ("infector-plugin-0-global", "infector-plugin", "global", "lib"), ("infector-plugin-0-test", "infector-plugin", "local", "test:infector-plugin-test"), ("layout-0-inplace", "layout", "local", "lib")])
                    @?= Right ("ghc-9.14.2", UnitId "infector-plugin-0-inplace")
            , testCase "refuses a plan without a plugin library, one with two, and a text that is no plan" $
                map bundledPluginUnit [planWith [], planWith [pluginLibrary, ("infector-plugin-1-inplace", "infector-plugin", "local", "lib")], "plan"]
                    @?= replicate 3 (Left "the offline build plan did not identify one plugin library")
            ]
        , testGroup
            "plugin library"
            [ testCase "reads the first library directory and the first version from the settings of ghc --info" $
                compilerSettings " [(\"Project name\",\"The Glorious Glasgow Haskell Compilation System\")\n ,(\"Project version\",\"9.14.2\")\n ,(\"LibDir\",\"/toolchain/lib\")\n ,(\"Project version\",\"9.12.4\")\n ,(\"LibDir\",\"/other/lib\")\n ]\n"
                    @?= Right (CompilerSettings "/toolchain/lib" "9.14.2")
            , testCase "refuses settings without a library directory, without a version, with a malformed version, and in another syntax" $
                map compilerSettings ["[(\"Project version\",\"9.14.2\")]", "[(\"LibDir\",\"/toolchain/lib\")]", "[(\"Project version\",\"9.14.x\"),(\"LibDir\",\"/toolchain/lib\")]", "LibDir: /toolchain/lib\n", ""]
                    @?= replicate 5 (Left UnreportedSettings)
            , testCase "gives each failure on the way to the shared library its own detail" $
                map renderPluginLibraryFailure [UnreportedSettings, UnreadableRegistration (UnitId "infector-plugin-0-inplace"), NoSharedLibrary (UnitId "infector-plugin-0-inplace")]
                    @?= [ "the selected GHC did not report its library directory and version"
                        , "cannot read the registration for unit infector-plugin-0-inplace"
                        , "no shared library for registered unit infector-plugin-0-inplace"
                        ]
            , testCase "names the shared libraries of the registered unit for darwin, for linux, and for a third system" $
                [candidatesOn system "infector-plugin-0-inplace" "\"/work/plugin db\" /opt/lib" | system <- ["darwin", "linux", "freebsd"]]
                    @?= [ Right [directory <> "/lib" <> library <> "-ghc9.14.2" <> extension | directory <- ["/work/plugin db", "/opt/lib"], library <- ["HSinfector-plugin", "HSextra"]]
                        | extension <- [".dylib", ".so", ".so"]
                        ]
            , testCase "adds no second slash to a directory of the registration, and names no library without a directory" $
                map (candidatesOn "linux" "infector-plugin-0-inplace") ["/work/db/", ""] @?= [Right ["/work/db/libHSinfector-plugin-ghc9.14.2.so", "/work/db/libHSextra-ghc9.14.2.so"], Right []]
            , testCase "refuses the registration of another unit, an empty directory, and a text that is no registration" $
                [candidatesOn "linux" "infector-plugin-1-inplace" "/work/db", candidatesOn "linux" "infector-plugin-0-inplace" "\"\"", candidateLibraries (OperatingSystem "linux") (CompilerSettings "/toolchain/lib" "9.14.2") (UnitId "infector-plugin-0-inplace") "ghc-pkg: no unit\n"]
                    @?= replicate 3 (Left (UnreadableRegistration (UnitId "infector-plugin-0-inplace")))
            ]
        , testGroup
            "failure markers"
            [ testCase "takes a marker's first line, decodes bad bytes as replacement characters, and makes the line inert" $
                map markerLine ["missing-salt\n", "value-not-unicode PATH\n", "\xff\xfe-x\nsecond line\n", "a\ESC[31m\r\nb", "", "\n"]
                    @?= ["missing-salt", "value-not-unicode PATH", "\xFFFD\xFFFD-x", "a<U+001B>[31m<U+000D>", "", ""]
            , testProperty "never gives a line feed or a character that can steer a terminal, and keeps a plain first line" $ property $ do
                bytes <- forAll (Gen.bytes (Range.linear 0 40))
                let line :: Text
                    line = markerLine bytes
                assert (Text.all (\character -> character /= '\n' && not (steers character)) line)
                plain <- forAll (Gen.text (Range.linear 0 20) Gen.alphaNum)
                markerLine (encodeUtf8 (plain <> "\nrest")) === plain
            ]
        , testGroup
            "capture directory"
            [ testCase "sorts the capture files and the failure markers, the fixed marker included" $
                captureEntries ["fedcba9876543210.failure", unnamedFailureMarker, "fedcba9876543210.json", "0123456789abcdef.json"]
                    @?= Right (CaptureEntries ["0123456789abcdef.json", "fedcba9876543210.json"] ["fedcba9876543210.failure", unnamedFailureMarker])
            , testCase "gives no entry for an empty directory" $
                captureEntries [] @?= Right (CaptureEntries [] [])
            , testCase "refuses a wrapper's leftover temporary file" $
                captureEntries ["0123456789abcdef.json", ".0123456789abcdef.json4242.tmp"] @?= Left (UnexpectedCaptureEntry ".0123456789abcdef.json4242.tmp")
            , testCase "refuses names that only resemble a capture or a marker, naming the first in ascending order" $
                [captureEntries [name] | name <- strays] @?= [Left (UnexpectedCaptureEntry name) | name <- strays]
            , testCase "names the first unexpected name in ascending order" $
                captureEntries ["notes", "0123456789abcdef.json", "README"] @?= Left (UnexpectedCaptureEntry "README")
            ]
        , testCase "asks cabal for the workspace's build directory and session file, the options' plugin, and infector as the test wrapper" $
            cabalRequest (PluginLocation "/work/plugin-db" (UnitId "infector-plugin-0-inplace")) "/work/layout" (sessionDigest "session") "/work/bin/infector"
                @?= CabalTestRequest
                    { requestBuildDirectory = "/work/layout/dist-infector"
                    , requestPluginPackageDb = "/work/plugin-db"
                    , requestPluginUnitId = UnitId "infector-plugin-0-inplace"
                    , requestSessionFile = "/work/layout/dist-infector/infector/sessions/" <> sessionFileName (sessionDigest "session")
                    , requestTestWrapper = "/work/bin/infector"
                    , requestExtraArguments = ["--project-dir=."]
                    }
        , testCase "keys each mutable file's digest by its source path, without a file that has no digest and without a path that isn't mutable" $ do
            root <- orFail (parseAbsolutePath "/work/layout")
            layout <- orFail (parseAbsolutePath "/work/layout/src/Layout.hs")
            other <- orFail (parseAbsolutePath "/work/layout/src/Other.hs")
            foreignFile <- orFail (parseAbsolutePath "/work/layout/src/Foreign.hs")
            campaignSession <- either (assertFailure . show) pure (session root (Set.fromList [layout, other]))
            layoutSource <- either (assertFailure . show) pure (parseSourcePath "src/Layout.hs")
            [Map.toList (currentHashes campaignSession digests) | digests <- [Map.fromList [(layout, digestOf "layout"), (foreignFile, digestOf "foreign")], Map.empty]]
                @?= [[(layoutSource, digestOf "layout")], []]
        , testGroup
            "report targets"
            [ testCase "joins a relative target with the root and keeps an absolute one, in the order of the command line" $
                reportTargets "/work/layout" [JsonReport "b.json", JsonReport "/work/a.json", JsonReport "out/c.json"] @?= ["/work/layout/b.json", "/work/a.json", "/work/layout/out/c.json"]
            , testCase "gives one target for two that are the same path after the join with the root, at the first one's place" $
                reportTargets "/work/layout" [JsonReport "report.json", JsonReport "/work/other.json", JsonReport "/work/layout/report.json", JsonReport "report.json"]
                    @?= ["/work/layout/report.json", "/work/other.json"]
            , testCase "keeps two targets that are different paths of one file" $
                reportTargets "/work/layout" [JsonReport "./a.json", JsonReport "a.json", JsonReport "out/../a.json"] @?= ["/work/layout/./a.json", "/work/layout/a.json", "/work/layout/out/../a.json"]
            ]
        , testGroup
            "report's input"
            [ testCase "gives each file its mutants with their statuses in ascending order of their ids, a file without mutants included" $ do
                (layout, other, first, second) <- twoMutants
                let firstId = mutantRecordId layout first
                    secondId = mutantRecordId layout second
                    stranger = mutantRecordId other first
                fmap Map.toList (reportedFiles (campaign layout other first second) (Map.fromList [(secondId, Survived), (firstId, Killed), (stranger, Killed)]))
                    @?= Right [(layout, sortOn (mutantRecordId layout . fst) [(first, Killed), (second, Survived)]), (other, [])]
            , testCase "fails for a mutant without a status, naming the first in ascending order of the ids" $ do
                (layout, other, first, second) <- twoMutants
                let missing = min (mutantRecordId layout first) (mutantRecordId layout second)
                fmap Map.toList (reportedFiles (campaign layout other first second) Map.empty) @?= Left (MutantWithoutStatus missing)
            ]
        , testGroup
            "end of a run"
            [ testCase "writes a usage error's line and then the usage text, and exits with the usage status" $
                outcomeExit (UsageFailed (UnknownCommand "build")) @?= ("infector: unknown command: build" : Text.lines usageText, UsageError)
            , testCase "writes a usage error whose argument holds a line feed as one line" $
                outcomeExit (UsageFailed (UnknownCommand "build\nrun")) @?= ("infector: unknown command: build<U+000A>run" : Text.lines usageText, UsageError)
            , testCase "writes each line of a campaign failure and exits with the failure's status" $ do
                layout <- either (assertFailure . show) pure (parseSourcePath "src/Layout.hs")
                [outcomeExit (CampaignStopped failure) | failure <- [BuildFailedWithStatus 1, MissingManifests ((layout, ["/work/build/a.infector.json"]) :| []) []]]
                    @?= [ (["infector: the build failed with status 1"], BuildFailed)
                        , (["infector: no current manifest exists for src/Layout.hs", "infector: the manifest /work/build/a.infector.json is stale for src/Layout.hs"], InfrastructureError)
                        ]
            , testCase "writes each continuation line of a plugin's detail after two spaces, and a path with a line feed on one line" $ do
                layout <- either (assertFailure . show) pure (parseSourcePath "src/Layout.hs")
                [fst (outcomeExit (CampaignStopped failure)) | failure <- [ModuleInternalError layout "first\ninfector: forged", UnreadableFile "/work/a\ninfector: forged"]]
                    @?= [ ["infector: the plugin failed on src/Layout.hs: first", "  infector: forged"]
                        , ["infector: can't read /work/a<U+000A>infector: forged"]
                        ]
            , testCase "writes the report lines for a completed campaign and exits with the status of its counts" $
                [outcomeExit (CampaignCompleted (summarize statuses) ["result"]) | statuses <- [[], [Killed, Survived], [Killed, Timeout]]]
                    @?= [(["result"], GatePassed), (["result"], UndetectedMutants), (["result"], InconclusiveResults)]
            , testCase "adds one line with the exact score and the minimum as entered, and exits by the score" $ do
                let completed :: String -> [MutantStatus] -> IO ([Text], ExitStatus)
                    completed value statuses = case parseMinimumScore value of
                        Just threshold -> pure (outcomeExit (campaignCompletedWith (Just threshold) (summarize statuses) ["result"]))
                        Nothing -> assertFailure ("expected a minimum for " <> value)
                    scored = replicate 21 Killed <> replicate 6 Survived <> replicate 5 NotReached
                completed "65.625" scored >>= (@?= (["result", "infector: score 21/32 meets the minimum of 65.625%"], GatePassed))
                completed "065.62500000000001" scored >>= (@?= (["result", "infector: score 21/32 falls below the minimum of 065.62500000000001%"], UndetectedMutants))
                completed "0" [Survived, Timeout] >>= (@?= (["result", "infector: score 0/1 meets the minimum of 0%"], InconclusiveResults))
                completed "100" [Killed, Timeout, Survived] >>= (@?= (["result", "infector: score 1/2 falls below the minimum of 100%"], UndetectedMutants))
                completed "50" [Ignored, Timeout] >>= (@?= (["result", "infector: score 0/0 has no data for the minimum of 50%"], InconclusiveResults))
                completed "50" [] >>= (@?= (["result", "infector: score 0/0 has no data for the minimum of 50%"], GatePassed))
            , testCase "matches a completion with a minimum as a completed campaign and gives the default without one" $ do
                case campaignCompletedWith (parseMinimumScore "50") (summarize [Killed]) ["result"] of
                    CampaignCompleted summary lines' -> (summary, lines') @?= (summarize [Killed], ["result"])
                    other -> assertFailure (show other)
                campaignCompletedWith Nothing (summarize [Survived]) ["result"] @?= CampaignCompleted (summarize [Survived]) ["result"]
                outcomeExit (campaignCompletedWith Nothing (summarize [Survived]) ["result"]) @?= (["result"], UndetectedMutants)
            , testCase "writes one line for an interruption before the first mutant ran, and ends by the signal" $
                [outcomeExit (CampaignInterrupted signal BeforeMutantRuns) | signal <- [minBound .. maxBound]]
                    @?= [ (["infector: interrupted by SIGHUP before the first mutant ran"], Interrupted Hangup)
                        , (["infector: interrupted by SIGINT before the first mutant ran"], Interrupted Interrupt)
                        , (["infector: interrupted by SIGQUIT before the first mutant ran"], Interrupted Quit)
                        , (["infector: interrupted by SIGTERM before the first mutant ran"], Interrupted Terminate)
                        ]
            , testCase "writes the counts and the mutants left for an interruption among the mutant runs, a count of one in the singular, the command without --fresh, and ends by the signal" $
                [ outcomeExit (CampaignInterrupted signal (DuringMutantRuns journal (summarize statuses) measured))
                | (signal, journal, statuses, measured) <- [(Interrupt, ReuseJournal, replicate 20 Killed <> [Survived] <> replicate 44 NotReached <> replicate 24 Pending, 45), (Terminate, ReuseJournal, [Pending], 1), (Quit, DiscardJournal, [Killed, Pending], 2)]
                ]
                    @?= [ (["infector: 20 killed, 1 survived, 44 not-reached, 24 pending", "infector: interrupted by SIGINT with 24 of the 45 mutants to measure left, and the same command continues from the journal"], Interrupted Interrupt)
                        , (["infector: 1 pending", "infector: interrupted by SIGTERM with 1 of the 1 mutant to measure left, and the same command continues from the journal"], Interrupted Terminate)
                        , (["infector: 1 killed, 1 pending", "infector: interrupted by SIGQUIT with 1 of the 2 mutants to measure left, and the same command without --fresh continues from the journal"], Interrupted Quit)
                        ]
            , testCase "takes a program's own outcome after the project's lock, and an interruption of the lock's wait as one before the first mutant ran" $
                [outcomeAfterProjectLock (Answered (UsageFailed (UnknownCommand "build"))), outcomeAfterProjectLock (InterruptedBy Hangup)]
                    @?= [UsageFailed (UnknownCommand "build"), CampaignInterrupted Hangup BeforeMutantRuns]
            , testCase "names the wait for the project's lock in one line" $
                projectLockWaitLine @?= "infector: waiting for another campaign in this project to end"
            , testCase "ends a request that the interpreter couldn't answer with its one line and the status 5" $ do
                interpretedExit (Left (abortLine (RandomBytes 16 id))) @?= (["infector: can't get random bytes"], InfrastructureError)
                exitStatusCode InfrastructureError @?= 5
            , testCase "ends a program's outcome as outcomeExit ends it" $ do
                layout <- either (assertFailure . show) pure (parseSourcePath "src/Layout.hs")
                let outcomes = [UsageFailed (UnknownCommand "build"), CampaignStopped (ModuleInternalError layout "first\nsecond"), CampaignCompleted (summarize [Killed, Survived]) []]
                map (interpretedExit . Right) outcomes @?= map outcomeExit outcomes
                interpretedExit (Right (CampaignStopped (ModuleInternalError layout "first\nsecond"))) @?= (["infector: the plugin failed on src/Layout.hs: first", "  second"], InfrastructureError)
            , testCase "writes each line with one line feed in UTF-8, an empty line and a non-ASCII line included" $
                [standardErrorBytes lines' | lines' <- [[], ["infector: a", "", "infector: Élan データ"]]]
                    @?= ["", "infector: a\n\ninfector: \xC3\x89lan \xE3\x83\x87\xE3\x83\xBC\xE3\x82\xBF\n"]
            , testCase "relays a helper's short standard error as it is, with a last line feed where one is missing, and nothing for none" $
                map relayedError ["", "fatal: bad revision\n", "error: first\nerror: last"] @?= ["", "fatal: bad revision\n", "error: first\nerror: last\n"]
            , testCase "cuts a helper's long standard error to its last bytes, from the start of a line where the cut leaves one" $ do
                let line = ByteString.replicate 99 120 <> "\n"
                    lastLine = ByteString.replicate (relayedErrorLimit - 1) 120 <> "\n"
                relayedError (ByteString.concat (replicate 50 line)) @?= ByteString.concat (replicate 40 line)
                relayedError ("first\n" <> lastLine) @?= lastLine
                relayedError (ByteString.replicate 5000 120) @?= ByteString.replicate relayedErrorLimit 120 <> "\n"
            , testCase "keeps every line after the cut of a helper's standard error where that cut falls on a line start" $ do
                let line = ByteString.replicate 63 120 <> "\n"
                relayedError (ByteString.concat (replicate 100 line)) @?= ByteString.concat (replicate 64 line)
            , testCase "starts a helper's standard error at a whole character where one line alone is longer than the limit" $
                relayedError (ByteString.concat (replicate 1366 "\xE3\x81\x82")) @?= ByteString.concat (replicate 1365 "\xE3\x81\x82") <> "\n"
            , testCase "drops the three continuation bytes of a character of four bytes from the start of a helper's standard error" $
                relayedError (ByteString.concat (replicate 1025 "\xF0\x9F\x98\x80") <> "x") @?= ByteString.concat (replicate 1023 "\xF0\x9F\x98\x80") <> "x\n"
            , testProperty "relays the same end of a helper's standard error from its last bytes beyond the limit, an end of whole lines within the limit" $ property $ do
                written <- forAll (ByteString.pack <$> Gen.list (Range.linear 0 9000) (Gen.frequency [(1, pure 10), (60, pure 120)]))
                let end = relayedError written
                    terminated = if "\n" `ByteString.isSuffixOf` written then written else written <> "\n"
                relayedError (ByteString.takeEnd (relayedErrorLimit + 1) written) === end
                assert (ByteString.length end <= relayedErrorLimit + 1)
                assert (ByteString.null written == ByteString.null end)
                assert (ByteString.null end || end `ByteString.isSuffixOf` terminated)
            , testCase "writes a multi-line campaign failure as one line feed after each of its lines" $ do
                layout <- either (assertFailure . show) pure (parseSourcePath "src/Layout.hs")
                standardErrorBytes (fst (interpretedExit (Right (CampaignStopped (ModuleInternalError layout "first\nsecond\n")))))
                    @?= "infector: the plugin failed on src/Layout.hs: first\n  second\n"
            , testCase "ends a synchronous exception outside the answers with a fixed line, no text of the exception, and the status 5" $ do
                unexpectedFailureExit @?= (["infector: unexpected failure"], InfrastructureError)
                standardErrorBytes (fst unexpectedFailureExit) @?= "infector: unexpected failure\n"
            ]
        ]
  where
    orFail :: Maybe a -> IO a
    orFail = maybe (assertFailure "expected an absolute path") pure

    parts :: ProjectCompiler -> (FilePath, Toolchain, Maybe Text)
    parts (ProjectCompiler path toolchain tag) = (path, toolchain, tag)

    pluginLibrary :: (Text, Text, Text, Text)
    pluginLibrary = ("infector-plugin-0-inplace", "infector-plugin", "local", "lib")

    planWith :: [(Text, Text, Text, Text)] -> ByteString
    planWith units = encodeUtf8 ("{\"compiler-id\":\"ghc-9.14.2\",\"install-plan\":[" <> Text.intercalate "," (map unit units) <> "]}")
      where
        unit :: (Text, Text, Text, Text) -> Text
        unit (identifier, package, style, component) = "{\"type\":\"configured\",\"id\":\"" <> identifier <> "\",\"pkg-name\":\"" <> package <> "\",\"style\":\"" <> style <> "\",\"component-name\":\"" <> component <> "\"}"

    candidatesOn :: String -> String -> String -> Either PluginLibraryFailure [FilePath]
    candidatesOn system unit directories =
        candidateLibraries (OperatingSystem system) (CompilerSettings "/toolchain/lib" "9.14.2") (UnitId "infector-plugin-0-inplace") . unlines $
            ["name: infector-plugin", "version: 0", "id: " <> unit, "key: " <> unit, "dynamic-library-dirs: " <> directories, "hs-libraries: HSinfector-plugin HSextra"]

    writtenRange :: Gen (Int, Maybe Int)
    writtenRange = (,) <$> Gen.int (Range.linear 0 100000) <*> Gen.frequency [(1, pure Nothing), (1, pure (Just 0)), (2, Just <$> Gen.int (Range.linear 1 200))]

    rangeText :: (Int, Maybe Int) -> String
    rangeText (start, count) = show start <> maybe "" ((',' :) . show) count

    contentLine :: Gen String
    contentLine = (:) <$> Gen.element ['+', '-', ' ', '\\'] <*> Gen.choice [pure "@@ -9 +9 @@", Gen.string (Range.linear 0 12) (Gen.filter (/= '\n') Gen.unicode)]

    -- Two mutable files: one with two mutants, and one without any.
    twoMutants :: IO (SourcePath, SourcePath, MutantRecord, MutantRecord)
    twoMutants = do
        layout <- either (assertFailure . show) pure (parseSourcePath "src/Layout.hs")
        other <- either (assertFailure . show) pure (parseSourcePath "src/Other.hs")
        operator <- either (assertFailure . show) pure (parseOperatorId "arithmetic-operator")
        firstSpan <- either (assertFailure . show) pure (sourceSpan 3 5 3 6)
        secondSpan <- either (assertFailure . show) pure (sourceSpan 7 5 7 6)
        pure (layout, other, MutantRecord operator "plus-to-minus" firstSpan "+" "-" ("layout" :| []) 1 Nothing, MutantRecord operator "plus-to-minus" secondSpan "+" "-" ("layout" :| []) 1 Nothing)

    campaign :: SourcePath -> SourcePath -> MutantRecord -> MutantRecord -> Map SourcePath (Map MutantId MutantRecord)
    campaign layout other first second = Map.fromList [(layout, Map.fromList [(mutantRecordId layout record, record) | record <- [first, second]]), (other, Map.empty)]

    strays :: [FilePath]
    strays = ["0123456789ABCDEF.json", "0123456789abcde.json", "0123456789abcdef.JSON", "0123456789abcdef.failure.tmp", "missing-salt.failure", "0123456789abcdef"]
