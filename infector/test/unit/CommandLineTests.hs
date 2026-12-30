{-# LANGUAGE OverloadedStrings #-}

-- | The command line of @infector run@: its options, its usage errors, their one-line renderings, and the usage text.
module CommandLineTests (commandLineTests) where

import Data.Foldable (for_)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (annotateShow, assert, forAll, property, withTests, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import InertTextTests (steeringText, steers)
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Core.CommandLine (
    Command (CampaignCommand, GroupedRunCommand, RunCommand, ShowHelp),
    Grouping (GroupDuplicates, MeasureIndividually),
    JournalUse (DiscardJournal, ReuseJournal),
    PluginLocation (PluginLocation),
    ReportRequest (JsonReport, StrykerReport),
    RunOptions (RunOptions, optionMutant, optionMutatePackage, optionPlugin, optionReports, optionSince),
    RunSettings (RunSettings, runMinimumScore, runSuites),
    UsageError (
        EmptyValue,
        InvalidJobs,
        InvalidMinimumScore,
        InvalidMutantId,
        InvalidTimeoutFactor,
        InvalidTimeoutFloor,
        MissingOption,
        MissingValue,
        NoCommand,
        RepeatedOption,
        ReportWithoutPath,
        UnexpectedArgument,
        UnitIdNotUnicode,
        UnknownCommand,
        UnknownOption,
        UnknownReportFormat
    ),
    minimumScoreFraction,
    parseCommandLine,
    parseMinimumScore,
    renderMinimumScore,
    renderUsageError,
    replayCommand,
    usageText,
 )
import Infector.Core.InertText (LineFeeds (EscapeLineFeeds), inertText)
import Infector.Protocol.MutantIdentity (parseMutantId)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)
import UserGuide (assertGuideBlocks)

commandLineTests :: TestTree
commandLineTests =
    testGroup
        "command line"
        [ testCase "offers automatic proof checking through run" $ do
            mapM_ (\args -> parseCommandLine args @?= Left (UnknownCommand "prove")) [["prove"], ["help", "prove"]]
            assertBool "help lists the supported commands" (not ("infector prove" `Text.isInfixOf` usageText))
        , testCase "lists the version flag in the usage text" $
            filter (`Text.isInfixOf` usageText) versionUsage @?= versionUsage
        , testCase "quotes a plugin path that ends in a line feed for replay" $ do
            identifier <- either (const (assertFailure "expected a valid mutant id")) pure (parseMutantId "0123456789abcdef")
            let options = (runOptions []){optionPlugin = Just (PluginLocation "/work/db\xE9\xDC80\xDCFF\n" (UnitId "infector-plugin-0-inplace"))}
                command = replayCommand options identifier
            assertBool "replay reconstructs the plugin path in the shell" ("sh -c " `Text.isPrefixOf` command)
            assertBool "the command stays on one line" (not (Text.any (== '\n') command))
            assertBool "replay preserves UTF-8 and both byte escape limits before the final line feed" ("\\303\\251\\200\\377\\12." `Text.isInfixOf` command)
        , testCase "gives the user guide its fenced block of the usage text byte for byte" $
            assertGuideBlocks "## Look up an option" [usageText]
        , testGroup
            "run"
            [ parses
                "reads each option with its value as the next argument"
                ["run", "--plugin-package-db", "/work/db", "--plugin-unit-id", "infector-plugin-0-inplace", "--report", "json=/work/report.json"]
                (runOptions [JsonReport "/work/report.json"])
            , parses
                "reads each option with its value after ="
                ["run", "--plugin-package-db=/work/db", "--plugin-unit-id=infector-plugin-0-inplace", "--report=json=/work/report.json"]
                (runOptions [JsonReport "/work/report.json"])
            , parses
                "takes the next argument as the value whatever it looks like"
                ["run", "--plugin-package-db", "--plugin-unit-id", "--plugin-unit-id", "--report"]
                RunOptions{optionPlugin = Just (PluginLocation "--plugin-unit-id" (UnitId "--report")), optionMutant = Nothing, optionMutatePackage = Nothing, optionSince = Nothing, optionReports = []}
            , parses
                "keeps help flags used as option values"
                ["run", "--plugin-package-db", "--help", "--plugin-unit-id=-h"]
                RunOptions{optionPlugin = Just (PluginLocation "--help" (UnitId "-h")), optionMutant = Nothing, optionMutatePackage = Nothing, optionSince = Nothing, optionReports = []}
            , testCase "groups only when the flag is a separate option" $ do
                parseCommandLine (complete <> ["--group-duplicates"]) @?= Right (GroupedRunCommand ReuseJournal (runOptions []))
                parseCommandLine (complete <> ["--group-duplicates", "--group-duplicates"]) @?= Left (RepeatedOption "--group-duplicates")
                parseCommandLine (complete <> ["--mutate-package", "--group-duplicates"]) @?= Right (RunCommand ReuseJournal (runOptions []){optionMutatePackage = Just "--group-duplicates"})
                parseCommandLine ["run", "--group-duplicates", "--help"] @?= Right ShowHelp
            , testCase "jobs defaults to one and accepts a positive decimal count in either form" $ do
                let ordinary = parseCommandLine complete
                parseCommandLine (complete <> ["--jobs", "1"]) @?= ordinary
                parseCommandLine (complete <> ["--jobs=001"]) @?= ordinary
                for_ [2, maxBound] $ \count -> do
                    let expected = CampaignCommand (RunSettings MeasureIndividually ReuseJournal count) (runOptions [])
                    parseCommandLine (complete <> ["--jobs", show count]) @?= Right expected
                    parseCommandLine (complete <> ["--jobs=" <> show count]) @?= Right expected
                parseCommandLine (complete <> ["--fresh", "--jobs=3", "--group-duplicates"]) @?= Right (CampaignCommand (RunSettings GroupDuplicates DiscardJournal 3) (runOptions []))
            , testCase "jobs consumes its value and reports missing, empty, and repeated counts" $ do
                parseCommandLine ["run", "--jobs"] @?= Left (MissingValue "--jobs")
                parseCommandLine ["run", "--jobs="] @?= Left (EmptyValue "--jobs")
                parseCommandLine ["run", "--jobs=2", "--jobs", "1"] @?= Left (RepeatedOption "--jobs")
                parseCommandLine ["run", "--jobs", "0", "--help"] @?= Right ShowHelp
                parseCommandLine (complete <> ["--since", "--jobs"]) @?= Right (RunCommand ReuseJournal (runOptions []){optionSince = Just "--jobs"})
            , testCase "jobs rejects zero, signs, fractions, non-ASCII digits, and overflow before any build" $ do
                let overflow = show (toInteger (maxBound :: Int) + 1)
                for_ ["0", "000", "-1", "+1", "1.0", "1e3", "0x10", " 2", "2 ", "２", "2\n", "--help", overflow, replicate 4096 '9'] $ \value ->
                    parseCommandLine ["run", "--jobs", value] @?= Left (InvalidJobs value)
            , testCase "jobs names the default and the limit on suite runs in the help" $ do
                assertBool "missing jobs option" ("[--jobs N]" `Text.isInfixOf` usageText)
                assertBool "missing jobs limit" ("--jobs N                 run at most N suites at once (default 1)" `Text.isInfixOf` usageText)
            , testCase "both forms of --min-score preserve the spelling and exact percentage" $ do
                for_ ["0", "100", "65.625", "065.6250", "100.000", "0.0", "33.33333333333333333333"] $ \value -> do
                    threshold <- maybe (assertFailure ("expected a minimum for " <> value)) pure (parseMinimumScore value)
                    renderMinimumScore threshold @?= Text.pack value
                    let expected :: Either UsageError Command
                        expected = Right (CampaignCommand (RunSettings MeasureIndividually ReuseJournal 1){runMinimumScore = Just threshold} (runOptions []))
                    parseCommandLine (complete <> ["--min-score", value]) @?= expected
                    parseCommandLine (complete <> ["--min-score=" <> value]) @?= expected
                map (fmap minimumScoreFraction . parseMinimumScore) ["065.6250", "100", "0.5", "100.000"] @?= map Just [(656250, 10000), (100, 1), (5, 10), (100000, 1000)]
                fmap runMinimumScore (settingsOf (parseCommandLine complete)) @?= Just Nothing
            , testCase "--min-score rejects invalid decimal syntax and percentages outside the range" $
                for_ ["-0", "+50", "50%", " 50", "50 ", "5 0", "5e1", "1E2", "50.", ".5", "5..0", "5.0.0", "100.0000001", "101", "1000", "\x0665\x0660", "\xFF15\xFF10", "0x10", "NaN", "Infinity", "50,5", "--help", "50\n"] $ \value ->
                    parseCommandLine (complete <> ["--min-score", value]) @?= Left (InvalidMinimumScore value)
            , testCase "--min-score consumes one value and rejects missing, empty, or repeated percentages" $ do
                parseCommandLine ["run", "--min-score"] @?= Left (MissingValue "--min-score")
                parseCommandLine ["run", "--min-score="] @?= Left (EmptyValue "--min-score")
                parseCommandLine (complete <> ["--min-score=50", "--min-score", "50"]) @?= Left (RepeatedOption "--min-score")
                parseCommandLine ["run", "--min-score", "101", "--help"] @?= Right ShowHelp
                parseCommandLine (complete <> ["--since", "--min-score"]) @?= Right (RunCommand ReuseJournal (runOptions []){optionSince = Just "--min-score"})
            , testCase "help describes the range of --min-score" $ do
                assertBool "missing minimum option" ("[--jobs N] [--min-score PCT] [--fresh]" `Text.isInfixOf` usageText)
                assertBool "missing minimum description" ("\n  --min-score PCT          fail when the score falls below PCT percent (0 to 100)\n" `Text.isInfixOf` usageText)
            , testCase "each timeout option refuses a missing and an empty value" $ do
                let options :: [String]
                    options = ["--timeout-factor", "--timeout-floor"]
                [parseCommandLine ["run", option] | option <- options] @?= map (Left . MissingValue) options
                [parseCommandLine ["run", option <> "="] | option <- options] @?= map (Left . EmptyValue) options
            , testCase "help states the grammar and the default of --timeout-factor and of --timeout-floor" $ do
                let listed :: [Text]
                    listed =
                        [ "[--group-duplicates] [--timeout-factor X] [--timeout-floor SECONDS] [--jobs N]"
                        , "\n  --timeout-factor X       end a run after X times its suite's baseline (a decimal number of at least 1, default 3)\n"
                        , "\n  --timeout-floor SECONDS  end no run before SECONDS (a decimal number with at most 6 fractional digits, default 5)\n"
                        ]
                filter (`Text.isInfixOf` usageText) listed @?= listed
            , testCase "discards the journal only when the flag is a separate option, with or without grouping" $ do
                parseCommandLine (complete <> ["--fresh"]) @?= Right (RunCommand DiscardJournal (runOptions []))
                parseCommandLine ("run" : "--fresh" : "--group-duplicates" : drop 1 complete) @?= Right (GroupedRunCommand DiscardJournal (runOptions []))
                parseCommandLine (complete <> ["--fresh", "--fresh"]) @?= Left (RepeatedOption "--fresh")
                parseCommandLine (complete <> ["--mutate-package", "--fresh"]) @?= Right (RunCommand ReuseJournal (runOptions []){optionMutatePackage = Just "--fresh"})
                parseCommandLine (complete <> ["--fresh=yes"]) @?= Left (UnknownOption "--fresh=yes")
                parseCommandLine ["run", "--fresh", "--help"] @?= Right ShowHelp
            , testCase "refuses a repeated package selector" $
                parseCommandLine ["run", "--mutate-package=lib", "--mutate-package", "tests"] @?= Left (RepeatedOption "--mutate-package")
            , parses "reads a local package name" (complete <> ["--mutate-package", "containers"]) (runOptions []){optionMutatePackage = Just "containers"}
            , testCase "collects each --suite once in any order, and refuses a missing and an empty value" $ do
                parseCommandLine ["run", "--suite"] @?= Left (MissingValue "--suite")
                parseCommandLine ["run", "--suite="] @?= Left (EmptyValue "--suite")
                let selected = parseCommandLine (complete <> ["--suite", "layout:test:specs", "--suite=layout:test:doctests"])
                parseCommandLine (complete <> ["--suite=layout:test:doctests", "--suite=layout:test:specs", "--suite", "layout:test:doctests"]) @?= selected
                fmap runSuites (settingsOf selected) @?= Just (Set.fromList ["layout:test:doctests", "layout:test:specs"])
                fmap runSuites (settingsOf (parseCommandLine complete)) @?= Just Set.empty
            , testCase "help lists --suite after --mutate-package with the form of its value" $ do
                let listed :: [Text]
                    listed =
                        [ "[--mutate-package PACKAGE] [--suite NAME]... [--mutant ID]"
                        , "\n  --suite NAME             run only the test suite with this id (package:test:name), once for each option\n"
                        ]
                filter (`Text.isInfixOf` usageText) listed @?= listed
            , parses "collects native and Stryker reports in the requested order" (complete <> ["--report", "stryker=stryker.json", "--report=json=native.json"]) (runOptions [StrykerReport "stryker.json", JsonReport "native.json"])
            , parses "reads a Git revision" (complete <> ["--since=HEAD~1"]) (runOptions []){optionSince = Just "HEAD~1"}
            , parses "reads no report when no --report appears" ["run", "--plugin-unit-id", "infector-plugin-0-inplace", "--plugin-package-db", "/work/db"] (runOptions [])
            , parses
                "keeps the reports in their order, a repeated path included"
                ["run", "--report", "json=/work/b.json", "--plugin-package-db", "/work/db", "--report=json=/work/a.json", "--plugin-unit-id", "infector-plugin-0-inplace", "--report", "json=/work/b.json"]
                (runOptions [JsonReport "/work/b.json", JsonReport "/work/a.json", JsonReport "/work/b.json"])
            , parses
                "keeps a = inside a report's path"
                ["run", "--plugin-package-db", "/work/db", "--plugin-unit-id", "infector-plugin-0-inplace", "--report", "json=/work/a=b.json"]
                (runOptions [JsonReport "/work/a=b.json"])
            , parses
                "keeps a package database and a report's path that aren't valid Unicode as given"
                ["run", "--plugin-package-db", "/work/db\xDCFF", "--plugin-unit-id", "infector-plugin-0-inplace", "--report", "json=/work/r\xDCFE.json"]
                RunOptions{optionPlugin = Just (PluginLocation "/work/db\xDCFF" (UnitId "infector-plugin-0-inplace")), optionMutant = Nothing, optionMutatePackage = Nothing, optionSince = Nothing, optionReports = [JsonReport "/work/r\xDCFE.json"]}
            , testProperty "reads the options in any order as the same options" $ property $ do
                reports <- forAll (Gen.list (Range.linear 0 3) (Gen.element ["/work/a.json", "/work/b.json", "/work/c d.json"]))
                groups <- forAll (Gen.shuffle (["--plugin-package-db", "/work/db"] : ["--plugin-unit-id=infector-plugin-0-inplace"] : [["--report", "json=" <> path] | path <- reports]))
                parseCommandLine ("run" : concat groups) === Right (RunCommand ReuseJournal (runOptions [JsonReport path | group <- groups, ["--report", value] <- [group], let path = drop (length ("json=" :: String)) value]))
            ]
        , testCase "recognizes an explicit help flag before or after an unknown command" $ do
            map parseCommandLine [["unknown", "--help"], ["-h", "unknown"]] @?= [Right ShowHelp, Right ShowHelp]
            parseCommandLine ["unknown", "--helpful"] @?= Left (UnknownCommand "unknown")
        , testGroup
            "usage errors"
            [ refuses "refuses no argument as no command" [] NoCommand
            , refuses "refuses another command" ["check"] (UnknownCommand "check")
            , refuses "names an unknown help topic" ["help", "check"] (UnknownCommand "check")
            , refuses "refuses an option in the place of the command" ["--plugin-unit-id", "infector-plugin-0-inplace"] (UnknownCommand "--plugin-unit-id")
            , refuses "refuses an unknown option" (complete <> ["--verbose"]) (UnknownOption "--verbose")
            , refuses "refuses an unknown option with a value after =" (complete <> ["--verbose=1"]) (UnknownOption "--verbose=1")
            , refuses
                "refuses an unknown option followed by a separate value, naming the option before any missing option"
                ["run", "--verbose", "/work/db", "--plugin-package-db", "/work/db"]
                (UnknownOption "--verbose")
            , refuses "refuses a bare -- as an unknown option, also with an argument after it" (complete <> ["--", "extra"]) (UnknownOption "--")
            , refuses "refuses an option without its value at the end" ["run", "--plugin-package-db", "/work/db", "--plugin-unit-id"] (MissingValue "--plugin-unit-id")
            , refuses "refuses an empty value as the next argument" ["run", "--plugin-package-db", "", "--plugin-unit-id", "infector-plugin-0-inplace"] (EmptyValue "--plugin-package-db")
            , refuses "refuses an empty value after =" ["run", "--plugin-package-db", "/work/db", "--plugin-unit-id="] (EmptyValue "--plugin-unit-id")
            , refuses "refuses a report with an empty path" (complete <> ["--report", "json="]) (EmptyValue "--report")
            , refuses "refuses a report with an empty value" (complete <> ["--report="]) (EmptyValue "--report")
            , refuses "refuses a repeated revision" ["run", "--since", "a", "--since", "b"] (RepeatedOption "--since")
            , refuses "refuses a malformed mutant ID" ["run", "--mutant", "1234"] (InvalidMutantId "1234")
            , refuses "refuses a duplicate mutant selection" ["run", "--mutant", "a", "--mutant", "b"] (RepeatedOption "--mutant")
            , refuses "refuses a missing package database" ["run", "--plugin-unit-id", "infector-plugin-0-inplace"] (MissingOption "--plugin-package-db")
            , refuses "refuses a missing unit id" ["run", "--plugin-package-db", "/work/db"] (MissingOption "--plugin-unit-id")
            , refuses "refuses a repeated package database, also with the same value" (complete <> ["--plugin-package-db=/work/db"]) (RepeatedOption "--plugin-package-db")
            , refuses "refuses a repeated unit id" (complete <> ["--plugin-unit-id", "other"]) (RepeatedOption "--plugin-unit-id")
            , refuses
                "refuses a repeated unit id that isn't valid Unicode as a repeated option"
                ["run", "--plugin-package-db", "/work/db", "--plugin-unit-id", "a\xDC80", "--plugin-unit-id", "infector-plugin-0-inplace"]
                (RepeatedOption "--plugin-unit-id")
            , refuses "refuses a report format other than json" (complete <> ["--report", "html=/work/report.html"]) (UnknownReportFormat "html=/work/report.html")
            , refuses "refuses a report format in another case" (complete <> ["--report", "JSON=/work/report.json"]) (UnknownReportFormat "JSON=/work/report.json")
            , refuses "refuses a report without =" (complete <> ["--report", "json"]) (ReportWithoutPath "json")
            , refuses "refuses an argument that isn't an option" (complete <> ["extra"]) (UnexpectedArgument "extra")
            , refuses "refuses an argument with one dash" (complete <> ["-v"]) (UnexpectedArgument "-v")
            , testCase "refuses a unit id that isn't valid Unicode, as the next argument or after =" $
                [parseCommandLine ("run" : "--plugin-package-db" : "/work/db" : unitId) | unitId <- [["--plugin-unit-id", "infector-plugin\xDCFF"], ["--plugin-unit-id=infector-\xDC80plugin"]]]
                    @?= replicate 2 (Left UnitIdNotUnicode)
            ]
        , testGroup
            "renderings"
            [ testCase "renders each usage error as one line that names the error and the offending argument" $
                [(failure, renderUsageError failure) | (failure, _) <- renderings] @?= renderings
            , testCase "names an argument with a control, separator, format, surrogate, private-use, or unassigned character by those characters' escapes" $
                [renderUsageError (UnknownCommand argument) | argument <- ["check\nrun", "check\x2028run", "check\x202Erun", "check\xDCFFrun", "check\xE000run", "check\xFFFFrun"]]
                    @?= [ "infector: unknown command: check<U+000A>run"
                        , "infector: unknown command: check<U+2028>run"
                        , "infector: unknown command: check<U+202E>run"
                        , "infector: unknown command: check<U+DCFF>run"
                        , "infector: unknown command: check<U+E000>run"
                        , "infector: unknown command: check<U+FFFF>run"
                        ]
            , testProperty "renders every argument inert on one line, as the inert text function does with line feeds escaped" $ withTests 200 $ property $ do
                argument <- forAll steeringText
                for_ [UnknownCommand, UnknownOption, MissingValue, EmptyValue, MissingOption, RepeatedOption, UnknownReportFormat, ReportWithoutPath, UnexpectedArgument, InvalidJobs, InvalidMinimumScore, InvalidTimeoutFactor, InvalidTimeoutFloor] $ \failure -> do
                    annotateShow (failure argument)
                    assert (Text.all (not . steers) (renderUsageError (failure argument)))
                    renderUsageError (failure argument) === renderUsageError (failure (Text.unpack (inertText EscapeLineFeeds argument)))
            , testCase "renders a unit id that isn't valid Unicode by the option alone" $
                renderUsageError UnitIdNotUnicode @?= "infector: the value of --plugin-unit-id isn't valid Unicode"
            , testCase "names the command and each of its options in the usage text" $
                assertBool ("expected the command and its options in the usage text, but got " <> show usageText) (all (`Text.isInfixOf` usageText) ["infector run", "--plugin-package-db DIR", "--plugin-unit-id ID", "--report json=PATH", "[--fresh]", "\n  --fresh                  reuse no journaled run and start another journal\n"])
            ]
        ]
  where
    versionUsage :: [Text]
    versionUsage = ["\n       infector --version\n", "\n  --version                show the version of infector\n"]

    renderings :: [(UsageError, Text)]
    renderings =
        [ (NoCommand, "infector: no command")
        , (UnknownCommand "check", "infector: unknown command: check")
        , (UnknownOption "--verbose", "infector: unknown option: --verbose")
        , (MissingValue "--plugin-unit-id", "infector: option without its value: --plugin-unit-id")
        , (EmptyValue "--report", "infector: option with an empty value: --report")
        , (MissingOption "--plugin-package-db", "infector: missing option: --plugin-package-db")
        , (RepeatedOption "--plugin-unit-id", "infector: repeated option: --plugin-unit-id")
        , (UnknownReportFormat "html=/work/report.html", "infector: report format other than json or stryker: html=/work/report.html")
        , (ReportWithoutPath "json", "infector: report without a path: json")
        , (UnexpectedArgument "extra", "infector: argument that isn't an option: extra")
        , (InvalidJobs "0", "infector: expected a positive decimal integer for --jobs: 0")
        , (InvalidMinimumScore "101", "infector: expected a decimal percentage from 0 to 100 for --min-score: 101")
        , (InvalidTimeoutFactor "0.5", "infector: expected a decimal number of at least 1 for --timeout-factor: 0.5")
        , (InvalidTimeoutFloor "-5", "infector: expected an unsigned decimal number of seconds with at most 6 fractional digits for --timeout-floor: -5")
        ]

-- | The settings of a campaign's command.
settingsOf :: Either UsageError Command -> Maybe RunSettings
settingsOf result = case result of
    Right (CampaignCommand settings _) -> Just settings
    _ -> Nothing

-- | The command @run@ with both required options and nothing else.
complete :: [String]
complete = ["run", "--plugin-package-db", "/work/db", "--plugin-unit-id", "infector-plugin-0-inplace"]

-- | The options of the complete command line with these reports.
runOptions :: [ReportRequest] -> RunOptions
runOptions reports = RunOptions{optionPlugin = Just (PluginLocation "/work/db" (UnitId "infector-plugin-0-inplace")), optionMutant = Nothing, optionMutatePackage = Nothing, optionSince = Nothing, optionReports = reports}

parses :: String -> [String] -> RunOptions -> TestTree
parses description arguments options = testCase description (parseCommandLine arguments @?= Right (RunCommand ReuseJournal options))

refuses :: String -> [String] -> UsageError -> TestTree
refuses description arguments failure = testCase description (parseCommandLine arguments @?= Left failure)
