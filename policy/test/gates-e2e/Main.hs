{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_, traverse_)
import Data.Kind (Type)
import Data.List (intercalate, isInfixOf, sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Traversable (for)
import Harness (
    FixtureKind (AcceptedFixture, RejectedFixture),
    WarningConfiguration (CompilerDefaults, RepositoryWarnings),
    assembleProject,
    assembleRepository,
    assertFindings,
    copyTree,
    fixture,
    locateEnvironment,
    withScratch,
 )
import Infector.Policy.Advisories (ScannerInvocation (invocationArguments), controlInvocation, refreshInvocation, scanInvocation, versionInvocation)
import Infector.Policy.Command (usageText)
import Infector.Policy.Gate (
    Environment (repositoryRoot),
    Gate (gateName),
    GateName (gateNameText),
    Target (Target),
    Verdict (Accepted),
 )
import Infector.Policy.Gates (commitMessage, corePurity, fixtureRoots, formatCabal, formatHaskell, gates, lint, warnings)
import Infector.Policy.GuardedIgnores (GuardRule (RestrictedFunction, RestrictedModule), GuardedIgnore (guardRules), guardedAdvisories, lintConfigurationFindings)
import Infector.Policy.Report (GateResult (Ran), Report (reportStandardOutput), nothingToCheck, reportResults)
import Infector.Policy.Run (runGate)
import Infector.Policy.SuiteRun (BuildEnding (BuildEnded), SuiteRun (SuiteRun), suiteRunReport)
import Infector.Policy.Suites (SuiteTarget (SuiteTarget), fastSuites, renderSuiteTarget)
import Selection (refusesOwnEmptySelection, runSelectedTests)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, emptyPermissions, findExecutable, listDirectory, removeDirectoryRecursive, removeFile, setOwnerExecutable, setOwnerReadable, setPermissions)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (normalise, takeDirectory, (</>))
import System.IO (IOMode (WriteMode), hClose, withBinaryFile)
import System.Process (
    CreateProcess (cwd, env, std_err, std_in, std_out),
    StdStream (CreatePipe, UseHandle),
    proc,
    readCreateProcessWithExitCode,
    readProcessWithExitCode,
    waitForProcess,
    withCreateProcess,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

main :: IO ()
main =
    runSelectedTests $
        testGroup
            "gates-e2e"
            [ refusesOwnEmptySelection
            , testGroup
                "warnings"
                [ rejects "missing-signature" "Greeting.hs"
                , rejects "type-error" "Count.hs"
                , rejects "incomplete-pattern" "Signal.hs"
                , testCase "rejects missed-specialisation-with-status-0 under its own flags alone, naming its file and its flag" . withScratch $
                    build CompilerDefaults RejectedFixture "missed-specialisation-with-status-0" >=> assertFindings ["Lookup.hs", "-Wmissed-specialisations", "Werror=missed-specialisations"]
                , testCase "accepts annotated" . withScratch $ \scratch -> do
                    verdict <- build RepositoryWarnings AcceptedFixture "annotated" scratch
                    verdict @?= Accepted
                , testCase "accepts missed-specialisation-under-the-policy, since the policy excludes the warning that it would print with status 0" . withScratch $ \scratch -> do
                    verdict <- build RepositoryWarnings AcceptedFixture "missed-specialisation-under-the-policy" scratch
                    verdict @?= Accepted
                , testCase "takes its warning selection from cabal/warnings.project alone" . withScratch $ \scratch -> do
                    verdict <- build CompilerDefaults RejectedFixture "missing-signature" scratch
                    verdict @?= Accepted
                ]
            , testGroup
                "Rocq proof gate"
                [ rejectsProof "rejects an unfinished proof" "proof/Examples.v" "\nExample unfinished : False. Admitted.\n" "Unfinished proof"
                , rejectsProof "rejects an unused axiom" "proof/Examples.v" "\nConjectures unused_claim : False.\n" "unused_claim"
                , rejectsProof "rejects a claim that two reachable opaque leaves agree" "proof/BranchEquivalence.v" "\nExample wrong_leaf : equivalent_branches (Opaque 0) (Opaque 1) = true.\nProof. reflexivity. Qed.\n" "Unable to unify"
                , rejectsProof "rejects a claim that strict cancellation ignores bottom" "proof/IntegerEquivalence.v" "\nExample wrong_demand : integer_equivalent (Quantity (Minus Argument Argument)) (Quantity (Constant 0)) = true.\nProof. reflexivity. Qed.\n" "Unable to unify"
                , rejectsProof "rejects a change to the shipped Haskell" shippedKernel "\n-- Changed after extraction.\n" "differs from Rocq extraction"
                ]
            , testGroup
                "repository-gates"
                [ testCase "check accepts an unmodified copy of the repository with every gate" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    run <- runRepositoryGates repository ["check"]
                    assertExit ExitSuccess run
                    assertStream StandardOutput (reportStandardOutput (reportResults [Ran (gateName gate) Accepted | gate <- gates])) run
                    assertStream StandardError "" run
                , testCase "check-packages checks dependencies and suite membership without external tools" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    let checkPackages = runRepositoryGatesOn (Just []) repository ["check-packages"]
                    accepted <- checkPackages
                    assertExit ExitSuccess accepted
                    assertStream StandardOutput "ghc-free-components: accepted\nlisted-test-suites: accepted\n" accepted
                    let invalid = repository </> "policy/fixtures/ghc-free-components/rejected/tool-library-lists-plugin/infector.cabal"
                    copyTree invalid (repository </> "infector/infector.cabal")
                    rejected <- checkPackages
                    assertExit (ExitFailure 1) rejected
                    assertContains StandardOutput ["ghc-free-components: rejected", "library lists infector-plugin", "listed-test-suites: rejected", "infector:test:infector-contract-test"] rejected
                , testCase "staged rejects a Haskell source with a formatting defect and names the gate and the file" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    _ <- appendBlankLines repository haskellSource
                    run <- runRepositoryGates repository ["staged", haskellSource]
                    assertExit (ExitFailure 1) run
                    assertContains StandardOutput [gateNameText (gateName formatHaskell), Text.pack haskellSource] run
                    assertStream StandardError "" run
                , testCase "format restores a Haskell source with a formatting defect, which staged then accepts, and leaves fixtures alone" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    fixturesBefore <- fixtureSnapshot repository
                    original <- appendBlankLines repository haskellSource
                    formatted <- runRepositoryGates repository ["format"]
                    assertExit ExitSuccess formatted
                    assertStream StandardError "" formatted
                    checked <- runRepositoryGates repository ["staged", haskellSource]
                    assertExit ExitSuccess checked
                    assertContains StandardOutput [acceptedLine formatHaskell] checked
                    assertStream StandardError "" checked
                    repaired <- ByteString.readFile (repository </> haskellSource)
                    assertBool "format left the source different from its content before the defect" (repaired == original)
                    fixturesAfter <- fixtureSnapshot repository
                    assertBool "format rewrote a file below a fixture root" (fixturesAfter == fixturesBefore)
                , testCase "staged rejects a package description with a layout defect, which format restores" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    original <- appendBlankLines repository packageDescription
                    rejected <- runRepositoryGates repository ["staged", packageDescription]
                    assertExit (ExitFailure 1) rejected
                    assertContains StandardOutput [gateNameText (gateName formatCabal), Text.pack packageDescription] rejected
                    formatted <- runRepositoryGates repository ["format"]
                    assertExit ExitSuccess formatted
                    accepted <- runRepositoryGates repository ["staged", packageDescription]
                    assertExit ExitSuccess accepted
                    assertContains StandardOutput [acceptedLine formatCabal] accepted
                    repaired <- ByteString.readFile (repository </> packageDescription)
                    assertBool "format left the package description different from its content before the defect" (repaired == original)
                , testCase "staged runs every gate after a rejection and names each rejected gate with its file" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    _ <- appendBlankLines repository haskellSource
                    _ <- appendBlankLines repository packageDescription
                    run <- runRepositoryGates repository ["staged", haskellSource, packageDescription]
                    assertExit (ExitFailure 1) run
                    assertContains
                        StandardOutput
                        [ gateNameText (gateName formatHaskell)
                        , Text.pack haskellSource
                        , gateNameText (gateName formatCabal)
                        , Text.pack packageDescription
                        ]
                        run
                    assertStream StandardError "" run
                , testCase "staged exempts a defective file below a fixture root and says that nothing remains to check" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    present <- doesFileExist (repository </> defectiveFixture)
                    assertBool ("the scratch repository lacks the fixture " <> defectiveFixture) present
                    run <- runRepositoryGates repository ["staged", defectiveFixture]
                    assertExit ExitSuccess run
                    assertStream StandardOutput (reportStandardOutput nothingToCheck) run
                    assertStream StandardError "" run
                , testCase "staged ignores a path that no longer exists and says that nothing remains to check" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    run <- runRepositoryGates repository ["staged", removedSource]
                    assertExit ExitSuccess run
                    assertStream StandardOutput (reportStandardOutput nothingToCheck) run
                    assertStream StandardError "" run
                , testCase "check refuses a directory without cabal.project with status 64 and names the file" . withScratch $ \scratch -> do
                    environment <- locateEnvironment
                    let directory = scratch </> "elsewhere"
                    createDirectoryIfMissing True (directory </> "policy")
                    copyTree (repositoryRoot environment </> packageDescription) (directory </> packageDescription)
                    run <- runRepositoryGates directory ["check"]
                    assertExit (ExitFailure 64) run
                    assertStream StandardOutput "" run
                    assertContains StandardError ["cabal.project", usageText] run
                , testCase "check refuses a directory without the policy package description with status 64 and names the file" . withScratch $ \scratch -> do
                    environment <- locateEnvironment
                    let directory = scratch </> "elsewhere"
                    createDirectoryIfMissing True directory
                    copyTree (repositoryRoot environment </> "cabal.project") (directory </> "cabal.project")
                    run <- runRepositoryGates directory ["check"]
                    assertExit (ExitFailure 64) run
                    assertStream StandardOutput "" run
                    assertContains StandardError [Text.pack packageDescription, usageText] run
                , testCase "test builds a fresh copy, runs every fast suite, names each, and keeps going after a failing suite" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    passing <- runRepositoryGates repository ["test"]
                    assertExit ExitSuccess passing
                    assertContains StandardOutput ("build: passed" : [renderSuiteTarget suite <> ": passed" | suite <- fastSuites]) passing
                    assertStream StandardOutput (reportStandardOutput (suiteRunReport (SuiteRun (BuildEnded ExitSuccess) [(suite, Just ExitSuccess) | suite <- fastSuites]))) passing
                    removeDirectoryRecursive (repository </> lintFixture)
                    failing <- runRepositoryGates repository ["test"]
                    assertExit (ExitFailure 1) failing
                    assertContains StandardOutput [renderSuiteTarget policySuite <> ": failed with status 1"] failing
                    assertStream
                        StandardOutput
                        (reportStandardOutput (suiteRunReport (SuiteRun (BuildEnded ExitSuccess) [(suite, Just (if suite == policySuite then ExitFailure 1 else ExitSuccess)) | suite <- fastSuites])))
                        failing
                , testCase "test builds every listed target first with a stand-in cabal, and then tests each fast suite in an invocation of its own" . withScratch $ \scratch -> do
                    (root, tools) <- standInCabal scratch PassingBuild
                    run <- runRepositoryGatesOn (Just [tools, "/usr/bin", "/bin"]) root ["test"]
                    assertExit ExitSuccess run
                    invocations <- recordedInvocations root
                    invocations @?= ("build" : listedTargets) : [["test", target] | target <- listedTargets]
                    assertStream StandardOutput (reportStandardOutput (suiteRunReport (SuiteRun (BuildEnded ExitSuccess) [(suite, Just ExitSuccess) | suite <- fastSuites]))) run
                , testCase "test runs no suite after a build that fails with a stand-in cabal, and says that the build failed" . withScratch $ \scratch -> do
                    (root, tools) <- standInCabal scratch FailingBuild
                    run <- runRepositoryGatesOn (Just [tools, "/usr/bin", "/bin"]) root ["test"]
                    assertExit (ExitFailure 1) run
                    invocations <- recordedInvocations root
                    invocations @?= ["build" : listedTargets]
                    assertContains StandardOutput ("build: failed with status 1" : [renderSuiteTarget suite <> ": not run, because the build failed" | suite <- fastSuites]) run
                , testCase "an unknown command exits with status 64 and the usage text" . withScratch $ \scratch -> do
                    repository <- scratchRepository scratch
                    run <- runRepositoryGates repository ["verify"]
                    assertExit (ExitFailure 64) run
                    assertStream StandardOutput "" run
                    assertContains StandardError ["verify", usageText] run
                ]
            , testGroup
                "commit-message"
                [ testCase "accepts the message file that git passes to the hook when the message passes every rule" . withScratch $ \scratch -> do
                    repository <- messageRepository scratch "fix: repair the gate\n\nThe body explains the change.\n"
                    run <- runRepositoryGates repository ["commit-message", commitMessageFile]
                    assertExit ExitSuccess run
                    assertStream StandardOutput (acceptedLine commitMessage) run
                    assertStream StandardError "" run
                , testCase "rejects a subject of 73 code points with status 1 and names the gate and the number" . withScratch $ \scratch -> do
                    repository <- messageRepository scratch ("docs: " <> Text.replicate 67 "a" <> "\n")
                    run <- runRepositoryGates repository ["commit-message", commitMessageFile]
                    assertExit (ExitFailure 1) run
                    assertContains StandardOutput [gateNameText (gateName commitMessage), "73"] run
                    assertStream StandardError "" run
                , testCase "rejects a message file that doesn't exist with status 1 and names the file" . withScratch $ \scratch -> do
                    repository <- messageRepository scratch "fix: repair the gate\n"
                    run <- runRepositoryGates repository ["commit-message", "COMMIT_EDITMSG"]
                    assertExit (ExitFailure 1) run
                    assertContains StandardOutput [gateNameText (gateName commitMessage), "COMMIT_EDITMSG"] run
                    assertStream StandardError "" run
                ]
            , testGroup
                "advisories"
                [ testCase "runs the four runs of the scanner in order, every run offline with the database below the repository root, and passes on an ignored finding" . withScratch $ \scratch -> do
                    (root, tools) <- standInScanner scratch pinnedScanner acceptedFreeze (StandInScanner "2.7.1" ("control-match.json", 1) ("ignored-base.json", 1))
                    run <- runRepositoryGatesOn (Just [tools, "/usr/bin", "/bin"]) root ["advisories"]
                    assertExit ExitSuccess run
                    assertStream
                        StandardOutput
                        ( "pin: passed, osv-scanner 2.7.1\n"
                            <> "refresh: passed, the scanner refreshed its database\n"
                            <> "control: passed, HSEC-2023-0004 in the rejecting fixture\n"
                            <> "scan: passed, only ignored advisories match: HSEC-2023-0007 on base 4.22.0.0\n"
                            <> "count: passed, 3 packages for 3 pins\n"
                        )
                        run
                    assertStream StandardError "" run
                    invocations <- scannerInvocations root
                    map snd invocations @?= map invocationArguments [versionInvocation, refreshInvocation, controlInvocation, scanInvocation]
                    assertOffline invocations
                    assertEmptyConfiguration invocations
                    assertDatabaseBelow root invocations
                , testCase "fails with each advisory that the scan finds, with its package, its version, and its fixed version, and still counts" . withScratch $ \scratch -> do
                    (root, tools) <- standInScanner scratch pinnedScanner unfixedFreeze (StandInScanner "2.7.1" ("control-match.json", 1) ("unfixed-dependency.json", 1))
                    run <- runRepositoryGatesOn (Just [tools, "/usr/bin", "/bin"]) root ["advisories"]
                    assertExit (ExitFailure 1) run
                    assertContains StandardOutput ["scan: failed\n  HSEC-2026-0018: unordered-containers 0.2.21, fixed in 0.2.21.1\n", "count: passed, 3 packages for 3 pins\n"] run
                    invocations <- scannerInvocations root
                    assertOffline invocations
                    assertEmptyConfiguration invocations
                    assertDatabaseBelow root invocations
                , testCase "runs neither the scan nor the count when the control finds no advisory, and fails" . withScratch $ \scratch -> do
                    (root, tools) <- standInScanner scratch pinnedScanner acceptedFreeze (StandInScanner "2.7.1" ("no-match.json", 0) ("no-match.json", 0))
                    run <- runRepositoryGatesOn (Just [tools, "/usr/bin", "/bin"]) root ["advisories"]
                    assertExit (ExitFailure 1) run
                    assertContains
                        StandardOutput
                        [ "control: failed\n  the control exited with status 0, not 1, so the database can't be trusted\n"
                        , "scan: not run, because the control failed\n"
                        , "count: not run, because the control failed\n"
                        ]
                        run
                    invocations <- scannerInvocations root
                    map snd invocations @?= map invocationArguments [versionInvocation, refreshInvocation, controlInvocation]
                    assertOffline invocations
                    assertEmptyConfiguration invocations
                , testCase "runs no scanner when mise.toml pins no version of it, and names every later step as not run" . withScratch $ \scratch -> do
                    (root, tools) <- standInScanner scratch "[tools]\nghc = \"ref:9.14.1\"\n" acceptedFreeze (StandInScanner "2.7.1" ("control-match.json", 1) ("no-match.json", 0))
                    run <- runRepositoryGatesOn (Just [tools, "/usr/bin", "/bin"]) root ["advisories"]
                    assertExit (ExitFailure 1) run
                    assertContains StandardOutput ("pin: failed\n  mise.toml pins no version of osv-scanner\n" : [step <> ": not run, because the pin failed\n" | step <- ["refresh", "control", "scan", "count"]]) run
                    invocations <- scannerInvocations root
                    invocations @?= []
                , testCase "runs nothing after the query of the version when the scanner on the search path is another version" . withScratch $ \scratch -> do
                    (root, tools) <- standInScanner scratch pinnedScanner acceptedFreeze (StandInScanner "2.6.0" ("control-match.json", 1) ("no-match.json", 0))
                    run <- runRepositoryGatesOn (Just [tools, "/usr/bin", "/bin"]) root ["advisories"]
                    assertExit (ExitFailure 1) run
                    assertContains StandardOutput ["pin: failed\n  the scanner's version line names 2.6.0, but mise.toml pins 2.7.1\n", "refresh: not run, because the pin failed\n"] run
                    invocations <- scannerInvocations root
                    map snd invocations @?= [["--version", "--offline"]]
                , testCase "fails the pin when the tool search path holds no scanner" . withScratch $ \scratch -> do
                    (root, _) <- standInScanner scratch pinnedScanner acceptedFreeze (StandInScanner "2.7.1" ("control-match.json", 1) ("no-match.json", 0))
                    run <- runRepositoryGatesOn (Just ["/usr/bin", "/bin"]) root ["advisories"]
                    assertExit (ExitFailure 1) run
                    assertContains StandardOutput ["pin: failed\n  osv-scanner isn't on the tool search path\n", "count: not run, because the pin failed\n"] run
                    invocations <- scannerInvocations root
                    invocations @?= []
                , testCase "says that the scan couldn't run and leaves the count out when the repository holds no freeze file" . withScratch $ \scratch -> do
                    (root, tools) <- standInScanner scratch pinnedScanner acceptedFreeze (StandInScanner "2.7.1" ("control-match.json", 1) ("no-match.json", 0))
                    removeFile (root </> "cabal.project.freeze")
                    run <- runRepositoryGatesOn (Just [tools, "/usr/bin", "/bin"]) root ["advisories"]
                    assertExit (ExitFailure 1) run
                    assertContains StandardOutput ["scan: failed\n  the scan couldn't run, status 127\n", "count: not run, because the scan couldn't run\n"] run
                    invocations <- scannerInvocations root
                    map snd invocations @?= map invocationArguments [versionInvocation, refreshInvocation, controlInvocation, scanInvocation]
                    assertOffline invocations
                    assertEmptyConfiguration invocations
                ]
            , testGroup
                "guarded restrictions"
                [ testCase "HLint with the repository's configuration reports each guard of the closed list once, in each probe that uses that guard alone" . withScratch $ \scratch -> do
                    environment <- locateEnvironment
                    counts <- guardHints scratch (repositoryRoot environment </> ".hlint.yaml")
                    counts @?= expectedHints
                , testCase "counts each hint once, also when an entry's message names the hint" . withScratch $ \scratch -> do
                    ByteString.writeFile (scratch </> "naming.yaml") "- functions:\n    - name: [numberToRational, readFloat]\n      within: []\n      message: see Avoid restricted function\n- modules:\n    - name: [Text.Read.Lex]\n      within: []\n      message: see Avoid restricted module\n"
                    counts <- guardHints scratch (scratch </> "naming.yaml")
                    counts @?= expectedHints
                , testCase "counts no hint for the probes of a missing guard, also when another entry's message names the hint" . withScratch $ \scratch -> do
                    ByteString.writeFile (scratch </> "missing.yaml") "- functions:\n    - name: [numberToRational]\n      within: []\n      message: see Avoid restricted function\n- modules:\n    - name: [Text.Read.Lex]\n      within: []\n      message: see Avoid restricted function\n"
                    counts <- guardHints scratch (scratch </> "missing.yaml")
                    counts @?= [(probe, if probe `elem` [BareUse "readFloat", QualifiedUse "readFloat"] then 0 else 1) | (probe, _) <- expectedHints]
                ]
            , testGroup
                "configurations that HLint can't read"
                [ testCase "the run in a scratch root accepts a source with no hint under a configuration of the closed form" . withScratch $ \scratch -> do
                    verdict <- lintInScratch scratch "- functions:\n    - name: [numberToRational, readFloat]\n      within: []\n- modules:\n    - name: [Text.Read.Lex]\n      within: []\n"
                    assertBool ("expected an acceptance, got " <> show verdict) (verdict == Accepted)
                , unreadableConfiguration
                    "an entry whose name YAML reads as a boolean"
                    "- functions:\n    - name: [numberToRational, readFloat]\n      within: []\n    - name: [on]\n      within: []\n- modules:\n    - name: [Text.Read.Lex]\n      within: []\n"
                , unreadableConfiguration
                    "an entry whose name YAML reads as null"
                    "- functions:\n    - name: [numberToRational, readFloat]\n      within: []\n    - name: [null]\n      within: []\n- modules:\n    - name: [Text.Read.Lex]\n      within: []\n"
                , unreadableConfiguration
                    "a message that ends in a colon"
                    "- functions:\n    - name: [numberToRational, readFloat]\n      within: []\n      message: Parse numbers with read:\n- modules:\n    - name: [Text.Read.Lex]\n      within: []\n"
                ]
            , testGroup
                "suppressed restrictions"
                [ rejectsWith lint "suppressed-by-comment" ["Measurement.hs", "readFloat"]
                , rejectsWith lint "suppressed-by-pragma" ["Measurement.hs", "readFloat"]
                , rejectsWith lint "suppressed-by-annotation" ["Measurement.hs", "readFloat"]
                , rejectsWith lint "suppressed-by-comment-for-every-hint" ["Measurement.hs", "readFloat"]
                , rejectsWith lint "suppressed-by-definition-annotation" ["Measurement.hs", "readFloat"]
                , rejectsWith lint "suppressed-by-definition-comment" ["Measurement.hs", "readFloat"]
                , rejectsWith lint "suppressed-module-restriction" ["Exponent.hs", "Text.Read.Lex"]
                , acceptsWith lint "bracket-hint-only"
                , rejectsWith corePurity "suppressed-effect-import" ["ConsoleReport.hs", "System.IO"]
                , rejectsWith corePurity "suppressed-function-restriction" ["Greeting.hs", "putStrLn"]
                , rejectsWith corePurity "parse-error" ["Total.hs", "Parse error"]
                ]
            , testGroup
                "documentation driver"
                [ testCase "gives Haddock the private library's interface below the directory of the public library's local reference" . withScratch $ \scratch -> do
                    let output = scratch </> "reference" </> "infector"
                    readsPrivateInterface scratch output (output </> "internal" </> "internal.haddock")
                , testCase "documents every export of the extracted Boolean kernel" $ do
                    root <- repositoryRoot <$> locateEnvironment
                    let kernel :: FilePath
                        kernel = "infector/plugin/protocol/Infector/Protocol/BooleanKernel.hs"
                        runner = proc "haddock" ["--optghc=-XGHC2021", root </> kernel]
                    (status, output, errors) <- readCreateProcessWithExitCode runner ""
                    status @?= ExitSuccess
                    let coverage = [percent | line <- lines (output <> errors), "in 'Infector.Protocol.BooleanKernel'" `isInfixOf` line, percent : _ <- [words line]]
                    coverage @?= ["100%"]
                , testCase "gives Haddock the private library's interface in the build tree of the public library's Hackage archive" . withScratch $ \scratch -> do
                    let package = scratch </> "build" </> "infector-1"
                        output = package </> "doc" </> "html" </> "infector-1-docs"
                    readsPrivateInterface scratch output (package </> "l" </> "internal" </> "doc" </> "html" </> "infector-1-docs" </> "internal" </> "internal.haddock")
                , testCase "links an origin in the public library's page to the source listing below the directory of that page" . withScratch $ \scratch ->
                    originLink scratch "infector" (scratch </> "reference" </> "infector") >>= (@?= "docs/source/Infector.Core.JsonMembers.hs")
                , testCase "links an origin in a sublibrary's page to the source listing beside the directory of that sublibrary" . withScratch $ \scratch ->
                    originLink scratch "infector:internal" (scratch </> "reference" </> "infector" </> "internal") >>= (@?= "../docs/source/Infector.Core.JsonMembers.hs")
                ]
            ]

-- | Asserts that the driver adds this interface of the private library to Haddock's arguments for the public library and this output directory.
readsPrivateInterface :: FilePath -> FilePath -> FilePath -> Assertion
readsPrivateInterface scratch output interface = do
    createDirectoryIfMissing True (takeDirectory interface)
    ByteString.writeFile interface ""
    arguments <- driverHaddockArguments scratch ["--package-name=infector", "--odir=" <> output]
    arguments @?= ["--package-name=infector", "--odir=" <> output, "--read-interface=" <> interface]

{- | Where the driver points the origin of a declaration on a page of this package in this output directory.
The page names a module without a page of its own as that origin, and the scratch directory lists the source of that module.
-}
originLink :: FilePath -> String -> FilePath -> IO Text
originLink scratch package output = do
    let listings = scratch </> "docs" </> "source"
        page = output </> "Infector-Core-BuildPlan.html"
    traverse_ (createDirectoryIfMissing True) [listings, output]
    ByteString.writeFile (listings </> "Infector.Core.JsonMembers.hs") ""
    ByteString.writeFile page "<p>Defined in <a href=\"Infector-Core-JsonMembers.html\">Infector.Core.JsonMembers</a></p>"
    _ <- driverHaddockArguments scratch ["--package-name=" <> package, "--odir=" <> output, "--html"]
    repaired <- decodeUtf8Lenient <$> ByteString.readFile page
    pure (Text.takeWhile (/= '"') (snd (Text.breakOnEnd "href=\"" repaired)))

{- | The arguments that the documentation driver gives Haddock when it runs in the scratch directory with these arguments.
A stand-in @haddock@ first on the search path records its arguments, one on each line, and runs nothing.
Each argument comes back normalised as a path, so it holds no @.@ between two directories.
-}
driverHaddockArguments :: FilePath -> [String] -> IO [String]
driverHaddockArguments scratch arguments = do
    environment <- locateEnvironment
    let tools = scratch </> "tools"
        stand = tools </> "haddock"
        recorded = scratch </> "haddock-arguments"
    createDirectoryIfMissing True tools
    ByteString.writeFile stand . encodeUtf8 . Text.unlines $
        ["#!/bin/sh", "printf '%s\\n' \"$@\" > '" <> Text.pack recorded <> "'"]
    setPermissions stand (setOwnerExecutable True (setOwnerReadable True emptyPermissions))
    inherited <- getEnvironment
    let searchPath = intercalate ":" (tools : [path | ("PATH", path) <- inherited])
        driver =
            (proc "cabal" (["run", "-v0", repositoryRoot environment </> "docs" </> "haddock-links.hs", "--"] <> arguments))
                { cwd = Just scratch
                , env = Just (("PATH", searchPath) : filter ((/= "PATH") . fst) inherited)
                }
    (status, standardOutput, standardError) <- readCreateProcessWithExitCode driver ""
    unless (status == ExitSuccess) (assertFailure (standardOutput <> standardError))
    map normalise . lines . Text.unpack . decodeUtf8Lenient <$> ByteString.readFile recorded

{- | A case in which the closed form of @guarded-ignores@ accepts a configuration that HLint can't read.
The lint gate runs with that configuration in a scratch root over a source with no hint.
It must refuse with HLint's failure to read the file, so such a file can't pass unseen.
-}
unreadableConfiguration :: String -> ByteString -> TestTree
unreadableConfiguration label configuration =
    testCase ("the closed form accepts " <> label <> ", which HLint can't read, so lint refuses every source") . withScratch $ \scratch -> do
        lintConfigurationFindings guardedAdvisories configuration @?= []
        lintInScratch scratch configuration >>= assertFindings ["Failed to read YAML configuration file"]

-- | The verdict of the lint gate with this configuration as the @.hlint.yaml@ of a scratch root, over a source there with no hint.
lintInScratch :: FilePath -> ByteString -> IO Verdict
lintInScratch scratch configuration = do
    environment <- locateEnvironment
    ByteString.writeFile (scratch </> ".hlint.yaml") configuration
    ByteString.writeFile (scratch </> "Probe.hs") "module Probe (probe) where\n\nprobe :: Int\nprobe = 1\n"
    runGate environment{repositoryRoot = scratch} lint [Target "Probe.hs"]

-- | A case that runs a gate with the real tool over one of its rejecting fixtures and expects findings with these fragments.
rejectsWith :: Gate -> FilePath -> [Text] -> TestTree
rejectsWith gate name fragments =
    testCase (Text.unpack (gateNameText (gateName gate)) <> " rejects " <> name <> " and names it") $ do
        environment <- locateEnvironment
        directory <- fixture environment gate RejectedFixture name
        runGate environment gate [Target directory] >>= assertFindings fragments

-- | A case that runs a gate with the real tool over one of its accepting fixtures and expects it to accept.
acceptsWith :: Gate -> FilePath -> TestTree
acceptsWith gate name =
    testCase (Text.unpack (gateNameText (gateName gate)) <> " accepts " <> name) $ do
        environment <- locateEnvironment
        directory <- fixture environment gate AcceptedFixture name
        verdict <- runGate environment gate [Target directory]
        assertBool ("expected an acceptance, got " <> show verdict) (verdict == Accepted)

-- | A probe of one guard: a function used by its bare name or under a qualifier, or a module imported.
type GuardProbe :: Type
data GuardProbe = BareUse Text | QualifiedUse Text | ModuleImport Text
    deriving stock (Eq, Show)

-- | The probes of a guard: a function gets a bare and a qualified use, and a module an import.
probesOf :: GuardRule -> [GuardProbe]
probesOf (RestrictedFunction name) = [BareUse name, QualifiedUse name]
probesOf (RestrictedModule name) = [ModuleImport name]

-- | One restriction hint for each probe of each guard of 'guardedAdvisories', in the list's order.
expectedHints :: [(GuardProbe, Int)]
expectedHints = [(probe, 1) | advisory <- guardedAdvisories, rule <- guardRules advisory, probe <- probesOf rule]

{- | The number of restriction hints that HLint reports with this configuration for each probe of each guard of 'guardedAdvisories', in the list's order.
Each probe is a module of its own in the scratch directory, so a count belongs to that probe alone.
A hint counts by its header, the line that starts with the probe's path and ends with the hint's name.
A note or a message that names the hint thus adds nothing.
Only the hint of the guard's kind counts, so a probe can't pass on a hint of the other kind.
-}
guardHints :: FilePath -> FilePath -> IO [(GuardProbe, Int)]
guardHints scratch configuration =
    for (zip [0 :: Int ..] [probe | (probe, _) <- expectedHints]) $ \(index, probe) -> do
        let file = scratch </> ("Probe" <> show index <> ".hs")
        ByteString.writeFile file (encodeUtf8 (probeSource probe))
        (_, output, errors) <- readProcessWithExitCode "hlint" ["--hint=" <> configuration, "--", file] ""
        pure (probe, length (filter (header file (hintName probe)) (Text.lines (Text.pack (output <> errors)))))
  where
    hintName :: GuardProbe -> Text
    hintName (ModuleImport _) = "Avoid restricted module"
    hintName _ = "Avoid restricted function"

    header :: FilePath -> Text -> Text -> Bool
    header file name line = (Text.pack file <> ":") `Text.isPrefixOf` line && (": " <> name) `Text.isSuffixOf` line

-- | The source of a probe module.
probeSource :: GuardProbe -> Text
probeSource probe = Text.unlines $ case probe of
    BareUse name -> ["module Probe (probe) where", "", "probe = " <> name]
    QualifiedUse name -> ["module Probe (probe) where", "", "import Data.Function qualified as Guarded", "", "probe = Guarded." <> name]
    ModuleImport name -> ["module Probe () where", "", "import " <> name <> " ()"]

-- | The path, relative to the repository root, at which git passes the message to the hook for commit messages.
commitMessageFile :: FilePath
commitMessageFile = ".git" </> "COMMIT_EDITMSG"

{- | A scratch directory with the files that identify the repository root and a message at the path that git passes to its hook, which returns the directory.
The command for commit messages reads nothing else, so the directory holds no other file of the repository.
-}
messageRepository :: FilePath -> Text -> IO FilePath
messageRepository scratch message = do
    environment <- locateEnvironment
    let repository = scratch </> "repository"
    createDirectoryIfMissing True (repository </> "policy")
    createDirectoryIfMissing True (repository </> ".git")
    copyTree (repositoryRoot environment </> "cabal.project") (repository </> "cabal.project")
    copyTree (repositoryRoot environment </> packageDescription) (repository </> packageDescription)
    ByteString.writeFile (repository </> commitMessageFile) (encodeUtf8 message)
    pure repository

rejects :: FilePath -> Text -> TestTree
rejects name file =
    testCase ("rejects " <> name <> " and names it") . withScratch $
        build RepositoryWarnings RejectedFixture name >=> assertFindings [file]

build :: WarningConfiguration -> FixtureKind -> FilePath -> FilePath -> IO Verdict
build configuration kind name scratch = do
    environment <- locateEnvironment
    package <- fixture environment warnings kind name
    project <- assembleProject environment configuration package scratch
    runGate environment warnings [Target project]

shippedKernel :: FilePath
shippedKernel = "infector/plugin/protocol/Infector/Protocol/BooleanKernel.hs"

rejectsProof :: String -> FilePath -> String -> String -> TestTree
rejectsProof description file defect diagnostic = testCase description . withScratch $ \scratch -> do
    root <- repositoryRoot <$> locateEnvironment
    copyTree (root </> "proof") (scratch </> "proof")
    copyTree (root </> "fourmolu.yaml") (scratch </> "fourmolu.yaml")
    createDirectoryIfMissing True (takeDirectory (scratch </> shippedKernel))
    copyTree (root </> shippedKernel) (scratch </> shippedKernel)
    appendFile (scratch </> file) defect
    (status, _, errors) <- readCreateProcessWithExitCode (proc "runghc" ["proof/Check.hs"]){cwd = Just scratch} ""
    status @?= ExitFailure 1
    assertBool errors (diagnostic `isInfixOf` errors)

scratchRepository :: FilePath -> IO FilePath
scratchRepository scratch = do
    environment <- locateEnvironment
    assembleRepository environment scratch

haskellSource :: FilePath
haskellSource = "policy" </> "src" </> "Infector" </> "Policy" </> "Gate.hs"

packageDescription :: FilePath
packageDescription = "policy" </> "infector-policy.cabal"

defectiveFixture :: FilePath
defectiveFixture = "policy" </> "fixtures" </> "format-haskell" </> "rejected" </> "irregular-spacing" </> "Scoreboard.hs"

{- | An accepted fixture that the fast policy suite needs, so a copy without it fails that suite alone, without a rebuild.
The scratch copy is fresh, so its first run of @test@ fails under the shape that raced with Cabal-9341.
That shape is one test invocation of every fast suite without a build first.
Only the example of the plan in the fast suite pins that the build comes first, since one invocation per suite passed in a fresh build directory without it.
-}
lintFixture :: FilePath
lintFixture = "policy" </> "fixtures" </> "lint" </> "accepted" </> "concat-map"

-- | The fast policy suite, which fails in a copy without the fixture of the lint gate.
policySuite :: SuiteTarget
policySuite = SuiteTarget "infector-policy" "gates"

-- | The fast suites as Cabal names them on a command line.
listedTargets :: [String]
listedTargets = [Text.unpack (renderSuiteTarget suite) | suite <- fastSuites]

-- | Whether a stand-in cabal fails the build.
type StandInBuild :: Type
data StandInBuild = PassingBuild | FailingBuild

{- | A scratch repository root with the files that identify it, and a directory with a stand-in @cabal@, which the pair returns.
The stand-in appends each of its command lines to the file @invocations@ in that root and ends with status 0.
Given a failing build, it ends a command line that starts with @build@ with status 1 instead.
It runs nothing else and writes nowhere but that file.
-}
standInCabal :: FilePath -> StandInBuild -> IO (FilePath, FilePath)
standInCabal scratch buildEnding = do
    environment <- locateEnvironment
    let root = scratch </> "repository"
        tools = scratch </> "tools"
        stand = tools </> "cabal"
    createDirectoryIfMissing True (root </> "policy")
    createDirectoryIfMissing True tools
    copyTree (repositoryRoot environment </> "cabal.project") (root </> "cabal.project")
    copyTree (repositoryRoot environment </> packageDescription) (root </> packageDescription)
    ByteString.writeFile stand . encodeUtf8 . Text.unlines $
        [ "#!/bin/sh"
        , "printf '%s\\n' \"$*\" >> '" <> Text.pack (root </> "invocations") <> "'"
        , case buildEnding of
            PassingBuild -> ":"
            FailingBuild -> "if [ \"$1\" = build ]; then exit 1; fi"
        , "exit 0"
        ]
    setPermissions stand (setOwnerExecutable True (setOwnerReadable True emptyPermissions))
    pure (root, tools)

-- | The command lines that a stand-in cabal recorded in a scratch root, each as its words, or none when it never ran.
recordedInvocations :: FilePath -> IO [[String]]
recordedInvocations root = do
    let path = root </> "invocations"
    present <- doesFileExist path
    if present then map words . lines . Text.unpack . decodeUtf8Lenient <$> ByteString.readFile path else pure []

-- | What a stand-in scanner prints to the query of its version, and the JSON fixture and the status with which it answers the control and the scan.
type StandInScanner :: Type
data StandInScanner = StandInScanner Text (FilePath, Int) (FilePath, Int)

-- | The table @tools@ of a @mise.toml@ that pins the scanner to 2.7.1.
pinnedScanner :: Text
pinnedScanner = "[tools]\nghc = \"ref:9.14.1\"\nosv-scanner = \"2.7.1\"\n"

-- | The accepting fixture's freeze file, with three pins, a flag, and the one finding that the list ignores, relative to the fixtures of the advisory command.
acceptedFreeze :: FilePath
acceptedFreeze = "accepted" </> "ignored-base" </> "cabal.project.freeze"

-- | A synthetic freeze file with three pins and a flag, whose scan finds an advisory outside the list, relative to the fixtures of the advisory command.
unfixedFreeze :: FilePath
unfixedFreeze = "rejected" </> "unfixed-dependency" </> "cabal.project.freeze"

{- | A scratch repository root with the files that identify it, this @mise.toml@, and this freeze file, and a directory with a stand-in @osv-scanner@, which the pair returns.
The stand-in appends a line to the file @scanner-invocations@ in that root for each run, with the database's variable, a bar, and its arguments.
It answers @--version --offline@ with the version line, a run that names the rejecting fixture with the control's answer, and any other run with the scan's answer.
An answer prints a recorded JSON fixture and ends with its status, and the stand-in writes nowhere but that file.
Like the real scanner, it ends a scan with status 127 and prints nothing when the root holds no freeze file.
Before it answers, it ends any run that holds @scan@ without @--config /dev/null@ with status 97.
-}
standInScanner :: FilePath -> Text -> FilePath -> StandInScanner -> IO (FilePath, FilePath)
standInScanner scratch mise freeze (StandInScanner version (controlJson, controlStatus) (scanJson, scanStatus)) = do
    environment <- locateEnvironment
    let root = scratch </> "repository"
        tools = scratch </> "tools"
        stand = tools </> "osv-scanner"
        fixtures = repositoryRoot environment </> "policy" </> "fixtures" </> "advisories"
        quoted path = "'" <> Text.pack path <> "'"
    createDirectoryIfMissing True (root </> "policy")
    createDirectoryIfMissing True tools
    copyTree (repositoryRoot environment </> "cabal.project") (root </> "cabal.project")
    copyTree (repositoryRoot environment </> packageDescription) (root </> packageDescription)
    copyTree (fixtures </> freeze) (root </> "cabal.project.freeze")
    ByteString.writeFile (root </> "mise.toml") (encodeUtf8 mise)
    ByteString.writeFile stand . encodeUtf8 . Text.unlines $
        [ "#!/bin/sh"
        , "printf '%s|%s\\n' \"$OSV_SCANNER_LOCAL_DB_CACHE_DIRECTORY\" \"$*\" >> " <> quoted (root </> "scanner-invocations")
        , "case \" $* \" in *' scan '*) case \" $* \" in *' --config /dev/null '*) ;; *) exit 97 ;; esac ;; esac"
        , "case \"$*\" in"
        , "  '--version --offline') printf 'osv-scanner version: " <> version <> "\\n'; exit 0 ;;"
        , "  *known-advisory*) /bin/cat " <> quoted (fixtures </> "scans" </> controlJson) <> "; exit " <> Text.pack (show controlStatus) <> " ;;"
        , "esac"
        , "[ -f cabal.project.freeze ] || exit 127"
        , "/bin/cat " <> quoted (fixtures </> "scans" </> scanJson)
        , "exit " <> Text.pack (show scanStatus)
        ]
    setPermissions stand (setOwnerExecutable True (setOwnerReadable True emptyPermissions))
    pure (root, tools)

-- | The runs that a stand-in scanner recorded in a scratch root, each with the database's variable and its arguments, or none when it never ran.
scannerInvocations :: FilePath -> IO [(FilePath, [String])]
scannerInvocations root = do
    let path = root </> "scanner-invocations"
    present <- doesFileExist path
    if present then map record . lines . Text.unpack . decodeUtf8Lenient <$> ByteString.readFile path else pure []
  where
    record :: String -> (FilePath, [String])
    record line = let (variable, rest) = break (== '|') line in (variable, words (drop 1 rest))

-- | Asserts that every recorded run of the scanner passed @--offline@, the query of the version included.
assertOffline :: [(FilePath, [String])] -> Assertion
assertOffline invocations =
    for_ invocations $ \(_, arguments) ->
        unless ("--offline" `elem` arguments) . assertFailure $
            "the scanner ran without --offline: " <> unwords arguments

-- | Asserts that every recorded scan passed @--config /dev/null@, and that the query of the version passed no configuration.
assertEmptyConfiguration :: [(FilePath, [String])] -> Assertion
assertEmptyConfiguration invocations =
    for_ invocations $ \(_, arguments) ->
        unless (if "scan" `elem` arguments then ["--config", "/dev/null"] `isInfixOf` arguments else "--config" `notElem` arguments) . assertFailure $
            "the scanner ran with another configuration: " <> unwords arguments

-- | Asserts that every recorded run of the scanner named the directory @dist-newstyle/advisories@ below the scratch root as its database.
assertDatabaseBelow :: FilePath -> [(FilePath, [String])] -> Assertion
assertDatabaseBelow root invocations = do
    expected <- canonicalizePath (root </> "dist-newstyle" </> "advisories")
    recorded <- traverse (\(variable, _) -> if null variable then pure "" else canonicalizePath variable) invocations
    recorded @?= map (const expected) invocations

removedSource :: FilePath
removedSource = "policy" </> "src" </> "Infector" </> "Policy" </> "Removed.hs"

-- | Appends blank lines, which the formatters remove, to a file of the scratch repository and returns its earlier content.
appendBlankLines :: FilePath -> FilePath -> IO ByteString
appendBlankLines repository path = do
    original <- ByteString.readFile (repository </> path)
    ByteString.writeFile (repository </> path) (original <> "\n\n")
    pure original

-- | Every file below the fixture roots of the scratch repository with its content.
fixtureSnapshot :: FilePath -> IO [(FilePath, ByteString)]
fixtureSnapshot repository = concat <$> traverse (snapshot . (repository </>)) fixtureRoots
  where
    snapshot :: FilePath -> IO [(FilePath, ByteString)]
    snapshot path = do
        isDirectory <- doesDirectoryExist path
        if isDirectory
            then do
                entries <- sort <$> listDirectory path
                concat <$> traverse (snapshot . (path </>)) entries
            else (\content -> [(path, content)]) <$> ByteString.readFile path

-- | The report line of a gate that accepted its files.
acceptedLine :: Gate -> Text
acceptedLine gate = reportStandardOutput (reportResults [Ran (gateName gate) Accepted])

-- | The scanner's database variable with a synthetic value, which every run of the developer command inherits.
inheritedDatabase :: (String, String)
inheritedDatabase = ("OSV_SCANNER_LOCAL_DB_CACHE_DIRECTORY", "/work/inherited-database")

-- | The exit status and the separately captured streams of one run of the developer command.
type CommandRun :: Type
data CommandRun = CommandRun
    { runExitCode :: ExitCode
    , runStandardOutput :: Text
    , runStandardError :: Text
    }
    deriving stock (Show)

{- | Runs the developer command that cabal built for this suite in a directory, with standard input at its end.
Cabal puts the executable on the search path of the suite because the suite names it in @build-tool-depends@.
-}
runRepositoryGates :: FilePath -> [String] -> IO CommandRun
runRepositoryGates = runRepositoryGatesOn Nothing

{- | Runs the developer command as 'runRepositoryGates' does, and with this search path in place of the inherited one, when there is one.
The command takes its tool search path from its own search path, so a stand-in first on it replaces the real tool.
The command always inherits 'inheritedDatabase' as the scanner's database variable, never the value of the environment that runs the suite.
A stand-in scanner thus records the adapter's value or that synthetic one, and the adapter must replace it.
-}
runRepositoryGatesOn :: Maybe [FilePath] -> FilePath -> [String] -> IO CommandRun
runRepositoryGatesOn searchPath directory arguments = do
    found <- findExecutable "repository-gates"
    executable <- maybe (assertFailure "repository-gates is not on the search path; run this suite through cabal") pure found
    inherited <- filter ((/= fst inheritedDatabase) . fst) <$> getEnvironment
    let environment =
            Just
                ( inheritedDatabase
                    : maybe inherited (\directories -> ("PATH", intercalate ":" directories) : filter ((/= "PATH") . fst) inherited) searchPath
                )
    withScratch $ \capture -> do
        let outputPath = capture </> "stdout"
            errorPath = capture </> "stderr"
        exitCode <-
            withBinaryFile outputPath WriteMode $ \outputHandle ->
                withBinaryFile errorPath WriteMode $ \errorHandle ->
                    withCreateProcess
                        (proc executable arguments)
                            { cwd = Just directory
                            , env = environment
                            , std_in = CreatePipe
                            , std_out = UseHandle outputHandle
                            , std_err = UseHandle errorHandle
                            }
                        (\input _ _ process -> traverse_ hClose input >> waitForProcess process)
        CommandRun exitCode <$> readUtf8 outputPath <*> readUtf8 errorPath
  where
    readUtf8 :: FilePath -> IO Text
    readUtf8 path = decodeUtf8Lenient <$> ByteString.readFile path

type Stream :: Type
data Stream = StandardOutput | StandardError
    deriving stock (Show)

streamText :: Stream -> CommandRun -> Text
streamText StandardOutput = runStandardOutput
streamText StandardError = runStandardError

assertExit :: ExitCode -> CommandRun -> Assertion
assertExit expected run =
    unless (runExitCode run == expected) . assertFailure $
        "expected exit status " <> show expected <> "; " <> describe run

assertStream :: Stream -> Text -> CommandRun -> Assertion
assertStream stream expected run =
    unless (streamText stream run == expected) . assertFailure $
        "expected " <> show stream <> " to be " <> show expected <> "; " <> describe run

assertContains :: Stream -> [Text] -> CommandRun -> Assertion
assertContains stream fragments run =
    for_ fragments $ \fragment ->
        unless (fragment `Text.isInfixOf` streamText stream run) . assertFailure $
            show stream <> " does not contain " <> show fragment <> "; " <> describe run

describe :: CommandRun -> String
describe run =
    "the command exited with "
        <> show (runExitCode run)
        <> "\nstandard output:\n"
        <> Text.unpack (runStandardOutput run)
        <> "\nstandard error:\n"
        <> Text.unpack (runStandardError run)
