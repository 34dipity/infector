{-# LANGUAGE OverloadedStrings #-}

-- | The requests of the campaign program and the fixed line of each request.
module CampaignProgramTests (campaignProgramTests) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Typeable (typeOf)
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Core.CampaignProgram (
    ScheduledRun (ScheduledRun),
    Step (
        AppendDurably,
        AwaitRun,
        CanonicalPath,
        CanonicalWorkingDirectory,
        CapturedBytes,
        DirectoriesIn,
        DirectoryEntries,
        EnvironmentEntries,
        ExecutablePath,
        ExistingRegularFiles,
        InterfaceUsesManifest,
        MakeDirectories,
        MakeNewDirectory,
        MonotonicNanoseconds,
        RandomBytes,
        ReadFileBytes,
        ReadInterfaceEvidence,
        ReadProjectCompiler,
        RefreshCabalRegistration,
        RegularFilesBelow,
        RegularFilesIn,
        RegularFilesInSubtrees,
        RemoveRuns,
        RemoveTemporary,
        RunCabal,
        RunSuite,
        RunWithDeadline,
        WriteFileAtomically,
        WriteFileDurably,
        WriteProgress
    ),
    SuiteOutputPaths (SuiteOutputPaths, suiteStandardError, suiteStandardOutput),
    abortLine,
    temporaryPath,
 )
import Infector.Core.CaptureProtocol (RunId (RunId))
import Infector.Core.SuiteRun (SuiteRun (SuiteRun))
import Infector.Protocol.Digest (parseDigest)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

campaignProgramTests :: TestTree
campaignProgramTests =
    testGroup
        "campaign program"
        [ testCase "names a fixed line for every request, with its path through inert text" $ do
            run <- either (assertFailure . show) (pure . RunId) (parseDigest "0123456789abcdef")
            [abortLine step | (step, _) <- requests run] @?= [line | (_, line) <- requests run]
        , testCase "gives each time of a request in the unit of its type" $
            (show (typeOf (MonotonicNanoseconds @())), show (typeOf (RunWithDeadline @())), show (typeOf (ScheduledRun @())))
                @?= ("(Nanoseconds -> ()) -> Step ()", "Microseconds -> SuiteRun -> SuiteOutputPaths -> (Waited (Maybe DeadlineRunEnding) -> ()) -> Step ()", "Microseconds -> SuiteRun -> SuiteOutputPaths -> (Nanoseconds -> Nanoseconds -> Waited (Maybe DeadlineRunEnding) -> ()) -> ScheduledRun ()")
        , testCase "places the temporary file of a durable write beside the file, its name between a full stop and .tmp" $
            map temporaryPath ["/work/layout/dist-infector/infector/journal.jsonl", "journal.jsonl", "/journal.jsonl"]
                @?= ["/work/layout/dist-infector/infector/.journal.jsonl.tmp", ".journal.jsonl.tmp", "/.journal.jsonl.tmp"]
        ]
  where
    -- One request of each kind, with the line that a failure outside its answer gives.
    requests :: RunId -> [(Step (), Text)]
    requests run =
        [ (CanonicalWorkingDirectory (const ()), "infector: can't resolve the working directory")
        , (RegularFilesIn "/work/layout" (const ()), "infector: can't list the regular files in /work/layout")
        , (RegularFilesIn "/work/a\nb" (const ()), "infector: can't list the regular files in /work/a<U+000A>b")
        , (ReadFileBytes "/work/layout/layout.cabal" (const ()), "infector: can't read the file /work/layout/layout.cabal")
        , (InterfaceUsesManifest "/toolchain/ghc" "/work/Layout.hi.infector.json" "{}" (const ()), "infector: can't verify the compiler interface for /work/Layout.hi.infector.json")
        , (ReadInterfaceEvidence "/toolchain/ghc" "/work/Layout.dyn_hi" Nothing (const ()), "infector: can't read the compiler interface /work/Layout.dyn_hi")
        , (ReadProjectCompiler "/work" (const ()), "infector: can't find the compiler selected by Cabal")
        , (ExistingRegularFiles "/work/layout" ["src/Layout.hs"] (const ()), "infector: can't check which source files exist below /work/layout")
        , (CanonicalPath "/work/layout/src/Layout.hs" (const ()), "infector: can't resolve the canonical path of /work/layout/src/Layout.hs")
        , (EnvironmentEntries (const ()), "infector: can't read the environment")
        , (RandomBytes 16 (const ()), "infector: can't get random bytes")
        , (ExecutablePath (const ()), "infector: can't find the path of the infector executable")
        , (MakeDirectories ["/work/a", "/work/b"] (), "infector: can't make the directories /work/a, /work/b")
        , (MakeNewDirectory "/work/run" (const ()), "infector: can't make the directory /work/run")
        , (RemoveRuns "/work/runs" [run] (), "infector: can't remove the earlier runs in /work/runs")
        , (WriteFileAtomically "/work/report.json" "{}" (const ()), "infector: can't write the file /work/report.json")
        , (WriteFileDurably "/work/journal.jsonl" "{}\n" (const ()), "infector: can't write the file /work/journal.jsonl")
        , (RemoveTemporary "/work/journal.jsonl" (), "infector: can't remove the temporary file of /work/journal.jsonl")
        , (AppendDurably "/work/journal.jsonl" "{}\n" (const ()), "infector: can't append to the file /work/journal.jsonl")
        , (RunCabal ["test"] Map.empty "/work/layout" (const ()), "infector: can't run cabal")
        , (DirectoryEntries "/work/run/captures" (const ()), "infector: can't list /work/run/captures")
        , (DirectoriesIn "/work/runs" (const ()), "infector: can't list the directories in /work/runs")
        , (RegularFilesBelow "/work/layout/dist-infector/build" (const ()), "infector: can't walk /work/layout/dist-infector/build")
        , (RegularFilesInSubtrees "/work/build" mempty (const ()), "infector: can't walk /work/build")
        , (RefreshCabalRegistration "/work/dist" "ghc" (UnitId "example") "/work/dist/build/example" (), "infector: can't refresh the Cabal registration for /work/dist/build/example")
        , (RunSuite (suiteAt "/work/layout/layout-test") outputs (const ()), "infector: can't run the suite /work/layout/layout-test")
        , (MonotonicNanoseconds (const ()), "infector: can't read the monotonic clock")
        , (RunWithDeadline 5000000 (suiteAt "/work/layout/layout-test") outputs (const ()), "infector: can't run the suite /work/layout/layout-test")
        , (AwaitRun (ScheduledRun 5000000 (suiteAt "/work/suite") outputs (\_ _ _ -> ()) :| []), "infector: can't run suites concurrently")
        , (RunSuite (suiteAt "/work/a\nb") outputs (const ()), "infector: can't run the suite /work/a<U+000A>b")
        , (CapturedBytes outputs (const ()), "infector: can't read the sizes of /work/run/baseline/1.stdout and /work/run/baseline/1.stderr")
        , (CapturedBytes SuiteOutputPaths{suiteStandardOutput = "/a\nb.stdout", suiteStandardError = "/a\nb.stderr"} (const ()), "infector: can't read the sizes of /a<U+000A>b.stdout and /a<U+000A>b.stderr")
        , (WriteProgress ["infector: checking the build's mutants"] (), "infector: can't write to standard error")
        ]

    suiteAt :: FilePath -> SuiteRun
    suiteAt executable = SuiteRun executable [] "/work/layout" Map.empty "/work/run/baseline/1"

    outputs :: SuiteOutputPaths
    outputs = SuiteOutputPaths{suiteStandardOutput = "/work/run/baseline/1.stdout", suiteStandardError = "/work/run/baseline/1.stderr"}
