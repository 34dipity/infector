{-# LANGUAGE OverloadedStrings #-}

module GitSelection (gitSelectionTests) where

import BoundaryCampaign (withEligibility)
import CapturedRun (CapturedRun (runExitCode, runStandardError), describeRun)
import Data.ByteString.Char8 qualified as Bytes
import Data.Text qualified as Text
import NativeReport (Mutant (mutantId, mutantOriginal, mutantReplacement, mutantRuns, mutantStatus), MutantStatus (Ignored, Killed))
import System.Directory (doesDirectoryExist, listDirectory, makeAbsolute)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath ((</>))
import System.Process (callProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

gitSelectionTests :: TestTree
gitSelectionTests =
    testGroup
        "Git line selection"
        [ testCase "selects working tree lines changed since a commit" $
            withEligibility $ \project run -> do
                let source = project </> "src/Eligibility.hs"
                    git args = callProcess "git" (["-C", project] <> args)
                bundle <- makeAbsolute ("fixtures" </> "e2e" </> "changed-lines.bundle")
                git ["init", "--quiet", "--object-format=sha1"]
                git ["fetch", "--quiet", bundle, "HEAD"]
                git ["reset", "--mixed", "--quiet", "FETCH_HEAD"]
                git ["restore", "--", "src/Eligibility.hs"]
                let rejectUnknown = do
                        (invalid, _) <- run ["--since", "missing-commit"]
                        assertBool (describeRun invalid) (runExitCode invalid == ExitFailure 64 && Text.isInfixOf "missing-commit" (runStandardError invalid))
                rejectUnknown
                assertEqual "a rejected revision creates no build directory" False =<< doesDirectoryExist (project </> "dist-infector")
                (clean, empty) <- run ["--since", "HEAD"]
                assertEqual (describeRun clean) (ExitSuccess, []) (runExitCode clean, map mutantOriginal empty)
                assertBool (describeRun clean) ("0 mutants selected" `Text.isInfixOf` runStandardError clean)
                original <- Bytes.readFile source
                Bytes.writeFile source (Bytes.unlines [if Bytes.isPrefixOf "eligible age " line then line <> " " else line | line <- Bytes.lines original])
                git ["add", "src/Eligibility.hs"]
                (changed, selected) <- run ["--since=HEAD"]
                assertEqual (describeRun changed) (ExitFailure 1, [(">=", ">"), (">=", "<")]) (runExitCode changed, [(mutantOriginal m, mutantReplacement m) | m <- selected])
                -- The selection is no input, so a full campaign takes the two records, and a repeated selection runs no mutant.
                let journalLines result = filter (\line -> any (`Text.isPrefixOf` line) ["infector: the journal", "infector: these", "infector: the executable", "infector: ["]) (Text.lines (runStandardError result))
                (full, _) <- run []
                assertBool (describeRun full) (take 1 (map (Text.take 39) (journalLines full)) == ["infector: the journal decides 2 of the "])
                assertBool (describeRun full) (not (any (\line -> any (`Text.isPrefixOf` line) ["infector: these", "infector: the executable"]) (journalLines full)))
                (again, _) <- run ["--since=HEAD"]
                assertEqual (describeRun again) ["infector: the journal decides 2 of the 2 mutants to measure"] (journalLines again)
                -- Adding just the directive changes no expression and leaves the match outside the selection.
                let annotated suffix =
                        Bytes.unlines $
                            concat
                                [ if Bytes.isPrefixOf "eligible age " line
                                    then ["-- infector:ignore-next [comparison-boundary] The caller rules out ties.", line <> suffix]
                                    else [line]
                                | line <- Bytes.lines original
                                ]
                Bytes.writeFile source (annotated "")
                (commentOnly, outside) <- run ["--since=HEAD"]
                assertEqual (describeRun commentOnly) (ExitSuccess, []) (runExitCode commentOnly, outside)
                assertBool (describeRun commentOnly) (not (Text.isInfixOf "stale" (runStandardError commentOnly)))
                Bytes.writeFile source (annotated " ")
                (inside, pair) <- run ["--since=HEAD", "--jobs=2"]
                assertEqual (describeRun inside) (ExitSuccess, [(">", Ignored), ("<", Killed)]) (runExitCode inside, [(mutantReplacement m, mutantStatus m) | m <- pair])
                let wanted = [mutantId m | m <- pair, mutantStatus m == Ignored]
                (single, ignored) <- run (["--mutant"] <> map Text.unpack wanted)
                assertEqual (describeRun single) (ExitSuccess, wanted, [Ignored]) (runExitCode single, map mutantId ignored, map mutantStatus ignored)
                assertBool (describeRun single) (all (null . mutantRuns) ignored && not (Text.isInfixOf "twice without a mutation" (runStandardError single)))
                assertBool (describeRun single) (Text.isInfixOf "The caller rules out ties." (runStandardError single))
                let runs = project </> "dist-infector/infector/runs"
                before <- listDirectory runs
                Bytes.writeFile (project </> "eligibility.cabal") "invalid package\n"
                rejectUnknown
                assertEqual "a rejected revision preserves the previous run" before =<< listDirectory runs
        ]
