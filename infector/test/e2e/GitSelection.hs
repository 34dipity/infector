{-# LANGUAGE OverloadedStrings #-}

module GitSelection (gitSelectionTests) where

import BoundaryCampaign (withEligibility)
import CapturedRun (CapturedRun (runExitCode, runStandardError), describeRun)
import Data.ByteString.Char8 qualified as Bytes
import Data.Text qualified as Text
import NativeReport (Mutant (mutantOriginal, mutantReplacement))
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
                let runs = project </> "dist-infector/infector/runs"
                before <- listDirectory runs
                Bytes.writeFile (project </> "eligibility.cabal") "invalid package\n"
                rejectUnknown
                assertEqual "a rejected revision preserves the previous run" before =<< listDirectory runs
        ]
