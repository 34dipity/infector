{-# LANGUAGE OverloadedStrings #-}

{- | The contract of the campaign interpreter's two requests for Git, with the real Git in a fresh repository of a temporary tree.
They're the requests of @--since@: the commit of a reference, and the lines of the working tree that differ from that commit.
The interpreter's Git inherits the environment of the suite's process, so the case first detaches that environment as 'detachGit' says.
-}
module InterpreterGitContract (interpreterGitTests) where

import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Infector.Core.CampaignProgram (Step (ReadChangedLines, ResolveGitCommit))
import Infector.Protocol.MutantIdentity (SourcePath, parseSourcePath)
import InterpreterTree (answer, answered, withBase)
import ProcessLock (exclusively)
import System.Directory (createDirectoryIfMissing)
import System.Environment (setEnv, unsetEnv)
import System.FilePath ((</>))
import System.Process (callProcess, readProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

interpreterGitTests :: TestTree
interpreterGitTests =
    testGroup
        "Git"
        [ testCase "reads for a branch behind its base the lines that the base alone changed beside the branch's own from the base's tip, and the branch's own alone from the merge base" branchBehindBase
        ]

{- | A repository whose branch @topic@ forked from @base@ and then changed line 4 of @src/Changed.hs@.
After the fork, @base@ changed line 7 of that file and line 4 of @src/Untouched.hs@, and the working tree holds @topic@.
From the tip of @base@, the lines that differ are the branch's line and both lines that @base@ alone changed, whose old text the working tree still holds.
From the merge base, which @git merge-base@ names, they're the branch's line alone.
-}
branchBehindBase :: Assertion
branchBehindBase = exclusively . withBase $ \base -> do
    detachGit
    let repository = base </> "project"
        git :: [String] -> IO ()
        git arguments = callProcess "git" (["-C", repository] <> arguments)
        commit :: String -> IO ()
        commit message = git ["-c", "user.name=contract", "-c", "user.email=contract@example.invalid", "commit", "--quiet", "--all", "--message", message]
        write :: FilePath -> [String] -> IO ()
        write name = writeFile (repository </> name) . unlines
    createDirectoryIfMissing True (repository </> "src")
    git ["init", "--quiet", "--initial-branch=base"]
    write "src/Changed.hs" (changedModule 1 1)
    write "src/Untouched.hs" (untouchedModule 1)
    git ["add", "--", "src"]
    commit "the fork point"
    git ["switch", "--quiet", "--create", "topic"]
    write "src/Changed.hs" (changedModule 2 1)
    commit "the branch's change"
    git ["switch", "--quiet", "base"]
    write "src/Changed.hs" (changedModule 1 2)
    write "src/Untouched.hs" (untouchedModule 2)
    commit "the base's changes after the fork"
    git ["switch", "--quiet", "topic"]
    mergeBase <- concat . lines <$> readProcess "git" ["-C", repository, "merge-base", "base", "HEAD"] ""
    changed <- sourcePath "src/Changed.hs"
    untouched <- sourcePath "src/Untouched.hs"
    let differingFrom :: String -> IO (Map SourcePath [(Int, Int)])
        differingFrom reference = do
            resolved <- answered =<< answer (ResolveGitCommit repository reference id)
            commitOf <- maybe (assertFailure ("expected Git to resolve " <> reference)) pure resolved
            answered =<< answer (ReadChangedLines repository commitOf [changed, untouched] id)
    fromTip <- differingFrom "base"
    fromMergeBase <- differingFrom mergeBase
    (fromTip, fromMergeBase)
        @?= ( Map.fromList [(changed, [(4, 4), (7, 7)]), (untouched, [(4, 4)])]
            , Map.fromList [(changed, [(4, 4)]), (untouched, [])]
            )

-- | The lines of @src/Changed.hs@, whose line 4 holds the first value and whose line 7 holds the second.
changedModule :: Int -> Int -> [String]
changedModule branchValue baseValue = ["module Changed where", "", "branchLine :: Int", "branchLine = " <> show branchValue, "", "baseLine :: Int", "baseLine = " <> show baseValue]

-- | The lines of @src/Untouched.hs@, whose line 4 holds the value.
untouchedModule :: Int -> [String]
untouchedModule value = ["module Untouched where", "", "baseOnly :: Int", "baseOnly = " <> show value]

-- | The source path of this text, which must be relative to the project.
sourcePath :: Text -> IO SourcePath
sourcePath text = either (\rejection -> assertFailure ("expected a source path, but got " <> show rejection)) pure (parseSourcePath text)

{- | Detaches every Git that this process starts from the repository of a hook and from the configuration of the user and of the system.
A hook of Git exports its repository in variables, and a Git that inherits them reads that repository from any directory.
A configuration may sign a commit, run hooks, or start a monitor of the tree that outlives the case.
The environment stays as this action leaves it, and no other case of the suite reads these variables.
-}
detachGit :: IO ()
detachGit = do
    exported <- lines <$> readProcess "git" ["rev-parse", "--local-env-vars"] ""
    traverse_ unsetEnv exported
    setEnv "GIT_CONFIG_GLOBAL" "/dev/null"
    setEnv "GIT_CONFIG_NOSYSTEM" "1"
