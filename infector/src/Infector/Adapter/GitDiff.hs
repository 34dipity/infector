module Infector.Adapter.GitDiff (changedLines, resolveCommit) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Infector.Adapter.Supervisor (Ending (KilledAtOnce), Supervisor, diagnosedText)
import Infector.Core.CampaignProgram (GitCommit (GitCommit))
import Infector.Core.Pipeline (changedRanges, everyLine)
import Infector.Protocol.MutantIdentity (SourcePath, renderSourcePath)
import System.Exit (ExitCode (ExitSuccess))
import System.Process (CreateProcess (cwd), proc)

{- | Runs @git@ with literal pathspecs in the root as a supervised child, and gives its exit code and its standard output.
The end of a failed command's standard error reaches the user, as 'diagnosedText' says.
-}
gitAt :: Supervisor -> FilePath -> [String] -> IO (ExitCode, String)
gitAt supervisor root arguments = diagnosedText supervisor KilledAtOnce ((proc "git" ("--literal-pathspecs" : arguments)){cwd = Just root})

resolveCommit :: Supervisor -> FilePath -> String -> IO (Maybe GitCommit)
resolveCommit supervisor root reference = do
    (status, output) <- gitAt supervisor root ["rev-parse", "--verify", "--end-of-options", reference <> "^{commit}"]
    pure $ case (status, lines output) of
        (ExitSuccess, [commit]) -> Just (GitCommit commit)
        _ -> Nothing

changedLines :: Supervisor -> FilePath -> GitCommit -> [SourcePath] -> IO (Map SourcePath [(Int, Int)])
changedLines supervisor root (GitCommit commit) paths = Map.fromList <$> traverse rangesFor paths
  where
    checked arguments = do
        (status, output) <- gitAt supervisor root arguments
        if status == ExitSuccess then pure output else ioError (userError "could not read Git changes")
    rangesFor path = do
        let file = Text.unpack (renderSourcePath path)
        untracked <- checked ["ls-files", "--others", "--exclude-standard", "-z", "--", file]
        ranges <-
            if null untracked
                then do
                    patch <- checked ["diff", "--text", "--no-renames", "--no-color", "--no-ext-diff", "--no-textconv", "--unified=0", "--inter-hunk-context=0", commit, "--", file]
                    either (const (ioError (userError "invalid Git hunk header"))) pure (changedRanges patch)
                else pure everyLine
        pure (path, ranges)
