{-# LANGUAGE OverloadedStrings #-}

-- | The required task of @mise.toml@, run with stand-ins for its tools and compared with the gates that it restates.
module RequiredTaskTests (requiredTaskTests) where

import Control.Monad (when)
import Data.Bifunctor (bimap)
import Data.ByteString qualified as ByteString
import Data.Either (isRight)
import Data.Foldable (fold, for_)
import Data.Kind (Type)
import Data.List (nub, sort, (\\))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Traversable (for)
import Harness (assembleRepository, locateEnvironment, withScratch)
import Infector.Policy.Gate (Check (RunTool), Environment (Environment, repositoryRoot), Executable (executableName), Gate (gateDefaultTargets, gateName), GateName (gateNameText), Invocation (invocationArguments, invocationExecutable), plan)
import Infector.Policy.Gates (corePurity, formatCabal, formatHaskell, gates, lint, workflowSecurity, workflowSyntax)
import Infector.Policy.Run (discover)
import System.Directory (canonicalizePath, createDirectory, createDirectoryIfMissing, emptyPermissions, setOwnerExecutable, setOwnerReadable, setPermissions)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Process (CreateProcess (cwd, env), proc, readCreateProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

requiredTaskTests :: TestTree
requiredTaskTests =
    testGroup
        "required task"
        [ testCase "starts each run that the six gates plan, also over files that separate the selection rules" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            script <- requiredScript environment
            repository <- canonicalizePath =<< assembleRepository environment scratch
            for_ filesThatSeparateTheSelectionRules $ \file ->
                createDirectoryIfMissing True (takeDirectory (repository </> file)) *> ByteString.writeFile (repository </> file) ""
            expected <- either assertFailure pure =<< gateRuns (Environment repository [])
            started <- taskRuns scratch repository script [(tool, 0) | tool <- toolsOf expected]
            fmap (map commandOf) started @?= Right (map commandOf expected)
            [(tool, take 5 (files \\ others), take 5 (others \\ files)) | ((tool, _, files), (_, _, others)) <- zip (fold started) expected, files /= others] @?= []
        , testCase "ends in failure when any one of its tools fails" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            script <- requiredScript environment
            repository <- canonicalizePath =<< assembleRepository environment scratch
            tools <- toolsOf <$> (either assertFailure pure =<< gateRuns (Environment repository []))
            ended <- for tools $ \failing -> do
                createDirectory (scratch </> failing)
                taskRuns (scratch </> failing) repository script [(tool, fromEnum (tool == failing)) | tool <- tools]
            [failing | (failing, Right _) <- zip tools ended] @?= []
        , testCase "runs the core campaign only in local release verification and propagates failure" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            configuration <- decodeUtf8Lenient <$> ByteString.readFile (repositoryRoot environment </> "mise.toml")
            Text.count "test:core-mutations" configuration @?= 2
            Text.count "{ task = \"test:core-mutations\" }" (taskTable "check:local" configuration) @?= 1
            script <- case Text.splitOn "'''" (taskTable "test:core-mutations" configuration) of
                [before, commands, after] | "run =" `Text.isSuffixOf` Text.strip before && Text.null (Text.strip after) -> pure (Text.unpack commands)
                _ -> assertFailure "expected one literal script for the core campaign"
            repository <- canonicalizePath =<< assembleRepository environment scratch
            started <- taskCommands scratch repository script [("cabal", 0)]
            started @?= Right [words "cabal run -v0 --builddir=dist-newstyle/core-campaign infector:exe:infector -- run --mutate-package infector --suite infector:test:infector-test --jobs 2 --min-score 73 --report json=dist-infector/core.json"]
            let refused = scratch </> "refused"
            createDirectory refused
            failed <- taskCommands refused repository script [("cabal", 7)]
            isRight failed @?= False
        , testCase "reads the script of a required task that holds no other command, key, or quotation" $ do
            environment <- locateEnvironment
            configuration <- decodeUtf8Lenient <$> ByteString.readFile (repositoryRoot environment </> "mise.toml")
            map
                (\edit -> isRight (scriptOf (edit configuration)))
                [ id
                , Text.replace "[tasks.\"check:ci\"]" "[tasks.\"check:ci-extra\"]"
                , Text.replace "''',\n" "''',\n  \"zizmor .github\",\n"
                , Text.replace "run = [\n  '''" "shell = \"bash -c\"\nrun = [\n  '''"
                , Text.replace "'''" "\"\"\""
                ]
                @?= [True, False, False, False, False]
        , testCase "counts every gate as one that the required task restates or as one that the compiled command alone runs" $
            sort (map (gateNameText . gateName) restated <> gatesThatTheCompiledCommandAloneRuns) @?= sort (map (gateNameText . gateName) gates)
        ]
  where
    toolsOf :: [Run] -> [String]
    toolsOf runs = nub [tool | (tool, _, _) <- runs]

    commandOf :: Run -> (String, [String])
    commandOf (tool, arguments, _) = (tool, arguments)

    gatesThatTheCompiledCommandAloneRuns :: [Text]
    gatesThatTheCompiledCommandAloneRuns = ["ghc-free-components", "listed-test-suites", "warnings", "guarded-ignores"]

    filesThatSeparateTheSelectionRules :: [FilePath]
    filesThatSeparateTheSelectionRules =
        [ ".github/workflows/long-extension.yaml"
        , "policy/src/Infector/Core/OutsideTheProduct.hs"
        , "infector/unlisted/Source.hs"
        , "infector/unlisted/description.cabal"
        ]

-- | One run of a tool: its name, its arguments before the separator @--@, and its files in ascending order.
type Run :: Type
type Run = (String, [String], [FilePath])

-- | The six gates that the required task restates.
restated :: [Gate]
restated = [formatHaskell, formatCabal, lint, corePurity, workflowSyntax, workflowSecurity]

-- | The runs that the six gates plan over their default targets in a repository, in ascending order, or the refusal of a gate.
gateRuns :: Environment -> IO (Either String [Run])
gateRuns environment = fmap (sort . concat) . sequenceA <$> traverse runsOf restated
  where
    runsOf :: Gate -> IO (Either String [Run])
    runsOf gate = do
        discoveries <- traverse (discover environment) (gateDefaultTargets gate)
        pure (bimap show (\checks -> [run (executableName (invocationExecutable invocation) : invocationArguments invocation) | RunTool invocation <- checks]) (plan environment gate discoveries))

-- | The run of a command line, whose first word names the tool.
run :: [String] -> Run
run commandLine = case break (== "--") (drop 1 commandLine) of
    (arguments, files) -> (concat (take 1 commandLine), arguments, sort (drop 1 files))

-- | The script of the required task in the @mise.toml@ of a checkout.
requiredScript :: Environment -> IO String
requiredScript environment = either assertFailure pure . scriptOf . decodeUtf8Lenient =<< ByteString.readFile (repositoryRoot environment </> "mise.toml")

-- | The lines of one named task before the next table begins.
taskTable :: Text -> Text -> Text
taskTable name = Text.unlines . takeWhile (not . Text.isPrefixOf "[") . drop 1 . dropWhile (/= heading) . Text.lines
  where
    heading :: Text
    heading = "[tasks.\"" <> name <> "\"]"

{- | The script of the task @check:ci@ in the text of a @mise.toml@, or the table of a task in a form that the cases can't run.
The form that they run holds a description and a list of one literal string before references to other tasks.
A second command, another key, or another quotation would start runs that the comparison never reaches.
-}
scriptOf :: Text -> Either String String
scriptOf configuration = case Text.splitOn "'''" table of
    [before, script, after] | all known (Text.lines before <> Text.lines after) -> Right (Text.unpack script)
    _ -> Left ("the task check:ci holds another command, another key, or no single literal script:\n" <> Text.unpack table)
  where
    table :: Text
    table = taskTable "check:ci" configuration

    known :: Text -> Bool
    known line = Text.strip line `elem` ["", "run = [", ",", "]"] || any (`Text.isPrefixOf` Text.strip line) ["description = ", "{ task = "]

{- | The runs that a script starts in a repository, in ascending order, or its status and its standard error when it fails.
Git tracks every file of the repository, and a stand-in replaces each of these tools, records its command line, and ends with its given status.
The script finds the stand-ins and the utilities of @\/usr\/bin@ and @\/bin@ alone, so a run of any other tool ends it in failure.
It inherits the temporary directory alone, so the shell names its working directory itself and no variable of the host selects a branch.
A list of files beyond the limit of @xargs@ would split one run of the script in two.
-}
taskRuns :: FilePath -> FilePath -> String -> [(String, Int)] -> IO (Either String [Run])
taskRuns scratch repository script tools = fmap (sort . map run) <$> taskCommands scratch repository script tools

-- | Preserve all arguments in invocation order, including the arguments of a command that Cabal starts.
taskCommands :: FilePath -> FilePath -> String -> [(String, Int)] -> IO (Either String [[String]])
taskCommands scratch repository script tools = do
    createDirectory standIns
    ByteString.writeFile recorded ""
    for_ tools $ \(tool, ending) -> do
        when (takeFileName tool /= tool) (assertFailure ("the tool " <> tool <> " names a path, not a command"))
        ByteString.writeFile (standIns </> tool) (encodeUtf8 ("#!/bin/sh\n{ printf '%s\\n' \"${0##*/}\" \"$@\"; echo; } >> '" <> Text.pack recorded <> "'\nexit " <> Text.pack (show ending) <> "\n"))
        setPermissions (standIns </> tool) (setOwnerExecutable True (setOwnerReadable True emptyPermissions))
    temporary <- lookupEnv "TMPDIR"
    let variables :: [(String, String)]
        variables = [("PATH", standIns <> ":/usr/bin:/bin"), ("GIT_CONFIG_GLOBAL", "/dev/null"), ("GIT_CONFIG_NOSYSTEM", "1")] <> [("TMPDIR", directory) | Just directory <- [temporary]]
        inRepository :: String -> IO (ExitCode, String, String)
        inRepository commands = readCreateProcessWithExitCode (proc "/bin/sh" ["-c", commands]){cwd = Just repository, env = Just variables} ""
    (tracked, _, refusal) <- inRepository "git init --quiet && git add --all --force"
    when (tracked /= ExitSuccess) (assertFailure ("git could not track the files of the scratch repository: " <> refusal))
    (status, _, errors) <- inRepository script
    commandLines <- map (map Text.unpack . Text.lines) . Text.splitOn "\n\n" . decodeUtf8Lenient <$> ByteString.readFile recorded
    pure (if status == ExitSuccess then Right (filter (not . null) commandLines) else Left (show status <> ": " <> errors))
  where
    standIns :: FilePath
    standIns = scratch </> "tools"

    recorded :: FilePath
    recorded = scratch </> "runs"
