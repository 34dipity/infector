{-# LANGUAGE OverloadedStrings #-}

-- | The repository's gates, each defined once for the developer command and the policy tests.
module Infector.Policy.Gates (
    gates,
    packageGates,
    repairs,
    formatHaskell,
    formatCabal,
    lint,
    corePurity,
    ghcFreeComponents,
    listedTestSuites,
    warnings,
    workflowSyntax,
    workflowSecurity,
    guardedIgnores,
    commitMessage,
    fixtureRoots,
    belowFixtureRoot,
    buildOutputDirectories,
    outsidePackageRule,
) where

import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (mapMaybe)
import Infector.Policy.CommitMessage (commitMessageDiagnostic)
import Infector.Policy.CompilerDiagnostics (buildOutputDiagnostic)
import Infector.Policy.Gate (
    Attribution (CheckedFile, ToolNamesFiles),
    Check (DecideFile, DecideProject, RunTool, RunToolAndDecide),
    Diagnostic,
    Environment (repositoryRoot),
    Executable (Executable),
    Gate (Gate, gateChecks, gateCovers, gateDefaultTargets, gateName, gateRepairInvocations, gateScope),
    GateName (GateName),
    Invocation (Invocation),
    Scope (ReceivedFiles, WholeProject),
    Target (Target, targetPath),
    holds,
 )
import Infector.Policy.GhcFreeComponents (ghcFreeDiagnostic)
import Infector.Policy.GuardedIgnores (configurationBytesDiagnostic, lintConfigurationDiagnostic)
import Infector.Policy.Suites (fastSuites, localImports, projectPackages, slowSuites, suiteListDiagnostic)
import System.FilePath (equalFilePath, normalise, splitDirectories, takeDirectory, takeExtension, takeFileName, (</>))

-- | Every gate, in the order the developer command runs them.
gates :: [Gate]
gates = [formatHaskell, formatCabal, lint, corePurity] <> packageGates <> [warnings, workflowSyntax, workflowSecurity, guardedIgnores]

-- | The gates that read the Cabal package and project descriptions.
packageGates :: [Gate]
packageGates = [ghcFreeComponents, listedTestSuites]

{- | The repair of every gate whose defects a tool repairs, in the order of the gate list.
Each is its gate with the repair in place of the check, and it never rewrites a file below a fixture root.
-}
repairs :: [Gate]
repairs = mapMaybe repairing gates
  where
    repairing :: Gate -> Maybe Gate
    repairing gate = (\repair -> gate{gateChecks = runningTools (outsideFixtureRoots repair)}) <$> gateRepairInvocations gate

    outsideFixtureRoots :: (Environment -> NonEmpty FilePath -> [Invocation]) -> Environment -> NonEmpty FilePath -> [Invocation]
    outsideFixtureRoots repair environment files =
        maybe [] (repair environment) (nonEmpty (NonEmpty.filter (not . belowFixtureRoot) files))

-- | The checks that run the tools of these invocations.
runningTools :: (Environment -> NonEmpty FilePath -> [Invocation]) -> Environment -> NonEmpty FilePath -> [Check]
runningTools invocations environment files = map RunTool (invocations environment files)

-- | Fourmolu in check mode over Haskell sources, which its in-place mode repairs.
formatHaskell :: Gate
formatHaskell =
    Gate
        { gateName = GateName "format-haskell"
        , gateDefaultTargets = haskellSources <> scriptsOutsidePackages
        , gateScope = ReceivedFiles
        , gateCovers = const isHaskellSource
        , gateChecks = runningTools (fourmolu "check")
        , gateRepairInvocations = Just (fourmolu "inplace")
        }

-- | cabal-gild in check mode over package descriptions, which its format mode repairs.
formatCabal :: Gate
formatCabal =
    Gate
        { gateName = GateName "format-cabal"
        , gateDefaultTargets =
            [ Target "policy/infector-policy.cabal"
            , Target "infector/infector.cabal"
            , Target "infector/plugin/infector-plugin.cabal"
            ]
        , gateScope = ReceivedFiles
        , gateCovers = const (\path -> takeExtension path == ".cabal")
        , gateChecks = runningTools (cabalGild "check")
        , gateRepairInvocations = Just (cabalGild "format")
        }

-- | Fourmolu in one of its modes with the repository configuration.
fourmolu :: String -> Environment -> NonEmpty FilePath -> [Invocation]
fourmolu mode environment sources =
    [ Invocation
        (Executable "fourmolu")
        (["--mode", mode, "--config", repositoryRoot environment </> "fourmolu.yaml", "--"] <> toList sources)
        (repositoryRoot environment)
        ToolNamesFiles
    ]

-- | cabal-gild in one of its modes, one file per run because its report names no file.
cabalGild :: String -> Environment -> NonEmpty FilePath -> [Invocation]
cabalGild mode environment descriptions =
    [ Invocation
        (Executable "cabal-gild")
        ["--mode=" <> mode, "--", description]
        (repositoryRoot environment)
        (CheckedFile description)
    | description <- toList descriptions
    ]

{- | HLint with the repository configuration over Haskell sources, in two runs.
The first run reports every hint of the configuration.
The second runs with @--show@ and only the hints @Avoid restricted function@ and @Avoid restricted module@, so a suppression in a source can't hide a restriction.
An ignore comment, an ignore pragma, or a module annotation in a source hides a restriction from the first run of HLint 3.10.
The second run reports it all the same.
The closed form that @guarded-ignores@ holds @.hlint.yaml@ to leaves those two hints as the only ones that a restriction gives.
-}
lint :: Gate
lint =
    Gate
        { gateName = GateName "lint"
        , gateDefaultTargets = haskellSources <> scriptsOutsidePackages
        , gateScope = ReceivedFiles
        , gateCovers = const isHaskellSource
        , gateChecks = runningTools $ \environment sources ->
            hlintRuns environment ".hlint.yaml" (toList sources)
        , gateRepairInvocations = Nothing
        }

{- | The two runs of HLint with a configuration below the repository root over these sources.
The first reports every hint of the configuration, and the second shows the two restriction hints alone, also where a source suppresses them.
-}
hlintRuns :: Environment -> FilePath -> [FilePath] -> [Invocation]
hlintRuns environment configuration sources =
    [ Invocation (Executable "hlint") ([hints] <> flags <> ["--"] <> sources) (repositoryRoot environment) ToolNamesFiles
    | flags <- [[], ["--show", "--only=Avoid restricted function", "--only=Avoid restricted module"]]
    ]
  where
    hints :: String
    hints = "--hint=" <> repositoryRoot environment </> configuration

{- | Refuses effect imports and effectful functions in modules under an @Infector/Core/@ directory, the modules of the core.
It runs HLint twice with @policy/core-purity.yaml@, as @lint@ does with its own configuration.
The first run also reports a parse error, which the second run doesn't report.
The two hints of the second run cover that file while it holds restrictions of functions and modules without @as:@, @importStyle:@, or @- extensions:@.
-}
corePurity :: Gate
corePurity =
    Gate
        { gateName = GateName "core-purity"
        , gateDefaultTargets = haskellSources
        , gateScope = ReceivedFiles
        , gateCovers = const isHaskellSource
        , gateChecks = runningTools $ \environment sources ->
            case filter isCoreModule (toList sources) of
                [] -> []
                coreModules -> hlintRuns environment ("policy" </> "core-purity.yaml") coreModules
        , gateRepairInvocations = Nothing
        }

{- | Keeps the @ghc@ library out of the components of the two product packages that must build without it, which the developer command decides itself.
It reads each package description with Cabal-syntax and refuses a direct dependency that the rule forbids.
-}
ghcFreeComponents :: Gate
ghcFreeComponents =
    Gate
        { gateName = GateName "ghc-free-components"
        , gateDefaultTargets = [Target "infector/infector.cabal", Target "infector/plugin/infector-plugin.cabal"]
        , gateScope = ReceivedFiles
        , gateCovers = const (\path -> takeExtension path == ".cabal")
        , gateChecks = \_ descriptions -> [DecideFile description ghcFreeDiagnostic | description <- toList descriptions]
        , gateRepairInvocations = Nothing
        }

{- | Refuses a project whose test suites the fast and the slow suites don't partition, which the developer command decides itself.
It reads the project file directly in each target, the package directories that its field @packages@ names, and the package description in each of them.
Every @test-suite@ stanza of those packages must be in exactly one of the two lists, and every target of a list must be such a stanza.
It also reads every file that the project file imports, which may name no package, and every package description below the project's directory.
Each such description must belong to a named package, unless 'outsidePackageRule' exempts it: below a fixture root, inside build output, or inside a hidden directory.
The commands that run the suites run the two lists, so the gate keeps a suite from running nowhere.
-}
listedTestSuites :: Gate
listedTestSuites =
    Gate
        { gateName = GateName "listed-test-suites"
        , gateDefaultTargets = [Target "."]
        , gateScope = WholeProject
        , gateCovers = \target path -> equalFilePath path (targetPath target </> "cabal.project")
        , gateChecks = \_ projectFiles ->
            [DecideProject projectFile localImports projectPackages (suiteListDiagnostic fastSuites slowSuites outsidePackageRule) | projectFile <- toList projectFiles]
        , gateRepairInvocations = Nothing
        }

{- | Builds the Cabal project defined directly in each target, adding no warning option, so the project's own configuration decides which diagnostics fail the build.
It also refuses a build that exits with status 0 and prints a diagnostic of the compiler, since GHC 9.14.1 does so for a missed specialisation under @-Werror@.
-}
warnings :: Gate
warnings =
    Gate
        { gateName = GateName "warnings"
        , gateDefaultTargets = [Target "."]
        , gateScope = WholeProject
        , gateCovers = \target path -> equalFilePath path (targetPath target </> "cabal.project")
        , gateChecks = \environment projectFiles ->
            [ RunToolAndDecide
                ( Invocation
                    (Executable "cabal")
                    ["build", "all"]
                    (repositoryRoot environment </> takeDirectory projectFile)
                    ToolNamesFiles
                )
                buildOutputDiagnostic
            | projectFile <- toList projectFiles
            ]
        , gateRepairInvocations = Nothing
        }

-- | actionlint over GitHub Actions workflow files, without the shellcheck and pyflakes checks that it runs only when it finds those tools on the search path.
workflowSyntax :: Gate
workflowSyntax =
    Gate
        { gateName = GateName "workflow-syntax"
        , gateDefaultTargets = workflowDirectories
        , gateScope = ReceivedFiles
        , gateCovers = const isWorkflowFile
        , gateChecks = runningTools $ \environment workflows ->
            [ Invocation
                (Executable "actionlint")
                (["-no-color", "-shellcheck=", "-pyflakes=", "--"] <> toList workflows)
                (repositoryRoot environment)
                ToolNamesFiles
            ]
        , gateRepairInvocations = Nothing
        }

{- | zizmor in offline mode over GitHub Actions workflow files.
It receives files because it searches a directory argument for a nested @.github/workflows@ directory.
Strict collection makes a file that zizmor can't load fail the run instead of dropping out with a warning.
-}
workflowSecurity :: Gate
workflowSecurity =
    Gate
        { gateName = GateName "workflow-security"
        , gateDefaultTargets = workflowDirectories
        , gateScope = ReceivedFiles
        , gateCovers = const isWorkflowFile
        , gateChecks = runningTools $ \environment workflows ->
            [ Invocation
                (Executable "zizmor")
                ( [ "--offline"
                  , "--config=" <> repositoryRoot environment </> "policy" </> "workflow-security.yaml"
                  , "--strict-collection"
                  , "--no-progress"
                  , "--color=never"
                  , "--render-links=never"
                  , "--show-audit-urls=always"
                  , "--"
                  ]
                    <> toList workflows
                )
                (repositoryRoot environment)
                ToolNamesFiles
            ]
        , gateRepairInvocations = Nothing
        }

{- | Holds the HLint configurations to their rules, which the developer command decides itself.
@.hlint.yaml@ must hold every restriction that a listed ignore names, so an ignore can't stay in place without the rule that keeps its reason true.
@policy/core-purity.yaml@ must hold printable ASCII and line feeds alone, by the rule on bytes of the first one, and its form stays free.
-}
guardedIgnores :: Gate
guardedIgnores =
    Gate
        { gateName = GateName "guarded-ignores"
        , gateDefaultTargets = [Target ".hlint.yaml", Target ("policy" </> "core-purity.yaml")]
        , gateScope = ReceivedFiles
        , gateCovers = const (\path -> takeFileName path `elem` [".hlint.yaml", "core-purity.yaml"])
        , gateChecks = \_ files -> [DecideFile file (decision file) | file <- toList files]
        , gateRepairInvocations = Nothing
        }
  where
    decision :: FilePath -> ByteString -> Maybe Diagnostic
    decision file
        | takeFileName file == ".hlint.yaml" = lintConfigurationDiagnostic
        | otherwise = configurationBytesDiagnostic

{- | Applies the rule for commit messages to every file that it receives.
Only the command for commit messages runs it, over the one message file that git passes to its hook.
It has no default target and stays out of the gate list for that reason.
-}
commitMessage :: Gate
commitMessage =
    Gate
        { gateName = GateName "commit-message"
        , gateDefaultTargets = []
        , gateScope = ReceivedFiles
        , gateCovers = const (const True)
        , gateChecks = \_ files -> [DecideFile file commitMessageDiagnostic | file <- toList files]
        , gateRepairInvocations = Nothing
        }

{- | The directories of test inputs, such as defective files, whole fixture projects, and contract files, relative to the repository root.
The staged command exempts their files, and the format command never rewrites them.
-}
fixtureRoots :: [FilePath]
fixtureRoots = ["policy/fixtures", "infector/fixtures", "infector/plugin/fixtures"]

-- | Whether a path relative to the repository root lies at or below a fixture root.
belowFixtureRoot :: FilePath -> Bool
belowFixtureRoot path = any (\root -> holds (Target root) path) fixtureRoots

-- | The names of the directories of build output, which a rule about the repository's own package descriptions never looks into, at any depth.
buildOutputDirectories :: [FilePath]
buildOutputDirectories = ["dist-newstyle", "dist-infector"]

{- | Whether a path relative to the repository root lies outside the rule about the repository's own package descriptions.
That holds at or below a fixture root, inside a directory of build output at any depth, and inside a hidden directory at any depth.
A hidden directory's name starts with a dot, as for the copies that tools such as git keep, while the current directory @.@ is no hidden directory.
The rule looks at the directories of a path alone, so a file whose own name starts with a dot stays inside it.
The parent directory @..@ is no hidden directory either.
-}
outsidePackageRule :: FilePath -> Bool
outsidePackageRule path =
    belowFixtureRoot path
        || any (`elem` buildOutputDirectories) components
        || any hidden (take (length components - 1) components)
  where
    components :: [FilePath]
    components = splitDirectories (normalise path)

    hidden :: FilePath -> Bool
    hidden directory = case directory of
        '.' : rest -> rest `notElem` ["", "."]
        _ -> False

workflowDirectories :: [Target]
workflowDirectories = [Target ".github/workflows"]

haskellSources :: [Target]
haskellSources =
    [ Target "policy/app"
    , Target "policy/src"
    , Target "policy/test"
    , Target "infector/app"
    , Target "infector/public"
    , Target "infector/src"
    , Target "infector/test"
    , Target "infector/plugin/src"
    , Target "infector/plugin/ghc-api"
    , Target "infector/plugin/protocol"
    , Target "infector/plugin/test"
    ]

scriptsOutsidePackages :: [Target]
scriptsOutsidePackages = [Target "proof/Check.hs", Target "docs/haddock-links.hs", Target "docs/haddock-driver.hs"]

isHaskellSource :: FilePath -> Bool
isHaskellSource path = takeExtension path == ".hs"

isWorkflowFile :: FilePath -> Bool
isWorkflowFile path = takeExtension path `elem` [".yml", ".yaml"]

isCoreModule :: FilePath -> Bool
isCoreModule path = ["Infector", "Core"] `isInfixOf` splitDirectories (takeDirectory path)
