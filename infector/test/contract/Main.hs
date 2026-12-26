{-# LANGUAGE OverloadedStrings #-}

{- | The contract of the infector executable as cabal's test wrapper, seen from outside the process.
Every run starts the executable through 'runExactly' with a synthetic environment, which comes from a synthetic snapshot through cabal's environment and cabal's changes.
The suite never passes its own environment to a process and never prints one of its values.
Temporary directories come from the system at run time, and every other path is a synthetic path under @/work@.

The temporary root, which the system derives from @TMPDIR@, is the one value of the suite's own environment that reaches a process.
It appears in paths of the synthetic environment and of the arguments, and no test prints it on a passing run.
The path of infector comes from a search of the suite's @PATH@ and serves only to start the process.

The group of the campaign interpreter performs the interpreter's requests inside the suite's own process, on fresh temporary trees.
Its suite stand-ins get synthetic environments, never the suite's own.
Its case for Git is the one exception to both paragraphs above: the real Git inherits the suite's environment, which the case first detaches from any repository and configuration.
-}
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (filterM, when)
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.Kind (Type)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import ExactEnvironment (Run (runExitCode, runStandardError, runStandardOutput), describeRun, runExactly)
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding, setForeignEncoding)
import Infector.Core.CaptureFile (
    CaptureFile (CaptureFile, captureArguments, captureExecutable, captureObservation, captureRun, captureWorkingDirectory),
    decodeCaptureFile,
 )
import Infector.Core.CaptureProtocol (Salt, cabalEnvironment, inheritedOf, nameFingerprint, renderInherited, runIdOf, saltFromBytes, snapshotOf)
import Infector.Core.CaptureWrapper (captureName)
import Infector.Core.EnvironmentChange (
    Observation (Observation, observedChanges),
    ObservedChange (ObservedComposed, ObservedSet),
    SearchPathItem (AddedSegment, InheritedValue),
    composition,
 )
import InterfaceUsageContract (interfaceUsageTests)
import InterpreterFileContract (interpreterFileTests)
import InterpreterGitContract (interpreterGitTests)
import InterpreterInterruptionContract (checkCabalGrace, interpreterInterruptionTests)
import InterpreterProgramContract (interpreterProgramTests)
import InterpreterRunContract (interpreterRunTests)
import InterruptedRunContract (interruptedRunTests)
import StandInPipes (awaitedFor)
import System.Directory (
    canonicalizePath,
    createDirectory,
    createDirectoryLink,
    doesDirectoryExist,
    doesFileExist,
    findExecutable,
    getPermissions,
    listDirectory,
    makeAbsolute,
    pathIsSymbolicLink,
    removeFile,
    setOwnerExecutable,
    setPermissions,
 )
import System.Environment (getArgs, getExecutablePath)
import System.Exit (ExitCode (ExitFailure, ExitSuccess), die)
import System.FilePath (searchPathSeparator, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (Assertion, HUnitFailure (HUnitFailure), assertBool, assertEqual, assertFailure, testCase, testCaseInfo, (@?=))
import WholeRunContract (wholeRunTests)

{- | Sets the suite's own encodings to UTF-8 with round trips, so a lone surrogate in a string reaches a process as the byte it stands for.
The process library encodes the environment with the file-system encoding and the arguments with the foreign encoding.
-}
main :: IO ()
main = do
    encoding <- mkTextEncoding "UTF-8//ROUNDTRIP"
    setFileSystemEncoding encoding
    setForeignEncoding encoding
    arguments <- getArgs
    if arguments == ["--check-cabal-grace"] then checkCabalGrace else runTests

-- | Locate the executable that Cabal built for the whole runs.
runTests :: IO ()
runTests = do
    infector <- findExecutable "infector" >>= maybe (die "infector is not on the search path, but cabal puts it there because the suite names it in build-tool-depends") makeAbsolute
    defaultMain $
        testGroup
            "infector as cabal's test wrapper"
            [ modeTests infector
            , successTest infector
            , failClosedTests infector
            , noInheritedValueTests infector
            , encodingTests infector
            , unwritableDirectoryTest infector
            , workingDirectoryTest infector
            , unexpectedFailureTest infector
            , runtimeOptionTests infector
            , testGroup "campaign interpreter" [interpreterFileTests, interpreterRunTests, interpreterProgramTests, interfaceUsageTests, interpreterInterruptionTests, interpreterGitTests]
            , testCase "gives Cabal its full grace on a clock the test sets" cabalGrace
            , wholeRunTests infector
            , interruptedRunTests infector
            , waitTests
            ]

{- | Runs the interpreter with a search path that names only the stand-in's directory.
The other cases keep the search path that Cabal supplied.
-}
cabalGrace :: Assertion
cabalGrace = withSystemTempDirectory "infector-cabal-grace" $ \temporary -> do
    base <- canonicalizePath temporary
    suite <- getExecutablePath
    run <- runExactly suite base ["--check-cabal-grace"] [("PATH", base </> "tools")]
    assertEqual (describeRun run) ExitSuccess (runExitCode run)

{- | The wait that the cases share, on an event that never comes.
The bound is a millisecond here, and the bound of the cases differs from it in its length alone.
-}
waitTests :: TestTree
waitTests =
    testGroup
        "waits of the suite"
        [ testCase "fails a wait whose event never comes and names the event" $ do
            ended <- try (awaitedFor 1000 "the start line of a stand-in" (threadDelay 60000000))
            either (\(HUnitFailure _ reason) -> reason) (const "the wait ended") ended @?= "expected the start line of a stand-in, but the wait passed its bound"
        ]

modeTests :: FilePath -> TestTree
modeTests infector =
    testGroup
        "mode"
        [ testCase "acts as the wrapper for a nonempty INFECTOR_CAPTURE_DIR before it reads any argument as an option" . withLayout $ \layout -> do
            run <- runWrapper infector layout id ["--help", "--version"]
            exitsWith ExitSuccess run
            capture <- readCapture layout (captureName "--help" <> ".json")
            (captureExecutable capture, captureArguments capture, runStandardOutput run) @?= ("--help", ["--version"], "")
        , testCase "resolves a relative INFECTOR_CAPTURE_DIR against its working directory" . withLayout $ \layout -> do
            run <- runWrapper infector layout (Map.insert "INFECTOR_CAPTURE_DIR" (".." </> "captures")) (suiteArguments layout)
            exitsWith ExitSuccess run
            _ <- readCapture layout (captureName (layoutSuite layout) <> ".json")
            work <- entriesOf (layoutWork layout)
            work @?= []
        ]

successTest :: FilePath -> TestTree
successTest infector =
    testCase "writes exactly one capture of the command, the working directory, and the observation, writes nothing to its streams, and never runs the suite" . withLayout $ \layout -> do
        standIn <- runExactly (layoutSuite layout) (layoutRoot layout) [] []
        exitsWith ExitSuccess standIn
        made <- doesFileExist (layoutSentinel layout)
        assertBool "expected the stand-in suite to create its sentinel when it runs" made
        removeFile (layoutSentinel layout)
        run <- runWrapper infector layout id (suiteArguments layout)
        exitsWith ExitSuccess run
        expected <- expectedCapture layout
        capture <- readCapture layout (captureName (layoutSuite layout) <> ".json")
        withoutPlatformVariables capture @?= expected
        (runStandardOutput run, runStandardError run) @?= ("", "")
        work <- entriesOf (layoutWork layout)
        work @?= []
        ran <- doesFileExist (layoutSentinel layout)
        assertBool "expected the wrapper not to run the suite, but the suite's sentinel exists" (not ran)

{- | The whole shape of a failure for each code that a black box can reach through the wrapper's environment and arguments.
A working directory that isn't valid Unicode stays out, since the test's file system may refuse such a name.
A capture directory that refuses the file has a shape of its own, without a marker.
-}
failClosedTests :: FilePath -> TestTree
failClosedTests infector =
    testGroup
        "fail closed"
        [ failsClosed infector "fails without the salt" (Map.delete "INFECTOR_CAPTURE_SALT") "missing-salt"
        , failsClosed infector "fails with a malformed salt" (Map.insert "INFECTOR_CAPTURE_SALT" "0123") "malformed-salt"
        , failsClosed infector "fails without the inherited list" (Map.delete "INFECTOR_CAPTURE_INHERITED") "missing-inherited-list"
        , failsClosed infector "fails with the inherited list 1;" (Map.insert "INFECTOR_CAPTURE_INHERITED" "1;") "malformed-inherited-list"
        , failsClosed infector "fails with an inherited list of another salt's run" (Map.insert "INFECTOR_CAPTURE_INHERITED" listOfAnotherRun) "inherited-list-of-another-run"
        , failsClosed infector "fails with an inherited list at another separator" (Map.insert "INFECTOR_CAPTURE_INHERITED" listAtAnotherSeparator) "inherited-list-of-another-separator"
        , failsClosed infector "fails with a changed name that isn't UTF-8" (Map.insert "NEW\xDCFF" "1") "name-not-unicode"
        , failsClosed infector "fails with a changed search path that isn't UTF-8, naming the variable" (Map.adjust ('\xDCFF' :) "PATH") "value-not-unicode PATH"
        , failsClosedWith infector "fails without any argument under the fixed marker" id (const []) (const "missing-suite-executable.failure") "missing-suite-executable"
        , failsClosedWith infector "fails with an argument that isn't UTF-8" id (\layout -> [layoutSuite layout, "--pattern=\xDCFF"]) suiteMarker "argument-not-unicode"
        , workingDirectoryNotUnicodeTest infector
        ]

-- | Expects the wrapper's environment after this edit to fail with the suite's command, under the marker of the suite's executable, with this failure line.
failsClosed :: FilePath -> String -> (Map String String -> Map String String) -> Text -> TestTree
failsClosed infector description edit = failsClosedWith infector description edit suiteArguments suiteMarker

{- | Expects the wrapper's environment after this edit and these arguments to fail with status 5 and this failure line.
The capture directory then holds exactly the marker of this name with the line and a line feed, and so no capture file.
Standard error holds the line after its prefix, and standard output stays empty.
-}
failsClosedWith :: FilePath -> String -> (Map String String -> Map String String) -> (Layout -> [String]) -> (Layout -> FilePath) -> Text -> TestTree
failsClosedWith infector description edit arguments markerName line =
    testCase description . withLayout $ \layout -> do
        run <- runWrapper infector layout edit (arguments layout)
        closedWith layout run (markerName layout) line

-- | Expects the run to have failed with status 5 under the marker of this name with this failure line, and to have written nothing else.
closedWith :: Layout -> Run -> FilePath -> Text -> Assertion
closedWith layout run marker line = do
    exitsWith (ExitFailure 5) run
    entries <- entriesOf (layoutCaptures layout)
    entries @?= [marker]
    content <- ByteString.readFile (layoutCaptures layout </> marker)
    (content, runStandardError run, runStandardOutput run) @?= (encodeUtf8 (line <> "\n"), encodeUtf8 ("infector: capture failed: " <> line <> "\n"), "")

{- | A working directory whose name isn't UTF-8 fails with @working-directory-not-unicode@ and the whole shape of a failure.
The test first tries to create such a directory in the temporary root.
A file system that refuses the name, such as the one of macOS, leaves nothing to check, and the test passes without a run there.
The test's output says whether the wrapper ran.
-}
workingDirectoryNotUnicodeTest :: FilePath -> TestTree
workingDirectoryNotUnicodeTest infector =
    testCaseInfo "fails with working-directory-not-unicode inside a directory whose name isn't UTF-8, where the file system allows such a name" . withLayout $ \layout -> do
        let directory = layoutRoot layout </> "work\xDCFF"
        created <- try (createDirectory directory)
        case created of
            Left (_ :: IOException) -> pure "the file system refused the name, so the wrapper didn't run"
            Right () -> do
                environment <- wrapperEnvironment [] (layoutCaptures layout) id
                run <- runExactly infector directory (suiteArguments layout) environment
                closedWith layout run (suiteMarker layout) "working-directory-not-unicode"
                pure "the wrapper ran inside the directory"

-- | The failure marker of the stand-in suite's executable.
suiteMarker :: Layout -> FilePath
suiteMarker = (<> ".failure") . captureName . layoutSuite

-- | The rendered inherited list of the snapshot under the campaign's salt, split at a separator that isn't the platform's.
listAtAnotherSeparator :: String
listAtAnotherSeparator = maybe "" renderInherited (saltFromBytes (ByteString.pack [1 .. 16]) >>= \salt -> inheritedOf otherSeparator salt (snapshotOf snapshotEntries))
  where
    otherSeparator :: Char
    otherSeparator = if searchPathSeparator == ':' then ';' else ':'

-- | The rendered inherited list of the snapshot under another salt, whose run id isn't the campaign's.
listOfAnotherRun :: String
listOfAnotherRun = maybe "" renderInherited (saltFromBytes (ByteString.pack [2 .. 17]) >>= \other -> inheritedOf searchPathSeparator other (snapshotOf snapshotEntries))

{- | No output holds a value of the snapshot's secret variable or a segment of its search paths.
That holds on the success path and on every failure path that the wrapper's environment and arguments reach.
The test of an unexpected failure checks its own outputs whole.
The outputs are the names and the contents of every file under the test's temporary root and both output streams.
The working directory also stays empty.
A working directory that isn't valid Unicode stays out, since the test's file system may refuse such a name.
-}
noInheritedValueTests :: FilePath -> TestTree
noInheritedValueTests infector =
    testGroup
        "no inherited value anywhere"
        [ leaves "on the success path" (const id) suiteArguments ExitSuccess (Just . (<> ".json") . captureName . layoutSuite)
        , leaves "without the salt" (const (Map.delete "INFECTOR_CAPTURE_SALT")) suiteArguments (ExitFailure 5) marker
        , leaves "with a malformed salt" (const (Map.insert "INFECTOR_CAPTURE_SALT" "0123")) suiteArguments (ExitFailure 5) marker
        , leaves "without the inherited list" (const (Map.delete "INFECTOR_CAPTURE_INHERITED")) suiteArguments (ExitFailure 5) marker
        , leaves "with the inherited list 1;" (const (Map.insert "INFECTOR_CAPTURE_INHERITED" "1;")) suiteArguments (ExitFailure 5) marker
        , leaves "with an inherited list of another salt's run" (const (Map.insert "INFECTOR_CAPTURE_INHERITED" listOfAnotherRun)) suiteArguments (ExitFailure 5) marker
        , leaves "with an inherited list at another separator" (const (Map.insert "INFECTOR_CAPTURE_INHERITED" listAtAnotherSeparator)) suiteArguments (ExitFailure 5) marker
        , leaves "without any argument" (const id) (const []) (ExitFailure 5) (const (Just "missing-suite-executable.failure"))
        , leaves "with an argument that isn't UTF-8" (const id) (\layout -> [layoutSuite layout, "--pattern=\xDCFF"]) (ExitFailure 5) marker
        , leaves "with a changed name that isn't UTF-8" (const (Map.insert "NEW\xDCFF" "1")) suiteArguments (ExitFailure 5) marker
        , leaves "with a changed search path that isn't UTF-8 beside its inherited segments" (const (Map.adjust ('\xDCFF' :) "PATH")) suiteArguments (ExitFailure 5) marker
        , leaves "with a changed value that isn't UTF-8 under a name with a line feed" (const (Map.insert "BAD\nNAME" ("\xDCFF" <> secretValue))) suiteArguments (ExitFailure 5) marker
        , leaves "with a capture directory that doesn't exist" (\layout -> Map.insert "INFECTOR_CAPTURE_DIR" (layoutRoot layout </> "missing")) suiteArguments (ExitFailure 5) (const Nothing)
        ]
  where
    leaves :: String -> (Layout -> Map String String -> Map String String) -> (Layout -> [String]) -> ExitCode -> (Layout -> Maybe FilePath) -> TestTree
    leaves description edit arguments status expectedFile =
        testCase description . withLayout $ \layout -> do
            run <- runWrapper infector layout (edit layout) (arguments layout)
            exitsWith status run
            traverse_ (\name -> doesFileExist (layoutCaptures layout </> name) >>= assertBool ("expected the file " <> name <> " in the capture directory")) (expectedFile layout)
            work <- entriesOf (layoutWork layout)
            work @?= []
            names <- treeOf (layoutRoot layout)
            files <- filterM (doesFileExist . (layoutRoot layout </>)) names
            contents <- traverse (ByteString.readFile . (layoutRoot layout </>)) files
            let outputs = map (encodeUtf8 . Text.pack) names <> contents <> [runStandardOutput run, runStandardError run]
            [value | value <- [secretValue, inheritedSegment], output <- outputs, encodeUtf8 (Text.pack value) `ByteString.isInfixOf` output] @?= []

    marker :: Layout -> Maybe FilePath
    marker = Just . suiteMarker

{- | Infector decodes its environment, its arguments, and its paths as UTF-8 whatever the locale, and it writes UTF-8.
The environment of each run lacks the locale variables, which the test names.
-}
encodingTests :: FilePath -> TestTree
encodingTests infector =
    testGroup
        "encoding"
        [ testCase "writes a non-ASCII value that cabal added as that text" . withLayout $ \layout -> do
            environment <- wrapperEnvironment [] (layoutCaptures layout) (Map.insert "LAYOUT_TITLE" "Élan データ")
            withoutLocale environment
            run <- runExactly infector (layoutWork layout) (suiteArguments layout) environment
            exitsWith ExitSuccess run
            capture <- readCapture layout (captureName (layoutSuite layout) <> ".json")
            Map.lookup "LAYOUT_TITLE" (observedChanges (captureObservation capture)) @?= Just (ObservedSet "Élan データ")
        , testCase "writes a non-ASCII argument and a non-ASCII working directory as that text" . withLayout $ \layout -> do
            let directory = layoutRoot layout </> "wörk"
            createDirectory directory
            environment <- wrapperEnvironment [] (layoutCaptures layout) id
            withoutLocale environment
            run <- runExactly infector directory [layoutSuite layout, "--pattern=データ"] environment
            exitsWith ExitSuccess run
            capture <- readCapture layout (captureName (layoutSuite layout) <> ".json")
            (captureArguments capture, captureWorkingDirectory capture) @?= (["--pattern=データ"], Text.pack directory)
        , failsClosed infector "writes a variable's non-ASCII name intact in its failure line" (Map.insert "ÉTAT" "a\xDCFF") "value-not-unicode ÉTAT"
        , failsClosed infector "fails with value-not-unicode for a value with a byte that isn't UTF-8" (Map.insert "LAYOUT_BYTES" "a\xDCFF") "value-not-unicode LAYOUT_BYTES"
        , failsClosed infector "writes the code alone for a variable whose name holds a line feed" (Map.insert "BAD\nNAME" "a\xDCFF") "value-not-unicode"
        ]
  where
    withoutLocale :: [(String, String)] -> Assertion
    withoutLocale environment = [name | (name, _) <- environment, name `elem` ["LANG", "LC_ALL", "LC_CTYPE"]] @?= []

unwritableDirectoryTest :: FilePath -> TestTree
unwritableDirectoryTest infector =
    testGroup
        "unwritable capture directory"
        [ testCase "fails with status 5 and its code on standard error for a capture directory that doesn't exist, and creates no file" . withLayout $ \layout ->
            refusedBy layout (Map.insert "INFECTOR_CAPTURE_DIR" (layoutRoot layout </> "missing"))
        , testCase "fails with status 5 and its code on standard error for a capture directory that names a regular file, and changes no file" . withLayout $ \layout ->
            refusedBy layout (Map.insert "INFECTOR_CAPTURE_DIR" (layoutRegularFile layout))
        , testCase "gives unwritable-capture-directory alone when a failing decision can't write its marker" . withLayout $ \layout ->
            refusedBy layout (Map.insert "INFECTOR_CAPTURE_DIR" (layoutRegularFile layout) . Map.delete "INFECTOR_CAPTURE_SALT")
        ]
  where
    refusedBy :: Layout -> (Map String String -> Map String String) -> Assertion
    refusedBy layout edit = do
        ByteString.writeFile (layoutRegularFile layout) regularFileBytes
        before <- treeOf (layoutRoot layout)
        run <- runWrapper infector layout edit (suiteArguments layout)
        exitsWith (ExitFailure 5) run
        (runStandardError run, runStandardOutput run) @?= ("infector: capture failed: unwritable-capture-directory\n", "")
        after <- treeOf (layoutRoot layout)
        after @?= before
        bytes <- ByteString.readFile (layoutRegularFile layout)
        bytes @?= regularFileBytes

-- | A regular file under the test's root, which no user can use as a directory.
layoutRegularFile :: Layout -> FilePath
layoutRegularFile layout = layoutRoot layout </> "regular-file"

-- | The bytes of that regular file, which no run may change.
regularFileBytes :: ByteString.ByteString
regularFileBytes = "a regular file\n"

{- | A failure that the decision doesn't name ends with status 5 and the line @unexpected-failure@, and the wrapper writes nothing else.
A stand-in shell starts in a fresh directory, removes it, and replaces itself with the wrapper, so the operating system can't give the wrapper its working directory.
The shell runs under the synthetic environment, to which it may add variables of its own.
-}
unexpectedFailureTest :: FilePath -> TestTree
unexpectedFailureTest infector =
    testCase "fails with status 5 and unexpected-failure alone when its working directory is gone, and writes nothing else" . withLayout $ \layout -> do
        let gone = layoutRoot layout </> "gone"
        before <- treeOf (layoutRoot layout)
        createDirectory gone
        environment <- wrapperEnvironment [] (layoutCaptures layout) id
        run <- runExactly "/bin/sh" gone (["-c", "/bin/rmdir \"$1\" && shift && exec \"$@\"", "remove-and-exec", gone, infector] <> suiteArguments layout) environment
        exitsWith (ExitFailure 5) run
        (runStandardError run, runStandardOutput run) @?= ("infector: capture failed: unexpected-failure\n", "")
        after <- treeOf (layoutRoot layout)
        after @?= before

{- | The suite's runtime options belong to the suite, so the runtime of the wrapper reads none of them.
A `+RTS` section among the arguments reaches the capture as arguments, and a @GHCRTS@ that cabal added reaches it as a set variable.
-}
runtimeOptionTests :: FilePath -> TestTree
runtimeOptionTests infector =
    testGroup
        "runtime options of the suite"
        [ testCase "passes +RTS -N -RTS among the suite's arguments through to the capture" . withLayout $ \layout -> do
            run <- runWrapper infector layout id [layoutSuite layout, "+RTS", "-N", "-RTS", "--hide-successes"]
            exitsWith ExitSuccess run
            capture <- readCapture layout (captureName (layoutSuite layout) <> ".json")
            captureArguments capture @?= ["+RTS", "-N", "-RTS", "--hide-successes"]
        , testCase "captures a GHCRTS that cabal added as a set variable and exits with status 0" . withLayout $ \layout -> do
            run <- runWrapper infector layout (Map.insert "GHCRTS" "-N") (suiteArguments layout)
            exitsWith ExitSuccess run
            capture <- readCapture layout (captureName (layoutSuite layout) <> ".json")
            Map.lookup "GHCRTS" (observedChanges (captureObservation capture)) @?= Just (ObservedSet "-N")
        ]

workingDirectoryTest :: FilePath -> TestTree
workingDirectoryTest infector =
    testCase "writes the working directory in its physical spelling when the wrapper starts in a symbolic link that PWD names" . withLayout $ \layout -> do
        let link = layoutRoot layout </> "link"
        createDirectoryLink (layoutWork layout) link
        environment <- wrapperEnvironment [("PWD", link)] (layoutCaptures layout) id
        run <- runExactly infector link (suiteArguments layout) environment
        exitsWith ExitSuccess run
        capture <- readCapture layout (captureName (layoutSuite layout) <> ".json")
        captureWorkingDirectory capture @?= Text.pack (layoutWork layout)

-- | The places of one test under a fresh temporary root.
type Layout :: Type
data Layout = Layout
    { layoutRoot :: FilePath
    -- ^ The root in its physical spelling.
    , layoutCaptures :: FilePath
    -- ^ The capture directory, which starts empty.
    , layoutWork :: FilePath
    -- ^ The directory where the wrapper starts.
    , layoutSuite :: FilePath
    -- ^ A stand-in suite executable, which creates the sentinel when it runs.
    , layoutSentinel :: FilePath
    }

{- | Runs an action in a fresh layout under a temporary root from the system.
The stand-in suite is a shell script that needs no variable, since a run of it gets the empty environment.
-}
withLayout :: (Layout -> IO a) -> IO a
withLayout action =
    withSystemTempDirectory "infector-contract" $ \temporary -> do
        root <- canonicalizePath temporary
        let layout = Layout{layoutRoot = root, layoutCaptures = root </> "captures", layoutWork = root </> "work", layoutSuite = root </> "suite" </> "layout-test", layoutSentinel = root </> "sentinel"}
        traverse_ createDirectory [layoutCaptures layout, layoutWork layout, root </> "suite"]
        ByteString.writeFile (layoutSuite layout) (encodeUtf8 (Text.pack ("#!/bin/sh\n: > '" <> layoutSentinel layout <> "'\n")))
        permissions <- getPermissions (layoutSuite layout)
        setPermissions (layoutSuite layout) (setOwnerExecutable True permissions)
        action layout

-- | The value of the snapshot's secret variable, which must never leave the parent.
secretValue :: String
secretValue = "contract-secret-value"

-- | A segment of two inherited search paths, which must never leave the parent either.
inheritedSegment :: String
inheritedSegment = "contract-inherited-segment"

-- | The parent's synthetic environment.
snapshotEntries :: [(String, String)]
snapshotEntries =
    [ ("PATH", "/work/bin" <> [searchPathSeparator] <> "/work/" <> inheritedSegment)
    , ("HOME", "/work/home")
    , ("API_TOKEN", secretValue)
    , ("XDG_DATA_DIRS", "/work/share" <> [searchPathSeparator] <> "/work/" <> inheritedSegment <> "/share")
    , ("OLD_SETTING", "1")
    ]

campaignSalt :: IO Salt
campaignSalt = maybe (assertFailure "expected 16 bytes to make a salt") pure (saltFromBytes (ByteString.pack [1 .. 16]))

{- | The wrapper's environment: cabal's environment of the snapshot with these extra entries and this capture directory, after cabal's own changes and then this edit.
Cabal adds @HASKELL_DIST_DIR@, prepends a segment to @PATH@, and removes @OLD_SETTING@.
-}
wrapperEnvironment :: [(String, String)] -> FilePath -> (Map String String -> Map String String) -> IO [(String, String)]
wrapperEnvironment extra captures edit = do
    salt <- campaignSalt
    cabal <- either (\problem -> assertFailure ("expected cabal's environment, but got " <> show problem)) pure (cabalEnvironment searchPathSeparator salt captures (snapshotOf (snapshotEntries <> extra)))
    pure (Map.toList (edit (Map.insert "HASKELL_DIST_DIR" "/work/layout/dist" (Map.adjust (("/work/layout/bin" <> [searchPathSeparator]) <>) "PATH" (Map.delete "OLD_SETTING" cabal)))))

-- | A run of infector in the layout's working directory, with these arguments, under the wrapper's environment after this edit.
runWrapper :: FilePath -> Layout -> (Map String String -> Map String String) -> [String] -> IO Run
runWrapper infector layout edit arguments = do
    environment <- wrapperEnvironment [] (layoutCaptures layout) edit
    runExactly infector (layoutWork layout) arguments environment

-- | The stand-in suite's command as cabal would pass it to the wrapper.
suiteArguments :: Layout -> [String]
suiteArguments layout = [layoutSuite layout, "--hide-successes", "--pattern=/layout/"]

-- | The capture of the suite's command under the wrapper's environment without an edit, stated in full.
expectedCapture :: Layout -> IO CaptureFile
expectedCapture layout = do
    salt <- campaignSalt
    path <- either (\defect -> assertFailure ("expected a composition, but got " <> show defect)) pure (composition [AddedSegment "/work/layout/bin", InheritedValue])
    pure
        CaptureFile
            { captureRun = runIdOf salt
            , captureExecutable = Text.pack (layoutSuite layout)
            , captureArguments = ["--hide-successes", "--pattern=/layout/"]
            , captureWorkingDirectory = Text.pack (layoutWork layout)
            , captureObservation =
                Observation
                    (Map.fromList [("HASKELL_DIST_DIR", ObservedSet "/work/layout/dist"), ("PATH", ObservedComposed path)])
                    (Set.singleton (nameFingerprint salt "OLD_SETTING"))
            }

-- | Expects the run to end with this status, and describes the run otherwise.
exitsWith :: ExitCode -> Run -> Assertion
exitsWith expected run = when (runExitCode run /= expected) (assertFailure ("expected " <> show expected <> ", but the run ended this way:\n" <> describeRun run))

-- | Reads the one file of the capture directory, which must have this name and hold a capture.

{- | The capture without the variables that the platform gives the wrapper's process, whatever the environment that started it holds.
On macOS, an executable that GHC built got @__CF_USER_TEXT_ENCODING@ with a value of its own, also over a synthetic value.
A synthetic snapshot thus can't hold the wrapper's value.
The design expects the parent of a real campaign to hold the same value, so that the variable stays out of the capture.
The exact report of the first whole run checks that expectation once the wiring lands.
-}
withoutPlatformVariables :: CaptureFile -> CaptureFile
withoutPlatformVariables capture = capture{captureObservation = observation{observedChanges = Map.delete "__CF_USER_TEXT_ENCODING" (observedChanges observation)}}
  where
    observation :: Observation
    observation = captureObservation capture

readCapture :: Layout -> FilePath -> IO CaptureFile
readCapture layout name = do
    entries <- entriesOf (layoutCaptures layout)
    entries @?= [name]
    bytes <- ByteString.readFile (layoutCaptures layout </> name)
    either (\problem -> assertFailure ("expected a capture, but got " <> show problem)) pure (decodeCaptureFile bytes)

-- | The names in a directory in their order.
entriesOf :: FilePath -> IO [FilePath]
entriesOf directory = sort <$> listDirectory directory

-- | Every path under a directory, relative to it, in order, without following a symbolic link.
treeOf :: FilePath -> IO [FilePath]
treeOf root = below ""
  where
    below :: FilePath -> IO [FilePath]
    below relative = do
        names <- entriesOf (root </> relative)
        concat <$> traverse (\name -> ((relative </> name) :) <$> descend (relative </> name)) names

    descend :: FilePath -> IO [FilePath]
    descend relative = do
        link <- pathIsSymbolicLink (root </> relative)
        directory <- doesDirectoryExist (root </> relative)
        if directory && not link then below relative else pure []
