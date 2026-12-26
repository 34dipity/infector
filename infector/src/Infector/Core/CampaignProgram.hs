{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}

{- | The whole of @infector run@ as one pure program of effect requests.
A program either finishes with its result or performs one request and continues with the request's answer.
The interpreter in the adapter answers each request and decides nothing: every choice and the order of every step live in the program.
The campaign runs each suite in a separate process and gives active mutations a deadline.
-}
module Infector.Core.CampaignProgram (
    Program (..),
    GitCommit (..),
    InterfaceEvidence (..),
    ProjectCompiler (..),
    SuiteOutputPaths (..),
    ScheduledRun (..),
    Step (..),
    suiteRunStep,
    deadlineRunStep,
    scheduledSuiteRun,
    request,
    temporaryPath,
    abortLine,
) where

import Control.Monad (ap)
import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.BuildPlan (UnitId)
import Infector.Core.CaptureProtocol (RunId)
import Infector.Core.CommandLine (PluginLocation)
import Infector.Core.Duration (Microseconds (microsecondsCount), Nanoseconds (Nanoseconds))
import Infector.Core.InertText (LineFeeds (EscapeLineFeeds), inertText)
import Infector.Core.Interruption (Waited)
import Infector.Core.ProcessEnding (ProcessEnding)
import Infector.Core.SuiteRun (DeadlineRunEnding, SuiteRun (runExecutable))
import Infector.Core.Toolchain (Toolchain)
import Infector.Protocol.Digest (Digest)
import Infector.Protocol.MutantIdentity (SourcePath)

-- | GHC's file dependency or the source fingerprint of a compilation without that dependency.
type InterfaceEvidence :: Type
data InterfaceEvidence = UsesManifest | UnattestedSource Digest | UnknownInterface
    deriving stock (Eq, Show)

-- | What @cabal path@ reports of Cabal's compiler: its executable, its toolchain, and the tag of its binary interface, which keys the bundled plugin's cache.
type ProjectCompiler :: Type
data ProjectCompiler = ProjectCompiler
    { compilerExecutable :: FilePath
    , compilerToolchain :: Toolchain
    , compilerAbiTag :: Maybe Text
    }

-- | The object name that Git resolved before the campaign started.
type GitCommit :: Type
newtype GitCommit = GitCommit String

{- | A program that finishes with a value of this type.
It has no 'Show' instance, since a program that performs a request holds the continuation.
-}
type Program :: Type -> Type

type role Program representational
data Program a
    = -- | The program finished with this value.
      Finish a
    | -- | The program performs this request, whose continuation gives the rest of the program.
      Perform (Step (Program a))
    deriving stock (Functor)

instance Applicative Program where
    pure = Finish
    (<*>) = ap

instance Monad Program where
    program >>= continue = case program of
        Finish value -> continue value
        Perform step -> Perform (fmap (>>= continue) step)

-- | The files that take the two output streams of one suite run.
type SuiteOutputPaths :: Type
data SuiteOutputPaths = SuiteOutputPaths
    { suiteStandardOutput :: FilePath
    , suiteStandardError :: FilePath
    }

{- | One outstanding suite run with a deadline in microseconds and the two output paths.
The continuation receives the monotonic clock readings in nanoseconds around the run and the result that 'RunWithDeadline' would give.
The trace directory identifies the run until the interpreter answers it.
-}
type ScheduledRun :: Type -> Type

type role ScheduledRun representational
data ScheduledRun next = ScheduledRun Int SuiteRun FilePath FilePath (Integer -> Integer -> Waited (Maybe DeadlineRunEnding) -> next)
    deriving stock (Functor)

{- | One request of a program, with what it needs and the continuation that takes its answer.

A request answers what it can't do in one of two ways.
The failures that a constructor's documentation names as answers come back in the answer, and the program decides what follows.
Any other failure of input or output, of any request but @WriteProgress@, ends the run with the status 5 and the fixed line that 'abortLine' gives for the request.
An exception that's no failure of input or output escapes the interpreter.

Each request that waits for a process or for a lock answers through 'Waited'.
It answers 'InterruptedBy' when the interpreter recorded an interrupting signal before the request started or while it waited, and it ends its process first.
Every other request finishes as usual after a signal.
An 'AwaitRun' may still deliver an answer that a worker finished before the signal.
Every new wait answers with the signal.
-}
type Step :: Type -> Type

type role Step representational
data Step next
    = {- | The canonical path of the process's working directory, which is the project root.
      A start through a symbolic link thus gives the link's target.
      A failure ends the run.
      -}
      CanonicalWorkingDirectory (FilePath -> next)
    | {- | The names of the regular files directly in this directory, in any order.
      It follows symbolic links, as cabal does when it reads a package description, so a link to a regular file counts.
      A directory never counts, not even one named @x.cabal@.
      An entry whose links lead nowhere doesn't count either: a missing component, a component that's no directory, and a loop of links all mean that nothing is there.
      A failure ends the run.
      -}
      RegularFilesIn FilePath ([FilePath] -> next)
    | -- | The bytes of the file at this path, or nothing when the interpreter can't read them, which the program decides on.
      ReadFileBytes FilePath (Maybe ByteString -> next)
    | -- | Whether the current GHC interface records the path and fingerprint of these manifest bytes, which the compiler's own process reads.
      InterfaceUsesManifest FilePath FilePath ByteString (Waited Bool -> next)
    | -- | Check a second compilation for its companion manifest or identify the source it compiled, which the compiler's own process reads.
      ReadInterfaceEvidence FilePath FilePath (Maybe (FilePath, ByteString)) (Waited InterfaceEvidence -> next)
    | {- | Which of these paths, relative to this directory, name regular files, following symbolic links.
      The answer holds a subset of the paths as given.
      A candidate that leads nowhere stays out: a missing component, a component that's no directory, and a loop of links all mean that nothing is there.
      The directory must exist, and the process must be able to read it: any other directory is a failure, and a failure ends the run.
      A candidate below a directory that the process may not search is a failure too, since a missing permission never means that nothing is there.
      -}
      ExistingRegularFiles FilePath [FilePath] (Set FilePath -> next)
    | {- | The canonical path of this one existing entry of any kind, a directory included, so no answer can lack the path that the program asked about.
      The answer resolves every symbolic link and every @.@ and @..@ of the path.
      The path must exist after that resolution, and the interpreter checks that itself, since a canonical path alone doesn't show it.
      A path that doesn't exist and a dangling symbolic link are thus failures, and a failure ends the run.
      -}
      CanonicalPath FilePath (FilePath -> next)
    | {- | Resolve aliases in a report path whose output file may not exist yet.
      The directory that holds the file must exist, so a destination below a missing directory or below a file is a failure, and a failure ends the run.
      -}
      ResolveReportDestination FilePath (FilePath -> next)
    | {- | The entries of the process's environment, in the order that the operating system lists them, with every repeated name kept.
      A failure ends the run.
      -}
      EnvironmentEntries ([(String, String)] -> next)
    | {- | Build the bundled plugin for this compiler and the tag of its binary interface with cabal, or take the build that the cache already holds.
      Either way the request waits for the cache's lock.
      -}
      ProvisionPlugin FilePath Text (Waited (Either Text PluginLocation) -> next)
    | -- | The compiler that @cabal path@ names for the project at this root.
      ReadProjectCompiler FilePath (Waited (Maybe ProjectCompiler) -> next)
    | -- | The shared library of the registered plugin, which the compiler's @--info@ and its @ghc-pkg@ locate.
      RegisteredPluginLibrary FilePath FilePath PluginLocation (Waited (Either Text FilePath) -> next)
    | {- | This many random bytes from the operating system's source of randomness.
      A negative count is a failure, and a failure ends the run.
      -}
      RandomBytes Int (ByteString -> next)
    | {- | The canonical absolute path of the running @infector@ executable.
      The interpreter canonicalizes the path, since the answer lands in cabal's @--test-wrapper@, and cabal's arguments must be identical between runs.
      A start through a symbolic link thus gives the link's target.
      A failure ends the run.
      -}
      ExecutablePath (FilePath -> next)
    | -- | Make these directories with their parents, where an existing directory is no failure. A failure ends the run.
      MakeDirectories [FilePath] next
    | {- | Make this one directory, whose parent exists, and answer whether the directory is new.
      Any entry that already exists at the path, a directory or not, gives the answer 'False' and stays unchanged, and the program decides on that answer.
      Any other failure ends the run.
      -}
      MakeNewDirectory FilePath (Bool -> next)
    | {- | Remove these runs from this runs directory, each the entry named by the run id's 16 lowercase hexadecimal digits.
      The request removes each named entry whatever its kind: a directory with everything below it, a regular file, or a symbolic link itself without its target.
      A named entry that doesn't exist is no failure, but the runs directory must exist, and the process must be able to read it.
      The request changes no permission, so an entry that it can't remove is a failure.
      The request can't name a path of the program's choosing elsewhere.
      It has no answer, so any failure ends the run.
      -}
      RemoveRuns FilePath [RunId] next
    | {- | Write these bytes to the file at this path atomically through the temporary file that 'temporaryPath' names, and answer whether that worked, which the program decides on.
      Every failure to write answers 'False', a path that names a directory included, and the request then leaves the path unchanged.
      The request first removes a temporary file that an earlier write left when its process died, and it never follows a symbolic link at the temporary file's path.
      A write that worked and one that failed both leave no temporary file behind.
      A symbolic link at the path gets replaced by the written file, and the link's target keeps its bytes.
      The written file has the permissions that a plain creation of the file gives under the process's umask, and never the narrower permissions of a temporary file.
      -}
      WriteFileAtomically FilePath ByteString (Bool -> next)
    | {- | Write these bytes to the file at this path as @WriteFileAtomically@ does, and answer whether that worked.
      It also syncs the temporary file before the rename and the directory after it.
      The answer thus comes after the new bytes and the new entry reached the storage that @fsync@ reaches.
      A failure before the rename leaves the path unchanged, and a sync of the directory that failed after it leaves the new bytes in place.
      -}
      WriteFileDurably FilePath ByteString (Bool -> next)
    | {- | Remove the temporary file that a @WriteFileDurably@ of the file at this path left when its process died, whatever the entry's kind, and a link without its target.
      A missing temporary file is no failure, but its directory must exist.
      It has no answer, so any failure ends the run.
      -}
      RemoveTemporary FilePath next
    | {- | Append these bytes at the end of the file at this path, sync the file, and answer whether both worked, which the program decides on.
      A file that doesn't exist yet gets created with the permissions that a plain creation of the file gives under the process's umask.
      The request then syncs the directory too.
      The request opens the file for appending, so the bytes land after whatever any writer appended before.
      It never follows a symbolic link at the path, so a link there, one that leads nowhere included, answers 'False'.
      Every failure answers 'False', a missing parent and a path that names a directory included, and a sync that failed answers 'False' as well.
      A failure before the write leaves the path unchanged, and a short write or a full disk can leave a prefix of the bytes at the file's end.
      The answer comes after the syncs, so a process that dies after the answer leaves the bytes in the file.
      @fsync@ alone doesn't make the storage keep the bytes through a loss of power on every system, so the newest bytes can be missing after one.
      -}
      AppendDurably FilePath ByteString (Bool -> next)
    | {- | Run the program @cabal@ that infector's own search path names, with exactly these arguments, exactly this environment, and this working directory.
      That program is the first executable file @cabal@ along infector's own @PATH@, and a directory of that name never counts.
      An empty entry names infector's own working directory, and a relative entry names a directory below it, never below the request's working directory.
      With @PATH@ unset, the search finds nothing, so cabal didn't start.
      Cabal's standard input is at its end from the start, and it never reads infector's own standard input.
      Cabal gets infector's standard error itself for both of its output streams, and the interpreter relays nothing.
      Cabal's bytes thus arrive in the order in which cabal wrote them, and before any line that infector writes after cabal ended.
      The answer is cabal's ending, or nothing when cabal didn't start, which the program decides on.
      A @cabal@ that the search path doesn't hold is one that didn't start.
      Cabal starts in a session of its own, so a signal to infector's group reaches infector alone.
      An interruption sends @SIGTERM@ to cabal's group, so cabal and its compilers can remove what they wrote half, and the answer comes once cabal ended.
      A cabal that outlives a grace of two seconds gets @SIGKILL@ for its group.
      When an exception interrupts the wait for cabal, the interpreter ends cabal's group in the same way and reaps cabal and passes the exception on, so no zombie remains.
      Cabal gets its three standard streams and no other descriptor of infector.
      -}
      RunCabal [String] (Map String String) FilePath (Waited (Maybe ProcessEnding) -> next)
    | {- | The names of the entries directly in this directory, in any order.
      The directory must exist: a path that doesn't exist or isn't a directory is a failure that ends the run.
      A trace directory or the capture directory that vanished after the program made it thus ends the run, and never reads as a directory without entries.
      -}
      DirectoryEntries FilePath ([FilePath] -> next)
    | {- | The names of the entries directly in this directory that are directories themselves, in any order.
      The request takes each entry's own status, so a symbolic link never counts, whatever it leads to.
      The directory must exist: a path that doesn't exist or isn't a directory is a failure that ends the run.
      -}
      DirectoriesIn FilePath ([FilePath] -> next)
    | {- | The paths of the regular files below this directory at any depth, each as this directory, a @/@, and the path below it, in any order.
      The request resolves the directory that it names like any path, so it walks a link to a directory through the link's target.
      The walk follows no symbolic link below that directory, so it never enters a link to a directory there and never lists a link to a file.
      A path that leads nowhere or names no directory gives the empty list.
      A path leads nowhere when a component is missing, when a component is no directory, or when its links loop.
      A directory below it that the interpreter can't list is a failure, and a failure ends the run.
      -}
      RegularFilesBelow FilePath ([FilePath] -> next)
    | -- | Regular files under the selected output directories, without following symbolic links below the root.
      RegularFilesInSubtrees FilePath (Set FilePath) ([FilePath] -> next)
    | -- | Let Cabal register a cached local library again if its package database points to another build.
      RefreshCabalRegistration FilePath Text UnitId FilePath next
    | {- | Run a suite with exactly the run's executable, arguments, working directory, and environment, and with a standard input at its end from the start.
      The interpreter creates or truncates the two files, and the suite's standard output goes to the first and its standard error to the second.
      The answer is the process's ending, or nothing when the suite didn't start, which the program decides on.
      Every failure before the process exists means that the suite didn't start.
      That covers a missing or non-executable executable, a missing working directory, and an output file that the interpreter can't create.
      After a suite that didn't start, each output file is absent or empty.
      The suite starts in a process group of its own, which an interruption kills with @SIGKILL@ before the answer.
      When an exception interrupts the wait for the process, the interpreter kills the group and reaps the process and passes the exception on, so no zombie remains.
      The process gets its three standard streams and no other descriptor of infector.
      -}
      RunSuite SuiteRun FilePath FilePath (Waited (Maybe ProcessEnding) -> next)
    | -- | The commit that Git resolves this reference to in the project at this root.
      ResolveGitCommit FilePath String (Waited (Maybe GitCommit) -> next)
    | -- | Inclusive working tree line intervals for each source compared with the resolved commit.
      ReadChangedLines FilePath GitCommit [SourcePath] (Waited (Map SourcePath [(Int, Int)]) -> next)
    | MonotonicNanoseconds (Nanoseconds -> next)
    | {- | Start a suite in a process group, and bound its runtime in microseconds and its two output files together by @outputLimitBytes@.
      The deadline, the cap, and an interruption each end the group.
      The answer names the interrupting signal that ended the suite's process, if one did, as 'deadlineRunEnding' takes it from the process's ending.
      -}
      RunWithDeadline Int SuiteRun FilePath FilePath (Waited (Maybe DeadlineRunEnding) -> next)
    | {- | Start the new runs and deliver one completion through its continuation.
      The request lists each outstanding run once, including those left over from the preceding request.
      The program may update their continuations between completions.
      When the program exits, the interpreter stops and joins any workers still running.
      -}
      AwaitRun (NonEmpty (ScheduledRun next))
    | {- | Write these lines to infector's standard error, each with a line feed, and flush them before the next request.
      A standard error that can't take them is no failure, and the request drops the lines then.
      It has no answer, and nothing about it ends the run.
      -}
      WriteProgress [Text] next
    deriving stock (Functor)

-- | The 'RunSuite' of a run with these output files.
suiteRunStep :: SuiteRun -> SuiteOutputPaths -> (Waited (Maybe ProcessEnding) -> next) -> Step next
suiteRunStep run outputs = RunSuite run (suiteStandardOutput outputs) (suiteStandardError outputs)

-- | The 'RunWithDeadline' of a run with this deadline and these output files.
deadlineRunStep :: Microseconds -> SuiteRun -> SuiteOutputPaths -> (Waited (Maybe DeadlineRunEnding) -> next) -> Step next
deadlineRunStep deadline run outputs = RunWithDeadline (microsecondsCount deadline) run (suiteStandardOutput outputs) (suiteStandardError outputs)

-- | The 'ScheduledRun' of a run with this deadline and these output files.
scheduledSuiteRun :: Microseconds -> SuiteRun -> SuiteOutputPaths -> (Nanoseconds -> Nanoseconds -> Waited (Maybe DeadlineRunEnding) -> next) -> ScheduledRun next
scheduledSuiteRun deadline run outputs continue = ScheduledRun (microsecondsCount deadline) run (suiteStandardOutput outputs) (suiteStandardError outputs) (\start end -> continue (Nanoseconds start) (Nanoseconds end))

-- | The program that performs one request and finishes with its answer.
request :: Step a -> Program a
request step = Perform (fmap Finish step)

-- | The temporary file of a @WriteFileAtomically@ or a @WriteFileDurably@ of the file at this path: a full stop, the file's name, and @.tmp@, in the file's directory.
temporaryPath :: FilePath -> FilePath
temporaryPath path = case break (== '/') (reverse path) of
    (name, directory) -> reverse directory <> "." <> reverse name <> ".tmp"

{- | The line that the interpreter prints when this request fails in a way that its answer doesn't carry, and then ends the run with the status 5.
Every request has one, also a request whose answer carries the failures that its documentation names.
The interpreter never prints the lines of @ReadFileBytes@, @WriteFileAtomically@, @WriteFileDurably@, and @AppendDurably@, since every failure of input or output of those four is an answer.
It never prints the line of @WriteProgress@ either, since that request drops its lines on every such failure.
Each line starts with @infector: @, names the request's directory, path, or executable through @inertText@, and holds no value of the environment.
-}
abortLine :: Step next -> Text
abortLine step = case step of
    CanonicalWorkingDirectory _ -> line "can't resolve the working directory"
    RegularFilesIn directory _ -> line ("can't list the regular files in " <> inert directory)
    ReadFileBytes path _ -> line ("can't read the file " <> inert path)
    InterfaceUsesManifest _ path _ _ -> line ("can't verify the compiler interface for " <> inert path)
    ReadInterfaceEvidence _ path _ _ -> line ("can't read the compiler interface " <> inert path)
    ExistingRegularFiles directory _ _ -> line ("can't check which source files exist below " <> inert directory)
    ResolveReportDestination path _ -> line ("can't resolve the report destination " <> inert path)
    CanonicalPath path _ -> line ("can't resolve the canonical path of " <> inert path)
    EnvironmentEntries _ -> line "can't read the environment"
    RandomBytes _ _ -> line "can't get random bytes"
    ExecutablePath _ -> line "can't find the path of the infector executable"
    MakeDirectories directories _ -> line ("can't make the directories " <> Text.intercalate ", " (map inert directories))
    MakeNewDirectory directory _ -> line ("can't make the directory " <> inert directory)
    RemoveRuns directory _ _ -> line ("can't remove the earlier runs in " <> inert directory)
    WriteFileAtomically path _ _ -> line ("can't write the file " <> inert path)
    WriteFileDurably path _ _ -> line ("can't write the file " <> inert path)
    RemoveTemporary path _ -> line ("can't remove the temporary file of " <> inert path)
    AppendDurably path _ _ -> line ("can't append to the file " <> inert path)
    ProvisionPlugin{} -> line "can't provision the bundled plugin"
    ReadProjectCompiler{} -> line "can't find the compiler selected by Cabal"
    RegisteredPluginLibrary{} -> line "can't locate the registered plugin library"
    RunCabal{} -> line "can't run cabal"
    DirectoryEntries directory _ -> line ("can't list " <> inert directory)
    DirectoriesIn directory _ -> line ("can't list the directories in " <> inert directory)
    RegularFilesBelow directory _ -> line ("can't walk " <> inert directory)
    RegularFilesInSubtrees directory _ _ -> line ("can't walk " <> inert directory)
    RefreshCabalRegistration _ _ _ directory _ -> line ("can't refresh the Cabal registration for " <> inert directory)
    ResolveGitCommit _ reference _ -> line ("can't resolve Git revision " <> inert reference)
    ReadChangedLines _ (GitCommit commit) _ _ -> line ("can't read Git changes since " <> inert commit)
    MonotonicNanoseconds _ -> line "can't read the monotonic clock"
    RunWithDeadline _ run _ _ _ -> line ("can't run the suite " <> inert (runExecutable run))
    AwaitRun _ -> line "can't run suites concurrently"
    RunSuite run _ _ _ -> line ("can't run the suite " <> inert (runExecutable run))
    WriteProgress _ _ -> line "can't write to standard error"
  where
    line :: Text -> Text
    line = ("infector: " <>)

    inert :: FilePath -> Text
    inert = inertText EscapeLineFeeds
