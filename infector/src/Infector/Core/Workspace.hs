{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The paths of a campaign's workspace below the project root, each a pure function of the root, the session digest, and the run id.
The module also gives the path of a name in a directory and the file of a report target, so the campaign program joins no path itself.
The paths join their parts with @/@, since this module imports nothing below @System@.
The workspace keeps a journal of the runs of mutants, and the module gives the journal's format and the records that a campaign takes instead of a run.
-}
module Infector.Core.Workspace (
    buildDirectory,
    gitignorePath,
    gitignoreContent,
    planPath,
    manifestDirectory,
    isManifestFile,
    pathIn,
    projectPath,
    reportPath,
    sessionFilePath,
    sessionsDirectory,
    runsDirectory,
    runDirectory,
    earlierRuns,
    captureDirectory,
    numberedSuites,
    baselineTraceDirectory,
    suiteTemporaryDirectory,
    suiteCoverageFile,
    BaselineOutputPaths (..),
    baselineOutputPaths,
    MutantRunPaths (..),
    mutantRunPaths,
    journalPath,
    CampaignInput (..),
    inputName,
    CampaignInputs,
    campaignInputs,
    differingInputs,
    JournalRecord (..),
    journalRunPaths,
    journalFormat,
    encodeJournalRecord,
    JournalLine (..),
    decodeJournal,
    JournalReuse (..),
    journalReuse,
) where

import Control.Monad (unless, (<=<), (>=>))
import Data.Aeson (Object, Series, Value, eitherDecodeStrict, pairs, (.=))
import Data.Aeson.Encoding (encodingToLazyByteString, pair)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as Lazy
import Data.Either (fromRight)
import Data.Kind (Type)
import Data.List (find, isPrefixOf, isSuffixOf, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.CaptureProtocol (RunId (RunId))
import Infector.Core.JsonMembers (Fault, formatFault, integer, member, objectOf, string)
import Infector.Core.Result (RunEnding (ExceededOutputLimit, Failed, Passed, TimedOut), RunObservation (RunObservation, runEnding, runWitness), Witness (Unwitnessed, Witnessed))
import Infector.Protocol.Digest (Digest, parseDigest, renderDigest)
import Infector.Protocol.MutantIdentity (MutantId, parseMutantId, renderMutantId)
import Infector.Protocol.Session (SessionDigest, sessionFileName)

-- | The build directory @dist-infector@ in the project root.
buildDirectory :: FilePath -> FilePath
buildDirectory root = root </> "dist-infector"

-- | The file @.gitignore@ in the build directory.
gitignorePath :: FilePath -> FilePath
gitignorePath root = buildDirectory root </> ".gitignore"

-- | The content of that file, @*@ and a line feed, which keeps the whole build directory out of git.
gitignoreContent :: ByteString
gitignoreContent = "*\n"

-- | The build plan that cabal writes, @cache/plan.json@ in the build directory.
planPath :: FilePath -> FilePath
planPath root = buildDirectory root </> "cache" </> "plan.json"

-- | The directory @build@ in the build directory, below which the plugin writes its manifests.
manifestDirectory :: FilePath -> FilePath
manifestDirectory root = buildDirectory root </> "build"

-- | Joins two parts of a path with @/@.
(</>) :: FilePath -> FilePath -> FilePath
parent </> child = parent <> "/" <> child

infixr 5 </>

-- | The path of an entry's name, or of a path relative to this directory, in this directory.
pathIn :: FilePath -> FilePath -> FilePath
pathIn = (</>)

-- | Resolve a command-line path from the directory where the campaign started.
projectPath :: FilePath -> FilePath -> FilePath
projectPath root target
    | "/" `isPrefixOf` target = target
    | otherwise = root </> target

-- | The report destination in the project.
reportPath :: FilePath -> FilePath -> FilePath
reportPath = projectPath

-- | Whether a file below the manifest directory is a manifest: its name ends in @.infector.json@.
isManifestFile :: FilePath -> Bool
isManifestFile = isSuffixOf ".infector.json"

-- | The session file in the sessions directory, with the name that @sessionFileName@ gives.
sessionFilePath :: FilePath -> SessionDigest -> FilePath
sessionFilePath root digest = sessionsDirectory root </> sessionFileName digest

-- | The session files live in @dist-infector\/infector\/sessions@.
sessionsDirectory :: FilePath -> FilePath
sessionsDirectory root = infectorDirectory root </> "sessions"

-- | The directory @dist-infector/infector@, which holds infector's own files.
infectorDirectory :: FilePath -> FilePath
infectorDirectory root = buildDirectory root </> "infector"

-- | Each run has a directory under @dist-infector\/infector\/runs@.
runsDirectory :: FilePath -> FilePath
runsDirectory root = infectorDirectory root </> "runs"

-- | The directory of the run with this id below the runs directory, named by the run id's 16 lowercase hexadecimal digits.
runDirectory :: FilePath -> RunId -> FilePath
runDirectory root (RunId run) = runsDirectory root </> Text.unpack (renderDigest run)

{- | The earlier runs among the entries of the runs directory, given the current run's id and the entries' names, in ascending order without repeats.
An entry belongs to an earlier run when its name is 16 lowercase hexadecimal digits other than the current run id's.
The program removes them when a run starts, so the current run never belongs to them, and neither does an entry with another name.
The result holds run ids, so the program parses no name and can't name a path of its own choosing for a removal.
-}
earlierRuns :: RunId -> [FilePath] -> [RunId]
earlierRuns current entries = Set.toAscList (Set.fromList [run | entry <- entries, Right digest <- [parseDigest (Text.pack entry)], let run = RunId digest, run /= current])

-- | The capture directory @captures@ in a run's directory.
captureDirectory :: FilePath -> FilePath
captureDirectory run = run </> "captures"

-- | Each suite's value with the suite's number, its position in the ascending order of the suites' ids counted from 1, so no suite lacks a number.
numberedSuites :: Map Text a -> Map Text (Int, a)
numberedSuites suites = snd (Map.mapAccum (\number value -> (number + 1, (number, value))) 1 suites)

-- | The trace directory of the baseline of the suite with this number, @baseline/\<number\>@ in a run's directory.
baselineTraceDirectory :: FilePath -> Int -> FilePath
baselineTraceDirectory run number = run </> "baseline" </> show number

-- | Keep temporary files outside the directory that holds activation witnesses.
suiteTemporaryDirectory :: FilePath -> FilePath
suiteTemporaryDirectory trace = trace <> ".tmp"

-- | Each invocation of a coverage-enabled executable writes its own counters.
suiteCoverageFile :: FilePath -> FilePath
suiteCoverageFile trace = trace <> ".tix"

-- | The files that hold a baseline's standard output and standard error.
type BaselineOutputPaths :: Type
data BaselineOutputPaths = BaselineOutputPaths
    { baselineOutputStandardOutput :: FilePath
    , baselineOutputStandardError :: FilePath
    }
    deriving stock (Eq, Show)

{- | The output files of the baseline of the suite with this number, @baseline/\<number\>.stdout@ and @baseline/\<number\>.stderr@ in a run's directory.
They sit beside the trace directory and never inside it, since every name in a trace directory counts as a traced mutant.
-}
baselineOutputPaths :: FilePath -> Int -> BaselineOutputPaths
baselineOutputPaths run number = BaselineOutputPaths (baselineTraceDirectory run number <> ".stdout") (baselineTraceDirectory run number <> ".stderr")

-- | The paths of one run of a mutant in a suite.
type MutantRunPaths :: Type
data MutantRunPaths = MutantRunPaths
    { mutantRunTrace :: FilePath
    , mutantRunStandardOutput :: FilePath
    , mutantRunStandardError :: FilePath
    }
    deriving stock (Eq, Show)

{- | The paths of the run of this mutant in the suite with this number, in a run's directory.
The files are @trace@, @stdout@ and @stderr@ in @mutants\/\<mutant id\>\/\<number\>@.
-}
mutantRunPaths :: FilePath -> MutantId -> Int -> MutantRunPaths
mutantRunPaths run mutant number =
    MutantRunPaths
        { mutantRunTrace = directory </> "trace"
        , mutantRunStandardOutput = directory </> "stdout"
        , mutantRunStandardError = directory </> "stderr"
        }
  where
    directory :: FilePath
    directory = run </> "mutants" </> Text.unpack (renderMutantId mutant) </> show number

{- | The journal @journal.jsonl@ in @dist-infector\/infector@, beside the runs directory, which a campaign never removes.
It holds one record of each completed run of a mutant, as one line of JSON.
-}
journalPath :: FilePath -> FilePath
journalPath root = infectorDirectory root </> "journal.jsonl"

-- | An input that the campaigns of a project share and that a run's outcome may follow from, which a record names by its digest.
type CampaignInput :: Type
data CampaignInput
    = -- | The bytes of the running @infector@ executable, which decides how a run counts.
      ToolInput
    | -- | The identities of the plugins in the build's current manifests.
      PluginInput
    | -- | The compiler of the build plan, its platform, and the bundled plugin's interface.
      CompilerInput
    | -- | The unit ids of the build for the tests.
      UnitsInput
    | -- | The bytes of the build's current manifests.
      ManifestsInput
    | -- | The session and the hashes of the mutable sources.
      SourcesInput
    | -- | Each suite's arguments, working directory, and the changes of its environment that the capture kept.
      EnvironmentInput
    deriving stock (Bounded, Enum, Eq, Ord, Show)

-- | The name of an input in a record and in a line that names the inputs that changed.
inputName :: CampaignInput -> Text
inputName input = case input of
    ToolInput -> "tool"
    PluginInput -> "plugin"
    CompilerInput -> "compiler"
    UnitsInput -> "units"
    ManifestsInput -> "manifests"
    SourcesInput -> "sources"
    EnvironmentInput -> "environment"

-- | The digest of each input, every input present by construction.
type CampaignInputs :: Type
newtype CampaignInputs = CampaignInputs (Map CampaignInput Digest)
    deriving stock (Eq, Show)

-- | The inputs that give each input the digest of this function.
campaignInputs :: (CampaignInput -> Digest) -> CampaignInputs
campaignInputs digest = CampaignInputs (Map.fromList [(input, digest input) | input <- [minBound .. maxBound]])

-- | The inputs whose digests differ between the two, in the order of the inputs.
differingInputs :: CampaignInputs -> CampaignInputs -> [CampaignInput]
differingInputs (CampaignInputs these) (CampaignInputs those) = [input | input <- [minBound .. maxBound], Map.lookup input these /= Map.lookup input those]

{- | The record of one completed run of a mutant in a suite.
It holds everything that decides whether a later campaign may take the run's observation instead of a run, and where the run's output files lie.
A record never depends on the order of the runs, so records of runs in any order decode to the same records.
-}
type JournalRecord :: Type
data JournalRecord = JournalRecord
    { recordMutant :: MutantId
    , recordSuite :: Text
    , recordExecutable :: Digest
    -- ^ The digest of the bytes of the suite's executable.
    , recordInputs :: CampaignInputs
    , recordRun :: RunId
    -- ^ The campaign's run, whose directory holds the run's output files.
    , recordNumber :: Int
    -- ^ The suite's number in that run.
    , recordObservation :: RunObservation
    }
    deriving stock (Eq, Show)

-- | The paths of the run that a record names, below the project root.
journalRunPaths :: FilePath -> JournalRecord -> MutantRunPaths
journalRunPaths root record = mutantRunPaths (runDirectory root (recordRun record)) (recordMutant record) (recordNumber record)

-- | The number of the format of the records that this module writes and reads, which each record carries.
journalFormat :: Int
journalFormat = 1

{- | The record as one line of JSON with a line feed at its end, its members in a fixed order.
JSON escapes every control character in a string, so the line holds no other line feed.
-}
encodeJournalRecord :: JournalRecord -> ByteString
encodeJournalRecord record =
    Lazy.toStrict (encodingToLazyByteString (pairs members)) <> "\n"
  where
    CampaignInputs inputs = recordInputs record
    RunId run = recordRun record
    members :: Series
    members =
        "format" .= journalFormat
            <> "mutant" .= renderMutantId (recordMutant record)
            <> "suite" .= recordSuite record
            <> "executable" .= renderDigest (recordExecutable record)
            <> pair "inputs" (pairs (foldMap (\(input, digest) -> Key.fromText (inputName input) .= renderDigest digest) (Map.toAscList inputs)))
            <> "run" .= renderDigest run
            <> "number" .= recordNumber record
            <> "ending" .= endingName (runEnding (recordObservation record))
            <> "witness" .= witnessName (runWitness (recordObservation record))

endingName :: RunEnding -> Text
endingName ending = case ending of
    Passed -> "passed"
    Failed -> "failed"
    TimedOut -> "timed-out"
    ExceededOutputLimit -> "exceeded-output-limit"

witnessName :: Witness -> Text
witnessName witness = case witness of
    Witnessed -> "witnessed"
    Unwitnessed -> "unwitnessed"

-- | What one complete line of a journal holds.
type JournalLine :: Type
data JournalLine
    = JournalEntry JournalRecord
    | -- | A record of a format with this number, which this module can't read.
      UnknownFormat Int
    | -- | A line that holds no record with a format number, or a record of this format with a member that's missing, extra, or wrong.
      MalformedLine
    deriving stock (Eq, Show)

{- | Each complete line of the journal's bytes as what it holds, in the journal's order.
A line is complete when a line feed ends it.
The bytes after the last line feed count as absent, as a write that stopped in the middle leaves them.
No line makes the decoding fail: every line gives an outcome of its own.
-}
decodeJournal :: ByteString -> [JournalLine]
decodeJournal = map decodeLine . reverse . drop 1 . reverse . Char8.split '\n'
  where
    decodeLine :: ByteString -> JournalLine
    decodeLine line = either (const MalformedLine) (fromRight MalformedLine . readLine) (eitherDecodeStrict line)

    readLine :: Value -> Either (Fault ()) JournalLine
    readLine = objectOf $ \members -> do
        format <- member "format" integer members
        if format /= journalFormat then pure (UnknownFormat format) else JournalEntry <$> readRecord members

    readRecord :: Object -> Either (Fault ()) JournalRecord
    readRecord members = do
        exactly ["format", "mutant", "suite", "executable", "inputs", "run", "number", "ending", "witness"] members
        JournalRecord
            <$> member "mutant" (parsed parseMutantId <=< string) members
            <*> member "suite" string members
            <*> member "executable" digest members
            <*> member "inputs" (objectOf readInputs) members
            <*> member "run" (fmap RunId . digest) members
            <*> member "number" (integer >=> positive) members
            <*> (RunObservation <$> member "ending" (named endingName <=< string) members <*> member "witness" (named witnessName <=< string) members)

    readInputs :: Object -> Either (Fault ()) CampaignInputs
    readInputs members = do
        exactly (map inputName [minBound .. maxBound]) members
        CampaignInputs . Map.fromList <$> traverse (\input -> (input,) <$> member (inputName input) digest members) [minBound .. maxBound]

    exactly :: [Text] -> Object -> Either (Fault ()) ()
    exactly keys members = unless (Set.fromList (map Key.toText (KeyMap.keys members)) == Set.fromList keys) (Left (formatFault ()))

    digest :: Value -> Either (Fault ()) Digest
    digest = parsed parseDigest <=< string

    positive :: Int -> Either (Fault ()) Int
    positive number = if number > 0 then Right number else Left (formatFault ())

    parsed :: (Text -> Either rejection a) -> Text -> Either (Fault ()) a
    parsed parse = either (const (Left (formatFault ()))) Right . parse

    named :: (Bounded a, Enum a) => (a -> Text) -> Text -> Either (Fault ()) a
    named name text = maybe (Left (formatFault ())) Right (find ((== text) . name) [minBound .. maxBound])

-- | What a journal gives a campaign.
type JournalReuse :: Type
data JournalReuse = JournalReuse
    { journalKept :: [JournalRecord]
    -- ^ The newest record of each pair whose inputs, executable, and run still hold, in the journal's order, which the journal keeps.
    , journalReused :: Map (MutantId, Text) JournalRecord
    -- ^ Those records by their pair of a mutant and a suite, without the requested mutant's, which the campaign takes instead of runs.
    , journalChangedInputs :: [CampaignInput]
    -- ^ The inputs in which the journal's newest record differs from the campaign's.
    , journalChangedSuites :: [Text]
    -- ^ When the newest record has the campaign's inputs, each suite whose newest record with those inputs names another executable.
    }
    deriving stock (Eq, Show)

{- | What these records give a campaign with these inputs, these executables of its suites, these runs present, and this requested mutant.
A record holds when it has the campaign's inputs and its suite's executable, and its run is present, so its output files are still there.
The newest record of a pair is the one that comes last, and the selection of mutants plays no part except that the requested mutant always runs.
-}
journalReuse :: CampaignInputs -> Map Text Digest -> Set RunId -> Maybe MutantId -> [JournalRecord] -> JournalReuse
journalReuse inputs executables present requested records =
    JournalReuse
        { journalKept = kept
        , journalReused = Map.fromList [(pairOf record, record) | record <- kept, Just (recordMutant record) /= requested]
        , journalChangedInputs = changedInputs
        , journalChangedSuites = if null changedInputs then changedSuites else []
        }
  where
    pairOf :: JournalRecord -> (MutantId, Text)
    pairOf record = (recordMutant record, recordSuite record)

    holds :: JournalRecord -> Bool
    holds record = recordInputs record == inputs && Map.lookup (recordSuite record) executables == Just (recordExecutable record) && Set.member (recordRun record) present

    kept :: [JournalRecord]
    kept = map snd (sortOn fst (Map.elems (Map.fromList [(pairOf record, (position, record)) | (position, record) <- zip [0 :: Int ..] records, holds record])))

    changedInputs :: [CampaignInput]
    changedInputs = case reverse records of
        newest : _ -> differingInputs (recordInputs newest) inputs
        [] -> []

    changedSuites :: [Text]
    changedSuites = [suite | (suite, recorded) <- Map.toAscList (Map.fromList [(recordSuite record, recordExecutable record) | record <- records, recordInputs record == inputs]), Just current <- [Map.lookup suite executables], current /= recorded]
