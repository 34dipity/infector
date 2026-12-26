{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Campaign arguments, help requests, and usage errors for the @infector@ executable.
module Infector.Core.CommandLine (
    Command (CampaignCommand, RunCommand, GroupedRunCommand, ShowHelp),
    RunSettings (RunSettings),
    runGrouping,
    runJournal,
    runJobs,
    runMinimumScore,
    runDeadlinePolicy,
    runSuites,
    DeadlinePolicy,
    defaultDeadlinePolicy,
    deadlineFactor,
    deadlineFloor,
    parseTimeoutFactor,
    parseTimeoutFloor,
    MinimumScore,
    parseMinimumScore,
    renderMinimumScore,
    minimumScoreFraction,
    JournalUse (..),
    RunOptions (..),
    Grouping (..),
    PluginLocation (..),
    ReportRequest (..),
    parseCommandLine,
    replayCommand,
    replayCommandUnder,
    UsageError (..),
    renderUsageError,
    usageText,
    requestsVersion,
    versionLine,
) where

import Control.Monad (foldM)
import Data.ByteString qualified as Bytes
import Data.Char (isAlphaNum, isAscii, isDigit, ord)
import Data.Kind (Type)
import Data.List (isPrefixOf)
import Data.Maybe (catMaybes, maybeToList)
import Data.Ratio ((%))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Version (showVersion)
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Core.EnvironmentChange (unicodeText)
import Infector.Core.InertText (LineFeeds (EscapeLineFeeds), inertText, steersTerminal)
import Infector.Protocol.MutantIdentity (MutantId, parseMutantId, renderMutantId)
import Numeric (showOct)
import PackageInfo_infector (version)

-- | What the command line asks @infector@ to do.
type Command :: Type
data Command
    = -- | Run a campaign on the project in the working directory.
      CampaignCommand RunSettings RunOptions
    | ShowHelp
    deriving stock (Eq, Show)

-- | Match an ungrouped campaign or construct one with the default job limit.
pattern RunCommand :: JournalUse -> RunOptions -> Command
pattern RunCommand journal options <- CampaignCommand (RunSettings MeasureIndividually journal _) options
  where
    RunCommand journal options = CampaignCommand (RunSettings MeasureIndividually journal 1) options

-- | Match a grouped campaign or construct one with the default job limit.
pattern GroupedRunCommand :: JournalUse -> RunOptions -> Command
pattern GroupedRunCommand journal options <- CampaignCommand (RunSettings GroupDuplicates journal _) options
  where
    GroupedRunCommand journal options = CampaignCommand (RunSettings GroupDuplicates journal 1) options

{-# COMPLETE RunCommand, GroupedRunCommand, ShowHelp #-}

-- | How to measure the selection in t'RunOptions' and check its score.
type RunSettings :: Type
data RunSettings = GatedRunSettings
    { runGrouping :: Grouping
    -- ^ Whether to measure one representative for proven duplicates.
    , runJournal :: JournalUse
    -- ^ Whether to reuse measurements from the journal.
    , runJobs :: Int
    -- ^ The positive limit on simultaneous suite runs.
    , runMinimumScore :: Maybe MinimumScore
    -- ^ The threshold from @--min-score@, or 'Nothing' for the default gate.
    , runDeadlinePolicy :: DeadlinePolicy
    -- ^ The factor and the floor of each suite's deadline, which @--timeout-factor@ and @--timeout-floor@ give.
    , runSuites :: Set Text
    -- ^ The ids of the suites to run, one from each @--suite@, where the empty set means every suite.
    }
    deriving stock (Eq, Show)

-- | Match any settings or construct settings with the default gate, the default deadlines, and every suite.
pattern RunSettings :: Grouping -> JournalUse -> Int -> RunSettings
pattern RunSettings grouping journal jobs <- GatedRunSettings grouping journal jobs _ _ _
  where
    RunSettings grouping journal jobs = GatedRunSettings grouping journal jobs Nothing defaultDeadlinePolicy Set.empty

{-# COMPLETE RunSettings #-}

-- | An inclusive score threshold with its original spelling and exact percentage.
type MinimumScore :: Type
data MinimumScore = MinimumScore Text Integer Integer
    deriving stock (Eq, Show)

{- | Parse an unsigned decimal percentage from 0 to 100 inclusive, which 'unsignedDecimal' reads.
The parser preserves leading and trailing zeros.
-}
parseMinimumScore :: String -> Maybe MinimumScore
parseMinimumScore value = do
    (numerator, places) <- unsignedDecimal value
    let scale :: Integer
        scale = 10 ^ places
    if numerator <= 100 * scale then Just (MinimumScore (Text.pack value) numerator scale) else Nothing

{- | The digits of an unsigned decimal number as one integer, and the count of its fractional digits.
The integer part needs at least one ASCII digit.
A period requires at least one fractional digit.
-}
unsignedDecimal :: String -> Maybe (Integer, Int)
unsignedDecimal value = case break (== '.') value of
    (whole, []) -> digitsOf whole ""
    (whole, _ : fraction@(_ : _)) -> digitsOf whole fraction
    _ -> Nothing
  where
    digitsOf :: String -> String -> Maybe (Integer, Int)
    digitsOf whole fraction
        -- 'isDigit' accepts the ASCII digits alone.
        | not (null whole) && all isDigit (whole <> fraction) = Just (foldl' (\total digit -> 10 * total + toInteger (ord digit - ord '0')) 0 (whole <> fraction), length fraction)
        | otherwise = Nothing

{- | The factor and the floor in microseconds that give each suite's deadline, each with the spelling of the option that named it.
'parseTimeoutFactor' alone changes the factor, so it's at least 1, and 'parseTimeoutFloor' alone changes the floor, so it isn't negative.
A bound without a spelling is the default's, and 'replayCommandUnder' repeats each spelling as the command line gave it.
-}
type DeadlinePolicy :: Type
data DeadlinePolicy = DeadlinePolicy (Rational, Maybe String) (Integer, Maybe String)
    deriving stock (Eq, Show)

-- | The policy of a campaign without a timeout option: a factor of 3 and a floor of five seconds.
defaultDeadlinePolicy :: DeadlinePolicy
defaultDeadlinePolicy = DeadlinePolicy (3, Nothing) (5000000, Nothing)

-- | The factor that a suite's baseline duration takes, which is at least 1.
deadlineFactor :: DeadlinePolicy -> Rational
deadlineFactor (DeadlinePolicy (factor, _) _) = factor

-- | The floor of a deadline in microseconds, which isn't negative.
deadlineFloor :: DeadlinePolicy -> Integer
deadlineFloor (DeadlinePolicy _ (floorMicroseconds, _)) = floorMicroseconds

{- | The policy with the factor that this value spells: an unsigned decimal number of at least 1, which 'unsignedDecimal' reads.
A factor below 1 would end a run that takes as long as its baseline.
The policy keeps the value as the factor's spelling.
-}
parseTimeoutFactor :: String -> DeadlinePolicy -> Maybe DeadlinePolicy
parseTimeoutFactor value (DeadlinePolicy _ floored) = do
    (digits, places) <- unsignedDecimal value
    let factor :: Rational
        factor = digits % 10 ^ places
    if factor >= 1 then Just (DeadlinePolicy (factor, Just value) floored) else Nothing

{- | The policy with the floor that this value spells: an unsigned decimal number of seconds, which 'unsignedDecimal' reads.
At most six fractional digits may follow the period, so the floor is a whole number of microseconds.
The policy keeps the value as the floor's spelling.
-}
parseTimeoutFloor :: String -> DeadlinePolicy -> Maybe DeadlinePolicy
parseTimeoutFloor value (DeadlinePolicy factored _) = do
    (digits, places) <- unsignedDecimal value
    if places <= 6 then Just (DeadlinePolicy factored (digits * 10 ^ (6 - places), Just value)) else Nothing

-- | The exact spelling of the threshold.
renderMinimumScore :: MinimumScore -> Text
renderMinimumScore (MinimumScore text _ _) = text

-- | The percentage as a numerator and a power of ten.
minimumScoreFraction :: MinimumScore -> (Integer, Integer)
minimumScoreFraction (MinimumScore _ numerator scale) = (numerator, scale)

-- | Whether the campaign takes the journal's records instead of runs, which @--fresh@ decides.
type JournalUse :: Type
data JournalUse
    = -- | Take each record whose inputs match instead of its run.
      ReuseJournal
    | -- | Take no record and start another journal.
      DiscardJournal
    deriving stock (Eq, Show)

-- | Whether the campaign measures equivalent edits individually.
type Grouping :: Type
data Grouping
    = -- | Measure each selected edit independently.
      MeasureIndividually
    | -- | Measure a conclusive representative when the reaching suites match.
      GroupDuplicates
    deriving stock (Eq, Show)

-- | The options of @run@.
type RunOptions :: Type
data RunOptions = RunOptions
    { optionPlugin :: Maybe PluginLocation
    , optionMutant :: Maybe MutantId
    , optionMutatePackage :: Maybe Text
    , optionSince :: Maybe String
    , optionReports :: [ReportRequest]
    -- ^ The reports to write, from each @--report@ in their order.
    }
    deriving stock (Eq, Show)

-- | The registration that GHC loads for the campaign.
type PluginLocation :: Type
data PluginLocation = PluginLocation FilePath UnitId
    deriving stock (Eq, Show)

-- | A report that @run@ writes.
type ReportRequest :: Type
data ReportRequest
    = -- | The native report in JSON at this path, from @--report json=PATH@.
      JsonReport {reportDestination :: FilePath}
    | -- | The Stryker mutation testing report from @--report stryker=PATH@.
      StrykerReport {reportDestination :: FilePath}
    deriving stock (Eq, Ord, Show)

{- | The command of these arguments, or the usage error.

The first argument selects a campaign or requests help.
An explicit help flag at an option boundary takes precedence over campaign validation.
An option takes its value after @=@ in the same argument, or else as the next argument, whatever that argument looks like.
The two plugin options may be supplied together to override the bundled plugin.
@--suite@ may appear any number of times, and its value is the id of a test suite, such as @layout:test:layout-test@.
@--report@ may appear any number of times, and its value is a format, @=@, and a path, where the format is @json@ or @stryker@.
@--group-duplicates@ and @--fresh@ take no value, and each may appear once.
@--jobs@ takes a positive decimal value that fits in an 'Int' and defaults to one.
@--min-score@ takes a percentage that 'parseMinimumScore' accepts, and it may appear once.
@--timeout-factor@ takes an unsigned decimal number of at least 1, which may have a fraction, and it may appear once.
@--timeout-floor@ takes an unsigned decimal number of seconds with at most six fractional digits, and it may appear once.
An empty value fails with 'EmptyValue' before any other rule for that value, and an unknown option fails with 'UnknownOption' whether a value follows it or not.
A bare @--@ is an unknown option too, since @run@ takes no argument that isn't an option.
A value of @--plugin-unit-id@ with a lone surrogate, which GHC gives for bytes that aren't UTF-8, fails with 'UnitIdNotUnicode'.
The package database and a report's path stay as given, since a path needs no valid Unicode.
A value of @--report@ without @=@ fails with 'ReportWithoutPath', and an empty path fails with 'EmptyValue'.
Apart from those two orders, when more than one error applies, the parser names one of them, and which one stays unspecified.
-}
parseCommandLine :: [String] -> Either UsageError Command
parseCommandLine arguments = case arguments of
    [] -> Left NoCommand
    ["help"] -> Right ShowHelp
    ["help", "run"] -> Right ShowHelp
    "run" : rest
        | hasHelpFlag rest -> Right ShowHelp
        | otherwise -> optionValues rest >>= runCommand
    _ | any isHelpFlag arguments -> Right ShowHelp
    ["help", topic] -> Left (UnknownCommand topic)
    command : _ -> Left (UnknownCommand command)

isHelpFlag :: String -> Bool
isHelpFlag argument = argument `elem` ["-h", "--help"]

-- | The first value without this flag among the options, and the second with it, where a repeated flag is a usage error.
flagOf :: RunOption -> a -> a -> [(RunOption, String)] -> Either UsageError a
flagOf flag without with values = case [() | (option, _) <- values, option == flag] of
    [] -> Right without
    [()] -> Right with
    _ -> Left (RepeatedOption (optionName flag))

-- | Skip a value consumed by a named option, including values spelled like help flags.
hasHelpFlag :: [String] -> Bool
hasHelpFlag [] = False
hasHelpFlag (argument : rest)
    | isHelpFlag argument = True
    | Just _ <- lookup argument runOptionNames = hasHelpFlag (drop 1 rest)
    | otherwise = hasHelpFlag rest

-- | An option of @run@.
type RunOption :: Type
data RunOption = PluginPackageDb | PluginUnitId | Mutant | MutatePackage | Suite | Since | Report | Group | Fresh | Jobs | MinScore | TimeoutFactor | TimeoutFloor
    deriving stock (Bounded, Enum, Eq)

-- | The name of an option on the command line.
optionName :: RunOption -> String
optionName option = case option of
    PluginPackageDb -> "--plugin-package-db"
    PluginUnitId -> "--plugin-unit-id"
    Mutant -> "--mutant"
    MutatePackage -> "--mutate-package"
    Suite -> "--suite"
    Since -> "--since"
    Report -> "--report"
    Group -> "--group-duplicates"
    Fresh -> "--fresh"
    Jobs -> "--jobs"
    MinScore -> "--min-score"
    TimeoutFactor -> "--timeout-factor"
    TimeoutFloor -> "--timeout-floor"

-- | Each option of @run@ that takes a value by its name on the command line.
runOptionNames :: [(String, RunOption)]
runOptionNames = [(optionName option, option) | option <- [minBound .. maxBound], option `notElem` valuelessOptions]

-- | The options of @run@ that take no value.
valuelessOptions :: [RunOption]
valuelessOptions = [Group, Fresh]

-- | Replay one reported mutant with the campaign's local package and plugin, in every suite and under the default deadlines.
replayCommand :: RunOptions -> MutantId -> Text
replayCommand = replayCommandUnder (RunSettings MeasureIndividually ReuseJournal 1)

{- | Replay one reported mutant with the campaign's local package and plugin, in the campaign's suites and under its deadlines.
The suites and both timeout options change a mutant's verdict, so the command repeats each of these options that the command line gave.
The suites come in ascending order, and a timeout option keeps its spelling, with the factor before the floor.
A value that steers a terminal goes through a shell variable that the option's position names, since @--suite@ repeats.
-}
replayCommandUnder :: RunSettings -> RunOptions -> MutantId -> Text
replayCommandUnder settings options identifier = case catMaybes bindings of
    [] -> command
    setup ->
        let script = Text.intercalate " && " (setup <> ["exec " <> command <> " \"$@\""])
         in "sh -c " <> shellWord (Text.unpack script) <> " infector"
  where
    command = Text.unwords (["infector", "run"] <> arguments)
    (bindings, arguments) = unzip (zipWith flag [1 ..] flags)
    flags = package <> suites <> [(Mutant, Text.unpack (renderMutantId identifier))] <> foldMap plugin (optionPlugin options) <> timeouts
    suites = [(Suite, Text.unpack name) | name <- Set.toAscList (runSuites settings)]
    DeadlinePolicy (_, factor) (_, floorSeconds) = runDeadlinePolicy settings
    timeouts = [(option, spelling) | (option, Just spelling) <- [(TimeoutFactor, factor), (TimeoutFloor, floorSeconds)]]
    package = [(MutatePackage, Text.unpack name) | name <- maybeToList (optionMutatePackage options)]
    plugin (PluginLocation database (UnitId unit)) = [(PluginPackageDb, database), (PluginUnitId, Text.unpack unit)]
    flag :: Int -> (RunOption, String) -> (Maybe Text, Text)
    flag position (option, value)
        -- A final dot protects trailing line feeds from shell command substitution.
        | any steersTerminal value =
            ( Just (variable <> "=$(printf '" <> foldMap octalCharacter value <> ".')")
            , name <> " \"${" <> variable <> "%.}\""
            )
        | otherwise = (Nothing, name <> " " <> shellWord value)
      where
        name = Text.pack (optionName option)
        variable = "infector_" <> Text.pack (show position)

-- | POSIX printf escapes for UTF-8, including the original byte for a GHC surrogate escape.
octalCharacter :: Char -> Text
octalCharacter character = Text.pack (concatMap (\byte -> '\\' : showOct byte "") bytes)
  where
    bytes
        | '\xDC80' <= character && character <= '\xDCFF' = [fromIntegral (ord character - 0xDC00)]
        | otherwise = Bytes.unpack (encodeUtf8 (Text.singleton character))

shellWord :: String -> Text
shellWord word
    | not (null word) && all plain word = Text.pack word
    | otherwise = "'" <> Text.replace "'" "'\\''" (Text.pack word) <> "'"
  where
    plain character = isAscii character && (isAlphaNum character || character `elem` ("-._/+" :: String))

{- | The options after the command, each with its nonempty value, in the order of the arguments.
An option takes its value after @=@ in the same argument, or else as the next argument.
-}
optionValues :: [String] -> Either UsageError [(RunOption, String)]
optionValues arguments = case arguments of
    [] -> Right []
    argument : rest
        | Just flag <- lookup argument [(optionName option, option) | option <- valuelessOptions] -> ((flag, "") :) <$> optionValues rest
        | "--" `isPrefixOf` argument -> case break (== '=') argument of
            (name, attached) -> case lookup name runOptionNames of
                Nothing -> Left (UnknownOption argument)
                Just option -> case (attached, rest) of
                    ('=' : value, _) -> withValue option value rest
                    (_, value : later) -> withValue option value later
                    (_, []) -> Left (MissingValue name)
        | otherwise -> Left (UnexpectedArgument argument)
  where
    withValue :: RunOption -> String -> [String] -> Either UsageError [(RunOption, String)]
    withValue option value later
        | null value = Left (EmptyValue (optionName option))
        | otherwise = ((option, value) :) <$> optionValues later

-- | The command for @run@, with each required option supplied exactly once.
runCommand :: [(RunOption, String)] -> Either UsageError Command
runCommand values = do
    options <-
        RunOptions
            <$> plugin
            <*> (traverse mutantId =<< optionalValue Mutant)
            <*> (fmap Text.pack <$> optionalValue MutatePackage)
            <*> optionalValue Since
            <*> traverse reportRequest (valuesOf Report)
    journal <- flagOf Fresh ReuseJournal DiscardJournal values
    grouping <- flagOf Group MeasureIndividually GroupDuplicates values
    jobs <- maybe (Right 1) jobCount =<< optionalValue Jobs
    minimumScore <- traverse minimumScoreOf =<< optionalValue MinScore
    factored <- timeoutOf InvalidTimeoutFactor parseTimeoutFactor defaultDeadlinePolicy =<< optionalValue TimeoutFactor
    policy <- timeoutOf InvalidTimeoutFloor parseTimeoutFloor factored =<< optionalValue TimeoutFloor
    pure (CampaignCommand (GatedRunSettings grouping journal jobs minimumScore policy (Set.fromList (map Text.pack (valuesOf Suite)))) options)
  where
    minimumScoreOf :: String -> Either UsageError MinimumScore
    minimumScoreOf value = maybe (Left (InvalidMinimumScore value)) Right (parseMinimumScore value)

    timeoutOf :: (String -> UsageError) -> (String -> DeadlinePolicy -> Maybe DeadlinePolicy) -> DeadlinePolicy -> Maybe String -> Either UsageError DeadlinePolicy
    timeoutOf invalid parsed policy = maybe (Right policy) (\value -> maybe (Left (invalid value)) Right (parsed value policy))

    plugin :: Either UsageError (Maybe PluginLocation)
    plugin = case (valuesOf PluginPackageDb, valuesOf PluginUnitId) of
        ([], []) -> Right Nothing
        _ -> Just <$> (PluginLocation <$> exactlyOnce PluginPackageDb <*> (unitIdOf =<< exactlyOnce PluginUnitId))

    valuesOf :: RunOption -> [String]
    valuesOf option = [value | (each, value) <- values, each == option]

    -- A unit id is text, so a value with a lone surrogate has none.
    unitIdOf :: String -> Either UsageError UnitId
    unitIdOf value = maybe (Left UnitIdNotUnicode) (Right . UnitId) (unicodeText value)

    mutantId :: String -> Either UsageError MutantId
    mutantId value = either (const (Left (InvalidMutantId value))) Right (parseMutantId (Text.pack value))

    optionalValue :: RunOption -> Either UsageError (Maybe String)
    optionalValue option = case valuesOf option of
        [] -> Right Nothing
        _ -> Just <$> exactlyOnce option

    exactlyOnce :: RunOption -> Either UsageError String
    exactlyOnce option = case valuesOf option of
        [value] -> Right value
        [] -> Left (MissingOption (optionName option))
        _ -> Left (RepeatedOption (optionName option))

    reportRequest :: String -> Either UsageError ReportRequest
    reportRequest value = case break (== '=') value of
        (_, []) -> Left (ReportWithoutPath value)
        (format, _ : path)
            | null path -> Left (EmptyValue (optionName Report))
            | format == "json" -> Right (JsonReport path)
            | format == "stryker" -> Right (StrykerReport path)
            | otherwise -> Left (UnknownReportFormat value)

-- | Check each decimal digit before multiplying so an overflowing count never wraps.
jobCount :: String -> Either UsageError Int
jobCount value = do
    count <- foldM append 0 value
    if count > 0 then Right count else Left (InvalidJobs value)
  where
    append :: Int -> Char -> Either UsageError Int
    append count character
        | '0' <= character && character <= '9' && count <= (maxBound - digit) `quot` 10 = Right (10 * count + digit)
        | otherwise = Left (InvalidJobs value)
      where
        digit = ord character - ord '0'

{- | Why arguments aren't a command line of @infector@.
Every error names the offending argument or option, except the error for a missing command and the error for a plugin unit ID that isn't valid Unicode.
-}
type UsageError :: Type
data UsageError
    = -- | No argument names a command.
      NoCommand
    | -- | The first argument names no command of @infector@.
      UnknownCommand String
    | -- | This argument looks like an option, but @run@ has no such option.
      UnknownOption String
    | -- | This option is the last argument and has no value.
      MissingValue String
    | -- | This option has the empty value.
      EmptyValue String
    | -- | This required option doesn't appear.
      MissingOption String
    | -- | This option appears more than once, but it takes one value.
      RepeatedOption String
    | -- | This value of @--report@ names an unknown format.
      UnknownReportFormat String
    | -- | This value of @--report@ holds no @=@, so it names no path.
      ReportWithoutPath String
    | -- | The native and Stryker reports resolve to the same output path.
      ConflictingReportDestination FilePath
    | -- | This argument after the command isn't an option.
      UnexpectedArgument String
    | -- | The value of @--plugin-unit-id@ isn't valid Unicode, and the error holds no value, so no rendering can print it.
      UnitIdNotUnicode
    | InvalidMutantId String
    | -- | The job limit isn't a positive decimal integer in range.
      InvalidJobs String
    | -- | The score threshold isn't an unsigned decimal percentage from 0 to 100.
      InvalidMinimumScore String
    | -- | The deadline's factor isn't an unsigned decimal number of at least 1.
      InvalidTimeoutFactor String
    | -- | The deadline's floor isn't an unsigned decimal number of seconds with at most six fractional digits.
      InvalidTimeoutFloor String
    deriving stock (Eq, Show)

{- | The usage error as one line that starts with @infector: @, names the error, and then names the offending argument after a colon.
The argument goes through @inertText@ with line feeds escaped, so the line never breaks or reorders and no character of the argument can steer a terminal.
The error for a plugin unit ID that isn't valid Unicode names the option and never its value.
-}
renderUsageError :: UsageError -> Text
renderUsageError failure = case failure of
    InvalidMutantId value -> naming "expected a mutant ID of 16 lowercase hexadecimal digits" value
    InvalidJobs value -> naming "expected a positive decimal integer for --jobs" value
    InvalidMinimumScore value -> naming "expected a decimal percentage from 0 to 100 for --min-score" value
    InvalidTimeoutFactor value -> naming "expected a decimal number of at least 1 for --timeout-factor" value
    InvalidTimeoutFloor value -> naming "expected an unsigned decimal number of seconds with at most 6 fractional digits for --timeout-floor" value
    NoCommand -> "infector: no command"
    UnknownCommand argument -> naming "unknown command" argument
    UnknownOption argument -> naming "unknown option" argument
    MissingValue option -> naming "option without its value" option
    EmptyValue option -> naming "option with an empty value" option
    MissingOption option -> naming "missing option" option
    RepeatedOption option -> naming "repeated option" option
    UnknownReportFormat value -> naming "report format other than json or stryker" value
    ConflictingReportDestination path -> naming "both formats use the same report destination" path
    ReportWithoutPath value -> naming "report without a path" value
    UnexpectedArgument argument -> naming "argument that isn't an option" argument
    UnitIdNotUnicode -> "infector: the value of " <> Text.pack (optionName PluginUnitId) <> " isn't valid Unicode"
  where
    -- The error's line, which names the argument as inert text on the one line.
    naming :: Text -> String -> Text
    naming what argument = "infector: " <> what <> ": " <> inertText EscapeLineFeeds argument

{- | Whether these arguments ask for the version, which @--version@ alone does.
The executable answers that request itself before it reads a command, so 'parseCommandLine' never gets it.
-}
requestsVersion :: [String] -> Bool
requestsVersion = (== ["--version"])

-- | The line that answers a request for the version: the executable's name and the version of the @infector@ package.
versionLine :: Text
versionLine = "infector " <> Text.pack (showVersion version)

-- | The usage of @infector@, which names the command and each of its options.
usageText :: Text
usageText =
    Text.unlines
        [ "Usage: infector run [--plugin-package-db DIR --plugin-unit-id ID] [--mutate-package PACKAGE] [--suite NAME]... [--mutant ID] [--since REF] [--group-duplicates] [--timeout-factor X] [--timeout-floor SECONDS] [--jobs N] [--min-score PCT] [--fresh] [--report FORMAT=PATH]..."
        , "       infector --version"
        , ""
        , "Find changes to Haskell source that the project's tests miss."
        , "Skip test execution for Boolean edits proven equivalent."
        , ""
        , "  -h, --help               show this help"
        , "  --version                show the version of infector"
        , "  --plugin-package-db DIR  the package database that holds the plugin's package"
        , "  --plugin-unit-id ID      the unit id of the plugin's package"
        , "  --mutate-package PACKAGE select mutable sources from this local Cabal package"
        , "  --suite NAME             run only the test suite with this id (package:test:name), once for each option"
        , "  --mutant ID              run only this mutant against the current tests"
        , "  --group-duplicates       measure one representative of proven duplicate edits"
        , "  --timeout-factor X       end a run after X times its suite's baseline (a decimal number of at least 1, default 3)"
        , "  --timeout-floor SECONDS  end no run before SECONDS (a decimal number with at most 6 fractional digits, default 5)"
        , "  --jobs N                 run at most N suites at once (default 1)"
        , "  --min-score PCT          fail when the score falls below PCT percent (0 to 100)"
        , "  --fresh                  reuse no journaled run and start another journal"
        , "  --since REF              select mutations on lines changed since a Git commit"
        , "  --report json=PATH       write the native report in JSON to PATH, once for each option"
        , "  --report stryker=PATH    write a Stryker mutation testing report to PATH"
        ]
