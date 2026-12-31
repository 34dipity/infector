{-# LANGUAGE OverloadedStrings #-}

{- | Compare elapsed compiler time for ordinary and instrumented builds of the same module.
One module holds 5,000 candidates, and the other holds 200 candidates under the C preprocessor.
-}
module Main (main) where

import Control.Monad (unless, void)
import Data.ByteString qualified as Bytes
import Data.Kind (Type)
import Data.List (sort)
import Data.Set qualified as Set
import Data.Text qualified as Text
import GHC.Clock (getMonotonicTimeNSec)
import Infector.Core.ManifestFile (decodeManifest)
import Infector.Protocol.Manifest (Instrumentation (instrumentationMutants, instrumentationRejected, instrumentationSkippedRegions), Manifest (manifestOutcome), ModuleOutcome (Instrumented, InternalError), MutantRecord (mutantOriginal, mutantReplacement, mutantSpan))
import Infector.Protocol.MutantIdentity (spanStartLine)
import Infector.Protocol.Session (AbsolutePath, encodeSession, parseAbsolutePath, session, sessionDigest, sessionFileName)
import System.Directory (canonicalizePath, createDirectory)
import System.Exit (die)
import System.FilePath (takeDirectory, (</>))
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess, readProcess)
import Text.Printf (printf)
import Text.Read (readMaybe)

-- | The candidates of the module without a preprocessor, whose median ratio has a budget.
siteCount :: Int
siteCount = 5000

{- | The candidates of the module under the C preprocessor.
The plugin replays the preprocessor over the whole module for each candidate, so the time of a build grows faster than this count.
-}
preprocessedSiteCount :: Int
preprocessedSiteCount = 200

type Build :: Type
data Build = Ordinary | WithPlugin

-- | A generated module in a directory of its own, whose every function holds one candidate.
type Sites :: Type
data Sites = Sites
    { sitesSource :: FilePath
    , sitesSession :: FilePath
    -- ^ The session file that names the source.
    , sitesHeader :: [String]
    -- ^ The lines before the first function.
    , sitesCount :: Int
    }

main :: IO ()
main = withSystemTempDirectory "infector-compile-budget" $ \temporary -> do
    hSetBuffering stdout LineBuffering
    root <- canonicalizePath temporary
    median <- medianRatio "without CPP" =<< writeSites root ["module Sites where"] siteCount
    printf "Median ratio: %.3fx for %d candidates without CPP\n" median siteCount
    unless (median <= 3) (die "The median instrumented compile time ratio exceeds 3.")
    checkLoop root (root </> "third-instrumented")
    let preprocessedRoot = root </> "preprocessed"
    createDirectory preprocessedRoot
    preprocessedMedian <- medianRatio "under CPP" =<< writeSites preprocessedRoot ["{-# LANGUAGE CPP #-}", "module Sites where"] preprocessedSiteCount
    printf "Median ratios: %.3fx for %d candidates without CPP, %.3fx for %d candidates under CPP\n" median siteCount preprocessedMedian preprocessedSiteCount

-- | Measure a warmup pair and three pairs that alternate which build runs first, and give the median ratio of the three.
medianRatio :: String -> Sites -> IO Double
medianRatio title sites = do
    printf "%d candidates %s\n" (sitesCount sites) title
    let pair = measurePair sites
    void (pair "warmup" WithPlugin)
    ratios <- sequence [pair "first" Ordinary, pair "second" WithPlugin, pair "third" Ordinary]
    pure (sort ratios !! 1)

-- | Write the module and its session file into the directory.
writeSites :: FilePath -> [String] -> Int -> IO Sites
writeSites directory header count = do
    let source = directory </> "Sites.hs"
    writeFile source (unlines (header <> concatMap declaration [1 .. count]))
    directoryPath <- absolute directory
    sourcePath <- absolute source
    configured <- either (fail . show) pure (session directoryPath (Set.singleton sourcePath))
    let bytes = encodeSession configured
        option = directory </> sessionFileName (sessionDigest bytes)
    Bytes.writeFile option bytes
    pure Sites{sitesSource = source, sitesSession = option, sitesHeader = header, sitesCount = count}
  where
    declaration :: Int -> [String]
    declaration index =
        let name = "f" <> show index
         in [name <> " :: Int -> Int", name <> " x = x + " <> show index]

    absolute :: FilePath -> IO AbsolutePath
    absolute path = maybe (fail ("expected an absolute path for " <> path)) pure (parseAbsolutePath (Text.pack path))

-- | Measure client allocations using the interface from the timed build.
checkLoop :: FilePath -> FilePath -> IO ()
checkLoop root objects = do
    let source = root </> "Loop.hs"
        executable = root </> "loop"
    writeFile source $
        unlines
            [ "{-# LANGUAGE BangPatterns #-}"
            , "module Main (main) where"
            , "import Control.Exception (evaluate)"
            , "import GHC.Stats (RTSStats (allocated_bytes), getRTSStats)"
            , "import Sites (f101)"
            , "import System.Environment (getArgs, unsetEnv)"
            , "import System.Mem (performGC)"
            , "loop :: Int -> Int -> Int"
            , "loop 0 !total = total"
            , "loop n !total = loop (n - 1) (f101 total)"
            , "main :: IO ()"
            , "main = do"
            , "    [argument] <- getArgs"
            , "    n <- evaluate (read argument)"
            , "    mapM_ unsetEnv [\"INFECTOR_ACTIVE\", \"INFECTOR_TRACE\"]"
            , "    performGC"
            , "    before <- allocated_bytes <$> getRTSStats"
            , "    value <- evaluate (loop n 0)"
            , "    performGC"
            , "    after <- allocated_bytes <$> getRTSStats"
            , "    print (value, after - before)"
            ]
    callProcess "ghc" ["-v0", "-O1", "-c", "-i" <> objects, "-outputdir", objects, source]
    callProcess "ghc" ["-v0", "-O1", "-rtsopts", "-o", executable, objects </> "Main.o", objects </> "Sites.o"]
    let allocation :: Int -> IO Integer
        allocation n = do
            printed <- readProcess executable [show n, "+RTS", "-T", "-RTS"] ""
            case readMaybe printed of
                Just (value, bytes) | value == n * 101 -> pure bytes
                _ -> die ("Unexpected loop result: " <> printed)
    short <- allocation 10000
    long <- allocation 1000000
    printf "Loop allocation for 10,000 and 1,000,000 calls: %d and %d bytes\n" short long
    unless (long <= short + 65536) (die "The instrumented caller allocates in its arithmetic loop.")

measurePair :: Sites -> String -> Build -> IO Double
measurePair sites label first = do
    let measure = compile sites label
    (ordinary, instrumented) <- case first of
        Ordinary -> (,) <$> measure Ordinary <*> measure WithPlugin
        WithPlugin -> flip (,) <$> measure WithPlugin <*> measure Ordinary
    let ratio = instrumented / ordinary
    printf "%s  ordinary %.3f s  instrumented %.3f s  ratio %.3fx\n" label ordinary instrumented ratio
    pure ratio

compile :: Sites -> String -> Build -> IO Double
compile sites label build = do
    let suffix :: String
        flags :: [String]
        (suffix, flags) = case build of
            Ordinary -> ("ordinary", [])
            WithPlugin -> ("instrumented", ["-fplugin=Infector.Plugin", "-fplugin-opt=Infector.Plugin:" <> sitesSession sites, "-fplugin-trustworthy"])
        output = takeDirectory (sitesSource sites) </> (label <> "-" <> suffix)
    createDirectory output
    start <- getMonotonicTimeNSec
    callProcess "ghc" (["-v0", "-O1", "-c", "-fforce-recomp", "-tmpdir", output, "-outputdir", output] <> flags <> [sitesSource sites])
    end <- getMonotonicTimeNSec
    case build of
        Ordinary -> pure ()
        WithPlugin -> checkSites sites (output </> "Sites.hi.infector.json")
    pure (fromIntegral (end - start) / 1e9)

checkSites :: Sites -> FilePath -> IO ()
checkSites sites path = do
    manifest <- either (fail . show) pure . decodeManifest =<< Bytes.readFile path
    case manifestOutcome manifest of
        InternalError reason -> fail (Text.unpack reason)
        Instrumented records -> do
            let mutants = instrumentationMutants records
                linesFound = sort (map (spanStartLine . mutantSpan) mutants)
                expectedLines = [length (sitesHeader sites) + 2 * index | index <- [1 .. sitesCount sites]]
                arithmetic mutant = mutantOriginal mutant == "+" && mutantReplacement mutant == "-"
            unless
                (linesFound == expectedLines && all arithmetic mutants && null (instrumentationRejected records) && null (instrumentationSkippedRegions records))
                (fail ("expected one accepted arithmetic mutation per function, found " <> show (length mutants) <> " mutants"))
