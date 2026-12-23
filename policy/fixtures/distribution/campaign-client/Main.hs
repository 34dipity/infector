{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Infector (
    DigestRejection (UppercaseDigit),
    MutantStatus (Equivalent, Killed, Survived),
    RunOptions (..),
    RunOutcome (CampaignCompleted),
    interpretProject,
    parseMutantId,
    renderMutantId,
    runCampaignWithProofs,
    runCampaignWithWrapper,
    summarize,
 )
import qualified Infector.Plugin as Plugin
import System.Directory (doesFileExist, findExecutable, makeAbsolute, withCurrentDirectory)
import System.Environment (getArgs, lookupEnv)
import System.FilePath (searchPathSeparator, (</>))

main :: IO ()
main = do
    [target, pluginPackage] <- getArgs
    expect "Cabal invoked the consumer as its test wrapper" Nothing =<< lookupEnv "INFECTOR_CAPTURE_DIR"
    expect "plugin version" pluginPackage (Plugin.plugin `seq` Text.unpack ("infector-plugin-" <> Plugin.pluginVersion Plugin.identity))
    expect "plugin build digest length" 16 (Text.length (Plugin.renderDigest (Plugin.pluginBuild Plugin.identity)))
    wrapper <- findExecutable "infector" >>= maybe (fail "Missing infector build tool") makeAbsolute
    let run settings expected = do
            outcome <- withCurrentDirectory target (interpretProject (runCampaignWithWrapper wrapper searchPathSeparator settings))
            case outcome of
                Right (CampaignCompleted counts _) -> expect "campaign counts" (summarize expected) counts
                failure -> fail (show failure)
        options = RunOptions Nothing Nothing Nothing Nothing []
        token = "3675ea67442a428a"
    run options [Killed, Survived]
    identifier <- either (fail . show) pure (parseMutantId token)
    expect "mutation ID" token (renderMutantId identifier)
    expect "invalid mutation ID" (Left (UppercaseDigit 0 'A')) (parseMutantId "A675ea67442a428a")
    run options{optionMutant = Just identifier} [Survived]
    writeFile (target </> "src/Eligibility.hs") $
        unlines
            [ "module Eligibility (eligible) where"
            , "import Data.Type.Ord"
            , "eligible :: Int -> Int -> Bool"
            , "eligible age minimumAge = age >= minimumAge"
            ]
    run options [Killed, Survived]
    let counter = target </> "suite-launches"
    writeFile (target </> "src/Eligibility.hs") "module Eligibility where\nsame :: Bool -> Bool\nsame p = p && p\n"
    writeFile (target </> "test/Main.hs") (unlines ["module Main where", "import System.Exit (exitFailure)", "main = appendFile " <> show counter <> " \"launched\\n\" >> exitFailure"])
    certified <- either (fail . show) pure (parseMutantId "664ee28747796908")
    let selected = options{optionMutant = Just certified}
    withCurrentDirectory target $ do
        ordinary <- interpretProject (runCampaignWithWrapper wrapper searchPathSeparator selected)
        detailed <- interpretProject (runCampaignWithProofs wrapper searchPathSeparator selected)
        case ordinary of
            Right outcome@(CampaignCompleted counts _) -> do
                expect "certified replay" (summarize [Equivalent]) counts
                expect "public API verdicts" (Right (outcome, Map.singleton certified Equivalent)) detailed
            failure -> fail (show failure)
        expect "suite launched by a certified replay" False =<< doesFileExist counter

expect :: (Eq a, Show a) => String -> a -> a -> IO ()
expect label expected observed =
    unless (observed == expected) (fail (label <> " expected " <> show expected <> ", got " <> show observed))
