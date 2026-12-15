{-# LANGUAGE OverloadedStrings #-}

{- | The argument vector of the one cabal invocation: exactly for one request, and as properties over generated requests.
Generated paths hold spaces and characters beyond ASCII, which must stay inside one argument each.
-}
module CabalInvocationTests (cabalInvocationTests) where

import Data.Char (isSpace)
import Data.List (dropWhileEnd, isPrefixOf, stripPrefix)
import Data.Text qualified as Text
import Hedgehog (Gen, Property, PropertyT, assert, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Core.CabalInvocation (
    CabalTestRequest (
        CabalTestRequest,
        requestBuildDirectory,
        requestExtraArguments,
        requestPluginPackageDb,
        requestPluginUnitId,
        requestSessionFile,
        requestTestWrapper
    ),
    cabalBuildTestsArguments,
    cabalTestArguments,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

cabalInvocationTests :: TestTree
cabalInvocationTests =
    testGroup
        "cabal invocation"
        [ testCase "gives the exact vector for one request, with the extra arguments last and in their order" $
            cabalTestArguments
                CabalTestRequest
                    { requestBuildDirectory = "/work/layout/dist-infector"
                    , requestPluginPackageDb = "/cache/infector/plugin/dist/packagedb/ghc-9.14.1"
                    , requestPluginUnitId = UnitId "infector-plugin-0-inplace"
                    , requestSessionFile = "/work/layout/dist-infector/session-800ecb77ff2d1b1b.txt"
                    , requestTestWrapper = "/usr/local/bin/infector"
                    , requestExtraArguments = ["--enable-coverage", "--test-option=--hide-successes"]
                    }
                @?= [ "test"
                    , "all"
                    , "--builddir=/work/layout/dist-infector"
                    , "--ghc-option=-package-db=/cache/infector/plugin/dist/packagedb/ghc-9.14.1"
                    , "--ghc-option=-plugin-package-id=infector-plugin-0-inplace"
                    , "--ghc-option=-fplugin=Infector.Plugin"
                    , "--ghc-option=-fplugin-opt=Infector.Plugin:/work/layout/dist-infector/session-800ecb77ff2d1b1b.txt"
                    , "--ghc-option=-fplugin-trustworthy"
                    , "--test-wrapper=/usr/local/bin/infector"
                    , "--test-show-details=direct"
                    , "--enable-coverage"
                    , "--test-option=--hide-successes"
                    ]
        , testProperty "prebuilds the same instrumented suites with the test command's wrapper flag and without its output flag" $ property $ do
            request <- genRequest
            cabalBuildTestsArguments request === ["build", "all:tests"] <> take 7 (drop 2 (cabalTestArguments request)) <> requestExtraArguments request
        , testProperty "holds each plugin option and the wrapper option exactly once when the extra arguments hold none of them" pluginOptionsOnce
        , testProperty "keeps each path with spaces and characters beyond ASCII inside one argument, and adds one element per extra argument" pathsStayWhole
        ]

pluginOptionsOnce :: Property
pluginOptionsOnce = property $ do
    request <- genRequest
    let arguments = cabalTestArguments request
    length (filter (databaseFlag `isPrefixOf`) arguments) === 1
    [length (filter (== option) arguments) | option <- pluginAndWrapperOptions request] === [1, 1, 1, 1, 1]

pathsStayWhole :: Property
pathsStayWhole = property $ do
    request <- genRequest
    let arguments = cabalTestArguments request
        database = requestPluginPackageDb request
        seenByGhc = [dropWhileEnd isSpace path | argument <- arguments, Just path <- [stripPrefix databaseFlag argument]]
    assert (seenByGhc `elem` [[database], [database <> "/"]])
    length arguments === 10 + length (requestExtraArguments request)
    drop 10 arguments === requestExtraArguments request
    assert (("--builddir=" <> requestBuildDirectory request) `elem` arguments)
    assert (all (`elem` arguments) (pluginAndWrapperOptions request))

databaseFlag :: String
databaseFlag = "--ghc-option=-package-db="

-- | The remaining plugin and test wrapper options.
pluginAndWrapperOptions :: CabalTestRequest -> [String]
pluginAndWrapperOptions request =
    [ "--ghc-option=-plugin-package-id=" <> unitIdText (requestPluginUnitId request)
    , "--ghc-option=-fplugin=Infector.Plugin"
    , "--ghc-option=-fplugin-opt=Infector.Plugin:" <> requestSessionFile request
    , "--ghc-option=-fplugin-trustworthy"
    , "--test-wrapper=" <> requestTestWrapper request
    ]
  where
    unitIdText :: UnitId -> String
    unitIdText (UnitId text) = Text.unpack text

-- | A request whose paths hold spaces and characters beyond ASCII, and whose extra arguments hold no option of the plugin or the wrapper.
genRequest :: PropertyT IO CabalTestRequest
genRequest =
    CabalTestRequest
        <$> forAll genPath
        <*> forAll ((<>) <$> genPath <*> Gen.element ["", " ", "\t", "\n", "\x2003"])
        <*> (UnitId . Text.pack <$> forAll (Gen.string (Range.linear 1 30) (Gen.element (['a' .. 'z'] <> ['0' .. '9'] <> "-."))))
        <*> forAll genPath
        <*> forAll genPath
        <*> forAll (Gen.list (Range.linear 0 5) (Gen.filter (\argument -> not (any (`isPrefixOf` argument) ["--ghc-option=", "--test-wrapper="])) genArgument))

-- | An absolute path with spaces and characters beyond ASCII among its letters.
genPath :: Gen FilePath
genPath = ("/" <>) <$> Gen.string (Range.linear 1 40) (Gen.frequency [(6, Gen.alphaNum), (2, Gen.element (" /-_." :: String)), (2, Gen.element ("éÜ日本" :: String)), (1, Gen.unicode)])

genArgument :: Gen String
genArgument = Gen.frequency [(3, Gen.element ["--enable-coverage", "--test-option=--hide-successes", "-j1"]), (1, Gen.string (Range.linear 0 20) Gen.unicode)]
