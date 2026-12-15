{-# LANGUAGE OverloadedStrings #-}

-- | The parse of the toolchain that @cabal path@ reports, and the toolchains that the bundled plugin serves.
module ToolchainTests (toolchainTests) where

import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, PropertyT, cover, forAll, property, withTests, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.Toolchain (Release (Release), Series (Series), Toolchain (Toolchain), cabalInstallRelease, ghcRelease, renderRelease, servedToolchains, servesToolchain)
import Numeric.Natural (Natural)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

toolchainTests :: TestTree
toolchainTests =
    testGroup
        "toolchains"
        [ testCase "reads the release of GHC from a compiler id of three components whose last is at least 1" $
            map ghcRelease ["ghc-9.12.1", "ghc-9.12.4", "ghc-9.14.2", "ghc-9.10.3", "ghc-9.120.1", "ghc-10.0.1", "ghc-9.18446744073709551628.1"]
                @?= map
                    Just
                    [ Release (Series 9 12) [1]
                    , Release (Series 9 12) [4]
                    , Release (Series 9 14) [2]
                    , Release (Series 9 10) [3]
                    , Release (Series 9 120) [1]
                    , Release (Series 10 0) [1]
                    , Release (Series 9 18446744073709551628) [1]
                    ]
        , testCase "refuses a prerelease, another compiler, another shape, a leading zero, and text around the id" $
            map
                ghcRelease
                [ "ghc-9.14.0"
                , "ghc-9.14.0.20250819"
                , "ghc-9.12"
                , "ghc-9.12.4.1"
                , "ghcjs-9.12.4"
                , "GHC-9.12.4"
                , "9.12.4"
                , "ghc-9.012.4"
                , "ghc-9.12.04"
                , "ghc-9..4"
                , "ghc-9.12.4-rc1"
                , "ghc-9.12.x"
                , "ghc-9.12.\xFF14"
                , "ghc-9.12.4\n"
                , " ghc-9.12.4"
                , "ghc-"
                , ""
                ]
                @?= replicate 17 Nothing
        , testCase "reads the release of cabal-install from a version of four components" $
            map cabalInstallRelease ["3.16.0.0", "3.16.1.0", "3.18.1.0", "3.18.2.0", "3.14.2.0", "3.18.0.0"]
                @?= map
                    Just
                    [ Release (Series 3 16) [0, 0]
                    , Release (Series 3 16) [1, 0]
                    , Release (Series 3 18) [1, 0]
                    , Release (Series 3 18) [2, 0]
                    , Release (Series 3 14) [2, 0]
                    , Release (Series 3 18) [0, 0]
                    ]
        , testCase "refuses a cabal-install version of another shape, with a leading zero, or with text around it" $
            map cabalInstallRelease ["3.18.2", "3.18.2.0.1", "3.18", "v3.18.2.0", "3.018.2.0", "3.18.2.00", "3.18.2.0\n", "3.18.2.0 ", "3.18..0", "cabal-install-3.18.2.0", ""]
                @?= replicate 11 Nothing
        , testCase "renders a release as its components, and a release without components after its series as the series" $
            map renderRelease [Release (Series 3 16) [1, 0], Release (Series 9 12) [4], Release (Series 3 18) [], Release (Series 10 0) []]
                @?= ["3.16.1.0", "9.12.4", "3.18", "10.0"]
        , testProperty
            "serves GHC 9.10, 9.12, or 9.14 at any release with cabal-install 3.16 from 3.16.1.0 or 3.18 at any release, in every combination, and nothing else"
            (withTests 1000 (property servedRule))
        , testCase "serves every release of GHC 9.10 and refuses every release of GHC 9.8, the series before it" $
            map
                (servesToolchain servedToolchains)
                [ Toolchain "ghc-9.10.1" "3.16.1.0"
                , Toolchain "ghc-9.10.3" "3.18.2.0"
                , Toolchain "ghc-9.8.1" "3.16.1.0"
                , Toolchain "ghc-9.8.4" "3.18.2.0"
                ]
                @?= [True, True, False, False]
        , testCase "refuses a toolchain whose compiler id or cabal-install version doesn't parse, even beside a served one" $
            map
                (servesToolchain servedToolchains)
                [ Toolchain "ghc-9.12.4" "3.18.2.0"
                , Toolchain "ghc-9.12.4\n" "3.18.2.0"
                , Toolchain "ghc-9.12.4" "3.18.2"
                , Toolchain "ghc-9.14.0.20250819" "3.16.1.0"
                , Toolchain "" ""
                ]
                @?= [True, False, False, False, False]
        , testCase "refuses cabal-install 3.16.0.0, whose cabal path reports no binary interface tag" $
            map (servesToolchain servedToolchains) [Toolchain "ghc-9.14.2" "3.16.0.0", Toolchain "ghc-9.12.1" "3.16.0.0", Toolchain "ghc-9.12.1" "3.16.1.0"]
                @?= [False, False, True]
        ]

{- | The plugin serves a toolchain of generated versions exactly when both its releases belong to served series.
The served series are GHC 9.10, 9.12, and 9.14 and cabal-install 3.16 and 3.18.
Cabal-install 3.16 serves from 3.16.1.0.
The generators favour the components near the served series, so both outcomes occur often.
-}
servedRule :: PropertyT IO ()
servedRule = do
    (major, minor, patch) <- forAll ((,,) <$> component [9] <*> component [10, 12, 14, 8, 13] <*> component [1, 4, 0])
    (cabalMajor, cabalMinor, cabalPatch, cabalRevision) <- forAll ((,,,) <$> component [3] <*> component [16, 18, 17] <*> component [0, 1, 2] <*> component [0])
    let servedGhc = (major, minor) `elem` [(9, 10), (9, 12), (9, 14)] && patch >= 1
        servedCabal = (cabalMajor, cabalMinor) == (3, 18) || ((cabalMajor, cabalMinor) == (3, 16) && (cabalPatch, cabalRevision) >= (1, 0))
        served = servedGhc && servedCabal
    cover 10 "served" served
    cover 10 "unserved" (not served)
    cover 3 "cabal-install 3.16.0.0" ((cabalMajor, cabalMinor, cabalPatch, cabalRevision) == (3, 16, 0, 0))
    servesToolchain servedToolchains (Toolchain ("ghc-" <> version [major, minor, patch]) (version [cabalMajor, cabalMinor, cabalPatch, cabalRevision])) === served
  where
    component :: [Natural] -> Gen Natural
    component near = Gen.frequency [(9, Gen.element near), (1, Gen.integral (Range.linear 0 1000))]

    version :: [Natural] -> Text
    version = Text.intercalate "." . map (Text.pack . show)
