{-# LANGUAGE OverloadedStrings #-}

-- | Exceptions that the validation of a candidate raises, which the manifest keeps apart from the rejections that validation decides.
module ValidationExceptionTests (validationExceptionTests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Text.IO qualified as Text
import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (copyFixture, withWorkspace)
import PluginSessions (interfaceOf, manifestSuffix)
import SwitchBuilds (buildInstrumented, buildWith, catalogPlugin)
import SwitchPrograms (Program (programDirectory), conversionCatalog, preprocessed, validation)
import System.Directory (getPermissions, setOwnerExecutable, setPermissions)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

validationExceptionTests :: Harness -> TestTree
validationExceptionTests harness =
    testGroup
        "validation exceptions"
        [ testCase "names the exception of a preprocessor that no longer starts" . withWorkspace $ \workspace -> do
            directory <- copyFixture workspace (programDirectory preprocessed)
            let preprocessor = directory </> "once.sh"
                source = directory </> "NoMacro.hs"
            writeFile preprocessor "#!/bin/sh\nrm \"$0\"\nexec cc -E -undef -traditional \"$@\"\n"
            setPermissions preprocessor . setOwnerExecutable True =<< getPermissions preprocessor
            written <- Text.readFile source
            Text.writeFile source ("{-# OPTIONS_GHC -pgmP " <> Text.pack preprocessor <> " #-}\n" <> written)
            (result, _) <- buildInstrumented harness workspace O0 preprocessed{programDirectory = directory} ["NoMacro.hs"]
            manifest <- ByteString.readFile . (<> manifestSuffix) =<< interfaceOf result "NoMacro"
            rejections manifest @?= [("validation-exception", "preprocessing the replacement raised an exception"), ("replacement-reads-differently", "section")]
        , testCase "names the panic of a desugarer that reads an ill-typed replacement" . withWorkspace $ \workspace -> do
            directory <- copyFixture workspace (programDirectory validation)
            let source = directory </> "Validation.hs"
            written <- Text.readFile source
            Text.writeFile source ("{-# OPTIONS_GHC -Widentities #-}\n" <> written)
            (result, _) <- buildWith (catalogPlugin (Just conversionCatalog)) harness workspace O0 validation{programDirectory = directory} ["Validation.hs"]
            manifest <- ByteString.readFile . (<> manifestSuffix) =<< interfaceOf result "Validation"
            rejections manifest @?= replicate 3 ("validation-exception", "desugaring the replacement raised an exception")
        , testCase "keeps the rejection of a replacement that the preprocessor runs on and refuses" . withWorkspace $ \workspace -> do
            (result, _) <- buildInstrumented harness workspace O0 preprocessed ["Macro.hs"]
            manifest <- ByteString.readFile . (<> manifestSuffix) =<< interfaceOf result "Macro"
            rejections manifest @?= [("span-text-mismatch", "preprocessed replacement"), ("span-text-mismatch", "preprocessed replacement"), ("span-text-mismatch", "preprocessed")]
        ]

{- | The reason of each rejected candidate that the manifest lists, with its detail up to the first colon.
The preprocessor of the test removes itself when GHC first runs it, so it preprocesses the module and is gone when the plugin replays an edit.
-}
rejections :: ByteString -> [(Text, Text)]
rejections manifest = zip (member "reason") (map (Text.takeWhile (/= ':')) (member "detail"))
  where
    member :: Text -> [Text]
    member name = [Text.takeWhile (/= '"') value | line <- Text.lines (decodeUtf8Lenient manifest), Just value <- [Text.stripPrefix ("\"" <> name <> "\": \"") (Text.stripStart line)]]
