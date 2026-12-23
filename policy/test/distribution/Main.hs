{-# LANGUAGE LambdaCase #-}

-- | Exercise the source archives and the installation command that a Cabal user receives.
module Main (main) where

import Control.Monad (filterM, forM_)
import Data.ByteString qualified as Bytes
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isDigit)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Data.Text qualified as Text
import Distribution.Compiler (CompilerFlavor (GHC))
import Distribution.PackageDescription (
    KnownRepoType (Git),
    PackageDescription (author, bugReports, copyright, homepage, maintainer, sourceRepos, testedWith),
    RepoKind (RepoHead, RepoThis),
    RepoType (KnownRepoType),
    SourceRepo (repoKind, repoLocation, repoSubdir, repoTag, repoType),
    packageDescription,
 )
import Distribution.PackageDescription.Parsec (parseGenericPackageDescription, runParseResult)
import Distribution.Parsec (simpleParsec)
import Distribution.Pretty (prettyShow)
import Distribution.Utils.ShortText (fromShortText)
import Distribution.Version (withinRange)
import DocumentationLinks (Location (Hackage, Local), brokenLinks, undocumentedDeclarations)
import System.Directory (canonicalizePath, copyFile, createDirectory, doesDirectoryExist, doesFileExist, findExecutable, getCurrentDirectory, getPermissions, listDirectory, removeFile, setOwnerExecutable, setPermissions)
import System.Environment (getEnv, getEnvironment)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (dropExtension, searchPathSeparator, takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (cwd, env), callProcess, proc, readCreateProcessWithExitCode, readProcess, waitForProcess, withCreateProcess)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

main :: IO ()
main = withSystemTempDirectory "infector-distribution" $ \temporary -> do
    root <- getCurrentDirectory
    scratch <- canonicalizePath temporary
    let archives = scratch </> "archives"
        sources = scratch </> "sources"
    createDirectory archives
    createDirectory sources
    callProcess "cabal" ["sdist", "infector", "infector-plugin", "--output-directory=" <> archives]
    tarballs <- listDirectory archives
    forM_ tarballs $ \archive -> callProcess "tar" ["-xzf", archives </> archive, "-C", sources]
    let packages = map (dropExtension . dropExtension) tarballs
        packageWith description =
            filterM (\p -> doesFileExist (sources </> p </> description)) packages >>= \case
                [directory] -> pure directory
                found -> fail ("expected one archive containing " <> description <> ", found " <> show found)
    cliPackage <- packageWith "infector.cabal"
    pluginPackage <- packageWith "infector-plugin.cabal"
    versionFile <- readFile (root </> "version.txt")
    releaseVersion <- case lines versionFile of
        [version] -> pure version
        _ -> fail "version.txt must contain one package version"
    writeFile (sources </> "cabal.project") (unlines ("packages:" : map ("  " <>) packages))
    defaultMain $
        testGroup
            "source distributions"
            [ testCase "the Hackage source archives use the release version" $
                assertEqual "source archives" ["infector-" <> releaseVersion, "infector-plugin-" <> releaseVersion] [cliPackage, pluginPackage]
            , testCase "installing from the checkout exposes the public CLI" $
                installCli root (scratch </> "checkout-bin")
            , testCase "both archives carry the license texts and instructions" $
                forM_ packages $ \packageDir ->
                    forM_ ["CHANGELOG.md", "LICENSE-APACHE", "LICENSE-MIT", "README.md", "docs/README.md", "docs/haddock-driver.hs", "docs/haddock-links.hs"] $ \file -> do
                        expected <- Bytes.readFile (root </> file)
                        actual <- Bytes.readFile (sources </> packageDir </> file)
                        assertEqual (packageDir </> file) expected actual
            , testCase "both package descriptions name a contact, the repository, the release tag, and the running compiler" $ do
                reported <- readProcess "ghc" ["--numeric-version"] ""
                compiler <- maybe (fail ("unparsable GHC version: " <> reported)) pure (simpleParsec (filter (/= '\n') reported))
                forM_ [(cliPackage, "infector.cabal", "infector"), (pluginPackage, "infector-plugin.cabal", "infector/plugin")] $ \(archive, file, subdirectory) -> do
                    bytes <- Bytes.readFile (sources </> archive </> file)
                    description <- either (fail . show) (pure . packageDescription) (snd (runParseResult (parseGenericPackageDescription bytes)))
                    let text field = fromShortText (field description)
                        repository = text homepage
                        repositories kind = [repo | repo <- sourceRepos description, repoKind repo == kind]
                    assertBool (file <> " maintainer address") (any (\word -> "<" `isPrefixOf` word && '@' `elem` word && ">" `isSuffixOf` word) (words (text maintainer)))
                    assertBool (file <> " author and copyright") (not (null (text author)) && not (null (text copyright)))
                    assertBool (file <> " homepage") ("https://" `isPrefixOf` repository)
                    assertEqual (file <> " bug reports") (repository <> "/issues") (text bugReports)
                    assertEqual (file <> " head repository") [(Just (KnownRepoType Git), Just (repository <> ".git"), Just subdirectory)] [(repoType repo, repoLocation repo, repoSubdir repo) | repo <- repositories RepoHead]
                    assertEqual (file <> " release repository") [(Just (KnownRepoType Git), Just (repository <> ".git"), Just ("v" <> releaseVersion), Just subdirectory)] [(repoType repo, repoLocation repo, repoTag repo, repoSubdir repo) | repo <- repositories RepoThis]
                    assertBool (file <> " tested-with " <> prettyShow compiler) (or [withinRange compiler range | (GHC, range) <- testedWith description])
            , testCase "both archives preserve their tracked fixtures byte for byte" $
                forM_ [("infector", cliPackage, ["fixtures", "plugin/fixtures/contract"]), ("infector/plugin", pluginPackage, ["fixtures"])] $ \(checkout, archive, paths) -> do
                    let directory = root </> checkout
                    (status, output, errors) <- readCreateProcessWithExitCode (proc "git" (["ls-files", "-z", "--"] <> paths)){cwd = Just directory} ""
                    assertEqual errors ExitSuccess status
                    let files = filter (not . null) (map Text.unpack (Text.split (== '\0') (Text.pack output)))
                    assertBool ("no tracked fixtures in " <> directory) (not (null files))
                    forM_ files $ \file -> do
                        expected <- Bytes.readFile (directory </> file)
                        actual <- Bytes.readFile (sources </> archive </> file)
                        assertEqual file expected actual
            , testCase "the CLI archive alone detects the missing boundary assertion" $ do
                let bin = scratch </> "archive-bin"
                    project = scratch </> "consumer"
                    cache = scratch </> "cache"
                    standalone = scratch </> cliPackage
                    mutant = "3675ea67442a428a"
                callProcess "tar" ["-xzf", archives </> cliPackage <> ".tar.gz", "-C", scratch]
                installCli standalone bin
                callProcess "cp" ["-R", standalone </> "fixtures/e2e/eligibility", project]
                createDirectory cache
                inherited <- getEnvironment
                let environment = ("XDG_CACHE_HOME", cache) : [(key, value) | (key, value) <- inherited, key /= "XDG_CACHE_HOME", not ("INFECTOR_" `isPrefixOf` key)]
                    campaign = (proc (bin </> "infector") ["run", "--mutant", mutant]){cwd = Just project, env = Just environment}
                    checkCampaign code verdict journal = do
                        (status, output, errors) <- readCreateProcessWithExitCode campaign ""
                        let transcript = output <> errors
                        assertEqual transcript code status
                        assertBool transcript ((verdict <> " " <> mutant) `isInfixOf` transcript)
                        assertEqual
                            transcript
                            ( [ "infector: checking the build's mutants"
                              , "infector: running 1 suite twice without a mutation"
                              , "infector: baseline eligibility:test:ages T s, deadline T s"
                              , "infector: 1 mutant selected: 1 to measure"
                              ]
                                <> journal
                                <> [ "infector: [1/1] " <> verdict <> " src/Eligibility.hs:4:31 " <> mutant <> " T s"
                                   , "infector: 1 " <> verdict
                                   ]
                            )
                            (map masked (filter ("infector: " `isPrefixOf`) (lines errors)))
                checkCampaign (ExitFailure 1) "survived" []
                writeFile (project </> "test/Main.hs") (unlines ["module Main (main) where", "import Control.Monad (unless)", "import Eligibility (eligible)", "import System.Exit (exitFailure)", "main :: IO ()", "main = unless (not (eligible 17 18) && eligible 18 18 && eligible 19 18) exitFailure"])
                -- The requested mutant runs whatever the journal holds, and the journal's record names the suite's earlier executable.
                checkCampaign ExitSuccess "killed" ["infector: the executable of 1 suite changed since the journal: eligibility:test:ages"]
            , testCase "a separate Cabal package imports both libraries and tests a standalone package with an unused executable" $ do
                let consumer = scratch </> "library-consumer"
                    target = scratch </> "library-target"
                createDirectory consumer
                callProcess "cp" ["-R", sources </> cliPackage </> "fixtures/e2e/eligibility", target]
                removeFile (target </> "cabal.project")
                appendFile (target </> "eligibility.cabal") $
                    unlines ["", "executable unused", "  main-is: Unused.hs", "  default-language: Haskell2010", "  build-depends: base"]
                writeFile (target </> "Unused.hs") (unlines ["module Main (main) where", "main :: IO ()", "main = print (1 + (2 :: Int))"])
                writeFile (consumer </> "cabal.project") (unlines ("packages: ." : ["  ../archives/" <> archive | archive <- tarballs]))
                writeFile (consumer </> "infector-consumer.cabal") $
                    unlines
                        [ "cabal-version: 3.0"
                        , "name: infector-consumer"
                        , "version: 0"
                        , "test-suite verdicts"
                        , "  type: exitcode-stdio-1.0"
                        , "  main-is: Main.hs"
                        , "  default-language: Haskell2010"
                        , "  build-depends: base, containers, directory, filepath, infector ^>=" <> releaseVersion <> ", infector-plugin ^>=" <> releaseVersion <> ", text"
                        , "  build-tool-depends: infector:infector ^>=" <> releaseVersion
                        ]
                copyFile (root </> "policy/fixtures/distribution/campaign-client/Main.hs") (consumer </> "Main.hs")
                cabalAt consumer (["test", "infector-consumer:test:verdicts", "--enable-tests", "--test-show-details=failures"] <> map ("--test-option=" <>) [target, pluginPackage])
            , testCase "a separate Cabal package can't import a campaign module outside the public library" $ do
                let consumer = scratch </> "internals-consumer"
                    moduleNotProvided = "[GHC-87110]"
                createDirectory consumer
                writeFile (consumer </> "cabal.project") (unlines ("packages: ." : ["  ../archives/" <> archive | archive <- tarballs]))
                writeFile (consumer </> "internals-consumer.cabal") $
                    unlines
                        [ "cabal-version: 3.0"
                        , "name: internals-consumer"
                        , "version: 0"
                        , "library"
                        , "  exposed-modules: Internals"
                        , "  default-language: Haskell2010"
                        , "  build-depends: base, infector ^>=" <> releaseVersion
                        ]
                writeFile (consumer </> "Internals.hs") (unlines ["module Internals () where", "import Infector.Core.Report ()"])
                shipped <- doesFileExist (sources </> cliPackage </> "src/Infector/Core/Report.hs")
                assertBool "the source archive holds the module that the consumer imports" shipped
                (status, output, errors) <- readCreateProcessWithExitCode (proc "cabal" ["build", "internals-consumer"]){cwd = Just consumer} ""
                let transcript = output <> errors
                assertEqual transcript (ExitFailure 1) status
                assertBool transcript (moduleNotProvided `isInfixOf` transcript && "Infector.Core.Report" `isInfixOf` transcript)
            , testCase "the Hackage documentation archives link the public campaign and plugin types" $
                checkHackageDocs sources scratch cliPackage pluginPackage
            , testCase "the checkout reports the native Haddock version for Hackage before Cabal can build the driver" $ do
                let unavailable = scratch </> "unavailable-cabal-home"
                    program = "docs" </> "haddock-driver.hs"
                writeFile unavailable ""
                inherited <- getEnvironment
                let isolated = ("CABAL_DIR", unavailable) : filter ((`notElem` ["CABAL_DIR", "CABAL_CONFIG"]) . fst) inherited
                native <- readProcess "haddock" ["--version"] ""
                forM_ [root, root </> "infector", root </> "infector/plugin"] $ \directory -> do
                    (status, output, errors) <- readCreateProcessWithExitCode (proc (directory </> program) ["--version"]){cwd = Just directory, env = Just isolated} ""
                    assertEqual errors (ExitSuccess, native) (status, output)
                let build = scratch </> "checkout-docs"
                cabalAt root ["run", root </> "docs/haddock-links.hs", "--", "build", "--project-file=cabal.project.haddock", "--haddock-for-hackage", "--builddir=" <> build, "infector:lib:infector", "infector-plugin:lib:infector-plugin"]
                forM_ [cliPackage, pluginPackage] $ \package -> do
                    callProcess "tar" ["-xzf", build </> (package <> "-docs.tar.gz"), "-C", build]
                    broken <- brokenLinks Hackage (build </> (package <> "-docs")) package
                    assertEqual ("checkout reference for " <> package) [] broken
            , testCase "Hackage module coverage includes exposed modules missing from the index" $ do
                let directory = scratch </> "missing-module"
                createDirectory directory
                writeFile (directory </> "example.cabal") $
                    unlines ["cabal-version: 3.0", "name: example", "version: 1", "library", "  exposed-modules: Infector.Missing"]
                missing <- undocumentedDeclarations Hackage (directory </> "example.cabal") directory
                assertEqual "absent public module" ["Infector-Missing.html"] missing
            , testCase "Hackage fragment links require an element ID or named anchor" $ do
                let directory = scratch </> "reference-fixture"
                createDirectory directory
                writeFile (directory </> "index.html") $
                    unlines
                        [ "<meta name='description'><a name='legacy'></a><div id='present'></div>"
                        , "<a href='#legacy'></a><a href='#present'></a><a href='#description'></a>"
                        , "<a href='/package/example-1/doc/missing.html'></a>"
                        ]
                broken <- brokenLinks Hackage directory "example-1"
                assertEqual "unresolved destinations" ["index.html -> #description", "index.html -> /package/example-1/doc/missing.html"] broken
            , testCase "the Hackage driver in the plugin archive builds a local reference" $ do
                let output = scratch </> "local-reference"
                cabalAt sources ["run", sources </> pluginPackage </> "docs/haddock-links.hs", "--", "build", "--haddock-quickjump", "--haddock-output-dir=" <> output, "--builddir=" <> (scratch </> "local-docs-build"), "infector:lib:infector", "infector-plugin:lib:infector-plugin"]
                forM_ [("infector", cliPackage), ("infector-plugin", pluginPackage)] $ \(name, package) -> do
                    broken <- brokenLinks Local (output </> name) package
                    assertBool (unlines (take 8 broken)) (null broken)
                    undocumented <- undocumentedDeclarations Local (sources </> package </> name <> ".cabal") (output </> name)
                    assertEqual ("declarations without local documentation in " <> package) [] undocumented
                forM_
                    [ ("Infector-Core-BuildPlan.html", "cache/plan.json")
                    , ("Infector-Protocol-Session.html", "session-0123456789abcdef.txt")
                    , ("Infector-Protocol-Path.html", "../other/src/Foo.hs")
                    , ("Infector-Core-MutableSources.html", "./src/A.hs")
                    , ("Infector-Core-Workspace.html", "dist-infector/infector/sessions")
                    , ("Infector-Core-Workspace.html", "dist-infector/infector/runs")
                    ]
                    $ \(page, path) -> do
                        let file = output </> "infector" </> "internal" </> page
                        contents <- Bytes.readFile file
                        assertBool (file <> " is missing the path " <> path) (Char8.pack (">" <> path <> "</code>") `Bytes.isInfixOf` contents)
            , testCase "the local reference uses versioned Hackage links when only a compiler interface is installed" $ do
                let directory = scratch </> "interface-only"
                    interface = directory </> "base.haddock"
                createDirectory directory
                registered <- takeWhile (/= '\n') <$> readProcess "ghc-pkg" ["field", "base", "haddock-interfaces", "--simple-output"] ""
                package <- takeWhile (/= '\n') <$> readProcess "ghc-pkg" ["list", "--global", "--simple-output", "base"] ""
                copyFile registered interface
                writeFile (directory </> "Example.hs") $
                    unlines ["module Example (identity) where", "import Data.Version (Version)", "identity :: Version -> Version", "identity = id"]
                cabalAt directory ["run", sources </> cliPackage </> "docs/haddock-links.hs", "--", "--html", "--odir=html", "--read-interface=${pkgroot}/missing/" <> package <> ",,visible," <> interface, "Example.hs"]
                page <- Bytes.readFile (directory </> "html/Example.html")
                assertBool "version-specific type declaration" (Char8.pack ("https://hackage.haskell.org/package/" <> package <> "/docs/Data-Version.html#t:Version") `Bytes.isInfixOf` page)
            , testCase "the packaged upstream checker retains a failed checkout and its replay seed" $
                failedUpstreamCheck sources scratch (sources </> cliPackage </> "fixtures/e2e/changed-lines.bundle")
            , testCase "the shipped CLI and plugin pass their Cabal test suites" $ do
                let options = ["--enable-tests", "--builddir=" <> (scratch </> "tests-build")]
                cabalAt sources (["build", "all"] <> options)
                cabalAt sources (["test", "all", "--test-show-details=failures"] <> options)
            ]

checkHackageDocs :: FilePath -> FilePath -> String -> String -> IO ()
checkHackageDocs sources scratch cliPackage pluginPackage = do
    let build = scratch </> "docs-build"
        pageContains package page snippet = do
            let file = scratch </> (package <> "-docs") </> page
            contents <- Bytes.readFile file
            assertBool (file <> " is missing " <> snippet) (Char8.pack snippet `Bytes.isInfixOf` contents)
    cabalAt sources ["run", sources </> cliPackage </> "docs/haddock-links.hs", "--", "build", "--haddock-for-hackage", "--builddir=" <> build, "infector:lib:infector", "infector-plugin:lib:infector-plugin"]
    forM_ [cliPackage, pluginPackage] $ \package ->
        callProcess "tar" ["-xzf", build </> (package <> "-docs.tar.gz"), "-C", scratch]
    forM_ [cliPackage, pluginPackage] $ \package ->
        forM_ ["LICENSE-APACHE", "LICENSE-MIT"] $ \name -> do
            shipped <- Bytes.readFile (sources </> package </> name)
            linked <- Bytes.readFile (scratch </> (package <> "-docs") </> name)
            assertEqual (package </> name) shipped linked
    pageContains cliPackage "Infector-Core-BuildPlan.html" ">cache/plan.json</code>"
    pageContains cliPackage "Infector-Protocol-Session.html" ">session-0123456789abcdef.txt</code>"
    forM_
        [ ("Infector-Protocol-Path.html", "../other/src/Foo.hs")
        , ("Infector-Core-MutableSources.html", "./src/A.hs")
        , ("Infector-Core-Workspace.html", "dist-infector/infector/sessions")
        , ("Infector-Core-Workspace.html", "dist-infector/infector/runs")
        ]
        $ \(page, path) -> pageContains cliPackage page (">" <> path <> "</code>")
    pageContains cliPackage "Infector-Core-CommandLine.html" "href=\"Infector-Protocol-MutantIdentity.html#t:MutantId\""
    forM_
        [ ("Digest", "t:DigestRejection")
        , ("Json", "v:renderJson")
        , ("Manifest", "t:Manifest")
        , ("MutantIdentity", "t:MutantId")
        , ("MutantIdentity", "v:parseMutantId")
        , ("Path", "v:renderSourcePath")
        , ("Session", "v:decodeSession")
        , ("SourceText", "v:spanText")
        ]
        $ \(name, anchor) -> pageContains cliPackage ("Infector-Protocol-" <> name <> ".html") ("id=\"" <> anchor <> "\"")
    forM_ ["pluginVersion", "pluginBuild", "renderDigest"] $ \accessor -> do
        pageContains pluginPackage "doc-index.html" ("href=\"Infector-Plugin.html#v:" <> accessor <> "\"")
        pageContains pluginPackage "Infector-Plugin.html" ("id=\"v:" <> accessor <> "\"")
    pageContains pluginPackage "Infector-Plugin.html" "The first eight bytes of an MD5 digest"
    pageContains pluginPackage "Infector-Plugin.html" "The 16 lowercase hexadecimal digits of a digest"
    pageContains pluginPackage "Infector-Plugin.html" "Data-Eq.html#v:-61--61-"
    pageContains pluginPackage "doc-index.json" "Infector-Plugin.html#v:pluginVersion"
    pageContains cliPackage "doc-index.json" "Infector.html#v:parseMutantId"
    forM_ [(cliPackage, "src/Infector/Core/Result.hs", "Infector.Core.Result"), (cliPackage, "src/Infector/Core/JsonMembers.hs", "Infector.Core.JsonMembers"), (pluginPackage, "protocol/Infector/Protocol/Digest.hs", "Infector.Protocol.Digest"), (pluginPackage, "protocol/Infector/Protocol/Manifest.hs", "Infector.Protocol.Manifest")] $ \(package, source, name) -> do
        expected <- Bytes.readFile (sources </> package </> source)
        actual <- Bytes.readFile (scratch </> (package <> "-docs") </> "docs/source" </> name <> ".hs")
        assertEqual name expected actual
    forM_ [(cliPackage, "infector.cabal"), (pluginPackage, "infector-plugin.cabal")] $ \(package, manifest) -> do
        broken <- brokenLinks Hackage (scratch </> (package <> "-docs")) package
        assertBool (show (length broken) <> " broken links in " <> package <> "\n" <> unlines (take 8 broken)) (null broken)
        undocumented <- undocumentedDeclarations Hackage (sources </> package </> manifest) (scratch </> (package <> "-docs"))
        assertEqual ("public declarations without documentation in " <> package) [] undocumented

failedUpstreamCheck :: FilePath -> FilePath -> FilePath -> IO ()
failedUpstreamCheck sources scratch bundle = do
    let target = ["-fmaintainer-tools", "infector:exe:upstream-acceptance", "--builddir=" <> (scratch </> "upstream-build")]
    cabalAt sources ("build" : target)
    (listed, binary, errors) <- readCreateProcessWithExitCode (proc "cabal" ("list-bin" : target)){cwd = Just sources} ""
    assertEqual errors ExitSuccess listed
    let bin = scratch </> "public-test-tools"
        observed = scratch </> "public-test-inputs"
        callerRepository = scratch </> "caller.git"
        callerIndex = scratch </> "caller.index"
        executable name script = do
            let path = bin </> name
            writeFile path (unlines ("#!/bin/sh" : script))
            getPermissions path >>= setPermissions path . setOwnerExecutable True
    createDirectory bin
    git <- findExecutable "git" >>= maybe (fail "missing git executable") canonicalizePath
    executable
        "git"
        [ "if [ \"$1\" = fetch ]; then"
        , "  exec \"$PUBLIC_TEST_GIT\" fetch --quiet \"$PUBLIC_TEST_BUNDLE\" HEAD"
        , "fi"
        , "exec \"$PUBLIC_TEST_GIT\" \"$@\""
        ]
    executable
        "cabal"
        [ "pwd > \"$PUBLIC_TEST_INPUTS\""
        , "printf '%s\\n' \"$TASTY_QUICKCHECK_REPLAY\" >> \"$PUBLIC_TEST_INPUTS\""
        , "echo 'failing property' > suite.stdout"
        , "echo 'upstream build stopped' >&2"
        , "exit 19"
        ]
    search <- getEnv "PATH"
    let environment =
            [ ("PATH", bin <> [searchPathSeparator] <> search)
            , ("TMPDIR", scratch)
            , ("GIT_DIR", callerRepository)
            , ("GIT_INDEX_FILE", callerIndex)
            , ("PUBLIC_TEST_GIT", git)
            , ("PUBLIC_TEST_BUNDLE", bundle)
            , ("PUBLIC_TEST_INPUTS", observed)
            , ("TASTY_QUICKCHECK_REPLAY", "17")
            ]
    (status, output, failure) <- readCreateProcessWithExitCode (proc (takeWhile (/= '\n') binary) [bin </> "cabal"]){env = Just environment} ""
    assertEqual (output <> failure) (ExitFailure 1) status
    assertBool failure ("upstream build stopped" `isInfixOf` failure)
    assertEqual "the checker leaves the caller's Git directory alone" False =<< doesDirectoryExist callerRepository
    assertEqual "the checker leaves the caller's index alone" False =<< doesFileExist callerIndex
    inputs <- lines <$> readFile observed
    case inputs of
        [checkout, seed] -> do
            retained <- doesFileExist (checkout </> "suite.stdout")
            assertEqual "retained suite output, reported workspace, QuickCheck seed" (True, True, "42") (retained, takeDirectory checkout `isInfixOf` failure, seed)
            assertEqual "original failure output" "failing property\n" =<< readFile (checkout </> "suite.stdout")
        _ -> fail "the upstream child did not record its checkout and seed"

installCli :: FilePath -> FilePath -> IO ()
installCli directory destination = do
    createDirectory destination
    cabalAt directory ["install", "infector:exe:infector", "--installdir=" <> destination, "--install-method=copy"]
    contents <- listDirectory destination
    assertEqual "installed commands" ["infector"] contents

cabalAt :: FilePath -> [String] -> IO ()
cabalAt directory arguments =
    withCreateProcess (proc "cabal" arguments){cwd = Just directory} $ \_ _ _ child ->
        assertEqual (unwords ("cabal" : arguments)) ExitSuccess =<< waitForProcess child

-- | The line with each time in seconds, such as the @0.2@ of @0.2 s@, replaced by @T@, since a time differs between runs.
masked :: String -> String
masked = unwords . map (\word -> if isTime word then "T" else word) . words
  where
    isTime :: String -> Bool
    isTime word = case span isDigit word of
        (_ : _, ['.', digit]) -> isDigit digit
        _ -> False
