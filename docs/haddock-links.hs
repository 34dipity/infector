#!/usr/bin/env -S cabal run -v0 --
{- cabal:
 build-depends: base ^>=4.22, bytestring ^>=0.12.2, containers ^>=0.8, directory ^>=1.3.10, filepath ^>=1.5.4, network-uri ^>=2.6.4, process ^>=1.6.26, tagsoup ==0.14.8, temporary ^>=1.3, text ^>=2.1
-}
{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Generate Cabal documentation with navigable instance signatures and source origins.
module Main (main) where

import Control.Monad (filterM, forM_, when)
import Data.ByteString qualified as Bytes
import Data.List (isPrefixOf, stripPrefix)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import GHC.ResponseFile (escapeArgs, expandResponse)
import Network.URI (escapeURIString, isUnreserved, unEscapeString)
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist, listDirectory)
import System.Environment (getArgs, getExecutablePath)
import System.FilePath (joinPath, splitDirectories, takeBaseName, takeDirectory, takeExtension, takeFileName, (</>))
import System.IO (hClose, hPutStr, hSetEncoding, utf8)
import System.IO.Temp (withSystemTempFile)
import System.Process (callProcess, readProcess)
import Text.HTML.TagSoup (RenderOptions (optMinimize), Tag (TagOpen, TagText), parseTags, renderOptions, renderTagsOptions)
import Text.HTML.TagSoup.Tree (TagTree (TagBranch, TagLeaf), flattenTree, tagTree, transformTree, universeTree)

main :: IO ()
main = do
    args <- getArgs
    case args of
        "build" : flags -> do
            driver <- getExecutablePath
            callProcess "cabal" (["haddock", "--with-haddock=" <> driver] <> flags)
        _ -> do
            flags <- expandResponse args
            let options prefix = mapMaybe (stripPrefix prefix) flags
                packages = options "--package-name="
                outputs = options "--odir="
            interfaces <- case (packages, outputs) of
                (["infector"], [output]) -> sublibraryInterface "internal" output "."
                (["infector-plugin"], [output]) -> sublibraryInterface "protocol" output "."
                (["infector-plugin:ghc-api"], [output]) -> do
                    files <- sublibraryInterface "protocol" (takeDirectory output) "../.."
                    traverse (siblingInterface output) files
                _ -> pure []
            resolved <- traverse (installedLinks (options "-B")) flags
            if flags == resolved
                then callProcess "haddock" (args <> map ("--read-interface=" <>) interfaces)
                else withSystemTempFile "infector-haddock.rsp" $ \file handle -> do
                    hSetEncoding handle utf8
                    hPutStr handle (escapeArgs (resolved <> map ("--read-interface=" <>) interfaces))
                    hClose handle
                    callProcess "haddock" ['@' : file]
            when ("--html" `elem` flags && any (`elem` ["infector", "infector:internal", "infector-plugin", "infector-plugin:ghc-api", "infector-plugin:protocol"]) packages) $
                mapM_ (repairDirectory (if any (elem ':') packages then "../" else "")) outputs

siblingInterface :: FilePath -> FilePath -> IO String
siblingInterface output interface = do
    here <- splitDirectories <$> canonicalizePath output
    there <- splitDirectories <$> canonicalizePath (takeDirectory interface)
    let relative (a : as) (b : bs) | a == b = relative as bs
        relative as bs = joinPath (map (const "..") as <> bs)
        url = escapeURIString (\c -> c == '/' || isUnreserved c) (relative here there)
    pure (url <> ",,hidden," <> interface)

-- | Use the compiler installation to resolve a relocatable HTML path before Haddock emits URLs.
installedLinks :: [FilePath] -> String -> IO String
installedLinks roots flag
    | Just value <- Text.stripPrefix "--read-interface=" (Text.pack flag)
    , [html, source, visibility, interface] <- Text.splitOn "," value
    , Just relative <- Text.stripPrefix "${pkgroot}/" html = do
        let candidates = [root </> Text.unpack relative | root <- roots] <> [takeDirectory (Text.unpack interface)]
        installed <- filterM (\dir -> doesFileExist (dir </> "doc-index.html")) candidates
        url <- case installed of
            [] -> compilerReference (Text.unpack interface) (Text.unpack relative)
            dir : _ -> do
                absolute <- canonicalizePath dir
                pure (Text.pack ("file://" <> escapeURIString (\c -> c == '/' || isUnreserved c) absolute))
        let sourceUrl = maybe source (url <>) (Text.stripPrefix html source)
        pure (Text.unpack ("--read-interface=" <> Text.intercalate "," [url, sourceUrl, visibility, interface]))
    | otherwise = pure flag

-- | Match the documentation directory to the registered compiler package when only its interface is available.
compilerReference :: FilePath -> FilePath -> IO Text
compilerReference interface relative = do
    registered <- words <$> readProcess "ghc-pkg" ["list", "--global", "--simple-output", takeBaseName interface] ""
    let directory = takeFileName relative
        matching = [package | package <- registered, package == directory || (package <> "-") `isPrefixOf` directory]
    case (matching, registered) of
        ([package], _) -> pure (reference package)
        ([], [package]) -> pure (reference package)
        _ -> fail ("cannot identify the compiler package for " <> interface)
  where
    reference package = "https://hackage.haskell.org/package/" <> Text.pack package <> "/docs"

-- | Cabal writes sublibrary interfaces below the package HTML directory in both output layouts.
sublibraryInterface :: String -> FilePath -> FilePath -> IO [FilePath]
sublibraryInterface name packageDocs packageFromComponent = do
    let relative = name </> name <> ".haddock"
        componentRoot = takeDirectory (takeDirectory (takeDirectory packageDocs))
        separate = componentRoot </> packageFromComponent </> "l" </> name </> "doc/html" </> takeFileName packageDocs
    take 1 <$> filterM doesFileExist [packageDocs </> relative, separate </> relative]

-- | Cabal copies a package's source listings beside the pages of its public library, and a sublibrary's pages lie one directory below those.
repairDirectory :: Text -> FilePath -> IO ()
repairDirectory packagePages root = do
    pages <- listDirectory root
    sources <- entries (root </> "src")
    origins <- entries ("docs" </> "source")
    let origin name
            | Text.unpack (Text.replace "." "-" name) <> ".html" `elem` pages = Nothing
            | Text.unpack name <> ".html" `elem` sources = Just ("src/" <> name <> ".html")
            | Text.unpack name <> ".hs" `elem` origins = Just (packagePages <> "docs/source/" <> name <> ".hs")
            | otherwise = Nothing
    forM_ (filter html pages) $ \page -> rewrite (root </> page) (repairApi origin)
    forM_ (filter html sources) $ \page -> rewrite (root </> "src" </> page) repairSource
  where
    html path = takeExtension path == ".html"
    entries directory = do
        exists <- doesDirectoryExist directory
        if exists then listDirectory directory else pure []

rewrite :: FilePath -> ([TagTree Text] -> [TagTree Text]) -> IO ()
rewrite file repair = do
    before <- tagTree . parseTags . decodeUtf8 <$> Bytes.readFile file
    let after = repair before
        voidTag name = name `elem` ["area", "base", "br", "col", "embed", "hr", "img", "input", "link", "meta", "param", "source", "track", "wbr"]
    when (before /= after) $
        Bytes.writeFile file (encodeUtf8 (renderTagsOptions renderOptions{optMinimize = voidTag} (flattenTree after)))

repairApi :: (Text -> Maybe Text) -> [TagTree Text] -> [TagTree Text]
repairApi origin trees = transformTree repair trees
  where
    classes =
        Map.fromList
            [ (identifier, Text.takeWhile (/= '#') href)
            | TagBranch "span" attrs headNodes <- universeTree trees
            , lookup "class" attrs == Just "inst-left"
            , let nodes = universeTree headNodes
            , TagBranch "span" toggle _ <- nodes
            , Just identifier <- [lookup "data-details-id" toggle]
            , _ : cls : _ <- [reverse (Text.splitOn ":" identifier)]
            , TagBranch "a" link _ <- nodes
            , Just href <- [lookup "href" link]
            , Text.isSuffixOf ("#t:" <> cls) href
            ]
    repair (TagBranch "details" attrs children)
        | Just identifier <- lookup "id" attrs =
            [TagBranch "details" attrs (concatMap (methodGroup identifier (Map.lookup identifier classes)) children)]
    repair (TagBranch "td" attrs children)
        | [identifier] <-
            [ value
            | TagBranch "span" group nodes <- children
            , lookup "class" group == Just "inst-left"
            , TagBranch "span" toggle _ <- nodes
            , Just value <- [lookup "data-details-id" toggle]
            ] =
            [TagBranch "td" attrs (map (permalink ("#" <> identifier)) children)]
    repair (TagBranch "p" attrs [intro@(TagLeaf (TagText label)), TagBranch "a" link name@[TagLeaf (TagText mdl)]])
        | Text.strip label == "Defined in"
        , Just path <- origin mdl =
            [TagBranch "p" attrs [intro, TagBranch "a" (setAttribute "href" path link) name]]
    repair node = [node]

methodGroup :: Text -> Maybe Text -> TagTree Text -> [TagTree Text]
methodGroup identifier classPage (TagBranch "div" attrs methods)
    | maybe False (elem "methods" . Text.words) (lookup "class" attrs) =
        [TagBranch "div" attrs (map signature methods)]
  where
    signature (TagBranch "p" ps (TagBranch "a" link name : rest))
        | Just href <- lookup "href" link
        , Just selector <- Text.stripPrefix "#v:" href
        , let anchor = identifier <> ":v:" <> selector
        , lookup "id" ps /= Just anchor =
            let self = "#" <> anchor
                method = TagBranch "a" (setAttribute "href" (maybe self (<> href) classPage) link) name
             in TagBranch "p" (setAttribute "id" anchor ps) (method : map (permalink self) rest)
    signature other = other
methodGroup _ _ node = [node]

permalink :: Text -> TagTree Text -> TagTree Text
permalink target (TagBranch "a" attrs caption)
    | lookup "class" attrs == Just "selflink" = TagBranch "a" (setAttribute "href" target attrs) caption
permalink _ node = node

setAttribute :: Text -> Text -> [(Text, Text)] -> [(Text, Text)]
setAttribute key value attrs = (key, value) : filter ((/= key) . fst) attrs

repairSource :: [TagTree Text] -> [TagTree Text]
repairSource trees = transformTree repair trees
  where
    anchors = Set.fromList [value | TagOpen _ attrs <- flattenTree trees, Just value <- [lookup "id" attrs]]
    repair (TagBranch tag attrs children)
        | Just value <- lookup "id" attrs
        , Text.any (== '%') value
        , let decoded = Text.pack (unEscapeString (Text.unpack value))
        , decoded /= value
        , Set.notMember decoded anchors =
            [TagBranch tag attrs (TagBranch "span" [("id", decoded)] [] : children)]
    repair node = [node]
