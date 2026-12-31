{-# LANGUAGE OverloadedStrings #-}

-- | The contract of the campaign interpreter's requests that read or change the file system, on a real temporary tree.
module InterpreterFileContract (interpreterFileTests) where

import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.List (sort)
import Data.Set qualified as Set
import Infector.Adapter.CampaignInterpreter (interpret, perform)
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Core.CampaignProgram (
    Step (
        AppendDurably,
        CanonicalPath,
        CapturedBytes,
        DirectoriesIn,
        DirectoryEntries,
        ExistingRegularFiles,
        MakeDirectories,
        MakeNewDirectory,
        RandomBytes,
        ReadFileBytes,
        RefreshCabalRegistration,
        RegularFilesBelow,
        RegularFilesIn,
        RegularFilesInSubtrees,
        RemoveRuns,
        RemoveTemporary,
        ResolveReportDestination,
        WriteFileAtomically,
        WriteFileDurably
    ),
    SuiteOutputPaths (SuiteOutputPaths, suiteStandardError, suiteStandardOutput),
    abortLine,
    capturedBytes,
    temporaryPath,
 )
import InterpreterTree (abortsWithItsLine, answer, exactBytes, expectedBytes, expectedMode, namesIn, runNamed, superuser, withBase, withMode)
import System.Directory (
    createDirectory,
    createDirectoryIfMissing,
    createDirectoryLink,
    createFileLink,
    doesDirectoryExist,
    doesFileExist,
    pathIsSymbolicLink,
 )
import System.FilePath ((</>))
import System.Posix.Files (createLink)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, testCaseInfo, (@?=))

interpreterFileTests :: TestTree
interpreterFileTests =
    testGroup
        "file system"
        [ testGroup
            "reads"
            [ testCase "lists regular files, unreadable ones included, and links to them, never a directory named x.cabal, a dangling link, or a link loop" regularFilesIn
            , testCase "gives the exact bytes of a file and of a link to it" readExactBytes
            , testCaseInfo "gives nothing for a missing path, a dangling link, a directory, and a file without read permission" readNothing
            , testCase "gives the subset of the paths as given that name regular files, unreadable ones included, links followed, and paths that lead nowhere left out" existingRegularFiles
            , testCase "resolves symbolic links and .. to the canonical path of an existing entry, a directory included" canonicalPath
            , testCase "resolves a report destination through the links of its directory, and ends with its line where that directory doesn't exist" reportDestination
            , testCase "resolves a report destination in a directory without read permission, and writes the report into that directory" unreadableReportDirectory
            , testCase "gives the asked count of random bytes, and two answers of 16 bytes differ" randomBytes
            , testCase "lists the names of a directory without . and .., whatever each entry is" directoryEntries
            , testCase "walks every depth, a named link to a directory through its target, follows no link below, lists an unreadable file, and gives nothing for a path that leads nowhere or to a regular file" regularFilesBelow
            , testCase "walks only selected output directories through real directories below the build root" selectedOutputs
            , testCase "gives the bytes of a run's two output files together, where a missing file and a dangling link count none" bytesOfOutputs
            , testCase "gives the bytes of an output file without read permission, since it takes the size alone" bytesOfUnreadableOutput
            , testCase "gives the fixed line instead of a size for an output file whose name is longer than the file system takes" $
                withBase (\base -> abortsWithItsLine (CapturedBytes SuiteOutputPaths{suiteStandardOutput = base, suiteStandardError = base </> replicate 300 'a'} id))
            ]
        , testGroup
            "changes"
            [ testCase "makes directories with their parents, and an existing directory is no failure" makeDirectories
            , testCase "answers whether a directory is new, true for a new one and false for any existing entry, a regular file included" makeNewDirectory
            , testCase "removes exactly the named runs of any kind, a link without its target, and a missing run is no failure" removeRuns
            , testCase "writes the exact bytes, replaces an existing file, and leaves no other entry" writeExactBytes
            , testCase "replaces a file by a rename, so a hard link to the old file keeps the old bytes" writeByRename
            , testCase "replaces a symbolic link at the path by the written file and leaves the link's target" writeOverLink
            , testCase "writes through the one temporary file of the path, removes a stale one without following its link, and leaves no other entry" writeOverStaleTemporary
            , testCase "refreshes a registration only when its installed directories disagree with the active build" libraryRegistration
            , testCase "answers false for a missing parent and a directory, leaves the directory, and leaves no other entry" writeFailures
            , testCase "gives a written file the permission bits of a plainly created file beside it" writePermissions
            , testCase "appends the exact bytes after a file's bytes, creates a missing file with the bits of a plain creation, and leaves no other entry" appendExactBytes
            , testCaseInfo "answers false for an append below a missing parent, onto a directory, and onto a file without write permission, and changes none of them" appendFailures
            , testCase "answers false for an append onto a symbolic link, whether it leads nowhere or to a file, and changes neither target" appendThroughLinks
            , testCaseInfo "answers false for an append that would create the file in a directory that can't be read for its sync, and creates nothing" appendWithoutDirectorySync
            , testCase "writes durably the exact bytes with the bits of a plain creation, removes a stale temporary file without following it, and leaves no other entry" writeDurablyBytes
            , testCaseInfo "answers false for a durable write below a missing parent, onto a directory, and into a directory that can't be read for its sync, and changes none of them" writeDurablyFailures
            , testCase "removes the temporary file of a durable write of any kind, a link without its target, and a missing one is no failure" removeTemporary
            , testCase "names only the entries of a directory that are directories themselves, never a link to one" directoriesIn
            ]
        , testCaseInfo "gives exactly the fixed line of each request that can't be answered" abortLines
        ]

regularFilesIn :: Assertion
regularFilesIn = withBase $ \base -> do
    createDirectory (base </> "target")
    ByteString.writeFile (base </> "target" </> "real.cabal") "name: layout\n"
    ByteString.writeFile (base </> "layout.cabal") "name: layout\n"
    ByteString.writeFile (base </> "README") "readme\n"
    createFileLink (base </> "target" </> "real.cabal") (base </> "linked.cabal")
    createDirectory (base </> "x.cabal")
    createFileLink (base </> "missing.cabal") (base </> "dangling.cabal")
    ByteString.writeFile (base </> "closed.cabal") "name: closed\n"
    createFileLink (base </> "loop.cabal") (base </> "loop.cabal")
    names <- withMode (base </> "closed.cabal") 0o000 (answer (RegularFilesIn base id))
    sort names @?= ["README", "closed.cabal", "layout.cabal", "linked.cabal"]

readExactBytes :: Assertion
readExactBytes = withBase $ \base -> do
    ByteString.writeFile (base </> "file") exactBytes
    createFileLink (base </> "file") (base </> "link")
    results <- traverse (\path -> answer (ReadFileBytes path id)) [base </> "file", base </> "link"]
    results @?= [Just exactBytes, Just exactBytes]

{- | A missing path, a dangling link, and a directory each give nothing.
A file without read permission gives nothing as well, which only a user other than the superuser can see.
-}
readNothing :: IO String
readNothing = withBase $ \base -> do
    createDirectory (base </> "directory")
    createFileLink (base </> "missing") (base </> "dangling")
    ByteString.writeFile (base </> "secret") "secret\n"
    results <- traverse (\path -> answer (ReadFileBytes path id)) [base </> "missing", base </> "dangling", base </> "directory"]
    results @?= [Nothing, Nothing, Nothing]
    root <- superuser
    if root
        then pure "the superuser reads any file, so the case of a file without read permission didn't run"
        else do
            unreadable <- withMode (base </> "secret") 0o200 (answer (ReadFileBytes (base </> "secret") id))
            unreadable @?= Nothing
            pure "the case of a file without read permission ran"

bytesOfOutputs :: Assertion
bytesOfOutputs = withBase $ \base -> do
    ByteString.writeFile (base </> "stdout") (ByteString.replicate 1000 10)
    ByteString.writeFile (base </> "stderr") (ByteString.replicate 24 10)
    createFileLink (base </> "missing") (base </> "dangling")
    let bytesOf (output, errors) = interpret (capturedBytes SuiteOutputPaths{suiteStandardOutput = base </> output, suiteStandardError = base </> errors})
    counts <- traverse bytesOf [("stdout", "stderr"), ("stdout", "missing"), ("dangling", "stderr"), ("missing", "missing")]
    counts @?= map Right [1024, 1000, 24, 0]

-- | A read would hold a whole output file in memory, however large the suite made it.
bytesOfUnreadableOutput :: Assertion
bytesOfUnreadableOutput = withBase $ \base -> do
    ByteString.writeFile (base </> "stdout") (ByteString.replicate 1000 10)
    ByteString.writeFile (base </> "stderr") (ByteString.replicate 24 10)
    count <- withMode (base </> "stdout") 0o200 (interpret (capturedBytes SuiteOutputPaths{suiteStandardOutput = base </> "stdout", suiteStandardError = base </> "stderr"}))
    count @?= Right 1024

existingRegularFiles :: Assertion
existingRegularFiles = withBase $ \base -> do
    createDirectoryIfMissing True (base </> "src" </> "Dir.hs")
    ByteString.writeFile (base </> "src" </> "A.hs") "module A where\n"
    createFileLink (base </> "src" </> "A.hs") (base </> "src" </> "Link.hs")
    createFileLink (base </> "src" </> "Missing.hs") (base </> "src" </> "Dangling.hs")
    createFileLink (base </> "src" </> "LoopB.hs") (base </> "src" </> "LoopA.hs")
    createFileLink (base </> "src" </> "LoopA.hs") (base </> "src" </> "LoopB.hs")
    ByteString.writeFile (base </> "src" </> "Closed.hs") "module Closed where\n"
    existing <-
        withMode
            (base </> "src" </> "Closed.hs")
            0o000
            (answer (ExistingRegularFiles base ["src/A.hs", "./src/A.hs", "src/Link.hs", "src/Closed.hs", "src/Dir.hs", "src/Missing.hs", "src/Dangling.hs", "src/A.hs/Below.hs", "src/LoopA.hs"] id))
    existing @?= Set.fromList ["src/A.hs", "./src/A.hs", "src/Link.hs", "src/Closed.hs"]

canonicalPath :: Assertion
canonicalPath = withBase $ \base -> do
    createDirectory (base </> "real")
    ByteString.writeFile (base </> "real" </> "File.hs") "module File where\n"
    createDirectoryLink (base </> "real") (base </> "linked-directory")
    createFileLink (base </> "real" </> "File.hs") (base </> "linked-file")
    paths <- traverse (\path -> answer (CanonicalPath path id)) [base </> "linked-directory" </> "File.hs", base </> "linked-directory" </> ".." </> "real" </> "File.hs", base </> "linked-file"]
    paths @?= replicate 3 (base </> "real" </> "File.hs")
    directory <- answer (CanonicalPath (base </> "linked-directory") id)
    directory @?= base </> "real"

reportDestination :: Assertion
reportDestination = withBase $ \base -> do
    createDirectory (base </> "real")
    ByteString.writeFile (base </> "real" </> "old.json") "{}\n"
    createDirectoryLink (base </> "real") (base </> "linked")
    let destinations = [base </> "linked" </> "new.json", base </> "linked" </> "old.json", base </> "missing" </> "new.json", base </> "real" </> "old.json" </> "new.json"]
    results <- traverse (\path -> perform (ResolveReportDestination path id)) destinations
    results @?= [Right (base </> "real" </> name) | name <- ["new.json", "old.json"]] <> [Left (abortLine (ResolveReportDestination path id)) | path <- drop 2 destinations]

{- | A report destination in a directory that its user can search and write but can't read.
The request takes the directory's status alone, so it resolves the destination, and the write of a report into that directory works as well.
The superuser reads any directory, so only another user's run tells that check from one that opens the directory.
-}
unreadableReportDirectory :: Assertion
unreadableReportDirectory = withBase $ \base -> do
    let directory = base </> "write-only"
        path = directory </> "new.json"
    createDirectory directory
    (resolved, written) <- withMode directory 0o300 ((,) <$> perform (ResolveReportDestination path id) <*> answer (WriteFileAtomically path exactBytes id))
    bytes <- expectedBytes path
    (resolved, written, bytes) @?= (Right path, True, exactBytes)

randomBytes :: Assertion
randomBytes = do
    counts <- traverse (\count -> ByteString.length <$> answer (RandomBytes count id)) [0, 16, 1000]
    counts @?= [0, 16, 1000]
    first <- answer (RandomBytes 16 id)
    second <- answer (RandomBytes 16 id)
    assertBool "expected two answers of 16 random bytes to differ" (first /= second)

directoryEntries :: Assertion
directoryEntries = withBase $ \base -> do
    let directory = base </> "entries"
    createDirectoryIfMissing True (directory </> "sub")
    ByteString.writeFile (directory </> "a") "a\n"
    ByteString.writeFile (directory </> ".hidden") "hidden\n"
    createFileLink (directory </> "a") (directory </> "link")
    createFileLink (directory </> "missing") (directory </> "dangling")
    names <- answer (DirectoryEntries directory id)
    sort names @?= [".hidden", "a", "dangling", "link", "sub"]

regularFilesBelow :: Assertion
regularFilesBelow = withBase $ \base -> do
    let walked = base </> "walked"
    createDirectoryIfMissing True (walked </> "x" </> "y")
    createDirectoryIfMissing True (base </> "outside")
    ByteString.writeFile (walked </> "a.json") "a\n"
    ByteString.writeFile (walked </> "x" </> ".hidden") "hidden\n"
    ByteString.writeFile (walked </> "x" </> "y" </> "b.json") "b\n"
    ByteString.writeFile (base </> "outside" </> "c.json") "c\n"
    ByteString.writeFile (base </> "regular") "regular\n"
    createDirectoryLink (base </> "outside") (walked </> "linked-directory")
    createFileLink (walked </> "a.json") (walked </> "linked-file")
    ByteString.writeFile (walked </> "x" </> "closed.json") "closed\n"
    paths <- withMode (walked </> "x" </> "closed.json") 0o000 (answer (RegularFilesBelow walked id))
    sort paths @?= [walked </> "a.json", walked </> "x/.hidden", walked </> "x/closed.json", walked </> "x/y/b.json"]
    createDirectoryLink walked (base </> "walked-link")
    throughLink <- answer (RegularFilesBelow (base </> "walked-link") id)
    sort throughLink @?= [base </> "walked-link" </> below | below <- ["a.json", "x/.hidden", "x/closed.json", "x/y/b.json"]]
    createFileLink (base </> "loop") (base </> "loop")
    others <- traverse (\path -> answer (RegularFilesBelow path id)) [base </> "missing", base </> "regular", base </> "regular" </> "below", base </> "loop"]
    others @?= [[], [], [], []]

selectedOutputs :: Assertion
selectedOutputs = withBase $ \base -> do
    let root = base </> "build"
        active = root </> "unit/build"
        stale = root </> "unit/noopt/build"
        elsewhere = base </> "other"
        walk directory outputs = sort <$> answer (RegularFilesInSubtrees directory (Set.fromList outputs) id)
    mapM_ (createDirectoryIfMissing True) [active, stale, elsewhere </> "build"]
    mapM_ (\directory -> ByteString.writeFile (directory </> "M.json") "manifest") [active, stale, elsewhere </> "build"]
    createDirectoryLink elsewhere (root </> "linked-unit")
    createDirectoryLink elsewhere (active </> "linked-output")
    createFileLink (stale </> "M.json") (active </> "linked-file")
    let skipped = [root </> "linked-unit", root </> "linked-unit/build", root </> "missing", active </> "M.json", elsewhere, "unit/build", root </> "../other", root <> "-elsewhere"]
    walk root skipped >>= (@?= [])
    withMode stale 0o000 (walk root [active]) >>= (@?= [active </> "M.json"])
    let linked = base </> "linked-root"
    createDirectoryLink root linked
    walk linked [linked </> "unit/build"] >>= (@?= [linked </> "unit/build/M.json"])

libraryRegistration :: Assertion
libraryRegistration = withBase $ \base -> do
    let unit = base </> "build/example"
        cache = unit </> "cache"
        marker = cache </> "registration"
        database = base </> "packagedb/ghc-9.14.1"
        registration = database </> "example-0-inplace.conf"
        refresh directory = answer (RefreshCabalRegistration base "ghc-9.14.1" (UnitId "example-0-inplace") directory ())
        fields :: String -> FilePath -> ByteString.ByteString
        fields key directory = Char8.pack (unlines ["name: example", "version: 0", "id: example-0-inplace", key <> ": " <> show directory])
        check contents keep = do
            ByteString.writeFile registration contents
            ByteString.writeFile marker "cached"
            refresh unit
            doesFileExist marker >>= (@?= keep)
    mapM_ (createDirectoryIfMissing True) [database, cache, unit </> "build", unit </> "noopt/build"]
    check (fields "import-dirs" (unit </> "build")) True
    check (fields "library-dirs" (unit </> "build")) True
    check (fields "import-dirs" (unit </> "noopt/build")) False
    check "broken registration" False
    ByteString.writeFile marker "cached"
    createDirectoryLink unit (base </> "build/linked")
    refresh (base </> "build/linked")
    refresh (base </> "build/../build/example")
    ByteString.readFile marker >>= (@?= "cached")

makeDirectories :: Assertion
makeDirectories = withBase $ \base -> do
    createDirectory (base </> "existing")
    answer (MakeDirectories [base </> "x" </> "y" </> "z", base </> "existing", base </> "x" </> "y"] ())
    made <- traverse doesDirectoryExist [base </> "x" </> "y" </> "z", base </> "existing"]
    made @?= [True, True]

-- | A new directory, the same directory again, and a path where a regular file already exists, which stays unchanged.
makeNewDirectory :: Assertion
makeNewDirectory = withBase $ \base -> do
    ByteString.writeFile (base </> "file") "file\n"
    first <- answer (MakeNewDirectory (base </> "run") id)
    second <- answer (MakeNewDirectory (base </> "run") id)
    onFile <- answer (MakeNewDirectory (base </> "file") id)
    exists <- doesDirectoryExist (base </> "run")
    bytes <- expectedBytes (base </> "file")
    (first, second, onFile, exists, bytes) @?= (True, False, False, True, "file\n")

{- | A runs directory with four runs: a directory with entries below it, a regular file, a link to a directory, and a directory with a link inside.
The request names those four and a run without an entry, and leaves a run that it doesn't name and an entry that's no run.
-}
removeRuns :: Assertion
removeRuns = withBase $ \base -> do
    (directoryRun, directoryName) <- runNamed "0000000000000001"
    (fileRun, fileName) <- runNamed "0000000000000002"
    (linkRun, linkName) <- runNamed "0000000000000003"
    (innerLinkRun, innerLinkName) <- runNamed "0000000000000004"
    (missingRun, _) <- runNamed "0000000000000005"
    (_, keptName) <- runNamed "0000000000000006"
    let runs = base </> "runs"
        kept = base </> "kept"
    createDirectoryIfMissing True (runs </> directoryName </> "captures" </> "deep")
    ByteString.writeFile (runs </> directoryName </> "captures" </> "deep" </> "file") "file\n"
    ByteString.writeFile (runs </> fileName) "run\n"
    createDirectoryIfMissing True (kept </> "linked" </> "captures")
    ByteString.writeFile (kept </> "linked" </> "captures" </> "kept.json") "{}\n"
    ByteString.writeFile (kept </> "inner") "inner\n"
    createDirectoryLink (kept </> "linked") (runs </> linkName)
    createDirectory (runs </> innerLinkName)
    createFileLink (kept </> "inner") (runs </> innerLinkName </> "inner")
    createDirectory (runs </> keptName)
    ByteString.writeFile (runs </> "notes") "notes\n"
    answer (RemoveRuns runs [directoryRun, fileRun, linkRun, innerLinkRun, missingRun] ())
    remaining <- namesIn runs
    remaining @?= sort ["notes", keptName]
    targets <- traverse doesFileExist [kept </> "linked" </> "captures" </> "kept.json", kept </> "inner"]
    targets @?= [True, True]

writeExactBytes :: Assertion
writeExactBytes = withBase $ \base -> do
    let directory = base </> "written"
        path = directory </> "report.json"
    createDirectory directory
    new <- answer (WriteFileAtomically path exactBytes id)
    first <- expectedBytes path
    replaced <- answer (WriteFileAtomically path "short\n" id)
    second <- expectedBytes path
    names <- namesIn directory
    (new, first, replaced, second, names) @?= (True, exactBytes, True, "short\n", ["report.json"])

{- | A write after an earlier write left its temporary file, and another after it left a symbolic link there to a file elsewhere.
A process that a signal ends during a write leaves its temporary file.
Each write thus goes through the one temporary file that 'temporaryPath' names and removes a stale one first.
The removal never follows the link, and each write leaves the target alone in its directory.
-}
writeOverStaleTemporary :: Assertion
writeOverStaleTemporary = withBase $ \base -> do
    let directory = base </> "written"
        path = directory </> "report.json"
        temporary = temporaryPath path
        target = base </> "elsewhere"
    createDirectory directory
    ByteString.writeFile target "target\n"
    ByteString.writeFile temporary "{\"format\":"
    replaced <- answer (WriteFileAtomically path "first\n" id)
    first <- expectedBytes path
    afterStale <- namesIn directory
    createFileLink target temporary
    linked <- answer (WriteFileAtomically path "second\n" id)
    second <- expectedBytes path
    afterLink <- namesIn directory
    kept <- expectedBytes target
    (replaced, first, afterStale, linked, second, afterLink, kept) @?= (True, "first\n", ["report.json"], True, "second\n", ["report.json"], "target\n")

{- | A hard link in another directory to the old file, made before the write.
A write that puts a new file in place by a rename leaves the link with the old bytes, and a write into the old file changes both.
-}
writeByRename :: Assertion
writeByRename = withBase $ \base -> do
    let path = base </> "written" </> "report.json"
        link = base </> "links" </> "old-report.json"
    createDirectory (base </> "written")
    createDirectory (base </> "links")
    ByteString.writeFile path "old\n"
    createLink path link
    written <- answer (WriteFileAtomically path "new\n" id)
    current <- expectedBytes path
    old <- expectedBytes link
    (written, current, old) @?= (True, "new\n", "old\n")

-- | A symbolic link at the written path, which the write replaces by a regular file with the bytes, while the link's target keeps its own bytes.
writeOverLink :: Assertion
writeOverLink = withBase $ \base -> do
    let path = base </> "written" </> "report.json"
        target = base </> "elsewhere" </> "real.json"
    createDirectory (base </> "written")
    createDirectory (base </> "elsewhere")
    ByteString.writeFile target "target\n"
    createFileLink target path
    written <- answer (WriteFileAtomically path "new\n" id)
    link <- pathIsSymbolicLink path
    bytes <- expectedBytes path
    kept <- expectedBytes target
    (written, link, bytes, kept) @?= (True, False, "new\n", "target\n")

{- | A path below a missing parent, and a path that names a directory with a file in it.
Each answers false, the directory keeps its file, and no other entry appears in the tree.
-}
writeFailures :: Assertion
writeFailures = withBase $ \base -> do
    createDirectoryIfMissing True (base </> "target")
    ByteString.writeFile (base </> "target" </> "inside") "inside\n"
    before <- namesIn base
    results <- traverse (\path -> answer (WriteFileAtomically path "bytes\n" id)) [base </> "missing" </> "report.json", base </> "target"]
    after <- namesIn base
    inside <- namesIn (base </> "target")
    bytes <- expectedBytes (base </> "target" </> "inside")
    (results, after, inside, bytes) @?= ([False, False], before, ["inside"], "inside\n")

{- | A written file has the permission bits of a file that a plain creation gives under the process's umask.
Under a umask of 077, a write that keeps a temporary file's bits gives the same bits as a plain creation.
The test can't tell the two apart then.
-}
writePermissions :: Assertion
writePermissions = withBase $ \base -> do
    ByteString.writeFile (base </> "plain") "plain\n"
    written <- answer (WriteFileAtomically (base </> "written") "written\n" id)
    plainBits <- expectedMode (base </> "plain")
    writtenBits <- expectedMode (base </> "written")
    (written, writtenBits) @?= (True, plainBits)

{- | Two appends to a missing file: the first creates it, and the second puts its bytes after the first's.
A sync leaves nothing that a test can see without a crash of the system, so the case checks the bytes and the entries alone.
-}
appendExactBytes :: Assertion
appendExactBytes = withBase $ \base -> do
    let directory = base </> "journal"
        path = directory </> "journal.jsonl"
    createDirectory directory
    ByteString.writeFile (base </> "plain") "plain\n"
    created <- answer (AppendDurably path "first\n" id)
    appended <- answer (AppendDurably path exactBytes id)
    bytes <- expectedBytes path
    names <- namesIn directory
    plainBits <- expectedMode (base </> "plain")
    appendedBits <- expectedMode path
    (created, appended, bytes, names, appendedBits) @?= (True, True, "first\n" <> exactBytes, ["journal.jsonl"], plainBits)

{- | A path below a missing parent, a path that names a directory with a file in it, and a file without write permission.
Each answers false and keeps its earlier contents, which for the file without write permission only a user other than the superuser can see.
-}
appendFailures :: IO String
appendFailures = withBase $ \base -> do
    createDirectoryIfMissing True (base </> "target")
    ByteString.writeFile (base </> "target" </> "inside") "inside\n"
    ByteString.writeFile (base </> "closed") "closed\n"
    before <- namesIn base
    results <- traverse (\path -> answer (AppendDurably path "bytes\n" id)) [base </> "missing" </> "journal.jsonl", base </> "target"]
    after <- namesIn base
    inside <- namesIn (base </> "target")
    (results, after, inside) @?= ([False, False], before, ["inside"])
    root <- superuser
    if root
        then pure "the superuser writes any file, so the case of a missing write permission didn't run"
        else do
            closed <- withMode (base </> "closed") 0o444 (answer (AppendDurably (base </> "closed") "bytes\n" id))
            bytes <- expectedBytes (base </> "closed")
            (closed, bytes) @?= (False, "closed\n")
            pure "the case of a missing write permission ran"

{- | A symbolic link at the path that leads nowhere, and another that leads to a regular file.
The append follows neither, so each answers false, the dangling link's target stays absent, and the file keeps its bytes.
-}
appendThroughLinks :: Assertion
appendThroughLinks = withBase $ \base -> do
    createDirectory (base </> "elsewhere")
    ByteString.writeFile (base </> "elsewhere" </> "file") "file\n"
    createFileLink (base </> "elsewhere" </> "missing") (base </> "dangling")
    createFileLink (base </> "elsewhere" </> "file") (base </> "linked")
    results <- traverse (\path -> answer (AppendDurably path "bytes\n" id)) [base </> "dangling", base </> "linked"]
    created <- doesFileExist (base </> "elsewhere" </> "missing")
    bytes <- expectedBytes (base </> "elsewhere" </> "file")
    (results, created, bytes) @?= ([False, False], False, "file\n")

{- | An append that would create the file in a directory that the process may search and write but not read.
The append can't sync the directory's new entry, so it answers false and creates nothing, which only a user other than the superuser can see.
-}
appendWithoutDirectorySync :: IO String
appendWithoutDirectorySync = withBase $ \base -> do
    let directory = base </> "unreadable"
    createDirectory directory
    root <- superuser
    if root
        then pure "the superuser opens any directory, so the case of a directory that can't be read didn't run"
        else do
            appended <- withMode directory 0o300 (answer (AppendDurably (directory </> "journal.jsonl") "bytes\n" id))
            names <- namesIn directory
            (appended, names) @?= (False, [])
            pure "the case of a directory that can't be read ran"

{- | A durable write to a missing file, another over it after an earlier write left its temporary file, and a third after it left a symbolic link there.
The link leads to a file elsewhere.
Each write gives the exact bytes and the bits of a plain creation, removes a stale temporary file without following its link, and leaves no other entry.
-}
writeDurablyBytes :: Assertion
writeDurablyBytes = withBase $ \base -> do
    let directory = base </> "journal"
        path = directory </> "journal.jsonl"
        temporary = temporaryPath path
        target = base </> "elsewhere"
    createDirectory directory
    ByteString.writeFile (base </> "plain") "plain\n"
    ByteString.writeFile target "target\n"
    new <- answer (WriteFileDurably path exactBytes id)
    first <- expectedBytes path
    ByteString.writeFile temporary "{\"format\":1"
    replaced <- answer (WriteFileDurably path "short\n" id)
    second <- expectedBytes path
    createFileLink target temporary
    linked <- answer (WriteFileDurably path "third\n" id)
    third <- expectedBytes path
    names <- namesIn directory
    plainBits <- expectedMode (base </> "plain")
    writtenBits <- expectedMode path
    kept <- expectedBytes target
    (new, first, replaced, second, linked, third, names, writtenBits, kept) @?= (True, exactBytes, True, "short\n", True, "third\n", ["journal.jsonl"], plainBits, "target\n")

{- | A durable write below a missing parent, onto a directory with a file in it, and into a directory that the process may search and write but not read.
Each answers false, leaves its target unchanged, and leaves no temporary file, and the last case only a user other than the superuser can see.
-}
writeDurablyFailures :: IO String
writeDurablyFailures = withBase $ \base -> do
    createDirectoryIfMissing True (base </> "target")
    ByteString.writeFile (base </> "target" </> "inside") "inside\n"
    before <- namesIn base
    results <- traverse (\path -> answer (WriteFileDurably path "bytes\n" id)) [base </> "missing" </> "journal.jsonl", base </> "target"]
    after <- namesIn base
    inside <- namesIn (base </> "target")
    (results, after, inside) @?= ([False, False], before, ["inside"])
    root <- superuser
    if root
        then pure "the superuser opens any directory, so the case of a directory that can't be read didn't run"
        else do
            let directory = base </> "unreadable"
            createDirectory directory
            ByteString.writeFile (directory </> "journal.jsonl") "old\n"
            written <- withMode directory 0o300 (answer (WriteFileDurably (directory </> "journal.jsonl") "new\n" id))
            names <- namesIn directory
            bytes <- expectedBytes (directory </> "journal.jsonl")
            (written, names, bytes) @?= (False, ["journal.jsonl"], "old\n")
            pure "the case of a directory that can't be read ran"

{- | The temporary file of a durable write as a regular file, a directory with a file below it, a symbolic link to a file elsewhere, and a missing entry.
The request removes each, the link without its target, leaves the file beside them, and a missing temporary file is no failure.
-}
removeTemporary :: Assertion
removeTemporary = withBase $ \base -> do
    let path = base </> "journal.jsonl"
        temporary = temporaryPath path
        target = base </> "elsewhere"
    ByteString.writeFile path "journal\n"
    ByteString.writeFile target "target\n"
    let stale =
            [ ByteString.writeFile temporary "partial"
            , createDirectoryIfMissing True (temporary </> "deep") >> ByteString.writeFile (temporary </> "deep" </> "file") "file\n"
            , createFileLink target temporary
            , pure ()
            ]
    remaining <- traverse (\prepare -> prepare >> answer (RemoveTemporary path ()) >> namesIn base) stale
    kept <- traverse expectedBytes [path, target]
    (remaining, kept) @?= (replicate 4 ["elsewhere", "journal.jsonl"], ["journal\n", "target\n"])

{- | A directory with a directory, a regular file, a symbolic link to a directory, and a dangling link.
The request names the directory alone, since it takes each entry's own status.
-}
directoriesIn :: Assertion
directoriesIn = withBase $ \base -> do
    let runs = base </> "runs"
    createDirectoryIfMissing True (runs </> "0000000000000001" </> "captures")
    ByteString.writeFile (runs </> "0000000000000002") "run\n"
    createDirectory (base </> "kept")
    createDirectoryLink (base </> "kept") (runs </> "0000000000000003")
    createFileLink (base </> "missing") (runs </> "0000000000000004")
    names <- answer (DirectoriesIn runs id)
    sort names @?= ["0000000000000001"]

{- | One case for each request with a fixed line that reads or changes the file system, in which the interpreter can't answer it.
Five cases need a missing permission, which only a user other than the superuser can see.
A walk meets a directory below it that the process may not list.
A check of the source files meets a candidate below a directory that the process may not search, and a missing permission never means that nothing is there.
A removal meets a run with a read-only directory that holds a file, and the directory's permission bits stay as they were.
A check of the source files and a removal meet a directory that the process may search but not read.
-}
abortLines :: IO String
abortLines = withBase $ \base -> do
    ByteString.writeFile (base </> "regular") "regular\n"
    createFileLink (base </> "missing") (base </> "dangling")
    let missing = base </> "missing" </> "deeper"
    abortsWithItsLine (RegularFilesIn missing id)
    abortsWithItsLine (ExistingRegularFiles missing ["src/A.hs"] id)
    abortsWithItsLine (CanonicalPath missing id)
    abortsWithItsLine (CanonicalPath (base </> "dangling") id)
    abortsWithItsLine (RandomBytes (-1) id)
    abortsWithItsLine (MakeDirectories [base </> "fine", base </> "regular" </> "below"] ())
    abortsWithItsLine (MakeNewDirectory (missing </> "run") id)
    (run, _) <- runNamed "0000000000000001"
    abortsWithItsLine (RemoveRuns missing [run] ())
    abortsWithItsLine (DirectoryEntries missing id)
    abortsWithItsLine (DirectoryEntries (base </> "regular") id)
    abortsWithItsLine (DirectoriesIn missing id)
    abortsWithItsLine (DirectoriesIn (base </> "regular") id)
    abortsWithItsLine (RemoveTemporary (missing </> "journal.jsonl") ())
    abortsWithItsLine (RemoveTemporary (base </> "regular" </> "journal.jsonl") ())
    root <- superuser
    if root
        then pure "the superuser reads, searches, and changes any directory, so the five cases of a missing permission didn't run"
        else do
            let walked = base </> "walked"
                runs = base </> "runs"
                locked = runs </> "0000000000000002" </> "locked"
            createDirectoryIfMissing True (walked </> "closed")
            ByteString.writeFile (walked </> "closed" </> "file") "file\n"
            withMode (walked </> "closed") 0o000 (abortsWithItsLine (RegularFilesBelow walked id))
            withMode (walked </> "closed") 0o000 (abortsWithItsLine (RegularFilesInSubtrees walked (Set.singleton (walked </> "closed")) id))
            createDirectoryIfMissing True (base </> "unsearchable")
            ByteString.writeFile (base </> "unsearchable" </> "A.hs") "module A where\n"
            withMode (base </> "unsearchable") 0o600 (abortsWithItsLine (ExistingRegularFiles base ["unsearchable/A.hs"] id))
            (lockedRun, _) <- runNamed "0000000000000002"
            createDirectoryIfMissing True locked
            ByteString.writeFile (locked </> "file") "file\n"
            bits <- withMode locked 0o555 (abortsWithItsLine (RemoveRuns runs [lockedRun] ()) >> expectedMode locked)
            bits @?= 0o555
            let unreadable = base </> "unreadable"
            createDirectoryIfMissing True unreadable
            ByteString.writeFile (unreadable </> "A.hs") "module A where\n"
            withMode unreadable 0o300 $ do
                abortsWithItsLine (ExistingRegularFiles unreadable ["A.hs"] id)
                abortsWithItsLine (RemoveRuns unreadable [lockedRun] ())
            pure "the five cases of a missing permission ran"
