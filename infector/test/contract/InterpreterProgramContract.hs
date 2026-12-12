{-# LANGUAGE OverloadedStrings #-}

-- | The contract of the campaign interpreter for whole programs, on a real temporary tree.
module InterpreterProgramContract (interpreterProgramTests) where

import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Bytes
import Infector.Adapter.CampaignInterpreter (interpret)
import Infector.Core.CampaignProgram (
    InterfaceEvidence (UnknownInterface, UsesManifest),
    Program,
    Step (DirectoryEntries, InterfaceUsesManifest, MakeDirectories, MakeNewDirectory, ReadFileBytes, ReadInterfaceEvidence, WriteFileAtomically),
    abortLine,
    request,
 )
import Infector.Core.Interruption (Waited (Answered))
import Infector.Protocol.Digest (fingerprintOf)
import InterpreterTree (namesIn, withBase)
import System.Directory (createDirectory)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))

interpreterProgramTests :: TestTree
interpreterProgramTests =
    testGroup
        "programs"
        [ testCase "performs a program's requests in order and finishes with its value" programInOrder
        , testCase "stops at a request that it can't answer with that request's line, and performs no later request" programStops
        , testCase "reads both witnesses from one compiler invocation and reopens a changed interface" interfaceReads
        , testCase "accepts no evidence from a compiler that prints a complete response and fails" failedInterfaceRead
        ]

{- | A compiler stand-in that records each call beside the interface, prints the interface's bytes as its response, and ends with this status.
It fails before that when an argument names the interface, since only the environment may carry the path.
-}
writeCompiler :: FilePath -> Int -> IO ()
writeCompiler compiler status = do
    writeFile compiler . unlines $
        [ "#!/bin/sh"
        , "for argument in \"$@\"; do case \"$argument\" in *\"$INFECTOR_INTERFACE\"*) exit 2 ;; esac; done"
        , "echo read >> \"$INFECTOR_INTERFACE.reads\""
        , "/bin/cat \"$INFECTOR_INTERFACE\""
        , "exit " <> show status
        ]
    setFileMode compiler 0o700

-- | The response of a compiler for an interface with these file dependencies and no source fingerprint.
responseOf :: [(FilePath, ByteString)] -> ByteString
responseOf files = Bytes.pack (show (Nothing :: Maybe String, [(path, show (fingerprintOf bytes)) | (path, bytes) <- files]))

interfaceReads :: Assertion
interfaceReads = withBase $ \base -> do
    let compiler = base </> "ghc"
        directory = base </> "a \"quoted\"\npath"
        interface = directory </> "Module.hi"
        manifest = interface <> ".infector.json"
        rules = interface <> ".infector-rules"
        spanning path = "/tmp/other\n" <> Bytes.unpack (responseOf [(path, "rules")])
    writeCompiler compiler 0
    createDirectory directory
    Bytes.writeFile interface (responseOf [(spanning rules, "other"), (manifest, "edits"), (rules, "rules")])
    Bytes.writeFile manifest "edits"
    Bytes.writeFile rules "rules"
    result <- interpret $ do
        edits <- request (InterfaceUsesManifest compiler manifest "edits" id)
        scope <- request (ReadInterfaceEvidence compiler interface (Just (rules, "rules")) id)
        _ <- request (WriteFileAtomically interface (responseOf [(spanning rules, "other")]) id)
        changed <- request (ReadInterfaceEvidence compiler interface (Just (rules, "rules")) id)
        pure (edits, scope, changed)
    result @?= Right (Answered True, Answered UsesManifest, Answered UnknownInterface)
    invocations <- Bytes.readFile (interface <> ".reads")
    Bytes.lines invocations @?= ["read", "read"]

failedInterfaceRead :: Assertion
failedInterfaceRead = withBase $ \base -> do
    let compiler = base </> "ghc"
        interface = base </> "Module.hi"
        manifest = interface <> ".infector.json"
        evidence = interpret $ do
            edits <- request (InterfaceUsesManifest compiler manifest "edits" id)
            scope <- request (ReadInterfaceEvidence compiler interface (Just (manifest, "edits")) id)
            pure (edits, scope)
    Bytes.writeFile interface (responseOf [(manifest, "edits")])
    Bytes.writeFile manifest "edits"
    writeCompiler compiler 0
    accepted <- evidence
    writeCompiler compiler 1
    rejected <- evidence
    (accepted, rejected) @?= (Right (Answered True, Answered UsesManifest), Right (Answered False, Answered UnknownInterface))

{- | A program that makes a directory, a new directory below it, writes a file there, reads the file back, and asks for the new directory again.
Its value holds each answer in order, so a request performed twice or out of order changes it.
-}
programInOrder :: Assertion
programInOrder = withBase $ \base -> do
    let directory = base </> "x" </> "y"
        run = directory </> "run"
        file = run </> "file"
        program :: Program (Bool, Bool, Bool, Maybe ByteString, [FilePath])
        program = do
            request (MakeDirectories [directory] ())
            new <- request (MakeNewDirectory run id)
            written <- request (WriteFileAtomically file "bytes\n" id)
            bytes <- request (ReadFileBytes file id)
            again <- request (MakeNewDirectory run id)
            names <- request (DirectoryEntries run id)
            pure (new, again, written, bytes, names)
    result <- interpret program
    result @?= Right (True, False, True, Just "bytes\n", ["file"])

-- | A program that makes a directory, lists a missing directory, and would then make another directory.
programStops :: Assertion
programStops = withBase $ \base -> do
    let missing = base </> "missing"
        listing :: Step [FilePath]
        listing = DirectoryEntries missing id
        program :: Program ()
        program = do
            request (MakeDirectories [base </> "before"] ())
            void (request listing)
            request (MakeDirectories [base </> "after"] ())
    result <- interpret program
    names <- namesIn base
    (result, names) @?= (Left (abortLine listing), ["before"])
