{- | The projection of typed Boolean expressions onto proof terms, on programs that a generator writes.
Each program holds one function of three Boolean arguments for each term, and it prints each function's result for a fixed list of arguments.
An argument is true, is false, or fails with its slot, and at most one argument of a call fails, so that GHC's order of evaluation can't change which failure a call shows.
-}
module BooleanRegionTests (booleanRegionTests) where

import BooleanTermModel (Outcome (Failed, Value), Term (And, Constant, If, Input, Not, Or), outcome)
import Data.List (intercalate)
import Data.Maybe (isNothing)
import Harness.Session (Harness, Optimisation (O1))
import Harness.Workspace (Workspace (workspaceRoot), withWorkspace)
import SwitchBuilds (buildPlain, printing, runProgram)
import SwitchPrograms (Program (Program))
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

booleanRegionTests :: Harness -> TestTree
booleanRegionTests harness =
    testGroup
        "Boolean regions"
        [ testCase "prints what the reference evaluator gives for a written program" $ do
            let terms = [And (Input 0) (Input 1), If (Not (Input 2)) (Constant True) (Or (Input 1) (Input 0))]
            observed <- withWorkspace $ \workspace -> do
                program <- written workspace terms
                buildPlain harness workspace O1 program
                runProgram workspace []
            observed @?= printing (expectedLines terms)
        ]

-- | The arguments of each call: every choice of true, false, or a failure for the three slots with at most one failure.
arguments :: [[Maybe Bool]]
arguments = [choice | choice <- traverse (const [Just True, Just False, Nothing]) [0 :: Int .. 2], length (filter isNothing choice) <= 1]

-- | The lines that the program of these terms prints: the outcome of each term for each choice of arguments.
expectedLines :: [Term] -> [String]
expectedLines terms = [shown (outcome (\slot -> maybe (Failed slot) Value (choice !! slot)) term) | term <- terms, choice <- arguments]
  where
    shown result = case result of
        Value value -> show value
        Failed slot -> show slot

-- | Writes the program of these terms into the workspace and gives it with its one module.
written :: Workspace -> [Term] -> IO Program
written workspace terms = do
    writeFile (workspaceRoot workspace </> "Main.hs") . unlines $
        ["module Main (main) where", "import Control.Exception (ErrorCall (ErrorCall), evaluate, try)"]
            <> concat [[name <> " :: Bool -> Bool -> Bool -> Bool", name <> " a b c = " <> expression term] | (name, term) <- zip names terms]
            <> [ "main :: IO ()"
               , "main = mapM_ observe [function (pick 0 x) (pick 1 y) (pick 2 z) | function <- [" <> intercalate ", " (take (length terms) names) <> "], (x, y, z) <- " <> show [(code x, code y, code z) | [x, y, z] <- arguments] <> "]"
               , "  where"
               , "    observe result = try (evaluate result) >>= putStrLn . either (\\(ErrorCall slot) -> slot) show"
               , "    pick :: Int -> Int -> Bool"
               , "    pick slot choice = case choice of { 0 -> False; 1 -> True; _ -> error (show slot) }"
               ]
    pure (Program (workspaceRoot workspace) ["Main.hs"] (expectedLines terms))
  where
    names = ["function" <> show index | index <- [0 :: Int ..]]
    code :: Maybe Bool -> Int
    code = maybe 2 fromEnum
    expression term = case term of
        Constant value -> show value
        Input slot -> [toEnum (fromEnum 'a' + slot)]
        Not inner -> "not (" <> expression inner <> ")"
        And left right -> "(" <> expression left <> " && " <> expression right <> ")"
        Or left right -> "(" <> expression left <> " || " <> expression right <> ")"
        If test yes no -> "(if " <> expression test <> " then " <> expression yes <> " else " <> expression no <> ")"
