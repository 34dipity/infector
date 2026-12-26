{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The user guide, which both packages ship as @docs/README.md@ of the package directory, where cabal runs each suite.
A case renders a fenced block from the code and compares it with the guide, so a list in the guide can't outlive a change to the code.
-}
module UserGuide (assertGuideBlocks) where

import Control.Exception (IOException, try)
import Data.ByteString qualified as ByteString
import Data.Kind (Type)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import GHC.Stack (HasCallStack)
import Test.Tasty.HUnit (Assertion, assertEqual, assertFailure)

{- | Fails unless the section of the guide under this heading line holds exactly these fenced blocks, in this order.
A block is the text between its fences, with a line feed after each line.
The failure names the line of the calling case and shows the expected blocks between fences, so a maintainer can paste them into the guide.
-}
assertGuideBlocks :: (HasCallStack) => Text -> [Text] -> Assertion
assertGuideBlocks heading expected = do
    result <- try @IOException (ByteString.readFile guidePath)
    bytes <- either (\problem -> assertFailure ("cannot read " <> guidePath <> "; run this suite through cabal from the package directory: " <> show problem)) pure result
    guide <- either (\problem -> assertFailure (guidePath <> " isn't UTF-8: " <> show problem)) pure (decodeUtf8' bytes)
    assertEqual
        ("the fenced blocks of the section " <> Text.unpack heading <> " of " <> guidePath <> ", which this case renders from the code")
        (SectionBlocks (Just expected))
        (SectionBlocks (fencedBlocksUnder heading (Text.lines guide)))

-- | The guide relative to the package directory.
guidePath :: FilePath
guidePath = "docs/README.md"

{- | The fenced blocks of a section of the guide, or nothing when no line of the guide equals the section's heading.
A value shows as the guide writes it, with each block between fences, so the expected side of a failure is the text to paste.
-}
type SectionBlocks :: Type
newtype SectionBlocks = SectionBlocks (Maybe [Text])
    deriving stock (Eq)

instance Show SectionBlocks where
    show (SectionBlocks found) = case found of
        Nothing -> "no line that equals the heading"
        Just [] -> "no fenced block"
        Just blocks -> concatMap (\block -> "\n```text\n" <> Text.unpack block <> "```") blocks

{- | The fenced blocks of the section under this heading line, or nothing when no line of the guide equals the heading.
The section ends before the next heading of the same level or of a higher one, and a line inside a fenced block is never a heading.
-}
fencedBlocksUnder :: Text -> [Text] -> Maybe [Text]
fencedBlocksUnder heading guide = case break (== heading) guide of
    (_, _ : section) -> Just (blocks section)
    _ -> Nothing
  where
    blocks :: [Text] -> [Text]
    blocks [] = []
    blocks (line : rest)
        | endsSection line = []
        | "```" `Text.isPrefixOf` line = case break (== "```") rest of
            (body, after) -> Text.unlines body : blocks (drop 1 after)
        | otherwise = blocks rest

    level :: Int
    level = Text.length (Text.takeWhile (== '#') heading)

    endsSection :: Text -> Bool
    endsSection line = case Text.span (== '#') line of
        (marks, text) -> not (Text.null marks) && Text.length marks <= level && " " `Text.isPrefixOf` text
