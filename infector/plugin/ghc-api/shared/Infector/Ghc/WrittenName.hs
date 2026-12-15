{-# LANGUAGE OverloadedStrings #-}

-- | Recover the written qualifier and change the name token in a GHC occurrence.
module Infector.Ghc.WrittenName (replaceWrittenName, readsAsInfixMinus, opensLayout) where

import Control.Monad (guard)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Data.FastString (FastString, unpackFS)
import GHC.Data.Strict qualified as Strict
import GHC.Data.StringBuffer (nextChar, stringToStringBuffer)
import GHC.Parser.Lexer (ParserOpts, Token (ITbackquote, ITblockComment, ITconid, ITcparen, ITlineComment, ITminus, IToparen, ITqconid, ITqvarid, ITqvarsym, ITvarid, ITvarsym), lexTokenStream)
import GHC.Parser.Lexer qualified as Lexer
import GHC.Types.SrcLoc (BufPos (bufPos), BufSpan (bufSpanEnd, bufSpanStart), GenLocated (L), Located, SrcSpan (RealSrcSpan), mkRealSrcLoc, unLoc)
import GHC.Unit.Module (ModuleName, mkModuleNameFS)

-- | Start the module's lexer at the edited token with lookbehind for closing tokens and comments.
readsAsInfixMinus :: ParserOpts -> (Text, Text) -> Bool
readsAsInfixMinus options (prefix, suffix) =
    case Lexer.unP (Lexer.lexer False pure) (Lexer.initParserState options atMinus (mkRealSrcLoc "<occurrence>" 1 1)) of
        Lexer.POk _ (L _ ITminus) -> True
        Lexer.POk _ (L _ (ITvarsym name)) -> unpackFS name == "-"
        _ -> False
  where
    before = Text.takeEnd 2 prefix
    buffer = stringToStringBuffer (Text.unpack (before <> "-" <> suffix))
    atMinus = Text.foldl' (\cursor _ -> snd (nextChar cursor)) buffer before

-- | Whether moving the tokens on this line can move the start of an implicit layout block.
opensLayout :: ParserOpts -> Text -> Bool
opensLayout options line = case lexTokenStream options (stringToStringBuffer (Text.unpack line)) (mkRealSrcLoc "<condition>" 1 1) of
    Lexer.POk _ tokens -> pending 0 (map unLoc (filter (not . comment . unLoc) tokens))
    Lexer.PFailed _ -> True
  where
    pending :: Int -> [Token] -> Bool
    pending depth [] = depth > 0
    pending depth (token : rest) = case token of
        Lexer.ITlet -> pending (depth + 1) rest
        Lexer.ITin -> pending (max 0 (depth - 1)) rest
        Lexer.ITdo{} -> True
        Lexer.ITmdo{} -> True
        Lexer.ITrec -> True
        Lexer.ITof -> True
        Lexer.ITwhere -> True
        Lexer.ITlcase -> True
        Lexer.ITlcases -> True
        Lexer.ITif
            | Lexer.ITvbar : _ <- rest -> True
            | Lexer.ITvocurly : Lexer.ITvbar : _ <- rest -> True
        _ -> pending depth rest

comment :: Token -> Bool
comment (ITblockComment _ _) = True
comment (ITlineComment _ _) = True
comment _ = False

replaceWrittenName :: ParserOpts -> Text -> Text -> Text -> Maybe (Maybe ModuleName, Text)
replaceWrittenName options original replacement written
    | written == original = Just (Nothing, replacement)
    | otherwise = case lexTokenStream options (stringToStringBuffer (Text.unpack written)) (mkRealSrcLoc "<occurrence>" 1 1) of
        Lexer.POk _ tokens -> do
            L (RealSrcSpan _ (Strict.Just offsets)) token <- nameToken (filter (not . comment . unLoc) tokens)
            (qualifier, name) <- spelling token
            guard (name == original)
            let start = bufPos (bufSpanStart offsets)
                end = bufPos (bufSpanEnd offsets)
                qualified = foldMap ((<> ".") . pack) qualifier <> original
            guard (Text.take (end - start) (Text.drop start written) == qualified)
            pure (mkModuleNameFS <$> qualifier, Text.take (end - Text.length original) written <> replacement <> Text.drop end written)
        _ -> Nothing
  where
    nameToken :: [Located Token] -> Maybe (Located Token)
    nameToken [token] = Just token
    nameToken [L _ IToparen, token, L _ ITcparen] = Just token
    nameToken [L _ ITbackquote, token, L _ ITbackquote] = Just token
    nameToken _ = Nothing

    spelling :: Token -> Maybe (Maybe FastString, Text)
    spelling (ITvarid name) = Just (Nothing, pack name)
    spelling (ITconid name) = Just (Nothing, pack name)
    spelling (ITvarsym name) = Just (Nothing, pack name)
    spelling ITminus = Just (Nothing, "-")
    spelling (ITqvarid (qualifier, name)) = Just (Just qualifier, pack name)
    spelling (ITqconid (qualifier, name)) = Just (Just qualifier, pack name)
    spelling (ITqvarsym (qualifier, name)) = Just (Just qualifier, pack name)
    spelling _ = Nothing

    pack :: FastString -> Text
    pack = Text.pack . unpackFS
