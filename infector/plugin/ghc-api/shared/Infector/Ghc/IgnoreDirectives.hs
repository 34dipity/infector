{-# LANGUAGE OverloadedStrings #-}

{- | Whole-line comments that exclude the edits of the next line of code or of the next binding from measurement.
Only the line comments of GHC's lexer count, and only on a line of their own in the module's own source.
A position that the plugin can't trace to the written source matches nothing.
-}
module Infector.Ghc.IgnoreDirectives (ignoreDirectives) where

import Control.Monad (guard)
import Data.Char (isSpace)
import Data.Data (Data, cast, gmapQ)
import Data.Kind (Type)
import Data.List (find, sortOn, tails)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Data.FastString (mkFastString, unpackFS)
import GHC.Data.Strict qualified as Strict
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Hs (GhcRn, HsBindLR (FunBind, fun_id), HsGroup, LHsBind, LSig, Sig (TypeSig))
import GHC.Parser.Annotation (getLocA)
import GHC.Parser.Lexer (ParseResult (POk), Token (ITblockComment, ITdocComment, ITdocOptions, ITlineComment), lexTokenStream)
import GHC.Types.Name (Name)
import GHC.Types.SrcLoc (BufPos (bufPos), BufSpan (bufSpanEnd, bufSpanStart), GenLocated (L), SrcSpan (RealSrcSpan), mkRealSrcLoc, srcSpanEndCol, srcSpanEndLine, srcSpanFile, srcSpanStartCol, srcSpanStartLine, unLoc)
import GHC.Unit.Module.ModSummary (ModSummary (ms_hspp_buf, ms_hspp_file, ms_hspp_opts))
import Infector.Ghc.Catalog (Catalog (catalogOperator), productCatalog)
import Infector.Ghc.Preprocessed (SourceBuffer, positionFailure, tokenContext)
import Infector.Protocol.Manifest (IgnoreDirective (IgnoreDirective, directiveSpan), MutantRecord (mutantOperator, mutantSpan), mutantRecordId)
import Infector.Protocol.MutantIdentity (SourcePath, SourceSpan, renderOperatorId, sourceSpan, spanEndColumn, spanEndLine, spanStartColumn, spanStartLine)
import Infector.Protocol.SourceText (SourceText, sourceContents, spanText)

-- | A token with its file, source positions, and offsets in GHC's input buffer.
type Lexeme :: Type
data Lexeme = Lexeme
    { lexemeToken :: Token
    , lexemeFile :: Text
    , lexemeStart :: (Int, Int)
    , lexemeEnd :: (Int, Int)
    , lexemeOffsets :: (Int, Int)
    }

-- | What a directive covers.
type Scope :: Type
data Scope = NextLine | NextBinding

-- | The scope, optional operator filter, and reason of a valid directive.
type Command :: Type
data Command = Command Scope (Maybe (Set Text)) Text

-- | A binding or type signature with the names that identify a single definition.
type Declared :: Type
data Declared = Bound (Maybe Name) | Signed [Name]

{- | The module's directives in source order, each with the mutants that it covers.
The callback checks whether a filename and line in the input buffer belong to the module's source.
Skip lexing when the source lacks the directive prefix.
-}
ignoreDirectives :: (Monad m) => (Text -> Int -> m Bool) -> ModSummary -> SourceBuffer -> SourceText -> Maybe (HsGroup GhcRn) -> SourcePath -> [MutantRecord] -> m [IgnoreDirective]
ignoreDirectives ownLine summary buffer source renamed path records
    | "infector:ignore-" `Text.isInfixOf` sourceContents source
    , Just input <- ms_hspp_buf summary
    , POk _ tokens <- lexTokenStream (initParserOpts (ms_hspp_opts summary)) input (mkRealSrcLoc (mkFastString (ms_hspp_file summary)) 1 1) =
        let lexemes =
                [ Lexeme
                    token
                    (Text.pack (unpackFS (srcSpanFile site)))
                    (srcSpanStartLine site, srcSpanStartCol site)
                    (srcSpanEndLine site, srcSpanEndCol site)
                    (bufPos (bufSpanStart offsets), bufPos (bufSpanEnd offsets))
                | L (RealSrcSpan site (Strict.Just offsets)) token <- tokens
                , bufSpanStart offsets /= bufSpanEnd offsets
                ]
         in sortOn directiveSpan . catMaybes
                <$> sequence
                    [ directive lexemes comment (Text.pack raw) (find (not . isComment . lexemeToken) rest)
                    | comment : rest <- tails lexemes
                    , ITlineComment raw _ <- [lexemeToken comment]
                    ]
    | otherwise = pure []
  where
    declarations = foldMap renamedDeclarations renamed

    directive lexemes lexeme full next
        | let text = fromMaybe full (Text.stripSuffix "\r" full)
              comment = trimmed (Text.length full - Text.length text) lexeme
        , Just (Command scope operators reason) <- parseCommand text = do
            placed <- written comment
            case placed of
                Just site
                    | Just (prefix, _) <- tokenContext buffer source (lexemeFile comment) site text
                    , Text.all (`elem` [' ', '\t']) prefix -> do
                        covered <- maybe (pure []) (coveredBy scope lexemes) next
                        let allowed record = maybe True (Set.member (renderOperatorId (mutantOperator record))) operators
                        pure (Just (IgnoreDirective site reason (Set.fromList [mutantRecordId path record | record <- covered, allowed record])))
                _ -> pure Nothing
        | otherwise = pure Nothing

    coveredBy scope lexemes target = do
        checked <- written target
        case (scope, checked) of
            (NextLine, Just site) -> pure [record | record <- records, spanStartLine (mutantSpan record) == spanStartLine site]
            (NextBinding, Just site)
                | Just (start, end) <- bindingAt declarations (fst (lexemeOffsets target))
                , Just final <- lexemeAt snd end lexemes -> do
                    opening <-
                        if start == fst (lexemeOffsets target)
                            then pure (Just site)
                            else maybe (pure Nothing) written (lexemeAt fst start lexemes)
                    closing <- written final
                    pure $ case (opening, closing) of
                        (Just from, Just to) -> [record | record <- records, within from to (mutantSpan record)]
                        _ -> []
            _ -> pure []

    -- Require the same token at the same offset in the module's source.
    written lexeme
        | Right site <- sourceSpan startLine startColumn endLine endColumn
        , Just text <- spanText source site
        , Nothing <- positionFailure buffer source (lexemeFile lexeme) site (Just (lexemeOffsets lexeme)) text = do
            own <- ownLine (lexemeFile lexeme) startLine
            pure (if own then Just site else Nothing)
        | otherwise = pure Nothing
      where
        (startLine, startColumn) = lexemeStart lexeme
        (endLine, endColumn) = lexemeEnd lexeme

-- | Exclude the carriage return of a CRLF line ending from a comment's span.
trimmed :: Int -> Lexeme -> Lexeme
trimmed count lexeme = lexeme{lexemeEnd = fmap (subtract count) (lexemeEnd lexeme), lexemeOffsets = fmap (subtract count) (lexemeOffsets lexeme)}

-- | The lexeme whose start or end, as the projection chooses, lies at this offset of the buffer.
lexemeAt :: ((Int, Int) -> Int) -> Int -> [Lexeme] -> Maybe Lexeme
lexemeAt end offset = find ((== offset) . end . lexemeOffsets)

within :: SourceSpan -> SourceSpan -> SourceSpan -> Bool
within from to site =
    (spanStartLine from, spanStartColumn from) <= (spanStartLine site, spanStartColumn site)
        && (spanEndLine site, spanEndColumn site) <= (spanEndLine to, spanEndColumn to)

{- | Find the binding that starts at the given offset.
A single-name type signature can lead to a later binding of its name.
-}
bindingAt :: [(Declared, (Int, Int))] -> Int -> Maybe (Int, Int)
bindingAt declarations start = case [declared | declared@(_, (from, _)) <- declarations, from == start] of
    [(Bound _, range)] -> Just range
    [(Signed [name], _)] -> case [range | (Bound (Just bound), range) <- declarations, bound == name] of
        [range] | fst range > start -> Just range
        _ -> Nothing
    _ -> Nothing

-- | Every renamed binding and type signature with its buffer offsets.
renamedDeclarations :: HsGroup GhcRn -> [(Declared, (Int, Int))]
renamedDeclarations = collect
  where
    collect :: (Data node) => node -> [(Declared, (Int, Int))]
    collect node = here <> concat (gmapQ collect node)
      where
        here = case cast node :: Maybe (LHsBind GhcRn) of
            Just binding@(L _ FunBind{fun_id = L _ name}) -> located (getLocA binding) (Bound (Just name))
            Just binding -> located (getLocA binding) (Bound Nothing)
            Nothing -> case cast node :: Maybe (LSig GhcRn) of
                Just signature@(L _ (TypeSig _ names _)) -> located (getLocA signature) (Signed (map unLoc names))
                _ -> []

    located :: SrcSpan -> Declared -> [(Declared, (Int, Int))]
    located (RealSrcSpan _ (Strict.Just offsets)) declared = [(declared, (bufPos (bufSpanStart offsets), bufPos (bufSpanEnd offsets)))]
    located _ _ = []

isComment :: Token -> Bool
isComment token = case token of
    ITlineComment{} -> True
    ITblockComment{} -> True
    ITdocComment{} -> True
    ITdocOptions{} -> True
    _ -> False

{- | The directive that a line comment's text spells.
It needs @--@, optional whitespace, an exact command, whitespace, an optional filter, and a reason that isn't blank.
A filter lists known operator IDs in brackets with commas between them.
-}
parseCommand :: Text -> Maybe Command
parseCommand comment = do
    body <- Text.stripStart <$> Text.stripPrefix "--" comment
    (scope, arguments) <- listToMaybe [(scope, rest) | (name, scope) <- [("infector:ignore-next", NextLine), ("infector:ignore-binding", NextBinding)], Just rest <- [Text.stripPrefix name body]]
    (operators, reason) <- filtered =<< separated arguments
    let stated = Text.strip reason
    guard (not (Text.null stated))
    pure (Command scope operators stated)
  where
    separated text = do
        (first, _) <- Text.uncons text
        guard (isSpace first)
        pure (Text.stripStart text)
    filtered arguments = case Text.stripPrefix "[" arguments of
        Nothing -> Just (Nothing, arguments)
        Just listed -> do
            let (inside, closing) = Text.breakOn "]" listed
                operators = map Text.strip (Text.splitOn "," inside)
            rest <- separated =<< Text.stripPrefix "]" closing
            guard (all (`Set.member` knownOperators) operators)
            pure (Just (Set.fromList operators), rest)

-- | Every operator ID in the product catalog.
knownOperators :: Set Text
knownOperators = Set.fromList (map catalogOperator (productCatalog []))
