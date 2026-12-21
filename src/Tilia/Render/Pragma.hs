{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

-- | The @{-# … #-}@ annotations that appear among declarations.
module Tilia.Render.Pragma
  ( pragmaBrackets,
    pragma,
    activation,
    inlineSpec,
    spelledAsWritten,
    instancePragmas,
    warnDecls,
    warningAt,
    warningTxt,
    warningSquares,
  )
where

import Data.Char (toUpper)
import Data.List (isInfixOf)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Data.FastString (unpackFS)
import GHC.Hs
import GHC.Types.Basic hiding (overlapMode)
import GHC.Types.SourceText
import GHC.Types.SrcLoc (GenLocated (..), unLoc)
import GHC.Unit.Module.Warnings
import Prelude hiding (break)

import Tilia.Doc (regionOf)
import Tilia.Doc.Combinators
import Tilia.Render.Context
import Tilia.Render.Literal (stringLiteral, writtenString)
import Tilia.Render.Name
import Tilia.Span (Span)
import Tilia.Span.Ghc (pairSpans, spanOf)

-- | Wrap a body in pragma braces, the opening one a 'ref' named by the
-- whole region of the body.
pragmaBrackets :: Doc -> Doc
pragmaBrackets body =
  align
    ( opener
        <> space
        <> body
        <> break
        <> indent 1 (ptr opener) (txt "#-}")
    )
  where
    opener = refAt (regionOf body) (txt "{-#")

-- | A named pragma with a body placed relative to its name.
pragma ::
  -- | The name.
  Text ->
  -- | The body.
  Doc ->
  Doc
pragma pragmaName body =
  pragmaBrackets (txt pragmaName >+> break <> body)

-- | The phase control of an @INLINE@ or @RULES@ pragma.
activation :: Activation -> Doc
activation = \case
  NeverActive -> txt "[~]"
  AlwaysActive -> mempty
  ActiveBefore _ n -> txt "[~" <> outputable n <> txt "]"
  ActiveAfter _ n -> txt "[" <> outputable n <> txt "]"
  FinalActive -> error "Tilia: FinalActive is not expected in parsed source"

-- | Which flavour of inlining was asked for, @INLINABLE@ and @NOINLINE@
-- spelled as written.
inlineSpec :: InlineSpec -> Doc
inlineSpec = \case
  Inline _ -> txt "INLINE"
  Inlinable src -> txt (spelledAsWritten "INLINABLE" "INLINEABLE" src)
  NoInline src -> txt (spelledAsWritten "NOINLINE" "NOTINLINE" src)
  Opaque _ -> txt "OPAQUE"
  NoUserInlinePrag -> mempty

-- | Whichever of two spellings of a pragma's name its source text uses, the
-- first where it has none.
spelledAsWritten :: Text -> Text -> SourceText -> Text
spelledAsWritten usual other = \case
  SourceText s
    | T.unpack other `isInfixOf` fmap toUpper (unpackFS s) -> other
  _ -> usual

-- | The overlap pragma of an instance.
overlapMode :: Ctx -> Maybe (LocatedP OverlapMode) -> Maybe Doc
overlapMode ctx mode = do
  m <- mode
  keyword <- spelled (unLoc m)
  pure (at ctx m (const (txt (braced keyword))))
  where
    braced keyword = "{-# " <> keyword <> " #-}"
    spelled = \case
      Overlappable{} -> Just "OVERLAPPABLE"
      Overlapping{} -> Just "OVERLAPPING"
      Overlaps{} -> Just "OVERLAPS"
      Incoherent{} -> Just "INCOHERENT"
      _ -> Nothing

-- | The pragmas in front of the head of an instance, its warning and its
-- overlap mode, each followed by a break.
instancePragmas ::
  -- | The context.
  Ctx ->
  -- | Its warning.
  Maybe (LWarningTxt GhcPs) ->
  -- | Its overlap mode.
  Maybe (LocatedP OverlapMode) ->
  Doc
instancePragmas ctx warning mode =
  foldMap ((<> break) . warningAt ctx) warning
    <> foldMap (<> break) (overlapMode ctx mode)

-- | A @WARNING@ or @DEPRECATED@ declaration.
warnDecls ::
  -- | The context.
  Ctx ->
  -- | The declaration.
  WarnDecls GhcPs ->
  Doc
warnDecls ctx (Warnings (_, opening) warnings) =
  layoutAcross ctx warnings
    . pragma keyword
    $ sepBy (semicolon <> break) (fmap (at_ ctx (warned ctx)) warnings)
  where
    keyword = spelledAsWritten "WARNING" "DEPRECATED" opening

-- | One of the things a warning declaration names.
warned :: Ctx -> WarnDecl GhcPs -> Doc
warned ctx (Warning (namespace, squares) names wtxt) =
  category
    <> namespaceSpec namespace
    <> commaSepUnderFirst (ctxCommaStyle ctx) 0 (fmap (name ctx) names)
    <> break
    <> literalList (ctxCommaStyle ctx) (pairSpans squares) literals
  where
    (_, category, literals) = warningParts wtxt

-- | A warning attached to a declaration, where it was written.
warningAt ::
  -- | The context.
  Ctx ->
  -- | The warning.
  LWarningTxt GhcPs ->
  Doc
warningAt ctx w = at ctx w (warningTxt ctx (warningSquares w))

-- | A warning attached to a name in an export list or to an instance.
warningTxt ::
  -- | The context.
  Ctx ->
  -- | Where the brackets around its messages were written.
  (Maybe Span, Maybe Span) ->
  -- | The warning.
  WarningTxt GhcPs ->
  Doc
warningTxt ctx squares wtxt =
  pragma
    keyword
    (category <> literalList (ctxCommaStyle ctx) squares literals)
  where
    (keyword, category, literals) = warningParts wtxt

-- | Where the brackets around a warning's messages were written.
warningSquares :: LWarningTxt GhcPs -> (Maybe Span, Maybe Span)
warningSquares (L l _) = pairSpans (apr_squares (anns l))

-- | Which keyword introduces a warning, which category it is filed under,
-- and what it says.
--
-- The keyword is written once for a whole declaration even when it names
-- several things, whereas the category belongs to each of them separately.
-- That is why the two do not come back as one piece of text.
warningParts :: WarningTxt GhcPs -> (Text, Doc, [LocatedE StringLiteral])
warningParts = \case
  DeprecatedTxt _ literals -> ("DEPRECATED", mempty, said literals)
  WarningTxt category _ literals ->
    ("WARNING", foldMap named category, said literals)
  where
    said = fmap (fmap hsDocString)
    named (unLoc -> InWarningCategory{..}) =
      txt "in" <> space <> written iwc_st iwc_wc <> space
    written (SourceText s) _ = stringLiteral s
    written NoSourceText wc = txt ("\"" <> showGhc (unLoc wc) <> "\"")

-- | One message is written bare; several go in a list.
literalList ::
  -- | Where the commas go.
  CommaStyle ->
  -- | Where the brackets were written.
  (Maybe Span, Maybe Span) ->
  -- | The messages.
  [LocatedE StringLiteral] ->
  Doc
literalList commas squares = \case
  [l] -> writtenString (unLoc l)
  ls ->
    bracketWith 0 squares "[" "]" $
      commaSep
        commas
        [located (spanOf l) (writtenString (unLoc l)) | l <- ls]
