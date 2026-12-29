{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

-- | Patterns.
module Tilia.Render.Pattern
  ( hsPat,
    hsPatClosing,
    alternativePat,
    patArguments,
    fieldOcc,
    unboxedSum,
  )
where

import Data.Choice (Choice, pattern Is, pattern Isn't)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe, isJust)
import GHC.Hs
import GHC.Types.Basic (Arity, ConTag)
import GHC.Types.Name.Reader (RdrName)
import GHC.Types.SrcLoc (unLoc)
import Prelude hiding (break)

import Tilia.Doc.Combinators
import Tilia.Render.Block
import Tilia.Render.Context
import Tilia.Render.Literal (hsLit)
import Tilia.Render.Name
import Tilia.Render.Type
import Tilia.Span
import Tilia.Span.Ghc

-- | A pattern.
hsPat :: Ctx -> LPat GhcPs -> Doc
hsPat ctx = hsPatClosing ctx 1

-- | A pattern whose outermost bracket closes where it is told to.
hsPatClosing :: Ctx -> Int -> LPat GhcPs -> Doc
hsPatClosing ctx = hsPatIn ctx (Isn't #semisWhenBroken)

-- | The pattern of a @case@ or @\\case@ alternative, where an or-pattern
-- stands without parentheses.
alternativePat ::
  -- | The context.
  Ctx ->
  -- | Semicolons between the items of an or-pattern broken across lines?
  Choice "semisWhenBroken" ->
  -- | The pattern.
  LPat GhcPs ->
  Doc
alternativePat ctx semisWhenBroken = hsPatIn ctx semisWhenBroken 1

-- | A pattern that knows where it stands.
hsPatIn ::
  -- | The context.
  Ctx ->
  -- | Semicolons between the items of an or-pattern broken across lines?
  Choice "semisWhenBroken" ->
  -- | How many steps in from its opening bracket its outermost one closes.
  Int ->
  -- | The pattern.
  LPat GhcPs ->
  Doc
hsPatIn ctx semisWhenBroken closing l =
  at ctx l (patBody ctx semisWhenBroken closing (spanOf l))

-- | Every shape a pattern can take.
patBody ::
  -- | The context.
  Ctx ->
  -- | Semicolons between the items of an or-pattern broken across lines?
  Choice "semisWhenBroken" ->
  -- | How many steps in from its opening bracket its outermost one closes.
  Int ->
  -- | Where the pattern was written.
  Maybe Span ->
  -- | The pattern.
  Pat GhcPs ->
  Doc
patBody ctx semisWhenBroken closing here = \case
  WildPat _ -> txt "_"
  VarPat _ n -> name ctx n
  LazyPat tok p -> keywordAt (spanOf tok) "~" <> recur p
  AsPat tok n p -> name ctx n <> keywordAt (spanOf tok) "@" <> recur p
  ParPat parens' p ->
    inside
      (bracketWith closing (pairSpans parens') "(" ")")
      (hsPatIn ctx (Is #semisWhenBroken) 1 p)
  BangPat tok p -> keywordAt (spanOf tok) "!" <> recur p
  ListPat ann ps ->
    inside
      ( commaBracketWith
          (ctxCommaStyle ctx)
          closing
          (bracketSpans (al_brackets ann))
          "["
          "]"
      )
      (separated ps)
  TuplePat brackets ps boxity ->
    inside
      ( boxityBrackets
          (ctxCommaStyle ctx)
          boxity
          closing
          (pairSpans brackets)
      )
      (separated ps)
  OrPat _ ps -> itemsSepBy semisWhenBroken NoBrace (fmap recur (NE.toList ps))
  SumPat ann p tag arity ->
    unboxedSum closing (pairSpans (sumPatParens ann)) tag arity (ref (recur p))
  ConPat braces con details ->
    conPattern ctx closing here (pairSpans braces) con details
  ViewPat _ e p ->
    align $
      knotExpr (ctxKnot ctx) ctx e
        >+> joinedBy (reserved ctx "->")
          <> recur p
  SplicePat _ splice -> knotSplice (ctxKnot ctx) ctx DollarSplice splice
  LitPat _ lit -> hsLit lit
  NPat tok v (isJust -> negated) _ ->
    includeWhen negated (keywordAt (spanOf tok) "-" <> negativeLiteralGap ctx)
      <> at ctx v (outputable . ol_val)
  NPlusKPat plus n k _ _ _ ->
    align $
      name ctx n
        >+> break
          <> keywordAt (spanOf plus) "+"
          <> space
          <> at ctx k (outputable . ol_val)
  SigPat _ p HsPS{..} ->
    recur p >+> typeAscription ctx (spanOf p) (asSigType hsps_body)
  EmbTyPat tok (HsTP _ ty) ->
    keywordAt (spanOf tok) "type" <> space <> hsType ctx ty
  InvisPat (tok, _) (HsTP _ ty) ->
    keywordAt (spanOf tok) "@" <> hsType ctx ty
  where
    recur = hsPatIn ctx semisWhenBroken 1
    inside brackets = brackets . insideBrackets here . ref
    separated = commaSepAligned ctx . fmap recur

-- | A constructor pattern, in whichever of its three forms.
conPattern ::
  -- | The context.
  Ctx ->
  -- | How many steps in from its opening bracket the closing one of a
  -- constructor written as @()@ or @[]@ goes.
  Int ->
  -- | Where the pattern was written.
  Maybe Span ->
  -- | Where the braces around its fields were written, if it has them.
  (Maybe Span, Maybe Span) ->
  -- | The constructor.
  LocatedN RdrName ->
  -- | What it was applied to.
  HsConPatDetails GhcPs ->
  Doc
conPattern ctx closing here braces con details = case details of
  PrefixCon [] -> align (nameClosing ctx closing con)
  PrefixCon _ ->
    align (name ctx con >+> break <> ref (align arguments))
  RecCon _ -> name ctx con >+> break' <> ref arguments
  InfixCon l r ->
    layoutFrom ctx (spanOf l <> spanOf r) $
      hsPat ctx l >+> ref arguments
  where
    arguments = conArguments ctx here braces con details

-- | What a constructor of a pattern is applied to, as a part that what
-- follows the pattern is placed relative to, before it is lined up: its
-- arguments, its fields, or, written infix, the constructor and the
-- operand after it.
conArguments ::
  -- | The context.
  Ctx ->
  -- | Where the pattern was written.
  Maybe Span ->
  -- | Where the braces around its fields were written, if it has them.
  (Maybe Span, Maybe Span) ->
  -- | The constructor.
  LocatedN RdrName ->
  -- | What it was applied to.
  HsConPatDetails GhcPs ->
  Doc
conArguments ctx here braces con = \case
  PrefixCon args -> sepBy break (fmap (align . recur) args)
  RecCon (HsRecFields _ fields dotdot) ->
    bracketWith
      0
      braces
      "{"
      "}"
      ( insideBrackets
          here
          ( commaSep
              (ctxCommaStyle ctx)
              (fmap field (visibleFields dotdot fields))
          )
      )
  InfixCon l r ->
    attachOperator
      Normal
      id
      (spanOf l)
      (spanOf con)
      (spanOf r)
      (name ctx con)
      (recur r)
  where
    recur = hsPat ctx
    field = either wildcard (at_ ctx (patFieldBind ctx))
    wildcard l = at ctx l (const (txt ".."))
    visibleFields dotdot fields = case dotdot of
      Nothing -> Right <$> fields
      Just l -> (Right <$> fields) <> [Left l]

-- | The part of a pattern that what follows it is placed relative to: what
-- its constructor is applied to, marks and a name bound with \@ aside, and
-- otherwise the whole.
patArguments ::
  -- | The context.
  Ctx ->
  -- | The pattern.
  LPat GhcPs ->
  Doc
patArguments ctx p = fromMaybe (hsPat ctx p) (arguments p)
  where
    arguments q = case unLoc q of
      ConPat _ _ (PrefixCon []) -> Nothing
      ConPat braces con details ->
        Just
          (conArguments ctx (spanOf q) (pairSpans braces) con details)
      AsPat _ _ q' -> arguments q'
      BangPat _ q' -> arguments q'
      LazyPat _ q' -> arguments q'
      _ -> Nothing

-- | One field of a record pattern.
patFieldBind :: Ctx -> HsRecField GhcPs (LPat GhcPs) -> Doc
patFieldBind ctx HsFieldBind{..}
  | hfbPun = at ctx hfbLHS (fieldOcc ctx)
  | otherwise =
      at ctx hfbLHS (fieldOcc ctx) >+> joinedBy "=" <> hsPat ctx hfbRHS

-- | The name of a record field.
fieldOcc :: Ctx -> FieldOcc GhcPs -> Doc
fieldOcc ctx FieldOcc{..} = name ctx foLabel

-- | An unboxed sum: the one alternative that is present, with a bar for each
-- one that is not.
unboxedSum ::
  -- | How many steps in from the opening bracket the closing one goes.
  Int ->
  -- | Where the brackets were written.
  (Maybe Span, Maybe Span) ->
  -- | Which alternative is present.
  ConTag ->
  -- | How many alternatives there are.
  Arity ->
  -- | The alternative.
  Doc ->
  Doc
unboxedSum closing brackets tag arity d =
  spacedBracket
    0
    closing
    brackets
    "(#"
    "#)"
    (sepBy (txt "|") (before <> [space <> d <> space] <> after))
  where
    before = replicate (tag - 1) space
    after = replicate (arity - tag) space
