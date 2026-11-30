{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeFamilies #-}

-- | Types.
module Tilia.Render.Type
  ( hsType,
    hsTypeBody,
    hsSigType,
    hsSigTypeBody,
    typeAscription,
    ascribedNames,
    context,
    leftContext,
    contextOf,
    contextParens,
    tyVarBndr,
    Visibility (..),
    forallBndrs,
    quantifier,
    forallTelescope,
    outerBndrs,
    recordFieldsAt,
    fieldsUnder,
    fieldDoc,
    conDeclField,
    documentedConDeclField,
    strictness,
    typeArgument,
    typeArgSpan,
    typeIsDocumented,
    signaturePart,
    documentedParts,
    typeBreak,
    asSigType,
  )
where

import Data.Choice (Choice, fromBool, isTrue)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T
import GHC.Hs hiding (UnicodeSyntax)
import GHC.LanguageExtensions.Type (Extension (UnicodeSyntax))
import GHC.Types.Basic (funPrec)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name.Reader (RdrName, isUnqual, rdrNameOcc)
import GHC.Types.SourceText
import GHC.Types.SrcLoc (GenLocated (..), getLoc, unLoc)
import GHC.Types.Var (Specificity (..))
import Prelude hiding (break)

import Tilia.Doc.Combinators
import Tilia.Fixity (typeOperatorNamespace)
import Tilia.Render.Context
import Tilia.Render.Haddock
import Tilia.Render.Literal (stringLiteral)
import Tilia.Render.Name
import Tilia.Render.Operator
import Tilia.Span
import Tilia.Span.Ghc

-- | A type.
hsType :: Ctx -> LHsType GhcPs -> Doc
hsType ctx l = at ctx l (hsTypeBody ctx (spanOf l))

-- | A type whose location the caller has already entered.
hsTypeBody :: Ctx -> Maybe Span -> HsType GhcPs -> Doc
hsTypeBody ctx here t = typeBody ctx (fromBool (typeIsDocumented t)) here t

-- | The body of a type, with the decision about its arguments handed down.
typeBody ::
  -- | The context.
  Ctx ->
  -- | Does the whole type carry documentation?
  Choice "documented" ->
  -- | Where the type was written.
  Maybe Span ->
  -- | The type.
  HsType GhcPs ->
  Doc
typeBody ctx documented here = \case
  HsForAllTy _ tele t ->
    (if isTrue documented then broken else id) $
      forallTelescope ctx betweenArgs (spanOf t) tele
        <> signaturePart ctx (hsType ctx) t
  HsQualTy _ qs t ->
    context ctx qs
      <> joinedByArrow
        ctx
        betweenArgs
        (spanOf qs)
        (spanOf t)
        (reserved ctx "=>")
      <> case unLoc t of
        HsQualTy{} -> recur (unLoc t)
        HsFunTy{} -> hsType ctx t
        _ -> signaturePart ctx recurAt t
  HsTyVar tok promoted n -> promotion (spanOf tok) promoted n <> name ctx n
  HsAppTy _ f x ->
    let (func, args) = gatherAppArgs f [x]
     in layoutFrom ctx (spanOf f <> spansOf args) . align $
          hsType ctx func
            >+> break
              <> sepBy break (fmap (hsType ctx) args)
  HsAppKindTy tok ty kd ->
    align
      ( hsType ctx ty
          >+> break
            <> keywordAt (spanOf tok) "@"
            <> hsType ctx kd
      )
  HsFunTy _ multAnn x y ->
    signaturePart ctx (hsType ctx) x
      <> joinedByFunctionArrow
        ctx
        recurAt
        betweenArgs
        (spanOf x)
        (spanOf y)
        multAnn
      <> fenced result
    where
      result = case unLoc y of
        HsFunTy{} -> recur (unLoc y)
        _ -> signaturePart ctx recurAt y
      fenced = case ctxArrowStyle ctx of
        TrailingArrows -> fence (fmap endOf (arrowSpan multAnn) <> spanOf y)
        LeadingArrows -> id
  HsListTy brackets t ->
    layoutFrom ctx (spanOf t) $
      bracketWith
        0
        (parenSpans brackets)
        "["
        "]"
        (insideBrackets here (hsType ctx t))
  HsTupleTy brackets sort xs ->
    layoutFrom ctx (spansOf xs) $
      tupleBrackets
        (ctxCommaStyle ctx)
        (parenSpans brackets)
        sort
        ( insideBrackets
            here
            (commaSep (ctxCommaStyle ctx) (fmap (align . hsType ctx) xs))
        )
  HsSumTy brackets xs ->
    spacedBracket
      0
      0
      (parenSpans brackets)
      "(#"
      "#)"
      (sepBy (joinedBy "|") (fmap (align . hsType ctx) xs))
  HsOpTy _ _ x op y -> typeChain ctx x op y
  HsParTy brackets t ->
    layoutFrom
      ctx
      (spanOf t)
      (parens (pairSpans brackets) (insideBrackets here (hsType ctx t)))
  HsIParamTy _ n t ->
    align (at ctx n outputable >+> typeAscription ctx (spanOf n) (asSigType t))
  HsStarTy _ _ -> txt (reserved ctx "*")
  HsKindSig _ t k ->
    align (hsType ctx t >+> typeAscription ctx (spanOf t) (asSigType k))
  HsSpliceTy _ splice -> knotSplice (ctxKnot ctx) ctx DollarSplice splice
  HsDocTy _ t str -> haddockInline ctx Pipe str <> hsType ctx t
  HsExplicitListTy (tok, open, close) promoted xs ->
    ticked (spanOf tok) promoted (spanOf open <> spanOf close) $
      bracketWith
        0
        (spanOf open, spanOf close)
        "["
        "]"
        ( insideBrackets
            here
            ( quoteGap promoted xs
                <> commaSep (ctxCommaStyle ctx) (fmap (align . hsType ctx) xs)
            )
        )
  HsExplicitTupleTy (tok, open, close) promoted xs ->
    ticked (spanOf tok) promoted (spanOf open <> spanOf close) $
      parens
        (spanOf open, spanOf close)
        ( insideBrackets
            here
            ( quoteGap promoted xs
                <> commaSep (ctxCommaStyle ctx) (fmap (align . hsType ctx) xs)
            )
        )
  HsTyLit _ t -> case t of
    HsStrTy (SourceText s) _ -> stringLiteral s
    other -> outputable other
  HsWildCardTy _ -> txt "_"
  XHsType ext -> case ext of
    HsCoreTy t -> outputable t
    HsBangTy (_, _, bang) (HsSrcBang _ unpacked strict) t ->
      unpackPragma unpacked
        <> strictness (spanOf bang) strict
        <> hsType ctx t
    HsRecTy ann fields ->
      recordFields ctx Nothing (bracketSpans (al_brackets ann)) fields
  where
    recur = typeBody ctx documented Nothing
    recurAt l = at ctx l (typeBody ctx documented (spanOf l))
    betweenArgs = typeBreak (isTrue documented)

-- | A part of a signature's type that goes on a line of its own, with its
-- Haddock under it where arrows lead, since above it the Haddock would come
-- between the part and the arrow in front of it.
signaturePart ::
  -- | The context.
  Ctx ->
  -- | How to print the part, or the type under its Haddock.
  (LHsType GhcPs -> Doc) ->
  -- | The part.
  LHsType GhcPs ->
  Doc
signaturePart ctx render l = case unLoc l of
  HsDocTy _ t str -> case ctxArrowStyle ctx of
    TrailingArrows -> at ctx l (const (haddockInline ctx Pipe str <> render t))
    LeadingArrows -> render t <> newline <> haddock ctx Caret Open str
  _ -> render l

-- | The parts of a signature's type that carry a Haddock and end a line of
-- the type as written, so that what is written under them comes out under
-- the Haddock.
documentedParts :: LHsType GhcPs -> [LHsType GhcPs]
documentedParts = go Nothing
  where
    go next l = case unLoc l of
      HsDocTy{} -> [l | not (sameLine (spanOf l) next)]
      HsForAllTy _ _ t -> go Nothing t
      HsQualTy _ _ t -> go Nothing t
      HsFunTy _ _ x y -> go (spanOf y) x <> go Nothing y
      _ -> []

-- | A chain of type operators, regrouped by precedence.
typeChain :: Ctx -> LHsType GhcPs -> LocatedN RdrName -> LHsType GhcPs -> Doc
typeChain ctx x op y =
  renderChain ctx (uncurry (associate fixity) (flattenAround split x op y))
  where
    split t = case unLoc t of
      HsOpTy _ _ l o r -> Just (l, o, r)
      _ -> Nothing
    fixity o = operatorFixity ctx (typeOperatorNamespace (unLoc o)) (unLoc o)

-- | Print a chain of type operators once precedence has regrouped it.
renderChain :: Ctx -> OpChain (LHsType GhcPs) (LocatedN RdrName) -> Doc
renderChain ctx = chainAt 1
  where
    -- A chain that is the first operand of another, a later operand of which
    -- is a chain too, puts its operators a step further in than that chain's,
    -- as the later one does.
    chainAt steps = \case
      Operand t -> hsType ctx t
      chain@(Chain operands@(firstOne :| _) operators) ->
        layoutFrom ctx (chainSpan spanOf chain) $
          let first' =
                chainAt
                  (if any isChain (NE.tail operands) then steps + 1 else steps)
                  firstOne
           in ref first'
                <> foldMap
                  (piece (indent steps (ptr first')))
                  (links operands operators)
    piece placing (previous, op, operand, _) =
      attachOperator
        Normal
        placing
        (chainSpan spanOf previous)
        (spanOf op)
        (chainSpan spanOf operand)
        (name ctx op)
        (chainAt 1 operand)

-- | Gather a nest of applications into a head and its arguments.
gatherAppArgs ::
  LHsType GhcPs ->
  [LHsType GhcPs] ->
  (LHsType GhcPs, [LHsType GhcPs])
gatherAppArgs f known = case unLoc f of
  HsAppTy _ l r -> gatherAppArgs l (r : known)
  _ -> (f, known)

-- | The brackets a tuple type is written with.
tupleBrackets ::
  -- | Where the commas go.
  CommaStyle ->
  -- | Where the brackets were written.
  (Maybe Span, Maybe Span) ->
  -- | Which kind of tuple.
  HsTupleSort ->
  -- | The items, separated.
  Doc ->
  Doc
tupleBrackets commas brackets = \case
  HsUnboxedTuple -> spacedBracket (commaWidth commas) 0 brackets "(#" "#)"
  HsBoxedOrConstraintTuple -> parens brackets

-- | A list or tuple behind the tick that promotes it, if any, its brackets
-- then a region apart from the tick, so that a comment after the opening
-- one stays inside them.
ticked ::
  -- | Where the tick was written.
  Maybe Span ->
  -- | Whether there is one.
  PromotionFlag ->
  -- | Where the brackets were written.
  Maybe Span ->
  -- | The brackets and what they hold.
  Doc ->
  Doc
ticked here promoted brackets d = case promoted of
  IsPromoted -> keywordAt here "'" <> maybe id located brackets d
  NotPromoted -> d

-- | The tick on a promoted name, held off it where the name's second
-- character is a tick too, as @'B'@ would read as a character literal.
promotion ::
  -- | Where the tick was written.
  Maybe Span ->
  -- | Whether there is one.
  PromotionFlag ->
  -- | The name.
  LocatedN RdrName ->
  Doc
promotion _ NotPromoted _ = mempty
promotion here IsPromoted n =
  keywordAt here "'"
    <> includeWhen (beginsWithTick (showGhc (unLoc n))) space
  where
    beginsWithTick shown = case T.uncons (T.drop 1 shown) of
      Just ('\'', _) -> True
      _ -> False

-- | A promoted list or tuple whose first element is itself promoted needs a
-- space, or @'['a]@ would begin with a character literal.
quoteGap :: PromotionFlag -> [LHsType GhcPs] -> Doc
quoteGap IsPromoted (t : _) | startsWithTick (unLoc t) = space
quoteGap _ _ = mempty

-- | Does this type begin with a tick of its own?
startsWithTick :: HsType GhcPs -> Bool
startsWithTick = \case
  HsAppTy _ (L _ f) _ -> startsWithTick f
  HsAppKindTy _ (L _ t) _ -> startsWithTick t
  HsOpTy _ _ (L _ x) _ _ -> startsWithTick x
  HsKindSig _ (L _ t) _ -> startsWithTick t
  HsTyVar _ IsPromoted _ -> True
  HsExplicitTupleTy{} -> True
  HsExplicitListTy{} -> True
  HsTyLit _ HsCharTy{} -> True
  _ -> False

-- | The pragma asking for a field to be unpacked, or not to be.
unpackPragma :: SrcUnpackedness -> Doc
unpackPragma = \case
  SrcUnpack -> txt "{-# UNPACK #-}" <> space
  SrcNoUnpack -> txt "{-# NOUNPACK #-}" <> space
  NoSrcUnpack -> mempty

-- | The @!@ or @~@ in front of a field or a binding.
strictness ::
  -- | Where it was written.
  Maybe Span ->
  -- | Which it is, if either.
  SrcStrictness ->
  Doc
strictness here = \case
  SrcLazy -> keywordAt here "~"
  SrcStrict -> keywordAt here "!"
  NoSrcStrict -> mempty

-- | The break between the parts of a type, a hard one where the type
-- carries documentation, which ends its line.
typeBreak :: Bool -> Doc
typeBreak documented = if documented then newline else break

-- | Does any argument of this type carry documentation?
typeIsDocumented :: HsType GhcPs -> Bool
typeIsDocumented = any documented . spine
  where
    documented = \case
      HsDocTy{} -> True
      _ -> False

-- | The pieces of a type that a signature would put on lines of their own:
-- the argument and result types, and whatever a @forall@ or a context is
-- wrapped around.
--
-- Not the types nested inside those. A Haddock written on an element of a
-- list argument documents the element and says nothing about how the
-- signature it sits in should be laid out.
spine :: HsType GhcPs -> [HsType GhcPs]
spine t =
  t : case t of
    HsFunTy _ _ a b -> spine (unLoc a) <> spine (unLoc b)
    HsForAllTy _ _ b -> spine (unLoc b)
    HsQualTy _ _ b -> spine (unLoc b)
    _ -> []

-- | A class context, as it appears before a @=>@.
context :: Ctx -> LHsContext GhcPs -> Doc
context ctx l =
  at ctx l $
    contextOf ctx (spanOf l) (contextParens l) bare (hsType ctx)
      . fmap unbracket
  where
    -- funPrec is opPrec, yet a context may be an operator application.
    bare t = case unLoc t of
      HsOpTy{} -> True
      other -> not (hsTypeNeedsParens funPrec other)
    unbracket t = case unLoc t of
      HsParTy _ inner | not (headedByMacro inner) -> unbracket inner
      _ -> t
    headedByMacro t = case unLoc t of
      HsTyVar _ _ (L _ n) ->
        isUnqual n
          && Set.member (T.pack (occNameString (rdrNameOcc n))) (ctxMacros ctx)
      HsAppTy _ f _ -> headedByMacro f
      _ -> False

-- | A context standing to the left of a @=>@, with the arrow and the break
-- beside it.
leftContext ::
  -- | The context.
  Ctx ->
  -- | What the arrow leads to.
  Maybe Span ->
  -- | The constraints.
  LHsContext GhcPs ->
  Doc
leftContext ctx after ctxt =
  context ctx ctxt
    <> joinedByArrow ctx break (spanOf ctxt) after (reserved ctx "=>")

-- | A context over anything that can stand as a constraint.
--
-- A lone constraint keeps the parentheses written around it where the
-- context was written over several lines.
contextOf ::
  HasLoc a =>
  -- | The context.
  Ctx ->
  -- | Where the context was written.
  Maybe Span ->
  -- | Where the parentheses around it were written, where there are any.
  (Maybe Span, Maybe Span) ->
  -- | Can this constraint, when it is the only one, go without parentheses?
  (a -> Bool) ->
  -- | How to print one.
  (a -> Doc) ->
  -- | The constraints.
  [a] ->
  Doc
contextOf ctx here (o, c) bare render = \case
  [] -> openingAt o "(" <> closingAt c ")"
  [x]
    | bare x,
      here == spanOf x || maybe True (writtenOnOneLine ctx) here ->
        render x
  xs ->
    parens (o, c) . insideBrackets here $
      commaSep (ctxCommaStyle ctx) (fmap (align . render) xs)

-- | Where the outermost parentheses around a context were written.
contextParens ::
  -- | The context.
  GenLocated (EpAnn AnnContext) a ->
  (Maybe Span, Maybe Span)
contextParens (L l _) = outerBracketSpans (ac_open (anns l)) (ac_close (anns l))

-- | The flags a type variable binder may carry.
--
-- Three kinds of binder exist with three different flag types, and each
-- decides both whether the binder is inferred—which is what braces around it
-- mean—and whether anything is printed in front of it.
class TyVarBndrFlag flag where
  flagIsInferred :: flag -> Bool
  flagPrefix :: flag -> Doc
  flagPrefix _ = mempty

instance TyVarBndrFlag () where
  flagIsInferred () = False

instance TyVarBndrFlag Specificity where
  flagIsInferred = \case
    InferredSpec -> True
    SpecifiedSpec -> False

instance TyVarBndrFlag (HsBndrVis GhcPs) where
  flagIsInferred _ = False
  flagPrefix = \case
    HsBndrRequired NoExtField -> mempty
    HsBndrInvisible tok -> keywordAt (spanOf tok) "@"

-- | One type variable binder.
tyVarBndr :: TyVarBndrFlag flag => Ctx -> HsTyVarBndr flag GhcPs -> Doc
tyVarBndr ctx HsTvb{..} = flagPrefix tvb_flag <> enclosed kinded
  where
    (binder, binderSpan) = case tvb_var of
      HsBndrVar _ x -> (name ctx x, spanOf x)
      HsBndrWildCard _ -> (txt "_", Nothing)
    kinded = case tvb_kind of
      HsBndrNoKind _ -> binder
      HsBndrKind _ k ->
        binder >+> typeAscription ctx binderSpan (asSigType k)
    hasKind = case tvb_kind of
      HsBndrNoKind _ -> False
      HsBndrKind _ _ -> True
    enclosed
      | flagIsInferred tvb_flag = bracketWith 0 brackets "{" "}"
      | hasKind = parens brackets
      | otherwise = id
    brackets = outerBracketSpans (atv_opens tvb_ext) (atv_closes tvb_ext)

-- | Whether a @forall@ binds visibly.
data Visibility
  = -- | @forall a.@
    Invisible
  | -- | @forall a ->@
    Visible
  deriving (Eq, Show)

-- | The variables of a @forall@, with the punctuation that closes it.
forallBndrs ::
  HasLoc l =>
  -- | The context.
  Ctx ->
  -- | Does it bind visibly?
  Visibility ->
  -- | How to print one.
  (a -> Doc) ->
  -- | The variables it binds.
  [GenLocated l a] ->
  Doc
forallBndrs ctx visibility render bndrs =
  forallOver ctx render bndrs (forallClose ctx visibility bndrs)

-- | @forall@ and its variables, with what follows the last of them.
forallOver ::
  HasLoc l =>
  -- | The context.
  Ctx ->
  -- | How to print one.
  (a -> Doc) ->
  -- | The variables it binds.
  [GenLocated l a] ->
  -- | What follows them.
  Doc ->
  Doc
forallOver ctx _ [] close = txt (reserved ctx "forall") <> close
forallOver ctx render bndrs close =
  layoutAcross ctx bndrs $
    txt (reserved ctx "forall")
      >+> break
        <> align (sepBy break (fmap (align . at_ ctx render) bndrs))
        <> close

-- | The punctuation that closes a @forall@ on the line of its variables.
forallClose ::
  -- | The context.
  Ctx ->
  -- | Does it bind visibly?
  Visibility ->
  -- | The variables it binds.
  [a] ->
  Doc
forallClose ctx visibility bndrs = case visibility of
  Invisible ->
    includeWhen (null bndrs && extensionOn ctx UnicodeSyntax) space
      <> txt "."
  Visible -> trailing (txt (reserved ctx "->"))

-- | A @forall@ in a type, with the break between it and what it
-- quantifies.
quantifier ::
  TyVarBndrFlag flag =>
  -- | The context.
  Ctx ->
  -- | Where the line may break.
  Doc ->
  -- | Does it bind visibly?
  Visibility ->
  -- | What it quantifies.
  Maybe Span ->
  -- | The variables it binds.
  [LHsTyVarBndr flag GhcPs] ->
  Doc
quantifier ctx separator visibility after bndrs =
  case (ctxArrowStyle ctx, visibility) of
    (TrailingArrows, _) ->
      forallBndrs ctx visibility (tyVarBndr ctx) bndrs <> separator
    (LeadingArrows, Invisible) ->
      unclosed
        <> variant
          (forallClose ctx Invisible bndrs <> space)
          (separator <> lineLed (spansOf bndrs) after <> leadingDot)
    (LeadingArrows, Visible) ->
      unclosed
        <> joinedByArrow
          ctx
          separator
          (spansOf bndrs)
          after
          (reserved ctx "->")
  where
    unclosed = forallOver ctx (tyVarBndr ctx) bndrs mempty

-- | Where the arrow of a function type is written.
arrowSpan :: HsMultAnnOf mult GhcPs -> Maybe Span
arrowSpan = \case
  HsUnannotated a -> arrow a
  HsLinearAnn (EpPct1 _ a) -> arrow a
  HsLinearAnn (EpLolly t) -> spanOf t
  HsExplicitMult (_, a) _ -> arrow a
  where
    arrow = \case
      EpArrow t -> spanOf t
      _ -> Nothing

-- | The @forall@ that opens a type, with the break between it and what it
-- quantifies.
forallTelescope ::
  -- | The context.
  Ctx ->
  -- | Where the line may break.
  Doc ->
  -- | What it quantifies.
  Maybe Span ->
  -- | The @forall@.
  HsForAllTelescope GhcPs ->
  Doc
forallTelescope ctx separator after = \case
  HsForAllInvis _ bndrs -> quantifier ctx separator Invisible after bndrs
  HsForAllVis _ bndrs -> quantifier ctx separator Visible after bndrs

-- | The binders a signature or an equation quantifies over, where it names
-- them, with the break between them and what they scope over.
outerBndrs ::
  TyVarBndrFlag flag =>
  -- | The context.
  Ctx ->
  -- | Where the line may break.
  Doc ->
  -- | What they scope over.
  Maybe Span ->
  -- | The binders.
  HsOuterTyVarBndrs flag GhcPs ->
  Doc
outerBndrs ctx separator after = \case
  HsOuterImplicit _ -> mempty
  HsOuterExplicit _ bndrs -> quantifier ctx separator Invisible after bndrs

-- | A type together with whatever it quantifies over.
hsSigType :: Ctx -> LHsSigType GhcPs -> Doc
hsSigType ctx l = at ctx l (hsSigTypeBody ctx)

-- | A signature type whose location the caller has already entered.
hsSigTypeBody :: Ctx -> HsSigType GhcPs -> Doc
hsSigTypeBody ctx = sigTypeWith ctx (hsType ctx)

-- | A signature type with its body printed by the given function.
sigTypeWith ::
  -- | The context.
  Ctx ->
  -- | How to print the body.
  (LHsType GhcPs -> Doc) ->
  -- | The signature type.
  HsSigType GhcPs ->
  Doc
sigTypeWith ctx body HsSig{..} =
  (if documented then broken else id) $
    outerBndrs ctx (typeBreak documented) (spanOf sig_body) sig_bndrs
      <> body sig_body
  where
    documented = typeIsDocumented (unLoc sig_body)

-- | The @:: t@ that follows a name, to be placed relative to it.
typeAscription ::
  -- | The context.
  Ctx ->
  -- | What the type is given to.
  Maybe Span ->
  -- | The type.
  LHsSigType GhcPs ->
  Doc
typeAscription ctx before sigType =
  joinedByArrow ctx separator before (spanOf sigType) (reserved ctx "::")
    <> at ctx sigType (sigTypeWith ctx (signaturePart ctx (hsType ctx)))
  where
    separator = typeBreak (typeIsDocumented (unLoc (sig_body (unLoc sigType))))

-- | Names sharing an ascription, which where there are several is laid out
-- apart from them and goes in with the names after the first where those
-- are broken.
ascribedNames ::
  -- | The context.
  Ctx ->
  -- | Indent the names after the first?
  Choice "indentTail" ->
  -- | The names.
  NonEmpty (LocatedN RdrName) ->
  -- | Where the type was written.
  Maybe Span ->
  -- | The ascription.
  Doc ->
  Doc
ascribedNames ctx indentTail names@(n :| ns) typeSpan ascription
  | null ns = name ctx n >+> ascription
  | otherwise =
      layoutAcross ctx (n : ns) $
        variant
          (commaSep commas (fmap (name ctx) (n : ns)) >+> laidOut)
          ( commaSepUnderFirst commas tailSteps (fmap (name ctx) (n : ns))
              <> indent (tailSteps + 1) (ptr (name ctx n)) laidOut
          )
  where
    commas = ctxCommaStyle ctx
    laidOut = layoutFrom ctx (spanOf (NE.last names) <> typeSpan) ascription
    tailSteps = if isTrue indentTail then 1 else 0

-- | Give a plain type the shape of a signature type.
asSigType :: LHsType GhcPs -> LHsSigType GhcPs
asSigType ty = L (getLoc ty) (HsSig NoExtField (HsOuterImplicit NoExtField) ty)

-- | The braces of a record, and the fields inside them.
recordFieldsAt :: Ctx -> XRec GhcPs [LHsConDeclRecField GhcPs] -> Doc
recordFieldsAt ctx l@(L ann _) =
  at ctx l (recordFields ctx (spanOf l) (bracketSpans (al_brackets (anns ann))))

-- | The fields of a record, each documented above it or, with leading
-- commas, below it.
recordFields ::
  -- | The context.
  Ctx ->
  -- | The braces and what they hold.
  Maybe Span ->
  -- | Where the braces were written.
  (Maybe Span, Maybe Span) ->
  -- | The fields.
  [LHsConDeclRecField GhcPs] ->
  Doc
recordFields ctx enclosing braces xs =
  brokenForDocs
    . bracketWith 0 braces "{" "}"
    . insideBrackets enclosing
    $ commaSep commas (fmap field xs)
  where
    brokenForDocs = if documented then broken else id
    documented =
      printsWholeLineDocs ctx (fieldsUnder ctx) (mapMaybe (fieldDoc . unLoc) xs)
    commas = ctxCommaStyle ctx
    field = case commas of
      TrailingCommas -> \l ->
        align . maybe id located (spanOf l) $
          flat (foldMap (haddockInline ctx Pipe) (fieldDoc (unLoc l)))
            <> layoutFrom ctx (spanOf l) (recordField ctx (unLoc l))
      LeadingCommas -> \l ->
        align (at_ ctx (recordField ctx) l)
          <> foldMap
            (\d -> newline <> haddock ctx Caret Open d)
            (fieldDoc (unLoc l))

-- | Do the fields of a record have their Haddocks put under them, as with
-- leading commas?
fieldsUnder ::
  -- | The context.
  Ctx ->
  Choice "under"
fieldsUnder ctx = fromBool (ctxCommaStyle ctx == LeadingCommas)

-- | The Haddock of a field of a record.
fieldDoc ::
  -- | The field.
  HsConDeclRecField GhcPs ->
  Maybe (LHsDoc GhcPs)
fieldDoc HsConDeclRecField{cdrf_spec} = cdf_doc cdrf_spec

-- | One field of a record, multiplicity included, without its
-- documentation.
recordField :: Ctx -> HsConDeclRecField GhcPs -> Doc
recordField ctx HsConDeclRecField{..} =
  align
    ( commaSepUnderFirst
        (ctxCommaStyle ctx)
        0
        (fmap (at_ ctx (name ctx . foLabel)) cdrf_names)
    )
    >+> space
      <> multiplicity (hsType ctx) (cdf_multiplicity cdrf_spec)
      <> joinedByArrow
        ctx
        break
        (spansOf cdrf_names)
        (spanOf (cdf_type cdrf_spec))
        (reserved ctx "::")
      <> conDeclField ctx cdrf_spec

-- | A constructor field, without its documentation or its multiplicity.
conDeclField ::
  -- | The context.
  Ctx ->
  -- | The field.
  HsConDeclField GhcPs ->
  Doc
conDeclField ctx CDF{..} =
  maybe id located (spanOf pragma <> spanOf bang <> spanOf cdf_type) $
    unpackPragma cdf_unpack
      <> strictness (spanOf bang) cdf_bang
      <> hsType ctx cdf_type
  where
    ((pragma, _, bang), _) = cdf_ext

-- | A constructor field with its documentation in front of it.
documentedConDeclField :: Ctx -> HsConDeclField GhcPs -> Doc
documentedConDeclField ctx cdf =
  foldMap (haddockInline ctx Pipe) (cdf_doc cdf) <> conDeclField ctx cdf

-- | One argument on the left of a family or data instance.
typeArgument ::
  -- | The context.
  Ctx ->
  -- | The argument.
  LHsTypeArg GhcPs ->
  Doc
typeArgument ctx = \case
  HsValArg NoExtField ty -> hsType ctx ty
  HsTypeArg tok ty -> keywordAt (spanOf tok) "@" <> hsType ctx ty
  HsArgPar _ -> error "Tilia: HsArgPar is not expected in parsed source"

-- | Where an argument was.
typeArgSpan :: LHsTypeArg GhcPs -> Maybe Span
typeArgSpan = spanOfSrcSpan . lhsTypeArgSrcSpan
