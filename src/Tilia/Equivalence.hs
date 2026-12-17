{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Whether formatting changed what a module says.
module Tilia.Equivalence
  ( -- * The program
    programDifference,

    -- * Syntax
    syntaxDifference,

    -- * Comments
    commentDifference,
  )
where

import Control.Applicative ((<|>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (isSpace)
import Data.Choice (pattern Do, pattern Is)
import Data.Data
import Data.Foldable (asum)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.IntMap.Strict qualified as IntMap
import Data.List (isPrefixOf, sortOn, unsnoc)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import GHC.Data.FastString (FastString)
import GHC.Hs (HsModule (..))
import GHC.Hs.Decls (DerivClauseTys (..), DocDecl (..), HsDecl (..), LHsDecl)
import GHC.Hs.Doc (LHsDoc, WithHsDocIdentifiers (..))
import GHC.Hs.DocString (HsDocString (..), HsDocStringChunk (..))
import GHC.Hs.Expr (HsExpr (..), LHsExpr)
import GHC.Hs.Extension (GhcPs)
import GHC.Hs.ImpExp
  ( IE (..),
    ImportDeclQualifiedStyle,
    LIE,
    LImportDecl,
    isImportDeclQualified,
  )
import GHC.Hs.Type (HsType (..), LHsContext, LHsSigType)
import GHC.LanguageExtensions.Type (Extension (Cpp))
import GHC.Types.Name (Name)
import GHC.Types.Name.Occurrence (OccName)
import GHC.Types.SrcLoc (unLoc)
import GHC.Unit.Types (Unit)
import Language.Haskell.Syntax.Extension (XRec)
import Language.Haskell.Syntax.Module.Name (ModuleName)
import System.IO.Unsafe (unsafeDupablePerformIO, unsafePerformIO)

import Tilia.Comments
  ( Comment (..),
    CommentStyle (..),
    asOrdinary,
    bracketed,
    carriedOnFrom,
    carriesOn,
    commentPragma,
    commentTrailing,
    lineByLine,
    splitTrigger,
    triggerEscaped,
  )
import Tilia.Cpp
  ( answeredLeaves,
    answeredLinearLeaves,
    correspondingBranches,
    countLeaves,
    describeCppError,
  )
import Tilia.Cpp.Expansion (changedByCpp, endsInBackslash, hashLines)
import Tilia.Imports (normalizeImports, travellingComments)
import Tilia.Parser
  ( ParsedModule (..),
    describeParseError,
    moduleHeaderSpan,
    parseConfiguration,
    parseModule,
    writtenInHeader,
  )
import Tilia.Pragma (Defaults, Pragma (..), languageNames, pragmaFlags)
import Tilia.Pragma.Ghc (InForce (..), inForceAfter)
import Tilia.Session (AstCheck (..))
import Tilia.Source (Source (..))
import Tilia.Source.Lines (blankAt, lineAt, linesOf)
import Tilia.Span (Span (..), covers, startPoint)
import Tilia.Span.Ghc (spanOf, spansOf)
import Tilia.Utils (tshow)

----------------------------------------------------------------------------
-- The program

-- | What formatting changed about the program.
programDifference ::
  -- | What the module's component puts in force before its pragmas.
  Defaults ->
  -- | Whether to compare the two, and in which configurations where the
  -- file uses the preprocessor.
  AstCheck ->
  -- | The extensions in force.
  Set Extension ->
  -- | The file, for the parser's messages.
  FilePath ->
  -- | What was read.
  Text ->
  -- | Its tree, where formatting parsed it already.
  Maybe ParsedModule ->
  -- | What was printed.
  Text ->
  -- | What formatting changed, and the tree of what was printed.
  (Maybe Text, Maybe ParsedModule)
programDifference defaults astCheck extensions path before readTree after
  | NoAstCheck <- astCheck = (Nothing, Nothing)
  | not readByCpp = case parseModule defaults path after of
      Left e ->
        ( Just ("the formatted output does not parse: " <> describeParseError e),
          Nothing
        )
      Right a' -> case readTree
        <|> whatParsed (parseModule defaults path before) of
        Nothing -> (Nothing, Just a')
        Just b' -> (comparing b' a', Just a')
  | otherwise = (hashLinesDifference before after <|> underCpp, Nothing)
  where
    readByCpp = Set.member Cpp extensions && any changedByCpp [before, after]
    comparing b' a' =
      syntaxDifference (pmModule b') (pmModule a')
        <|> commentDifference b' a'
    whatParsed = either (const Nothing) Just
    underCpp = case astCheck of
      NoAstCheck -> Nothing
      EachCppBranch -> case correspondingBranches before after of
        Left _ ->
          Just "the input or output could not be split into configurations"
        Right pairs -> firstJust [compareBranch b a | (b, a) <- pairs]
      EachCppConfiguration limit ->
        case (countLeaves before, countLeaves after) of
          (Left why, _) -> unsplit "input" why
          (_, Left why) -> unsplit "output" why
          (Right went, Right came)
            | went /= came ->
                Just
                  ( "formatting changed how many configurations there are,"
                      <> " from "
                      <> tshow went
                      <> " to "
                      <> tshow came
                  )
            | otherwise -> case (enumerate before, enumerate after) of
                (Left why, _) -> unsplit "input" why
                (_, Left why) -> unsplit "output" why
                (Right b, Right a) -> alongside b a
            where
              enumerate
                | went <= toInteger limit = answeredLeaves
                | otherwise = answeredLinearLeaves
    unsplit side why =
      Just ("the " <> side <> "'s configurations: " <> describeCppError why)
    alongside went came =
      firstJust $
        [ maybe
            (Just "a configuration of the input the output does not have")
            (compareBranch (Just b) . Just)
            (Map.lookup answers output)
        | (answers, b) <- went
        ]
          <> [ Just "a configuration of the output the input does not have"
             | any ((`Map.notMember` input) . fst) came
             ]
      where
        input = Map.fromList went
        output = Map.fromList came
    compareBranch Nothing Nothing = Nothing
    compareBranch Nothing (Just _) =
      Just "a configuration no longer aborts preprocessing"
    compareBranch (Just _) Nothing =
      Just "a configuration now aborts preprocessing"
    compareBranch (Just b) (Just a) =
      ("in one configuration, " <>) <$> difference b a
    difference b a = case (configuration before b, configuration after a) of
      (Left e, _) -> unread e
      (_, Left e) ->
        Just ("the formatted output does not parse: " <> describeParseError e)
      (Right b', Right a') -> comparing b' a'
    configuration whole t =
      parseConfiguration
        defaults
        path
        (linesOf whole)
        (Do #macrosExpanded)
        t
    unread e = case astCheck of
      EachCppConfiguration _ ->
        Just ("the input does not parse: " <> describeParseError e)
      _ -> Nothing
    firstJust = foldr (<|>) Nothing

-- | How formatting changed the lines whose first character is a hash, which
-- cpp acts on or GHC reads past, if it did.
hashLinesDifference ::
  -- | What was read.
  Text ->
  -- | What was printed.
  Text ->
  Maybe Text
hashLinesDifference before after = go (hashLines before) (hashLines after)
  where
    go (b : bs) (a : as)
      | b == a = go bs as
      | otherwise = Just ("the line `" <> b <> "` became `" <> a <> "`")
    go (b : _) [] = Just ("lost the line `" <> b <> "`")
    go [] (a : _) = Just ("gained the line `" <> a <> "`")
    go [] [] = Nothing

----------------------------------------------------------------------------
-- Syntax

-- | Where two syntax trees start to differ.
syntaxDifference ::
  Data a =>
  -- | The tree of what was written.
  a ->
  -- | The tree of what was printed.
  a ->
  Maybe Text
syntaxDifference = differ []

-- | The constructors on the way down to where the walk has got to,
-- innermost first.
type Path = [Constr]

-- | Where two values start to differ, compared as their type says.
differ ::
  Data a =>
  -- | The constructors above the two.
  Path ->
  -- | What was written.
  a ->
  -- | What was printed.
  a ->
  Maybe Text
differ path x y = case classify (typeOf x) of
  Incidental -> Nothing
  ByHand compared
    | Just x' <- cast x,
      Just y' <- cast y ->
        compared path x' y'
  _ -> fieldwise path x y

-- | Where two values start to differ, compared by their constructor and
-- then field by field.
fieldwise ::
  Data a =>
  -- | The constructors above the two.
  Path ->
  -- | What was written.
  a ->
  -- | What was printed.
  a ->
  Maybe Text
fieldwise path x y = case dataTypeRep (dataTypeOf x) of
  AlgRep _
    | toConstr x /= toConstr y -> Just disagreement
    | otherwise ->
        asum
          ( zipWith
              (cellDiffer (toConstr x : path))
              (gmapQ Cell x)
              (gmapQ Cell y)
          )
  NoRep ->
    error $
      "Tilia.Equivalence: "
        <> dataTypeName (dataTypeOf x)
        <> " does not expose its structure and is not one of the types\
           \ this knows how to compare. Decide whether it carries meaning\
           \ and add it to `comparedByHand`, or to `alsoNotation` if it\
           \ records only punctuation, position or spelling."
  _
    | toConstr x == toConstr y -> Nothing
    | otherwise -> Just disagreement
  where
    disagreement =
      describe path (named (toConstr x) <> " became " <> named (toConstr y))

-- | One field of a value, with its type hidden.
data Cell = forall d. Data d => Cell d

-- | Where two fields start to differ.
cellDiffer ::
  -- | The constructors above the two.
  Path ->
  -- | The field as written.
  Cell ->
  -- | The field as printed.
  Cell ->
  Maybe Text
cellDiffer path (Cell a) (Cell b) = case cast b of
  Just b' -> differ path a b'
  Nothing -> Just (describe path "fields of different types")

-- | The tail of the path, and what was found at the end of it.
describe ::
  -- | The constructors above what was found.
  Path ->
  -- | What was found.
  Text ->
  Text
describe path leaf =
  T.intercalate " > " (fmap named (reverse (take 5 path)) <> [leaf])

-- | The name of a constructor.
named :: Constr -> Text
named = T.pack . showConstr

-- | What is known about a type before either value of it is looked at.
data Verdict
  = -- | Records only how or where something was written. See 'incidental'.
    Incidental
  | -- | Compared by this function. See 'comparedByHand'.
    forall t. Typeable t => ByHand (Path -> t -> t -> Maybe Text)
  | -- | Compared by its constructor and then field by field.
    Ordinary

-- | Which of the three a type is, worked out once.
classify :: TypeRep -> Verdict
classify rep = unsafeDupablePerformIO $ do
  known <- readIORef classified
  case Map.lookup rep known of
    Just verdict -> pure verdict
    Nothing -> do
      let verdict = worked
      atomicModifyIORef' classified (\m -> (Map.insert rep verdict m, ()))
      pure verdict
  where
    worked
      | incidental rep = Incidental
      | otherwise = Map.findWithDefault Ordinary rep comparedByHand

-- | The verdict on every type met so far.
classified :: IORef (Map TypeRep Verdict)
classified = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE classified #-}

-- | Does this type record only how or where something was written?
incidental :: TypeRep -> Bool
incidental rep = case splitTyConApp rep of
  (con, args)
    | qualifiedName con == "GHC.Types.SrcLoc.GenLocated" -> False
    | notation con -> True
    | structural con -> not (null args) && all incidental args
    | otherwise -> False

-- | Types that exist to record punctuation, position or spelling.
notation :: TyCon -> Bool
notation con =
  tyConModule con == "GHC.Parser.Annotation"
    || tyConModule con == "GHC.Types.SrcLoc"
    || ( "GHC.Hs." `isPrefixOf` tyConModule con
           && "Ann" `isPrefixOf` tyConName con
       )
    || qualifiedName con `Set.member` alsoNotation

-- | The stragglers, named in full.
alsoNotation :: Set String
alsoNotation =
  Set.fromList
    [ -- Where a layout block's column was, which is the whole of what
      -- reformatting changes.
      "GHC.Hs.Extension.EpLayout",
      "Language.Haskell.Syntax.Extension.EpLayout",
      -- The text GHC keeps beside a literal or a pragma so that it can
      -- reproduce what was typed: the spaces inside @{-#   INLINE f #-}@,
      -- whether an integer was written in hex, how a multi-line string was
      -- indented. The value itself is in the next field along.
      "GHC.Types.SourceText.SourceText",
      -- Whether a linear arrow was written @%1 ->@ or @⊸@. The multiplicity
      -- it stands for is a different field, and is compared.
      "GHC.Hs.Type.EpLinear"
    ]

-- | Containers that are transparent to the question.
structural :: TyCon -> Bool
structural con =
  tyConName con
    `elem` ["Maybe", "List", "NonEmpty", "Tuple2", "Tuple3", "Tuple4", "Tuple5"]

-- | A type constructor's name, qualified by its module.
qualifiedName :: TyCon -> String
qualifiedName con = tyConModule con <> "." <> tyConName con

-- | The types compared by hand, and how.
comparedByHand :: Map TypeRep Verdict
comparedByHand =
  Map.fromList
    [ byHand (via standaloneDoc),
      byHand (listed "the module exports a different list" exportItems),
      byHand (listed "a different number of declarations" declarations),
      byHand
        (listed "the module imports a different set of modules" imports),
      byHand (via derived),
      byHand (via (maybe [] constraints)),
      byHand (via constraints),
      byHand (via quotedConstraints),
      byHand (via plainType),
      byHand qualifiedStyle,
      byHand docString,
      byHand (equal @FastString),
      byHand (equal @OccName),
      byHand (equal @ModuleName),
      byHand (equal @Name),
      byHand (equal @Unit),
      byHand (equal @ByteString)
    ]
  where
    byHand ::
      forall t.
      Typeable t =>
      (Path -> t -> t -> Maybe Text) ->
      (TypeRep, Verdict)
    byHand compared = (typeRep (Proxy @t), ByHand compared)

-- | Two values compared field by field for what they come to.
--
-- The type of what they come to is not asked about, so it may be their
-- own.
via ::
  Data c =>
  -- | What a value comes to.
  (t -> c) ->
  -- | The constructors above the two.
  Path ->
  -- | What was written.
  t ->
  -- | What was printed.
  t ->
  Maybe Text
via f path before after = fieldwise path (f before) (f after)

-- | Two lists compared one element at a time, once each is cut down to
-- what is compared.
listed ::
  Data b =>
  -- | What lists of different lengths say.
  Text ->
  -- | What of a list is compared.
  ([b] -> [b]) ->
  -- | The constructors above the two.
  Path ->
  -- | What was written.
  [b] ->
  -- | What was printed.
  [b] ->
  Maybe Text
listed what kept path before after
  | length before' /= length after' = Just (describe path what)
  | otherwise = asum (zipWith (differ path) before' after')
  where
    before' = kept before
    after' = kept after

-- | Two values of a type that does not expose its structure, compared by
-- 'Eq'.
equal ::
  forall t.
  (Eq t, Typeable t) =>
  -- | The constructors above the two.
  Path ->
  -- | What was written.
  t ->
  -- | What was printed.
  t ->
  Maybe Text
equal path before after
  | before == after = Nothing
  | otherwise =
      Just (describe path (tshow (typeRep (Proxy @t)) <> " changed"))

-- | A documentation comment, taken as absent where it says nothing.
standaloneDoc :: Maybe (LHsDoc GhcPs) -> Maybe (LHsDoc GhcPs)
standaloneDoc d =
  if any (saysNothing . hsDocString . unLoc) d then Nothing else d

-- | An export list, minus the documentation that says nothing.
exportItems :: [LIE GhcPs] -> [LIE GhcPs]
exportItems = filter (not . emptyExport . unLoc)
  where
    emptyExport = \case
      IEDoc _ doc -> saysNothing (hsDocString (unLoc doc))
      _ -> False

-- | A block of declarations, minus the documentation that says nothing.
declarations :: [LHsDecl GhcPs] -> [LHsDecl GhcPs]
declarations = filter (not . emptyDecl . unLoc)
  where
    emptyDecl = \case
      DocD _ d -> case d of
        DocCommentNext doc -> saysNothing (hsDocString (unLoc doc))
        DocCommentPrev doc -> saysNothing (hsDocString (unLoc doc))
        _ -> False
      _ -> False

-- | A module's imports, in the order of the set they are.
imports :: [LImportDecl GhcPs] -> [LImportDecl GhcPs]
imports =
  fmap fst
    . concat
    . normalizeImports (Is #implicitPrelude) Map.empty [] [] []

-- | A @deriving@ clause, however it was punctuated.
derived :: DerivClauseTys GhcPs -> [LHsSigType GhcPs]
derived = \case
  DctSingle _ t -> [t]
  DctMulti _ ts -> ts

-- | The constraints a context holds.
constraints :: LHsContext GhcPs -> [HsType GhcPs]
constraints = fmap (unbracketed . unLoc) . unLoc
  where
    unbracketed = \case
      HsParTy _ t -> unbracketed (unLoc t)
      t -> t

-- | The constraints a context written in an expression holds.
quotedConstraints :: XRec GhcPs [LHsExpr GhcPs] -> [HsExpr GhcPs]
quotedConstraints = fmap (unparenthesised . unLoc) . unLoc
  where
    unparenthesised = \case
      HsPar _ e -> unparenthesised (unLoc e)
      e -> e

-- | A type without the Haddock that says nothing around it, and with @★@
-- as @*@.
plainType :: HsType GhcPs -> HsType GhcPs
plainType = \case
  HsDocTy _ inner doc
    | saysNothing (hsDocString (unLoc doc)) -> plainType (unLoc inner)
  HsStarTy x _ -> HsStarTy x False
  t -> t

-- | Whether two imports are qualified, whichever side of the module name
-- @qualified@ was written on.
qualifiedStyle ::
  -- | The constructors above the two.
  Path ->
  -- | What was written.
  ImportDeclQualifiedStyle ->
  -- | What was printed.
  ImportDeclQualifiedStyle ->
  Maybe Text
qualifiedStyle path before after
  | isImportDeclQualified before == isImportDeclQualified after = Nothing
  | otherwise = Just (describe path "the import stopped being qualified")

-- | Two Haddocks, compared for what they say.
docString ::
  -- | The constructors above the two.
  Path ->
  -- | What was written.
  HsDocString ->
  -- | What was printed.
  HsDocString ->
  Maybe Text
docString path before after
  | docWords before == docWords after = Nothing
  | otherwise = Just (describe path "a documentation comment changed")

-- | Does this documentation comment say anything?
saysNothing :: HsDocString -> Bool
saysNothing = null . docWords

-- | What a doc string says, with the whitespace thrown away: what
-- 'Data.Char.isSpace' takes for it, as Haddock and the printer do.
docWords :: HsDocString -> [ByteString]
docWords =
  concatMap chunkWords . \case
    MultiLineDocString _ cs -> fmap unLoc (NE.toList cs)
    NestedDocString _ c -> [unLoc c]
    GeneratedDocString c -> [c]
  where
    chunkWords (HsDocStringChunk bytes)
      | BS.all (< 0x80) bytes =
          filter (not . BS.null) (BS.splitWith isAsciiSpace bytes)
      | otherwise = fmap T.encodeUtf8 (T.words (T.decodeUtf8 bytes))
    isAsciiSpace w = w == 32 || (9 <= w && w <= 13)

----------------------------------------------------------------------------
-- Comments

-- | Did every comment survive, and if not, which one and how?
--
-- Documentation comments are counted, since the printer may rewrite one,
-- and the comments of the header are compared as a set, but for those in
-- the export list, since the pragmas and the imports are sorted.
commentDifference ::
  -- | The module as written.
  ParsedModule ->
  -- | The module as printed.
  ParsedModule ->
  Maybe Text
commentDifference parsedBefore parsedAfter
  | not (Set.null lost) = Just ("lost the pragma " <> pragmaList lost)
  | not (Set.null gained) = Just ("invented the pragma " <> pragmaList gained)
  | Just why <-
      headerDifference
        (headerPragmas parsedBefore)
        (headerPragmas parsedAfter) =
      Just why
  | docsBefore /= docsAfter =
      Just $
        "the module's "
          <> tshow docsBefore
          <> " documentation comments became "
          <> tshow docsAfter
  | otherwise =
      divergence belowHeaderBefore belowHeaderAfter
        <|> divergence
          (settled headerCommentsBefore)
          (settled headerCommentsAfter)
        <|> divergence
          (exported moduleBefore headerCommentsBefore)
          (exported moduleAfter headerCommentsAfter)
  where
    moduleBefore = pmModule parsedBefore
    moduleAfter = pmModule parsedAfter
    before = commentsAsRead parsedBefore
    after = commentsAsRead parsedAfter
    (headerCommentsBefore, belowHeaderBefore) = byHeader parsedBefore before
    (headerCommentsAfter, belowHeaderAfter) = byHeader parsedAfter after

    byHeader m cs =
      ( filter inside common
          <> filter commented (takeWhile (pragmaWritten m . commentSpan) cs),
        filter (not . inside) common
      )
      where
        common = ordinary cs
        inside = inHeader m cs
    pragmaWritten = writtenInHeader . pmHeaderEnd
    exported m =
      filter (\c -> any (`covers` commentSpan c) (spanOf =<< hsmodExports m))
    settled = sortOn bodyKey

    inHeader m cs = case lastRearrangedLine m cs of
      Nothing -> const False
      Just lastLine -> \c ->
        spanStartLine (commentSpan c) <= lastLine
          && all
            ((startPoint (commentSpan c) <) . startPoint)
            (spanOf =<< listToMaybe (hsmodDecls (pmModule m)))

    lost = pragmasOf before `Set.difference` pragmasOf after
    gained = pragmasOf after `Set.difference` pragmasOf before
    docsBefore = length (documentation before)
    docsAfter = length (documentation after)

    documentation = filter isDocumentation
    isDocumentation c = commentStyle c == DocComment || triggerEscaped c

    ordinary =
      filter (\c -> not (isDocumentation c) && isNothing (commentPragma c))
    commented = maybe False pragmaCommented . commentPragma

    pragmaList =
      T.intercalate ", "
        . fmap (\(n, b) -> "{-# " <> n <> " " <> b <> " #-}")
        . Set.toList

-- | How what GHC reads from the pragmas of a module's header changed, if it
-- did: the flags of the options and Haddock's options, in order, and what
-- GHC's own flag reader puts in force after all of them.
headerDifference ::
  -- | The pragmas of the header as written.
  [Pragma] ->
  -- | The pragmas of the header as printed.
  [Pragma] ->
  Maybe Text
headerDifference before after
  | optionsBefore /= optionsAfter =
      Just
        ( "changed the flags of the options pragmas from "
            <> flagList optionsBefore
            <> " to "
            <> flagList optionsAfter
        )
  | haddockBefore /= haddockAfter =
      Just
        ( "changed the OPTIONS_HADDOCK pragmas from "
            <> flagList haddockBefore
            <> " to "
            <> flagList haddockAfter
        )
  | flagsBefore /= flagsAfter =
      inForceDifference (inForceAfter flagsBefore) (inForceAfter flagsAfter)
  | otherwise = Nothing
  where
    flagsBefore = concatMap flagsOf before
    flagsAfter = concatMap flagsOf after
    flagsOf p = pragmaFlags (pragmaName p) (pragmaBody p)
    optionsBefore = filter (not . T.isPrefixOf "-X") flagsBefore
    optionsAfter = filter (not . T.isPrefixOf "-X") flagsAfter
    haddockBefore =
      [pragmaBody p | p <- before, pragmaName p == "OPTIONS_HADDOCK"]
    haddockAfter =
      [pragmaBody p | p <- after, pragmaName p == "OPTIONS_HADDOCK"]
    flagList flags = "`" <> T.unwords flags <> "`"

-- | How what the flags of a module's header settle changed, if it did.
inForceDifference ::
  -- | What the header as written puts in force.
  InForce ->
  -- | What the header as printed puts in force.
  InForce ->
  Maybe Text
inForceDifference before after
  | inForceEdition before /= inForceEdition after =
      Just
        ( "changed the edition in force from "
            <> edition before
            <> " to "
            <> edition after
        )
  | inForceSafety before /= inForceSafety after =
      Just
        ( "changed the Safe Haskell mode from "
            <> tshow (inForceSafety before)
            <> " to "
            <> tshow (inForceSafety after)
        )
  | null switched = Nothing
  | otherwise =
      Just
        ( "changed how the header switches "
            <> T.intercalate ", " (fmap tshow switched)
        )
  where
    switched =
      [ e
      | e <- Map.keys (inForceSwitches before <> inForceSwitches after),
        Map.lookup e (inForceSwitches before)
          /= Map.lookup e (inForceSwitches after)
      ]
    edition = maybe "the default" tshow . inForceEdition

-- | Where two runs of comments part, read in order, but for a remark at the
-- end of a line that moved past comments on lines of their own written
-- below it.
divergence ::
  -- | The comments as written.
  [Comment] ->
  -- | The comments as printed.
  [Comment] ->
  Maybe Text
divergence written printed = case (written, printed) of
  ([], []) -> Nothing
  (b : _, []) -> Just ("lost " <> quoted b)
  ([], a : _) -> Just ("gained " <> quoted a)
  (b : bs, a : as)
    | bodyKey b == bodyKey a -> divergence bs as
    | Just (bs', as') <- crossed written printed -> divergence bs' as'
    | otherwise -> Just (quoted b <> " became " <> quoted a)
  where
    quoted c = "`" <> T.intercalate "\\n" (NE.toList (commentBody c)) <> "`"

-- | Both runs of comments past the remarks they begin with, where the
-- printed run has them below comments on lines of their own written under
-- them.
crossed ::
  -- | The comments as written.
  [Comment] ->
  -- | The comments as printed.
  [Comment] ->
  Maybe ([Comment], [Comment])
crossed written printed =
  listToMaybe
    [ (drop (j + k) written, drop (j + k) printed)
    | j <- [1 .. length (takeWhile commentTrailing written)],
      let lifted = drop j written,
      let shared = length (takeWhile id (zipWith alike printed lifted)),
      k <- [shared, shared - 1 .. 1],
      all (not . commentTrailing) (take k lifted),
      fmap bodyKey (take j (drop k printed))
        == fmap bodyKey (take j written)
    ]
  where
    alike x y = bodyKey x == bodyKey y

-- | A module's comments as they are compared, read as the printer reads
-- them: a Haddock in the tree whole, wherever it moves, and every other
-- comment as 'asOrdinary' reads it.
--
-- A Haddock written as @--@ lines that hold only spaces is printed as the
-- comments the next pass reads, so it is read as them as well. A comment
-- that cpp joined a line to the next of is read as the comments written on
-- its lines, as the printer reads them.
commentsAsRead :: ParsedModule -> [Comment]
commentsAsRead m = concatMap readIn (sourceComments (pmSource m))
  where
    ls = sourceLines (pmSource m)
    readIn c
      | commentStyle c == DocComment,
        Set.notMember (startPoint (commentSpan c)) (pmLooseHaddocks m),
        not (onlySpaces c) =
          [c]
      | readByCpp,
        any (any endsInBackslash . (`lineAt` ls)) [start .. lastLine - 1] =
          asOrdinary ls =<< lineByLine ls lastLine c
      | otherwise = asOrdinary ls c
      where
        start = spanStartLine (commentSpan c)
        lastLine = joinedThrough (spanEndLine (commentSpan c))
    joinedThrough n
      | any endsInBackslash (lineAt n ls),
        not (blankAt (n + 1) ls) =
          joinedThrough (n + 1)
      | otherwise = n
    readByCpp = Set.member Cpp (pmExtensions m)
    onlySpaces c = case commentBody c of
      first :| rest ->
        not (bracketed c)
          && maybe False (T.all isSpace . snd) (splitTrigger first)
          && all (T.all isSpace . T.drop 2 . T.stripStart) rest

-- | The pragmas of a module's header, which are all the pragmas GHC reads,
-- in the order they are written.
headerPragmas :: ParsedModule -> [Pragma]
headerPragmas m =
  mapMaybe commentPragma (takeWhile written (sourceComments (pmSource m)))
  where
    written = writtenInHeader (pmHeaderEnd m) . commentSpan

-- | A comment's lines, as they are compared.
bodyKey :: Comment -> NonEmpty Text
bodyKey c = case commentBody c of
  (l :| []) -> case T.stripPrefix "--" stripped of
    Just rest -> "--" <> T.stripStart rest :| []
    Nothing -> stripped :| []
    where
      stripped = T.stripStart l
  ls -> ls

-- | The last line the formatter may reorder: the end of the last import, or
-- of the module header where there are no imports, and of the comments
-- under it that travel with it, either carrying on a remark at its end or
-- written right under the last import with an empty line or nothing under
-- them.
--
-- 'Nothing' where the module has neither header nor imports.
lastRearrangedLine ::
  -- | The module, whose comments as lexed tell which travel with its last
  -- import.
  ParsedModule ->
  -- | Its comments as they are compared.
  [Comment] ->
  Maybe Int
lastRearrangedLine parsed cs =
  rearranged . spanEndLine
    <$> (spansOf (hsmodImports m) <> moduleHeaderSpan m)
  where
    m = pmModule parsed
    rearranged lastLine =
      maximum (carriedPast lastLine : fmap (spanEndLine . commentSpan) under)
    under = foldMap NE.toList $ do
      (_, final) <- unsnoc (hsmodImports m)
      s <- spanOf final
      IntMap.lookup (spanStartLine s) travelling
    travelling =
      travellingComments
        (sourceLines (pmSource parsed))
        (sourceComments (pmSource parsed))
        m
    carriedPast lastLine =
      maybe lastLine (spanEndLine . commentSpan . snd) . unsnoc $
        takeWhile (\c -> any (carries c) (carriedOn c)) run
      where
        remarks = [c | c <- cs, spanEndLine (commentSpan c) == lastLine]
        run = following (lastLine + 1) cs
        carriedOn = carriedOnFrom (remarks <> run)
        carries c (line, remark) =
          line <= lastLine && carriesOn remark (commentSpan c) next
    next = spanOf =<< listToMaybe (hsmodDecls m)
    following n = \case
      c : more
        | spanStartLine (commentSpan c) < n -> following n more
        | spanStartLine (commentSpan c) == n ->
            c : following (spanEndLine (commentSpan c) + 1) more
      _ -> []

-- | The pragmas a module carries, however they were written.
--
-- A @{-# LANGUAGE A, B #-}@ counts as two, because that is what the
-- formatter turns it into, and the name is upper-cased and the body trimmed
-- so that two spellings of the same pragma are the same pragma.
pragmasOf :: [Comment] -> Set (Text, Text)
pragmasOf = Set.fromList . concatMap entries . mapMaybe commentPragma
  where
    entries p
      | pragmaName p == "LANGUAGE" =
          [("LANGUAGE", extension) | extension <- languageNames (pragmaBody p)]
      | otherwise = [(pragmaName p, pragmaBody p)]
