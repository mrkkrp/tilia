{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a module can see, and the fixity of each operator it uses where
-- that can be settled.
module Tilia.Fixity.Scope
  ( -- * What an import brings
    mayBring,
    maySupply,
    certainlyBrings,
    decides,
    certainlyExports,

    -- * Scope
    FixityScope (..),
    Reach (..),
    reachIn,
    resolveScope,

    -- * Answers
    Provenance (..),
    Resolution (..),
    lookupFixity,
    fixityInScope,

    -- * What could not be answered
    Unknown (..),
    operatorsUsed,
    unknownOperators,
    disagreement,
    capturedUses,
    operatorSpelling,
    spellUnreadIn,
    spellDisagreement,
    describeUnknown,
  )
where

import Data.Bifunctor (first)
import Data.Choice (Choice)
import Data.Foldable (toList)
import Data.List (nub, tails)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Hs hiding (Fixity, OpName)
import GHC.Types.Name.Reader (RdrName (..))
import GHC.Types.SrcLoc (GenLocated (..), unLoc)

import Tilia.Fixity
import Tilia.Fixity.Source
import Tilia.Parser.AstNodes (AstNodes (..))
import Tilia.Span (Span, covers)
import Tilia.Span.Ghc (spanOf)
import Tilia.Terminal.Palette (Color (Operator, Place), Coloration, paint)
import Tilia.Utils (spellList)

----------------------------------------------------------------------------
-- What an import brings

-- | Could this import bring the operator in, as far as its list says?
--
-- A @T(..)@ whose members are not known is taken to bring anything in, and
-- to hide nothing but @T@ itself.
mayBring ::
  -- | The members of each name in the list, where they are known.
  Map OpName (Set (Namespace, OpName)) ->
  -- | The operator being looked for, and the namespace it is in.
  (Namespace, OpName) ->
  -- | The import.
  Import ->
  Bool
mayBring members name i = case importNames i of
  Nothing -> True
  Just (True, hidden) -> not (any (namedBy members False name) hidden)
  Just (False, shown) -> any (namedBy members True name) shown

-- | Does an item of an import list name the operator, taking a @T(..)@ whose
-- members are not known to name it or not as told?
namedBy ::
  -- | The members of each name in the list, where they are known.
  Map OpName (Set (Namespace, OpName)) ->
  -- | What a @T(..)@ whose members are not known is taken to say.
  Bool ->
  -- | The operator being looked for, and the namespace it is in.
  (Namespace, OpName) ->
  -- | The item.
  ImportItem ->
  Bool
namedBy members unknown name@(_, op) = \case
  ImportedName _ n -> n == op
  ImportedSome parent ns -> parent == op || op `elem` ns
  ImportedAll parent ->
    parent == op || maybe unknown (Set.member name) (Map.lookup parent members)

-- | Could this import supply the operator to a use written under this
-- qualifier?
maySupply ::
  -- | The members of each name in the import's list, where they are
  -- known.
  Map OpName (Set (Namespace, OpName)) ->
  -- | The qualifier written at the use site, if any.
  Maybe Text ->
  -- | The operator being looked for, and the namespace it is in.
  (Namespace, OpName) ->
  -- | The import.
  Import ->
  Bool
maySupply members qualifier name i =
  maybe (not (importQualified i)) (== importAlias i) qualifier
    && mayBring members name i

-- | Does this import bring the name in for certain, as far as its list says?
--
-- Where the list could leave the name out, it is taken to: a @T(..)@ whose
-- members are not known hides anything, and of what a list shows, only a
-- name written on its own in its namespace, the type of a @T(..)@ or a
-- @T(a, b)@, a member written under its type, and a member of a @T(..)@
-- whose members are known count.
certainlyBrings ::
  -- | The members of each name in the import's list, where they are
  -- known.
  Map OpName (Set (Namespace, OpName)) ->
  -- | The name, and the namespace it is in.
  (Namespace, OpName) ->
  -- | The import.
  Import ->
  Bool
certainlyBrings members name@(namespace, op) i = case importNames i of
  Nothing -> True
  Just (True, hidden) -> not (any (namedBy members True name) hidden)
  Just (False, shown) -> any listed shown
  where
    listed = \case
      ImportedName written n -> (written, n) == name
      ImportedSome parent ns ->
        name == (InTypes, parent) || namespace == InTerms && op `elem` ns
      ImportedAll parent ->
        name == (InTypes, parent)
          || maybe False (Set.member name) (Map.lookup parent members)

-- | Does this import decide the name's fixity, by certainly bringing it
-- in from a module that settles it?
--
-- If so, no other import can give a use of the name another fixity: it
-- either brings in the same thing or makes the use ambiguous.
decides ::
  -- | What the module imported exports.
  Exports ->
  -- | The name, and the namespace it is in.
  (Namespace, OpName) ->
  -- | The import.
  Import ->
  Bool
decides exports name i =
  certainlyExports exports name i
    && certainlyBrings (exportsMembers exports) name i
    && null (unsettledThrough exports name)

-- | Does the module an import names certainly export the name, as far as
-- reading it and the import's list tell?
--
-- A name the list shows on its own is exported, or the import would not
-- compile.
certainlyExports ::
  -- | What the module exports.
  Exports ->
  -- | The name, and the namespace it is in.
  (Namespace, OpName) ->
  -- | The import.
  Import ->
  Bool
certainlyExports exports name i =
  Set.member name (exportsCertainNames exports)
    || name `elem` shownAlone i

-- | The names an import list shows on their own, in the namespaces it
-- writes them in.
shownAlone :: Import -> [(Namespace, OpName)]
shownAlone i = case importNames i of
  Just (False, shown) -> [(namespace, n) | ImportedName namespace n <- shown]
  _ -> []

----------------------------------------------------------------------------
-- Scope

-- | Every fixity a module can see, and how.
data FixityScope = FixityScope
  { -- | What is in scope for an operator written among types.
    scopeInTypes :: Reach,
    -- | What is in scope for one written among terms.
    scopeInTerms :: Reach,
    -- | The imports whose modules leave the fixities of some names
    -- unsettled, each with what its module exports.
    scopeUnsettled :: [(Import, Exports)]
  }
  deriving (Eq, Show)

-- | What one namespace of a scope holds.
data Reach = Reach
  { -- | Reachable without qualification, with where it came from.
    reachUnqualified :: Map OpName (Fixity, Provenance),
    -- | Reachable as @M.op@, keyed by the alias actually written—or by the
    -- module's own name, under which its own declarations are reachable.
    reachQualified :: Map (Text, OpName) (Fixity, Provenance),
    -- | Operators the imports bring in with different fixities, as they
    -- would have to be written to run into it—without a qualifier, or under
    -- the alias the disagreeing imports share—with the module each import
    -- names and the fixity it brings.
    reachAmbiguous :: Map (Maybe Text, OpName) (NonEmpty (Text, Fixity)),
    -- | The uses a module that was read decides in this namespace, as they
    -- would be written: of a name the module defines itself, or one an import
    -- that was read certainly brings in, which no unread import can give
    -- another fixity.
    reachDecided :: Set (Maybe Text, OpName)
  }
  deriving (Eq, Show)

-- | The half of a scope an operator written in this namespace is settled
-- against.
reachIn :: Namespace -> FixityScope -> Reach
reachIn = \case
  InTypes -> scopeInTypes
  InTerms -> scopeInTerms

-- | Work out what a module can see.
resolveScope ::
  -- | Whether @ImplicitPrelude@ is on.
  Choice "implicitPrelude" ->
  -- | What each module this one imports exports, by what 'importedFrom'
  -- says of its import.
  ((Maybe Text, Text) -> Exports) ->
  -- | The module's configurations, parsed.
  NonEmpty (HsModule GhcPs) ->
  FixityScope
resolveScope implicitPrelude known configurations =
  FixityScope
    { scopeInTypes = reachAmong InTypes,
      scopeInTerms = reachAmong InTerms,
      scopeUnsettled =
        [ (i, exports)
        | (i, exports) <- answered,
          not (settlesEverything exports)
        ]
    }
  where
    answered =
      [ (i, known (importedFrom i))
      | i <- moduleImports implicitPrelude configurations
      ]
    declaredEach =
      Map.fromListWith
        (flip (<>))
        [ (name, pure fixity)
        | c <- toList configurations,
          (name, fixity) <- fixityDeclarations c
        ]
    declared = Map.map NE.last declaredEach

    reachAmong namespace =
      Reach
        { reachUnqualified = Map.union own (Map.map settled unqualified),
          reachQualified = qualified,
          reachAmbiguous =
            Map.unions
              [ Map.fromList
                  [ ((qualifier, op), offers)
                  | (op, offers) <- Map.toList ownDisagreeing,
                    qualifier <- Nothing : fmap Just ownNames
                  ],
                Map.mapKeys (Nothing,) (Map.mapMaybe disagreeing unqualified),
                Map.mapKeys
                  (first Just)
                  (Map.mapMaybe disagreeing qualifiedFrom)
              ],
          reachDecided =
            Set.fromList $
              [ (qualifier, op)
              | c <- toList configurations,
                op <- Set.toList (inNamespace (declaredNamespaces c)),
                qualifier <- Nothing : fmap Just ownNames
              ]
                <> [ (qualifier, op)
                   | (i, exports) <- answered,
                     name@(n, op) <-
                       Set.toList
                         (exportsCertainNames exports)
                         <> shownAlone i,
                     n == namespace,
                     decides exports name i,
                     qualifier <-
                       [Nothing | not (importQualified i)]
                         <> [Just (importAlias i)]
                   ]
        }
      where
        inNamespace = case namespace of
          InTypes -> fst
          InTerms -> snd
        ownNames = concatMap (toList . moduleName) configurations
        own = Map.map (,DeclaredHere) (fixitiesIn namespace declared)
        ownDisagreeing =
          Map.mapMaybe
            (disagreeing . fmap (fromMaybe "Main" (listToMaybe ownNames),))
            (fixitiesIn namespace declaredEach)
        unqualified =
          Map.unionsWith
            (<>)
            [offers | (i, offers) <- visible, not (importQualified i)]
        qualified = Map.union ownQualified (Map.map settled qualifiedFrom)
        ownQualified =
          Map.fromList
            [ ((m, op), entry)
            | m <- ownNames,
              (op, entry) <- Map.toList own
            ]
        qualifiedFrom =
          Map.unionsWith
            (<>)
            [Map.mapKeys (importAlias i,) offers | (i, offers) <- visible]
        visible =
          [ ( i,
              Map.map
                (\fixity -> (importModule i, fixity) :| [])
                ( fixitiesIn
                    namespace
                    ( Map.filterWithKey
                        ( \name@(n, _) _ ->
                            n == namespace
                              && mayBring
                                (exportsMembers exports)
                                name
                                i
                        )
                        (exportsFixities exports)
                    )
                )
            )
          | (i, exports) <- answered
          ]

    settled ((m, fixity) :| _) = (fixity, DeclaredIn m)

    disagreeing offers@((_, fixity) :| _)
      | all ((== fixity) . snd) offers = Nothing
      | otherwise = Just (NE.nub offers)

-- | The fixities in one namespace, by the operator alone.
fixitiesIn :: Namespace -> Map (Namespace, OpName) a -> Map OpName a
fixitiesIn namespace declared =
  Map.fromList
    [ (op, fixity)
    | ((n, op), fixity) <- Map.toList declared,
      n == namespace
    ]

----------------------------------------------------------------------------
-- Answers

-- | Where a fixity came from.
--
-- Kept so that an answer can be explained, and so that
-- 'ReportDefault'—which is a real answer, not a guess—cannot be confused
-- with not having one.
data Provenance
  = -- | An @infix@ declaration in the module being formatted.
    DeclaredHere
  | -- | An @infix@ declaration in the named imported module.
    DeclaredIn Text
  | -- | The language itself: for @:@, whatever is in scope, and for @~@
    -- among types where nothing in scope declares it.
    BuiltIn
  | -- | No declaration exists anywhere in scope, and every module in scope
    -- was successfully consulted, so the Report's @infixl 9@ applies.
    ReportDefault
  deriving (Eq, Show)

-- | What is known about an operator at a use site.
data Resolution
  = -- | Established, and here is where from.
    Resolved Fixity Provenance
  | -- | Not established.
    Unresolved (NonEmpty NonEmptyModuleChain)
  deriving (Eq, Show)

-- | The fixity of an operator as this module sees it.
lookupFixity ::
  -- | The scope.
  FixityScope ->
  -- | The namespace the operator is written in.
  Namespace ->
  -- | The qualifier written at the use site, if any.
  Maybe Text ->
  -- | Operator to resolve.
  OpName ->
  -- | The resolution.
  Resolution
lookupFixity scope namespace qualifier op =
  case fixityInScope scope namespace qualifier op of
    Just (_, (fixity, provenance)) -> Resolved fixity provenance
    Nothing -> case nonEmpty
      (unreadThatMightDeclare scope namespace qualifier op) of
      Nothing
        | namespace == InTypes && isNothing qualifier && op == OpName "~" ->
            Resolved (Fixity NoAssoc 4) BuiltIn
        | otherwise -> Resolved defaultFixity ReportDefault
      Just missing -> Unresolved missing

-- | What the scope itself has for a use, and the namespace it came from.
--
-- A use among types is taken for a promoted constructor only where no type
-- of its name may be in scope, as GHC prefers the type.
fixityInScope ::
  -- | The scope.
  FixityScope ->
  -- | The namespace the operator is written in.
  Namespace ->
  -- | The qualifier written at the use site, if any.
  Maybe Text ->
  -- | Operator to resolve.
  OpName ->
  -- | The fixity and where it came from, under the namespace that supplied
  -- it. 'Nothing' where the scope has no answer.
  Maybe (Namespace, (Fixity, Provenance))
fixityInScope scope namespace qualifier op
  | Just fixity <- Map.lookup op builtInSyntax =
      Just (namespace, (fixity, BuiltIn))
  | otherwise =
      listToMaybe . mapMaybe found $
        namespace : [n | n <- promotedFrom namespace, unclaimed]
  where
    found n =
      (n,) <$> case qualifier of
        Nothing -> Map.lookup op (reachUnqualified (reachIn n scope))
        Just q -> Map.lookup (q, op) (reachQualified (reachIn n scope))
    unclaimed =
      Set.notMember (qualifier, op) (reachDecided (reachIn namespace scope))
        && null
          [ ()
          | (i, exports) <- scopeUnsettled scope,
            maySupply
              (exportsMembers exports)
              qualifier
              (namespace, op)
              i,
            _ <- unsettledThrough exports (namespace, op)
          ]

-- | The operators the language gives a fixity, rather than a declaration
-- anywhere: @:@ alone.
builtInSyntax :: Map OpName Fixity
builtInSyntax = Map.singleton (OpName ":") (Fixity RightAssoc 5)

-- | The namespaces a use written in this one may also refer to.
promotedFrom :: Namespace -> [Namespace]
promotedFrom = \case
  InTypes -> [InTerms]
  InTerms -> []

-- | The unread imports that could have declared this operator.
unreadThatMightDeclare ::
  -- | The scope.
  FixityScope ->
  -- | The namespace the operator is written in.
  Namespace ->
  -- | The qualifier written at the use site, if any.
  Maybe Text ->
  -- | Operator being resolved.
  OpName ->
  -- | The imports that could hold the answer, each down to the module that
  -- actually stopped us, and each module once.
  [NonEmptyModuleChain]
unreadThatMightDeclare scope namespace qualifier op
  | null blamed = []
  | Set.member (qualifier, op) (reachDecided (reachIn namespace scope)) = []
  | otherwise = nub blamed
  where
    blamed =
      [ moduleChainFrom (importModule i) chain
      | (i, exports) <- scopeUnsettled scope,
        n <- namespace : promotedFrom namespace,
        maySupply (exportsMembers exports) qualifier (n, op) i,
        chain <- unsettledThrough exports (n, op)
      ]

----------------------------------------------------------------------------
-- What could not be answered

-- | Why an operator's fixity could not be determined.
data Unknown
  = -- | These imports could not be read, each given down to the module that
    -- actually stopped us, and the declaration the answer depends on may be
    -- in any of them.
    NotRead (NonEmpty NonEmptyModuleChain)
  | -- | The imports in scope bring it in with different fixities, given as
    -- the module each import names and the fixity it brings, so which one
    -- applies cannot be read off the imports alone.
    Ambiguous (NonEmpty (Text, Fixity))
  deriving (Eq, Show)

-- | Every operator of a chain in an expression or a type, whose fixity the
-- scope has to settle, which is all of them but the uses 'capturedUses'
-- settles.
--
-- Only these positions. Such a chain is regrouped by precedence, so getting
-- the precedence wrong changes what the code means. A chain of commands is
-- regrouped too but left out here, so an operator in one whose fixity is
-- not known is guessed rather than declined. Everywhere else—a section, the
-- left-hand side of a definition, an @infix@ declaration—the operator
-- stands on its own and nothing is regrouped around it.
operatorsUsed :: AstNodes -> [(Namespace, (Maybe Text, OpName))]
operatorsUsed found =
  fmap (named InTerms) inExpressions
    <> [named (typeOperatorNamespace n) n | n <- inTypes]
  where
    captured = capturedUses found
    inExpressions =
      [ n
      | OpApp _ _ op _ <- astExpressions found,
        HsVar _ (L _ n) <- [unLoc op],
        maybe True (`Map.notMember` captured) (spanOf op)
      ]
    inTypes =
      [n | HsOpTy _ _ _ (L _ n) _ <- astTypes found]
    named namespace n =
      (namespace, (qualifierOf n, opName n))

-- | The uses of an operator in an expression that a local binding captures,
-- by where the operator is written, with the fixity the binding's group
-- declares for it, or @infixl 9@.
--
-- A use is captured where it falls within what a binder is in scope over,
-- which is read off spans: the right-hand sides and the @where@ of a match,
-- a @let@, the statements after a bind. Bindings that are in scope more
-- widely than that, as in @mdo@, are passed over, and so is a use that
-- bindings with different fixities could each capture.
capturedUses :: AstNodes -> Map Span Fixity
capturedUses found =
  Map.fromList
    [ (s, fixity)
    | (s, name) <- uses,
      [fixity] <-
        [ nub
            [ f
            | (f, region) <- Map.findWithDefault [] name binders,
              covers region s
            ]
        ]
    ]
  where
    uses =
      [ (s, opName n)
      | OpApp _ _ op _ <- astExpressions found,
        HsVar _ (L _ n@(Unqual _)) <- [unLoc op],
        Just s <- [spanOf op]
      ]
    binders =
      Map.fromListWith
        (<>)
        [ (name, [(f, region)])
        | (name, f, regions) <-
            concatMap fromMatch (astMatches found)
              <> concatMap fromExpression (astExpressions found),
          Set.member name used,
          Just region <- regions
        ]
    used = Set.fromList (fmap snd uses)

    fromMatch (Match _ _ (L _ pats) (GRHSs _ rhss binds)) =
      [ (name, f, fmap spanOf (toList rhss) <> bindingSpans binds)
      | (name, f) <- patternBinders pats <> localBinders binds
      ]
        <> concatMap guarded rhss
    fromExpression = \case
      HsLet _ binds body ->
        [ (name, f, bindingSpans binds <> [spanOf body])
        | (name, f) <- localBinders binds
        ]
      HsDo _ _ (L _ stmts) -> inSequence stmts []
      HsMultiIf _ rhss -> concatMap guarded rhss
      _ -> []
    guarded (L _ (GRHS _ guards body)) = inSequence guards [spanOf body]

    inSequence stmts after =
      concat
        [ case unLoc stmt of
            BindStmt _ pat _ ->
              [ (name, f, fmap spanOf later <> after)
              | (name, f) <- patternBinders [pat]
              ]
            LetStmt _ binds ->
              [ (name, f, fmap spanOf (stmt : later) <> after)
              | (name, f) <- localBinders binds
              ]
            _ -> []
        | stmt : later <- tails stmts
        ]

    patternBinders pats =
      [ (opName n, defaultFixity)
      | n <- collectPatsBinders CollNoDictBinders pats
      ]
    localBinders binds =
      [ (opName n, Map.findWithDefault defaultFixity (opName n) declared)
      | let declared = localFixities binds,
        n <- collectLocalBinders CollNoDictBinders binds
      ]
    localFixities = \case
      HsValBinds _ (ValBinds _ _ sigs) ->
        Map.fromList
          [ (opName (unLoc n), fromGhcFixity fixity)
          | L _ (FixSig _ (FixitySig _ names fixity)) <- sigs,
            n <- names
          ]
      _ -> Map.empty
    bindingSpans = \case
      HsValBinds _ (ValBinds _ bs _) -> fmap spanOf bs
      _ -> []

-- | The operators this module uses that the scope cannot settle, as the
-- module writes them.
--
-- Empty is the only acceptable answer: an operator whose fixity is not
-- known cannot be laid out, only guessed at.
unknownOperators ::
  FixityScope -> NonEmpty AstNodes -> [((Maybe Text, OpName), Unknown)]
unknownOperators scope found =
  Map.toList (Map.fromList (mapMaybe unsettled (concatMap operatorsUsed found)))
  where
    unsettled (namespace, use@(qualifier, op)) =
      (use,) <$> case lookupFixity scope namespace qualifier op of
        Resolved _ _ -> Ambiguous <$> disagreement scope namespace qualifier op
        Unresolved missing -> Just (NotRead missing)

-- | What the imports in scope bring a use in with, where they disagree, in
-- the namespace that answers for it.
disagreement ::
  -- | The scope.
  FixityScope ->
  -- | The namespace the operator is written in.
  Namespace ->
  -- | The qualifier written at the use site, if any.
  Maybe Text ->
  -- | Operator being resolved.
  OpName ->
  -- | The module each import names and the fixity it brings.
  Maybe (NonEmpty (Text, Fixity))
disagreement scope namespace qualifier op = do
  (answering, _) <- fixityInScope scope namespace qualifier op
  Map.lookup (qualifier, op) (reachAmbiguous (reachIn answering scope))

-- | An operator as a use site writes it, qualifier and all.
operatorSpelling :: Maybe Text -> OpName -> Text
operatorSpelling qualifier (OpName op) = maybe "" (<> ".") qualifier <> op

-- | Spell out where an unsettled operator may have come from, and the fact
-- that this run could not read any of it.
spellUnreadIn ::
  -- | Whether there is anybody there to see color.
  Coloration ->
  -- | The chains, as 'Unresolved' gives them.
  NonEmpty NonEmptyModuleChain ->
  Text
spellUnreadIn coloration missing =
  T.intercalate " or " (fmap (spellModuleChain coloration) (toList missing))
    <> ", "
    <> ofThose
  where
    ofThose = case toList missing of
      [_] -> "which this run could not read"
      [_, _] -> "neither of which this run could read"
      _ -> "none of which this run could read"

-- | Spell out the fixities an ambiguous operator is brought in with, and the
-- modules that bring each.
spellDisagreement ::
  -- | Whether there is anybody there to see color.
  Coloration ->
  -- | What each import brings, as 'Ambiguous' gives it.
  NonEmpty (Text, Fixity) ->
  Text
spellDisagreement coloration offers =
  case fmap bringing (collected [(fixity, m) | (m, fixity) <- toList offers]) of
    [one, other] -> one <> " but " <> other
    each -> spellList each
  where
    bringing (fixity, ms) =
      spellFixity fixity
        <> " in "
        <> spellList (fmap (paint coloration Place) ms)

-- | Say why the fixities of these operators could not be determined.
describeUnknown ::
  -- | Whether there is anybody there to see color.
  Coloration ->
  -- | The operators, as 'unknownOperators' gives them.
  [((Maybe Text, OpName), Unknown)] ->
  Text
describeUnknown coloration =
  T.intercalate ", and " . fmap saying . collected . fmap named
  where
    named ((qualifier, op), why) =
      (why, paint coloration Operator (operatorSpelling qualifier op))
    saying (why, ops) =
      (if single then "the fixity of " else "the fixities of ")
        <> spellList ops
        <> " "
        <> because
      where
        single = length ops == 1
        because = case why of
          NotRead missing ->
            "may be declared in " <> spellUnreadIn coloration missing
          Ambiguous offers ->
            (if single then "is " else "are ")
              <> spellDisagreement coloration offers

-- | Collect the values filed under equal keys, keys in the order they first
-- appear.
collected :: Eq k => [(k, v)] -> [(k, [v])]
collected = foldl put []
  where
    put seen (k, v) = case break ((== k) . fst) seen of
      (before, (_, vs) : after) -> before <> [(k, vs <> [v])] <> after
      _ -> seen <> [(k, [v])]
