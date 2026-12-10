{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | An account of how a module's fixities were determined.
module Tilia.Fixity.Debug
  ( FixityNotes,
    fixityNotes,
    renderFixityNotes,
  )
where

import Data.Choice (Choice)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Fixity
  ( Certain (..),
    Established (..),
    Fixity (..),
    FixityScope (..),
    Import (..),
    ModuleChain (..),
    Namespace (..),
    OpName (..),
    Provenance (..),
    Resolution (..),
    disagreement,
    fixityInScope,
    importedFrom,
    lookupFixity,
    moduleImports,
    operatorSpelling,
    operatorsUsed,
    reachIn,
    reachUnqualified,
    spellDisagreement,
    spellFixity,
    spellModuleChain,
    spellUnreadIn,
  )
import Tilia.Parser (ParsedModule (..))
import Tilia.Terminal (hangingIndent, indent)
import Tilia.Terminal.Palette (Color (Operator, Place), Coloration, paint)
import Tilia.Utils (spellList, tshow)

-- | Everything that decided one module's fixities.
data FixityNotes = FixityNotes
  { -- | What each import brought, in the order the module writes them.
    notedImports :: [ImportNote],
    -- | Resolutions per operator, with the namespaces each holds in.
    notedOperators :: [(Namespaces, OperatorNote)],
    -- | What operators the module declares, with the namespaces each
    -- declaration is in.
    notedDeclarations :: [(Namespaces, (Text, Fixity))]
  }
  deriving (Eq, Show)

-- | One import in the module.
data ImportNote = ImportNote
  { -- | The module imported.
    noteModule :: Text,
    -- | The name it goes under here, when that differs from its own.
    noteAlias :: Maybe Text,
    -- | Whether it was imported qualified.
    noteQualified :: Bool,
    -- | How many fixities it brings in, or 'Nothing' when it could not be
    -- read at all.
    noteFixityCount :: Maybe Int,
    -- | Where reading it went before giving up, for each way that left some
    -- names unsettled, ending at the module that actually stopped it. Empty
    -- for an import that settles every name; a way is empty for one unread
    -- on its own account.
    noteUnsettled :: [[Text]]
  }
  deriving (Eq, Show)

-- | One operator the module uses.
data OperatorNote = OperatorNote
  { -- | The operator as the module writes it, qualifier and all.
    noteSpelling :: Text,
    -- | What the scope answered for it.
    noteResolution :: Resolution,
    -- | What each import in scope brings, where they disagree about it.
    noteDisagreement :: Maybe (NonEmpty (Text, Fixity))
  }
  deriving (Eq, Show)

-- | The namespaces an entry holds in.
data Namespaces = One Namespace | Both
  deriving (Eq, Show)

-- | Record everything that decided one module's fixities.
fixityNotes ::
  -- | Whether @ImplicitPrelude@ is on, so that the Prelude is listed among
  -- the imports exactly when the module actually has it.
  Choice "implicitPrelude" ->
  -- | What reading each module in scope established, as the resolver
  -- answers it for what 'importedFrom' says of an import.
  ((Maybe Text, Text) -> IO Established) ->
  -- | The scope the module was formatted under.
  FixityScope ->
  -- | The module's configurations.
  NonEmpty ParsedModule ->
  IO FixityNotes
fixityNotes implicitPrelude resolve scope configurations = do
  importNotes <-
    traverse
      alongside
      (moduleImports implicitPrelude (fmap pmModule configurations))
  pure
    FixityNotes
      { notedImports = importNotes,
        notedOperators = used,
        notedDeclarations = here
      }
  where
    alongside i = do
      answer <- resolve (importedFrom i)
      let fixities = establishedFixities answer
          readNothing =
            Map.null fixities
              && Set.null (certainNames (establishedCertain answer))
              && not (Set.null (establishedUntold answer))
      pure
        ImportNote
          { noteModule = importModule i,
            noteAlias =
              if importAlias i == importModule i
                then Nothing
                else Just (importAlias i),
            noteQualified = importQualified i,
            noteFixityCount =
              if readNothing
                then Nothing
                else Just (Set.size (Set.map snd (Map.keysSet fixities))),
            noteUnsettled =
              Set.toList
                ( Map.keysSet (establishedUnsettled answer)
                    <> establishedUntold answer
                )
          }

    used =
      joined . Map.elems $
        Map.fromList
          [ ((noteSpelling note, answering), (One answering, note))
          | (answering, note) <-
              fmap
                aboutOperator
                (concatMap (operatorsUsed . pmAstNodes) configurations)
          ]

    here =
      joined . Map.elems $
        Map.fromList
          [ ((op, namespace), (One namespace, (op, fixity)))
          | namespace <- [InTypes, InTerms],
            (OpName op, (fixity, DeclaredHere)) <-
              Map.toList (reachUnqualified (reachIn namespace scope))
          ]

    aboutOperator (namespace, (qualifier, op)) =
      ( maybe namespace fst (fixityInScope scope namespace qualifier op),
        OperatorNote
          { noteSpelling = operatorSpelling qualifier op,
            noteResolution = lookupFixity scope namespace qualifier op,
            noteDisagreement = disagreement scope namespace qualifier op
          }
      )

-- | Join adjacent entries that differ only in their namespaces.
joined :: Eq a => [(Namespaces, a)] -> [(Namespaces, a)]
joined = \case
  (_, a) : (_, b) : rest | a == b -> (Both, a) : joined rest
  entry : rest -> entry : joined rest
  [] -> []

-- | Set out all the 'FixityNotes' per file.
renderFixityNotes :: Coloration -> Map FilePath FixityNotes -> [Text]
renderFixityNotes coloration notes =
  concat
    [ (indent 1 <> "fixities for " <> paint coloration Place (T.pack path))
        : aboutFile coloration told
    | (path, told) <- Map.toList notes
    ]

-- | One file's account, in reading order.
aboutFile :: Coloration -> FixityNotes -> [Text]
aboutFile coloration notes =
  concat
    [ section "imports" fromImport (notedImports notes),
      section "operators" fromOperator (notedOperators notes),
      section "declared here" fromOwn (notedDeclarations notes)
    ]
  where
    section what render items
      | null items = []
      | otherwise = heading what : concatMap (entry . render) items
    heading what = indent 2 <> "· " <> what

    entry = hangingIndent 4 (indent 3 <> "· ")

    fromImport i =
      named (noteModule i)
        <> qualification i
        <> ": "
        <> case noteFixityCount i of
          Nothing -> "could not be read" <> stops ", stopped at " i
          Just n
            | null (noteUnsettled i) -> fixities n
            | otherwise -> fixities n <> ", incomplete" <> stops " at " i

    stops lead i = case mapMaybe nonEmpty (noteUnsettled i) of
      [] -> ""
      below -> lead <> spellList (fmap stop below)
    stop way =
      named (NE.last way)
        <> foldMap
          ( \path ->
              " (via " <> spellModuleChain coloration (ModuleChain path) <> ")"
          )
          (nonEmpty (NE.init way))

    qualification i = case (noteQualified i, noteAlias i) of
      (True, Just alias) -> " qualified as " <> named alias
      (True, Nothing) -> " qualified"
      (False, Just alias) -> " as " <> named alias
      (False, Nothing) -> ""

    fromOwn (namespaces, (op, fixity)) =
      operator op
        <> " "
        <> spellFixity fixity
        <> " "
        <> spellNamespaces namespaces

    fromOperator (namespaces, o) =
      operator (noteSpelling o)
        <> " "
        <> case noteResolution o of
          Resolved fixity provenance ->
            spellFixity fixity
              <> " "
              <> spellNamespaces namespaces
              <> ", "
              <> from provenance
              <> ambiguously o
          Unresolved missing ->
            "unknown "
              <> spellNamespaces namespaces
              <> ": may be declared in "
              <> spellUnreadIn coloration missing

    spellNamespaces = \case
      One InTypes -> "(type)"
      One InTerms -> "(term)"
      Both -> "(type & term)"

    from = \case
      DeclaredHere -> "declared in this module"
      DeclaredIn m -> "declared in " <> named m
      BuiltIn -> "built into the language"
      ReportDefault -> "the Report's default"

    ambiguously o = case noteDisagreement o of
      Nothing -> ""
      Just offers ->
        ", and the imports disagree about it: "
          <> spellDisagreement coloration offers

    named = paint coloration Place
    operator = paint coloration Operator

    fixities = \case
      1 -> "1 fixity"
      n -> tshow n <> " fixities"
