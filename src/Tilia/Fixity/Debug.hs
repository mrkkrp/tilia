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
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Fixity
  ( Exports (..),
    Fixity (..),
    ModuleChain (..),
    Namespace (..),
    NonEmptyModuleChain (..),
    OpName (..),
    spellFixity,
    spellModuleChain,
  )
import Tilia.Fixity.Scope
  ( FixityScope (..),
    Provenance (..),
    Resolution (..),
    disagreement,
    fixityInScope,
    lookupFixity,
    mayBring,
    operatorSpelling,
    operatorsUsed,
    reachIn,
    reachUnqualified,
    spellDisagreement,
    spellUnreadIn,
  )
import Tilia.Fixity.Source (Import (..), importedFrom, moduleImports)
import Tilia.Parser (ParsedModule (..))
import Tilia.Terminal (hangingIndent, indent)
import Tilia.Terminal.Palette (Color (Operator, Place), Coloration, paint)
import Tilia.Utils (spellList, tshow)

-- | Everything that decided one module's fixities.
data FixityNotes = FixityNotes
  { -- | Imports.
    notedImports :: [ImportNote],
    -- | Resolutions per operator.
    notedOperators :: [OperatorNote],
    -- | Fixity declarations in this module.
    notedDeclarations :: [DeclarationNote]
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
    -- | Where reading it went below it before giving up, for each way that
    -- left some names unsettled. Empty for an import that settles every
    -- name.
    noteUnsettled :: [ModuleChain]
  }
  deriving (Eq, Show)

-- | One operator the module uses.
data OperatorNote = OperatorNote
  { -- | The operator as the module writes it, qualifier and all.
    noteSpelling :: Text,
    -- | The namespaces the answer comes from.
    noteNamespaces :: Namespaces,
    -- | What the scope answered for it.
    noteResolution :: Resolution,
    -- | What each import in scope brings, where they disagree about it.
    noteDisagreement :: Maybe (NonEmpty (Text, Fixity))
  }
  deriving (Eq, Show)

-- | One fixity the module declares.
data DeclarationNote = DeclarationNote
  { -- | The operator.
    noteDeclared :: Text,
    -- | The namespaces the declaration governs.
    noteGoverns :: Namespaces,
    -- | The fixity.
    noteFixity :: Fixity
  }
  deriving (Eq, Show)

-- | The namespaces an entry holds in.
data Namespaces = One Namespace | Both
  deriving (Eq, Ord, Show)

-- | Record everything that decided one module's fixities.
fixityNotes ::
  -- | Whether @ImplicitPrelude@ is on, so that the Prelude is listed among
  -- the imports exactly when the module actually has it.
  Choice "implicitPrelude" ->
  -- | What each module in scope exports, as the resolver answers it for
  -- what 'importedFrom' says of an import.
  ((Maybe Text, Text) -> IO Exports) ->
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
      let fixities = exportsFixities answer
          readNothing =
            Map.null fixities
              && Set.null (exportsCertainNames answer)
              && not (Set.null (exportsUnknownNames answer))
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
                else
                  Just . Set.size . Set.map snd $
                    Set.filter
                      (\name -> mayBring (exportsMembers answer) name i)
                      (Map.keysSet fixities),
            noteUnsettled =
              Set.toList
                ( Map.keysSet (exportsUnknownFixities answer)
                    <> exportsUnknownNames answer
                )
          }

    used =
      joined (\namespaces o -> o{noteNamespaces = namespaces}) . Map.elems $
        Map.fromList
          [ ((noteSpelling note, noteNamespaces note), note)
          | note <-
              fmap
                aboutOperator
                (concatMap (operatorsUsed . pmAstNodes) configurations)
          ]

    here =
      joined (\namespaces d -> d{noteGoverns = namespaces}) . Map.elems $
        Map.fromList
          [ ((op, namespace), DeclarationNote op (One namespace) fixity)
          | namespace <- [InTypes, InTerms],
            (OpName op, (fixity, DeclaredHere)) <-
              Map.toList (reachUnqualified (reachIn namespace scope))
          ]

    aboutOperator (namespace, (qualifier, op)) =
      OperatorNote
        { noteSpelling = operatorSpelling qualifier op,
          noteNamespaces =
            One
              (maybe namespace fst (fixityInScope scope namespace qualifier op)),
          noteResolution = lookupFixity scope namespace qualifier op,
          noteDisagreement = disagreement scope namespace qualifier op
        }

-- | Join adjacent entries that differ only in their namespaces.
joined ::
  Eq a =>
  -- | Give an entry other namespaces.
  (Namespaces -> a -> a) ->
  -- | The entries.
  [a] ->
  [a]
joined withNamespaces = \case
  a : b : rest
    | withNamespaces Both a == withNamespaces Both b ->
        withNamespaces Both a : joined withNamespaces rest
  a : rest -> a : joined withNamespaces rest
  [] -> []

-- | Set out all the 'FixityNotes' per file.
renderFixityNotes :: Coloration -> Map FilePath FixityNotes -> [Text]
renderFixityNotes coloration notes =
  concat
    [ (indent 1 <> "fixities for " <> paint coloration Place (T.pack path))
        : singleFile coloration told
    | (path, told) <- Map.toList notes
    ]

-- | One file's account, in reading order.
singleFile ::
  -- | How to color it.
  Coloration ->
  -- | The file's notes.
  FixityNotes ->
  [Text]
singleFile coloration notes =
  concat
    [ section "imports" (spellImportNote coloration) (notedImports notes),
      section "operators" (spellOperatorNote coloration) (notedOperators notes),
      section
        "declared here"
        (spellDeclarationNote coloration)
        (notedDeclarations notes)
    ]
  where
    section what spell items
      | null items = []
      | otherwise = heading what : concatMap (entry . spell) items
    heading what = indent 2 <> "· " <> what
    entry = hangingIndent 4 (indent 3 <> "· ")

-- | What an import brought, as one entry of the account.
spellImportNote ::
  -- | How to color it.
  Coloration ->
  -- | The import.
  ImportNote ->
  Text
spellImportNote coloration i =
  named (noteModule i)
    <> qualification
    <> ": "
    <> case noteFixityCount i of
      Nothing -> "could not be read" <> stops ", stopped at "
      Just n
        | null (noteUnsettled i) -> fixities n
        | otherwise -> fixities n <> ", incomplete" <> stops " at "
  where
    qualification = case (noteQualified i, noteAlias i) of
      (True, Just alias) -> " qualified as " <> named alias
      (True, Nothing) -> " qualified"
      (False, Just alias) -> " as " <> named alias
      (False, Nothing) -> ""
    stops lead =
      case [way | OtherModule (NonEmptyModuleChain way) <- noteUnsettled i] of
        [] -> ""
        below -> lead <> spellList (fmap stop below)
    stop way =
      named (NE.last way)
        <> foldMap
          ( \path ->
              " (via "
                <> spellModuleChain coloration (NonEmptyModuleChain path)
                <> ")"
          )
          (nonEmpty (NE.init way))
    fixities = \case
      1 -> "1 fixity"
      n -> tshow n <> " fixities"
    named = paint coloration Place

-- | What the scope answered for an operator, as one entry of the account.
spellOperatorNote ::
  -- | How to color it.
  Coloration ->
  -- | The operator.
  OperatorNote ->
  Text
spellOperatorNote coloration o =
  paint coloration Operator (noteSpelling o)
    <> " "
    <> case noteResolution o of
      Resolved fixity provenance ->
        spellFixity fixity
          <> " "
          <> spellNamespaces (noteNamespaces o)
          <> ", "
          <> from provenance
          <> ambiguously
      Unresolved missing ->
        "unknown "
          <> spellNamespaces (noteNamespaces o)
          <> ": may be declared in "
          <> spellUnreadIn coloration missing
  where
    from = \case
      DeclaredHere -> "declared in this module"
      DeclaredIn m -> "declared in " <> paint coloration Place m
      BuiltIn -> "built into the language"
      ReportDefault -> "the Report's default"
    ambiguously = case noteDisagreement o of
      Nothing -> ""
      Just offers ->
        ", and the imports disagree about it: "
          <> spellDisagreement coloration offers

-- | A fixity the module declares, as one entry of the account.
spellDeclarationNote ::
  -- | How to color it.
  Coloration ->
  -- | The declaration.
  DeclarationNote ->
  Text
spellDeclarationNote coloration d =
  paint coloration Operator (noteDeclared d)
    <> " "
    <> spellFixity (noteFixity d)
    <> " "
    <> spellNamespaces (noteGoverns d)

-- | Namespaces as the account shows them.
spellNamespaces :: Namespaces -> Text
spellNamespaces = \case
  One InTypes -> "(type)"
  One InTerms -> "(term)"
  Both -> "(type & term)"
