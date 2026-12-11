{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Operators, fixities, and module exports.
module Tilia.Fixity
  ( -- * Operators and fixities
    OpName (..),
    Direction (..),
    Fixity (..),
    defaultFixity,
    spellFixity,
    readPrecedence,
    fromGhcFixity,
    opName,
    qualifierOf,
    Namespace (..),
    typeOperatorNamespace,
    Fixities,

    -- * Module exports
    Exports (..),
    ModuleChain (..),
    NonEmptyModuleChain (..),
    moduleChainFrom,
    spellModuleChain,
    unreadable,
    settlesEverything,
    unsettledThrough,
  )
where

import Control.DeepSeq (NFData)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read qualified as T
import GHC.Generics (Generic)
import GHC.Hs hiding (Fixity, OpName)
import GHC.Types.Fixity qualified as GHC
import GHC.Types.Name.Occurrence (isDataOcc, occNameString)
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)

import Tilia.Terminal.Palette (Color (Place), Coloration, paint)
import Tilia.Utils (tshow)

----------------------------------------------------------------------------
-- Operators and fixities

-- | An operator, spelled as it appears in an @infix@ declaration: @<+>@, or
-- @div@ for a function used infix in backticks.
newtype OpName = OpName Text
  deriving (Eq, Ord, Show, Generic)

instance NFData OpName

-- | Which way an operator associates.
data Direction = LeftAssoc | RightAssoc | NoAssoc
  deriving (Eq, Show, Generic)

instance NFData Direction

-- | A fixity: how tightly an operator binds, and which way it associates.
data Fixity = Fixity
  { fixityDirection :: Direction,
    fixityPrecedence :: Int
  }
  deriving (Eq, Show, Generic)

instance NFData Fixity

-- | The fixity of an operator without an explicit fixity declaration:
-- @infixl 9@.
defaultFixity :: Fixity
defaultFixity = Fixity LeftAssoc 9

-- | Read a precedence, which can be -1: GHC gives @->@ one, below anything
-- the report allows anyone to write.
readPrecedence :: Text -> Maybe Int
readPrecedence t = case T.signed T.decimal t of
  Right (p, rest) | T.null rest -> Just p
  _ -> Nothing

-- | A fixity, written the way it would be declared.
spellFixity :: Fixity -> Text
spellFixity (Fixity direction precedence) =
  which direction <> " " <> tshow precedence
  where
    which = \case
      LeftAssoc -> "infixl"
      RightAssoc -> "infixr"
      NoAssoc -> "infix"

-- | Take a fixity as GHC presents it.
fromGhcFixity :: GHC.Fixity -> Fixity
fromGhcFixity (GHC.Fixity prec dir) = Fixity (fromGhcDirection dir) prec

-- | Take an associativity as GHC presents it.
fromGhcDirection :: GHC.FixityDirection -> Direction
fromGhcDirection = \case
  GHC.InfixL -> LeftAssoc
  GHC.InfixR -> RightAssoc
  GHC.InfixN -> NoAssoc

-- | Render a parsed name as an operator name.
opName :: RdrName -> OpName
opName = OpName . T.pack . occNameString . rdrNameOcc

-- | The qualifier a name was written under.
qualifierOf :: RdrName -> Maybe Text
qualifierOf = \case
  Qual m _ -> Just (T.pack (moduleNameString m))
  _ -> Nothing

-- | Which of Haskell's two namespaces an operator is written in.
data Namespace = InTypes | InTerms
  deriving (Eq, Ord, Show, Generic)

instance NFData Namespace

-- | The namespace an operator written in a type is in: among terms for a
-- promoted constructor written with its tick, among types otherwise.
typeOperatorNamespace :: RdrName -> Namespace
typeOperatorNamespace n
  | isDataOcc (rdrNameOcc n) = InTerms
  | otherwise = InTypes

-- | Fixities, by the namespace and name of each operator.
type Fixities = Map (Namespace, OpName) Fixity

----------------------------------------------------------------------------
-- Module exports

-- | The names a module exports and their fixities.
data Exports = Exports
  { -- | The fixities declared for the names this module exports.
    exportsFixities :: Fixities,
    -- | The members of each of this module's names, so that a @T(..)@ in an
    -- import list can be told what it brings in. Every type
    -- 'exportsCertainMembers' gives members of is among them.
    exportsMembers :: Map OpName (Set (Namespace, OpName)),
    -- | Every name this module exports whatever the modules that could not
    -- be read hold, in every configuration of it that counts.
    exportsCertainNames :: Set (Namespace, OpName),
    -- | The members it certainly exports with each type or class.
    exportsCertainMembers :: Map OpName (Set (Namespace, OpName)),
    -- | The names this module exports whose fixities are not known.
    exportsUnknownFixities :: Map ModuleChain (Set (Namespace, OpName)),
    -- | Modules that could not be read whose names this module may export.
    exportsUnknownNames :: Set ModuleChain
  }
  deriving (Eq, Show, Generic)

instance NFData Exports

instance Semigroup Exports where
  a <> b =
    Exports
      { exportsFixities =
          Map.union (exportsFixities a) (exportsFixities b),
        exportsMembers =
          Map.unionWith Set.union (exportsMembers a) (exportsMembers b),
        exportsCertainNames =
          Set.union (exportsCertainNames a) (exportsCertainNames b),
        exportsCertainMembers =
          Map.unionWith
            Set.union
            (exportsCertainMembers a)
            (exportsCertainMembers b),
        exportsUnknownFixities =
          Map.unionWith
            Set.union
            (exportsUnknownFixities a)
            (exportsUnknownFixities b),
        exportsUnknownNames =
          Set.union (exportsUnknownNames a) (exportsUnknownNames b)
      }

instance Monoid Exports where
  mempty = Exports Map.empty Map.empty Set.empty Map.empty Map.empty Set.empty

-- | The way down from a module to the one where reading gave up.
data ModuleChain
  = -- | Reading gave up at the module itself.
    ThisModule
  | -- | Reading gave up below it, down this chain from a module it imports.
    OtherModule NonEmptyModuleChain
  deriving (Eq, Ord, Show, Generic)

instance NFData ModuleChain

-- | Modules from one down to the one where reading gave up, which is the
-- last.
newtype NonEmptyModuleChain = NonEmptyModuleChain (NonEmpty Text)
  deriving (Eq, Ord, Show, NFData)

-- | The chain from a module down to where reading gave up.
moduleChainFrom ::
  -- | The module.
  Text ->
  -- | The way down below it.
  ModuleChain ->
  NonEmptyModuleChain
moduleChainFrom m = \case
  ThisModule -> NonEmptyModuleChain (m :| [])
  OtherModule (NonEmptyModuleChain ms) -> NonEmptyModuleChain (m NE.<| ms)

-- | A chain as it is shown, with the modules painted and arrows between
-- them.
spellModuleChain :: Coloration -> NonEmptyModuleChain -> Text
spellModuleChain coloration (NonEmptyModuleChain modules) =
  T.intercalate " → " (fmap (paint coloration Place) (toList modules))

-- | What a module that could not be read exports: any name, of unknown
-- fixity.
unreadable :: Exports
unreadable = mempty{exportsUnknownNames = Set.singleton ThisModule}

-- | Is the fixity of every name a module exports settled?
settlesEverything :: Exports -> Bool
settlesEverything exports =
  Map.null (exportsUnknownFixities exports)
    && Set.null (exportsUnknownNames exports)

-- | The ways down to a module that could not be read that leave the fixity
-- of a name unsettled, through 'exportsUnknownFixities' or
-- 'exportsUnknownNames'.
unsettledThrough :: Exports -> (Namespace, OpName) -> [ModuleChain]
unsettledThrough exports name =
  [ chain
  | (chain, names) <- Map.toList (exportsUnknownFixities exports),
    Set.member name names
  ]
    <> [ chain
       | Set.notMember name (exportsCertainNames exports),
         chain <- Set.toList (exportsUnknownNames exports)
       ]
