{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}

-- | What fixity resolution takes from a module's interface.
module Tilia.Fixity.Interface.Summary
  ( InterfaceSummary (..),
    summarizeInterface,
  )
where

import Control.DeepSeq (NFData)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import GHC.Generics (Generic)

import Tilia.Fixity (Fixities, Namespace, OpName)
import Tilia.Fixity.Interface
  ( Interface (..),
    InterfaceExport (..),
    InterfaceName (..),
  )

-- | What fixity resolution takes from a module's interface, before it
-- follows the names the module reexports.
data InterfaceSummary = InterfaceSummary
  { -- | The fixities the module declares itself for the names it exports,
    -- by the namespace each governs.
    summaryDeclares :: Fixities,
    -- | The names it reexports, each with the source module and the
    -- namespace it is exported in.
    summaryReexports :: [(Text, Namespace, OpName)],
    -- | Every name it certainly brings into scope.
    summaryCertainNames :: Set (Namespace, OpName),
    -- | The members it certainly brings in with each type or class, which
    -- is what @T(..)@ in an import list stands for.
    summaryCertainMembers :: Map OpName (Set (Namespace, OpName))
  }
  deriving (Eq, Show, Generic)

instance NFData InterfaceSummary

-- | Summarize a module's interface, if it is that module's.
summarizeInterface ::
  -- | The module.
  Text ->
  -- | Its interface.
  Interface ->
  Maybe InterfaceSummary
summarizeInterface modName Interface{..}
  | interfaceModule /= modName = Nothing
  | otherwise =
      Just
        InterfaceSummary
          { summaryDeclares =
              foldl'
                (flip Map.delete)
                fixities
                [ (namespace, op)
                | not (Map.null fixities),
                  (_, namespace, op) <- reexports
                ],
            summaryReexports = reexports,
            summaryCertainNames = exportedHere,
            summaryCertainMembers = members
          }
  where
    exported = mapMaybe known (concatMap exportedNames interfaceExports)
    exportedHere =
      Set.fromList [(namespace, op) | (_, namespace, op) <- exported]
    fixities =
      Map.fromList
        [ ((namespace, op), fixity)
        | (namespace, op, fixity) <- interfaceFixities,
          Set.member (namespace, op) exportedHere
        ]
    reexports =
      [ (m, namespace, op)
      | InterfaceName m namespace op <-
          concatMap exportedNames interfaceExports,
        m /= interfaceModule
      ]
    members =
      Map.fromListWith
        Set.union
        [ (op, Set.fromList [(namespace, kid) | (_, namespace, kid) <- kids])
        | AvailTC p ns <- interfaceExports,
          Just parent@(_, _, op) <- [known p],
          let kids = filter (/= parent) (mapMaybe known ns)
        ]
    exportedNames = \case
      Avail n -> [n]
      AvailTC _ ns -> ns
    known = \case
      InterfaceName m namespace op -> Just (Just m, namespace, op)
      BuiltInSyntax namespace op -> Just (Nothing, namespace, op)
      Unneeded -> Nothing
