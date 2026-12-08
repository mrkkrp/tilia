-- | The nodes of a module that formatting queries, gathered in one walk
-- over its syntax tree.
module Tilia.Gathered
  ( Gathered (..),
    gathered,
  )
where

import Data.Data (Proxy (..), gmapQr, typeOf, typeRep, typeRepTyCon)
import Data.Generics.Aliases (GenericQ, extQ)
import GHC.Hs
import GHC.Types.SrcLoc (GenLocated, unLoc)

-- | Every node of each kind, in the order a walk from the top, left to
-- right, meets them.
data Gathered = Gathered
  { -- | Expressions.
    gatheredExpressions :: [HsExpr GhcPs],
    -- | Types.
    gatheredTypes :: [HsType GhcPs],
    -- | Haddocks.
    gatheredDocs :: [LHsDoc GhcPs],
    -- | The references to named chunks, @-- $name@, in the export list.
    gatheredNamedChunks :: [LIE GhcPs],
    -- | The equations of functions, the alternatives of cases, and the
    -- bodies of lambdas.
    gatheredMatches :: [Match GhcPs (LHsExpr GhcPs)]
  }

-- | Gather a module's nodes.
gathered :: HsModule GhcPs -> Gathered
gathered hsModule = walk hsModule (Gathered [] [] [] [] [])
  where
    walk :: GenericQ (Gathered -> Gathered)
    walk x
      | kind == epAnn = id
      | kind == located = keepLocated x . children x
      | otherwise = keep x . descend x
      where
        kind = typeRepTyCon (typeOf x)
    children :: GenericQ (Gathered -> Gathered)
    children x g = gmapQr ($) g walk x
    descend :: GenericQ (Gathered -> Gathered)
    descend =
      children
        `extQ` (\(_ :: HsDocString) -> id)
        `extQ` (\(_ :: String) -> id)
    epAnn = typeRepTyCon (typeRep (Proxy :: Proxy EpAnn))
    located = typeRepTyCon (typeRep (Proxy :: Proxy GenLocated))
    keepLocated :: GenericQ (Gathered -> Gathered)
    keepLocated =
      const id
        `extQ` (\x g -> g{gatheredDocs = x : gatheredDocs g})
        `extQ` namedChunk
    namedChunk :: LIE GhcPs -> Gathered -> Gathered
    namedChunk x g = case unLoc x of
      IEDocNamed{} -> g{gatheredNamedChunks = x : gatheredNamedChunks g}
      _ -> g
    keep :: GenericQ (Gathered -> Gathered)
    keep =
      const id
        `extQ` (\x g -> g{gatheredExpressions = x : gatheredExpressions g})
        `extQ` (\x g -> g{gatheredTypes = x : gatheredTypes g})
        `extQ` (\x g -> g{gatheredMatches = x : gatheredMatches g})
