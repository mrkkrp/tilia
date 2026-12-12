-- | The nodes of a module's syntax tree that formatting queries, collected
-- in one walk over it.
module Tilia.Parser.AstNodes
  ( AstNodes (..),
    collectAstNodes,
  )
where

import Data.Data (Proxy (..), gmapQr, typeOf, typeRep, typeRepTyCon)
import Data.Generics.Aliases (GenericQ, extQ)
import GHC.Hs
import GHC.Types.SrcLoc (GenLocated, unLoc)

-- | Every node of each kind, in the order a walk from the top, left to
-- right, meets them.
data AstNodes = AstNodes
  { -- | Expressions.
    astExpressions :: [HsExpr GhcPs],
    -- | Types.
    astTypes :: [HsType GhcPs],
    -- | Haddocks.
    astDocs :: [LHsDoc GhcPs],
    -- | The references to named chunks, @-- $name@, in the export list.
    astNamedChunks :: [LIE GhcPs],
    -- | The equations of functions, the alternatives of cases, and the
    -- bodies of lambdas.
    astMatches :: [Match GhcPs (LHsExpr GhcPs)]
  }

-- | Collect the nodes of a module's syntax tree.
collectAstNodes :: HsModule GhcPs -> AstNodes
collectAstNodes hsModule = walk hsModule (AstNodes [] [] [] [] [])
  where
    walk :: GenericQ (AstNodes -> AstNodes)
    walk x
      | kind == epAnn = id
      | kind == located = keepLocated x . children x
      | otherwise = keep x . descend x
      where
        kind = typeRepTyCon (typeOf x)
    children :: GenericQ (AstNodes -> AstNodes)
    children x g = gmapQr ($) g walk x
    descend :: GenericQ (AstNodes -> AstNodes)
    descend =
      children
        `extQ` (\(_ :: HsDocString) -> id)
        `extQ` (\(_ :: String) -> id)
    epAnn = typeRepTyCon (typeRep (Proxy :: Proxy EpAnn))
    located = typeRepTyCon (typeRep (Proxy :: Proxy GenLocated))
    keepLocated :: GenericQ (AstNodes -> AstNodes)
    keepLocated =
      const id
        `extQ` (\x g -> g{astDocs = x : astDocs g})
        `extQ` namedChunk
    namedChunk :: LIE GhcPs -> AstNodes -> AstNodes
    namedChunk x g = case unLoc x of
      IEDocNamed{} -> g{astNamedChunks = x : astNamedChunks g}
      _ -> g
    keep :: GenericQ (AstNodes -> AstNodes)
    keep =
      const id
        `extQ` (\x g -> g{astExpressions = x : astExpressions g})
        `extQ` (\x g -> g{astTypes = x : astTypes g})
        `extQ` (\x g -> g{astMatches = x : astMatches g})
