{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The nodes of a module's syntax tree that formatting queries, collected
-- in one walk over it.
module Tilia.Parser.AstNodes
  ( AstNodes (..),
    collectAstNodes,
  )
where

import Data.Array (listArray, (!))
import Data.Data
  ( Data,
    DataRep (AlgRep),
    cast,
    constrIndex,
    dataTypeOf,
    dataTypeRep,
    gfoldl,
    gunfold,
    toConstr,
  )
import Data.Foldable (asum)
import Data.Functor.Const (Const (..))
import Data.Map.Lazy (Map)
import Data.Map.Lazy qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Hs
import GHC.Types.SrcLoc (GenLocated (..), unLoc)
import Type.Reflection
  ( SomeTypeRep (..),
    TypeRep,
    Typeable,
    eqTypeRep,
    someTypeRep,
    typeRep,
    (:~~:) (HRefl),
    pattern App,
  )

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
collectAstNodes hsModule =
  case walkOf typeRep hsModule (AstNodes [] [] [] [] []) of
    AstNodes e t d c m ->
      AstNodes (reverse e) (reverse t) (reverse d) (reverse c) (reverse m)

-- | What visiting a value of one type adds to the nodes collected, which
-- are kept last first.
data Visit = forall a. Typeable a => Visit (a -> AstNodes -> AstNodes)

-- | The visits that collect each kind of node.
collectors :: [Visit]
collectors =
  [ Visit (\x g -> g{astExpressions = x : astExpressions g}),
    Visit (\x g -> g{astTypes = x : astTypes g}),
    Visit (\x g -> g{astDocs = x : astDocs g}),
    Visit namedChunk,
    Visit (\x g -> g{astMatches = x : astMatches g})
  ]
  where
    namedChunk :: LIE GhcPs -> AstNodes -> AstNodes
    namedChunk x g = case unLoc x of
      IEDocNamed{} -> g{astNamedChunks = x : astNamedChunks g}
      _ -> g

-- | A visit as a function of the values of a type, if it visits that type.
visitAt ::
  -- | The type.
  TypeRep a ->
  -- | The visit.
  Visit ->
  Maybe (a -> AstNodes -> AstNodes)
visitAt t (Visit (v :: b -> AstNodes -> AstNodes)) =
  case eqTypeRep (typeRep @b) t of
    Just HRefl -> Just v
    Nothing -> Nothing

-- | Walk a value, collecting the nodes it holds.
walkOf ::
  -- | Its type.
  TypeRep a ->
  -- | The value.
  a ->
  -- | The nodes collected before it.
  AstNodes ->
  AstNodes
walkOf t =
  fromMaybe (\_ g -> g) (Map.lookup (SomeTypeRep t) walks >>= visitAt t)

-- | The walk through the values of each type that can hold a collected
-- node.
walks :: Map SomeTypeRep Visit
walks =
  Map.fromList
    [ (t, walkThrough field constructors)
    | (t, (field, constructors)) <- Map.toList reachable,
      Set.member t holding
    ]

-- | The walk through the values of a type, which goes into the fields that
-- can hold a collected node and no others.
walkThrough ::
  -- | The type.
  Field ->
  -- | The fields of each of its constructors.
  [[Field]] ->
  Visit
walkThrough (Field (_ :: Proxy a)) constructors =
  Visit $ case asum (fmap (visitAt self) collectors) of
    Just collect -> \x g -> below x $! collect x g
    Nothing -> below
  where
    self = typeRep @a
    below :: a -> AstNodes -> AstNodes
    below = case self of
      App (App con l) e
        | Just HRefl <- eqTypeRep con (typeRep @GenLocated),
          Set.notMember (SomeTypeRep l) holding ->
            let walk = walkOf e in \(L _ x) g -> walk x g
      App con e
        | Just HRefl <- eqTypeRep con (typeRep @[]) ->
            let walk = walkOf e in \xs g -> foldl' (flip walk) g xs
      _ -> \x g -> case fields ! constrIndex (toConstr x) of
        [] -> g
        ws -> case gfoldl step (\_ -> Walked ws g) x of
          Walked _ g' -> g'
    fields = listArray (1, length constructors) (fmap walksOf constructors)
    walksOf fs
      | all isNothing ws = []
      | otherwise = ws
      where
        ws = fmap (\(Field p) -> Map.lookup (someTypeRep p) walks) fs

-- | How far a walk through the fields of a value is: the walks of the
-- fields left, 'Nothing' for a field that holds no collected node, and the
-- nodes collected.
data Walked a = Walked [Maybe Visit] !AstNodes

-- | Walk the next field of a value.
step ::
  Data d =>
  -- | How far the walk is.
  Walked (d -> b) ->
  -- | The field.
  d ->
  Walked b
step (Walked ws g) x = case ws of
  Just (Visit walk) : rest -> Walked rest (maybe g (`walk` g) (cast x))
  Nothing : rest -> Walked rest g
  [] -> Walked [] g

-- | A type, with its 'Data' instance.
data Field = forall a. Data a => Field (Proxy a)

-- | Every type a module can hold, with the fields of each of its
-- constructors.
reachable :: Map SomeTypeRep (Field, [[Field]])
reachable = go Map.empty [Field (Proxy @(HsModule GhcPs))]
  where
    go seen [] = seen
    go seen (field@(Field p) : rest)
      | Map.member t seen = go seen rest
      | otherwise =
          go
            (Map.insert t (field, constructors) seen)
            (concat constructors <> rest)
      where
        t = someTypeRep p
        constructors = fieldsOf p

-- | The types whose values can hold a collected node.
holding :: Set SomeTypeRep
holding =
  go
    Set.empty
    [ someTypeRep (Proxy @a)
    | Visit (_ :: a -> AstNodes -> AstNodes) <- collectors
    ]
  where
    go seen [] = seen
    go seen (t : rest)
      | Set.member t seen = go seen rest
      | otherwise =
          go (Set.insert t seen) (Map.findWithDefault [] t holders <> rest)
    holders =
      Map.fromListWith
        (<>)
        [ (someTypeRep p, [t])
        | (t, (_, constructors)) <- Map.toList reachable,
          Field p <- concat constructors
        ]

-- | The types of the fields of each constructor of a type, left to right.
--
-- A type with no algebraic representation is taken to have none. Of such
-- types a module can hold, only a bag of import specifications has fields,
-- and they hold no collected node.
fieldsOf :: forall a. Data a => Proxy a -> [[Field]]
fieldsOf _ = case dataTypeRep (dataTypeOf (undefined :: a)) of
  AlgRep cons ->
    [reverse (getConst (gunfold @a k (\_ -> Const []) c)) | c <- cons]
  _ -> []
  where
    k :: forall b r. Data b => Const [Field] (b -> r) -> Const [Field] r
    k (Const fs) = Const (Field (Proxy @b) : fs)
