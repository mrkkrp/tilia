{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The format of the files the cache keeps what reading a module
-- established in.
module Tilia.Fixity.Cache.Format.Exports
  ( renderExports,
    parseExports,
  )
where

import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Fixity
import Tilia.Fixity.Cache.Format

-- | Render what reading a module established, with what it leaves
-- unsettled tied to a plan's token.
renderExports ::
  -- | The plan's token.
  Text ->
  -- | What reading the module established.
  Established ->
  Text
renderExports token established =
  renderLines $
    fmap (("fixity" :) . renderFixity) (Map.toList fixities)
      <> [ ["unsettled", token]
             <> chain
             <> renderNamespaced names
         | (chain, names) <- Map.toList (establishedUnsettled established)
         ]
      <> [ "untold" : token : chain
         | chain <- Set.toList (establishedUntold established)
         ]
      <> [ "names" : fields
         | fields <- renderByNamespace (certainNames certain)
         ]
      <> [ "member" : parent : fields
         | (OpName parent, kids) <- Map.toList (certainMembers certain),
           fields <- case renderByNamespace kids of
             [] -> [[]]
             grouped -> grouped
         ]
      -- The members of a name are mostly its certain members, which the
      -- lines above already say.
      <> [ "members" : parent : renderNamespaced kids
         | (OpName parent, kids) <-
             Map.toList (establishedMembers established),
           Just kids /= Map.lookup (OpName parent) (certainMembers certain)
         ]
  where
    fixities = establishedFixities established
    certain = establishedCertain established

-- | Parse what 'renderExports' rendered, or 'Nothing' where it does not
-- parse or ties what it leaves unsettled to another plan's token.
parseExports ::
  -- | The plan's token.
  Text ->
  -- | What was rendered.
  Text ->
  Maybe Established
parseExports token = assembled . fmap T.words . T.lines
  where
    assembled entries = do
      let fieldsOf kind = [fields | k : fields <- entries, k == kind]
      fixities <- traverse parseFixity (fieldsOf "fixity")
      unsettled <- traverse unsettledEntry (fieldsOf "unsettled")
      untold <- traverse untoldEntry (fieldsOf "untold")
      names <- concat <$> traverse parseByNamespace (fieldsOf "names")
      certain <- traverse (memberEntry parseByNamespace) (fieldsOf "member")
      members <- traverse (memberEntry parseNamespaced) (fieldsOf "members")
      let byParent = Map.fromListWith Set.union certain
      pure
        Established
          { establishedFixities = Map.fromList fixities,
            establishedUnsettled = Map.fromListWith Set.union unsettled,
            establishedUntold = Set.fromList untold,
            establishedCertain = Certain (Set.fromList names) byParent,
            establishedMembers =
              Map.union (Map.fromListWith Set.union members) byParent
          }
    unsettledEntry = \case
      written : fields
        | written == token ->
            let (chain, names) = break (isJust . parseNamespace) fields
             in (chain,) . Set.fromList <$> parseNamespaced names
      _ -> Nothing
    untoldEntry = \case
      written : chain | written == token -> Just chain
      _ -> Nothing
    memberEntry kidsOf = \case
      parent : kids -> (OpName parent,) . Set.fromList <$> kidsOf kids
      [] -> Nothing

-- | Render names as one list of fields for each namespace they are in, the
-- namespace first.
renderByNamespace :: Set (Namespace, OpName) -> [[Text]]
renderByNamespace names =
  [ renderNamespace namespace : ops
  | namespace <- [InTypes, InTerms],
    let ops = [op | (n, OpName op) <- Set.toAscList names, n == namespace],
    not (null ops)
  ]

-- | Parse one list of fields 'renderByNamespace' rendered.
parseByNamespace :: [Text] -> Maybe [(Namespace, OpName)]
parseByNamespace = \case
  [] -> Just []
  namespace : ops ->
    (\n -> fmap ((n,) . OpName) ops) <$> parseNamespace namespace
