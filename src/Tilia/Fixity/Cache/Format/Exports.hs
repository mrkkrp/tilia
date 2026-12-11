{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The format of the files the cache keeps what a module exports in.
module Tilia.Fixity.Cache.Format.Exports
  ( renderExports,
    parseExports,
  )
where

import Data.Foldable (toList)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Fixity
import Tilia.Fixity.Cache.Format

-- | Render what a module exports, with what it leaves unsettled tied to
-- a plan's token.
renderExports ::
  -- | The plan's token.
  Text ->
  -- | What the module exports.
  Exports ->
  Text
renderExports token exports =
  renderLines $
    fmap (("fixity" :) . renderFixity) (Map.toList fixities)
      <> [ ["unsettled", token]
             <> modules chain
             <> renderNamespaced names
         | (chain, names) <- Map.toList (exportsUnknownFixities exports)
         ]
      <> [ "untold" : token : modules chain
         | chain <- Set.toList (exportsUnknownNames exports)
         ]
      <> [ "names" : fields
         | fields <- renderByNamespace (exportsCertainNames exports)
         ]
      <> [ "member" : parent : fields
         | (OpName parent, kids) <- Map.toList certainMembers,
           fields <- case renderByNamespace kids of
             [] -> [[]]
             grouped -> grouped
         ]
      -- The members of a name are mostly its certain members, which the
      -- lines above already say.
      <> [ "members" : parent : renderNamespaced kids
         | (OpName parent, kids) <-
             Map.toList (exportsMembers exports),
           Just kids /= Map.lookup (OpName parent) certainMembers
         ]
  where
    fixities = exportsFixities exports
    certainMembers = exportsCertainMembers exports
    modules = \case
      ThisModule -> []
      OtherModule (NonEmptyModuleChain ms) -> toList ms

-- | Parse what 'renderExports' rendered, or 'Nothing' where it does not
-- parse or ties what it leaves unsettled to another plan's token.
parseExports ::
  -- | The plan's token.
  Text ->
  -- | What was rendered.
  Text ->
  Maybe Exports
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
        Exports
          { exportsFixities = Map.fromList fixities,
            exportsUnknownFixities = Map.fromListWith Set.union unsettled,
            exportsUnknownNames = Set.fromList untold,
            exportsCertainNames = Set.fromList names,
            exportsCertainMembers = byParent,
            exportsMembers =
              Map.union (Map.fromListWith Set.union members) byParent
          }
    unsettledEntry = \case
      written : fields
        | written == token ->
            let (chain, names) = break (isJust . parseNamespace) fields
             in (chainOf chain,) . Set.fromList <$> parseNamespaced names
      _ -> Nothing
    untoldEntry = \case
      written : chain | written == token -> Just (chainOf chain)
      _ -> Nothing
    chainOf = maybe ThisModule (OtherModule . NonEmptyModuleChain) . nonEmpty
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
