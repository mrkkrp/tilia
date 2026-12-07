{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The fields several kinds of cache file write fixities and names in.
module Tilia.Fixity.Cache.Format
  ( renderLines,
    renderFixity,
    parseFixity,
    renderNamespace,
    parseNamespace,
    renderNamespaced,
    parseNamespaced,
  )
where

import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Fixity
import Tilia.Utils (tshow)

-- | Render a fixity declaration as fields.
renderFixity :: ((Namespace, OpName), Fixity) -> [Text]
renderFixity ((namespace, OpName op), Fixity direction precedence) =
  [ op,
    renderNamespace namespace,
    renderDirection direction,
    tshow precedence
  ]
  where
    renderDirection = \case
      LeftAssoc -> "l"
      RightAssoc -> "r"
      NoAssoc -> "n"

-- | Parse a fixity declaration from fields.
parseFixity :: [Text] -> Maybe ((Namespace, OpName), Fixity)
parseFixity = \case
  [op, namespace, direction, precedence] -> do
    n <- parseNamespace namespace
    d <- parseDirection direction
    p <- readPrecedence precedence
    pure ((n, OpName op), Fixity d p)
  _ -> Nothing
  where
    parseDirection = \case
      "l" -> Just LeftAssoc
      "r" -> Just RightAssoc
      "n" -> Just NoAssoc
      _ -> Nothing

-- | Render a namespace as 'Text'.
renderNamespace :: Namespace -> Text
renderNamespace = \case
  InTypes -> "t"
  InTerms -> "v"

-- | Parse a namespace from 'Text'.
parseNamespace :: Text -> Maybe Namespace
parseNamespace = \case
  "t" -> Just InTypes
  "v" -> Just InTerms
  _ -> Nothing

-- | Render names in their namespaces as fields, each namespace before its
-- name.
renderNamespaced :: Set (Namespace, OpName) -> [Text]
renderNamespaced names =
  concat
    [ [renderNamespace namespace, op]
    | (namespace, OpName op) <- Set.toAscList names
    ]

-- | Parse what 'renderNamespaced' rendered.
parseNamespaced :: [Text] -> Maybe [(Namespace, OpName)]
parseNamespaced = \case
  [] -> Just []
  namespace : op : rest ->
    (:) <$> ((,OpName op) <$> parseNamespace namespace) <*> parseNamespaced rest
  _ -> Nothing

-- | Render lines of fields, the fields separated by spaces.
renderLines :: [[Text]] -> Text
renderLines = T.unlines . fmap T.unwords
