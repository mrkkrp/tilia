{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The format of the files the cache keeps what the project's own modules
-- say in.
module Tilia.Fixity.Cache.Format.Summaries
  ( renderSummaries,
    parseSummaries,
  )
where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Fixity
import Tilia.Fixity.Cache.Format
import Tilia.Fixity.Source

-- | Render what each configuration of a module says, a line for each thing.
renderSummaries :: Maybe (NonEmpty ModuleSummary) -> [Text]
renderSummaries = \case
  Nothing -> ["unparsed"]
  Just summaries ->
    concatMap
      (("configuration" :) . fmap T.unwords . renderSummary)
      (toList summaries)
  where
    renderSummary s =
      [["name", name] | Just name <- [summaryName s]]
        <> foldMap
          (\items -> ["exports"] : fmap renderExport items)
          (summaryExports s)
        <> concatMap renderImport (summaryImports s)
        <> fmap
          (("fixity" :) . renderFixity)
          (Map.toList (summaryFixities s))
        <> [ ["defines", renderNamespace namespace, op]
           | (namespace, OpName op) <- Set.toAscList (summaryNames s)
           ]
        <> fmap declares (Map.toList (summaryDeclaredMembers s))
        <> fmap offers (Map.toList (summaryListedMembers s))
        <> [["spliced"] | summarySpliced s]
    declares (OpName parent, kids) =
      "declares" : parent : renderNamespaced kids
    offers (OpName parent, kids) = "offers" : parent : renderNamespaced kids
    renderExport = \case
      ExportName namespace qualifier op ->
        ["export", "name", renderNamespace namespace]
          <> under qualifier [op]
      ExportAll qualifier op -> ["export", "all"] <> under qualifier [op]
      ExportSome qualifier op kids ->
        ["export", "some"] <> under qualifier (op : kids)
      ExportModule m -> ["export", "module", m]
    under qualifier ops = fromMaybe "-" qualifier : [op | OpName op <- ops]
    renderImport i =
      ( ["import", importModule i, qualification i, importAlias i]
          <> toList (importPackage i)
      )
        : case importNames i of
          Nothing -> []
          Just (hiding, items) ->
            ["list", if hiding then "hiding" else "only"]
              : fmap renderItem items
    qualification i = if importQualified i then "qualified" else "open"
    renderItem = \case
      ImportedName namespace (OpName op) ->
        ["item", "name", renderNamespace namespace, op]
      ImportedAll (OpName op) -> ["item", "all", op]
      ImportedSome op kids -> "item" : "some" : [k | OpName k <- op : kids]

-- | Parse what 'renderSummaries' rendered.
parseSummaries :: [Text] -> Maybe (Maybe (NonEmpty ModuleSummary))
parseSummaries = \case
  ["unparsed"] -> Just Nothing
  ls ->
    Just <$> (NE.nonEmpty =<< traverse parseSummary =<< configurations ls)
  where
    configurations = \case
      [] -> Just []
      "configuration" : rest ->
        let (these, more) = break (== "configuration") rest
         in (these :) <$> configurations more
      _ -> Nothing
    parseSummary = go empty . fmap T.words
      where
        empty =
          ModuleSummary
            Nothing
            Nothing
            []
            Map.empty
            Set.empty
            Map.empty
            Map.empty
            False
    go s = \case
      [] ->
        Just
          s
            { summaryExports = reverse <$> summaryExports s,
              summaryImports = reverse (summaryImports s)
            }
      ["name", name] : rest -> go s{summaryName = Just name} rest
      ["exports"] : rest -> go s{summaryExports = Just []} rest
      ("export" : fields) : rest -> do
        item <- exportItem fields
        items <- summaryExports s
        go s{summaryExports = Just (item : items)} rest
      ("import" : m : how : alias : named) : rest -> do
        qualified <- case how of
          "qualified" -> Just True
          "open" -> Just False
          _ -> Nothing
        package <- case named of
          [] -> Just Nothing
          [p] -> Just (Just p)
          _ -> Nothing
        let (listed, rest') = span isListed rest
        list <- importList listed
        go
          s
            { summaryImports =
                Import m package qualified alias list : summaryImports s
            }
          rest'
      ("fixity" : fields) : rest -> do
        (key, fixity) <- parseFixity fields
        go
          s
            { summaryFixities =
                Map.insert key fixity (summaryFixities s)
            }
          rest
      ["defines", namespace, op] : rest -> do
        n <- parseNamespace namespace
        go s{summaryNames = Set.insert (n, OpName op) (summaryNames s)} rest
      ("declares" : parent : kids) : rest -> do
        namespaced <- parseNamespaced kids
        go
          s
            { summaryDeclaredMembers =
                Map.insert
                  (OpName parent)
                  (Set.fromList namespaced)
                  (summaryDeclaredMembers s)
            }
          rest
      ("offers" : parent : kids) : rest -> do
        namespaced <- parseNamespaced kids
        go
          s
            { summaryListedMembers =
                Map.insert
                  (OpName parent)
                  (Set.fromList namespaced)
                  (summaryListedMembers s)
            }
          rest
      ["spliced"] : rest -> go s{summarySpliced = True} rest
      _ -> Nothing
    qualifier q = if q == "-" then Nothing else Just q
    exportItem = \case
      ["name", namespace, q, op] ->
        (\n -> ExportName n (qualifier q) (OpName op))
          <$> parseNamespace namespace
      ["all", q, op] -> Just (ExportAll (qualifier q) (OpName op))
      "some" : q : op : kids ->
        Just (ExportSome (qualifier q) (OpName op) (fmap OpName kids))
      ["module", m] -> Just (ExportModule m)
      _ -> Nothing
    isListed = \case
      "list" : _ -> True
      "item" : _ -> True
      _ -> False
    importList = \case
      [] -> Just Nothing
      ["list", way] : items -> do
        hiding <- case way of
          "hiding" -> Just True
          "only" -> Just False
          _ -> Nothing
        Just . (,) hiding <$> traverse importItem items
      _ -> Nothing
    importItem = \case
      ["item", "name", namespace, op] ->
        (\n -> ImportedName n (OpName op)) <$> parseNamespace namespace
      ["item", "all", op] -> Just (ImportedAll (OpName op))
      "item" : "some" : op : kids ->
        Just (ImportedSome (OpName op) (fmap OpName kids))
      _ -> Nothing
