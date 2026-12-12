{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Why a module using the preprocessor could not be formatted, and how
-- that is said.
module Tilia.Cpp.Error
  ( CppError (..),
    Malformation (..),
    describeCppError,
  )
where

import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Cpp.Macros (Guard (..))
import Tilia.Parser (ParseError, describeParseError)
import Tilia.Utils (tshow)

-- | Why a module using the preprocessor could not be formatted.
data CppError
  = -- | A conditional that does not make sense: the line and the keyword of
    -- the directive that gives it away, and what is wrong with it.
    MalformedConditional Int Text Malformation
  | -- | Configurations that would format the module's lines more times over
    -- than 'Tilia.Cpp.configurationBudget' allows.
    TooManyConfigurations
  | -- | A configuration the parser rejected, and which one it was.
    ConfigurationNotParsed [([Guard], Int)] ParseError
  | -- | A directive written inside a quasi-quote or a multi-line string, its
    -- line, and its keyword.
    DirectiveInQuotedText Int Text
  | -- | A line using a macro written inside a quasi-quote or a multi-line
    -- string, its line, and what is written on it.
    MacroInQuotedText Int Text
  | -- | A line using a macro or an @#include@ written before a leading
    -- comma, its line, and what is written on it.
    BeforeLeadingComma Int Text
  | -- | A branch holding something that a conditional around it, asking the
    -- same question, rules out, and the line of the directive opening it.
    RuledOutBranch Int
  | -- | An alternative that aborts with @#error@ that cannot be formatted
    -- without parsing it, and the line of the @#error@.
    AbortingAlternative Int
  | -- | A Haddock that some configurations read and others ignore, and the
    -- line it begins on.
    HaddockReadDifferently Int

-- | What is wrong with a conditional directive.
data Malformation
  = -- | It opens a conditional that nothing closes.
    NeverClosed
  | -- | It continues or closes a conditional where none is open.
    NothingOpen
  | -- | It continues a conditional after its @#else@.
    AfterElse

-- | Say what went wrong, in one line.
describeCppError :: CppError -> Text
describeCppError = \case
  MalformedConditional n k m ->
    "the #" <> k <> " at line " <> tshow n <> case m of
      NeverClosed -> " is never closed"
      NothingOpen -> " has no conditional to belong to"
      AfterElse -> " comes after the #else of its conditional"
  TooManyConfigurations -> "too many configurations to format"
  ConfigurationNotParsed c e -> describeParseError e <> inConfiguration c
  DirectiveInQuotedText n k ->
    "the #"
      <> k
      <> " at line "
      <> tshow n
      <> " is inside a quasi-quote or a multi-line string"
  MacroInQuotedText n t ->
    t
      <> " at line "
      <> tshow n
      <> " is inside a quasi-quote or a multi-line string"
  BeforeLeadingComma n t ->
    t
      <> " at line "
      <> tshow n
      <> " comes before a leading comma, where it cannot be put back"
  RuledOutBranch n ->
    "the branch at line "
      <> tshow n
      <> " is ruled out by a conditional around it that asks the same question"
  AbortingAlternative n ->
    "the alternative that the #error at line "
      <> tshow n
      <> " aborts cannot be formatted without parsing it"
  HaddockReadDifferently n ->
    "the Haddock at line "
      <> tshow n
      <> " is read by some configurations and ignored by others"

-- | Which configuration, in words. Empty where there is only one.
inConfiguration :: [([Guard], Int)] -> Text
inConfiguration [] = ""
inConfiguration answers =
  ", in the configuration taking "
    <> T.intercalate ", then " (fmap said answers)
  where
    said (guards, i) = case (drop i guards, guards) of
      (g : _, _) -> "#" <> guardText g
      ([], g : _) -> "no branch of #" <> guardText g
      ([], []) -> "no branch"
