{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Why a file could not be formatted, and what that means for a run.
module Tilia.Format.Error
  ( FormatError (..),
    projectOrFormatError,
    describeFormatError,
    formatErrorExitCode,
    declines,
    formattingFailed,
  )
where

import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Cabal.Package (PackageProblem (..), describePackageProblem)
import Tilia.Cabal.Project
  ( MalformedProject (..),
    Project,
    ProjectProblem,
    describeProjectProblem,
  )
import Tilia.Cpp (CppError (..), describeCppError)
import Tilia.Fixity (OpName)
import Tilia.Fixity.Scope (Unknown, describeUnknown)
import Tilia.MagicComments (Misplacement (..))
import Tilia.Parser (ParseError, describeParseError)
import Tilia.Terminal.Palette (Color (Place), Coloration, paint)
import Tilia.Toml (TiliaTomlProblem, describeTiliaTomlProblem)
import Tilia.Utils (tshow)

-- | Why a file could not be formatted.
data FormatError
  = -- | No @cabal.project@ or @.cabal@ file above it.
    NoProject FilePath
  | -- | A project whose own modules could not be told, and why.
    NoOwnModules FilePath (Either ProjectProblem PackageProblem)
  | -- | The project's @tilia.toml@ cannot be used, and why.
    InvalidTiliaToml FilePath TiliaTomlProblem
  | -- | The extensions in force in the file could not be settled, and why.
    NoPackage FilePath PackageProblem
  | -- | The file is not Haskell we can parse.
    NotParsed ParseError
  | -- | The file carries @{-# LINE #-}@ or @{-# COLUMN #-}@ pragmas, or lines
    -- GHC's lexer reads past, such as @#line@ ones.
    PositionPragmas FilePath
  | -- | A line holding code that cpp joins to the line before it, and its
    -- number.
    JoinedByCpp FilePath Int
  | -- | A macro the file defines as a context heading a part a Haddock
    -- documents, the macro's line, and the macro.
    ContextBeforeHaddock FilePath Int Text
  | -- | The file uses the preprocessor in a way we cannot handle.
    CppUnsupported FilePath CppError
  | -- | A @{- TILIA_OFF -}@ or @{- TILIA_ON -}@ at this line cannot be
    -- honoured, and why.
    MisplacedMagicComment FilePath Int Misplacement
  | -- | An operator the file uses has a fixity we could not establish, as
    -- the file writes it.
    UnknownFixity FilePath [((Maybe Text, OpName), Unknown)]
  | -- | The file could not be read at all.
    Unreadable FilePath Text
  | -- | The file could not be written back once formatted.
    Unwritable FilePath Text
  | -- | Formatting the file changed its AST.
    NotEquivalent FilePath Text
  | -- | Formatting is not idempotent.
    NotIdempotent FilePath Text
  | -- | Formatting the file threw an exception, shown.
    Threw FilePath Text
  | -- | The file does not parse as written, and GHC reads it as translated
    -- by a program.
    Translated FilePath Text
  | -- | Formatting a literate module moved the prose that begins at this
    -- line.
    ProseMoved FilePath Int

-- | Turn what 'Tilia.Cabal.Project.findProject' found around a path into
-- the project, or into the error that there is none or that it cannot be
-- read makes.
projectOrFormatError ::
  -- | The path.
  FilePath ->
  -- | What was found around it.
  Maybe (Either MalformedProject Project) ->
  Either FormatError Project
projectOrFormatError path = \case
  Nothing -> Left (NoProject path)
  Just (Left (MalformedProject root problem)) ->
    Left (NoOwnModules root (Left problem))
  Just (Right project) -> Right project

-- | Say what went wrong.
describeFormatError :: Coloration -> FormatError -> Text
describeFormatError coloration = \case
  NoProject path ->
    "no project above "
      <> file path
      <> ": expected a cabal.project or a .cabal file"
  NoOwnModules root problem ->
    "cannot tell which modules the project in "
      <> file root
      <> " declares: "
      <> either describeProjectProblem describePackageProblem problem
  InvalidTiliaToml path problem ->
    "cannot use " <> file path <> ": " <> describeTiliaTomlProblem problem
  NoPackage path problem ->
    "cannot tell what "
      <> file path
      <> " is written in: "
      <> describePackageProblem problem
  NotParsed e -> "cannot parse " <> located (describeParseError e)
  PositionPragmas path ->
    "will not format "
      <> file path
      <> ": it uses {-# LINE #-} or {-# COLUMN #-} pragmas or #line, #pragma"
      <> " or #! lines, and no reformatting can leave those true"
  JoinedByCpp path n ->
    "will not format "
      <> file path
      <> ": cpp joins the code at line "
      <> tshow n
      <> " to the line above it"
  ContextBeforeHaddock path n macro ->
    "will not format "
      <> file path
      <> ": the macro "
      <> macro
      <> " at line "
      <> tshow n
      <> " stands for a context before a documented part"
  CppUnsupported path why -> case why of
    ConfigurationNotParsed{} ->
      "will not format " <> located (describeCppError why)
    _ -> "will not format " <> file path <> ": " <> describeCppError why
  MisplacedMagicComment path n why ->
    "will not format "
      <> file path
      <> ": "
      <> case why of
        NotBetweenDeclarations ->
          "the {- TILIA_OFF -} or {- TILIA_ON -} at line "
            <> tshow n
            <> " is not on a line of its own between top-level declarations"
        AroundDirective ->
          "the region that {- TILIA_OFF -} starts at line "
            <> tshow n
            <> " includes a CPP directive which is not supported"
  UnknownFixity path unknown ->
    "will not format "
      <> file path
      <> ": "
      <> describeUnknown coloration unknown
  Unreadable path why -> "cannot read " <> file path <> ": " <> why
  Unwritable path why -> "cannot write " <> file path <> ": " <> why
  NotEquivalent path why ->
    "formatting " <> file path <> " changed the program: " <> why
  NotIdempotent path why ->
    "formatting " <> file path <> " is not idempotent: " <> why
  Threw path why ->
    "formatting " <> file path <> " threw an exception: " <> why
  Translated path program ->
    "will not format "
      <> file path
      <> ": GHC reads it as translated by "
      <> program
      <> ", and it does not parse as written"
  ProseMoved path n ->
    "formatting " <> file path <> " moved the prose at line " <> tshow n
  where
    file = paint coloration Place . T.pack
    located t = case T.breakOn ":" t of
      (where', rest) -> paint coloration Place where' <> rest

-- | The exit status a failure should leave behind, distinct for each error
-- constructor.
formatErrorExitCode :: FormatError -> Int
formatErrorExitCode = \case
  NoProject{} -> 2
  NoOwnModules{} -> 4
  InvalidTiliaToml{} -> 5
  NoPackage _ problem -> case problem of
    NoPackageFile -> 6
    PackageUnreadable{} -> 7
    PackageMalformed{} -> 8
    FileUnclaimed{} -> 9
    ScriptBlockMissing{} -> 32
  NotParsed{} -> 10
  PositionPragmas{} -> 11
  JoinedByCpp{} -> 12
  ContextBeforeHaddock{} -> 13
  CppUnsupported _ why -> case why of
    MalformedConditional{} -> 14
    TooManyConfigurations -> 15
    ConfigurationNotParsed{} -> 16
    DirectiveInQuotedText{} -> 17
    MacroInQuotedText{} -> 18
    BeforeLeadingComma{} -> 19
    RuledOutBranch{} -> 20
    AbortingAlternative{} -> 21
    HaddockReadDifferently{} -> 22
  MisplacedMagicComment{} -> 23
  UnknownFixity{} -> 24
  Unreadable{} -> 25
  Unwritable{} -> 26
  NotEquivalent{} -> 27
  NotIdempotent{} -> 28
  Threw{} -> 29
  Translated{} -> 30
  ProseMoved{} -> 31

-- | Did we decline to format the file, rather than fail to?
declines :: FormatError -> Bool
declines = \case
  NoProject{} -> False
  NoOwnModules{} -> False
  InvalidTiliaToml{} -> False
  NoPackage{} -> False
  NotParsed{} -> False
  PositionPragmas{} -> True
  JoinedByCpp{} -> True
  ContextBeforeHaddock{} -> True
  CppUnsupported{} -> True
  MisplacedMagicComment{} -> True
  UnknownFixity{} -> True
  Unreadable{} -> False
  Unwritable{} -> False
  NotEquivalent{} -> False
  NotIdempotent{} -> False
  Threw{} -> False
  Translated{} -> True
  ProseMoved{} -> False

-- | Did formatting itself fail, rather than the file or the project keep
-- it from starting?
formattingFailed :: FormatError -> Bool
formattingFailed = \case
  NoProject{} -> False
  NoOwnModules{} -> False
  InvalidTiliaToml{} -> False
  NoPackage{} -> False
  NotParsed{} -> False
  PositionPragmas{} -> False
  JoinedByCpp{} -> False
  ContextBeforeHaddock{} -> False
  CppUnsupported{} -> False
  MisplacedMagicComment{} -> False
  UnknownFixity{} -> False
  Unreadable{} -> False
  Unwritable{} -> False
  NotEquivalent{} -> True
  NotIdempotent{} -> True
  Threw{} -> True
  Translated{} -> False
  ProseMoved{} -> True
