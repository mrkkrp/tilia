-- | Whether a formatted module says what its input said: the same flags in
-- force after the header, the same imports in scope, and the same syntax
-- tree otherwise, in every configuration of its CPP conditionals.
module Oracle.Program
  ( Verdict (..),
    checkProgram,
    readHeader,
    buffer,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (SomeException, try)
import Data.Data (Data, showConstr, toConstr)
import Data.Foldable (toList)
import Data.Generics (everywhere, extT, mkT)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import GHC.Data.FastString (mkFastString, unpackFS)
import GHC.Data.StringBuffer (StringBuffer, stringBufferFromByteString)
import GHC.Driver.DynFlags qualified as DF
import GHC.Driver.Session (DynFlags)
import GHC.Hs
import GHC.LanguageExtensions.Type qualified as LangExt
import GHC.Parser qualified as Parser
import GHC.Parser.Lexer
  ( ParseResult (..),
    getPsErrorMessages,
    initParserState,
    unP,
  )
import GHC.Types.Error (getMessages, isEmptyMessages)
import GHC.Types.Name.Occurrence (isDataOcc, isTcOcc, occNameString)
import GHC.Types.Name.Reader (rdrNameOcc)
import GHC.Types.PkgQual (RawPkgQual (..))
import GHC.Types.SourceText (StringLiteral (..))
import GHC.Types.SrcLoc
import GHC.Utils.Error (errMsgSpan)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

import Oracle.Cpp
import Oracle.Flags
import Tilia.Equivalence (syntaxDifference)

-- | What the comparison of a module found.
data Verdict
  = -- | The same program in this many configurations, and none differed.
    Same Int
  | -- | A difference, and in which configuration.
    Differs Text
  | -- | Not one configuration of the input could be read.
    Unjudged Text
  deriving (Show)

-- | The text as GHC's lexer reads it.
buffer :: Text -> StringBuffer
buffer = stringBufferFromByteString . T.encodeUtf8

-- | The flags in force after a module's header, or why they cannot be read.
readHeader ::
  DynFlags -> FilePath -> Text -> IO (Either Text (DynFlags, [String]))
readHeader base path t =
  either (Left . T.pack) Right <$> headerFlags base path (buffer t)

-- | Compare a module as written with the module as formatted, under the
-- flags of its component.
checkProgram :: DynFlags -> FilePath -> Text -> Text -> IO Verdict
checkProgram base path input output =
  readHeader base path input >>= \case
    Left e -> pure (Unjudged ("the input's flags: " <> e))
    Right (df, _)
      | DF.xopt LangExt.Cpp df -> case (directivesOf input, directivesOf output) of
          (Left e, _) -> pure (Unjudged ("the input's conditionals: " <> e))
          (_, Left e) -> pure (Differs ("the output's conditionals: " <> e))
          (Right di, Right dout)
            | sort (otherDirectives di) /= sort (otherDirectives dout) ->
                pure
                  ( Differs
                      ( directivesDiffer
                          (otherDirectives di)
                          (otherDirectives dout)
                      )
                  )
            | otherwise ->
                summed
                  [ (a, configurationText di a, configurationText dout a)
                  | a <- take 256 (assignments 64 di dout)
                  ]
                  ( \a -> case ( configurationDefines di a,
                                 configurationDefines dout a
                               ) of
                      (Just i, Just o) -> Just (i, o)
                      _ -> Nothing
                  )
      | otherwise -> summed [(Map.empty, input, output)] (const Nothing)
  where
    -- A configuration of the input that does not parse is tried again
    -- with its macros expanded by cpp, where it defines any.
    summed ::
      [(Assignment, Text, Text)] ->
      (Assignment -> Maybe (Text, Text)) ->
      IO Verdict
    summed configurations expandable = go 0 Nothing configurations
      where
        go n firstUnread = \case
          [] -> pure $ case firstUnread of
            Just why | n == 0 -> Unjudged why
            _ -> Same n
          (choice, i, o) : rest ->
            compareConfiguration base path i o >>= \case
              OneDiffers why -> pure (Differs (inConfiguration choice why))
              OneUnread why -> case expandable choice of
                Nothing -> go n (firstUnread <|> Just why) rest
                Just (i', o') ->
                  expanded i' o' >>= \case
                    Nothing -> go n (firstUnread <|> Just why) rest
                    Just (ei, eo) ->
                      compareConfiguration base path ei eo >>= \case
                        OneDiffers why' ->
                          pure
                            ( Differs
                                ( inConfiguration
                                    choice
                                    ("with macros expanded, " <> why')
                                )
                            )
                        OneUnread _ -> go n (firstUnread <|> Just why) rest
                        OneSame -> go (n + 1) firstUnread rest
              OneSame -> go (n + 1) firstUnread rest
    inConfiguration choice why
      | Map.null choice = why
      | otherwise =
          "in the configuration "
            <> T.pack (show (Map.toList choice))
            <> ": "
            <> why

-- | Both texts with their macros expanded by cpp as GHC runs it, or
-- 'Nothing' where cpp fails on either. @__LINE__@ stands for the same
-- number in both, as moving code is what formatting does.
expanded :: Text -> Text -> IO (Maybe (Text, Text))
expanded i o = do
  ei <- cpp i
  eo <- cpp o
  pure ((,) <$> ei <*> eo)
  where
    cpp t = do
      r <-
        try
          ( readProcessWithExitCode
              "cpp"
              [ "-undef",
                "-traditional",
                "-P",
                "-w",
                "-x",
                "assembler-with-cpp",
                "-"
              ]
              (T.unpack (T.replace "__LINE__" "0" t))
          )
      pure $ case r of
        Right (ExitSuccess, out, _) -> Just (T.pack out)
        Right _ -> Nothing
        Left (_ :: SomeException) -> Nothing

directivesDiffer :: [Text] -> [Text] -> Text
directivesDiffer before after =
  "the directives other than conditionals went from "
    <> T.pack (show before)
    <> " to "
    <> T.pack (show after)

-- | What one configuration of a module came to.
data One = OneSame | OneDiffers Text | OneUnread Text

-- | Compare one configuration.
compareConfiguration :: DynFlags -> FilePath -> Text -> Text -> IO One
compareConfiguration base path input output = do
  fi <- readHeader base path input
  fo <- readHeader base path output
  pure $ case (fi, fo) of
    (Left e, _) -> OneUnread ("the input's flags: " <> e)
    (_, Left e) -> OneDiffers ("the output's flags: " <> e)
    (Right (dfi, li), Right (dfo, lo))
      | viewFlags dfi /= viewFlags dfo || li /= lo ->
          OneDiffers
            ( "the header's flags changed: "
                <> T.pack (show (viewFlags dfi, li))
                <> " became "
                <> T.pack (show (viewFlags dfo, lo))
            )
      | otherwise -> case parse dfi path input of
          Left e -> OneUnread ("the input does not parse: " <> e)
          Right mi -> case parse dfo path output of
            Left e -> OneDiffers ("the output does not parse: " <> e)
            Right mo ->
              maybe OneSame (OneDiffers . documentationOnly mi mo) $
                importsDifference (hsmodImports mi) (hsmodImports mo)
                  <|> syntaxDifference (withoutImports mi) (withoutImports mo)
  where
    withoutImports m = m{hsmodImports = []}
    -- A difference that goes away with the Haddocks is in them alone.
    documentationOnly mi mo why
      | isNothing (syntaxDifference (undocumented mi) (undocumented mo)) =
          "documentation only: " <> why
      | otherwise = why
    undocumented m = withoutDocs (withoutImports m)

-- | A module with its Haddocks taken out: documentation declarations and
-- export list items, the Haddocks of declarations, constructors, fields and
-- types, and the module's own.
withoutDocs :: HsModule GhcPs -> HsModule GhcPs
withoutDocs =
  everywhere
    ( mkT declarations
        `extT` exports
        `extT` classDocs
        `extT` noDoc
        `extT` undocumentedType
    )
  where
    declarations :: [LHsDecl GhcPs] -> [LHsDecl GhcPs]
    declarations = filter $ \d -> case unLoc d of
      DocD{} -> False
      _ -> True
    exports :: [LIE GhcPs] -> [LIE GhcPs]
    exports = filter $ \e -> case unLoc e of
      IEGroup{} -> False
      IEDoc{} -> False
      IEDocNamed{} -> False
      _ -> True
    classDocs :: [LDocDecl GhcPs] -> [LDocDecl GhcPs]
    classDocs = const []
    noDoc :: Maybe (LHsDoc GhcPs) -> Maybe (LHsDoc GhcPs)
    noDoc = const Nothing
    undocumentedType :: HsType GhcPs -> HsType GhcPs
    undocumentedType = \case
      HsDocTy _ t _ -> unLoc t
      t -> t

-- | Parse a module with Haddock comments in the tree, as both formatters do.
parse :: DynFlags -> FilePath -> Text -> Either Text (HsModule GhcPs)
parse df path t =
  case unP Parser.parseModule state of
    PFailed s -> Left (firstError s)
    POk s (L _ m)
      | isEmptyMessages (getPsErrorMessages s) -> Right m
      | otherwise -> Left (firstError s)
  where
    state = initParserState (parserOpts df True False) (buffer t) start
    start = mkRealSrcLoc (mkFastString path) 1 1
    firstError s =
      case toList (getMessages (getPsErrorMessages s)) of
        m : _
          | Just r <- srcSpanToRealSrcSpan (errMsgSpan m) ->
              "at "
                <> T.pack (show (srcSpanStartLine r))
                <> ":"
                <> T.pack (show (srcSpanStartCol r))
        _ -> "a parse error"

----------------------------------------------------------------------------
-- Imports

-- | What an import brings into scope from a module: everything, only the
-- names listed, or everything but them. A name is spelled with its
-- adornment, and @T(..)@ and @T\tc@ stand for a type's subordinates.
data Selection = Everything | Only (Set String) | Hiding (Set String)
  deriving (Eq, Show)

-- | How the imports of a module bring each imported module into scope:
-- module, package, @SOURCE@, @safe@, level, qualified, and the alias.
type Key = (String, String, String, Bool, String, Bool, String)

-- | Where two lists of imports put different names in scope.
importsDifference :: [LImportDecl GhcPs] -> [LImportDecl GhcPs] -> Maybe Text
importsDifference before after
  | b == a = Nothing
  | otherwise =
      case [ (k, Map.lookup k b, Map.lookup k a)
           | k <- Set.toList (Map.keysSet b <> Map.keysSet a),
             Map.lookup k b /= Map.lookup k a
           ] of
        (k, x, y) : _ ->
          Just
            ( "the imports of "
                <> T.pack (show k)
                <> " went from "
                <> T.pack (show x)
                <> " to "
                <> T.pack (show y)
            )
        [] -> Nothing
  where
    b = scopes before
    a = scopes after

scopes :: [LImportDecl GhcPs] -> Map Key Selection
scopes = Map.fromListWith union . fmap (scope . unLoc)
  where
    scope d =
      ( ( moduleNameString (unLoc (ideclName d)),
          case ideclPkgQual d of
            NoRawPkgQual -> ""
            RawPkgQual s -> unpackFS (sl_fs s),
          constructor (ideclSource d),
          ideclSafe d,
          level (ideclLevelSpec d),
          isImportDeclQualified (ideclQualified d),
          case ideclAs d of
            Just m
              | unLoc m /= unLoc (ideclName d) -> moduleNameString (unLoc m)
            _ -> ""
        ),
        normal $ case ideclImportList d of
          Nothing -> Everything
          Just (Exactly, items) -> Only (foldMap (named . unLoc) (unLoc items))
          Just (EverythingBut, items) ->
            Hiding (foldMap (named . unLoc) (unLoc items))
      )
    -- @T(..)@ already stands for every @T(x)@.
    subsumed names = Set.filter (not . covered) names
      where
        covered name = case T.breakOn "\t" (T.pack name) of
          (parent, child)
            | not (T.null child) -> Set.member (T.unpack parent <> "(..)") names
          _ -> False
    level = \case
      LevelStylePre l -> constructor l
      LevelStylePost l -> constructor l
      NotLevelled -> ""
    union x y = normal $ case (x, y) of
      (Everything, _) -> Everything
      (_, Everything) -> Everything
      (Only p, Only q) -> Only (p <> q)
      (Hiding p, Hiding q) -> Hiding (Set.intersection p q)
      (Hiding p, Only q) -> Hiding (p Set.\\ q)
      (Only q, Hiding p) -> Hiding (p Set.\\ q)
    normal = \case
      Hiding p | Set.null p -> Everything
      Hiding p -> Hiding (subsumed p)
      Only p -> Only (subsumed p)
      s -> s

constructor :: Data a => a -> String
constructor = showConstr . toConstr

-- | The names an item of an import list stands for.
named :: IE GhcPs -> Set String
named = \case
  IEVar _ n _ -> Set.singleton (wrapped n)
  IEThingAbs _ n _ -> Set.singleton (wrapped n)
  IEThingAll _ n _ -> Set.fromList [wrapped n, wrapped n <> "(..)"]
  IEThingWith _ n wildcard subs _ ->
    Set.fromList $
      wrapped n
        : [wrapped n <> "(..)" | IEWildcard _ <- [wildcard]]
          <> [wrapped n <> "\t" <> wrapped s | s <- subs]
  _ -> Set.empty
  where
    wrapped :: LIEWrappedName GhcPs -> String
    wrapped w = case unLoc w of
      IEName _ n -> spelled n
      IEDefault _ n -> "default " <> spelled n
      IEPattern _ n -> "pattern " <> spelled n
      IEType _ n -> "type " <> spelled n
      IEData _ n -> "data " <> spelled n
    spelled n =
      let occ = rdrNameOcc (unLoc n)
          space
            | isTcOcc occ = "t:"
            | isDataOcc occ = "d:"
            | otherwise = "v:"
       in space <> occNameString occ
