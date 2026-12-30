{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Interfaces, read straight out of interface files for the three latest
-- versions of GHC and off @ghc --show-iface@ for the rest, and the exports
-- and fixities of the primitive operations, whose module has no interface
-- file.
module Tilia.Fixity.Interface
  ( -- * Interfaces
    Interface (..),
    InterfaceExport (..),
    InterfaceName (..),
    readInterface,

    -- * Decoding
    decodeInterface,

    -- * What ghc --show-iface prints
    showIface,
    shownInterface,

    -- * Primitive operations
    primopExports,
  )
where

import Control.Monad (replicateM_, unless, when)
import Data.Array (Array, bounds, inRange, listArray, (!))
import Data.Bifunctor (first)
import Data.Bits (shiftL, testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe qualified as BS
import Data.Char (isUpper, ord)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.Read qualified as T
import Data.Word (Word32, Word8)

import Tilia.Fixity
  ( Direction (..),
    Fixities,
    Fixity (..),
    Namespace (..),
    OpName (..),
    readPrecedence,
  )
import Tilia.Fixity.Interface.KnownKeys.Ghc910 qualified as Ghc910
import Tilia.Fixity.Interface.KnownKeys.Ghc912 qualified as Ghc912
import Tilia.Fixity.Interface.KnownKeys.Ghc914 qualified as Ghc914
import Tilia.Process (readProgramOutput)
import Tilia.Utils (blocksOf, tshow, withFallback)

----------------------------------------------------------------------------
-- Interfaces

-- | What a module's interface says about the operators the module offers.
data Interface = Interface
  { -- | The module it is the interface of.
    interfaceModule :: Text,
    -- | What the module exports.
    interfaceExports :: [InterfaceExport],
    -- | The fixities the module declares.
    interfaceFixities :: [(Namespace, OpName, Fixity)]
  }
  deriving (Eq, Show)

-- | One entry of an export list.
data InterfaceExport
  = -- | A name on its own.
    Avail InterfaceName
  | -- | A type or class, and the names that come with it, itself first
    -- where it is exported too.
    AvailTC InterfaceName [InterfaceName]
  deriving (Eq, Show)

-- | A name an interface refers to.
data InterfaceName
  = -- | A name with the module that defines it and its namespace.
    InterfaceName Text Namespace OpName
  | -- | Built-in syntax, such as @:@, which GHC writes without the module
    -- that defines it.
    BuiltInSyntax Namespace OpName
  | -- | A name no fixity depends on, such as a tuple's, which GHC writes as
    -- a key outside the table for its series or prints bare.
    Unneeded
  deriving (Eq, Show)

-- | Read an interface file, decoding it where it can be and reading it off
-- 'showIface' otherwise.
readInterface :: FilePath -> IO (Maybe Interface)
readInterface path =
  withFallback Nothing $
    decodeInterface <$> BS.readFile path >>= \case
      Right interface -> pure (Just interface)
      Left _ -> (shownInterface =<<) <$> showIface path

----------------------------------------------------------------------------
-- Decoding

-- | Decode an interface file, or say why it cannot be.
decodeInterface :: ByteString -> Either Text Interface
decodeInterface bytes = fst <$> runGet hiFile bytes 0

-- | How the interface files of one GHC series are laid out.
data Series = Series910 | Series912 | Series914
  deriving (Eq)

-- | An interface file, from its header as far as its fixities.
hiFile :: Get Interface
hiFile = do
  magic <- word32be
  unless
    (magic == 0x1face64)
    (failure ("not a 64-bit interface file: " <> tshow magic))
  version <- string
  series <- case take 3 version of
    "910" -> pure Series910
    "912" -> pure Series912
    "914" -> pure Series914
    _ -> failure ("unsupported interface version " <> T.pack version)
  _way <- string
  unless (series == Series914) fingerprint
  _extFields <- pointer series
  stringsAt <- pointer series
  namesAt <- pointer series
  unless (series == Series910) (() <$ pointer series)
  strings <- lookingAt stringsAt dictionary
  names <- lookingAt namesAt symbolTable
  let tables = Tables strings names (keyedNames series)
  payload series tables

-- | What follows the tables, as far as the fixities.
payload :: Series -> Tables -> Get Interface
payload series tables = do
  self <- moduleName tables
  _sigOf <- maybeOf (moduleName tables)
  _hscSource <- byte
  exports <- case series of
    Series914 -> do
      fingerprint
      skipLazy series
      _public <- pointer series
      exports <- withinLazy series (listOf (export tables))
      skipLazy series
      _ <- pointer series
      pure exports
    _ -> do
      replicateM_ 6 fingerprint
      _orphan <- byte
      _famInsts <- byte
      skipLazy series
      skipLazy series
      exports <- listOf (export tables)
      fingerprint
      _usedTH <- byte
      pure exports
  Interface self exports <$> listOf (fixity series tables)

-- | One entry of an export list.
export :: Tables -> Get InterfaceExport
export tables =
  byte >>= \case
    0 -> Avail <$> name tables
    _ -> AvailTC <$> name tables <*> listOf (name tables)

-- | One declared fixity.
fixity :: Series -> Tables -> Get (Namespace, OpName, Fixity)
fixity series tables = do
  (namespace, s) <- occName
  op <- OpName <$> fastString (tablesStrings tables) s
  when (series == Series910) sourceText
  precedence <- sleb
  direction <-
    byte >>= \case
      0 -> pure LeftAssoc
      1 -> pure RightAssoc
      _ -> pure NoAssoc
  pure (namespace, op, Fixity direction precedence)

-- | A reference to a name.
name :: Tables -> Get InterfaceName
name tables = do
  i <- uleb
  let w = fromIntegral i :: Word32
  case w .&. 0xC0000000 of
    0x00000000
      | inRange (bounds (tablesNames tables)) i -> do
          let (m, namespace, occ) = tablesNames tables ! i
          InterfaceName
            <$> fastString (tablesStrings tables) m
            <*> pure namespace
            <*> (OpName <$> fastString (tablesStrings tables) occ)
      | otherwise -> failure "name index out of range"
    0x80000000 -> pure (Map.findWithDefault Unneeded w (tablesKeyed tables))
    _ -> failure "unknown name tag"

-- | A module, as its name.
moduleName :: Tables -> Get Text
moduleName tables = do
  unit
  uleb >>= fastString (tablesStrings tables)

-- | The strings and names a file refers to by index.
data Tables = Tables
  { -- | The strings, by index.
    tablesStrings :: Array Int ByteString,
    -- | The names, by index, as 'symbolTable' reads them.
    tablesNames :: Array Int (Int, Namespace, Int),
    -- | The names the series writes as keys.
    tablesKeyed :: Map Word32 InterfaceName
  }

-- | The string table.
dictionary :: Get (Array Int ByteString)
dictionary = arrayOf (sleb >>= bytesOf)

-- | The name table, each name as the index of its module's name, its
-- namespace, and the index of its own.
symbolTable :: Get (Array Int (Int, Namespace, Int))
symbolTable = arrayOf entry
  where
    entry = do
      unit
      m <- uleb
      (namespace, occ) <- occName
      pure (m, namespace, occ)

-- | Look a string up by the index it is written as.
fastString :: Array Int ByteString -> Int -> Get Text
fastString strings i
  | inRange (bounds strings) i = pure (T.decodeUtf8Lenient (strings ! i))
  | otherwise = failure "string index out of range"

-- | The names a series writes as keys.
keyedNames :: Series -> Map Word32 InterfaceName
keyedNames = \case
  Series910 -> keyed910
  Series912 -> keyed912
  Series914 -> keyed914

-- | The names each series writes as keys, read out of its table once a
-- run.
keyed910, keyed912, keyed914 :: Map Word32 InterfaceName
keyed910 = keyed Ghc910.knownKeys
keyed912 = keyed Ghc912.knownKeys
keyed914 = keyed Ghc914.knownKeys

-- | Read a table of the names a series writes as keys.
keyed :: Text -> Map Word32 InterfaceName
keyed table =
  Map.fromList
    [ (0x80000000 .|. (fromIntegral (ord tag) `shiftL` 22) .|. index, named)
    | tag' : index' : space : written <- T.words <$> T.lines table,
      Just (tag, _) <- [T.uncons tag'],
      Right (index, _) <- [T.decimal index'],
      let namespace = tabled space,
      named <- case written of
        [n] -> [BuiltInSyntax namespace (OpName n)]
        [m, n] -> [InterfaceName m namespace (OpName n)]
        _ -> []
    ]

-- | The namespace a table writes as @t@ or @v@.
tabled :: Text -> Namespace
tabled space = if space == "t" then InTypes else InTerms

-- | A unit, which must be a real one: instantiated units come of Backpack.
unit :: Get ()
unit =
  byte >>= \case
    0 -> () <$ uleb
    2 -> pure ()
    _ -> failure "an instantiated unit"

-- | An 'OccName', as its namespace and the index of its string.
occName :: Get (Namespace, Int)
occName = do
  namespace <-
    byte >>= \case
      0 -> pure InTerms
      1 -> pure InTerms
      2 -> pure InTypes
      3 -> pure InTypes
      4 -> InTerms <$ uleb
      b -> failure ("unknown namespace " <> tshow b)
  s <- uleb
  pure (namespace, s)

-- | A pointer, as the absolute position it points to.
pointer :: Series -> Get Int
pointer = \case
  Series910 -> fromIntegral <$> word32be
  _ -> do
    here <- position
    offset <- word32be
    pure (here + fromIntegral offset)

-- | Pass over something written with @lazyPut@.
skipLazy :: Series -> Get ()
skipLazy series = pointer series >>= seek

-- | Read something written with @lazyPut@ and carry on after it.
withinLazy :: Series -> Get a -> Get a
withinLazy series get = do
  end <- pointer series
  a <- get
  seek end
  pure a

-- | A 'Fingerprint', which is two numbers.
fingerprint :: Get ()
fingerprint = () <$ uleb <* uleb

-- | A 'SourceText', which is a string where there is one.
sourceText :: Get ()
sourceText =
  byte >>= \case
    0 -> pure ()
    _ -> () <$ uleb

-- | A 'String', which is a list of characters.
string :: Get String
string = listOf (toEnum <$> uleb)

-- | A 'Maybe'.
maybeOf :: Get a -> Get (Maybe a)
maybeOf get =
  byte >>= \case
    0 -> pure Nothing
    _ -> Just <$> get

-- | A list, which is its length followed by its elements.
listOf :: Get a -> Get [a]
listOf get = do
  n <- sleb
  mapM (const get) [1 .. n]

-- | A list read into an array, indexed from zero.
arrayOf :: Get a -> Get (Array Int a)
arrayOf get = do
  n <- sleb
  listArray (0, n - 1) <$> mapM (const get) [1 .. n]
{-# INLINE arrayOf #-}

-- | Reading from a position in a byte string.
newtype Get a = Get{runGet :: ByteString -> Int -> Either Text (a, Int)}

instance Functor Get where
  fmap f (Get g) = Get $ \bs i -> case g bs i of
    Left e -> Left e
    Right (a, j) -> Right (f a, j)

instance Applicative Get where
  pure a = Get $ \_ i -> Right (a, i)
  Get f <*> Get g = Get $ \bs i -> case f bs i of
    Left e -> Left e
    Right (h, j) -> case g bs j of
      Left e -> Left e
      Right (a, k) -> Right (h a, k)

instance Monad Get where
  Get g >>= f = Get $ \bs i -> case g bs i of
    Left e -> Left e
    Right (a, j) -> runGet (f a) bs j

-- | Stop reading, and say why.
failure :: Text -> Get a
failure e = Get $ \_ _ -> Left e

-- | Where reading has got to.
position :: Get Int
position = Get $ \_ i -> Right (i, i)

-- | Carry on reading from a position.
seek :: Int -> Get ()
seek j = Get $ \bs _ ->
  if j < 0 || j > BS.length bs
    then Left "pointer out of range"
    else Right ((), j)

-- | Run something at a position and come back.
lookingAt :: Int -> Get a -> Get a
lookingAt j get = do
  here <- position
  seek j
  a <- get
  seek here
  pure a

-- | One byte.
byte :: Get Word8
byte = Get $ \bs i ->
  if i < BS.length bs
    then Right (BS.unsafeIndex bs i, i + 1)
    else Left "unexpected end of file"

-- | So many bytes, as they are.
bytesOf :: Int -> Get ByteString
bytesOf n = Get $ \bs i ->
  if n >= 0 && i + n <= BS.length bs
    then Right (BS.unsafeTake n (BS.unsafeDrop i bs), i + n)
    else Left "unexpected end of file"

-- | A 32-bit word, most significant byte first.
word32be :: Get Word32
word32be = do
  a <- byte
  b <- byte
  c <- byte
  d <- byte
  pure
    ( fromIntegral a `shiftL` 24
        .|. fromIntegral b `shiftL` 16
        .|. fromIntegral c `shiftL` 8
        .|. fromIntegral d
    )

-- | An unsigned LEB128 number.
uleb :: Get Int
uleb = go 0 0
  where
    go shift acc = do
      b <- byte
      let acc' = acc .|. (fromIntegral (b .&. 0x7f) `shiftL` shift)
      if testBit b 7 then go (shift + 7) acc' else pure acc'

-- | A signed LEB128 number.
sleb :: Get Int
sleb = go 0 0
  where
    go shift acc = do
      b <- byte
      let acc' = acc .|. (fromIntegral (b .&. 0x7f) `shiftL` shift)
          shift' = shift + 7
      if testBit b 7
        then go shift' acc'
        else pure (if testBit b 6 then acc' - (1 `shiftL` shift') else acc')

----------------------------------------------------------------------------
-- What ghc --show-iface prints

-- | What @ghc --show-iface@ prints for an interface file, with each name
-- annotated with its namespace.
showIface :: FilePath -> IO (Maybe Text)
showIface path = readProgramOutput "ghc" ["--show-iface", path, "-dppr-debug"]

-- | What 'showIface' printed, as decoding the file would give it.
shownInterface :: Text -> Maybe Interface
shownInterface out = do
  self <-
    listToMaybe
      [ m
      | l <- T.lines out,
        Just rest <- [T.stripPrefix "interface " l],
        m : _ <- [T.words rest]
      ]
  exports <- traverse exportEntries (sectionsNamed "exports:")
  pure
    Interface
      { interfaceModule = self,
        interfaceExports = concat exports,
        interfaceFixities =
          mapMaybe
            fixityEntry
            (concatMap (T.splitOn ",") (sectionsNamed "fixities"))
      }
  where
    sectionsNamed wanted =
      [body | (heading, body) <- sections out, heading == wanted]

-- | Split the output into sections.
sections :: Text -> [(Text, Text)]
sections out =
  [ (heading, T.unwords (opening : body))
  | (l, body) <- blocksOf (T.lines out),
    let (heading, opening) = T.breakOn " " l
  ]

-- | One entry of a @fixities@ line: @infixl 9 !{v}@ and the like.
fixityEntry :: Text -> Maybe (Namespace, OpName, Fixity)
fixityEntry entry = case T.words entry of
  direction : precedence : written@(_ : _) -> do
    d <- case direction of
      "infixl" -> Just LeftAssoc
      "infixr" -> Just RightAssoc
      "infix" -> Just NoAssoc
      _ -> Nothing
    p <- readPrecedence precedence
    let (op, rest) = T.break (== '{') (T.unwords written)
    namespace <- namespaceOf =<< T.stripSuffix "}" =<< T.stripPrefix "{" rest
    pure (namespace, OpName op, Fixity d p)
  _ -> Nothing

-- | The entries of an exports section, unless one cannot be read.
--
-- An entry with members in braces is a type or class, exported itself
-- unless a bar before the braces, as in @T|{...}@, says it is not.
exportEntries :: Text -> Maybe [InterfaceExport]
exportEntries text = case T.uncons (separated text) of
  Nothing -> Just []
  Just _ -> do
    (parent, rest) <- shownName (separated text)
    (entry, after) <- case T.uncons rest of
      Just ('{', inside) ->
        first (AvailTC parent . (parent :)) <$> members inside
      Just ('|', bar)
        | Just inside <- T.stripPrefix "{" bar ->
            first (AvailTC parent) <$> members inside
      _ -> Just (Avail parent, rest)
    (entry :) <$> exportEntries after
  where
    members t = case T.uncons (separated t) of
      Just ('}', after) -> Just ([], after)
      _ -> do
        (kid, rest) <- shownName (separated t)
        first (kid :) <$> members rest
    separated = T.dropWhile (== ' ')

-- | One name as 'showIface' prints it, and the text after it.
--
-- GHC 9.6 and older print a record field as its label with its selector in
-- braces and flags after them. A name printed bare, with no namespace, is
-- built-in syntax, such as @[]@ or @(,)@, whose members follow in braces
-- the way a field's selector does.
shownName :: Text -> Maybe (InterfaceName, Text)
shownName t = case T.uncons rest of
  Just ('{', inside)
    | (note, after) <- T.break (\c -> c == '{' || c == '}') inside,
      Just remaining <- T.stripPrefix "}" after -> do
        namespace <- namespaceOf note
        (m, op) <- moduleOf written
        pure (InterfaceName m namespace (OpName op), remaining)
    | T.take 1 written `elem` ["(", "["] -> Just (Unneeded, rest)
    | otherwise -> do
        (selector, after) <- shownName inside
        flagged <- T.stripPrefix "}" after
        case selector of
          InterfaceName m _ _ ->
            pure
              ( InterfaceName m InTerms (OpName written),
                T.dropWhile (\c -> c /= ' ' && c /= '}') flagged
              )
          _ -> Nothing
  _
    | T.null written -> Nothing
    | otherwise -> Just (Unneeded, rest)
  where
    (written, rest) = T.break (\c -> c == ' ' || c == '{' || c == '}') t

-- | The namespace an annotation such as @(w) tc 3c@ gives a name.
namespaceOf :: Text -> Maybe Namespace
namespaceOf note = case filter (not . T.isPrefixOf "(") (T.words note) of
  space : _
    | space == "v" || space == "d" || "fld" `T.isPrefixOf` space -> Just InTerms
    | space == "tc" -> Just InTypes
  _ -> Nothing

-- | Split a name into the module that declared it and the name itself.
moduleOf :: Text -> Maybe (Text, Text)
moduleOf = go []
  where
    go seen t = case component t of
      Just (c, rest) -> go (c : seen) rest
      Nothing
        | null seen -> Nothing
        | otherwise -> Just (T.intercalate "." (reverse seen), t)
    component t = do
      (c, _) <- T.uncons t
      if isUpper c
        then case T.break (== '.') t of
          (before, rest)
            | Just after <- T.stripPrefix "." rest,
              not (T.null before) ->
                Just (before, after)
          _ -> Nothing
        else Nothing

----------------------------------------------------------------------------
-- Primitive operations

-- | The names the module of primitive operations exports and the fixities
-- declared there, by the name each series gives that module, which has no
-- interface file to read them from.
primopExports :: Map Text (Set (Namespace, OpName), Fixities)
primopExports =
  Map.fromListWith
    (<>)
    [ ( m,
        ( Set.fromList
            [ (tabled space, OpName n)
            | [space, n] <- T.words <$> T.lines names
            ],
          Map.fromList [((InTerms, OpName op), f) | (op, f) <- declared]
        )
      )
    | (m, names, declared) <- [Ghc910.primops, Ghc912.primops, Ghc914.primops]
    ]
