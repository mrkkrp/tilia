-- | Whether a formatted module kept its input's comments, as GHC's lexer
-- reads them: the same text, with delimiters, Haddock markers and
-- whitespace normalised, and in the same order below the imports.
module Oracle.Comments
  ( CommentReport (..),
    Comment (..),
    commentsOf,
    compareComments,
  )
where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Data.FastString (mkFastString)
import GHC.Driver.Session (DynFlags)
import GHC.Hs.DocString
  ( HsDocString (..),
    HsDocStringDecorator (..),
    renderHsDocString,
  )
import GHC.Parser.Lexer
  ( ParseResult (..),
    Token (..),
    lexTokenStream,
  )
import GHC.Types.SrcLoc

import Oracle.Flags (parserOpts)
import Oracle.Program (buffer)

-- | How the comments of a formatted module compare with its input's.
data CommentReport = CommentReport
  { crIn :: Int,
    crOut :: Int,
    -- | Comments of the input the output does not have.
    crLost :: [Text],
    -- | Comments of the output the input does not have.
    crGained :: [Text],
    -- | Comments below the imports that both have, but not in the same
    -- order: how many would have to move.
    crReordered :: Int
  }
  deriving (Show)

-- | A line of a comment as it is compared.
data Comment = Comment
  { -- | Does it stand above the end of the imports, where both formatters
    -- reorder?
    commentInHeader :: Bool,
    -- | Is it a Haddock?
    commentIsHaddock :: Bool,
    -- | Its text, normalised.
    commentText :: Text
  }

-- | The lines of a module's comments in order.
commentsOf :: DynFlags -> FilePath -> Text -> Either Text [Comment]
commentsOf df path t =
  case lexTokenStream (parserOpts df True True) (buffer t) start of
    PFailed _ -> Left "does not lex"
    POk _ tokens -> Right (marked tokens)
  where
    start = mkRealSrcLoc (mkFastString path) 1 1
    marked tokens =
      [ Comment (before boundary (getLoc tok)) (haddock (unLoc tok)) text
      | tok <- tokens,
        text <- normal (unLoc tok)
      ]
      where
        boundary = headerEnd tokens
    haddock = \case
      ITdocComment{} -> True
      _ -> False
    before boundary loc = case (srcSpanToRealSrcSpan loc, boundary) of
      (Just r, Just b) -> (srcSpanStartLine r, srcSpanStartCol r) < b
      _ -> False

-- | Where the stretch both formatters reorder ends: at the first token at
-- the left margin after the last import, or at the @module@ keyword of a
-- module with no imports.
headerEnd :: [Located Token] -> Maybe (Int, Int)
headerEnd tokens = case lastImport of
  Just rest ->
    case [ p
         | tok <- rest,
           not (isComment (unLoc tok)),
           Just p@(_, 1) <- [at tok]
         ] of
      p : _ -> Just p
      [] -> Just (maxBound, maxBound)
  Nothing -> case [p | tok <- code, ITmodule <- [unLoc tok], Just p <- [at tok]] of
    p : _ -> Just p
    [] -> Nothing
  where
    code = filter (not . isComment . unLoc) tokens
    lastImport =
      foldl'
        ( \found (prev, rest) -> case rest of
            tok : after
              | ITimport <- unLoc tok, not (isForeign prev) -> Just after
            _ -> found
        )
        Nothing
        (zip (Nothing : fmap (Just . unLoc) code) (suffixes code))
    isForeign = \case
      Just ITforeign -> True
      _ -> False
    suffixes xs = case xs of
      [] -> []
      _ : rest -> xs : suffixes rest
    at tok =
      (\r -> (srcSpanStartLine r, srcSpanStartCol r))
        <$> srcSpanToRealSrcSpan (getLoc tok)

isComment :: Token -> Bool
isComment = \case
  ITlineComment{} -> True
  ITblockComment{} -> True
  ITdocComment{} -> True
  _ -> False

-- | The lines of a comment's text with its delimiters, runs of whitespace
-- and empty lines normalised away, so that a comment written as a block
-- and as lines of @--@ read the same; an empty list for a token that is
-- not a comment. A Haddock's first line starts with its marker, @|@ for
-- both @|@ and @^@, as does a line a formatter escaped a marker on with a
-- backslash so that GHC would not read it as one. A line comment of
-- three dashes or more alone reads as @---@, and an empty one as nothing,
-- like an empty line of a Haddock.
--
-- The lexer reads a pragma it does not act on as a block comment. The
-- header's pragmas are compared as the flags they put in force, so they
-- are left out; any other keeps its keyword, in capitals.
normal :: Token -> [Text]
normal = fmap tight . lines'
  where
    -- A leading @^@ is a marker as much as a @|@, and the space after a
    -- leading marker is the writer's choice.
    tight t = case T.span (`elem` ("|*" :: String)) (caret t) of
      (marks, rest) | not (T.null marks) -> marks <> T.stripStart rest
      (_, rest) -> rest
    caret t = case T.uncons t of
      Just ('^', rest) -> T.cons '|' rest
      _ -> t

lines' :: Token -> [Text]
lines' = \case
  ITlineComment s _ ->
    case squash (unescaped (T.dropWhile (== '-') (T.pack s))) of
      "" -> ["---" | T.length (T.strip (T.pack s)) > 2]
      t -> [t]
  ITblockComment s _
    | Just body <- T.stripPrefix "{-#" (T.pack s) >>= T.stripSuffix "#-}" ->
        case T.words body of
          keyword : rest
            | T.toUpper keyword `elem` header -> []
            | otherwise -> [T.unwords ("#" : T.toUpper keyword : rest)]
          [] -> ["#"]
    | otherwise -> nonEmpty (T.lines (unescaped (unbraced (T.pack s))))
  ITdocComment d _ -> case T.lines (T.pack (renderHsDocString d)) of
    [] -> [T.strip (marker d)]
    l : ls -> nonEmpty (squash (marker d <> l) : ls)
  _ -> []
  where
    header =
      ["LANGUAGE", "OPTIONS_GHC", "OPTIONS", "OPTIONS_HADDOCK", "INCLUDE"]
    squash = T.unwords . T.words
    nonEmpty = filter (not . T.null) . fmap squash
    unbraced t = maybe t id (T.stripPrefix "{-" t >>= T.stripSuffix "-}")
    unescaped t = case T.unpack (T.take 2 (T.stripStart t)) of
      ['\\', c]
        | c `elem` ("|^" :: String) -> "|" <> T.drop 2 (T.stripStart t)
        | c `elem` ("*$" :: String) -> T.drop 1 (T.stripStart t)
      _ -> t
    marker = \case
      MultiLineDocString dec _ -> decorated dec
      NestedDocString dec _ -> decorated dec
      GeneratedDocString _ -> "|"
    decorated = \case
      HsDocStringNamed n -> "$" <> T.pack n
      HsDocStringGroup k -> T.replicate k "*"
      _ -> "|"

-- | Compare the comments of a module as written and as formatted: which
-- are lost and gained, in the order they were written, and how many below
-- the imports changed places. The k-th line of a text in one stands for
-- the k-th in the other. Ordinary comments are ordered among themselves
-- and Haddocks among themselves, by what they were as written: where a
-- Haddock goes is up to what it documents, which the comparison of the
-- programs checks.
compareComments :: [Comment] -> [Comment] -> CommentReport
compareComments before after =
  CommentReport
    { crIn = length before,
      crOut = length after,
      crLost = missingFrom (bag texts') texts,
      crGained = missingFrom (bag texts) texts',
      crReordered = moved False + moved True
    }
  where
    texts = fmap commentText before
    texts' = fmap commentText after
    missingFrom = \cases
      _ [] -> []
      other (t : ts) -> case Map.lookup t other of
        Just n | n > 0 -> missingFrom (Map.insert t (n - 1) other) ts
        _ -> t : missingFrom other ts
    placed =
      Map.fromList
        [ (key, i)
        | (i, key, c) <- zip3 [0 :: Int ..] (occurrences texts') after,
          not (commentInHeader c)
        ]
    moved haddock =
      let ps =
            [ p
            | (key, c) <- zip (occurrences texts) before,
              not (commentInHeader c),
              commentIsHaddock c == haddock,
              Just p <- [Map.lookup key placed]
            ]
       in length ps - lis ps

-- | Each text with how many times it came before.
occurrences :: [Text] -> [(Text, Int)]
occurrences =
  reverse
    . snd
    . foldl'
      ( \(seen, acc) t ->
          let k = Map.findWithDefault (0 :: Int) t seen
           in (Map.insert t (k + 1) seen, (t, k) : acc)
      )
      (Map.empty, [])

bag :: [Text] -> Map.Map Text Int
bag = foldl' (\m t -> Map.insertWith (+) t 1 m) Map.empty

-- | The length of the longest strictly increasing subsequence.
lis :: [Int] -> Int
lis = Set.size . foldl' step Set.empty
  where
    step piles x = case Set.lookupGE x piles of
      Just y -> Set.insert x (Set.delete y piles)
      Nothing -> Set.insert x piles
