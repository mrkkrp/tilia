-- | The configurations of a module written with CPP conditionals, and the
-- module each leaves with the directives and the lines of the branches not
-- taken blanked out.
--
-- A configuration gives a value to everything the conditions of input and
-- output ask about: whether a macro is defined, what a version or a number
-- is, or, for a condition this does not read, its truth. Both modules are
-- evaluated under it the way cpp evaluates them, so a formatter may
-- restructure its conditionals as long as every configuration comes out
-- the same. Macros are not expanded; a configuration of the input that does
-- not parse without them is not judged.
module Oracle.Cpp
  ( Directives,
    directivesOf,
    otherDirectives,
    Assignment,
    assignments,
    configurationText,
    configurationDefines,
    everyBranch,
  )
where

import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)
import Data.IntSet qualified as IntSet
import Data.List (nub, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | A module's lines, each read as code or a directive.
data Directives = Directives [Text] [Line]

data Line
  = Code
  | -- | A directive other than a conditional's, normalised, or the empty
    -- text for a line a backslash carried one on to.
    Other Text
  | If Cond
  | Elif Cond
  | Else
  | Endif

data Cond = And Cond Cond | Or Cond Cond | Not Cond | Atom Atom | Constant Bool

-- | What a condition asks about.
data Atom
  = Defined Text
  | Truthy Text
  | -- | @MIN_VERSION_package(a, b, c)@.
    AtLeast Text [Integer]
  | Compare Text Text Integer
  | Opaque Text
  deriving (Eq, Ord, Show)

-- | What a configuration gives a value to.
data Var
  = VDefined Text
  | VTruthy Text
  | VVersion Text
  | VNumber Text
  | VOpaque Text
  deriving (Eq, Ord, Show)

data Value = VBool Bool | VVersionValue (Maybe [Integer]) | VNumberValue Integer
  deriving (Eq, Ord, Show)

-- | A value for everything the conditions ask about.
type Assignment = Map Var Value

-- | Read a module's lines, or say why its conditionals do not nest.
directivesOf :: Text -> Either Text Directives
directivesOf text = do
  let ls = T.splitOn "\n" text
      lines' = classify ls
  balanced (0 :: Int) lines'
  pure (Directives ls lines')
  where
    balanced depth = \case
      [] | depth == 0 -> Right ()
      [] -> Left "a conditional is not closed"
      If _ : rest -> balanced (depth + 1) rest
      Elif _ : _ | depth == 0 -> Left "a stray #elif"
      Else : _ | depth == 0 -> Left "a stray #else"
      Endif : _ | depth == 0 -> Left "a stray #endif"
      Endif : rest -> balanced (depth - 1) rest
      _ : rest -> balanced depth rest

-- | The directives that are not part of a conditional, in order.
otherDirectives :: Directives -> [Text]
otherDirectives (Directives _ ls) = [d | Other d <- ls, d /= ""]

classify :: [Text] -> [Line]
classify = \case
  [] -> []
  l : rest -> case directive l of
    Nothing -> Code : classify rest
    Just (keyword, body) ->
      let (carried, after) = continued l rest
          whole = T.unwords (T.words (T.unwords (body : carried)))
          this = case keyword of
            "if" -> If (condition whole)
            "elif" -> Elif (condition whole)
            "ifdef" -> If (Atom (Defined (firstWord whole)))
            "ifndef" -> If (Not (Atom (Defined (firstWord whole))))
            "else" -> Else
            "endif" -> Endif
            _ -> Other ("#" <> keyword <> " " <> whole)
       in this : fmap (const (Other "")) carried <> classify after
  where
    continued l rest
      | "\\" `T.isSuffixOf` T.stripEnd l,
        c : more <- rest =
          let (cs, after) = continued c more in (c : cs, after)
      | otherwise = ([], rest)
    firstWord = T.takeWhile (\c -> isAlphaNum c || c == '_') . T.stripStart

-- | The keyword and the rest of a directive line.
directive :: Text -> Maybe (Text, Text)
directive l = case T.uncons (T.stripStart l) of
  Just ('#', body)
    | keyword <-
        T.takeWhile (\c -> c >= 'a' && c <= 'z' || c == '_') (T.stripStart body),
      keyword `elem` keywords ->
        Just (keyword, T.drop (T.length keyword) (T.stripStart body))
  _ -> Nothing
  where
    keywords =
      [ "if",
        "ifdef",
        "ifndef",
        "elif",
        "else",
        "endif",
        "define",
        "undef",
        "include",
        "include_next",
        "error",
        "warning",
        "line",
        "pragma",
        "ident"
      ]

----------------------------------------------------------------------------
-- Conditions

-- | Read a condition; what cannot be read is an atom of its own.
condition :: Text -> Cond
condition t = case orC (tokens (uncommented t)) of
  Just (c, []) -> c
  _ -> Atom (Opaque (T.unwords (T.words (uncommented t))))
  where
    uncommented s =
      let (before, after) = T.breakOn "/*" s
       in if T.null after
            then fst (T.breakOn "//" s)
            else
              before
                <> " "
                <> uncommented (T.drop 2 (snd (T.breakOn "*/" after)))

tokens :: Text -> [Text]
tokens s = case T.uncons s of
  Nothing -> []
  Just (c, rest)
    | isSpace c -> tokens rest
    | isAlpha c || c == '_' ->
        let (w, more) = T.span (\x -> isAlphaNum x || x == '_') s
         in w : tokens more
    | isDigit c ->
        let (w, more) = T.span isAlphaNum s in w : tokens more
    | Just op <- find2 -> op : tokens (T.drop 2 s)
    | otherwise -> T.singleton c : tokens rest
  where
    find2 = case T.take 2 s of
      two | two `elem` ["&&", "||", "==", "!=", "<=", ">="] -> Just two
      _ -> Nothing

type Parser a = [Text] -> Maybe (a, [Text])

orC :: Parser Cond
orC ts = do
  (a, rest) <- andC ts
  case rest of
    "||" : more -> do
      (b, rest') <- orC more
      pure (Or a b, rest')
    _ -> pure (a, rest)

andC :: Parser Cond
andC ts = do
  (a, rest) <- unary ts
  case rest of
    "&&" : more -> do
      (b, rest') <- andC more
      pure (And a b, rest')
    _ -> pure (a, rest)

unary :: Parser Cond
unary = \case
  "!" : rest -> do
    (c, rest') <- unary rest
    pure (Not c, rest')
  "(" : rest -> do
    (c, rest') <- orC rest
    case rest' of
      ")" : more -> pure (c, more)
      _ -> Nothing
  ts -> relation ts

data Term = TName Text | TNumber Integer | TCall Text [Text] | TDefined Text

relation :: Parser Cond
relation ts = do
  (a, rest) <- term ts
  case rest of
    op : more | op `elem` ["==", "!=", "<", "<=", ">", ">="] -> do
      (b, rest') <- term more
      atom <- case (a, b) of
        (TName x, TNumber n) -> Just (Compare x op n)
        (TNumber n, TName x) -> Just (Compare x (flipped op) n)
        _ -> Nothing
      pure (Atom atom, rest')
    _ -> do
      c <- case a of
        TDefined x -> Just (Atom (Defined x))
        TName x -> Just (Atom (Truthy x))
        TNumber n -> Just (Constant (n /= 0))
        TCall f args
          | Just p <- T.stripPrefix "MIN_VERSION_" f,
            Just v <- traverse number args ->
              Just (Atom (AtLeast p v))
          | otherwise ->
              Just (Atom (Opaque (f <> "(" <> T.intercalate "," args <> ")")))
      pure (c, rest)
  where
    flipped = \case
      "<" -> ">"
      ">" -> "<"
      "<=" -> ">="
      ">=" -> "<="
      op -> op

term :: Parser Term
term = \case
  "defined" : "(" : x : ")" : rest -> Just (TDefined x, rest)
  "defined" : x : rest -> Just (TDefined x, rest)
  f : "(" : rest
    | isName f -> do
        let (args, after) = break (== ")") rest
        case after of
          ")" : more -> Just (TCall f (filter (/= ",") args), more)
          _ -> Nothing
  x : rest
    | Just n <- number x -> Just (TNumber n, rest)
    | isName x -> Just (TName x, rest)
  _ -> Nothing
  where
    isName x = maybe False (\(c, _) -> isAlpha c || c == '_') (T.uncons x)

number :: Text -> Maybe Integer
number x = case T.span isDigit x of
  (ds, suffix)
    | not (T.null ds),
      T.all (`elem` ("uUlL" :: String)) suffix ->
        Just (read (T.unpack ds))
  _ -> Nothing

----------------------------------------------------------------------------
-- Configurations

atomsOf :: Directives -> [Atom]
atomsOf (Directives _ ls) = concatMap fromLine ls
  where
    fromLine = \case
      If c -> fromCond c
      Elif c -> fromCond c
      _ -> []
    fromCond = \case
      And a b -> fromCond a <> fromCond b
      Or a b -> fromCond a <> fromCond b
      Not a -> fromCond a
      Atom a -> [a]
      Constant _ -> []

varOf :: Atom -> Var
varOf = \case
  Defined x -> VDefined x
  Truthy x -> VTruthy x
  AtLeast p _ -> VVersion p
  Compare x _ _ -> VNumber x
  Opaque t -> VOpaque t

-- | The values worth giving a variable: each side of every threshold the
-- conditions compare it with.
candidates :: [Atom] -> Var -> [Value]
candidates atoms = \case
  VVersion p ->
    VVersionValue Nothing
      : fmap
        (VVersionValue . Just)
        (nub (sort [v | AtLeast q v <- atoms, q == p]))
  VNumber x ->
    fmap VNumberValue . nub . sort $
      concat [[n - 1, n, n + 1] | Compare y _ n <- atoms, y == x]
  _ -> [VBool False, VBool True]

-- | The configurations two modules are compared in: every combination of
-- values where there are at most @limit@, else every value of each
-- variable with all others at their highest, and with all at their lowest.
assignments :: Int -> Directives -> Directives -> [Assignment]
assignments limit a b
  | product options <= toInteger limit =
      fmap
        Map.fromList
        (traverse (\(v, vs) -> fmap (v,) vs) (Map.toList choices))
  | otherwise =
      Set.toList . Set.fromList $
        high
          : low
          : [ Map.insert v x base
            | base <- [high, low],
              (v, vs) <- Map.toList choices,
              x <- vs
            ]
  where
    atoms = nub (atomsOf a <> atomsOf b)
    vars = Set.toList (Set.fromList (fmap varOf atoms))
    choices = Map.fromList [(v, candidates atoms v) | v <- vars]
    options = fmap (toInteger . length) (Map.elems choices)
    high = Map.map maximum choices
    low = Map.map minimum choices

evaluate :: Assignment -> Cond -> Bool
evaluate env = \case
  And a b -> evaluate env a && evaluate env b
  Or a b -> evaluate env a || evaluate env b
  Not a -> not (evaluate env a)
  Constant x -> x
  Atom atom -> case (atom, Map.lookup (varOf atom) env) of
    (AtLeast _ t, Just (VVersionValue v)) -> maybe False (>= t) v
    (Compare _ op n, Just (VNumberValue v)) -> case op of
      "==" -> v == n
      "!=" -> v /= n
      "<" -> v < n
      "<=" -> v <= n
      ">" -> v > n
      _ -> v >= n
    (_, Just (VBool x)) -> x
    _ -> False

-- | The module a configuration leaves, with the same lines in the same
-- places.
configurationText :: Directives -> Assignment -> Text
configurationText (Directives ls kinds) env =
  textOf ls (IntSet.fromList (fmap fst (taken env kinds)))

-- | The module a configuration leaves with the @#define@ and @#undef@
-- lines of the branches it takes kept, for cpp to expand its macros, or
-- 'Nothing' where it takes none.
configurationDefines :: Directives -> Assignment -> Maybe Text
configurationDefines (Directives ls kinds) env
  | any snd kept = Just (textOf ls (IntSet.fromList (fmap fst kept)))
  | otherwise = Nothing
  where
    kept = taken env kinds

-- | The lines a configuration takes, each with whether it defines a macro:
-- the code of the branches it takes, and the @#define@ and @#undef@ lines
-- among them with the lines a backslash carries them on to.
taken :: Assignment -> [Line] -> [(Int, Bool)]
taken env kinds = go [] False (zip [0 ..] kinds)
  where
    go :: [(Bool, Bool)] -> Bool -> [(Int, Line)] -> [(Int, Bool)]
    go _ _ [] = []
    go open defining ((i, l) : rest) = case l of
      Code -> [(i, False) | all fst open] <> go open False rest
      Other d
        | d == "" ->
            [(i, True) | defining, all fst open] <> go open defining rest
        | "#define" `T.isPrefixOf` d || "#undef" `T.isPrefixOf` d ->
            [(i, True) | all fst open] <> go open True rest
        | otherwise -> go open False rest
      If c ->
        let v = evaluate env c in go ((v, v) : open) False rest
      Elif c -> case open of
        (_, done) : outer ->
          let v = not done && evaluate env c
           in go ((v, done || v) : outer) False rest
        [] -> go open False rest
      Else -> case open of
        (_, done) : outer -> go ((not done, True) : outer) False rest
        [] -> go open False rest
      Endif -> go (drop 1 open) False rest

-- | The module with every branch of every conditional kept and the
-- directives blanked, which is what its comments are read from.
everyBranch :: Directives -> Text
everyBranch (Directives ls kinds) =
  textOf ls (IntSet.fromList [i | (i, Code) <- zip [0 ..] kinds])

textOf :: [Text] -> IntSet.IntSet -> Text
textOf ls keep =
  T.intercalate
    "\n"
    [if IntSet.member i keep then l else "" | (i, l) <- zip [0 ..] ls]
