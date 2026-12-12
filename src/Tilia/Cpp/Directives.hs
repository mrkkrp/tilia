{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A module's conditionals, and the configurations they split it into.
module Tilia.Cpp.Directives
  ( -- * Reading a module
    blankCpp,
    withIncluded,
    includes,
    withoutRuledOut,
    withoutOpaque,
    opaqueDirectives,

    -- * Splitting
    Split (..),
    splitOn,
    sameGuard,
    Varied (..),
    untouched,
    branchLeaves,
    coveringLeaves,
    implied,
    possibleBranches,
    correspondingBranches,
    ruledOutBranch,
    unconditionalErrors,
    Assignment,
    split,
    countLeaves,
    answeredLeaves,
    answeredLinearLeaves,

    -- * Conditionals
    readConditionals,
    scanConditionals,
    GroupSpec (..),
    gsOwnLines,
    gsCount,
    nestedIn,
    allGroups,
    blankingFor,
    droppedFor,
  )
where

import Data.Choice (Choice, fromBool, isTrue)
import Data.List (isSuffixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

import Tilia.Cpp.Error (CppError (..), Malformation (..))
import Tilia.Cpp.Expansion
  ( Directive (..),
    blanking,
    conditionalKeywords,
    continuesGroup,
    cppExpansion,
    definedMacros,
    directives,
    macroLines,
    opaqueKeywords,
    opensGroup,
  )
import Tilia.Cpp.Macros (Guard (..), Macros, guardHolds, guardOf, impliedBy)
import Tilia.Doc (Conditional (..))
import Tilia.Source.Lines (blankAt, linesOf)
import Tilia.Span (Span, spanEndLine, spanStartLine)

----------------------------------------------------------------------------
-- Reading a module

-- | Blank out the directive lines and the macro lines, keeping every
-- branch.
blankCpp :: Text -> Text
blankCpp source =
  withoutDirectives
    (directives source)
    (macroLines (definedMacros source) source)
    source

-- | A module with each @#include@ of a Haskell file that cpp finds next to
-- the file including it replaced by what that file holds, and whether it
-- leaves any other @#include@ as it is written.
--
-- Only a name ending in @.hs@ is taken for Haskell: a header may hold C
-- comments, which cpp takes out and the parser does not.
withIncluded ::
  Monad m =>
  -- | The file a name stands for next to the file given, as a path that is
  -- one for each file, and what it holds, where there is one.
  (FilePath -> FilePath -> m (Maybe (FilePath, Text))) ->
  -- | Where the module is, as the first argument takes it.
  FilePath ->
  -- | The module.
  Text ->
  m (Text, Choice "includesUnread")
withIncluded nextTo = go []
  where
    go above path text =
      case includes text of
        [] -> pure (text, fromBool False)
        ds -> do
          found <- traverse (included (path : above) path) ds
          pure
            ( case [(d, t) | (d, Just (t, _)) <- zip ds found] of
                [] -> text
                files -> T.unlines (foldr place (T.lines text) files),
              fromBool (any (maybe True (isTrue . snd)) found)
            )
    included above path d = case quotedName d of
      Just name
        | ".hs" `isSuffixOf` name ->
            nextTo path name >>= \case
              Just (file, t)
                | file `notElem` above -> Just <$> go above file t
              _ -> pure Nothing
      _ -> pure Nothing
    quotedName d = do
      rest <-
        T.stripPrefix "\"" . T.stripStart
          =<< T.stripPrefix "include" (dText d)
      case T.breakOn "\"" rest of
        (name, closing) | not (T.null closing) -> Just (T.unpack name)
        _ -> Nothing
    place (d, t) ls =
      take (dLine d - 1) ls <> T.lines t <> drop (dLastLine d) ls

-- | Every @#include@ in a module.
includes :: Text -> [Directive]
includes text = [d | d <- directives text, dKeyword d == "include"]

-- | Blank out every branch the macros rule out, and the conditionals that
-- ask about them.
withoutRuledOut :: Macros -> Text -> Text
withoutRuledOut macros source = case scanConditionals source of
  Nothing -> source
  Just forest ->
    blanking
      [ range
      | gs <- allGroups forest,
        Just taken <- [branchTaken macros gs],
        range <- blankingFor gs taken
      ]
      source

-- | Which branch of a conditional the macros settle on.
branchTaken :: Macros -> GroupSpec -> Maybe Int
branchTaken macros gs =
  case branchesFor (guardHolds macros . guardText) gs of
    [i] -> Just i
    _ -> Nothing

-- | The directives that do not introduce configurations.
opaqueDirectives :: Text -> [Directive]
opaqueDirectives = filter ((`elem` opaqueKeywords) . dKeyword) . directives

-- | A configuration of a module with its opaque directives and the
-- module's macro lines blanked out.
withoutOpaque ::
  -- | The module's macro lines, as 'macroLines' reads them from the whole
  -- module.
  [(Int, Text)] ->
  -- | The configuration.
  Text ->
  Text
withoutOpaque macros source =
  withoutDirectives (opaqueDirectives source) macros source

-- | A text with these directives and macro lines blanked out.
withoutDirectives ::
  -- | The directives.
  [Directive] ->
  -- | The macro lines.
  [(Int, Text)] ->
  -- | The text.
  Text ->
  Text
withoutDirectives ds macros =
  blanking ([(dLine d, dLastLine d) | d <- ds] <> [(n, n) | (n, _) <- macros])

----------------------------------------------------------------------------
-- Splitting

-- | What one conditional splits a module into.
data Split = Split
  { -- | The directives: the @#if@ of the group, and then one per @#elif@.
    splitGuards :: [Guard],
    -- | One module text per branch, in the same order as the directives,
    -- and then one more for the @#else@.
    splitTexts :: [Text],
    -- | What each of those branches leaves out, in the same order.
    splitDropped :: [[(Int, Int)]],
    -- | From each tied group's @#if@ to its @#endif@, inclusive.
    splitWholes :: Varied,
    -- | Each tied group as its author wrote it, in the same order.
    splitConditionals :: [Conditional]
  }
  deriving (Eq, Show)

-- | Split a module on one of its conditionals, and on every other one
-- written behind the same directives.
splitOn ::
  -- | The conditional.
  GroupSpec ->
  -- | The module's conditionals.
  [GroupSpec] ->
  -- | The module.
  Text ->
  Split
splitOn gs forest source =
  Split
    { splitGuards = gsGuards gs,
      splitTexts =
        [ blanking (concatMap (`blankingFor` i) tied) source
        | i <- [0 .. gsCount gs - 1]
        ],
      splitDropped =
        [concatMap (`droppedFor` i) tied | i <- [0 .. gsCount gs - 1]],
      splitWholes = Varied (fmap gsWhole tied),
      splitConditionals = fmap gsConditional tied
    }
  where
    tied = sameGuard gs forest

-- | Every group in a module written behind the same directives as this one.
sameGuard :: GroupSpec -> [GroupSpec] -> [GroupSpec]
sameGuard gs forest = [g | g <- allGroups forest, gsGuards g == gsGuards gs]

-- | The lines one conditional could have printed differently.
newtype Varied = Varied{variedLines :: [(Int, Int)]}
  deriving (Eq, Show)

-- | Was this region printed from lines the conditional left alone?
untouched :: Varied -> Span -> Bool
untouched (Varied ranges) s = not (any reaches ranges)
  where
    reaches (from, to) = spanStartLine s <= to && from <= spanEndLine s

-- | One configuration for every branch of every conditional, and no more.
branchLeaves ::
  -- | What to make of a configuration for the parser.
  (Text -> Text) ->
  -- | The module.
  Text ->
  Either CppError [Text]
branchLeaves readable source = do
  forest <- readConditionals source
  pure (leavesOf readable forest (branchAssignments forest) source)

-- | Configurations enough for every branch of every conditional to be taken
-- in one of them: the @k@-th takes the @k@-th branch of each, or its last
-- where it has fewer, and a branch none of those takes is taken as in
-- 'branchLeaves'.
coveringLeaves ::
  -- | What to make of a configuration for the parser.
  (Text -> Text) ->
  -- | The module.
  Text ->
  Either CppError [Text]
coveringLeaves readable source = do
  forest <- readConditionals source
  let groups = allGroups forest
      broad =
        [ (a, leaf)
        | k <- [0 .. maximum (1 : fmap gsCount groups) - 1],
          let a =
                Map.fromList
                  [(gsGuards gs, min k (gsCount gs - 1)) | gs <- groups],
          possible forest a,
          let leaf = configurationOf forest a source,
          null (unconditionalErrors leaf)
        ]
      taken = Set.fromList (concatMap (reachedBy forest . fst) broad)
      rest =
        [ a
        | a <- branchAssignments forest,
          any (`Set.notMember` taken) (reachedBy forest (completed forest a))
        ]
  pure
    ( fmap (readable . snd) broad
        <> leavesOf readable forest rest source
    )

-- | The distinct configurations of a module that the assignments select and
-- the preprocessor could produce, leaving out those that end in @#error@.
leavesOf ::
  -- | What to make of a configuration for the parser.
  (Text -> Text) ->
  -- | The module's conditionals.
  [GroupSpec] ->
  -- | The assignments.
  [Assignment] ->
  -- | The module.
  Text ->
  [Text]
leavesOf readable forest assignments source =
  [ readable leaf
  | leaf <-
      distinct
        [ configurationOf forest a source
        | a <- assignments,
          possible forest (completed forest a)
        ],
    null (unconditionalErrors leaf)
  ]
  where
    distinct = Map.elems . Map.fromList . fmap (\t -> (t, t))

-- | The empty assignment, and then one for every branch of every
-- conditional, which reaches the conditional and takes the branch.
branchAssignments :: [GroupSpec] -> [Assignment]
branchAssignments forest =
  Map.empty
    : [ Map.insert (gsGuards gs) i asked
      | (asked, gs) <- reachable Map.empty forest,
        i <- [0 .. gsCount gs - 1]
      ]
  where
    reachable asked gss =
      concat
        [ (asked, gs)
            : concat
              [ reachable (Map.insert (gsGuards gs) i asked) nested
              | (i, nested) <- zip [0 ..] (gsNested gs)
              ]
        | gs <- gss
        ]

-- | The configuration of a module an assignment selects, a conditional it
-- does not mention taking the branch the assignment settles it on, or else
-- its first.
configurationOf :: [GroupSpec] -> Assignment -> Text -> Text
configurationOf forest assignment =
  blanking
    [ r
    | gs <- allGroups forest,
      r <- blankingFor gs (Map.findWithDefault 0 (gsGuards gs) answers)
    ]
  where
    answers = completed forest assignment

-- | Answer every conditional a configuration reaches that an assignment
-- does not mention with the branch the answers settle it on, or else with
-- its first.
completed :: [GroupSpec] -> Assignment -> Assignment
completed forest assignment = foldl' visit assignment forest
  where
    visit asked gs =
      let i = fromMaybe settled (Map.lookup (gsGuards gs) asked)
          settled = case implied (Map.toList asked) of
            Just known | [k] <- possibleBranches known gs -> k
            _ -> 0
       in foldl' visit (Map.insert (gsGuards gs) i asked) (nestedIn gs i)

-- | The answers an assignment gives the conditionals a configuration
-- reaches.
reachedBy :: [GroupSpec] -> Assignment -> [([Guard], Int)]
reachedBy forest assignment = concatMap reach forest
  where
    reach gs =
      let i = Map.findWithDefault 0 (gsGuards gs) assignment
       in (gsGuards gs, i) : concatMap reach (nestedIn gs i)

-- | Is there a definition of the macros that answers the conditionals a
-- configuration reaches as an assignment does?
possible :: [GroupSpec] -> Assignment -> Bool
possible forest = isJust . implied . reachedBy forest

-- | What answering these questions as given implies about the macros, or
-- 'Nothing' where no definition of the macros answers them so.
implied :: [([Guard], Int)] -> Maybe Macros
implied answers
  | and [settledGuard known g /= Just (not h) | (g, h) <- said] = Just known
  | otherwise = Nothing
  where
    said = concat [zip gs (replicate i False <> [True]) | (gs, i) <- answers]
    known = foldMap (\(g, h) -> impliedBy h (guardText g)) said

-- | The branches of a conditional that what is known about the macros does
-- not rule out, one where it settles the conditional.
--
-- An @#if 0@ is how code is put aside, and is formatted as though it asked
-- something.
possibleBranches :: Macros -> GroupSpec -> [Int]
possibleBranches known = branchesFor (settledGuard known)

-- | The branches of a conditional that may be taken, given which of its
-- guards hold where that is settled, one where it is settled.
branchesFor :: (Guard -> Maybe Bool) -> GroupSpec -> [Int]
branchesFor holds = go 0 . gsGuards
  where
    go i = \case
      [] -> [i]
      g : rest -> case holds g of
        Just True -> [i]
        Just False -> go (i + 1) rest
        Nothing -> i : go (i + 1) rest

-- | Does a guard hold, where what is known settles it and the guard does
-- not settle itself?
settledGuard ::
  -- | What is known about the macros.
  Macros ->
  -- | The guard.
  Guard ->
  Maybe Bool
settledGuard known (Guard written _) = case guardHolds mempty written of
  Just _ -> Nothing
  Nothing -> guardHolds known written

-- | The line of the first directive whose branch holds something although
-- a conditional around it, asking the same question, rules that branch out.
ruledOutBranch :: Text -> Maybe Int
ruledOutBranch source = do
  forest <- scanConditionals source
  listToMaybe (go Map.empty forest)
  where
    written = linesOf source
    go asked forest =
      concat
        [ [ opening
          | Just j <- [Map.lookup (gsGuards gs) asked],
            (i, opening, (from, to)) <-
              zip3 [0 :: Int ..] (gsOwnLines gs) (gsBranches gs),
            i /= j,
            not (all (`blankAt` written) [from .. to])
          ]
            <> concat
              [ go (Map.insert (gsGuards gs) i asked) nested
              | (i, nested) <- zip [0 ..] (gsNested gs)
              ]
        | gs <- forest
        ]

-- | Each configuration either module has, as cpp hands the one and the
-- other to GHC in it, with 'Nothing' where an @#error@ rules it out.
correspondingBranches ::
  -- | Before.
  Text ->
  -- | After.
  Text ->
  Either CppError [(Maybe Text, Maybe Text)]
correspondingBranches before after = do
  left <- readConditionals before
  right <- readConditionals after
  let forest = left <> right
      choices =
        Map.keys . Map.fromList $
          [ (answers, ())
          | a <- branchAssignments left <> branchAssignments right,
            let answers = completed forest a,
            possible forest answers
          ]
  pure [(reading before left a, reading after right a) | a <- choices]
  where
    reading source forest assignment =
      let selected = configurationOf forest assignment source
       in if null (unconditionalErrors selected)
            then Just (cppExpansion selected)
            else Nothing

-- | An unconditional @#error@ means this configuration has no Haskell
-- program to parse. Conditional errors are only considered after choosing a
-- branch.
unconditionalErrors :: Text -> [Directive]
unconditionalErrors source =
  [ d
  | d <- opaqueDirectives source,
    dKeyword d == "error",
    not (any (encloses (dLine d)) groups)
  ]
  where
    groups =
      [ gsWhole g
      | forest <- maybeToList (scanConditionals source),
        g <- allGroups forest
      ]
    encloses n (from, to) = from < n && n < to

-- | Which branch every question was answered with to reach a configuration.
type Assignment = Map [Guard] Int

-- | Split a module on its first outermost conditional, and on every other
-- one written behind the same directives, wherever in the module it sits.
split :: Text -> Maybe Split
split source = do
  forest <- scanConditionals source
  gs <- listToMaybe forest
  pure (splitOn gs forest source)

-- | How many configurations a module has, without building any of them,
-- and so counting those no definition of the macros gives.
countLeaves :: Text -> Either CppError Integer
countLeaves source = do
  forest <- readConditionals source
  pure (sum [across answers forest | answers <- combinations (afforded forest)])
  where
    across answers = product . fmap (one answers)
    one answers gs = case lookup (gsGuards gs) answers of
      Just i -> across answers (nestedIn gs i)
      Nothing ->
        sum [across answers (nestedIn gs i) | i <- [0 .. gsCount gs - 1]]
    combinations = traverse (\(g, k) -> [(g, i) | i <- [0 .. k - 1]])
    afforded forest = go 1 (repeated forest)
      where
        go _ [] = []
        go n ((g, k) : rest)
          | n * toInteger k <= guardsToTie = (g, k) : go (n * toInteger k) rest
          | otherwise = []

-- | The guards a module asks more than once, and how many answers each has.
repeated :: [GroupSpec] -> [([Guard], Int)]
repeated forest = distinct Map.empty [q | q@(g, _) <- asked forest, twice g]
  where
    asked gss =
      concat
        [(gsGuards gs, gsCount gs) : asked (concat (gsNested gs)) | gs <- gss]
    times = Map.fromListWith (+) [(g, 1 :: Int) | (g, _) <- asked forest]
    twice g = Map.findWithDefault 0 g times >= 2

    distinct _ [] = []
    distinct seen (q@(g, _) : rest)
      | Map.member g seen = distinct seen rest
      | otherwise = q : distinct (Map.insert g () seen) rest

-- | How many combinations of answers 'countLeaves' will enumerate.
guardsToTie :: Integer
guardsToTie = 4096

-- | Every configuration some definition of the macros gives, as cpp hands
-- it to GHC, and the answers that reach it.
answeredLeaves :: Text -> Either CppError [(Assignment, Text)]
answeredLeaves =
  fmap (filter (isJust . implied . Map.toList . fst)) . go Map.empty
  where
    go answers source = case split source of
      Nothing -> answeredLeaf answers source
      Just c ->
        concat
          <$> traverse
            (\(i, t) -> go (Map.insert (splitGuards c) i answers) t)
            (zip [0 ..] (splitTexts c))

-- | Configurations enough for each branch of each conditional to be taken
-- in one of them, as cpp hands them to GHC, and the answers that reach
-- each: the first branch of a conditional is followed through, and every
-- other one with each conditional still to answer taking its first branch.
answeredLinearLeaves :: Text -> Either CppError [(Assignment, Text)]
answeredLinearLeaves =
  fmap (filter (isJust . implied . Map.toList . fst)) . go Map.empty
  where
    go answers source = case split source of
      Nothing -> answeredLeaf answers source
      Just c -> case zip [0 ..] (splitTexts c) of
        [] -> Right []
        (i, first) : rest ->
          (<>)
            <$> go (Map.insert (splitGuards c) i answers) first
            <*> (concat <$> traverse (held answers (splitGuards c)) rest)
      where
        held before gs (i, t) = answeredBaseline (Map.insert gs i before) t

-- | The configuration in which every question still to be asked takes its
-- first branch, and the answers that give it, unless it aborts with
-- @#error@.
answeredBaseline ::
  -- | The answers given so far.
  Assignment ->
  -- | What they leave of the module.
  Text ->
  Either CppError [(Assignment, Text)]
answeredBaseline answers source = case split source of
  Nothing -> answeredLeaf answers source
  Just c -> case splitTexts c of
    [] -> Right [(answers, source)]
    t : _ -> answeredBaseline (Map.insert (splitGuards c) 0 answers) t

-- | A module with every conditional answered, as cpp hands it to GHC, and
-- the answers that reach it, unless it aborts with @#error@.
answeredLeaf ::
  -- | The answers that reach it.
  Assignment ->
  -- | The module, with every conditional answered.
  Text ->
  Either CppError [(Assignment, Text)]
answeredLeaf answers source
  | null (unconditionalErrors source) =
      [(answers, cppExpansion source)] <$ readConditionals source
  | otherwise = Right []

----------------------------------------------------------------------------
-- Conditionals

-- | A module's conditionals, each with the ones inside its branches, or why
-- they do not make sense.
readConditionals :: Text -> Either CppError [GroupSpec]
readConditionals =
  go [] [] . filter ((`elem` conditionalKeywords) . dKeyword) . directives
  where
    -- The groups finished where the reading is, last first, and the
    -- conditionals open around it, innermost first.
    go done open = \case
      [] -> case open of
        [] -> Right (reverse done)
        o : _ ->
          Left
            ( MalformedConditional
                (dLine (oOpener o))
                (dKeyword (oOpener o))
                NeverClosed
            )
      d : ds
        | dKeyword d `elem` opensGroup -> go [] (Open d [] [] done : open) ds
        | dKeyword d `elem` continuesGroup -> case open of
            [] -> malformed NothingOpen
            o : rest
              | any ((== "else") . dKeyword) (take 1 (oLater o)) ->
                  malformed AfterElse
              | otherwise ->
                  go
                    []
                    ( o
                        { oLater = d : oLater o,
                          oEarlier = reverse done : oEarlier o
                        }
                        : rest
                    )
                    ds
        | otherwise -> case open of
            [] -> malformed NothingOpen
            o : rest ->
              let gs =
                    groupSpec
                      (oOpener o)
                      (reverse (oLater o))
                      d
                      (reverse (reverse done : oEarlier o))
               in go (gs : oBefore o) rest ds
        where
          malformed = Left . MalformedConditional (dLine d) (dKeyword d)

-- | A conditional still open as the directives are read.
data Open = Open
  { -- | The directive that opened it.
    oOpener :: Directive,
    -- | The directives that continued it, last first.
    oLater :: [Directive],
    -- | The groups inside each of its branches read so far, last first.
    oEarlier :: [[GroupSpec]],
    -- | The groups before it where it is, last first.
    oBefore :: [GroupSpec]
  }

-- | A module's conditionals, or 'Nothing' if they do not make sense.
scanConditionals :: Text -> Maybe [GroupSpec]
scanConditionals = either (const Nothing) Just . readConditionals

-- | One conditional group, read off the directives that make it up.
data GroupSpec = GroupSpec
  { -- | The guards of its @#if@ and of each @#elif@, in order.
    gsGuards :: [Guard],
    -- | Whether it has an @#else@.
    gsHasElse :: Bool,
    -- | The group as its author wrote it.
    gsConditional :: Conditional,
    -- | The lines each of its directives is written on, the @#if@ first and
    -- the @#endif@ last.
    gsOwnRanges :: [(Int, Int)],
    -- | The lines between each of its directives and the next, one range
    -- per branch.
    gsBranches :: [(Int, Int)],
    -- | The lines from its @#if@ to its @#endif@, inclusive.
    gsWhole :: (Int, Int),
    -- | The groups inside each of its branches.
    gsNested :: [[GroupSpec]]
  }

-- | Read a group off its directives.
groupSpec ::
  -- | The directive opening it.
  Directive ->
  -- | The ones continuing it.
  [Directive] ->
  -- | The one closing it.
  Directive ->
  -- | The groups inside each of its branches.
  [[GroupSpec]] ->
  GroupSpec
groupSpec opener later end nested =
  GroupSpec
    { gsGuards = guards,
      gsHasElse = any ((== "else") . dKeyword) later,
      gsConditional =
        Conditional
          { conditionalLines = fmap dLine group,
            conditionalGuards = fmap guardText guards,
            conditionalElse =
              foldMap afterKeyword (filter ((== "else") . dKeyword) later),
            conditionalEndif = afterKeyword end
          },
      gsOwnRanges = [(dLine d, dLastLine d) | d <- group],
      gsBranches =
        [(dLastLine a + 1, dLine b - 1) | (a, b) <- zip group (drop 1 group)],
      gsWhole = (dLine opener, dLastLine end),
      gsNested = nested
    }
  where
    group = opener : later <> [end]
    guards = [guardOf (dText d) | d <- opener : later, dKeyword d /= "else"]
    afterKeyword d = T.drop (T.length (dKeyword d)) (dText d)

-- | The lines of a group's directives, the @#if@ first and the @#endif@ last.
gsOwnLines :: GroupSpec -> [Int]
gsOwnLines = conditionalLines . gsConditional

-- | How many configurations a group has: one per condition, and one more
-- for when none of them holds.
gsCount :: GroupSpec -> Int
gsCount gs = length (gsGuards gs) + 1

-- | The groups inside the branch configuration @i@ of a group takes.
nestedIn :: GroupSpec -> Int -> [GroupSpec]
nestedIn gs i = concat (take 1 (drop i (gsNested gs)))

-- | Every conditional in a module, outermost first.
allGroups :: [GroupSpec] -> [GroupSpec]
allGroups =
  concat . takeWhile (not . null) . iterate (concatMap (concat . gsNested))

-- | The lines to blank so that configuration @i@ of a group is what is left.
--
-- The branches this configuration does not take, and the directives
-- themselves: a directive belongs to no configuration, which is the whole of
-- what separates this from 'droppedFor'.
blankingFor :: GroupSpec -> Int -> [(Int, Int)]
blankingFor gs i = droppedFor gs i <> gsOwnRanges gs

-- | The lines a configuration of a group is not including.
droppedFor :: GroupSpec -> Int -> [(Int, Int)]
droppedFor gs i
  | i < length (gsGuards gs) || gsHasElse gs =
      [r | (k, r) <- zip [0 :: Int ..] (gsBranches gs), k /= i]
  | otherwise = gsBranches gs
