-- | Determine the placement of each 'Comment'.
module Tilia.Comments.Place
  ( Position (..),
    Alignment (..),
    CommentPlacement (..),
    commentPlacement,
    Placements,
    placeComments,
    claimPlaced,
    claimOwnLines,
    claimAround,
    placedBefore,
    unclaimedByEither,
    unplaced,
    nothingPlaced,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.IntMap.Strict qualified as IntMap
import Data.List (minimumBy, partition, sortOn)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Ord (Down (..), comparing)
import Data.Set (Set)
import Data.Set qualified as Set

import Tilia.Comments
  ( Above (..),
    Comment (..),
    carriedOnFrom,
    carriesOn,
    closesItself,
    commentRuns,
    commentTrailing,
    singleLine,
  )
import Tilia.Doc (CommentPlacement (..), Spill (..))
import Tilia.Span

-- | Where a comment is emitted in relation to its region.
data Position
  = -- | Before the region.
    Before
  | -- | After the region, on the line it ends on.
    After Spill
  | -- | On lines of its own under the region.
    Under Alignment
  deriving (Eq, Show)

-- | What a comment on lines of its own under a region is lined up with.
data Alignment
  = -- | The column the region begins at.
    ByTheRegion
  | -- | The indentation in force after the region, or the column it begins
    -- at where it lines its lines up under that column.
    ByTheIndentation
  deriving (Eq, Show)

-- | How a comment given to a region at this position is placed.
commentPlacement ::
  -- | Where the comment is given to the region.
  Position ->
  -- | The comment.
  Comment ->
  CommentPlacement
commentPlacement position c = case position of
  Before
    | closesItself c && commentFollowed c -> InPlace
    | commentTrailing c -> EndsTheLine
    | otherwise -> OnItsOwnLines (commentGapAbove c)
  After spill
    | not (commentTrailing c) -> HeldBack spill
    | closesItself c -> InPlace
    | singleLine c -> HeldBack spill
    | otherwise -> EndsTheLine
  Under _ -> OnItsOwnLines (commentGapAbove c)

-- | Comment placements not yet written: all of them when placement is
-- decided, fewer as a walk writes them.
data Placements = Placements
  { -- | The comments to write around each region.
    placedAt :: Map Span [(Position, Comment)],
    -- | The comments no region was found for.
    placedNowhere :: [Comment]
  }

instance Semigroup Placements where
  a <> b =
    Placements
      { placedAt = Map.unionWith (<>) (placedAt a) (placedAt b),
        placedNowhere = placedNowhere a <> placedNowhere b
      }

instance Monoid Placements where
  mempty = Placements Map.empty []

-- | Determine comment placements.
placeComments ::
  -- | The regions a comment may be given to.
  [Span] ->
  -- | The innermost region each region prints first, where that one was
  -- written above it.
  Map Span Span ->
  -- | The regions that do not print last what was written at their end,
  -- which a comment written after them is not given to.
  Set Span ->
  -- | The opening brackets, which a comment written after one is not given
  -- to a region before.
  [Span] ->
  -- | The items of runs with an empty line under them, each of which takes
  -- the comments written right under it, down to one with an empty line
  -- under it, if there is one.
  [Span] ->
  -- | The constructs a comment printed in place may not be carried out of.
  [Span] ->
  -- | The comments to place.
  [Comment] ->
  Placements
placeComments regions leads elsewhere openings gaps fences comments =
  Placements
    { placedAt =
        reverse
          <$> Map.fromListWith
            (<>)
            [(r, [(p, c)]) | (Just (r, p), c) <- decided],
      placedNowhere = [c | (Nothing, c) <- decided]
    }
  where
    decided = [(against c, c) | c <- comments]

    carriedOn = carriedOnFrom comments

    regionsByEndLine =
      IntMap.fromListWith (<>) [(spanEndLine r, [r]) | r <- regions]

    regionEndPoints = Set.fromList (fmap endPoint regions)

    openingsByEndPoint =
      Map.fromList [(endPoint o, startPoint o) | o <- openings]

    regionsByStartPoint =
      Map.fromListWith wider [(startPoint r, r) | r <- regions]
      where
        wider a b = if endPoint a >= endPoint b then a else b

    against c
      | Just placed <- asCommentBefore = Just placed
      | commentTrailing c,
        Just r <- trailed =
          Just (r, After SpillAtIndentation)
      | Just placed <- continues = Just placed
      | Just placed <- under = Just placed
      | Just r <- takenBy c = Just (r, Under ByTheRegion)
      | Just r <- next =
          Just (maybe (r, Before) (,Under ByTheRegion) (Map.lookup r leads))
      | otherwise = Nothing
      where
        here = commentSpan c
        asCommentBefore =
          against =<< (`Map.lookup` commentsByEndPoint) =<< stopsAt
        trailed
          | writtenAgainst || endsItsLine c =
              linedUpUnder <|> endingOn (spanStartLine here)
          | otherwise = Nothing
        linedUpUnder = do
          (top, _) <- IntMap.lookup (spanStartLine here + 1) runs
          (r, Under ByTheRegion) <- against top
          r <$ guard (candidate r)
        endingOn line =
          nearest
            (\r -> (Down (endPoint r), startPoint r))
            (filter candidate onThatLine)
          where
            onThatLine = IntMap.findWithDefault [] line regionsByEndLine
        candidate r =
          endPoint r <= startPoint here
            && r `Set.notMember` elsewhere
            && not (zeroWidth r)
            && not (fencedOff r)
            && not (openedBetween r)

        openedBetween r = maybe False ((endPoint r <=) . snd) lastOpening
        lastOpening = Map.lookupLE (startPoint here) openingsByEndPoint

        writtenAgainst = maybe False (`Set.member` regionEndPoints) stopsAt
        stopsAt = (,) (spanStartLine here) <$> commentCodeBeforeStopsAt c

        fencedOff r =
          outside (Map.lookup here enclosingRegions)
            || (not heldBack && outside (Map.lookup here enclosingFences))
          where
            outside =
              maybe
                False
                (\(from, to) -> not (from <= startPoint r && endPoint r <= to))

        heldBack = case commentPlacement (After SpillAtIndentation) c of
          HeldBack _ -> True
          _ -> False

        next = snd <$> Map.lookupGE (endPoint here) regionsByStartPoint

        continues
          | carriesOnItsRemark c,
            Just (anchor, remark) <- carriedOn c =
              (,linedUpWith remark) <$> endingOn anchor
          | otherwise = Nothing

        linedUpWith remark
          | remark <= spanStartColumn here = After SpillUnderPrevious
          | otherwise = After SpillAtIndentation

        under
          | Just (top, bottom) <- IntMap.lookup (spanStartLine here) runs,
            not (commentGapAbove top),
            all (beginsUnder (nextCode bottom)) next =
              lineOfCode top
          | otherwise = Nothing

        beginsUnder below r = case below of
          Just (line, column) ->
            column /= spanStartColumn here && startPoint r <= (line, column)
          Nothing -> False

        lineOfCode top = do
          r <- nearest (Down . startPoint) (filter linedUp onThatLine)
          guard (any (larger r) (onThatLine <> fences) && codeEnds)
          pure (r, Under (alignedBy r))
          where
            line = spanStartLine (commentSpan top) - 1
            onThatLine = IntMap.findWithDefault [] line regionsByEndLine
            lineEnd = maximum (fmap endPoint onThatLine)
            codeEnds = case commentAbove top of
              ContentAt _ stop ->
                all ((<= lineEnd) . (line,)) $
                  maybe
                    (Just stop)
                    commentCodeBeforeStopsAt
                    (Map.lookup (line, stop) commentsByEndPoint)
              _ -> True
            linedUp r =
              not (zeroWidth r)
                && endPoint r == lineEnd
                && (startsUnderIt r || holdsTheLine r)
                && not (fencedOff r)
            startsUnderIt r =
              spanStartColumn r == spanStartColumn here
                && (startsItsLine r || staysRightOfIt r)
            holdsTheLine r = case commentBackTo top of
              Just at@(_, column) ->
                column == spanStartColumn here && startPoint r <= at
              Nothing -> False
            alignedBy r
              | startsUnderIt r = ByTheRegion
              | otherwise = ByTheIndentation
            startsItsLine r =
              maybe True ((< spanStartLine r) . fst . fst) $
                Map.lookupLT (startPoint r) regionsByStartPoint
            staysRightOfIt r =
              all ((> spanStartColumn here) . snd)
                . Map.keys
                . Map.takeWhileAntitone ((<= line) . fst)
                . Map.dropWhileAntitone ((<= spanStartLine r) . fst)
                $ regionsByStartPoint
            larger r o = startPoint o < startPoint r && endPoint o == lineEnd

    commentsByEndPoint =
      Map.fromList [(endPoint (commentSpan c), c) | c <- comments]

    commentsByStartPoint =
      Map.fromList [(startPoint (commentSpan c), c) | c <- comments]

    writtenUnder a =
      maybe id (Map.takeWhileAntitone . (>) . fst) (nextRegion a) $
        Map.dropWhileAntitone (< endPoint a) commentsByStartPoint

    nextRegion a = Map.lookupGE (spanEndLine a + 1, 0) regionsByStartPoint

    takenBy c = do
      (_, (a, taken)) <- Map.lookupLT (startPoint (commentSpan c)) gapsByEnd
      a <$ guard (commentSpan c `Set.member` taken)

    takenUnder a = maybe Set.empty Set.fromList $ do
      let run =
            [ x
            | x <- Map.elems (writtenUnder a),
              not (commentTrailing x || carriesOnItsRemark x)
            ]
          (open, closing) = break emptyLineUnder run
      top : _ <- pure run
      final : _ <- pure closing
      guard (spanStartLine (commentSpan top) == spanEndLine a + 1)
      pure (fmap commentSpan (final : open))

    carriesOnItsRemark x = case carriedOn x of
      Just (_, remark) -> carriesOn remark s (codeFrom <$> after)
      Nothing -> False
      where
        s = commentSpan x
        after = snd <$> Map.lookupGE (endPoint s) regionsByStartPoint
        codeFrom r = case commentNextLine x of
          Just p | fst p > spanStartLine r -> mkSpan p p
          _ -> r

    gapsByEnd = Map.fromList [(endPoint a, (a, takenUnder a)) | a <- gaps]

    emptyLineUnder x = commentGapBelow x && isJust (commentNextLine x)

    endsItsLine c =
      not (commentFollowed c)
        || maybe
          False
          endsItsLine
          (Map.lookup (endPoint (commentSpan c)) commentsByStopPoint)

    commentsByStopPoint =
      Map.fromList
        [ ((spanStartLine (commentSpan c), n), c)
        | c <- comments,
          Just n <- [commentCodeBeforeStopsAt c]
        ]

    runs =
      commentRuns
        (filter (\c -> not (commentTrailing c || commentFollowed c)) comments)

    nextCode c = case commentNextLine c of
      Just (line, _)
        | Just (_, bottom) <- IntMap.lookup line runs -> nextCode bottom
      below -> below

    enclosingRegions = enclosures regions (fmap commentSpan comments)
    enclosingFences = enclosures fences (fmap commentSpan comments)

    nearest :: Ord k => (Span -> k) -> [Span] -> Maybe Span
    nearest key = fmap (minimumBy (comparing key)) . NE.nonEmpty

-- | For each inner span that outer spans enclose, the latest start and the
-- earliest end among them.
enclosures :: [Span] -> [Span] -> Map Span ((Int, Int), (Int, Int))
enclosures outer inner =
  Map.fromList
    (go (sortOn startPoint outer) Map.empty Set.empty (sortOn startPoint inner))
  where
    go _ _ _ [] = []
    go os latest ends (i : is) =
      let (opened, later) = span ((<= startPoint i) . startPoint) os
          live = filter ((>= startPoint i) . endPoint) opened
          latest' = foldl' admit latest live
          ends' =
            foldl'
              (flip (Set.insert . endPoint))
              (Set.dropWhileAntitone (< startPoint i) ends)
              live
          bounds = do
            (_, from) <- Map.lookupGE (endPoint i) latest'
            to <- Set.lookupGE (endPoint i) ends'
            pure (i, (from, to))
       in maybe id (:) bounds (go later latest' ends' is)
    -- A span opened later starts no earlier, so it supersedes those that end
    -- no later than it does.
    admit latest o =
      Map.insert
        (endPoint o)
        (startPoint o)
        (Map.dropWhileAntitone (<= endPoint o) latest)

-- | Claim the comments that belong to the given 'Span'.
claimPlaced :: Span -> Placements -> ([(Position, Comment)], Placements)
claimPlaced s p = case Map.lookup s (placedAt p) of
  Nothing -> ([], p)
  Just found -> (found, p{placedAt = Map.delete s (placedAt p)})

-- | Claim the comments given to come before the given 'Span', up to the
-- first that is to stay in place, leaving it the rest.
claimOwnLines ::
  -- | The region.
  Span ->
  -- | The placements to claim them from.
  Placements ->
  ([Comment], Placements)
claimOwnLines s p =
  (fmap snd mine, p{placedAt = Map.update kept s (placedAt p)})
  where
    (before, others) =
      partition ((== Before) . fst) (Map.findWithDefault [] s (placedAt p))
    (mine, later) = span ((/= InPlace) . commentPlacement Before . snd) before
    rest = later <> others
    kept _ = if null rest then Nothing else Just rest

-- | Claim every comment given to a region, in the order written, where one
-- to be written before it goes on lines of its own, and none otherwise.
claimAround ::
  -- | The region.
  Span ->
  -- | The placements to claim them from.
  Placements ->
  ([Comment], Placements)
claimAround s p = case Map.lookup s (placedAt p) of
  Just found
    | any onLinesOfItsOwn found ->
        (fmap snd found, p{placedAt = Map.delete s (placedAt p)})
  _ -> ([], p)
  where
    onLinesOfItsOwn (q, c) = q == Before && commentPlacement Before c /= InPlace

-- | Give comments to a region to be written before it, ahead of those it
-- has.
placedBefore ::
  -- | The region.
  Span ->
  -- | The comments.
  [Comment] ->
  -- | The placements to give them in.
  Placements ->
  Placements
placedBefore s cs p =
  p{placedAt = Map.insertWith (<>) s (fmap (Before,) cs) (placedAt p)}

-- | The placements neither of two walks from the same placements claimed.
unclaimedByEither ::
  Placements ->
  Placements ->
  Placements
unclaimedByEither a b =
  a{placedAt = Map.intersection (placedAt a) (placedAt b)}

-- | The comments no region ever came to collect.
unplaced :: Placements -> [Comment]
unplaced p =
  sortOn (startPoint . commentSpan) $
    placedNowhere p <> foldMap (fmap snd) (placedAt p)

-- | Is there nothing left for a region to collect?
nothingPlaced :: Placements -> Bool
nothingPlaced = Map.null . placedAt
