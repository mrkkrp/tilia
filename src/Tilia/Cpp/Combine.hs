-- | Putting the differences several documents make to one baseline into
-- one document, side by side.
module Tilia.Cpp.Combine
  ( combine,
  )
where

import Data.Function (on)
import Data.List (groupBy, sortOn)
import Data.Maybe (listToMaybe)

import Tilia.Cpp.Directives (Varied (..))
import Tilia.Cpp.Merge (agree, anchoring, joint, lcs, sole)
import Tilia.Doc
  ( Doc,
    Layout,
    layoutInside,
    onlySpacing,
    printedRange,
    spineAt,
    unwrap,
    wrap,
  )

-- | Put several documents' differences from a baseline into one document.
--
-- Each of them is the baseline except inside one conditional's lines, and
-- those lines do not overlap, so their differences can be applied side by
-- side rather than chosen between. Which is what makes varying the
-- conditionals one at a time add up to varying them together, and so what
-- makes the cost linear.
combine :: Layout -> Doc -> [(Varied, Doc)] -> Maybe Doc
combine layout base ds =
  case filter (\(v, d) -> not (agree v layout base d)) ds of
    [] -> Just base
    [(_, only)] -> Just only
    many ->
      case (spineAt layout base, [(v, spineAt layout d) | (v, d) <- many]) of
        ([b], ss)
          | Just xs <- traverse (\(v, s) -> (,) v <$> sole s) ss -> descend b xs
        (bs, ss) -> spliced bs ss
  where
    descend b xs = do
      (own, i) <- unwrap b
      others <- traverse (traverse unwrap) xs
      w <- joint (own : fmap (fst . snd) others)
      wrap w <$> combine (layoutInside layout w) i (fmap (fmap snd) others)

    spliced bs ss = do
      clustered <-
        traverse
          (cluster bs)
          ( overlapping
              ( sortOn
                  chFrom
                  ( concat
                      [ changesAgainst v (agree v layout) bs s
                      | (v, s) <- ss
                      ]
                  )
              )
          )
      pure (mconcat (applied bs (inWrittenOrder bs clustered)))

    cluster _ [c] = Just c
    cluster bs cs
      | to - from == 1,
        Just xs <- traverse (\c -> (,) (chVaried c) <$> sole (chWith c)) cs,
        (b : _) <- drop from bs =
          ( \d ->
              Change
                { chFrom = from,
                  chTo = to,
                  chWith = [d],
                  chVaried = Varied (concatMap (variedLines . chVaried) cs)
                }
          )
            <$> combine layout b xs
      | otherwise = Nothing
      where
        from = minimum (fmap chFrom cs)
        to = maximum (fmap chTo cs)

    applied bs = go 0
      where
        go i [] = drop i bs
        go i (c : cs) =
          take (chFrom c - i) (drop i bs) <> chWith c <> go (chTo c) cs

-- | Put what changes made to one run of space in the order it was written
-- in.
--
-- Two conditionals written one after the other with nothing between them
-- but space both change that space, and where in it each change falls is a
-- matter of how each one's own space lined up with it, not of which came
-- first. Nothing but space moves when the changes trade places.
inWrittenOrder :: [Doc] -> [Change] -> [Change]
inWrittenOrder bs = concatMap reorder . groupBy ((==) `on` gap)
  where
    gap c
      | all onlySpacing (take (chTo c - chFrom c) (drop (chFrom c) bs)) =
          Just (length (filter (not . onlySpacing) (take (chFrom c) bs)))
      | otherwise = Nothing
    reorder cs = case traverse firstLine cs of
      Just ls
        | Just _ <- gap =<< listToMaybe cs,
          ls /= sortOn id ls ->
            zipWith
              (\c w -> c{chWith = chWith w, chVaried = chVaried w})
              cs
              (fmap snd (sortOn fst (zip ls cs)))
      _ -> cs
    firstLine c = fst <$> printedRange (mconcat (chWith c))

-- | A stretch of the baseline, and what one document put there instead.
data Change = Change
  { -- | Where the stretch begins, as an index into the baseline.
    chFrom :: !Int,
    -- | Where it ends, one past the last element replaced.
    chTo :: !Int,
    -- | What the document put there instead.
    chWith :: [Doc],
    -- | The lines the conditional this change came from could have reached.
    -- Carried so that a cluster of two of them can be combined without
    -- losing which conditional each half belongs to. See 'Varied'.
    chVaried :: Varied
  }

-- | What one document changed about the baseline, as the stretches it
-- replaced and what it put in each of their places.
changesAgainst ::
  -- | The lines the answer can change.
  Varied ->
  -- | Whether two elements print the same.
  (Doc -> Doc -> Bool) ->
  -- | The baseline's elements.
  [Doc] ->
  -- | The document's elements.
  [Doc] ->
  [Change]
changesAgainst varied same bs xs =
  go 0 0 bs xs (lcs held (same `on` snd) bs' xs')
  where
    bs' = zip [0 ..] bs
    xs' = zip [0 ..] xs
    held = anchoring . snd

    go i _ b x [] = between i b x
    go i j b x (((p, _), (q, _)) : cs) =
      let (b', b'') = splitAt (p - i) b
          (x', x'') = splitAt (q - j) x
       in between i b' x' <> go (p + 1) (q + 1) (drop 1 b'') (drop 1 x'') cs

    between i b x =
      [ Change
          { chFrom = i + shared,
            chTo = i + shared + length b',
            chWith = x',
            chVaried = varied
          }
      | not (null b' && null x')
      ]
      where
        shared = length (takeWhile id (zipWith same b x))
        atEnd = length (takeWhile id (zipWith same (reverse b) (reverse x)))
        kept = min atEnd (min (length b) (length x) - shared)
        b' = take (length b - kept - shared) (drop shared b)
        x' = take (length x - kept - shared) (drop shared x)

-- | Group changes that reach the same stretch of the baseline.
--
-- Ones that merely touch are left apart: a change ending where the next
-- begins has not reached into it.
overlapping :: [Change] -> [[Change]]
overlapping [] = []
overlapping (c : cs) = go [c] (chTo c) cs
  where
    go acc _ [] = [reverse acc]
    go acc end (x : xs)
      | chFrom x < end = go (x : acc) (max end (chTo x)) xs
      | otherwise = reverse acc : go [x] (chTo x) xs
