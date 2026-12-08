-- | Regions of the input, and the questions asked about them.
module Tilia.Span
  ( Span (..),
    mkSpan,
    isSingleLine,
    followsOnLine,
    intersects,
    covers,
    zeroWidth,
    startOf,
    endOf,
    startPoint,
    endPoint,
    farRight,
  )
where

import Data.Hashable (Hashable (..))

-- | A region of the input.
data Span = Span
  { spanStartLine :: !Int,
    spanStartColumn :: !Int,
    spanEndLine :: !Int,
    spanEndColumn :: !Int
  }
  deriving (Eq, Ord, Show)

instance Hashable Span where
  hashWithSalt salt (Span a b c d) =
    salt `hashWithSalt` a `hashWithSalt` b `hashWithSalt` c `hashWithSalt` d

-- | Build a 'Span' from start and end positions, each a line and a column.
mkSpan :: (Int, Int) -> (Int, Int) -> Span
mkSpan (sl, sc) (el, ec) = Span sl sc el ec

-- | The smallest span covering both arguments.
instance Semigroup Span where
  a <> b =
    Span
      { spanStartLine = min (spanStartLine a) (spanStartLine b),
        spanStartColumn = case compare (spanStartLine a) (spanStartLine b) of
          LT -> spanStartColumn a
          GT -> spanStartColumn b
          EQ -> min (spanStartColumn a) (spanStartColumn b),
        spanEndLine = max (spanEndLine a) (spanEndLine b),
        spanEndColumn = case compare (spanEndLine a) (spanEndLine b) of
          GT -> spanEndColumn a
          LT -> spanEndColumn b
          EQ -> max (spanEndColumn a) (spanEndColumn b)
      }

-- | Did this occupy a single line of the input?
isSingleLine :: Span -> Bool
isSingleLine s = spanStartLine s == spanEndLine s

-- | Did the second thing begin on the line the first thing ended on?
followsOnLine :: Maybe Span -> Maybe Span -> Bool
followsOnLine (Just a) (Just b) = spanEndLine a == spanStartLine b
followsOnLine _ _ = False

-- | Do the two cover any of the same input?
--
-- Touching counts: a span ending where the next begins shares that
-- position, and the callers that ask this are asking whether the two are
-- looking at one thing, not whether either strictly contains the other.
intersects :: Span -> Span -> Bool
intersects a b = startPoint a <= endPoint b && startPoint b <= endPoint a

-- | Does the first cover all of the second?
covers :: Span -> Span -> Bool
covers a b = startPoint a <= startPoint b && endPoint b <= endPoint a

-- | Does a span cover nothing written, as an empty anchor's does?
zeroWidth :: Span -> Bool
zeroWidth s = startPoint s == endPoint s

-- | A zero-width span at the start of the given one.
startOf :: Span -> Span
startOf s = mkSpan (startPoint s) (startPoint s)

-- | A zero-width span at the end of the given one.
endOf :: Span -> Span
endOf s = mkSpan (endPoint s) (endPoint s)

-- | Where a span begins, as a position two of them may be compared by.
startPoint :: Span -> (Int, Int)
startPoint s = (spanStartLine s, spanStartColumn s)

-- | Where a span ends.
endPoint :: Span -> (Int, Int)
endPoint s = (spanEndLine s, spanEndColumn s)

-- | A column past the end of any line, for an anchor that has to come after
-- everything written on its line.
farRight :: Int
farRight = maxBound `div` 2
