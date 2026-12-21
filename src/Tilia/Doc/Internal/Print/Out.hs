-- | What the printer's walk carries from one part of a document to the
-- next.
module Tilia.Doc.Internal.Print.Out
  ( Out (..),
    Referents (..),
    emptyOut,
    onPage,
  )
where

import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HashMap

import Tilia.Doc.Internal.Print.Page (Page, emptyPage)
import Tilia.Span (Span)

-- | What the walk has written, and what it knows of the referents written
-- so far.
data Out = Out
  { -- | What was written.
    outPage :: !Page,
    -- | What is known of the referents written so far.
    outReferents :: !Referents
  }

-- | What is known of the referents written so far.
data Referents = Referents
  { -- | The base of each, by its region: its indentation without the steps
    -- entered on the line it begins on, which steps from it count from.
    referentsBase :: !(HashMap (Maybe Span) Int),
    -- | Those entered on the line of the innermost relation, which count
    -- from its base unless their first text begins a later line, each with
    -- that line and the indentation it was entered at.
    referentsProvisional :: [(Maybe Span, Int, Int)]
  }

-- | Output with nothing written.
emptyOut :: Out
emptyOut = Out emptyPage (Referents HashMap.empty [])

-- | Change what was written.
onPage :: (Page -> Page) -> Out -> Out
onPage f out = out{outPage = f (outPage out)}
{-# INLINE onPage #-}
