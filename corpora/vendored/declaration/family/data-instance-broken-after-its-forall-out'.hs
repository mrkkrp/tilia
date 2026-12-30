{-# LANGUAGE TypeFamilies #-}

module Container where

data family Slot c

data instance forall e i
    . Slot (Indexed i e (Map i [e]) (Map e [i]) (Set (i, e))) = IndexedSlot i e

newtype instance forall e i
    . Slot (Keyed i e (Map i [e]) (Map e [i]) (Set (i, e))) = KeyedSlot (i, e)
