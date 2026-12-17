{-# LANGUAGE CPP #-}

-- A case head that runs past column 80 beside the = in each branch stays
-- on its line in each, the same on every pass, since what both branches go
-- on with is laid out from the line it is on.
module Parse.Step (step) where

step :: Int -> Char -> Int
step accumulator character
#if MIN_VERSION_base(4,16,0)
    | isDigitCharacter character
    , notTooLarge accumulator = case multiplyTheAccumulatorByTenSafely accumulator (digitValueOf character) of
        Just next -> next
#else
    | isDigit character
    , notTooLarge accumulator = case multiplyByTen accumulator (digitToInt character) of
        Just next -> next
#endif
        Nothing -> accumulator
    | otherwise = accumulator
