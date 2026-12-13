-- A comment above an operand of a bound pattern leaves the right-hand side
-- where it hangs without the comment.
module Config.File where

header
    -- every line after the first is an entry
    : entries =
        lines contents
