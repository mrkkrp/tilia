{-# LANGUAGE OverloadedStrings #-}

-- | Literate modules.
module Tilia.LiterateSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import Tilia.Literate

spec :: Spec
spec =
  describe "writing a literate module back" $ do
    it "names the prose whose placeholder shares a line with code" $
      writeLiterate
        tracked
        (T.unlines ["module A where", "", "f = 1 {- TILIA_PROSE 0 -}", "g = 2"])
        `shouldBe` Left 5

    it "names the first prose, as written, that is printed out of order" $
      writeLiterate
        tracked
        ( T.unlines
            [ "module A where",
              "{- TILIA_PROSE 1 -}",
              "f = 1",
              "{- TILIA_PROSE 0 -}",
              "g = 2"
            ]
        )
        `shouldBe` Left 5

    it "names the prose before code printed outside every code block" $
      writeLiterate
        blocks
        ( T.unlines
            [ "module A where",
              "{- TILIA_PROSE 0",
              "-}",
              "f = 1",
              "#if X",
              "{- TILIA_PROSE 1 -}",
              "{- TILIA_PROSE 2 -}",
              "#endif"
            ]
        )
        `shouldBe` Left 3

-- | A module with bird tracks and two runs of prose between its lines of
-- code, at lines 5 and 9.
tracked :: Literate
tracked =
  literate
    [ "> module A where",
      "",
      "> f = 1",
      "",
      "Between f and g.",
      "",
      "> g = 2",
      "",
      "Between g and h.",
      "",
      "> h = 3"
    ]

-- | A module in code blocks, a conditional around its second, with runs of
-- prose between its lines of code at lines 3, 6 and 8.
blocks :: Literate
blocks =
  literate
    [ "\\begin{code}",
      "module A where",
      "\\end{code}",
      "Before f.",
      "#if X",
      "\\begin{code}",
      "f = 1",
      "\\end{code}",
      "#endif"
    ]

-- | Read a literate module out of its lines.
literate :: [Text] -> Literate
literate = readLiterate . T.unlines
