{-# LANGUAGE OverloadedStrings #-}

-- | What CPP, in the traditional mode GHC runs it in, hands to GHC.
module Tilia.Cpp.ExpansionSpec (spec) where

import Data.Text qualified as T
import Test.Hspec

import Tilia.Cpp.Expansion

spec :: Spec
spec = do
  describe "what CPP hands to GHC" $ do
    it "keeps every line, a directive becoming an empty one" $
      cppExpansion "#define N 1\nx = N\n" `shouldBe` "\nx = 1\n"

    it "expands a function-like macro" $
      cppExpansion "#define F(a, b) (a + b)\nx = F(1,2)\n"
        `shouldBe` "\nx = (1 + 2)\n"

    it "takes a function-like macro named without arguments for a name" $
      cppExpansion "#define F(a) a\nx = F\n" `shouldBe` "\nx = F\n"

    it "expands a macro without parameters used with empty brackets" $
      cppExpansion "#define F() 1\nx = F()\n" `shouldBe` "\nx = 1\n"

    it "leaves a use with the wrong number of arguments as it is" $
      cppExpansion "#define F(a, b) a\nx = F(1)\n" `shouldBe` "\nx = F(1)\n"

    it "expands nothing inside a quote" $
      cppExpansion "#define N 1\nx = \"N\"\n" `shouldBe` "\nx = \"N\"\n"

    it "expands nothing after a primed name on its line" $
      cppExpansion "#define N 1\nx' = N\ny = N\n"
        `shouldBe` "\nx' = N\ny = 1\n"

    it "does not expand a macro inside its own expansion" $
      cppExpansion "#define N (N + 1)\nx = N\n" `shouldBe` "\nx = (N + 1)\n"

    it "stops expanding a macro once it is undefined" $
      cppExpansion "#define N 1\nx = N\n#undef N\ny = N\n"
        `shouldBe` "\nx = 1\n\ny = N\n"

    it "keeps the line numbers of a use whose arguments go on to later lines" $
      T.lines (cppExpansion "#define F(a, b) (a + b)\nx = F(1,\n2)\ny = 3\n")
        `shouldBe` ["", "x = (1 +  2)", "", "y = 3"]

    it "joins a line ending in a backslash to the next, keeping the count" $
      T.lines (cppExpansion "x = 1 + \\\n2\ny = 3\n")
        `shouldBe` ["x = 1 + 2", "", "y = 3"]

  describe "the hash lines that count" $ do
    it "are what CPP acts on and the lines GHC reads past" $
      hashLines
        "#!/usr/bin/env runghc\n# 1 \"M.hs\"\n#define N 1\n\
        \#include \"a.h\"\nx = N\n"
        `shouldBe` [ "#!/usr/bin/env runghc",
                     "#1 \"M.hs\"",
                     "#define N 1",
                     "#include \"a.h\""
                   ]

    it "leave out the directives of conditionals" $
      hashLines "#if A\nx = 1\n#else\nx = 2\n#endif\n" `shouldBe` []

    it "leave out a line CPP passes on to GHC as it is" $
      hashLines "#label = 1\n" `shouldBe` []

    it "join a directive's lines, without the spaces after its hash and at its end" $
      hashLines "#  define F(a) \\\n  a  \nx = F(1)\n"
        `shouldBe` ["#define F(a)   a"]

  describe "whether CPP changes a module" $ do
    it "is so where a line is a directive" $
      changedByCpp "#define N 1\nx = N\n" `shouldBe` True

    it "is so where a line is joined to the next" $
      changedByCpp "x = 1 + \\\n  2\n" `shouldBe` True

    it "is not so where no line is either" $
      changedByCpp "x = 1\n  #if\n" `shouldBe` False
