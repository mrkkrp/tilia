{-# LANGUAGE OverloadedStrings #-}

-- | What cpp, in the traditional mode GHC runs it in, hands to GHC.
module Tilia.Cpp.ExpansionSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import Tilia.Cpp.Expansion
import Tilia.Span (Span, mkSpan)

spec :: Spec
spec = do
  describe "telling a directive line from code" $ do
    it "reads the keyword and everything after the hash" $
      directiveOnLine "# if FOO" `shouldBe` Just ("if", "if FOO")

    it "does not take a label at the start of a line for a directive" $
      directiveOnLine "    #field" `shouldBe` Nothing

    it "does not take an indented line for one, as cpp does not" $
      directiveOnLine "    #if FOO" `shouldBe` Nothing

    it "does not take a line cpp joins to the one above for one" $
      directives "-- Built on C:\\\n#include \"paths.h\"\nf = 1\n" `shouldBe` []

  describe "what cpp hands to GHC" $ do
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
    it "are what cpp acts on and the lines GHC reads past" $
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

    it "leave out a line cpp passes on to GHC as it is" $
      hashLines "#label = 1\n" `shouldBe` []

    it
      "join a directive's lines, without the spaces after its hash and at its end"
      $ hashLines "#  define F(a) \\\n  a  \nx = F(1)\n"
        `shouldBe` ["#define F(a)   a"]

  describe "whether cpp changes a module" $ do
    it "is so where a line is a directive" $
      changedByCpp "#define N 1\nx = N\n" `shouldBe` True

    it "is so where a line is joined to the next" $
      changedByCpp "x = 1 + \\\n  2\n" `shouldBe` True

    it "is not so where no line is either" $
      changedByCpp "x = 1\n  #if\n" `shouldBe` False

  describe "a line that holds nothing but a macro" $ do
    it "is a use at the level of the code under it" $
      aloneOn (withFoo "FOO(a)\nf = 1\n") `shouldBe` [3]

    it "is one above a comment, at the level of the code under that" $
      aloneOn (withFoo "FOO(a)\n-- c\nf = 1\n") `shouldBe` [3]

    it "is one at the margin at the end of the module" $
      aloneOn (withFoo "f = 1\nFOO(a)\n") `shouldBe` [4]

    it "is one further in than code under it that closes a bracket" $
      aloneOn (withFoo "r = R\n  { a = 1\n    FOO(b)\n  }\n") `shouldBe` [5]

    it "is one whose argument is a string that holds a bracket" $
      aloneOn (withFoo "FOO(\")\")\nf = 1\n") `shouldBe` [3]

    it "is not a use indented otherwise than the code under it" $
      aloneOn (withFoo "f = do\n    FOO(a)\n  pure ()\n") `shouldBe` []

    it "is not a use indented at the end of the module" $
      aloneOn (withFoo "f = 1\n  FOO(a)\n") `shouldBe` []

    it "is not a use with a space before its bracket" $
      aloneOn (withFoo "FOO (a)\nf = 1\n") `shouldBe` []

    it "is not a use with something after it on its line" $ do
      aloneOn (withFoo "FOO(a) -- c\nf = 1\n") `shouldBe` []
      aloneOn (withFoo "FOO(a) b\nf = 1\n") `shouldBe` []

    it "is not a use whose arguments go on to the next line" $
      aloneOn (withFoo "FOO(a,\n  b)\nf = 1\n") `shouldBe` []

    it "is not a use of a macro the module does not define as function-like" $
      aloneOn "#define BAR 1\nmodule M where\nBAR(a)\nBAZ(a)\nf = 1\n"
        `shouldBe` []

    it "is not a line of a directive" $
      aloneOn "#define FOO(x) x\n#define BAR \\\nFOO(a)\nf = 1\n"
        `shouldBe` []

  describe "the arguments of a macro, as they were written" $ do
    it "are where the brackets of a use on one line are" $
      pastedIn (withFoo "f = FOO(a b)\n") `shouldBe` [mkSpan (3, 8) (3, 13)]

    it "end where the use closes, though a quote holds a bracket" $
      pastedIn (withFoo "f = FOO(\")\")\n") `shouldBe` [mkSpan (3, 8) (3, 13)]

    it "are not taken where they hold a comment" $
      pastedIn (withFoo "f = FOO(a {- c -})\n") `shouldBe` []

    it "are not taken where they go on to the next line" $
      pastedIn (withFoo "f = FOO(a,\n  b)\n") `shouldBe` []

    it "are those of a macro the module defines as function-like alone" $
      pastedIn "#define BAR 1\nmodule M where\nf = BAR(a)\n" `shouldBe` []

----------------------------------------------------------------------------
-- Helpers

-- | A module that defines @FOO@, a function-like macro, above what is given.
withFoo :: Text -> Text
withFoo = ("#define FOO(x) x\nmodule M where\n" <>)

-- | The lines of a module that hold nothing but a macro.
aloneOn :: Text -> [Int]
aloneOn source = fmap fst (macroLines (definedMacros source) source)

-- | Where the arguments of the macros a module uses were written.
pastedIn :: Text -> [Span]
pastedIn source = macroArguments (definedMacros source) source
