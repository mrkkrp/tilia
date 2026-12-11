{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Whether documents printed from different configurations line up.
module Tilia.CppSpec (spec) where

import Data.Bifunctor (second)
import Data.Choice (isTrue)
import Data.Either (isLeft, isRight)
import Data.Functor.Identity (Identity (..))
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.LanguageExtensions.Type (Extension (Cpp))
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

import Tilia.Cpp
import Tilia.Cpp.Directives
  ( configurations,
    coveringLeaves,
    definedMacros,
    guardOf,
    implied,
    macroArguments,
    macroLines,
    withIncluded,
  )
import Tilia.Doc (Doc, foldRegions)
import Tilia.Equivalence (programDifference, syntaxDifference)
import Tilia.Parser (parseModule, pmModule)
import Tilia.Render (RenderConfig (..), defaultRenderConfig, renderModule)
import Tilia.Session (AstCheck (..))
import Tilia.Settings (Settings, defaultSettings)
import Tilia.Source.Lines (directiveOnLine)
import Tilia.Span (Span, mkSpan)
import Tilia.TestUtils (ghc2021Defaults, parses, withEachSettings)

-- | Format a module which uses the C preprocessor, configured with nothing
-- but the settings.
formatCpp :: Settings -> Text -> Either Text Text
formatCpp settings =
  said
    . formatWithCpp
      ghc2021Defaults
      defaultRenderConfig{rcSettings = settings}
      "example.hs"

spec :: Spec
spec = do
  describe "matching configurations before and after formatting" $ do
    it "does not mistake different whitespace for another configuration" $ do
      let input = "module M where\n#if FLAG\nf=1\n#else\nf = 1\n#endif\n"
      ( said (correspondingBranches input "module M where\nf = 1\n")
          >>= mapM_ sameBranch
        )
        `shouldBe` Right ()
    it "keeps branch identity when sorting the source text would swap it" $ do
      let input = "module M where\n#if FLAG\nf=1\n#else\nf = 2\n#endif\n"
          output = "module M where\n#if FLAG\nf = 1\n#else\nf = 2\n#endif\n"
      (said (correspondingBranches input output) >>= mapM_ sameBranch)
        `shouldBe` Right ()
    it "detects moving an error to a different branch" $ do
      let input = "module M where\n#if FLAG\n#error no\n#else\nf = 1\n#endif\n"
          output = "module M where\n#if FLAG\nf = 1\n#else\n#error no\n#endif\n"
      (said (correspondingBranches input output) >>= mapM_ sameBranch)
        `shouldSatisfy` isLeft
  describe "reading what was printed as cpp does" $ do
    it "notices a directive taken into a #define above it" $
      changedBy limitDefined limitTakesInclude `shouldSatisfy` isJust

    it "notices a line marker gone" $
      changedBy markedLine markerLost `shouldSatisfy` isJust

    it "notices a comment's lines become directives" $
      changedBy commentedOut commentedOutAtMargin `shouldSatisfy` isJust

    it "notices a macro standing for a constraint closed in brackets" $
      changedBy callStackMacro callStackBracketed `shouldSatisfy` isJust

    it "notices a macro line that leaves a comma short after expansion" $
      changedBy alsoHup alsoHupTrailing `shouldSatisfy` isJust

    it "notices that when a block comment sits under the macro line" $
      changedBy alsoHupNoted alsoHupNotedTrailing `shouldSatisfy` isJust

    it "sees past a use given its arguments after a space" $
      changedBy callStackMacro callStackSpaced `shouldBe` Nothing

    it "notices a string's joined lines moved where nothing is a directive" $
      changedBy joinedString joinedStringMoved `shouldSatisfy` isJust

  describe "splitting a module on its conditional" $ do
    it "keeps the directive as written, keyword and all" $
      fmap guardText . cfgGuards <$> configurations atDeclarations
        `shouldBe` Just ["ifdef FOO"]

    it "keeps every line where it was" $
      let sameLength c =
            all
              ((== length (T.lines atDeclarations)) . length . T.lines)
              (cfgTexts c)
       in (sameLength <$> configurations atDeclarations) `shouldBe` Just True

    it "has one more configuration than it has directives" $
      let balanced c = length (cfgTexts c) == length (cfgGuards c) + 1
       in fmap
            (fmap balanced . configurations)
            [atDeclarations, withoutElse, withElif]
            `shouldBe` [Just True, Just True, Just True]

    it "finds every directive of an #elif chain, in order" $
      fmap guardText . cfgGuards <$> configurations withElif
        `shouldBe` Just ["if A", "elif B"]

    it "takes only the outermost conditional, leaving the nested one alone" $
      fmap guardText . cfgGuards <$> configurations nested
        `shouldBe` Just ["if OUTER"]

    it "takes only the first of two conditionals side by side" $
      fmap guardText . cfgGuards <$> configurations twoConditionals
        `shouldBe` Just ["if FIRST"]

    it "declines a module with no conditional at all" $
      configurations "module M where\nf = 1\n" `shouldBe` Nothing

  describe "the regions the conditional does not touch" $ do
    it "are most of the module, so the comparison is not vacuous" $
      overlap atDeclarations `shouldSatisfy` either (const False) (> 10)

    it "print identically in every configuration, at a declaration boundary" $
      disagreements atDeclarations `shouldBe` Right []

    it "print identically when the branches are of different lengths" $
      disagreements unevenBranches `shouldBe` Right []

    it "print identically when a comment sits next to the conditional" $
      disagreements withComments `shouldBe` Right []

    it "print identically when a comment lives inside one branch" $
      disagreements commentInsideBranch `shouldBe` Right []

    it "print identically with nothing to separate the conditional" $
      disagreements packedTogether `shouldBe` Right []

    it "print identically when the conditional has no alternative" $
      disagreements withoutElse `shouldBe` Right []

    it "print identically across all three branches of an #elif" $
      disagreements withElif `shouldBe` Right []

  describe "conditionals nested inside one another"
    $ it "reach three leaf configurations rather than four"
    $ said (length <$> leaves nested) `shouldBe` Right 3

  describe "several conditionals side by side" $ do
    it "multiply, as configurations" $
      said (length <$> leaves twoConditionals) `shouldBe` Right 4

    withEachSettings $ \settings -> do
      it "add, as formattings: twenty of them are twenty-one, not a million" $
        formatCpp settings (sideBySide 20) `shouldSatisfy` isRight

      it "cost only the declarations each of them reaches" $
        formatCpp settings (apart 400) `shouldSatisfy` isRight

      it "format however many names they add to one export list" $
        formatCpp settings (exportedOneByOne 200) `shouldSatisfy` isRight

      it "format a list they end, though its commas make them multiply" $
        formatCpp settings (oneDeclaration 7 0) `shouldSatisfy` isRight

      it "are refused once even the sum is more than the budget allows" $
        formatCpp settings (oneDeclaration 100 1000) `shouldSatisfy` isLeft

  describe "counting the configurations" $ do
    it "agrees with enumerating them, where enumerating them is possible" $
      let counted m =
            (said (countLeaves m), said (toInteger . length <$> leaves m))
       in fmap
            counted
            [ atDeclarations,
              withElif,
              elifWithoutElse,
              withoutElse,
              nested,
              twoConditionals,
              sideBySide 8
            ]
            `shouldSatisfy` all (uncurry (==))

    it "does not enumerate them, where enumerating them is not" $
      said (countLeaves (sideBySide 63)) `shouldBe` Right (2 ^ (63 :: Int))

    it "counts two conditionals behind one guard as one conditional" $
      said (countLeaves (sameGuard 20)) `shouldBe` Right 2

  describe "one guard asked at two depths" $ do
    it "is one question, however deep the second asking is" $
      said (countLeaves guardAtTwoDepths) `shouldBe` Right 4

    it "counts what enumerating them produces" $
      ( said (countLeaves guardAtTwoDepths),
        said (toInteger . length <$> leaves guardAtTwoDepths)
      )
        `shouldSatisfy` uncurry (==)

    it "is never answered one way at the top and the other way inside" $
      said (leaves guardAtTwoDepths)
        `shouldSatisfy` either
          (const False)
          (all (\l -> not ("inner" `T.isInfixOf` l) || "outer" `T.isInfixOf` l))

  describe "what answers imply about the macros" $ do
    it "rules out an #if X holding where #ifdef X fails" $
      implied [([guardOf "ifdef X"], 1), ([guardOf "if X"], 0)]
        `shouldBe` Nothing

    it "allows an #if X failing where #ifdef X holds, as X defined as 0" $
      implied [([guardOf "ifdef X"], 0), ([guardOf "if X"], 1)]
        `shouldSatisfy` isJust

    it "rules out #ifdef X and #ifndef X both holding" $
      implied [([guardOf "ifdef X"], 0), ([guardOf "ifndef X"], 0)]
        `shouldBe` Nothing

    it "takes an #if 0 to ask something, as code is put aside with it" $
      implied [([guardOf "if 0"], 0)] `shouldSatisfy` isJust

    it "rules out a version below one and at least a later one" $
      implied
        [ ([guardOf "if MIN_VERSION_base(4,10,0)"], 1),
          ([guardOf "if MIN_VERSION_base(4,11,0)"], 0)
        ]
        `shouldBe` Nothing

    it "allows a version at least one and below a later one" $
      implied
        [ ([guardOf "if MIN_VERSION_base(4,10,0)"], 0),
          ([guardOf "if MIN_VERSION_base(4,11,0)"], 1)
        ]
        `shouldSatisfy` isJust

    it "takes a version with zeros at its end for the same version" $
      implied
        [ ([guardOf "if MIN_VERSION_base(4,10)"], 0),
          ([guardOf "if MIN_VERSION_base(4,10,0)"], 1)
        ]
        `shouldBe` Nothing

    it "rules out a range whose bound another answer contradicts" $
      implied
        [ ([guardOf "if MIN_VERSION_base(4,10,0)"], 1),
          ([guardOf "if MIN_VERSION_base(4,10,0) && !(MIN_VERSION_base(4,12,0))"], 0)
        ]
        `shouldBe` Nothing

    it "rules out a compiler below one version and at least a later one" $
      implied
        [ ([guardOf "if __GLASGOW_HASKELL__ >= 908", guardOf "elif __GLASGOW_HASKELL__ >= 906"], 2),
          ([guardOf "if __GLASGOW_HASKELL__ > 906"], 0)
        ]
        `shouldBe` Nothing

  describe "configurations no definition of the macros gives" $ do
    it "are left out of every configuration of a module" $
      said (length <$> leaves askedTwoWays) `shouldBe` Right 3

    it "are left out of what is compared before and after formatting" $
      ( all parses . concatMap (maybeToList . fst)
          <$> said (correspondingBranches askedTwoWays askedTwoWays)
      )
        `shouldBe` Right True

    it "are not taken to cover a branch" $
      (all parses <$> said (branchLeaves id askedTwoWays)) `shouldBe` Right True

  describe "covering every branch" $ do
    it "gives a module with no conditionals one configuration, its own" $
      said (length <$> branchLeaves id "module M where\nx = 1\n")
        `shouldBe` Right 1

    it "gives one per branch of a conditional" $ do
      said (length <$> branchLeaves id "module M where\n#if A\nx = 1\n#endif\n")
        `shouldBe` Right 2
      said
        ( length
            <$> branchLeaves
              id
              "module M where\n#if A\nx = 1\n#else\nx = 2\n#endif\n"
        )
        `shouldBe` Right 2

    -- A module written on Windows ends every line with a carriage return,
    -- @#endif@ included, and one that closes no group leaves the whole
    -- module unsplittable. Every module of @crypton-pem@ is written this
    -- way, and refusing them refused everything that reads a certificate.
    it "gives one per branch when the lines end in a carriage return" $
      said
        ( length
            <$> branchLeaves
              id
              "module M where\r\n#if A\r\nx = 1\r\n#else\r\nx = 2\r\n#endif\r\n"
        )
        `shouldBe` Right 2

    it "is their sum where enumerating them would be their product" $
      ( said (length <$> branchLeaves id (sideBySide 20)),
        said (countLeaves (sideBySide 20))
      )
        `shouldBe` (Right 21, Right (2 ^ (20 :: Int)))

  describe "covering every branch in few configurations" $ do
    it "takes as many as the widest conditional has branches" $
      said (length <$> coveringLeaves id (sideBySide 20)) `shouldBe` Right 2

    it "takes a nested branch the others pass by on its own" $
      declarationsIn (coveringLeaves id) nested
        `shouldBe` Right
          [ ["a = 1", "after = 4"],
            ["a = 1", "b = 2", "after = 4"],
            ["a = 3", "after = 4"]
          ]

    it "takes the branches of one aborting with #error on their own" $
      declarationsIn (coveringLeaves id) behindAnError
        `shouldBe` Right [["x = 1"], ["x = 2"]]

  describe "parsing every branch" $ do
    it "parses branches that parse together as one module" $
      branchesParsed atDeclarations `shouldBe` Just 1

    it "parses alternatives that do not parse together a branch leaf at a time" $
      branchesParsed alternatives `shouldBe` Just 2

    it "leaves out a branch leaf that does not parse" $
      branchesParsed oneAlternativeParses `shouldBe` Just 1

    it "has nothing where no branch leaf parses" $
      branchesParsed noAlternativeParses `shouldBe` Nothing

  describe "varying one conditional at a time" $ do
    it "is the baseline and one configuration per further branch" $
      said (length <$> linearLeaves (sideBySide 63)) `shouldBe` Right 64

    it "agrees with enumerating them where a module has one conditional" $
      (said (linearLeaves atDeclarations), said (leaves atDeclarations))
        `shouldSatisfy` uncurry (==)

    it "leaves out a configuration that aborts with #error" $
      said
        ( (\every -> all (`elem` every))
            <$> answeredLeaves abortingBranches
            <*> answeredLinearLeaves abortingBranches
        )
        `shouldBe` Right True

  describe "directives it cannot read" $ do
    it "refuses an #endif with no conditional to close" $
      formatCpp defaultSettings strayEndif
        `shouldBe` Left "the #endif at line 4 has no conditional to belong to"

    it "refuses an #else that comes before an #elif" $
      formatCpp defaultSettings elseBeforeElif
        `shouldBe` Left
          "the #elif at line 7 comes after the #else of its conditional"

    it "refuses an #include before a leading comma" $
      formatCpp defaultSettings includeBeforeLeadingComma
        `shouldBe` Left
          "#include \"colors.h\" at line 5 comes before a leading comma, where it cannot be put back"

    it "refuses an alternative aborting with #error that it cannot format" $
      formatCpp defaultSettings abortingAlternative
        `shouldBe` Left
          "the alternative that the #error at line 7 aborts cannot be formatted without parsing it"

    it "names the line of an #error that settling a conditional leaves unguarded" $
      formatCpp defaultSettings abortingWhereSettled
        `shouldBe` Left
          "the alternative that the #error at line 10 aborts cannot be formatted without parsing it"

    it "refuses a branch that a conditional around it asking the same question rules out" $
      formatCpp defaultSettings ruledOut
        `shouldBe` Left
          "the branch at line 6 is ruled out by a conditional around it that asks the same question"

  describe "putting in place what a module includes" $ do
    it "puts in a Haskell file named in quotes next to the file" $
      includedIn
        [("src/Body.hs", "f = 1\n")]
        "src/M.hs"
        "x\n#include \"Body.hs\"\ny\n"
        `shouldBe` ("x\nf = 1\ny\n", False)

    it "looks for what a file it puts in includes next to that file" $
      includedIn
        [("src/sub/A.hs", "#include \"B.hs\"\n"), ("src/sub/B.hs", "f = 1\n")]
        "src/M.hs"
        "#include \"sub/A.hs\"\n"
        `shouldBe` ("f = 1\n", False)

    it "leaves a file it cannot find, a header, and one in angle brackets" $
      fmap
        (snd . includedIn [("src/B.h", "f = 1\n"), ("src/B.hs", "")] "src/M.hs")
        ["#include \"C.hs\"\n", "#include \"B.h\"\n", "#include <B.hs>\n"]
        `shouldBe` [True, True, True]

    it "leaves a file that includes itself where it does" $
      includedIn
        [("src/A.hs", "f = 1\n#include \"A.hs\"\n")]
        "src/M.hs"
        "#include \"A.hs\"\n"
        `shouldBe` ("f = 1\n#include \"A.hs\"\n", True)

  describe "telling a directive line from code" $ do
    it "reads the keyword and everything after the hash" $
      directiveOnLine "# if FOO" `shouldBe` Just ("if", "if FOO")

    it "does not take a label at the start of a line for a directive" $
      directiveOnLine "    #field" `shouldBe` Nothing

    it "does not take an indented line for one, as cpp does not" $
      directiveOnLine "    #if FOO" `shouldBe` Nothing

    it "does not take a line cpp joins to the one above for one" $ do
      let input = "-- Built on C:\\\n#include \"paths.h\"\nf = 1\n"
      blankCpp input `shouldBe` input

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
-- What was read and printed, as the AST check compares them

-- | What the AST check finds formatting changed, in every configuration.
changedBy ::
  -- | What was read.
  Text ->
  -- | What was printed.
  Text ->
  Maybe Text
changedBy input output =
  fst
    ( programDifference
        ghc2021Defaults
        (EachCppConfiguration 64)
        (Set.singleton Cpp)
        "example.hs"
        input
        Nothing
        output
    )

-- | A @#define@ ended by an empty line, and a directive under it.
limitDefined :: Text
limitDefined =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module Terminal.Limits where",
      "#define LIMIT \\",
      "  80 \\",
      "",
      "#include \"terminal.h\"",
      "width :: Int",
      "width = LIMIT"
    ]

-- | 'limitDefined' with the empty line gone, so that the @#define@ takes
-- the @#include@.
limitTakesInclude :: Text
limitTakesInclude =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module Terminal.Limits where",
      "#define LIMIT \\",
      "  80 \\",
      "#include \"terminal.h\"",
      "width :: Int",
      "width = LIMIT"
    ]

-- | A line marker in a module using cpp.
markedLine :: Text
markedLine =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module Steps where",
      "#ifdef DEBUG",
      "import Debug.Trace (trace)",
      "#endif",
      "# 40 \"Steps.hs\"",
      "step :: Int -> Int",
      "step = succ"
    ]

-- | 'markedLine' without its line marker.
markerLost :: Text
markerLost =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module Steps where",
      "#ifdef DEBUG",
      "import Debug.Trace (trace)",
      "#endif",
      "step :: Int -> Int",
      "step = succ"
    ]

-- | A block comment holding lines that would be directives at the margin.
commentedOut :: Text
commentedOut =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module A where",
      "  {- Not yet:",
      "  #ifdef WITH_LOCKS",
      "  lock :: s -> IO ()",
      "  #endif",
      "  -}",
      "foo :: Int",
      "foo = 1"
    ]

-- | 'commentedOut' at the margin.
commentedOutAtMargin :: Text
commentedOutAtMargin =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module A where",
      "{- Not yet:",
      "#ifdef WITH_LOCKS",
      "lock :: s -> IO ()",
      "#endif",
      "-}",
      "foo :: Int",
      "foo = 1"
    ]

-- | A context headed by a macro standing for a constraint and its arrow.
callStackMacro :: Text
callStackMacro =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module M where",
      "import GHC.Stack (HasCallStack)",
      "#define CALLSTACK HasCallStack =>",
      "#define EQUAL(a, b) (a == b)",
      "assertEqual :: CALLSTACK (Eq a, Show a) => a -> a -> IO ()",
      "assertEqual expected actual = print EQUAL(expected,actual)"
    ]

-- | 'callStackMacro' with the context in brackets.
callStackBracketed :: Text
callStackBracketed =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module M where",
      "import GHC.Stack (HasCallStack)",
      "#define CALLSTACK HasCallStack =>",
      "#define EQUAL(a, b) (a == b)",
      "assertEqual :: (CALLSTACK (Eq a, Show a)) => a -> a -> IO ()",
      "assertEqual expected actual = print EQUAL(expected,actual)"
    ]

-- | 'callStackMacro' with a space before the arguments of a use.
callStackSpaced :: Text
callStackSpaced =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module M where",
      "import GHC.Stack (HasCallStack)",
      "#define CALLSTACK HasCallStack =>",
      "#define EQUAL(a, b) (a == b)",
      "assertEqual :: CALLSTACK (Eq a, Show a) => a -> a -> IO ()",
      "assertEqual expected actual = print EQUAL (expected, actual)"
    ]

-- | A macro line standing for an item and the comma before it.
alsoHup :: Text
alsoHup =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module Signals (handled) where",
      "#define ALSO(name) , name",
      "handled :: [String]",
      "handled =",
      "  [ \"INT\"",
      "  , \"TERM\"",
      "  ALSO(\"HUP\")",
      "  , \"QUIT\"",
      "  ]"
    ]

-- | 'alsoHup' with trailing commas.
alsoHupTrailing :: Text
alsoHupTrailing =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module Signals (handled) where",
      "#define ALSO(name) , name",
      "handled :: [String]",
      "handled =",
      "  [ \"INT\",",
      "    \"TERM\",",
      "    ALSO(\"HUP\")",
      "    \"QUIT\"",
      "  ]"
    ]

-- | 'alsoHup' with a block comment under the macro line.
alsoHupNoted :: Text
alsoHupNoted =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module Signals (handled) where",
      "#define ALSO(name) , name",
      "handled :: [String]",
      "handled =",
      "  [ \"INT\"",
      "  , \"TERM\"",
      "  ALSO(\"HUP\")",
      "  {- hang up -}",
      "  , \"QUIT\"",
      "  ]"
    ]

-- | 'alsoHupNoted' with trailing commas.
alsoHupNotedTrailing :: Text
alsoHupNotedTrailing =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module Signals (handled) where",
      "#define ALSO(name) , name",
      "handled :: [String]",
      "handled =",
      "  [ \"INT\",",
      "    \"TERM\",",
      "    ALSO(\"HUP\")",
      "    {- hang up -}",
      "    \"QUIT\"",
      "  ]"
    ]

-- | A string whose lines cpp joins, in a module with no directive.
joinedString :: Text
joinedString =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module Table (table) where",
      "table :: String",
      "table = id",
      "      \"abc\\",
      "      \\\\x41\""
    ]

-- | 'joinedString' with the joined lines moved, which changes the string
-- cpp gives.
joinedStringMoved :: Text
joinedStringMoved =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module Table (table) where",
      "table :: String",
      "table =",
      "  id",
      "    \"abc\\",
      "    \\\\x41\""
    ]

----------------------------------------------------------------------------
-- The modules the question is asked of

-- | A conditional between two whole declarations, which is the case the
-- design is meant to handle.
atDeclarations :: Text
atDeclarations =
  T.unlines
    [ "module M where",
      "",
      "before :: Int",
      "before = 1",
      "",
      "#ifdef FOO",
      "mid :: Int",
      "mid = 2",
      "#else",
      "mid :: Int",
      "mid = 3",
      "#endif",
      "",
      "after :: Int",
      "after = 4"
    ]

-- | Branches that print to different numbers of lines, so that anything
-- downstream of them would shift if positions were being followed.
unevenBranches :: Text
unevenBranches =
  T.unlines
    [ "module M where",
      "",
      "before = 1",
      "",
      "#ifdef FOO",
      "mid = case x of",
      "  A -> 1",
      "  B -> 2",
      "#else",
      "mid = 3",
      "#endif",
      "",
      "after = 4"
    ]

-- | A comment inside one branch and not the other. Comment placement reads
-- every region in the document, so the declarations outside the conditional
-- are being asked about under two different comment streams.
commentInsideBranch :: Text
commentInsideBranch =
  T.unlines
    [ "module M where",
      "",
      "before = 1",
      "",
      "#ifdef FOO",
      "-- a note only this branch has",
      "mid = 2 -- and a trailing one",
      "#else",
      "mid = 3",
      "#endif",
      "",
      "after = 4"
    ]

-- | No blank lines anywhere, so that whether one is printed between
-- declarations is decided by what lies between their spans.
packedTogether :: Text
packedTogether =
  T.unlines
    [ "module M where",
      "before = 1",
      "#ifdef FOO",
      "mid = 2",
      "#else",
      "mid = 3",
      "#endif",
      "after = 4"
    ]

-- | A comment on either side of the conditional. Comment attachment reads
-- the whole document, so this is where context-sensitivity would show.
withComments :: Text
withComments =
  T.unlines
    [ "module M where",
      "",
      "-- above",
      "before = 1 -- trailing",
      "",
      "#ifdef FOO",
      "mid = 2",
      "#else",
      "mid = 3",
      "#endif",
      "",
      "-- below",
      "after = 4"
    ]

-- | A conditional with no alternative, which is what most conditionals in
-- real Haskell source are: a @MIN_VERSION@ test around a definition that
-- newer or older compilers do not want.
withoutElse :: Text
withoutElse =
  T.unlines
    [ "module M where",
      "",
      "before = 1",
      "",
      "#if MIN_VERSION_base(4,19,0)",
      "mid = 2",
      "#endif",
      "",
      "after = 4"
    ]

-- | Three branches, so that the choice is genuinely n-ary and not a pair
-- with extra steps.
withElif :: Text
withElif =
  T.unlines
    [ "module M where",
      "",
      "before = 1",
      "",
      "#if A",
      "mid = 1",
      "#elif B",
      "mid = 2",
      "#else",
      "mid = 3",
      "#endif",
      "",
      "after = 4"
    ]

-- | An @#elif@ chain that stops without an @#else@, so that the last
-- configuration is the one where nothing at all is taken.
elifWithoutElse :: Text
elifWithoutElse =
  T.unlines
    [ "module M where",
      "",
      "#if A",
      "mid = 1",
      "#elif B",
      "mid = 2",
      "#endif",
      "",
      "after = 4"
    ]

-- | A conditional inside a branch of another, which the splitter must leave
-- to the recursion rather than read as a chain.
nested :: Text
nested =
  T.unlines
    [ "module M where",
      "",
      "#if OUTER",
      "a = 1",
      "#if INNER",
      "b = 2",
      "#endif",
      "#else",
      "a = 3",
      "#endif",
      "",
      "after = 4"
    ]

-- | Two conditionals with a declaration between them, neither inside the
-- other.
twoConditionals :: Text
twoConditionals =
  T.unlines
    [ "module M where",
      "",
      "#if FIRST",
      "a = 1",
      "#else",
      "a = 2",
      "#endif",
      "",
      "between = 0",
      "",
      "#if SECOND",
      "b = 1",
      "#endif",
      "",
      "after = 4"
    ]

-- | A module with @n@ conditionals in a row, for asking where the budget
-- stops.
sideBySide :: Int -> Text
sideBySide n =
  T.unlines $
    ["module M where", ""]
      <> concat
        [ [ "#if C" <> T.pack (show i),
            "x" <> T.pack (show i) <> " = 1",
            "#else",
            "x" <> T.pack (show i) <> " = 2",
            "#endif"
          ]
        | i <- [1 .. n]
        ]

-- | A conditional whose first branch aborts with @#error@, before another.
behindAnError :: Text
behindAnError =
  T.unlines
    [ "module M where",
      "#if A",
      "#error \"no\"",
      "#endif",
      "#if B",
      "x = 1",
      "#else",
      "x = 2",
      "#endif"
    ]

-- | The declarations of each configuration some leaves give, in order.
declarationsIn ::
  (Text -> Either CppError [Text]) -> Text -> Either Text [[Text]]
declarationsIn leavesOf source =
  sort . fmap (filter (" = " `T.isInfixOf`) . T.lines)
    <$> said (leavesOf source)

-- | A module with @n@ conditionals, each around a declaration of its own
-- and kept apart from the next by one that is not.
apart :: Int -> Text
apart n =
  T.unlines $
    ["module M where", ""]
      <> concat
        [ [ "#if C" <> T.pack (show i),
            "x" <> T.pack (show i) <> " = 1",
            "#else",
            "x" <> T.pack (show i) <> " = 2",
            "#endif",
            "",
            "y" <> T.pack (show i) <> " = 0",
            ""
          ]
        | i <- [1 .. n]
        ]

-- | A module with one declaration holding @n@ conditionals and @m@ lines
-- that are in every configuration.
oneDeclaration :: Int -> Int -> Text
oneDeclaration n m =
  T.unlines $
    ["module M where", "", "x =", "  [ 0"]
      <> concat
        [ ["#if C" <> T.pack (show i), "  , 1", "#endif"]
        | i <- [1 .. n]
        ]
      <> replicate m "  , 0"
      <> ["  ]"]

-- | A module exporting @n@ names, each behind a conditional of its own
-- asking the same question.
exportedOneByOne :: Int -> Text
exportedOneByOne n =
  T.unlines $
    ["module M", "  ( a0"]
      <> concat
        [ ["#if A", "  , a" <> T.pack (show i), "#endif"]
        | i <- [1 .. n]
        ]
      <> ["  ) where", "", "a0 = 0"]

-- | A module with @n@ conditionals in a row, all asking the same question.
--
-- Which makes them one question, however many times it is written down. The
-- shape a module reaches by being formatted, since aligning the alternatives
-- can leave one conditional printed as several.
sameGuard :: Int -> Text
sameGuard n =
  T.unlines $
    ["module M where", ""]
      <> concat
        [ [ "#if C",
            "x" <> T.pack (show i) <> " = 1",
            "#else",
            "x" <> T.pack (show i) <> " = 2",
            "#endif"
          ]
        | i <- [1 .. n]
        ]

-- | One guard asked twice, once at the top level and once inside another
-- conditional's branch.
--
-- Untied this has six configurations where it has four, and one of the two
-- extra ones answers @A@ both ways at once.
guardAtTwoDepths :: Text
guardAtTwoDepths =
  T.unlines
    [ "module M where",
      "",
      "#if A",
      "outer = 1",
      "#endif",
      "",
      "#ifdef B",
      "beside = 2",
      "#if A",
      "inner = 3",
      "#endif",
      "#endif"
    ]

-- | A conditional around two alternatives, which do not parse one after the
-- other.
alternatives :: Text
alternatives =
  T.unlines
    [ "module M where",
      "",
      "g =",
      "#ifdef CHECK",
      "  id $",
      "    do",
      "      print 1",
      "#else",
      "  do",
      "    print 1",
      "#endif"
    ]

-- | An @#ifdef@ around a pragma, and an @#if@ asking about the same macro
-- around code that needs the pragma, so that no configuration takes the
-- code without the pragma.
askedTwoWays :: Text
askedTwoWays =
  T.unlines
    [ "{-# LANGUAGE CPP #-}",
      "#ifdef USE_ST",
      "{-# LANGUAGE RankNTypes #-}",
      "#endif",
      "module M where",
      "#if USE_ST",
      "run :: (forall s. s -> s) -> Int",
      "run f = f 1",
      "#endif"
    ]

-- | Two alternatives, only one of which parses.
oneAlternativeParses :: Text
oneAlternativeParses =
  T.unlines
    ["module M where", "", "#ifdef FOO", "f = 1", "#else", "f = (", "#endif"]

-- | Two alternatives, neither of which parses.
noAlternativeParses :: Text
noAlternativeParses =
  T.unlines
    ["module M where", "", "#ifdef FOO", "f = (", "#else", "f = [", "#endif"]

-- | An @#endif@ with nothing to close.
strayEndif :: Text
strayEndif = T.unlines ["module M where", "", "f = 1", "#endif"]

-- | An @#include@ standing for items of a list, written above the comma
-- that separates them from the next.
includeBeforeLeadingComma :: Text
includeBeforeLeadingComma =
  T.unlines
    [ "module M where",
      "",
      "colors =",
      "  [ \"red\"",
      "#include \"colors.h\"",
      "  , \"blue\"",
      "  ]"
    ]

-- | An alternative that aborts with @#error@ and leaves an expression
-- unfinished, in a module whose conditionals cannot be varied one at a
-- time.
abortingAlternative :: Text
abortingAlternative =
  T.unlines
    [ "module M where",
      "",
      "f =",
      "#if A",
      "  1",
      "#else",
      "#error \"b\"",
      "#endif",
      "  + 2",
      "#if A",
      "g = 1",
      "#endif"
    ]

-- | An alternative that aborts with @#error@ once what it answers settles
-- the conditional around the @#error@, which another alternative leaves
-- open.
abortingWhereSettled :: Text
abortingWhereSettled =
  T.unlines
    [ "module M where",
      "",
      "f =",
      "#ifdef A",
      "  1 +",
      "#else",
      "  2",
      "#endif",
      "#if defined(A) || defined(B)",
      "#error \"b\"",
      "#endif"
    ]

-- | Branches that abort with @#error@, the first of one conditional and the
-- last of another.
abortingBranches :: Text
abortingBranches =
  T.unlines
    [ "module M where",
      "",
      "#if !defined(__GLASGOW_HASKELL__)",
      "#error \"Only GHC is supported.\"",
      "#endif",
      "",
      "wordSize :: Int",
      "wordSize =",
      "#if WORD_SIZE_IN_BITS == 64",
      "  64",
      "#elif WORD_SIZE_IN_BITS == 32",
      "  32",
      "#else",
      "#error \"Unsupported word size.\"",
      "#endif"
    ]

-- | An @#else@ that the @#if@ around it rules out, which no configuration
-- takes.
ruledOut :: Text
ruledOut =
  T.unlines
    [ "module M where",
      "",
      "#if FLAG",
      "#if FLAG",
      "f = 1",
      "#else",
      "f = 2",
      "#endif",
      "#endif"
    ]

-- | An @#else@ with an @#elif@ after it, which no preprocessor would accept
-- and which the splitter must not quietly reorder into something it would.
elseBeforeElif :: Text
elseBeforeElif =
  T.unlines
    [ "module M where",
      "",
      "#if A",
      "f = 1",
      "#else",
      "f = 2",
      "#elif B",
      "f = 3",
      "#endif"
    ]

----------------------------------------------------------------------------
-- Asking it

sameBranch :: (Maybe Text, Maybe Text) -> Either Text ()
sameBranch (Nothing, Nothing) = Right ()
sameBranch (Just input, Just output) = sameProgram input output
  where
    sameProgram before' after' = do
      a <- moduleOf before'
      b <- moduleOf after'
      case syntaxDifference a b of
        Nothing -> Right ()
        Just difference -> Left ("a different program: " <> difference)
    moduleOf text = case parseModule ghc2021Defaults "<cpp>" text of
      Left _ -> Left ("did not parse:\n" <> text)
      Right parsed -> Right (pmModule parsed)
sameBranch _ = Left "preprocessing changed between succeeding and failing"

-- | A module with what it includes in place, where it is at the path
-- given and the files given are all there are, and whether it includes
-- another file.
includedIn :: [(FilePath, Text)] -> FilePath -> Text -> (Text, Bool)
includedIn files path =
  second isTrue . runIdentity . withIncluded nextTo path
  where
    nextTo including name =
      let file = takeDirectory including </> name
       in Identity ((file,) <$> lookup file files)

-- | How many modules parsing every branch of a module comes to.
branchesParsed :: Text -> Maybe Int
branchesParsed = fmap length . everyBranch ghc2021Defaults "example.hs"

-- | A refusal as words, which is the only place these tests want one.
said :: Either CppError a -> Either Text a
said = either (Left . describeCppError) Right

-- | The spans every configuration printed, but did not all print alike.
--
-- 'Left' when a configuration did not parse or the module had no
-- conditional, so that a broken fixture is not mistaken for agreement.
disagreements :: Text -> Either String [Span]
disagreements = fmap (Map.keys . Map.filter not) . agreement

-- | How many spans every configuration printed.
overlap :: Text -> Either String Int
overlap = fmap Map.size . agreement

-- | The spans every configuration of a module's first conditional printed,
-- and whether they all printed them alike.
agreement :: Text -> Either String (Map.Map Span Bool)
agreement source = do
  c <- maybe (Left "no conditional") Right (configurations source)
  docs <- traverse documentOf (cfgTexts c)
  case fmap regions docs of
    [] -> Left "a conditional with no branches"
    (first' : rest) -> Right (foldl' (narrow first') (True <$ first') rest)
  where
    narrow first' acc other =
      Map.intersectionWith (&&) acc (Map.intersectionWith (==) first' other)

documentOf :: Text -> Either String Doc
documentOf source = case parseModule ghc2021Defaults "<cpp>" source of
  Left _ -> Left ("did not parse:\n" <> T.unpack source)
  Right parsed -> Right (renderModule defaultRenderConfig parsed)

-- | Every region a document records provenance for, with what was printed
-- there.
--
-- The outermost wins where a span appears twice, which is the one
-- 'Tilia.Comments.Attach.attachComments' gives a comment to.
regions :: Doc -> Map Span Doc
regions =
  Map.fromListWith (\_ outer -> outer)
    . foldRegions (\s d inside -> (s, d) : inside)

----------------------------------------------------------------------------
-- The macros a module defines

-- | A module that defines @FOO@, a function-like macro, above what is given.
withFoo :: Text -> Text
withFoo = ("#define FOO(x) x\nmodule M where\n" <>)

-- | The lines of a module that hold nothing but a macro.
aloneOn :: Text -> [Int]
aloneOn source = fmap fst (macroLines (definedMacros source) source)

-- | Where the arguments of the macros a module uses were written.
pastedIn :: Text -> [Span]
pastedIn source = macroArguments (definedMacros source) source

-- | Every configuration of a module, with every conditional resolved.
leaves :: Text -> Either CppError [Text]
leaves = fmap (fmap snd) . answeredLeaves

-- | The configurations reached by varying one conditional at a time.
linearLeaves :: Text -> Either CppError [Text]
linearLeaves = fmap (fmap snd) . answeredLinearLeaves
