{-# LANGUAGE OverloadedStrings #-}

-- | Extraction of the comment stream from real source text, and the
-- normalizations applied on the way.
module Tilia.CommentsSpec (spec) where

import Data.Bifunctor (bimap)
import Data.IntMap.Strict qualified as IntMap
import Data.List.NonEmpty qualified as NE
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import Tilia.Comments
import Tilia.Comments.Attach
import Tilia.Doc
import Tilia.Doc.Combinators
import Tilia.Parser
import Tilia.Pragma (Pragma (..))
import Tilia.Source.Lines (linesOf)
import Tilia.Span
import Tilia.TestUtils (commentsIn, indentedBy, parsed, withEachSettings)

spec :: Spec
spec = do
  describe "extraction" $ do
    it "finds a comment on its own line" $
      bodies "module M where\n-- a comment\nx = 1\n"
        `shouldBe` [["-- a comment"]]

    it "finds several, in source order" $
      bodies "module M where\n-- one\nx = 1\n-- two\ny = 2\n"
        `shouldBe` [["-- one"], ["-- two"]]

    it "finds a block comment and keeps its lines" $
      bodies "module M where\n{- one\n   two -}\nx = 1\n"
        `shouldBe` [["{- one", "   two -}"]]

    it "reports no comments when there are none" $
      bodies "module M where\nx = 1\n" `shouldBe` []

  describe "trailing" $ do
    it "marks a comment that follows code on its line" $
      trailings "module M where\nx = 1 -- here\n" `shouldBe` [True]
    it "does not mark one on a line of its own" $
      trailings "module M where\n-- here\nx = 1\n" `shouldBe` [False]
    it "does not mark one indented on a line of its own" $
      trailings "module M where\nx =\n    -- here\n    1\n" `shouldBe` [False]

  -- The lexer counts a tab as advancing to the next multiple of eight, so a
  -- line holding one has more columns than characters. Everything here works
  -- by cutting the source at a column the compiler reported, and cutting at
  -- the wrong place is not a crash but a comment that quietly believes it
  -- has nothing after it.
  describe "lines indented with tabs" $ do
    it "sees the code before a comment" $
      trailings "module M where\n\tx = 1 -- here\n" `shouldBe` [True]

    it "sees that a comment has the line to itself" $
      trailings "module M where\n\t-- here\n\tx = 1\n" `shouldBe` [False]

    it "sees the code after a block comment" $
      followeds "module M where\n\tx = f {- here -} 1\n" `shouldBe` [True]

    it "sees that nothing follows a block comment" $
      followeds "module M where\n\tx = f 1 {- here -}\n" `shouldBe` [False]

    it "takes the comment's text and no more" $
      bodies "module M where\n\tx = f {- here -} 1\n"
        `shouldBe` [["{- here -}"]]

    it "dedents a block comment by what precedes it" $
      bodies "module M where\n\t{- one\n\t   two -}\nx = 1\n"
        `shouldBe` [["{- one", "   two -}"]]

  describe "normalization: space after dashes" $ do
    it "adds a missing space" $
      bodies "module M where\n--tight\nx = 1\n" `shouldBe` [["-- tight"]]
    it "leaves an existing space alone" $
      bodies "module M where\n-- loose\nx = 1\n" `shouldBe` [["-- loose"]]
    it "leaves a divider alone" $
      bodies "module M where\n-------\nx = 1\n" `shouldBe` [["-------"]]
    it "does not touch dashes inside a block comment" $
      bodies "module M where\n{--tight-}\nx = 1\n" `shouldBe` [["{--tight-}"]]

  describe "normalization: trailing whitespace"
    $ it "strips it from every line"
    $ bodies "module M where\n{- one   \n   two   \n   three -}\nx = 1\n"
      `shouldBe` [["{- one", "   two", "   three -}"]]

  describe "normalization: dedent" $ do
    it "drops the comment\'s own start column, not all indentation" $
      bodies "module M where\nx =\n  {- one\n     two\n     three -}\n  1\n"
        `shouldBe` [["{- one", "   two", "   three -}"]]
    it "keeps relative indentation between continuation lines" $
      bodies "module M where\nx =\n  {- one\n     two\n       three -}\n  1\n"
        `shouldBe` [["{- one", "   two", "     three -}"]]
    it "leaves an unindented comment alone" $
      bodies "module M where\n{- one\n     two -}\nx = 1\n"
        `shouldBe` [["{- one", "     two -}"]]

  -- Widening is not part of extraction: whether a doc comment's trigger is
  -- tidied or escaped depends on whether the syntax tree turned out to
  -- carry it, which nothing here knows. So it is asked for.
  describe "normalization: doc trigger" $ do
    it "widens a tight trigger" $
      widened "module M where\n-- |Foo\nx = 1\n" `shouldBe` [["-- | Foo"]]
    it "leaves an already spaced trigger alone" $
      widened "module M where\n-- | Foo\nx = 1\n" `shouldBe` [["-- | Foo"]]
    it "widens a caret trigger" $
      widened "module M where\nx = 1\n-- ^Foo\n" `shouldBe` [["-- ^ Foo"]]
    it "widens a section trigger, keeping its stars" $
      widened "module M where\n-- **Foo\nx = 1\n" `shouldBe` [["-- ** Foo"]]
    it "leaves a named anchor alone" $
      widened "module M where\n-- $section\nx = 1\n"
        `shouldBe` [["-- $section"]]
    it "leaves a trigger with nothing after it alone" $
      widened "module M where\n-- |\nx = 1\n" `shouldBe` [["-- |"]]
    it "leaves continuation lines alone" $
      widened "module M where\n{-|Foo\n  bar\n-}\nx = 1\n"
        `shouldBe` [["{-| Foo", "  bar", "-}"]]
    it "does not widen an ordinary line comment" $
      widened "module M where\n-- x|y\nz = 1\n" `shouldBe` [["-- x|y"]]
    it "splits a trigger from what follows it" $
      fmap splitTrigger ["-- |Foo", "-- *** Heading", "{-^ x -}", "-- note"]
        `shouldBe` [ Just ("-- |", "Foo"),
                     Just ("-- ***", " Heading"),
                     Just ("{-^", " x -}"),
                     Nothing
                   ]

  describe "pragmas" $ do
    it "recognises one" $
      ( commentPragma
          <$> commentsIn "{-# LANGUAGE CPP #-}\nmodule M where\nx = 1\n"
      )
        `shouldBe` [Just (Pragma "LANGUAGE" "CPP" False)]
    it "reads a language pragma past the comments in it, as GHC does" $
      ( commentPragma
          <$> commentsIn
            "{-# LANGUAGE\n    CPP -- for the version\n  , {- c -} LambdaCase\n  #-}\nmodule M where\n"
      )
        `shouldBe` [Just (Pragma "LANGUAGE" "CPP , LambdaCase" True)]
    it "leaves a comment's dashes in an options pragma, which GHC reads" $
      ( fmap pragmaBody . commentPragma
          <$> commentsIn "{-# OPTIONS_GHC -Wall -- no #-}\nmodule M where\n"
      )
        `shouldBe` [Just "-Wall -- no"]
    it "puts one space between the words of its body" $
      ( fmap pragmaBody . commentPragma
          <$> commentsIn
            "{-# OPTIONS_GHC  -Wall   -Wno-orphans\n    -Werror #-}\nmodule M where\n"
      )
        `shouldBe` [Just "-Wall -Wno-orphans -Werror"]
    it "keeps the spaces in a string literal among the flags" $
      ( fmap pragmaBody . commentPragma
          <$> commentsIn
            "{-# OPTIONS_GHC \"-DX=\\\"a  b\\\"\"  -Wall #-}\nmodule M where\n"
      )
        `shouldBe` [Just "\"-DX=\\\"a  b\\\"\" -Wall"]
    it "ends a string literal among the flags past a gap, as GHC does" $
      ( fmap pragmaBody . commentPragma
          <$> commentsIn
            "{-# OPTIONS_GHC \"-DX=a\\  \\\"   -Wall #-}\nmodule M where\n"
      )
        `shouldBe` [Just "\"-DX=a\\  \\\" -Wall"]
    it "upper-cases the name" $
      ( fmap pragmaName . commentPragma
          <$> commentsIn "{-# language CPP #-}\nmodule M where\nx = 1\n"
      )
        `shouldBe` [Just "LANGUAGE"]
    it "is not fooled by an ordinary block comment" $
      ( commentPragma
          <$> commentsIn "module M where\n{- not a pragma -}\nx = 1\n"
      )
        `shouldBe` [Nothing]
    it "reports the header boundary at the module line" $
      headerLine
        "{-# LANGUAGE CPP #-}\nmodule M where\nimport Data.List\nx = 1\n"
        `shouldBe` Just 2
    it "reports it where a module without a module line begins" $
      headerLine "{-# LANGUAGE CPP #-}\nimport Data.List\nx = 1\n"
        `shouldBe` Just 2
    it "reports no boundary for a module of pragmas alone" $
      headerLine "{-# LANGUAGE CPP #-}\n" `shouldBe` Nothing

  describe "what is deliberately not normalized" $ do
    it "keeps blank lines inside a comment" $
      bodies "module M where\n{- one\n\n\n   two -}\nx = 1\n"
        `shouldBe` [["{- one", "", "", "   two -}"]]
    it "does not escape a Haddock trigger" $
      bodies "module M where\nx = 1\n\n-- | not attached to anything\n"
        `shouldBe` [["-- | not attached to anything"]]

  describe "what a comment knows of the lines around it" $ do
    it "knows what is on the line above it" $ do
      commentAbove (one "-- top\nmodule M where\n") `shouldBe` TopOfFile
      commentAbove (one "module M where\n\n-- note\nx = 1\n")
        `shouldBe` BlankLine
      commentAbove (one "module M where\nx = 1\n  -- note\n")
        `shouldBe` ContentAt 1 6

    it "knows the nearest line above it that holds its column" $ do
      commentBackTo (one "module M where\nf x =\n  g x\n  -- note\n")
        `shouldBe` Just (3, 3)
      commentBackTo (one "module M where\nf =\n      g\n  -- note\n")
        `shouldBe` Just (2, 1)
      commentBackTo (one "module M where\nf = 1\n\n-- note\n")
        `shouldBe` Nothing

    it "knows where the code under it resumes" $ do
      commentNextLine (one "module M where\n-- note\n\nx = 1\n")
        `shouldBe` Just (4, 1)
      commentNextLine (one "module M where\nx = 1\n-- note\n")
        `shouldBe` Nothing

    it "has the empty lines around it its author left" $ do
      gaps "module M where\n\n-- note\n\nx = 1\n" `shouldBe` [(True, True)]
      gaps "module M where\nx = 1\n-- note\ny = 2\n"
        `shouldBe` [(False, False)]

    it "keeps the empty line cpp joins to it where cpp is on" $ do
      let joining = "module M where\n-- note \\\n\nx = 1\n"
      fmap commentJoined (commentsIn ("{-# LANGUAGE CPP #-}\n" <> joining))
        `shouldBe` [False, True]
      fmap commentJoined (commentsIn joining) `shouldBe` [False]

    it "knows where code before it stops, and if that opens a bracket" $ do
      fmap
        (\c -> (commentCodeBeforeStopsAt c, commentFirstInBrackets c))
        (commentsIn "module M where\nx = 1 -- note\n")
        `shouldBe` [(Just 6, False)]
      fmap
        commentFirstInBrackets
        (commentsIn "module M where\nxs =\n  [ -- note\n    1\n  ]\n")
        `shouldBe` [True]

  describe "a Haddock that comes back as ordinary comments" $ do
    it "is one comment a line, each with its trigger escaped" $ do
      let src = "module M where\nx = 1\n\n-- | one\n-- two\n"
      fmap
        (\c -> (renderComment c, commentStyle c))
        (asOrdinary (linesOf src) =<< commentsIn src)
        `shouldBe` [("-- \\| one", LineComment), ("-- two", LineComment)]

    it "is one comment where it was written between brackets" $ do
      let src = "module M where\nx = 1\n\n{- | one\n   two -}\n"
      fmap
        (\c -> (NE.head (commentBody c), commentStyle c))
        (asOrdinary (linesOf src) =<< commentsIn src)
        `shouldBe` [("{- \\| one", BlockComment)]

    it "has a space put before a trigger written against its opener" $ do
      let src = "module M where\nx = 1\n\n{-| one -}\n"
      fmap renderComment (asOrdinary (linesOf src) =<< commentsIn src)
        `shouldBe` ["{- \\| one -}"]

    it "says that its trigger was escaped" $ do
      let src = "module M where\nx = 1\n\n-- | one\n-- note\n"
      fmap triggerEscaped (asOrdinary (linesOf src) =<< commentsIn src)
        `shouldBe` [True, False]
      fmap triggerEscaped (commentsIn src) `shouldBe` [False]

  describe "lines as the lexer reads them" $ do
    it "take a Haddock written as -- lines to run on under it" $ do
      fmap opensLineHaddock ["-- | a", "-- ^ a", "-- $name"]
        `shouldBe` [True, True, True]
      fmap opensLineHaddock ["-- * Heading", "-- a", "{- | a -}"]
        `shouldBe` [False, False, False]

    it "take a Haddock to open, but for a heading or a bracketed chunk" $ do
      fmap opensHaddock ["-- | a", "{- | a -}", "{-^ a -}", "-- $name"]
        `shouldBe` [True, True, True, True]
      fmap
        opensHaddock
        ["-- * Heading", "{- $name -}", "{-# INLINE f #-}", "-- a"]
        `shouldBe` [False, False, False, False]

    it "take any -- line but a divider or chunk to carry a Haddock on" $ do
      fmap continuesHaddock ["-- more", "--"] `shouldBe` [True, True]
      fmap continuesHaddock ["--- x", "-- $name", "x = 1"]
        `shouldBe` [False, False, False]

    it "take three dashes or more and nothing else for a divider" $ do
      fmap isDivider ["---", "--------"] `shouldBe` [True, True]
      fmap isDivider ["--", "-- a", "---a"] `shouldBe` [False, False, False]

  describe "the remark a comment carries on" $ do
    it "is the one it is lined up under" $
      carriedOn "module M where\nx = 1 -- one\n      -- two\n"
        `shouldBe` Just (2, 7)

    it "is the one on the line whose start it is lined up under" $
      carriedOn "module M where\nx = 1 -- one\n-- two\n"
        `shouldBe` Just (2, 7)

    it "is none where it is lined up under neither" $
      carriedOn "module M where\nx = 1 -- one\n  -- two\n"
        `shouldBe` Nothing

    it "is found through the comments lined up between them" $
      carriedOn
        ( "module M where\nx = 1 -- one\n"
            <> "      -- two\n      -- three\n"
        )
        `shouldBe` Just (2, 7)

    it "is none where the remark closes itself" $
      carriedOn "module M where\nx = 1 {- one -}\n      -- two\n"
        `shouldBe` Nothing

  describe "a block comment with a conditional inside" $
    it "is read from the module as written, not the configuration" $ do
      let written =
            "module M where\n{- one\n#if X\ntwo\n#endif\n-}\nx = 1\n"
          configured = "module M where\n{- one\n\n\n\n-}\nx = 1\n"
      fmap
        (NE.toList . commentBody . transcendentComment (linesOf written))
        (commentsIn configured)
        `shouldBe` [["{- one", "#if X", "two", "#endif", "-}"]]

  describe "comments taken together" $ do
    it "run on where one is right under another at its column" $
      fmap
        (bimap renderComment renderComment)
        (commentRuns (commentsIn underOneAnother))
        `shouldBe` IntMap.fromList
          [ (2, ("-- a", "-- b")),
            (3, ("-- a", "-- b")),
            (4, ("-- c", "-- c"))
          ]

    it "are the ones written inside a region" $
      fmap
        renderComment
        ( commentsWithin
            (mkSpan (3, 1) (4, 80))
            (commentsIn underOneAnother)
        )
        `shouldBe` ["-- b", "-- c"]

  describe "a comment put back together"
    $ it "has its lines joined with newlines"
    $ renderComment <$> commentsIn "module M where\n{- one\n   two -}\nx = 1\n"
      `shouldBe` ["{- one\n   two -}"]

  withEachSettings $ \settings -> describe "attachment" $ do
    let render = printDoc settings
        step = indentedBy settings
    it "puts a comment before the node it precedes" $
      let c = one "module M where\n-- note\nx = 1\n"
          d = located (Just (mkSpan (3, 1) (3, 5))) (txt "x = 1")
       in render (attachComments [c] d) `shouldBe` "-- note\nx = 1\n"

    it "keeps a trailing comment on the same line" $
      let c = one "module M where\nx = 1 -- note\n"
          d = located (Just (mkSpan (2, 1) (2, 6))) (txt "x = 1")
       in render (attachComments [c] d) `shouldBe` "x = 1 -- note\n"

    it "descends into the node that contains the comment" $
      let c = one "module M where\nx =\n  -- note\n  1\n"
          inner = located (Just (mkSpan (4, 3) (4, 4))) (txt "1")
          d =
            located
              (Just (mkSpan (2, 1) (4, 4)))
              (txt "x =" >+> newline <> inner)
       in render (attachComments [c] d)
            `shouldBe` "x =\n" <> step 1 <> "-- note\n" <> step 1 <> "1\n"

    it "appends a comment that follows every node rather than dropping it" $
      let c = one "module M where\nx = 1\n-- after\n"
          d = located (Just (mkSpan (2, 1) (2, 6))) (txt "x = 1")
       in render (attachComments [c] d) `shouldBe` "x = 1\n-- after\n"

    it "reaches inside a variant, whichever branch renders" $
      let c = one "module M where\nx = 1 -- note\n"
          n = located (Just (mkSpan (2, 1) (2, 6))) (txt "x = 1")
          d = variant n (txt "(" <> n <> txt ")")
       in ( countOf "-- note" (render (flat (attachComments [c] d))),
            countOf "-- note" (render (broken (attachComments [c] d)))
          )
            `shouldBe` (1, 1)

    it "places a comment inside an empty construct" $
      let c = one "module M where\nx = [ -- note\n  ]\n"
          d =
            located (Just (mkSpan (2, 5) (3, 4))) $
              txt "[" <> emptyAnchor (mkSpan (3, 4) (3, 4)) <> txt "]"
       in render (attachComments [c] d) `shouldBe` "[ -- note\n]\n"

    it "emits every comment exactly once" $
      let cs = commentsIn "module M where\n-- a\nx = 1 -- b\n-- c\ny = 2\n"
          d = located (Just (mkSpan (3, 1) (5, 6))) (txt "code")
          out = render (attachComments cs d)
       in ( length cs,
            countOf "-- a" out,
            countOf "-- b" out,
            countOf "-- c" out
          )
            `shouldBe` (3, 1, 1, 1)

----------------------------------------------------------------------------
-- Helpers

-- | The first comment of a module.
one :: Text -> Comment
one src = case commentsIn src of
  (c : _) -> c
  [] -> error "the test input had no comments"

-- | How many times a text occurs in another.
countOf :: Text -> Text -> Int
countOf needle = length . T.breakOnAll needle

-- | The lines of each comment of a module.
bodies :: Text -> [[Text]]
bodies = fmap (NE.toList . commentBody) . commentsIn

-- | The bodies a doc comment comes out with once its trigger is tidied.
widened :: Text -> [[Text]]
widened = fmap (NE.toList . commentBody . widenTrigger) . commentsIn

-- | Whether each comment of a module follows code on its line.
trailings :: Text -> [Bool]
trailings = fmap commentTrailing . commentsIn

-- | Whether code follows each comment of a module on its closing line.
followeds :: Text -> [Bool]
followeds = fmap commentFollowed . commentsIn

-- | The line a module's header ends on, if it ends before the module does.
headerLine :: Text -> Maybe Int
headerLine = fmap spanStartLine . pmHeaderEnd . parsed

-- | Whether each comment of a module has an empty line above it and below
-- it.
gaps :: Text -> [(Bool, Bool)]
gaps = fmap (\c -> (commentGapAbove c, commentGapBelow c)) . commentsIn

-- | The remark the last comment of a module carries on, by its line and
-- column.
carriedOn :: Text -> Maybe (Int, Int)
carriedOn src = carriedOnFrom cs =<< listToMaybe (reverse cs)
  where
    cs = commentsIn src

-- | Comments at one column, two right under one another, and one further
-- in.
underOneAnother :: Text
underOneAnother = "module M where\n-- a\n-- b\n  -- c\nx = 1\n"
