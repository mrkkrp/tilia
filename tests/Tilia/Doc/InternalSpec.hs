{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The rendering engine: what it makes of each primitive, and what holds
-- of every document it renders.
module Tilia.Doc.InternalSpec (spec) where

import Data.Char (isSpace)
import Data.Choice (pattern Do, pattern Don't)
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec
import Test.QuickCheck
import Prelude hiding (break)

import Tilia.Doc
import Tilia.Doc.Combinators
import Tilia.Gen
import Tilia.Settings (Settings (..))
import Tilia.Span
import Tilia.TestUtils (indentedBy, withEachSettings)

spec :: Spec
spec = withEachSettings $ \settings -> do
  let out = printDoc settings (Don't #unboxedSumOrTuples)
      unboxed = printDoc settings (Do #unboxedSumOrTuples)
      step = indentedBy settings
      apart = newline <> declDelimiter DeclSeparate
      limit = settingsColumnLimit settings
      group' d = frangible (txt "f" <> break <> d)
  describe "atoms" $ do
    it "renders nothing for an empty document" $
      out mempty `shouldBe` ""
    it "terminates output with a newline" $
      out (txt "x") `shouldBe` "x\n"
    it "collapses repeated spaces" $
      out (txt "a" <> space <> space <> txt "b") `shouldBe` "a b\n"
    it "drops a space before a line break" $
      out (txt "a" <> space <> newline <> txt "b") `shouldBe` "a\nb\n"
    it "drops a leading space" $
      out (space <> txt "a") `shouldBe` "a\n"
    it "ignores an empty fragment" $
      out (txt "a" <> txt "" <> txt ",") `shouldBe` "a,\n"

  describe "tokens" $ do
    it "keeps apart what would run into one operator, Unicode or not" $ do
      out (txt "-" <> txt "-x") `shouldBe` "- -x\n"
      out (txt "∀" <> txt ".") `shouldBe` "∀ .\n"
    it "keeps apart what would run into one name" $ do
      out (txt "f" <> txt "x") `shouldBe` "f x\n"
      out (txt "x'" <> txt "y") `shouldBe` "x' y\n"
    it "keeps apart what would open a block comment or a character literal" $ do
      out (txt "{" <> txt "-x") `shouldBe` "{ -x\n"
      out (txt "'" <> txt "B'") `shouldBe` "' B'\n"
      out (txt "'[" <> txt "'a") `shouldBe` "'[ 'a\n"
    it "keeps # apart from a parenthesis where the two lex as a bracket" $ do
      unboxed (txt "(" <> txt "#" <> txt ")") `shouldBe` "( # )\n"
      unboxed (txt "(" <> txt "x#" <> txt ")") `shouldBe` "(x#)\n"
      out (txt "(" <> txt "#" <> txt ")") `shouldBe` "(#)\n"
    it "leaves a quoted type name whole" $
      out (txt "''" <> txt "T'") `shouldBe` "''T'\n"
    it "keeps nothing apart from the opening bracket of a quotation" $
      out (quotationOpeningAt Nothing "[|" <> txt "$x") `shouldBe` "[|$x\n"
    it "takes back a space laid out before text that hugs what precedes it" $
      out (txt "a" <> space <> closingAtHugging Nothing ")") `shouldBe` "a)\n"
    it "keeps a space it would take back where the two would lex as one" $
      out (txt "+++" <> space <> closingAtHugging Nothing "|]")
        `shouldBe` "+++ |]\n"
    it "counts a space taken back when it fits a group on a line" $
      let as = T.replicate (limit - 3) "a"
       in out (group' (txt as <> space <> closingAtHugging Nothing ")"))
            `shouldBe` "f " <> as <> ")\n"
    it "counts a space kept apart when it fits a group on a line" $
      let (as, as') = T.splitAt (limit `div` 2) (T.replicate (limit - 4) "a")
       in out (group' (txt as <> space <> txt as' <> txt "b"))
            `shouldBe` "f\n" <> as <> " " <> as' <> " b\n"

  describe "blank lines" $ do
    it "collapses runs" $
      out (txt "a" <> apart <> apart <> txt "b")
        `shouldBe` "a\n\nb\n"
    it "drops a leading blank line" $
      out (apart <> txt "a") `shouldBe` "a\n"
    it "drops a trailing blank line" $
      out (txt "a" <> apart) `shouldBe` "a\n"
    it "separates when there is content on both sides" $
      out (txt "a" <> apart <> txt "b") `shouldBe` "a\n\nb\n"
    it "leaves none for any number of newlines" $ do
      out (txt "a" <> newline <> newline <> txt "b")
        `shouldBe` "a\nb\n"
      out (txt "a" <> mconcat (replicate 8 newline) <> txt "b")
        `shouldBe` "a\nb\n"
    it "leaves one for newlines and delimiters that keep things apart" $
      out (txt "a" <> newline <> apart <> newline <> apart <> txt "b")
        `shouldBe` "a\n\nb\n"
    it "leaves none for a delimiter that keeps things together" $
      out (txt "a" <> newline <> declDelimiter DeclJoined <> txt "b")
        `shouldBe` "a\nb\n"
    it "leaves none for a delimiter in the middle of a line" $
      out (txt "a;" <> space <> declDelimiter DeclSeparate <> txt "b")
        `shouldBe` "a; b\n"
    it "still breaks once for a single newline" $
      out (txt "a" <> newline <> txt "b") `shouldBe` "a\nb\n"

  describe "indentation" $ do
    it "indents by one step" $
      out (broken (txt "a" >+> break <> txt "b"))
        `shouldBe` "a\n" <> step 1 <> "b\n"
    it "nests relative to the enclosing level" $
      out (broken (txt "a" >+> break <> (txt "b" >+> break <> txt "c")))
        `shouldBe` "a\n" <> step 1 <> "b\n" <> step 2 <> "c\n"
    it "aligns to the current column" $
      out (broken (txt "ab" <> space <> align (txt "c" <> break <> txt "d")))
        `shouldBe` "ab c\n   d\n"
    it "leaves no trailing whitespace on an empty line" $
      out (broken (stepIn (txt "a" <> apart <> txt "b")))
        `shouldBe` step 1 <> "a\n\n" <> step 1 <> "b\n"
    it "does not indent a line with nothing on it" $
      out (broken (stepIn (txt "a" <> newline)))
        `shouldBe` step 1 <> "a\n"
    it
      "puts held-back text that spills onto lines of its own at the line's indentation"
      $ out (stepIn (txt "  a" <> held "-- x" <> held "-- y" <> newline))
        `shouldBe` step 1 <> "  a -- x\n" <> step 1 <> "-- y\n"
    it "lines spilled held-back text up with what was held back before it" $
      out (stepIn (txt "  a" <> held "-- x" <> underPrevious "-- y" <> newline))
        `shouldBe` step 1 <> "  a -- x\n" <> step 1 <> "    -- y\n"
    it "lines it up with what was held back before it where that spilled too" $
      out
        ( stepIn
            ( txt "  a"
                <> held "-- x"
                <> held "-- y"
                <> underPrevious "-- z"
                <> newline
            )
        )
        `shouldBe` step 1
          <> "  a -- x\n"
          <> step 1
          <> "-- y\n"
          <> step 1
          <> "-- z\n"

  describe "alignments" $ do
    it "begin their lines at the column they begin at" $
      out (txt "ab" <> space <> DAligned 0 (txt "c" <> newline <> txt "d"))
        `shouldBe` "ab c\n   d\n"
    it "begin their lines so many columns right of that" $
      out (txt "ab" <> space <> DAligned 1 (txt "c" <> newline <> txt "d"))
        `shouldBe` "ab c\n    d\n"

  describe "margin notes" $ do
    it "go to the margin right above a directive" $
      out
        ( stepIn
            ( txt "a"
                <> newline
                <> DCppMarginNote (txt "-- x")
                <> newline
                <> directive
            )
        )
        `shouldBe` step 1 <> "a\n-- x\n#if X\n"
    it "go to the margin together when several are right above a directive" $
      out
        ( stepIn
            ( DCppMarginNote (txt "-- x")
                <> newline
                <> DCppMarginNote (txt "-- y")
                <> newline
                <> directive
            )
        )
        `shouldBe` "-- x\n-- y\n#if X\n"
    it "stay indented when a blank line is between them and a directive" $
      out (stepIn (DCppMarginNote (txt "-- x") <> apart <> directive))
        `shouldBe` step 1 <> "-- x\n\n#if X\n"
    it "stay indented with no directive under them" $
      out (stepIn (DCppMarginNote (txt "-- x") <> newline <> txt "a"))
        `shouldBe` step 1 <> "-- x\n" <> step 1 <> "a\n"
    it "stay where they are on a line something else began" $
      out
        ( stepIn
            ( txt "a"
                <> space
                <> DCppMarginNote (txt "-- x")
                <> newline
                <> directive
            )
        )
        `shouldBe` step 1 <> "a -- x\n#if X\n"
    it "stay indented when something else follows them on their line" $
      out
        ( stepIn
            ( DCppMarginNote (txt "{- x -}")
                <> space
                <> txt "a"
                <> newline
                <> directive
            )
        )
        `shouldBe` step 1 <> "{- x -} a\n#if X\n"

  describe "output shape" $ do
    it "never leaves trailing whitespace on a line" $
      property $ \(AnyDoc d) ->
        let ls = T.lines (out d)
         in counterexample (show ls) (all (\l -> l == T.stripEnd l) ls)

    it "is empty or ends in exactly one newline" $
      property $ \(AnyDoc d) ->
        let t = out d
         in T.null t || (T.isSuffixOf "\n" t && not (T.isSuffixOf "\n\n" t))

    it "never begins with a blank line" $
      property $ \(AnyDoc d) ->
        let t = out d
         in not (T.isPrefixOf "\n" t)

    it "never carries two blank lines in a row" $
      property $ \(AnyDoc d) ->
        let ls = T.lines (out d)
            pairs = zip ls (drop 1 ls)
         in counterexample
              (show ls)
              (not (any (\(a, b) -> T.null a && T.null b) pairs))

  describe "content" $
    it "emits exactly the text it was given, and nothing else" $
      property $ \(PlainDoc d) ->
        let expected = squash (T.concat (docTexts d))
            actual = squash (out d)
         in counterexample (show (expected, actual)) (expected == actual)

  describe "layout" $ do
    it "keeps a flat document on one line" $
      property $ \(FlatSafeDoc d) ->
        let t = out (flat d)
         in counterexample (show t) (length (T.lines t) <= 1)

  describe "monoid" $ do
    it "renders associatively" $
      property $ \(AnyDoc a) (AnyDoc b) (AnyDoc c) ->
        out (broken ((a <> b) <> c)) === out (broken (a <> (b <> c)))

    it "has mempty as a rendering identity" $
      property $ \(AnyDoc d) -> do
        out (broken (mempty <> d)) === out (broken d)
          .&&. out (broken (d <> mempty)) === out (broken d)

-- | A step in from an empty part placed right before it, so from the
-- indentation in force.
stepIn :: Doc -> Doc
stepIn d = ref mempty <> indent 1 (ptr mempty) d

held, underPrevious :: Text -> Doc
held =
  DComment (HeldBack SpillAtIndentation) (mkSpan (1, 1) (1, 1)) . DText Plain
underPrevious =
  DComment (HeldBack SpillUnderPrevious) (mkSpan (1, 1) (1, 1)) . DText Plain

directive :: Doc
directive = DCppDirective (mkSpan (9, 1) (9, 6)) "if X"

-- | Everything that is not whitespace, in order.
--
-- Whitespace is exactly what the engine is entitled to add, move and
-- remove; what remains is what it must not touch.
squash :: Text -> Text
squash = T.filter (not . isSpace)
