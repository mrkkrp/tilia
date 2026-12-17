{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The vocabulary printing code is written in.
module Tilia.Doc.CombinatorsSpec (spec) where

import Data.Choice (pattern Don't)
import Test.Hspec
import Test.QuickCheck (property, (===))
import Prelude hiding (break)

import Tilia.Doc
import Tilia.Doc.Combinators
import Tilia.Gen
import Tilia.Span
import Tilia.TestUtils (indentedBy, withEachSettings)

spec :: Spec
spec = withEachSettings $ \settings -> do
  let out = printDoc settings (Don't #unboxedSumOrTuples)
      step = indentedBy settings
  describe "groups" $ do
    it "becomes a space when flat" $
      out (flat (txt "a" <> break <> txt "b")) `shouldBe` "a b\n"
    it "becomes a break when broken" $
      out (broken (txt "a" <> break <> txt "b")) `shouldBe` "a\nb\n"
    it "leaves nothing when flat" $
      out (flat (txt "(" <> break' <> txt "b")) `shouldBe` "(b\n"
    it "becomes a break when broken, leaving nothing behind" $
      out (broken (txt "a" <> break' <> txt "b")) `shouldBe` "a\nb\n"
    it "lets an inner group override the enclosing layout" $
      out (flat (txt "a" <> broken (break <> txt "b")))
        `shouldBe` "a\nb\n"
    it "starts a new line whatever the enclosing layout" $
      out (flat (txt "a" <> newline <> txt "b")) `shouldBe` "a\nb\n"

  describe "variant" $ do
    it "takes the first branch when flat" $
      out (flat (variant (txt "one") (txt "many"))) `shouldBe` "one\n"
    it "takes the second branch when broken" $
      out (broken (variant (txt "one") (txt "many"))) `shouldBe` "many\n"

  describe "combining" $ do
    it "separates with commaSep when flat" $ do
      out (flat (commaSep TrailingCommas [txt "a", txt "b", txt "c"]))
        `shouldBe` "a, b, c\n"
      out (flat (commaSep LeadingCommas [txt "a", txt "b", txt "c"]))
        `shouldBe` "a, b, c\n"
    it "keeps trailing commas on the line above when broken" $
      out (broken (commaSep TrailingCommas [txt "a", txt "b"]))
        `shouldBe` "a,\nb\n"
    it "starts the line below with a leading comma when broken" $
      out (broken (commaSep LeadingCommas [txt "a", txt "b"]))
        `shouldBe` "a\n, b\n"
    it "handles an empty list" $
      out (flat (commaSep TrailingCommas [])) `shouldBe` ""
    it "handles a single element" $
      out (broken (commaSep LeadingCommas [txt "a"])) `shouldBe` "a\n"
    it "puts a separating comma before what follows" $
      out
        ( broken
            ( txt "  "
                <> align (txt "a" <> separatingComma LeadingCommas <> txt "b")
            )
        )
        `shouldBe` "  a\n, b\n"
    it "lines items up after a lead-in" $ do
      let items = [txt "a", txt "b"]
      out (broken (commaSepAfter TrailingCommas "|" items))
        `shouldBe` "| a,\n  b\n"
      out (broken (commaSepAfter LeadingCommas "|" items))
        `shouldBe` "| a\n, b\n"
    it "joins with a separator" $
      out (flat (sepBy newline [txt "a", txt "b"])) `shouldBe` "a\nb\n"
    it "takes back a space before a comma or a semicolon" $ do
      out (txt "a" <> space <> comma) `shouldBe` "a,\n"
      out (txt "a" <> space <> semicolon) `shouldBe` "a;\n"
    it "keeps a space before the comma of a tuple section" $
      out (txt "a" <> space <> sectionComma) `shouldBe` "a ,\n"

  describe "brackets" $ do
    it "adds nothing when flat" $
      out
        ( flat
            ( parens
                (Nothing, Nothing)
                (commaSep TrailingCommas [txt "a", txt "b"])
            )
        )
        `shouldBe` "(a, b)\n"
    it "keeps the opening bracket company when broken" $
      out
        ( broken
            ( parens
                (Nothing, Nothing)
                (commaSep TrailingCommas [txt "a", txt "b"])
            )
        )
        `shouldBe` "( a,\n  b\n)\n"
    it "lines the body up under itself" $ do
      let items = [txt "a", txt "b", txt "c"]
      out
        ( broken
            ( bracketWith
                0
                (Nothing, Nothing)
                "["
                "]"
                (commaSep TrailingCommas items)
            )
        )
        `shouldBe` "[ a,\n  b,\n  c\n]\n"
    it "keeps the closing bracket in when asked" $ do
      let items = [txt "a", txt "b"]
      out
        ( broken
            ( bracketWith
                1
                (Nothing, Nothing)
                "("
                ")"
                (commaSep TrailingCommas items)
            )
        )
        `shouldBe` "( a,\n  b\n" <> step 1 <> ")\n"
    it "puts leading commas under the opening bracket" $
      out (broken (ledByCommas 0 [txt "a", txt "b", txt "c"]))
        `shouldBe` "[ a\n, b\n, c\n]\n"
    it
      "puts leading commas under the first item where the closing bracket goes a step in"
      $ out (broken (ledByCommas 1 [txt "a", txt "b"]))
        `shouldBe` "[ a\n  , b\n" <> step 1 <> "]\n"
    it "adds nothing to leading commas when flat" $
      out (flat (ledByCommas 0 [txt "a", txt "b"]))
        `shouldBe` "[a, b]\n"
    it "hugs what a bracket pair holds, braces included" $
      out (flat (bracketWith 0 (Nothing, Nothing) "{" "}" (txt "a" <> space)))
        `shouldBe` "{a}\n"
    it "keeps a space before a closing bracket held off what it closes" $
      out (txt "a" <> space <> closingAt Nothing "}") `shouldBe` "a }\n"
    it "renders an empty bracket pair flat" $
      out (flat (bracketWith 0 (Nothing, Nothing) "[" "]" mempty))
        `shouldBe` "[]\n"
    it "spaces the unboxed pair" $
      out
        ( flat
            ( spacedBracket
                0
                0
                (Nothing, Nothing)
                "(#"
                "#)"
                (commaSep TrailingCommas [txt "a", txt "b"])
            )
        )
        `shouldBe` "(# a, b #)\n"
    it "gives a spaced pair its own lines when broken" $
      out
        ( broken
            ( spacedBracket
                0
                0
                (Nothing, Nothing)
                "(#"
                "#)"
                (commaSep TrailingCommas [txt "a", txt "b"])
            )
        )
        `shouldBe` "(#\n" <> step 1 <> "a,\n" <> step 1 <> "b\n#)\n"
    it "wraps in backticks" $
      out (flat (backticks (txt "div"))) `shouldBe` "`div`\n"

  describe "attach" $ do
    it "hands over the line when hanging" $
      out (broken (txt "=" <> attach Hanging (txt "do" >+> newline <> txt "s")))
        `shouldBe` "= do\n" <> step 1 <> "s\n"
    it "breaks when normal" $
      out (broken (txt "=" >+> attach Normal (txt "f" <> space <> txt "x")))
        `shouldBe` "=\n" <> step 1 <> "f x\n"
    it "stays on one line when flat, either way" $ do
      out (flat (txt "=" <> attach Normal (txt "x"))) `shouldBe` "= x\n"
      out (flat (txt "=" <> attach Hanging (txt "x"))) `shouldBe` "= x\n"

  describe "relations" $ do
    it "begins a line a step right of the line the part before begins on" $
      out (broken (txt "f" <> space <> (txt "g" >+> newline <> txt "x")))
        `shouldBe` "f g\n" <> step 1 <> "x\n"
    it "takes a step from the line the part before begins" $
      out (broken (txt "f" >+> newline <> (txt "g" >+> newline <> txt "x")))
        `shouldBe` "f\n" <> step 1 <> "g\n" <> step 2 <> "x\n"
    it "lines up what takes no step there" $
      out
        ( broken
            ( txt "|"
                <> DAligned 3 (txt "   " <> (txt "g" >+> newline <> txt "x"))
            )
        )
        `shouldBe` "|   g\n    " <> step 1 <> "x\n"

  describe "inclusion" $ do
    it "includes when the condition holds" $
      out (flat (txt "a" <> includeWhen True (space <> txt "b")))
        `shouldBe` "a b\n"
    it "omits when it does not" $
      out (flat (txt "a" <> includeWhen False (space <> txt "b")))
        `shouldBe` "a\n"
    it "inverts with includeUnless" $
      out (flat (includeUnless True (txt "a"))) `shouldBe` ""

  describe "regions" $ do
    it "leave the output as it is where a part is located" $
      property $ \(AnyDoc d) (AnySpan s) ->
        out (located (Just s) d) === out d
    it "leave the output as it is where a part is fenced" $
      property $ \(AnyDoc d) (AnySpan s) ->
        out (fence (Just s) d) === out d
    it "print nothing as an empty anchor" $
      property $ \(AnyDoc a) (AnyDoc b) (AnySpan s) ->
        out (broken (a <> emptyAnchor s <> b)) === out (broken (a <> b))

-- | Items in square brackets, with leading commas, each written on a line
-- of its own.
ledByCommas ::
  -- | Where the closing bracket goes.
  Int ->
  -- | The items.
  [Doc] ->
  Doc
ledByCommas closing =
  commaBracketWith LeadingCommas closing (Nothing, Nothing) "[" "]"
    . commaSep LeadingCommas
    . zipWith (\l -> located (Just (mkSpan (l, 3) (l, 4)))) [1 ..]
