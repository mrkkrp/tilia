{-# LANGUAGE OverloadedStrings #-}

-- | Literate modules.
module Tilia.LiterateSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import Tilia.Literate

spec :: Spec
spec = do
  describe "what takes the code out of a file" $ do
    it "is unlit for a literate module with bird tracks or code blocks" $ do
      literateStyle "A.lhs" "> module A where\n" `shouldBe` Just Unlit
      literateStyle "A.lhs" "\\begin{code}\nmodule A where\n\\end{code}\n"
        `shouldBe` Just Unlit
      literateStyle "A.lhs" "Nothing but prose.\n" `shouldBe` Just Unlit

    it "is markdown-unlit for a literate module whose only code is fenced" $
      literateStyle "A.lhs" "```haskell\nmodule A where\n```\n"
        `shouldBe` Just MarkdownUnlit

    it "is markdown-unlit for a Markdown file" $ do
      literateStyle "README.md" "" `shouldBe` Just MarkdownUnlit
      literateStyle "docs/A.markdown" "" `shouldBe` Just MarkdownUnlit

    it "is nothing for a module that is not literate" $
      literateStyle "A.hs" "> module A where\n" `shouldBe` Nothing

  describe "reading a Markdown file"
    $ it "takes only the code of haskell blocks, less ignored ones"
    $ literateModule
      ( readLiterate MarkdownUnlit . T.unlines $
          [ "# Heading",
            "> quote",
            "```haskell",
            "module A where",
            "```",
            "```bash",
            "echo",
            "```",
            "```haskell ignore",
            "f = ...",
            "```",
            "```haskell",
            "g = 1",
            "```"
          ]
      )
      `shouldBe` T.unlines
        [ "",
          "",
          "",
          "module A where",
          "{- TILIA_PROSE 0",
          "",
          "",
          "",
          "",
          "",
          "",
          "-}",
          "g = 1"
        ]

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

-- | Read a literate module out of its lines, as @unlit@ does.
literate :: [Text] -> Literate
literate = readLiterate Unlit . T.unlines
