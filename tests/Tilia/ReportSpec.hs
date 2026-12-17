{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a run prints once it is over.
module Tilia.ReportSpec (spec) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath ((</>))
import System.IO (Handle, IOMode (WriteMode), withFile)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Tilia.Cpp (CppError (..))
import Tilia.Fixity
  ( Direction (..),
    Fixity (..),
    NonEmptyModuleChain (..),
    OpName (..),
  )
import Tilia.Fixity.Scope (Unknown (..))
import Tilia.Format (Outcome (..))
import Tilia.Format.Error (FormatError (..))
import Tilia.Parser (parseModule)
import Tilia.Report
import Tilia.Terminal (outputWidth)
import Tilia.Terminal.Palette
  ( Color (Bad),
    Coloration (..),
    Palette (..),
    getPalette,
  )
import Tilia.TestUtils
  ( decline,
    failure,
    ghc2021Defaults,
    withEnvironment,
    withStreams,
  )

spec :: Spec
spec = do
  describe "the summary an inplace run prints" $ do
    it "counts the files it formatted, indented, by extension" $
      reportOut
        ( inplaceReport
            (Palette Plain Plain)
            [("A.hs", Unchanged), ("B.hs", Changed "a" "b")]
        )
        `shouldBe` "  [✓] Formatted 2 .hs files\n"

    it "counts each extension on its own line, in a settled order" $
      reportOut
        ( inplaceReport
            (Palette Plain Plain)
            [ ("C.hsig", Unchanged),
              ("A.hs", Unchanged),
              ("B.hs-boot", Unchanged)
            ]
        )
        `shouldBe` T.unlines
          [ "  [✓] Formatted 1 .hs file",
            "  [✓] Formatted 1 .hs-boot file",
            "  [✓] Formatted 1 .hsig file"
          ]

    it "says file rather than files when there is one" $
      reportOut (inplaceReport (Palette Plain Plain) [("A.hs", Unchanged)])
        `shouldBe` "  [✓] Formatted 1 .hs file\n"

    it "counts neither a decline nor a failure among the formatted" $
      reportOut
        ( inplaceReport
            (Palette Plain Plain)
            [("A.hs", Unchanged), ("B.hs", decline), ("C.hs", failure)]
        )
        `shouldBe` "  [✓] Formatted 1 .hs file\n"

    it "says nothing at all about a run with no files" $
      inplaceReport (Palette Plain Plain) [] `shouldBe` Report "" []

  describe "the files a run did not format" $ do
    let mixed =
          [ ("b.hs", decline),
            ("a.hs", Failed (Unreadable "a.hs" "no such file")),
            ("c.hs-boot", decline)
          ]

    it "tallies declines and failures apart, and puts declines first" $
      filter
        (T.isInfixOf "] ")
        (reportErr (inplaceReport (Palette Plain Plain) mixed))
        `shouldBe` [ "  [=] Declined 1 .hs file",
                     "  [=] Declined 1 .hs-boot file",
                     "  [✗] Failed 1 .hs file"
                   ]

    it "gives a reason for every one of them" $
      length
        ( filter
            opensAReason
            (reportErr (inplaceReport (Palette Plain Plain) mixed))
        )
        `shouldBe` 3

    it "says what a file that would not settle did" $
      reportErr
        ( inplaceReport
            (Palette Plain Plain)
            [("A.hs", Failed (NotIdempotent "A.hs" "line 12 differs"))]
        )
        `shouldSatisfy` any
          (T.isInfixOf "A.hs is not idempotent: line 12 differs")

    it "names the file in the reason, once" $
      reportErr (inplaceReport (Palette Plain Plain) mixed)
        `shouldSatisfy` any (T.isInfixOf "cannot read a.hs: no such file")

    it "names a file once where one of its configurations does not parse" $
      case parseModule ghc2021Defaults "A.hs" "x = (" of
        Right _ -> expectationFailure "x = ( parsed"
        Left e -> do
          let said =
                flattened
                  (inplaceReport (Palette Plain Plain) [("A.hs", Declined why)])
              why = CppUnsupported "A.hs" (ConfigurationNotParsed [] e)
          said `shouldSatisfy` T.isInfixOf "will not format A.hs:"
          T.count "A.hs" said `shouldBe` 1

    it "orders the reasons by file, not by arrival" $
      reportErr (inplaceReport (Palette Plain Plain) mixed)
        `shouldBe` reportErr
          (inplaceReport (Palette Plain Plain) (reverse mixed))

    it "opens every case with a bullet" $
      filter
        opensAReason
        (reportErr (inplaceReport (Palette Plain Plain) mixed))
        `shouldSatisfy` all (T.isPrefixOf "    · ")

    it "lines a wrapped case up with the text of its bullet" $
      reportErr
        ( inplaceReport
            (Palette Plain Plain)
            [ ( "A.hs",
                Failed (Unreadable "A.hs" (T.replicate 20 "and more words "))
              )
            ]
        )
        `shouldSatisfy` \case
          (_tallyLine : opening : continuation : _) ->
            T.isPrefixOf "    · " opening
              && T.takeWhile (== ' ') continuation == "      "
          _ -> False

    it "lays an unsettled operator at the door of the run, not of the module" $
      flattened
        ( inplaceReport
            (Palette Plain Plain)
            [("A.hs", missing "Criterion.Main")]
        )
        `shouldSatisfy` T.isInfixOf
          "the fixity of <|> may be declared in Criterion.Main, which this run could not read"

    it "counts the modules when the answer could be in more than one" $
      flattened
        ( inplaceReport
            (Palette Plain Plain)
            [("A.hs", missingIn ["Criterion.Main", "Test.Tasty"])]
        )
        `shouldSatisfy` T.isInfixOf
          "may be declared in Criterion.Main or Test.Tasty, neither of which this run could read"

    it "names the module reading stopped at, not only the import above it" $
      flattened
        ( inplaceReport
            (Palette Plain Plain)
            [ ( "A.hs",
                missingThrough
                  [NonEmptyModuleChain ("Test.Hspec" :| ["Test.QuickCheck.Property"])]
              )
            ]
        )
        `shouldSatisfy` T.isInfixOf
          "may be declared in Test.Hspec → Test.QuickCheck.Property, which this run could not read"

    it "gives one answer once however many operators share it" $
      flattened
        ( inplaceReport
            (Palette Plain Plain)
            [("A.hs", missingTwice "Criterion.Main")]
        )
        `shouldSatisfy` T.isInfixOf
          "the fixities of <|> and <+> may be declared in Criterion.Main, which this run could not read"

    it "puts a comma before the and once there are three of them" $
      flattened
        ( inplaceReport
            (Palette Plain Plain)
            [("A.hs", missingAll ["<|>", "<+>", "<*>"] "Criterion.Main")]
        )
        `shouldSatisfy` T.isInfixOf
          "the fixities of <|>, <+>, and <*> may be declared in"

    it "leaves a pair without one" $
      flattened
        ( inplaceReport
            (Palette Plain Plain)
            [("A.hs", missingAll ["<|>", "<+>"] "Criterion.Main")]
        )
        `shouldSatisfy` T.isInfixOf
          "the fixities of <|> and <+> may be declared in"

    it "counts each answer's operators rather than the file's" $
      flattened (inplaceReport (Palette Plain Plain) [("A.hs", twoAnswers)])
        `shouldSatisfy` T.isInfixOf
          "the fixity of <|> may be declared in Criterion.Main, which this run \
          \could not read, and the fixity of <+> is infixl 6 in Left but infixr 5 \
          \in Right"

    it "names the imports that disagree and what each brings" $
      flattened (inplaceReport (Palette Plain Plain) [("A.hs", about "<+>")])
        `shouldSatisfy` T.isInfixOf
          "the fixity of <+> is infixl 6 in Left but infixr 5 in Right"

    it "gathers the imports that agree with one another" $
      flattened
        ( inplaceReport
            (Palette Plain Plain)
            [ ( "A.hs",
                disagreeing
                  (leftSix :| [rightFive, ("Middle", Fixity LeftAssoc 6)])
              )
            ]
        )
        `shouldSatisfy` T.isInfixOf
          "is infixl 6 in Left and Middle but infixr 5 in Right"

    it "lists three fixities the way it lists three of anything" $
      flattened
        ( inplaceReport
            (Palette Plain Plain)
            [ ( "A.hs",
                disagreeing
                  (leftSix :| [rightFive, ("Third", Fixity NoAssoc 4)])
              )
            ]
        )
        `shouldSatisfy` T.isInfixOf
          "is infixl 6 in Left, infixr 5 in Right, and infix 4 in Third"

    it "gives one disagreement once however many operators share it" $
      flattened
        ( inplaceReport
            (Palette Plain Plain)
            [ ( "A.hs",
                Declined
                  ( UnknownFixity
                      "A.hs"
                      [ ((Nothing, OpName "<|>"), Ambiguous (leftSix :| [rightFive])),
                        ((Nothing, OpName "<+>"), Ambiguous (leftSix :| [rightFive]))
                      ]
                  )
              )
            ]
        )
        `shouldSatisfy` T.isInfixOf
          "the fixities of <|> and <+> are infixl 6 in Left but infixr 5 in Right"

    it "keeps all of it off the stream the summary goes to" $
      reportOut (inplaceReport (Palette Plain Plain) mixed) `shouldBe` ""

    it "says the same about them in either command" $
      reportErr (checkReport (Palette Plain Plain) mixed)
        `shouldBe` reportErr (inplaceReport (Palette Plain Plain) mixed)

  describe "what a check run prints" $ do
    it "shows a diff for a file that would change" $
      reportOut
        (checkReport (Palette Plain Plain) [("A.hs", Changed "one\n" "two\n")])
        `shouldSatisfy` T.isInfixOf "--- a/A.hs"

    it "heads it the way git heads one" $
      reportOut
        (checkReport (Palette Plain Plain) [("A.hs", Changed "one\n" "two\n")])
        `shouldSatisfy` T.isInfixOf "diff --git a/A.hs b/A.hs"

    it "shows the removal and the addition" $ do
      let shown =
            reportOut
              ( checkReport
                  (Palette Plain Plain)
                  [("A.hs", Changed "one\n" "two\n")]
              )
      shown `shouldSatisfy` T.isInfixOf "-one"
      shown `shouldSatisfy` T.isInfixOf "+two"

    it "says nothing on standard output about a file it did not format" $
      reportOut
        ( checkReport
            (Palette Plain Plain)
            [("A.hs", Unchanged), ("B.hs", decline), ("C.hs", failure)]
        )
        `shouldBe` ""
    it "shows the line whose ending would change" $
      reportOut
        ( checkReport
            (Palette Plain Plain)
            [("A.hs", Changed "a\r\nb\nc\r\n" "a\r\nb\r\nc\r\n")]
        )
        `shouldSatisfy` T.isInfixOf "\n-b\n+b\r\n"

  describe "what a for-editor run prints" $ do
    it "prints the formatted module exactly, and nothing else" $
      stdinReport (Palette Plain Plain) "a\n" [("A.hs", Changed "a\n" "b\n")]
        `shouldBe` Report "b\n" []

    it "gives the module back as it was read where nothing changed" $
      stdinReport (Palette Plain Plain) "a\n" [("A.hs", Unchanged)]
        `shouldBe` Report "a\n" []

    it
      "gives the module back as it was read where it was declined, and says why"
      $ do
        let report = stdinReport (Palette Plain Plain) "a\n" [("A.hs", decline)]
        reportOut report `shouldBe` "a\n"
        T.unwords (fmap T.strip (reportErr report))
          `shouldSatisfy` T.isInfixOf "will not format A.hs"

    it "prints no module where it failed, and says why" $ do
      let report = stdinReport (Palette Plain Plain) "a\n" [("A.hs", failure)]
      reportOut report `shouldBe` ""
      reportErr report `shouldSatisfy` (not . null)

  describe "color" $ do
    it "leaves everything bare when there is nobody to see it" $
      reportOut (inplaceReport (Palette Plain Plain) [("A.hs", Unchanged)])
        `shouldSatisfy` (not . T.isInfixOf "\ESC")

    it "colors the tick and not the brackets around it" $
      reportOut (inplaceReport (Palette Colors Colors) [("A.hs", Unchanged)])
        `shouldSatisfy` T.isInfixOf "[\ESC[32m✓\ESC[0m]"

    it "colors the equals sign yellow" $
      reportErr (inplaceReport (Palette Colors Colors) [("A.hs", decline)])
        `shouldSatisfy` any (T.isInfixOf "[\ESC[33m=\ESC[0m]")

    it "sets the extension in the summary in bold" $
      reportOut (inplaceReport (Palette Colors Colors) [("A.hs", Unchanged)])
        `shouldSatisfy` T.isInfixOf "\ESC[1m.hs\ESC[0m"

    it "sets the file a case is about in bold, and nothing around it" $
      reportErr
        ( inplaceReport
            (Palette Colors Colors)
            [("src/A.hs", failureAbout "src/A.hs")]
        )
        `shouldSatisfy` any (T.isInfixOf "\ESC[1msrc/A.hs\ESC[0m")

    it "leaves the file bare when there is nobody to see it" $
      reportErr
        ( inplaceReport
            (Palette Plain Plain)
            [("src/A.hs", failureAbout "src/A.hs")]
        )
        `shouldSatisfy` all (not . T.isInfixOf "\ESC")

    it "sets an operator a message names in cyan" $
      reportErr (inplaceReport (Palette Colors Colors) [("A.hs", about "<|>")])
        `shouldSatisfy` any (T.isInfixOf "\ESC[36m<|>\ESC[0m")

    it "matches an operator as a whole word and not as a fragment" $ do
      let shown =
            T.unlines
              ( reportErr
                  (inplaceReport (Palette Colors Colors) [("A.hs", about ".")])
              )
      T.count "\ESC[36m" shown `shouldBe` 1
      shown `shouldSatisfy` T.isInfixOf "\ESC[1mA.hs\ESC[0m"

    it "leaves the operator bare when there is nobody to see it" $
      reportErr (inplaceReport (Palette Plain Plain) [("A.hs", about "<|>")])
        `shouldSatisfy` all (not . T.isInfixOf "\ESC")

    it "sets a module a message names in bold" $
      reportErr
        ( inplaceReport
            (Palette Colors Colors)
            [("A.hs", missing "Criterion.Main")]
        )
        `shouldSatisfy` any (T.isInfixOf "\ESC[1mCriterion.Main\ESC[0m")

    it "colors a module even where a comma follows it" $
      reportErr
        ( inplaceReport
            (Palette Colors Colors)
            [("A.hs", missing "Criterion.Main")]
        )
        `shouldSatisfy` any (T.isInfixOf "\ESC[1mCriterion.Main\ESC[0m,")

    it "colors the cross red" $
      reportErr (inplaceReport (Palette Colors Colors) [("A.hs", failure)])
        `shouldSatisfy` any (T.isInfixOf "[\ESC[31m✗\ESC[0m]")

    it "colors each stream as its coloration says" $ do
      let summary =
            inplaceReport
              (Palette Colors Plain)
              [("A.hs", Unchanged), ("B.hs", decline)]
          diffs =
            checkReport
              (Palette Plain Colors)
              [("A.hs", Changed "a\n" "b\n"), ("B.hs", decline)]
      reportOut summary `shouldSatisfy` T.isInfixOf "\ESC"
      reportErr summary `shouldSatisfy` all (not . T.isInfixOf "\ESC")
      reportOut diffs `shouldSatisfy` (not . T.isInfixOf "\ESC")
      reportErr diffs `shouldSatisfy` any (T.isInfixOf "\ESC")

    it "colors what goes to a terminal, and nothing else" $
      withEnvironment [("NO_COLOR", "")] . withTerminal $ \terminal ->
        withSystemTempDirectory "tilia-run" $ \dir ->
          withFile (dir </> "err") WriteMode $ \file ->
            withStreams terminal file getPalette
              `shouldReturn` Palette Colors Plain

    it "turns colors off for a NO_COLOR that is set, but not for an empty one" $
      withTerminal $ \terminal -> do
        withEnvironment
          [("NO_COLOR", "1")]
          (withStreams terminal terminal getPalette)
          `shouldReturn` Palette Plain Plain
        withEnvironment
          [("NO_COLOR", "")]
          (withStreams terminal terminal getPalette)
          `shouldReturn` Palette Colors Colors

  describe "how wide anything gets" $ do
    let sprawling =
          [ ("some/quite/deeply/nested/directory/Module.hs", decline),
            ("another/quite/deeply/nested/one/Module.hs", failure)
          ]
    it "never prints a line wider than it allows itself" $
      fmap T.length (reportErr (inplaceReport (Palette Plain Plain) sprawling))
        `shouldSatisfy` all (<= outputWidth)

    it "does the same when the reason is enormous" $
      fmap
        T.length
        ( reportErr
            ( inplaceReport
                (Palette Plain Plain)
                [ ( "A.hs",
                    Failed
                      (Unreadable "A.hs" (T.replicate 40 "and more words "))
                  )
                ]
            )
        )
        `shouldSatisfy` all (<= outputWidth)

    it "wraps what it says when it gives up, too" $
      fmap T.length (noted Plain ("✗", Bad) (T.replicate 40 "and more words "))
        `shouldSatisfy` all (<= outputWidth)

----------------------------------------------------------------------------
-- Helpers

-- | A terminal, the master side of a new pseudo-terminal.
withTerminal :: (Handle -> IO a) -> IO a
withTerminal = withFile "/dev/ptmx" WriteMode

-- | Is this the first line of an explanation rather than a continuation?
opensAReason :: Text -> Bool
opensAReason line = T.isPrefixOf "    " line && not (T.isPrefixOf "     " line)

-- | A failure that names the file it is about, as the real ones do.
failureAbout :: FilePath -> Outcome
failureAbout path = Failed (Unreadable path "no such file")

-- | A case about one operator whose fixity could not be settled.
about :: Text -> Outcome
about op =
  Declined
    ( UnknownFixity
        "A.hs"
        [((Nothing, OpName op), Ambiguous (leftSix :| [rightFive]))]
    )

-- | A case about @<+>@, which the imports bring in as given.
disagreeing :: NonEmpty (Text, Fixity) -> Outcome
disagreeing offers =
  Declined (UnknownFixity "A.hs" [((Nothing, OpName "<+>"), Ambiguous offers)])

-- | What two disagreeing imports bring.
leftSix, rightFive :: (Text, Fixity)
leftSix = ("Left", Fixity LeftAssoc 6)
rightFive = ("Right", Fixity RightAssoc 5)

-- | A case about an operator whose fixity is in a module we could not read.
missing :: Text -> Outcome
missing modName = missingIn [modName]

-- | The same, where more than one module could have declared it.
missingIn :: [Text] -> Outcome
missingIn = missingThrough . fmap (NonEmptyModuleChain . (:| []))

-- | Two operators with the one answer between them, which is said once.
missingTwice :: Text -> Outcome
missingTwice = missingAll ["<|>", "<+>"]

-- | Two operators with an answer each, so neither is a plurality.
twoAnswers :: Outcome
twoAnswers =
  Declined
    ( UnknownFixity
        "A.hs"
        [ ((Nothing, OpName "<|>"), NotRead (NonEmptyModuleChain ("Criterion.Main" :| []) :| [])),
          ((Nothing, OpName "<+>"), Ambiguous (leftSix :| [rightFive]))
        ]
    )

-- | Any number of them, all with the one answer between them.
missingAll :: [Text] -> Text -> Outcome
missingAll ops modName =
  Declined
    ( UnknownFixity
        "A.hs"
        [((Nothing, OpName op), NotRead names) | op <- ops]
    )
  where
    names = NonEmptyModuleChain (modName :| []) :| []

-- | The same again, where each import is given down to the module that
-- actually stopped the reading.
missingThrough :: [NonEmptyModuleChain] -> Outcome
missingThrough chains =
  Declined (UnknownFixity "A.hs" [((Nothing, OpName "<|>"), NotRead names)])
  where
    names = case chains of
      [] -> error "an operator has to be missing from somewhere"
      c : cs -> c :| cs

-- | A report as one piece of text, with the breaks it was wrapped at undone.
flattened :: Report -> Text
flattened = T.unwords . fmap T.strip . reportErr
