{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The account a run gives of how it settled a module's operators.
module Tilia.Fixity.DebugSpec (spec) where

import Data.Choice (pattern Is)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import Tilia.Fixity
  ( Direction (..),
    Exports (..),
    Fixity (..),
    ModuleChain (..),
    Namespace (..),
    OpName (..),
  )
import Tilia.Fixity.Debug (fixityNotes, renderFixityNotes)
import Tilia.Fixity.Scope (resolveScope)
import Tilia.Parser (pmModule)
import Tilia.Terminal (outputWidth, visibleLength)
import Tilia.Terminal.Palette (Coloration (Plain))
import Tilia.TestUtils (inBothNamespaces, otherModule, parsed)

spec :: Spec
spec = do
  describe "what each import brought" $ do
    it "counts the operators a module was read for" $
      notesFor
        [("Prelude", Just []), ("Data.Map", Just [("!", infixl' 9)])]
        "import Data.Map\n"
        >>= (`shouldContain'` "· Data.Map: 1 fixity")

    it "counts only what an import list brings in" $
      notesFor twoOperators "import Data.Map ((!), empty)\n"
        >>= (`shouldContain'` "· Data.Map: 1 fixity")

    it "leaves out what a hiding list hides" $
      notesFor twoOperators "import Data.Map hiding ((!))\n"
        >>= (`shouldContain'` "· Data.Map: 1 fixity")

    it "counts what the list of a qualified import brings in" $
      notesFor twoOperators "import qualified Data.Map as M ((!))\n"
        >>= (`shouldContain'` "· Data.Map qualified as M: 1 fixity")

    it "counts no fixities for an empty import list" $
      notesFor twoOperators "import Data.Map ()\n"
        >>= (`shouldContain'` "· Data.Map: 0 fixities")

    it "counts the members a T(..) brings in" $
      let answerOf = \case
            "Ops" ->
              mempty
                { exportsFixities =
                    Map.fromList
                      [ ((InTerms, OpName ":+"), Fixity NoAssoc 6),
                        ((InTerms, OpName "<+>"), infixl' 6)
                      ],
                  exportsMembers =
                    Map.singleton
                      (OpName "T")
                      (Set.singleton (InTerms, OpName ":+"))
                }
            _ -> mempty
       in notesAgainst answerOf (pure "import Ops (T (..))\n")
            >>= (`shouldContain'` "· Ops: 1 fixity")

    it "says so when a module could not be read" $
      notesFor [("Prelude", Just [])] "import Criterion.Main\n"
        >>= (`shouldContain'` "· Criterion.Main: could not be read")

    it "keeps the alias a qualified import goes under" $
      notesFor
        [("Prelude", Just []), ("Data.Map", Just [])]
        "import qualified Data.Map as M\n"
        >>= (`shouldContain'` "· Data.Map qualified as M: 0 fixities")

    it "says when an import is qualified under its own name" $
      notesFor
        [("Prelude", Just []), ("Data.Map", Just [])]
        "import qualified Data.Map\n"
        >>= (`shouldContain'` "· Data.Map qualified: 0 fixities")

    it "keeps the alias an unqualified import goes under" $
      notesFor
        [("Prelude", Just []), ("Data.Map", Just [])]
        "import Data.Map as M\n"
        >>= (`shouldContain'` "· Data.Map as M: 0 fixities")

    it "counts no fixities for a module read in part rather than call it unread" $
      let answerOf = \case
            "Partial" ->
              mempty
                { exportsCertainNames = Set.singleton (InTerms, OpName "f"),
                  exportsUnknownNames = Set.singleton (otherModule "Deep" [])
                }
            _ -> mempty
       in notesAgainst answerOf (pure "import Partial\n")
            >>= (`shouldContain'` "· Partial: 0 fixities, incomplete at Deep")

    it "names the Prelude, which nobody wrote but everybody imports" $
      notesFor [("Prelude", Just [("+", infixl' 6)])] "f = 1\n"
        >>= (`shouldContain'` "· Prelude: 1 fixity")

  describe "what became of each operator" $ do
    it "names the import that carried the fixity" $
      notesFor
        [("Prelude", Just []), ("Data.Map", Just [("!", infixl' 9)])]
        "import Data.Map\nf m = m ! 1\n"
        >>= (`shouldContain'` "· ! infixl 9 (term), declared in Data.Map")

    it "says when the module declared it itself" $
      notesFor [("Prelude", Just [])] "infixr 5 <+>\nf a b = a <+> b\n"
        >>= (`shouldContain'` "· <+> infixr 5 (term), declared in this module")

    it "says when nothing in scope declares it and everything was read" $
      notesFor [("Prelude", Just [])] "f a b = a <?> b\n"
        >>= (`mentions` "<?> infixl 9 (term), the Report's default")

    it "says when the language itself fixes it" $
      notesFor [("Prelude", Just [])] "x = 1 : []\n"
        >>= (`shouldContain'` "· : infixr 5 (term), built into the language")

    it "says which unread module the answer might have been in" $
      notesFor [("Prelude", Just [])] "import Criterion.Main\nf a b = a <?> b\n"
        >>= ( `shouldContain'`
                "· <?> unknown (term): may be declared in Criterion.Main, \
                \which this run could not read"
            )

    it "counts the unread modules when there is more than one" $
      notesFor
        [("Prelude", Just [])]
        "import Criterion.Main\nimport Test.Tasty\nf a b = a <?> b\n"
        >>= ( `mentions`
                "may be declared in Criterion.Main or Test.Tasty, neither of which this run could read"
            )

    it "keeps the qualifier an operator was written under" $
      notesFor
        [("Prelude", Just []), ("Data.Map", Just [("!", infixl' 9)])]
        "import qualified Data.Map as M\nf m = m M.! 1\n"
        >>= (`shouldContain'` "· M.! infixl 9 (term), declared in Data.Map")

    it "says when two imports disagree about one" $
      notesFor
        [ ("Prelude", Just []),
          ("Left", Just [("<+>", infixl' 6)]),
          ("Right", Just [("<+>", Fixity RightAssoc 5)])
        ]
        "import Left\nimport Right\nf a b = a <+> b\n"
        >>= ( `mentions`
                "the imports disagree about it: infixl 6 in Left but infixr 5 in Right"
            )

    it "says when they disagree about a constructor written among types" $ do
      let offers = [("Left", infixl' 6), ("Right", Fixity RightAssoc 5)]
          answerOf m =
            mempty
              { exportsFixities =
                  Map.fromList
                    [((InTerms, OpName ":>"), f) | Just f <- [lookup m offers]]
              }
      notesAgainst
        answerOf
        (pure "import Left\nimport Right\ntype T = Int :> Int\n")
        >>= ( `mentions`
                "the imports disagree about it: \
                \infixl 6 in Left but infixr 5 in Right"
            )

    it "gives an operator one line however often it is written" $ do
      told <- notesFor [("Prelude", Just [])] "f a b c = a <?> b <?> c <?> a\n"
      length (filter (T.isInfixOf "<?>") told) `shouldBe` 1

    it "gives an operator a line per namespace where they differ" $ do
      told <-
        notesFor
          [("Prelude", Just [])]
          "data a :. b = a :. b\ninfixr 5 data :.\ninfixl 4 type :.\n\
          \type T = Int :. Int\nx = 1 :. 2\n"
      told `shouldContain'` "· :. infixl 4 (type), declared in this module"
      told `shouldContain'` "· :. infixr 5 (term), declared in this module"

    it "gives an operator one line where both namespaces agree" $ do
      told <-
        notesFor
          [("Prelude", Just [])]
          "data a :- b = a :- b\ninfix 8 :-\ntype T = Int :- Int\nx = 1 :- 2\n"
      filter (T.isInfixOf "declared in this module") (fmap T.stripStart told)
        `shouldBe` ["· :- infix 8 (type & term), declared in this module"]

    it "lists every operator any configuration uses, once" $ do
      told <-
        notesAgainst
          (const mempty)
          ("f a b = a <?> b\n" :| ["f a b = a <?> b <+> a\n"])
      length (filter (T.isInfixOf "<?>") told) `shouldBe` 1
      told `mentions` "<+> infixl 9 (term)"

    it "names the namespace a constructor written among types answers from" $ do
      let answerOf m =
            mempty
              { exportsFixities =
                  Map.fromList
                    [((InTerms, OpName ":>"), Fixity RightAssoc 5) | m == "Ops"]
              }
      told <-
        notesAgainst
          answerOf
          (pure "import Ops\ntype T = Int :> Int\nx = 1 :> 2\n")
      filter (T.isInfixOf ":>") (fmap T.stripStart told)
        `shouldBe` ["· :> infixr 5 (term), declared in Ops"]

  describe "how far reading an import got" $ do
    it "names the module that stopped it rather than the import above it" $
      throughHspec
        >>= ( `mentions`
                "may be declared in Test.Hspec → Test.Hspec.Core.Spec \
                \→ Test.QuickCheck.Property, which this run could not read"
            )

    it "says where reading an import that could not be read stopped" $
      throughHspec
        >>= ( `mentions`
                "Test.Hspec: could not be read, stopped at \
                \Test.QuickCheck.Property (via Test.Hspec.Core.Spec)"
            )

    it "says where reading an import read in part stopped" $
      notesAgainst readInPart (pure "import Servant.Foreign\nf a b = a :> b\n")
        >>= ( `mentions`
                "Servant.Foreign: 1 fixity, incomplete at Data.Vault.Lazy \
                \(via Servant.API → Servant.API.Vault) and \
                \Servant.Foreign.Internal"
            )

  describe "the shape of it" $ do
    it "keeps every line it prints inside the width" $ do
      told <- throughHspec
      filter ((> outputWidth) . visibleLength) told `shouldBe` []

    it "sets a line it had to break further in than the entry it belongs to" $ do
      told <- throughHspec
      let indentOf = T.length . T.takeWhile (== ' ')
          opens l = "·" `T.isPrefixOf` T.stripStart l
      case break (T.isInfixOf "Test.Hspec.Core.Spec") told of
        (above, broken : _)
          | not (opens broken),
            (entry : _) <- filter opens (reverse above) ->
              indentOf broken `shouldSatisfy` (> indentOf entry)
        _ -> expectationFailure (show told)

    it "puts each file's account under its name" $
      notesFor [("Prelude", Just [])] "f = 1\n"
        >>= (`shouldContain'` "fixities for M.hs")

    it "sets out under headings" $ do
      told <- notesFor [("Prelude", Just [("+", infixl' 6)])] "f a b = a + b\n"
      fmap T.stripStart told `shouldContain` ["· imports"]
      fmap T.stripStart told `shouldContain` ["· operators"]

    it "leaves out a heading it would have nothing to put under" $
      notesFor [("Prelude", Just [])] "f = 1\n"
        >>= (`shouldSatisfy` all ((/= "· operators") . T.stripStart))

    it "indents an entry further than the heading it sits under" $ do
      told <- notesFor [("Prelude", Just [])] "import Data.Map\n"
      let indentOf = T.length . T.takeWhile (== ' ')
          under heading = [indentOf l | l <- told, heading `T.isInfixOf` l]
      case (under "· imports", under "· Data.Map") of
        ([heading], [there]) -> there `shouldSatisfy` (> heading)
        (headings, entries) ->
          expectationFailure (show (headings, entries))

    it "says nothing about declarations a module does not make" $
      notesFor [("Prelude", Just [])] "f = 1\n"
        >>= (`shouldSatisfy` all (not . T.isInfixOf "declared here"))

    it "lists what the module declares for itself" $
      notesFor [("Prelude", Just [])] "infixr 5 <+>\nf a b = a <+> b\n"
        >>= (`shouldContain'` "· <+> infixr 5 (type & term)")

    it "lists what it declares for a type beside a constructor of its name" $ do
      told <-
        notesFor
          [("Prelude", Just [])]
          "data a :. b = a :. b\ninfixr 5 data :.\ninfixl 4 type :.\n"
      told `shouldContain'` "· :. infixr 5 (term)"
      told `shouldContain'` "· :. infixl 4 (type)"

    it "lists once what it declares for both at once" $ do
      told <-
        notesFor [("Prelude", Just [])] "data a :- b = a :- b\ninfix 8 :-\n"
      filter (T.isInfixOf ":-") (fmap T.stripStart told)
        `shouldBe` ["· :- infix 8 (type & term)"]

----------------------------------------------------------------------------
-- Helpers

-- | The account given of a module, against a world of imports that could be
-- read and imports that could not.
--
-- A module named in the world is readable and exports what is listed; a
-- module absent from it is one the resolver could not read at all.
notesFor :: [(Text, Maybe [(Text, Fixity)])] -> Text -> IO [Text]
notesFor = notesThrough []

-- | The same, told how far reading got below each import it could not read.
notesThrough ::
  -- | What lies below an import, ending at the module that stopped it.
  [(Text, ModuleChain)] ->
  -- | The world of imports, as 'notesFor' takes it.
  [(Text, Maybe [(Text, Fixity)])] ->
  -- | The module's source.
  Text ->
  IO [Text]
notesThrough chains world = notesAgainst answerOf . pure
  where
    answerOf m = case exportsOf m of
      Just fixities -> mempty{exportsFixities = fixities}
      Nothing ->
        mempty
          { exportsUnknownNames =
              Set.singleton (fromMaybe ThisModule (lookup m chains))
          }
    exportsOf m = do
      declared <- lookup m world
      inBothNamespaces
        . Map.fromList
        . fmap (\(op, fixity) -> (OpName op, fixity))
        <$> declared

-- | The account given of a module, against what each module it imports
-- exports.
notesAgainst ::
  -- | What each module exports, by name.
  (Text -> Exports) ->
  -- | The module's configurations, each without its header.
  NonEmpty Text ->
  IO [Text]
notesAgainst answerOf sources =
  renderFixityNotes Plain . Map.singleton "M.hs"
    <$> fixityNotes
      (Is #implicitPrelude)
      (pure . answerOf . snd)
      scope
      configurations
  where
    scope =
      resolveScope
        (Is #implicitPrelude)
        (answerOf . snd)
        (fmap pmModule configurations)
    configurations = fmap (parsed . ("module M where\n" <>)) sources

-- | A world where Data.Map exports two operators.
twoOperators :: [(Text, Maybe [(Text, Fixity)])]
twoOperators =
  [ ("Prelude", Just []),
    ("Data.Map", Just [("!", infixl' 9), ("\\\\", infixl' 9)])
  ]

infixl' :: Int -> Fixity
infixl' = Fixity LeftAssoc

-- | A module whose one import could not be read, and whose reading stopped
-- two modules further down. The real shape, and long enough to have to be
-- broken to fit the width.
throughHspec :: IO [Text]
throughHspec =
  notesThrough
    [ ( "Test.Hspec",
        otherModule "Test.Hspec.Core.Spec" ["Test.QuickCheck.Property"]
      )
    ]
    [("Prelude", Just [])]
    "import Test.Hspec\nf a b = a <?> b\n"

-- | An import read in part: it settles one operator, but reading stopped at
-- a module two re-exports down and at one it re-exports directly.
readInPart :: Text -> Exports
readInPart "Servant.Foreign" =
  mempty
    { exportsFixities =
        inBothNamespaces (Map.singleton (OpName ":>") (Fixity RightAssoc 4)),
      exportsUnknownNames =
        Set.fromList
          [ otherModule "Servant.API" ["Servant.API.Vault", "Data.Vault.Lazy"],
            otherModule "Servant.Foreign.Internal" []
          ]
    }
readInPart _ = mempty

-- | Is this line among them, whatever it was indented by?
shouldContain' :: [Text] -> Text -> Expectation
shouldContain' told wanted =
  fmap T.stripStart (rejoined told) `shouldContain` [wanted]

-- | Does some line say this much, whatever else it goes on to say?
mentions :: [Text] -> Text -> Expectation
mentions told wanted = rejoined told `shouldSatisfy` any (T.isInfixOf wanted)

-- | The entries as they read before they were broken to fit the width.
rejoined :: [Text] -> [Text]
rejoined = foldl add []
  where
    add seen l
      | null seen || "·" `T.isPrefixOf` T.stripStart l = seen <> [l]
      | otherwise = case unsnoc seen of
          Just (earlier, one) -> earlier <> [one <> " " <> T.stripStart l]
          Nothing -> [l]
    unsnoc xs = case reverse xs of
      [] -> Nothing
      (x : rest) -> Just (reverse rest, x)
