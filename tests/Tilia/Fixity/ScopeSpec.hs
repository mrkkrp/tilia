{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | What a module can see, and how each operator it uses is settled.
module Tilia.Fixity.ScopeSpec (spec) where

import Data.Choice (Choice, pattern Is, pattern Isn't)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Hs (HsModule)
import GHC.Hs.Extension (GhcPs)
import Test.Hspec

import Tilia.Cpp.Directives (blankCpp, branchLeaves)
import Tilia.Fixity
import Tilia.Fixity.Scope
import Tilia.Fixity.Source
import Tilia.Parser
import Tilia.Span (spanStartColumn, spanStartLine)
import Tilia.TestUtils (inBothNamespaces, parsed, unreadOnly)

spec :: Spec
spec = do
  describe "one spelling in two namespaces" $ do
    it "settles a type use against the type declaration" $
      lookupFixity
        (scopeIn knowingExports "module M where\nimport Types\nimport Terms\n")
        InTypes
        Nothing
        (OpName ":>")
        `shouldBe` Resolved (Fixity RightAssoc 4) (DeclaredIn "Types")

    it "settles a term use against the term declaration" $
      lookupFixity
        (scopeIn knowingExports "module M where\nimport Types\nimport Terms\n")
        InTerms
        Nothing
        (OpName ":>")
        `shouldBe` Resolved (Fixity LeftAssoc 5) (DeclaredIn "Terms")

    it "reports no ambiguity between them" $ do
      let scope =
            scopeIn
              knowingExports
              "module M where\nimport Types\nimport Terms\n"
      reachAmbiguous (scopeInTypes scope) `shouldBe` Map.empty
      reachAmbiguous (scopeInTerms scope) `shouldBe` Map.empty

    it "still reports one where both are in the same namespace" $
      reachAmbiguous
        ( scopeInTerms
            ( scopeIn
                knowingExports
                "module M where\nimport Terms\nimport Other.Terms\n"
            )
        )
        `shouldBe` Map.fromList [((Nothing, OpName ":>"), termsDisagreeing)]

    it "takes a promoted constructor's fixity from the terms" $
      lookupFixity
        (scopeIn knowingExports "module M where\nimport Terms\n")
        InTypes
        Nothing
        (OpName ":>")
        `shouldBe` Resolved (Fixity LeftAssoc 5) (DeclaredIn "Terms")

    it "takes none for a type a read import brings in" $
      lookupFixity
        ( scopeIn
            (bringing [("Readable", [(InTypes, ":>")])])
            "module M where\nimport Readable\nimport Terms\n"
        )
        InTypes
        Nothing
        (OpName ":>")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "takes none for a type the module declares" $
      lookupFixity
        ( scopeIn
            knowingExports
            "module M where\nimport Terms\ntype a :> b = Either a b\n"
        )
        InTypes
        Nothing
        (OpName ":>")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "takes none where an unread import may bring a type in" $
      lookupFixity
        (scopeIn knowingExports "module M where\nimport Terms\nimport Opaque\n")
        InTypes
        Nothing
        (OpName ":>")
        `shouldBe` Unresolved (unreadOnly "Opaque")

    it "does not take a type's fixity for a term" $
      lookupFixity
        (scopeIn knowingExports "module M where\nimport Types\n")
        InTerms
        Nothing
        (OpName ":>")
        `shouldBe` Resolved defaultFixity ReportDefault

  describe "an operator the module declares differently in its branches" $ do
    it "is ambiguous where the branches parse together" $
      disagreement
        ( scopeIn
            knowingExports
            "module M where\ninfixl 6 <+>\ninfixr 5 <+>\n(<+>) :: Int -> Int -> Int\na <+> b = a + b\n"
        )
        InTerms
        Nothing
        (OpName "<+>")
        `shouldBe` Just
          (("M", Fixity LeftAssoc 6) :| [("M", Fixity RightAssoc 5)])

    it "is ambiguous where each branch is a configuration of its own" $ do
      let configuration fixity =
            pmModule . parsed $
              "module M where\ninfix"
                <> fixity
                <> " <+>\n(<+>) :: Int -> Int -> Int\na <+> b = a + b\n"
          scope =
            resolveScope
              (Is #implicitPrelude)
              (knowingExports . snd)
              (configuration "l 6" :| [configuration "r 5"])
      disagreement scope InTerms Nothing (OpName "<+>")
        `shouldBe` Just
          (("M", Fixity LeftAssoc 6) :| [("M", Fixity RightAssoc 5)])

  describe "an equality nothing in scope declares" $ do
    it "is infix 4 among types, as GHC takes it" $
      lookupFixity
        (scopeIn knowingExports "module M where\nimport Terms\n")
        InTypes
        Nothing
        (OpName "~")
        `shouldBe` Resolved (Fixity NoAssoc 4) BuiltIn

    it "is not an equality among terms" $
      lookupFixity
        (scopeIn knowingExports "module M where\nimport Terms\n")
        InTerms
        Nothing
        (OpName "~")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "lets a module that writes the type be formatted" $
      unsettledIn
        "module M where\nimport Types\nimport Terms\ntype T = Int :> Int\n"
        `shouldBe` []

    it "declines one that writes an operator both agree to disagree about" $
      fmap
        snd
        ( unsettledIn
            "module M where\nimport Terms\nimport Other.Terms\nf a b = a :> b\n"
        )
        `shouldBe` [Ambiguous termsDisagreeing]

    it "declines a type that writes a constructor they disagree about" $
      fmap
        snd
        ( unsettledIn
            "module M where\nimport Terms\nimport Other.Terms\ntype T = Int :> Int\n"
        )
        `shouldBe` [Ambiguous termsDisagreeing]

    it "settles a constructor written with its tick among the terms alone" $
      fmap
        snd
        ( unsettledIn
            "{-# LANGUAGE DataKinds #-}\nmodule M where\nimport Types\n\
            \import Terms\nimport Other.Terms\ntype T = 1 ':> 2\n"
        )
        `shouldBe` [Ambiguous termsDisagreeing]

  describe "which unread module an unsettled operator is blamed on" $ do
    it "passes over one whose export list has no such operator" $
      lookupFixity
        (scopeIn (leavingUnsettled [("Opaque", ["<+>"])]) usesUnknown)
        InTerms
        Nothing
        (OpName "<??>")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "blames one whose export list names it" $
      lookupFixity
        (scopeIn (leavingUnsettled [("Opaque", ["<??>"])]) usesUnknown)
        InTerms
        Nothing
        (OpName "<??>")
        `shouldBe` Unresolved (unreadOnly "Opaque")

    it "blames one that will not say what it exports" $
      lookupFixity
        (scopeIn (leavingUnsettled []) usesUnknown)
        InTerms
        Nothing
        (OpName "<??>")
        `shouldBe` Unresolved (unreadOnly "Opaque")

    it "still passes over an import list that does not name it" $
      lookupFixity
        ( scopeIn
            (leavingUnsettled [("Opaque", ["<??>"])])
            "module M where\nimport Opaque ((<+>))\n"
        )
        InTerms
        Nothing
        (OpName "<??>")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "blames only the ones that could supply it, of several unread" $
      lookupFixity
        ( scopeIn
            (leavingUnsettled [("Opaque", ["<+>"]), ("Other.Opaque", ["<??>"])])
            twoUnread
        )
        InTerms
        Nothing
        (OpName "<??>")
        `shouldBe` Unresolved (unreadOnly "Other.Opaque")

    it "settles nothing on its own account when told nothing" $
      lookupFixity (fullScope usesUnknown) InTerms Nothing (OpName "<??>")
        `shouldBe` Unresolved (unreadOnly "Opaque")

    it "blames a module once, however many of its imports could supply it" $
      lookupFixity
        (fullScope "module M where\nimport Opaque\nimport Opaque ((<??>))\n")
        InTerms
        Nothing
        (OpName "<??>")
        `shouldBe` Unresolved (unreadOnly "Opaque")

    it "passes over one whose import list names no such operator" $
      lookupFixity
        ( scopeIn
            (suspecting [("Opaque", [("T", ["<+>"])])])
            "module M where\nimport Opaque (T (..))\n"
        )
        InTerms
        Nothing
        (OpName "<??>")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "blames one whose import list names it" $
      lookupFixity
        ( scopeIn
            (suspecting [("Opaque", [("T", ["<??>"])])])
            "module M where\nimport Opaque (T (..))\n"
        )
        InTerms
        Nothing
        (OpName "<??>")
        `shouldBe` Unresolved (unreadOnly "Opaque")

    it "blames one whose (..) nothing is known about" $
      lookupFixity
        (scopeIn (suspecting []) "module M where\nimport Opaque (T (..))\n")
        InTerms
        Nothing
        (OpName "<??>")
        `shouldBe` Unresolved (unreadOnly "Opaque")

    it "passes over one that hides the operator along with its type" $
      lookupFixity
        ( scopeIn
            (suspecting [("Opaque", [("T", ["<??>"])])])
            "module M where\nimport Opaque hiding (T (..))\n"
        )
        InTerms
        Nothing
        (OpName "<??>")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "lets a file be formatted when no unread module could have declared it" $
      unknownIn (scopeIn (leavingUnsettled [("Opaque", ["<+>"])])) usesUnknown
        `shouldBe` []

    it "passes over every one for a name the module defines itself" $
      lookupFixity (fullScope definesItsOwn) InTerms Nothing (OpName "clamp")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "passes over every one for a name an as-pattern binds" $
      lookupFixity
        (fullScope "module M where\nimport Opaque\nplus@_ = (+)\n")
        InTerms
        Nothing
        (OpName "plus")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "still blames one for a name bound inside the function of a view pattern" $
      lookupFixity
        ( fullScope
            "{-# LANGUAGE ViewPatterns #-}\nmodule M where\nimport Opaque\n((\\clamp -> clamp) -> n) = 1\n"
        )
        InTerms
        Nothing
        (OpName "clamp")
        `shouldBe` Unresolved (unreadOnly "Opaque")

    it "passes over every one for a use under the module's own name" $
      lookupFixity (fullScope definesItsOwn) InTerms (Just "M") (OpName "clamp")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "still blames one for a use under the qualifier it is imported as" $
      lookupFixity
        ( fullScope
            "module M where\nimport qualified Opaque as O\nclamp = max\n"
        )
        InTerms
        (Just "O")
        (OpName "clamp")
        `shouldBe` Unresolved (unreadOnly "Opaque")

    it "still blames one for a type when the module defines only a constructor" $
      lookupFixity
        (fullScope "module M where\nimport Opaque\ndata T = Int :+: Int\n")
        InTypes
        Nothing
        (OpName ":+:")
        `shouldBe` Unresolved (unreadOnly "Opaque")

    it "lets a file be formatted that uses what it defines itself" $
      unsettledIn definesItsOwn `shouldBe` []

    it "passes over every one for a name an import it could read brings in" $
      lookupFixity
        (scopeIn (bringing preludeBringsMin) "module M where\nimport Opaque\n")
        InTerms
        Nothing
        (OpName "min")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "passes over every one for a name brought in under the qualifier used" $
      lookupFixity
        ( scopeIn
            (bringing [("Data.List", [(InTerms, "isPrefixOf")])])
            "module M where\nimport qualified Data.List as L\nimport qualified Opaque as L\n"
        )
        InTerms
        (Just "L")
        (OpName "isPrefixOf")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "still blames one for a name brought in only under another qualifier" $
      lookupFixity
        ( scopeIn
            (bringing [("Data.List", [(InTerms, "isPrefixOf")])])
            "module M where\nimport qualified Data.List as L\nimport Opaque\n"
        )
        InTerms
        Nothing
        (OpName "isPrefixOf")
        `shouldBe` Unresolved (unreadOnly "Opaque")

    it "passes over every one for a variable an import list names" $
      lookupFixity
        ( scopeIn
            (bringing [("Data.List", [(InTerms, "isPrefixOf")])])
            "module M where\nimport Data.List (isPrefixOf)\nimport Opaque\n"
        )
        InTerms
        Nothing
        (OpName "isPrefixOf")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "still blames one for a name an import list leaves out" $
      lookupFixity
        ( scopeIn
            (bringing [("Data.List", [(InTerms, "isPrefixOf")])])
            "module M where\nimport Data.List (nub)\nimport Opaque\n"
        )
        InTerms
        Nothing
        (OpName "isPrefixOf")
        `shouldBe` Unresolved (unreadOnly "Opaque")

    it "still blames one for a name a hiding list may hide along with a type" $
      lookupFixity
        ( scopeIn
            (bringing [("Readable", [(InTerms, ":|")])])
            "module M where\nimport Readable hiding (T (..))\nimport Opaque\n"
        )
        InTerms
        Nothing
        (OpName ":|")
        `shouldBe` Unresolved (unreadOnly "Opaque")

    it "still blames one for a constructor brought in only as a type" $
      lookupFixity
        ( scopeIn
            (bringing [("Readable", [(InTypes, ":+:")])])
            "module M where\nimport Readable\nimport Opaque\n"
        )
        InTerms
        Nothing
        (OpName ":+:")
        `shouldBe` Unresolved (unreadOnly "Opaque")

    it
      "does not take a name a module brings in for settled where it leaves the name unsettled"
      $ let leavingMin = \case
              "Opaque" ->
                mempty
                  { exportsCertainNames =
                      Set.singleton (InTerms, OpName "min"),
                    exportsUnknownFixities =
                      Map.singleton
                        ThisModule
                        (Set.singleton (InTerms, OpName "min"))
                  }
              m -> knowingExports m
            scope = scopeIn leavingMin "module M where\nimport Opaque\n"
         in lookupFixity scope InTerms Nothing (OpName "min")
              `shouldBe` Unresolved (unreadOnly "Opaque")

    it "lets a file be formatted whose every unsettled name is accounted for" $
      let source =
            T.unlines
              [ "module C (w) where",
                "import A",
                "w :: Int",
                "w = (y `clamp` 2) `min` 3 + n `roundTo` 2",
                "  where",
                "    n = 7",
                "    a `roundTo` b = a * b",
                "clamp :: Int -> Int -> Int",
                "clamp = max"
              ]
          world = \case
            "A" -> unreadable
            "Prelude" ->
              mempty
                { exportsFixities =
                    inBothNamespaces
                      ( Map.fromList
                          [ (OpName "+", Fixity LeftAssoc 6),
                            (OpName "*", Fixity LeftAssoc 7)
                          ]
                      ),
                  exportsCertainNames =
                    Set.fromList
                      [ (InTerms, OpName "min"),
                        (InTerms, OpName "+"),
                        (InTerms, OpName "*")
                      ]
                }
            m -> knowingExports m
       in unknownIn (scopeIn world) source `shouldBe` []

  describe "a use a local binding captures" $ do
    it "is captured by a function its equation binds under where" $
      capturedIn "f = 1 `roundTo` 2\n  where\n    a `roundTo` b = a * b\n"
        `shouldBe` [((1, 7), defaultFixity)]

    it "takes the fixity the binding's group declares" $
      capturedIn
        "f = 1 <+> 2 <+> 3\n  where\n    infixr 5 <+>\n    a <+> b = a * b\n"
        `shouldBe` [ ((1, 7), Fixity RightAssoc 5),
                     ((1, 13), Fixity RightAssoc 5)
                   ]

    it "is captured by what a let binds" $
      capturedIn "f = let a <+> b = a * b in 1 <+> 2\n"
        `shouldBe` [((1, 30), defaultFixity)]

    it "is captured by an argument of the equation" $
      capturedIn "f op = 1 `op` 2\n"
        `shouldBe` [((1, 10), defaultFixity)]

    it "is captured by an argument of a lambda" $
      capturedIn "f = \\op -> 1 `op` 2\n"
        `shouldBe` [((1, 14), defaultFixity)]

    it "is captured by the pattern of a case alternative" $
      capturedIn "f x = case x of\n  Just op -> 1 `op` 2\n"
        `shouldBe` [((2, 16), defaultFixity)]

    it "is captured by a pattern guard before it" $
      capturedIn "f x\n  | Just op <- x = 1 `op` 2\n"
        `shouldBe` [((2, 22), defaultFixity)]

    it "is captured by a bind earlier in a do block" $
      capturedIn "f = do\n  op <- get\n  pure (1 `op` 2)\n"
        `shouldBe` [((3, 11), defaultFixity)]

    it "is captured by a bind in a comprehension, before it as written" $
      capturedIn "f xs = [1 `op` 2 | op <- xs]\n"
        `shouldBe` [((1, 11), defaultFixity)]

    it "is not captured by a bind later in a do block" $
      capturedIn "f = do\n  x <- pure (1 `op` 2)\n  op <- get\n  pure x\n"
        `shouldBe` []

    it "is not captured outside the equation that binds it" $
      capturedIn "f = 1 `op` 2\ng = x\n  where\n    op = (+)\n"
        `shouldBe` []

    it "is not captured by a function the module defines at its top level" $
      capturedIn "f = 1 `op` 2\nop = (+)\n"
        `shouldBe` []

    it "is not captured by a method an instance defines" $
      capturedIn "instance Semigroup T where\n  a <> b = a\nf = a <> b\n"
        `shouldBe` []

    it
      "is not captured where bindings of different fixities could each capture it"
      $ capturedIn
        "f op = let infixr 5 `op`\n           a `op` b = a in 1 `op` 2\n"
        `shouldBe` []

    it "lets a file be formatted that uses it alongside an unread import" $
      unsettledIn
        "module M where\nimport Opaque\nf = 1 `roundTo` 2\n  where\n    a `roundTo` b = a\n"
        `shouldBe` []

    it "is still held against the unread import where nothing binds it" $
      fmap
        fst
        (unsettledIn "module M where\nimport Opaque\nf = 1 `roundTo` 2\n")
        `shouldBe` [(Nothing, OpName "roundTo")]

  describe "what an import brings in" $ do
    it "brings in an operator among the members of a type" $
      lookupFixity
        (scopeIn withMembers "module M where\nimport Members (T (..))\n")
        InTerms
        Nothing
        (OpName ":|")
        `shouldBe` Resolved (Fixity RightAssoc 5) (DeclaredIn "Members")

    it "leaves out an operator not among the members of the type" $
      lookupFixity
        (scopeIn withMembers "module M where\nimport Members (T (..))\n")
        InTerms
        Nothing
        (OpName "<+>")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "hides an operator hidden along with its type" $
      lookupFixity
        (scopeIn withMembers "module M where\nimport Members hiding (T (..))\n")
        InTerms
        Nothing
        (OpName ":|")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "keeps what a hiding list leaves alone" $
      lookupFixity
        (scopeIn withMembers "module M where\nimport Members hiding (T (..))\n")
        InTerms
        Nothing
        (OpName "<+>")
        `shouldBe` Resolved (Fixity LeftAssoc 6) (DeclaredIn "Members")

    it "brings in one a T(..) may stand for, where its members are not known" $
      lookupFixity
        (fullScope "module M where\nimport Members (T (..))\n")
        InTerms
        Nothing
        (OpName ":|")
        `shouldBe` Resolved (Fixity RightAssoc 5) (DeclaredIn "Members")

    it "leaves out one no item of that list could name" $
      lookupFixity
        (fullScope "module M where\nimport Members (f)\n")
        InTerms
        Nothing
        (OpName ":|")
        `shouldBe` Resolved defaultFixity ReportDefault

    it "keeps one a hiding T(..) cannot be shown to have hidden" $
      lookupFixity
        (fullScope "module M where\nimport Members hiding (T (..))\n")
        InTerms
        Nothing
        (OpName ":|")
        `shouldBe` Resolved (Fixity RightAssoc 5) (DeclaredIn "Members")

    it "brings it in under a qualifier too" $
      lookupFixity
        ( scopeIn
            withMembers
            "module M where\nimport qualified Members as C (T (..))\n"
        )
        InTerms
        (Just "C")
        (OpName ":|")
        `shouldBe` Resolved (Fixity RightAssoc 5) (DeclaredIn "Members")

    it "sees an unqualified import in both scopes" $
      scopeOf "module M where\nimport Data.Map\n"
        `shouldBe` ( [(OpName "!", Fixity LeftAssoc 9)],
                     [(("Data.Map", OpName "!"), Fixity LeftAssoc 9)],
                     []
                   )

    it "does not bring a qualified import into unqualified scope" $
      scopeOf "module M where\nimport qualified Data.Map\n"
        `shouldBe` ([], [(("Data.Map", OpName "!"), Fixity LeftAssoc 9)], [])

    it "makes an alias the qualifier" $
      scopeOf "module M where\nimport qualified Data.Map as M\n"
        `shouldBe` ([], [(("M", OpName "!"), Fixity LeftAssoc 9)], [])

    it "keeps unqualified names when an alias is not qualified" $
      scopeOf "module M where\nimport Data.Map as M\n"
        `shouldBe` ( [(OpName "!", Fixity LeftAssoc 9)],
                     [(("M", OpName "!"), Fixity LeftAssoc 9)],
                     []
                   )

    it "honours an explicit import list" $
      scopeOf "module M where\nimport Data.Sequence ((|>))\n"
        `shouldBe` ( [(OpName "|>", Fixity LeftAssoc 5)],
                     [(("Data.Sequence", OpName "|>"), Fixity LeftAssoc 5)],
                     []
                   )

    it "honours a hiding list" $
      scopeOf "module M where\nimport Data.Sequence hiding ((|>))\n"
        `shouldBe` ( [(OpName "<|", Fixity RightAssoc 5)],
                     [(("Data.Sequence", OpName "<|"), Fixity RightAssoc 5)],
                     []
                   )

    it "lets the module's own declaration win over an import" $
      let (unq, _, _) = scopeOf "module M where\nimport Data.Map\ninfixr 3 !\n"
       in unq `shouldBe` [(OpName "!", Fixity RightAssoc 3)]

  describe "what an import list certainly brings in" $ do
    it "is a variable written on its own" $
      certainlyBrings
        Map.empty
        (InTerms, OpName "f")
        (listing [ImportedName InTerms (OpName "f")])
        `shouldBe` True

    it "is a type written on its own" $
      certainlyBrings
        Map.empty
        (InTypes, OpName ".++")
        (listing [ImportedName InTypes (OpName ".++")])
        `shouldBe` True

    it "is not a type the list writes among terms" $
      certainlyBrings
        Map.empty
        (InTypes, OpName ".++")
        (listing [ImportedName InTerms (OpName ".++")])
        `shouldBe` False

    it "is a member written out beside its type" $
      certainlyBrings
        Map.empty
        (InTerms, OpName ":|")
        (listing [ImportedSome (OpName "NonEmpty") [OpName ":|"]])
        `shouldBe` True

    it "is the type a member is written out beside" $
      certainlyBrings
        Map.empty
        (InTypes, OpName "NonEmpty")
        (listing [ImportedSome (OpName "NonEmpty") [OpName ":|"]])
        `shouldBe` True

    it "is the type of a T(..) whose members are not known" $
      certainlyBrings
        Map.empty
        (InTypes, OpName "NonEmpty")
        (listing [ImportedAll (OpName "NonEmpty")])
        `shouldBe` True

    it "is a member of a T(..) whose members are known" $
      certainlyBrings
        nonEmptyMembers
        (InTerms, OpName ":|")
        (listing [ImportedAll (OpName "NonEmpty")])
        `shouldBe` True

    it "is not a member of a T(..) whose members are not known" $
      certainlyBrings
        Map.empty
        (InTerms, OpName ":|")
        (listing [ImportedAll (OpName "NonEmpty")])
        `shouldBe` False

    it "is not a member of a type written on its own" $
      certainlyBrings
        nonEmptyMembers
        (InTerms, OpName ":|")
        (listing [ImportedName InTypes (OpName "NonEmpty")])
        `shouldBe` False

    it "is not the name of a T(..) among terms" $
      certainlyBrings
        nonEmptyMembers
        (InTerms, OpName "NonEmpty")
        (listing [ImportedAll (OpName "NonEmpty")])
        `shouldBe` False

    it "is not what a T(..) has under it in the type namespace" $
      certainlyBrings
        nonEmptyMembers
        (InTypes, OpName ":|")
        (listing [ImportedAll (OpName "NonEmpty")])
        `shouldBe` False

  describe "ambiguity" $ do
    it "reports an operator imported with two different fixities" $
      let (_, _, amb) =
            scopeOf "module M where\nimport Data.Map\nimport Other\n"
       in amb `shouldBe` [(Nothing, OpName "!")]

    it "reports nothing when two imports agree" $
      let (_, _, amb) =
            scopeOf "module M where\nimport Data.Map\nimport Agreeing\n"
       in amb `shouldBe` []

    it "reports nothing when the two go under different names" $
      let (_, _, amb) =
            scopeOf "module M where\nimport Data.Map\nimport qualified Other\n"
       in amb `shouldBe` []

    it "reports an alias two imports disagree under" $
      let (_, _, amb) =
            scopeOf
              "module M where\nimport qualified Data.Map as M\nimport qualified Other as M\n"
       in amb `shouldBe` [(Just "M", OpName "!")]

    it "reports nothing when two imports under one alias agree" $
      let (_, _, amb) =
            scopeOf
              "module M where\nimport qualified Data.Map as M\nimport qualified Agreeing as M\n"
       in amb `shouldBe` []

    it "counts an unqualified import towards the name it goes under" $
      let (_, _, amb) =
            scopeOf
              "module M where\nimport Data.Map\nimport qualified Other as Data.Map\n"
       in amb `shouldBe` [(Just "Data.Map", OpName "!")]

    it "keeps a clashing alias apart from a clashing bare name" $
      let (_, _, amb) =
            scopeOf
              "module M where\nimport Data.Map\nimport Other\nimport qualified Data.Map as M\nimport qualified Other as M\n"
       in amb `shouldBe` [(Nothing, OpName "!"), (Just "M", OpName "!")]

  describe "a module compiled with NoImplicitPrelude" $ do
    it "settles an operator on the one module that is really in scope" $
      let s =
            scopeUnder
              (Isn't #implicitPrelude)
              disagreeingAboutPrelude
              takesItsPreludeElsewhere
       in lookupFixity s InTerms Nothing (OpName "<%>")
            `shouldBe` Resolved (Fixity LeftAssoc 6) (DeclaredIn "Pretty")

    it "is left with nothing unsettled" $
      unknownIn
        (scopeUnder (Isn't #implicitPrelude) disagreeingAboutPrelude)
        usingItBothWays
        `shouldBe` []

    it "would be caught between two spellings were the Prelude assumed" $
      fmap snd (unknownIn (scopeIn disagreeingAboutPrelude) usingItBothWays)
        `shouldBe` [ Ambiguous
                       (("Prelude", Fixity RightAssoc 6) :| [("Pretty", Fixity LeftAssoc 6)])
                   ]

    it "still takes the Prelude where the module does import it" $
      let s =
            scopeUnder
              (Isn't #implicitPrelude)
              disagreeingAboutPrelude
              "module M where\nimport Prelude\n"
       in lookupFixity s InTerms Nothing (OpName "<%>")
            `shouldBe` Resolved (Fixity RightAssoc 6) (DeclaredIn "Prelude")

  describe "what a use is answered with" $ do
    it "finds an unqualified operator" $
      let s = fullScope "module M where\nimport Data.Map\n"
       in lookupFixity s InTerms Nothing (OpName "!")
            `shouldBe` Resolved (Fixity LeftAssoc 9) (DeclaredIn "Data.Map")

    it "finds a qualified operator through its alias" $
      let s = fullScope "module M where\nimport qualified Data.Map as M\n"
       in lookupFixity s InTerms (Just "M") (OpName "!")
            `shouldBe` Resolved (Fixity LeftAssoc 9) (DeclaredIn "Data.Map")

    it "concludes infixl 9 when every module in scope was read" $
      let s = fullScope "module M where\nimport Data.Map\n"
       in lookupFixity s InTerms Nothing (OpName "<??>")
            `shouldBe` Resolved defaultFixity ReportDefault

    it "refuses to conclude anything when a module could not be read" $
      let s = fullScope "module M where\nimport Data.Map\nimport Opaque\n"
       in lookupFixity s InTerms Nothing (OpName "<??>")
            `shouldBe` Unresolved (unreadOnly "Opaque")

    it "still answers for an operator it did find, despite an unread module" $
      let s = fullScope "module M where\nimport Data.Map\nimport Opaque\n"
       in lookupFixity s InTerms Nothing (OpName "!")
            `shouldBe` Resolved (Fixity LeftAssoc 9) (DeclaredIn "Data.Map")

    it "attributes the module's own declaration to itself" $
      let s = fullScope "module M where\ninfixr 3 <+>\n"
       in lookupFixity s InTerms Nothing (OpName "<+>")
            `shouldBe` Resolved (Fixity RightAssoc 3) DeclaredHere

    it "takes the fixity of : from the language, whatever is in scope" $
      let s =
            scopeUnder
              (Isn't #implicitPrelude)
              disagreeingAboutPrelude
              "module M where\nimport Opaque\n"
          cons = Resolved (Fixity RightAssoc 5) BuiltIn
       in ( lookupFixity s InTerms Nothing (OpName ":"),
            lookupFixity s InTypes Nothing (OpName ":")
          )
            `shouldBe` (cons, cons)

    it "does not find a qualified-only operator unqualified" $
      let s = fullScope "module M where\nimport qualified Data.Map\n"
       in lookupFixity s InTerms Nothing (OpName "!")
            `shouldBe` Resolved defaultFixity ReportDefault

  describe "a qualified use is answered from qualified scope alone" $ do
    it "does not answer a qualifier that brought nothing in from what did" $
      let s = fullScope "module M where\nimport Data.Map\n"
       in lookupFixity s InTerms (Just "Q") (OpName "!")
            `shouldBe` Resolved defaultFixity ReportDefault

    it "does not lend the module's own declaration to a foreign qualifier" $
      let s = fullScope "module M where\ninfixr 3 <+>\n"
       in lookupFixity s InTerms (Just "Q") (OpName "<+>")
            `shouldBe` Resolved defaultFixity ReportDefault

    it "does not answer through an alias the import does not go under" $
      let s = fullScope "module M where\nimport qualified Data.Map as M\n"
       in lookupFixity s InTerms (Just "Data.Map") (OpName "!")
            `shouldBe` Resolved defaultFixity ReportDefault

    it "answers a use qualified by the module's own name" $
      let s = fullScope "module M where\ninfixr 3 <+>\n"
       in lookupFixity s InTerms (Just "M") (OpName "<+>")
            `shouldBe` Resolved (Fixity RightAssoc 3) DeclaredHere

    it "answers a plain import under the module's own name" $
      let s = fullScope "module M where\nimport Data.Map\n"
       in lookupFixity s InTerms (Just "Data.Map") (OpName "!")
            `shouldBe` Resolved (Fixity LeftAssoc 9) (DeclaredIn "Data.Map")

    it "weighs only the unread imports the qualifier reaches" $
      let s =
            fullScope
              "module M where\nimport qualified Data.Map as M\nimport Opaque\n"
       in lookupFixity s InTerms (Just "M") (OpName "<??>")
            `shouldBe` Resolved defaultFixity ReportDefault

    it "refuses to conclude when the qualifier reaches an unread import" $
      let s = fullScope "module M where\nimport qualified Opaque as O\n"
       in lookupFixity s InTerms (Just "O") (OpName "<??>")
            `shouldBe` Unresolved (unreadOnly "Opaque")

  describe "what could not be settled" $ do
    it "says which qualifier the unsettled use was written under" $
      unsettledIn
        "module M where\nimport qualified Opaque as O\nf a b = a O.<+> b\n"
        `shouldBe` [((Just "O", OpName "<+>"), NotRead (unreadOnly "Opaque"))]

    it "keeps a qualified use apart from an unqualified one" $
      unsettledIn
        "module M where\nimport Opaque\nimport qualified Opaque as O\nf a b = a <+> b\ng a b = a O.<+> b\n"
        `shouldBe` [ ((Nothing, OpName "<+>"), NotRead (unreadOnly "Opaque")),
                     ((Just "O", OpName "<+>"), NotRead (unreadOnly "Opaque"))
                   ]

    it "leaves a settled qualified use out, unread imports notwithstanding" $
      unsettledIn
        "module M where\nimport qualified Data.Map as M\nimport Opaque\nf m = m M.! 1\n"
        `shouldBe` []

    it "holds an ambiguous operator against its unqualified use only" $
      unsettledIn
        "module M where\nimport Data.Map\nimport Other\nimport qualified Data.Map as M\nf a b = (a ! b, a M.! b)\n"
        `shouldBe` [((Nothing, OpName "!"), Ambiguous bangDisagreeing)]

    it "holds a clashing alias against the use written under it" $
      unsettledIn
        "module M where\nimport qualified Data.Map as M\nimport qualified Other as M\nf a b = a M.! b\n"
        `shouldBe` [((Just "M", OpName "!"), Ambiguous bangDisagreeing)]

    it "leaves the bare operator alone when only an alias is in doubt" $
      unsettledIn
        "module M where\nimport Data.Map\nimport qualified Data.Map as M\nimport qualified Other as M\nf a b = (a ! b, a M.! b)\n"
        `shouldBe` [((Just "M", OpName "!"), Ambiguous bangDisagreeing)]

    it "names a module imported twice once" $
      unsettledIn
        "module M where\nimport Data.Map\nimport Data.Map ((!))\nimport Other\nf a b = a ! b\n"
        `shouldBe` [((Nothing, OpName "!"), Ambiguous bangDisagreeing)]

    it "names every import that brings the operator in, agreeing or not" $
      unsettledIn
        "module M where\nimport Data.Map\nimport Other\nimport Agreeing\nf a b = a ! b\n"
        `shouldBe` [ ( (Nothing, OpName "!"),
                       Ambiguous (bangDisagreeing <> (("Agreeing", Fixity LeftAssoc 9) :| []))
                     )
                   ]

    it "spells a use the way the module wrote it" $
      fmap
        (uncurry operatorSpelling . fst)
        ( unsettledIn
            "module M where\nimport qualified Opaque as O\nf a b = a O.<+> b\n"
        )
        `shouldBe` ["O.<+>"]

  describe "a module's configurations" $ do
    it "see what its branches see written in one module" $
      resolveScope
        (Is #implicitPrelude)
        (knowingExports . snd)
        (leavesOf conditionalImports)
        `shouldBe` fullScope (blankCpp conditionalImports)

    it "do not take the Prelude implicitly where one of them imports it" $
      fmap
        importModule
        (moduleImports (Is #implicitPrelude) (leavesOf conditionalImports))
        `shouldBe` ["Data.Map", "Data.Sequence", "Prelude", "Opaque"]

----------------------------------------------------------------------------
-- Helpers

-- | What @Data.Map@ and @Other@ each bring @!@ in with, in that order.
bangDisagreeing :: NonEmpty (Text, Fixity)
bangDisagreeing =
  ("Data.Map", Fixity LeftAssoc 9) :| [("Other", Fixity RightAssoc 4)]

-- | What @Terms@ and @Other.Terms@ each bring @:>@ in with, in that order.
termsDisagreeing :: NonEmpty (Text, Fixity)
termsDisagreeing =
  ("Terms", Fixity LeftAssoc 5) :| [("Other.Terms", Fixity RightAssoc 9)]

-- | The fixities each module of the test world exports, or 'Nothing'
-- for one that could not be read.
exportsOf :: Text -> Maybe Fixities
exportsOf = \case
  "Data.Map" -> whichever [(OpName "!", Fixity LeftAssoc 9)]
  "Data.Sequence" ->
    whichever
      [ (OpName "|>", Fixity LeftAssoc 5),
        (OpName "<|", Fixity RightAssoc 5)
      ]
  "Other" -> whichever [(OpName "!", Fixity RightAssoc 4)]
  "Agreeing" -> whichever [(OpName "!", Fixity LeftAssoc 9)]
  "Members" ->
    whichever
      [ (OpName ":|", Fixity RightAssoc 5),
        (OpName "<+>", Fixity LeftAssoc 6)
      ]
  -- Spell @:>@ in different namespaces, as servant and text do.
  "Types" -> Just (Map.fromList [((InTypes, OpName ":>"), Fixity RightAssoc 4)])
  "Terms" -> Just (Map.fromList [((InTerms, OpName ":>"), Fixity LeftAssoc 5)])
  "Other.Terms" ->
    Just (Map.fromList [((InTerms, OpName ":>"), Fixity RightAssoc 9)])
  "Opaque" -> Nothing
  "Other.Opaque" -> Nothing
  _ -> Just Map.empty
  where
    whichever = Just . inBothNamespaces . Map.fromList

-- | What is known in a world made of 'exportsOf' alone.
knowingExports :: Text -> Exports
knowingExports =
  maybe unreadable (\fixities -> mempty{exportsFixities = fixities})
    . exportsOf

-- | A module's scope, in a world given by what each module exports.
scopeIn ::
  -- | What each module exports, by name.
  (Text -> Exports) ->
  -- | The module's source.
  Text ->
  FixityScope
scopeIn = scopeUnder (Is #implicitPrelude)

-- | The same, told whether the module takes the Prelude implicitly.
scopeUnder ::
  -- | Whether the module takes the Prelude implicitly.
  Choice "implicitPrelude" ->
  -- | What each module exports, by name.
  (Text -> Exports) ->
  -- | The module's source.
  Text ->
  FixityScope
scopeUnder implicitPrelude world =
  resolveScope implicitPrelude (world . snd) . pure . pmModule . parsed

-- | The uses of an operator a module makes that its scope cannot settle.
unknownIn ::
  -- | How the module's scope follows from its source.
  (Text -> FixityScope) ->
  -- | The module's source.
  Text ->
  [((Maybe Text, OpName), Unknown)]
unknownIn scope source =
  unknownOperators (scope source) (pure (pmAstNodes (parsed source)))

-- | A scope knowing what every module it can read exports, and nothing
-- about the ones it cannot.
fullScope :: Text -> FixityScope
fullScope = scopeIn knowingExports

-- | The uses of an operator a module makes that 'fullScope' cannot settle.
unsettledIn :: Text -> [((Maybe Text, OpName), Unknown)]
unsettledIn = unknownIn fullScope

-- | A world in which the modules listed certainly bring these names in.
bringing ::
  -- | The modules, each with the names it brings in, by namespace.
  [(Text, [(Namespace, Text)])] ->
  -- | The module asked about.
  Text ->
  Exports
bringing said m =
  (knowingExports m)
    { exportsCertainNames =
        Set.fromList
          [(namespace, OpName op) | (namespace, op) <- concat (lookup m said)]
    }

-- | A world in which the unread modules listed say which names they leave
-- unsettled.
--
-- A module absent from the list says nothing, which is what
-- 'knowingExports' assumes of every one of them.
leavingUnsettled ::
  -- | The modules, each with the names it leaves unsettled.
  [(Text, [Text])] ->
  -- | The module asked about.
  Text ->
  Exports
leavingUnsettled said m = maybe (knowingExports m) unsettled (lookup m said)
  where
    unsettled ops =
      mempty
        { exportsUnknownFixities =
            Map.singleton
              ThisModule
              ( Set.fromList
                  [ (namespace, OpName op)
                  | op <- ops,
                    namespace <- [InTypes, InTerms]
                  ]
              )
        }

-- | A world in which Members exports @T@ with the member @:|@.
--
-- Members declares @<+>@ as well, a member of nothing, so that a list naming
-- @T(..)@ can be seen to bring the one in and leave the other out.
withMembers :: Text -> Exports
withMembers = \case
  "Members" ->
    (knowingExports "Members")
      { exportsMembers =
          Map.singleton (OpName "T") (Set.singleton (InTerms, OpName ":|"))
      }
  m -> knowingExports m

-- | A world in which the unread modules listed are told the members of
-- their names.
--
-- Opaque cannot be read for fixities and says nothing about what it
-- exports, so what the import list brings in is all there is to go on.
suspecting ::
  -- | The modules, each with the members of its names.
  [(Text, [(Text, [Text])])] ->
  -- | The module asked about.
  Text ->
  Exports
suspecting members m =
  (knowingExports m)
    { exportsMembers =
        Map.fromList
          [ (OpName parent, Set.fromList (fmap ((InTerms,) . OpName) kids))
          | (parent, kids) <- concat (lookup m members)
          ]
    }

-- | A world in which the Prelude and a pretty-printer spell one operator
-- the two different ways, as @base@ and @pretty@ really do for @<>@.
--
-- Kept out of 'exportsOf' so that a Prelude which declares something does
-- not have to be reckoned with by every other test in the file.
disagreeingAboutPrelude :: Text -> Exports
disagreeingAboutPrelude =
  maybe unreadable (\fixities -> mempty{exportsFixities = fixities}) . said
  where
    said = \case
      "Prelude" -> whichever [(OpName "<%>", Fixity RightAssoc 6)]
      "Pretty" -> whichever [(OpName "<%>", Fixity LeftAssoc 6)]
      _ -> Just Map.empty
    whichever = Just . inBothNamespaces . Map.fromList

-- | A module's branch leaves, parsed.
leavesOf :: Text -> NonEmpty (HsModule GhcPs)
leavesOf source = case nonEmpty
  =<< either (const Nothing) Just (branchLeaves id source) of
  Nothing -> error "the test input has no branch leaves"
  Just texts -> fmap (pmModule . parsed) texts

-- | A module whose imports and fixity declarations are behind conditionals,
-- one of them importing the Prelude, and whose branches parse together.
conditionalImports :: Text
conditionalImports =
  T.unlines
    [ "module M where",
      "import Data.Map ((!))",
      "#if A",
      "import Data.Sequence",
      "import Prelude ()",
      "#else",
      "import Opaque",
      "#endif",
      "#if B",
      "infixr 5 +++",
      "#endif",
      "(+++) = (++)"
    ]

-- | A module that uses an operator nothing in scope declares, alongside an
-- import that could not be read.
usesUnknown :: Text
usesUnknown = "module M where\nimport Opaque\nf a b = a <??> b\n"

-- | The same, with a second unread import to tell apart from the first.
twoUnread :: Text
twoUnread =
  "module M where\nimport Opaque\nimport Other.Opaque\nf a b = a <??> b\n"

-- | A module that uses a function it defines itself infix, alongside an
-- import that could not be read.
definesItsOwn :: Text
definesItsOwn =
  "module M where\nimport Opaque\nw = 1 `clamp` 2\nclamp :: Int -> Int -> Int\nclamp = max\n"

-- | A Prelude that brings @min@ in, which declares no fixity for it.
preludeBringsMin :: [(Text, [(Namespace, Text)])]
preludeBringsMin = [("Prelude", [(InTerms, "min")])]

-- | A module that takes its Prelude from elsewhere and hides an operator
-- from it, in order to take that operator from a module which spells it the
-- other way round.
takesItsPreludeElsewhere :: Text
takesItsPreludeElsewhere =
  "module M where\nimport Prelude.Compat hiding ((<%>))\nimport Pretty\n"

-- | The same, going on to use the operator it took.
usingItBothWays :: Text
usingItBothWays = takesItsPreludeElsewhere <> "f a b = a <%> b\n"

-- | The uses of an operator a local binding captures in a module made of
-- these declarations, by where each operator starts.
capturedIn :: Text -> [((Int, Int), Fixity)]
capturedIn decls =
  [ ((spanStartLine s - 1, spanStartColumn s), fixity)
  | (s, fixity) <-
      Map.toList
        (capturedUses (pmAstNodes (parsed ("module M where\n" <> decls))))
  ]

-- | An unqualified import of M with this list.
listing :: [ImportItem] -> Import
listing items =
  Import
    { importModule = "M",
      importPackage = Nothing,
      importQualified = False,
      importAlias = "M",
      importNames = Just (False, items)
    }

-- | What @NonEmpty@ has under it, as an interface tells it.
nonEmptyMembers :: Map.Map OpName (Set.Set (Namespace, OpName))
nonEmptyMembers =
  Map.singleton (OpName "NonEmpty") (Set.singleton (InTerms, OpName ":|"))

-- | What a module can reach among terms: unqualified, qualified, and
-- ambiguous.
scopeOf ::
  Text ->
  ( [(OpName, Fixity)],
    [((Text, OpName), Fixity)],
    [(Maybe Text, OpName)]
  )
scopeOf src =
  let reach = scopeInTerms (fullScope src)
   in ( Map.toList (Map.map fst (reachUnqualified reach)),
        Map.toList (Map.map fst (reachQualified reach)),
        Map.keys (reachAmbiguous reach)
      )
