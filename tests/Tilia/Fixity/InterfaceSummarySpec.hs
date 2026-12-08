{-# LANGUAGE OverloadedStrings #-}

-- | What fixity resolution takes from a module's interface.
module Tilia.Fixity.InterfaceSummarySpec (spec) where

import Control.Monad ((<=<))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Test.Hspec

import Tilia.Fixity
import Tilia.Fixity.Interface
  ( Interface (..),
    InterfaceExport (..),
    InterfaceName (..),
    shownInterface,
  )
import Tilia.Fixity.InterfaceSummary
import Tilia.TestUtils (inM, shownHeader)

spec :: Spec
spec = do
  describe "what an interface brings in" $ do
    it "is every name it exports, by namespace" $
      fmap
        (certainNames . summaryCertain)
        ( interfaceOf
            "Control.Applicative"
            "exports:\n  GHC.Base.Alternative{tc rj}{GHC.Base.<|>{v rk} GHC.Base.empty{v rl}}\n  GHC.Base.Functor{tc 2a}|{GHC.Base.<${v rq}}\n"
        )
        `shouldBe` Just
          ( Set.fromList
              [ (InTypes, OpName "Alternative"),
                (InTerms, OpName "<|>"),
                (InTerms, OpName "empty"),
                (InTerms, OpName "<$")
              ]
          )

    it "passes on what other modules declare" $
      fmap
        summaryReexports
        ( interfaceOf
            "Control.Applicative"
            "exports:\n  Control.Applicative.optional{v r1}\n  Data.Functor.<$>{v r3}\n"
        )
        `shouldBe` Just [("Data.Functor", InTerms, OpName "<$>")]

    it "declares the fixities of what it exports itself" $
      fmap
        (Map.toList . summaryDeclares)
        ( interfaceOf
            "M"
            "exports:\n  M.<+>{v r1}\n  M.T{tc r2}{M.T{d r3}}\nfixities infixl 6 <+>{v}, infixr 2 <~>{v}\n"
        )
        `shouldBe` Just [((InTerms, OpName "<+>"), Fixity LeftAssoc 6)]

    it "is every name it exports, by namespace, and the members of each type" $
      fmap
        summaryCertain
        ( summarizeInterface
            "M"
            ( Interface
                "M"
                [ AvailTC (inM InTypes "T") [inM InTypes "T", inM InTerms "C"],
                  Avail (inM InTerms "f")
                ]
                []
            )
        )
        `shouldBe` Just
          ( Certain
              ( Set.fromList
                  [ (InTypes, OpName "T"),
                    (InTerms, OpName "C"),
                    (InTerms, OpName "f")
                  ]
              )
              ( Map.fromList
                  [(OpName "T", Set.fromList [(InTerms, OpName "C")])]
              )
          )

    it "gives a type exported without its members none" $
      fmap
        (certainMembers . summaryCertain)
        ( summarizeInterface
            "M"
            (Interface "M" [AvailTC (inM InTypes "T") [inM InTypes "T"]] [])
        )
        `shouldBe` Just (Map.fromList [(OpName "T", Set.empty)])

    it "does not take a type for exported where only its field is" $
      fmap
        (certainNames . summaryCertain)
        ( summarizeInterface
            "M"
            ( Interface
                "M"
                [AvailTC (inM InTypes "T") [inM InTerms "field"]]
                []
            )
        )
        `shouldBe` Just (Set.fromList [(InTerms, OpName "field")])

    it "passes on the members of a type exported without itself" $
      fmap
        summaryReexports
        ( summarizeInterface
            "M"
            ( Interface
                "M"
                [AvailTC (inN InTypes ":<:") [inN InTerms "inj"]]
                []
            )
        )
        `shouldBe` Just [("N", InTerms, OpName "inj")]

    it "counts built-in syntax among what it exports, and passes none on" $
      fmap
        (\s -> (certainNames (summaryCertain s), summaryReexports s))
        ( summarizeInterface
            "M"
            (Interface "M" [Avail (BuiltInSyntax InTerms (OpName ":"))] [])
        )
        `shouldBe` Just (Set.fromList [(InTerms, OpName ":")], [])

    it "passes over the names it cannot tell, but not the members it can" $
      fmap
        summaryCertain
        ( summarizeInterface
            "M"
            ( Interface
                "M"
                [AvailTC Unneeded [Unneeded, inM InTerms "getSolo"]]
                []
            )
        )
        `shouldBe` Just
          (Certain (Set.fromList [(InTerms, OpName "getSolo")]) Map.empty)

  describe "a fixity for a name the module does not export" $ do
    it "is left out" $
      fmap
        (Map.toList . summaryDeclares)
        ( summarizeInterface
            "M"
            ( Interface
                "M"
                [Avail (inM InTerms "<+>")]
                [ (InTerms, OpName "<+>", Fixity LeftAssoc 3),
                  (InTerms, OpName "<~>", Fixity RightAssoc 2)
                ]
            )
        )
        `shouldBe` Just [((InTerms, OpName "<+>"), Fixity LeftAssoc 3)]

    it "is left out where the module passes on another spelled the same" $
      fmap
        (Map.toList . summaryDeclares)
        ( summarizeInterface
            "M"
            ( Interface
                "M"
                [Avail (inN InTerms "<+>")]
                [(InTerms, OpName "<+>", Fixity LeftAssoc 1)]
            )
        )
        `shouldBe` Just []

    it "is left out for the namespace the name is not exported in" $
      fmap
        (Map.toList . summaryDeclares)
        ( summarizeInterface
            "M"
            ( Interface
                "M"
                [Avail (inM InTerms "+++")]
                [ (InTerms, OpName "+++", Fixity LeftAssoc 5),
                  (InTypes, OpName "+++", Fixity RightAssoc 2)
                ]
            )
        )
        `shouldBe` Just [((InTerms, OpName "+++"), Fixity LeftAssoc 5)]

  describe "the module an interface is of" $ do
    it "is refused where it is not the one asked for" $ do
      let lazy = shownHeader "Data.Map.Lazy" <> "fixities infixl 9 !{v}\n"
      (summarizeInterface "Data.Map.Strict" =<< shownInterface lazy)
        `shouldBe` Nothing

    it "is read where it is the one asked for" $
      fmap
        (Map.toList . summaryDeclares)
        (interfaceOf "M" "exports:\n  M.!{v r1}\nfixities infixl 9 !{v}\n")
        `shouldBe` Just [((InTerms, OpName "!"), Fixity LeftAssoc 9)]

-- | What an interface of this shape says, for the module named.
interfaceOf :: Text -> Text -> Maybe InterfaceSummary
interfaceOf modName =
  summarizeInterface modName <=< shownInterface . (shownHeader modName <>)

-- | A name another module, N, declares.
inN :: Namespace -> Text -> InterfaceName
inN namespace = InterfaceName "N" namespace . OpName
