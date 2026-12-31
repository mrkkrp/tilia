{-# LANGUAGE OverloadedStrings #-}

-- | Why a file could not be formatted.
module Tilia.Format.ErrorSpec (spec) where

import Test.Hspec

import Tilia.Cabal.Package (PackageProblem (..))
import Tilia.Cpp (CppError (..))
import Tilia.Format.Error

spec :: Spec
spec =
  describe "telling a decline from a failure" $ do
    it "counts what we would not touch as a decline" $
      fmap
        declines
        [ PositionPragmas "A.hs",
          CppUnsupported "A.hs" TooManyConfigurations,
          UnknownFixity "A.hs" []
        ]
        `shouldBe` [True, True, True]

    it "counts what we could not read or make sense of as a failure" $
      fmap
        declines
        [ Unreadable "A.hs" "no such file",
          NoPackage "A.hs" NoPackageFile,
          NoPackage "S.hs" (ScriptBlockMissing "S.hs" "{- cabal: … -} block"),
          NoProject "A.hs",
          NotEquivalent "A.hs" "f = 1 became f = 2",
          NotIdempotent "A.hs" "line 12 differs",
          ProseMoved "A.lhs" 6,
          Threw "A.hs" "boom"
        ]
        `shouldBe` [False, False, False, False, False, False, False, False]
