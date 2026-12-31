{-# LANGUAGE OverloadedStrings #-}

-- | Stack scripts.
module Tilia.Stack.ScriptSpec (spec) where

import Data.Text (Text)
import Distribution.PackageDescription (BuildInfo (..))
import Distribution.Pretty (prettyShow)
import Test.Hspec

import Tilia.Cabal.Package (PackageProblem (..))
import Tilia.Stack.Script

spec :: Spec
spec = do
  describe "a stack script's header" $ do
    it "is a line comment after the shebang" $
      dependenciesOf
        "#!/usr/bin/env stack\n\
        \-- stack script --resolver lts-22.0 --package text --package containers\n\
        \main = pure ()\n"
        `shouldBe` Right ["text", "containers"]

    it "is a block comment, over several lines" $
      dependenciesOf
        "#!/usr/bin/env stack\n\
        \{- stack\n\
        \  script\n\
        \  --resolver lts-22.0\n\
        \  --package turtle\n\
        \  --package \"stm async\"\n\
        \  --package http-client,http-conduit\n\
        \-}\n\
        \main = pure ()\n"
        `shouldBe` Right
          ["turtle", "stm", "async", "http-client", "http-conduit"]

    it "is there without a shebang, and in older forms" $ do
      dependenciesOf "-- stack --resolver lts-3.2 runghc --package=turtle\n"
        `shouldBe` Right ["turtle"]
      dependenciesOf "{- stack script -}\nmain = pure ()\n" `shouldBe` Right []

    it "is said to be missing where there is none" $ do
      dependenciesOf "main = pure ()\n"
        `shouldBe` Left (ScriptBlockMissing "S.hs" "-- stack header")
      dependenciesOf "-- stacked\nmain = pure ()\n"
        `shouldBe` Left (ScriptBlockMissing "S.hs" "-- stack header")
      dependenciesOf "main = pure ()\n-- stack script --package text\n"
        `shouldBe` Left (ScriptBlockMissing "S.hs" "-- stack header")

    it "names no edition, leaving GHC's" $
      defaultLanguage <$> parseStackScriptBuildInfo "S.hs" "-- stack script\n"
        `shouldBe` Right Nothing

    it "is refused where it names a package that cannot be" $
      case parseStackScriptBuildInfo "S.hs" "-- stack script --package !!\n" of
        Left (PackageMalformed file _) -> file `shouldBe` "S.hs"
        other -> expectationFailure ("read as " <> show (() <$ other))

-- | The packages a script that holds this text depends on.
dependenciesOf :: Text -> Either PackageProblem [String]
dependenciesOf text =
  fmap prettyShow . targetBuildDepends <$> parseStackScriptBuildInfo "S.hs" text
