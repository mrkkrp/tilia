{-# LANGUAGE OverloadedStrings #-}

-- | Cabal scripts.
module Tilia.Cabal.ScriptSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Distribution.PackageDescription (BuildInfo (..))
import Distribution.Pretty (prettyShow)
import Language.Haskell.Extension (Language (..))
import Test.Hspec

import Tilia.Cabal.Package (PackageProblem (..))
import Tilia.Cabal.Script

spec :: Spec
spec = do
  describe "a cabal script's block" $ do
    it "lies between lines that hold its markers alone" $ do
      hasBlock "{- cabal:\nbuild-depends: base\n-}\n" `shouldBe` True
      hasBlock "#!/usr/bin/env cabal\n{- cabal:  \n-}\t\n" `shouldBe` True
      hasBlock " {- cabal:\n-}\n" `shouldBe` False
      hasBlock "{- cabal: build-depends: base -}\n" `shouldBe` False
      hasBlock "{- cabal:\nbuild-depends: base\n" `shouldBe` False

    it "names what the script depends on and puts in force" $
      fmap
        ( \bi ->
            ( fmap prettyShow (targetBuildDepends bi),
              fmap prettyShow (defaultExtensions bi)
            )
        )
        ( parseCabalScriptBuildInfo
            "S.hs"
            ( script
                [ "build-depends: base, text >=2",
                  "default-extensions: LambdaCase"
                ]
            )
        )
        `shouldBe` Right (["base", "text >=2"], ["LambdaCase"])

    it "is in Haskell2010 where it names no language, as cabal reads it" $ do
      defaultLanguage
        <$> parseCabalScriptBuildInfo "S.hs" (script ["build-depends: base"])
        `shouldBe` Right (Just Haskell2010)
      defaultLanguage
        <$> parseCabalScriptBuildInfo
          "S.hs"
          (script ["default-language: GHC2021"])
        `shouldBe` Right (Just GHC2021)

    it "is said to be missing where there is none" $
      () <$ parseCabalScriptBuildInfo "S.hs" "main = pure ()\n"
        `shouldBe` Left (ScriptBlockMissing "S.hs" "{- cabal: … -} block")

    it "is said not to parse where it does not" $
      case parseCabalScriptBuildInfo "S.hs" (script ["build-depends: {"]) of
        Left (PackageMalformed file _) -> file `shouldBe` "S.hs"
        other -> expectationFailure ("read as " <> show (() <$ other))

-- | A script whose @{- cabal: … -}@ block holds these lines.
script :: [Text] -> Text
script ls =
  T.unlines
    (["#!/usr/bin/env cabal", "{- cabal:"] <> ls <> ["-}", "main = pure ()"])

-- | Whether a file holds a cabal script's block.
hasBlock :: Text -> Bool
hasBlock text = case parseCabalScriptBuildInfo "S.hs" text of
  Left (ScriptBlockMissing _ _) -> False
  _ -> True
