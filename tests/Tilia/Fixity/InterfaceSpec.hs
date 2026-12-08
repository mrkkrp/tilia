{-# LANGUAGE OverloadedStrings #-}

-- | Interfaces, read off what @ghc --show-iface -dppr-debug@ prints and
-- straight out of interface files, the one against the other for the
-- modules of the packages this project is built against.
--
-- The samples of printed output are cut from real output rather than
-- invented, since the whole risk there is in the format: this is a
-- pretty-printer's idea of an interface, not a documented one.
--
-- Every module is decoded, but only those that offer fixities or hold a
-- key the table passed over, and a fixed eighth of the rest, are checked
-- against @ghc@, which costs a process per module and was most of the
-- suite's run time.
module Tilia.Fixity.InterfaceSpec (spec) where

import Control.Applicative ((<|>))
import Control.Exception (evaluate)
import Data.ByteString qualified as BS
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath ((</>))
import Test.Hspec

import Tilia.Cabal.Plan (BuildPlan)
import Tilia.Fixity
  ( Certain (..),
    Direction (..),
    Fixities,
    Fixity (..),
    Namespace (..),
    OpName (..),
  )
import Tilia.Fixity.Interface
import Tilia.Fixity.InterfaceSummary
  ( InterfaceSummary (..),
    summarizeInterface,
  )
import Tilia.PackageDb (readInstalledPackages)
import Tilia.TestUtils (fingerprint, inM, shownHeader, withFiles)
import Tilia.Utils (inParallel)
import Tilia.WithProjectPlan
  ( Dependency (..),
    dependenciesOf,
    testsFor,
    withProjectPlan,
  )

spec :: Spec
spec = do
  printed
  decoding
  primops
  withProjectPlan withPlan

-- | Reading what @ghc --show-iface@ prints.
printed :: Spec
printed = do
  describe "what a module exports" $ do
    it "reads each name with the namespace it is in" $
      exportsOf
        "exports:\n  Control.Applicative.optional{v r1}\n  GHC.Types.Type{(w) tc 32Q}\n"
        `shouldBe` Just
          [ Avail (inApplicative InTerms "optional"),
            Avail (InterfaceName "GHC.Types" InTypes (OpName "Type"))
          ]

    it "reads a type with its members, itself first" $
      exportsOf
        "exports:\n  GHC.Generics.:*:{tc 34A}{GHC.Generics.:*:{d r2}}\n"
        `shouldBe` Just
          [ AvailTC
              (inGenerics InTypes ":*:")
              [inGenerics InTypes ":*:", inGenerics InTerms ":*:"]
          ]

    it "reads a type a bar says is exported without itself" $
      exportsOf "exports:\n  GHC.Base.Functor{tc 2a}|{GHC.Base.<${v rq}}\n"
        `shouldBe` Just
          [ AvailTC
              (InterfaceName "GHC.Base" InTypes (OpName "Functor"))
              [InterfaceName "GHC.Base" InTerms (OpName "<$")]
          ]

    it "reads members made of dots and bars" $
      exportsOf
        "exports:\n  GHC.Internal.Bits.Bits{tc rb}{GHC.Internal.Bits..&.{v rc} GHC.Internal.Bits..|.{v rd}}\n"
        `shouldBe` Just
          [ AvailTC
              (inBits InTypes "Bits")
              [inBits InTypes "Bits", inBits InTerms ".&.", inBits InTerms ".|."]
          ]

    it "reads a record field as GHC 9.8 prints it" $
      exportsOf
        "exports:\n  M.T{tc r2}{M.+++{fld r3} M.T{d r4} M.foo{fld r5}}\n"
        `shouldBe` Just
          [ AvailTC
              (inM InTypes "T")
              [inM InTypes "T", inM InTerms "+++", inM InTerms "T", inM InTerms "foo"]
          ]

    it "reads a record field as GHC 9.6 prints it, by its label" $
      exportsOf
        "exports:\n  M.T{tc r2}{M.T{d r3} +++{M.$sel:+++:T{v r4}}+dup+sel foo{M.$sel:foo:T{v r5}}+dup+sel}\n  GHC.Generics.M1{tc 34w}{GHC.Generics.M1{d ru} unM1{GHC.Generics.unM1{v rv}}-dup+sel}\n"
        `shouldBe` Just
          [ AvailTC
              (inM InTypes "T")
              [inM InTypes "T", inM InTerms "T", inM InTerms "+++", inM InTerms "foo"],
            AvailTC
              (inGenerics InTypes "M1")
              [ inGenerics InTypes "M1",
                inGenerics InTerms "M1",
                inGenerics InTerms "unM1"
              ]
          ]

    it "passes over built-in syntax, which it prints bare" $
      exportsOf "exports:\n  []\n  GHC.Types.~{(w) tc 31i}\n"
        `shouldBe` Just
          [ Avail Unneeded,
            Avail (InterfaceName "GHC.Types" InTypes (OpName "~"))
          ]

    it "reads a tuple with the commas in its name" $
      exportsOf
        "exports:\n  (,){GHC.Internal.Tuple.(,){(w) d 55_6}}\n  GHC.Internal.Tuple.getSolo{v r1}\n"
        `shouldBe` Just
          [ AvailTC
              Unneeded
              [Unneeded, inTuple InTerms "(,)"],
            Avail (inTuple InTerms "getSolo")
          ]

    it "reads nothing where one entry cannot be read" $ do
      exportsOf "exports:\n  M.f{v r1}\n  M.g{zz r2}\n" `shouldBe` Nothing
      exportsOf "exports:\n  M.f{v r1}\n  g{v r2}\n" `shouldBe` Nothing

  describe "what a module declares" $ do
    it "reads a fixity line wrapped across lines, by namespace" $
      fixitiesOf
        "fixities infixr -1 ->{tc}, infixr 5 :{d}, infix 4 ~{tc},\n\
        \         infix 4 ~~{tc}\n"
        `shouldBe` [ (InTypes, OpName "->", Fixity RightAssoc (-1)),
                     (InTerms, OpName ":", Fixity RightAssoc 5),
                     (InTypes, OpName "~", Fixity NoAssoc 4),
                     (InTypes, OpName "~~", Fixity NoAssoc 4)
                   ]

    it "keeps a type and a constructor of one name apart" $
      fixitiesOf
        "fixities infixr 6 :*:{d}, infixr 6 :*:{tc}, infixr 5 :+:{tc}\n"
        `shouldBe` [ (InTerms, OpName ":*:", Fixity RightAssoc 6),
                     (InTypes, OpName ":*:", Fixity RightAssoc 6),
                     (InTypes, OpName ":+:", Fixity RightAssoc 5)
                   ]

    it "passes over an entry it cannot read, and keeps the rest" $
      fixitiesOf
        "fixities infixl notadigit ?{v}, infixl 9 !{v}, infixl 9 ?, infixl\n"
        `shouldBe` [(InTerms, OpName "!", Fixity LeftAssoc 9)]

  describe "sections it has no use for" $
    it "is not confused by the rest of the file" $ do
      let out =
            "Magic: Wanted 33214052,\n\
            \       got    33214052\n\
            \Version: Wanted 9067,\n\
            \         got    9067\n\
            \interface Data.Bits 9067\n\
            \  interface hash: efd3cbc01244a91d72b3a670a9191f4b\n\
            \exports:\n\
            \  Data.Bits.!<<.{v r1}\n\
            \direct module dependencies:\n\
            \fixities infixl 8 !<<.{v}\n\
            \instance GHC.Base.Alternative{tc rj} [Control.Applicative.ZipList{tc rd}]\n\
            \trusted: none\n"
      fmap interfaceFixities (shownInterface out)
        `shouldBe` Just [(InTerms, OpName "!<<.", Fixity LeftAssoc 8)]

  describe "output it will not read" $ do
    it "refuses what does not name a module at all" $
      shownInterface "some future rendering we do not recognise\n"
        `shouldBe` Nothing

-- | What decoding refuses, and what reading then makes of it.
decoding :: Spec
decoding = do
  describe "decoding" $ do
    it "refuses what is not an interface file" $
      decodeInterface (BS.pack [0, 0, 0, 0])
        `shouldBe` Left "not a 64-bit interface file: 0"

    it "refuses an interface of a series it cannot read" $
      decodeInterface (BS.pack (magic <> [4, 57, 48, 56, 49]))
        `shouldBe` Left "unsupported interface version 9081"

    it "refuses a file cut short" $
      decodeInterface (BS.pack (magic <> [4, 57, 49, 52, 49]))
        `shouldBe` Left "unexpected end of file"

  describe "reading an interface file" $
    it "says nothing of a file neither decoding nor ghc can read" $
      withFiles [("M.hi", "not an interface\n")] $ \dir ->
        readInterface (dir </> "M.hi") `shouldReturn` Nothing
  where
    magic = [0x01, 0xfa, 0xce, 0x64]

-- | The fixities of the primitive operations, which no interface holds.
primops :: Spec
primops =
  describe "the fixities of the primitive operations"
    $ it "give seq its fixity under the name each series gives the module"
    $ [ Map.lookup (InTerms, OpName "seq") =<< Map.lookup m primopFixities
      | m <- ["GHC.Prim", "GHC.Internal.Prim"]
      ]
      `shouldBe` replicate 2 (Just (Fixity RightAssoc 0))

withPlan :: BuildPlan -> Spec
withPlan plan = do
  installed <- runIO readInstalledPackages
  dependencies <- runIO (dependenciesOf (const True) plan installed)
  let modules = concatMap depModules dependencies
  declaredIn <- runIO (Map.fromList . concat <$> traverse declarations modules)
  let declared m = Map.lookup m declaredIn <|> Map.lookup m primopFixities
  describe "interface files read directly" $ do
    it "are there to read" $
      length modules `shouldSatisfy` (>= 500)

    it "decode, every one of them" $ do
      failures <- concat <$> inParallel undecodable modules
      failures `shouldBe` []

    it "are read by readInterface as they decode" $ do
      different <- concat <$> inParallel readDifferently modules
      different `shouldBe` []

    for_ (concatMap testsFor dependencies) $ \(label, chunk) ->
      it ("agree with ghc --show-iface on " <> label) $ do
        found <- concat <$> inParallel (disagreeing declared) chunk
        found `shouldBe` []
  where
    declarations (m, path) = do
      bytes <- BS.readFile path
      pure
        [ ( m,
            Map.fromList
              [ ((namespace, op), fixity)
              | (namespace, op, fixity) <- interfaceFixities hi
              ]
          )
        | Right hi <- [decodeInterface bytes]
        ]
    undecodable (m, path) = do
      bytes <- BS.readFile path
      evaluate [(m, why) | Left why <- [decodeInterface bytes]]
    readDifferently (m, path) = do
      decoded <-
        either (const Nothing) Just . decodeInterface <$> BS.readFile path
      read' <- readInterface path
      evaluate [m | read' /= decoded]
    -- Forced before it is returned, so that the output of ghc, which is
    -- hundreds of megabytes across a run, is not kept alive until the end.
    disagreeing declared (m, path) = do
      decoded <-
        either (const Nothing) Just . decodeInterface <$> BS.readFile path
      case decoded of
        Just hi
          | Just d <- summarizeInterface m hi,
            not (Set.null (offered declared m d)) || passesOver hi || sampled m -> do
              out <- showIface path
              let shown = summarizeInterface m =<< shownInterface =<< out
              let found = case shown of
                    Nothing -> [(m, "ghc --show-iface gave nothing to compare")]
                    Just s -> [(m, x) | x <- disagreements declared m d s]
              found <$ evaluate (length found)
        _ -> pure []

-- | Whether an interface holds a key the table for its series passed over.
--
-- A key the table should have listed would be passed over too, and the
-- module could then look as if it offered nothing.
passesOver :: Interface -> Bool
passesOver = any (elem Unneeded . names) . interfaceExports
  where
    names (Avail n) = [n]
    names (AvailTC p ns) = p : ns

-- | Whether a module is in the fixed eighth of the rest, which are checked
-- against @ghc@ all the same.
--
-- Chosen by a 'fingerprint' of the name, so that it is the same modules on
-- every run and machine.
sampled :: Text -> Bool
sampled m = fingerprint (T.unpack m) `mod` 8 == 0

-- | Where a direct reading and the text disagree about what fixities depend
-- on.
disagreements ::
  -- | The fixities each module declares, where they can be read.
  (Text -> Maybe Fixities) ->
  -- | The module, by name.
  Text ->
  -- | What reading the interface directly gives.
  InterfaceSummary ->
  -- | What @ghc --show-iface@ gives.
  InterfaceSummary ->
  [Text]
disagreements declared m direct shown =
  ["fixities" | summaryDeclares direct /= summaryDeclares shown]
    <> [ "offered fixities"
       | offered declared m direct /= offered declared m shown
       ]
    <> ["members" | members direct /= members shown]
    <> ["certain names" | certain direct /= certain shown]
  where
    certain i =
      Set.filter
        ((`Set.member` withFixities) . snd)
        (certainNames (summaryCertain i))
    members i =
      Map.filter (not . Set.null) $
        Map.map
          (Set.filter (`Set.member` withFixities) . Set.map snd)
          (certainMembers (summaryCertain i))
    withFixities = Set.map (OpName . fst) (offered declared m direct)

-- | Every fixity a module offers, its own and those of what it reexports,
-- by operator.
offered ::
  (Text -> Maybe Fixities) -> Text -> InterfaceSummary -> Set (Text, String)
offered declared m i =
  byOperator (summaryDeclares i)
    <> Set.unions
      [ byOperator (Map.filterWithKey (\(_, o) _ -> o == op) fixities)
      | (from, _, op) <- summaryReexports i,
        from /= m,
        Just fixities <- [declared from]
      ]

-- | Fixities by the operator alone, namespace aside.
byOperator :: Fixities -> Set (Text, String)
byOperator =
  Set.fromList
    . fmap (\((_, OpName op), fixity) -> (op, show fixity))
    . Map.toList

-- | What an interface of this shape exports, as decoding it would give it.
exportsOf :: Text -> Maybe [InterfaceExport]
exportsOf = fmap interfaceExports . shownInterface . (shownHeader "M" <>)

-- | The fixities an interface of this shape declares, as decoding it would
-- give them.
fixitiesOf :: Text -> [(Namespace, OpName, Fixity)]
fixitiesOf =
  maybe [] interfaceFixities . shownInterface . (shownHeader "M" <>)

-- | A name @GHC.Generics@ declares.
inGenerics :: Namespace -> Text -> InterfaceName
inGenerics namespace = InterfaceName "GHC.Generics" namespace . OpName

-- | A name @GHC.Internal.Bits@ declares.
inBits :: Namespace -> Text -> InterfaceName
inBits namespace = InterfaceName "GHC.Internal.Bits" namespace . OpName

-- | A name @Control.Applicative@ declares.
inApplicative :: Namespace -> Text -> InterfaceName
inApplicative namespace =
  InterfaceName "Control.Applicative" namespace . OpName

-- | A name @GHC.Internal.Tuple@ declares.
inTuple :: Namespace -> Text -> InterfaceName
inTuple namespace = InterfaceName "GHC.Internal.Tuple" namespace . OpName
