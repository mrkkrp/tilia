{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Generators for documents and spans.
module Tilia.Gen
  ( AnyDoc (..),
    PlainDoc (..),
    FlatSafeDoc (..),
    AnySpan (..),
    docTexts,
  )
where

import Data.List.NonEmpty qualified as NE
import Data.Maybe (isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Test.QuickCheck

import Tilia.Doc
import Tilia.Doc.Combinators (separatingSemicolon)
import Tilia.Span

----------------------------------------------------------------------------
-- Spans

-- | An arbitrary span.
newtype AnySpan = AnySpan Span
  deriving (Eq, Show)

instance Arbitrary AnySpan where
  arbitrary = AnySpan <$> genSpan
  shrink (AnySpan s) = AnySpan <$> shrinkSpan s

-- | A span that does not end before it starts.
genSpan :: Gen Span
genSpan = do
  l0 <- choose (1, 20)
  n <- choose (0, 5)
  c0 <- choose (1, 40)
  c1 <- choose (if n == 0 then c0 else 1, 80)
  pure (mkSpan (l0, c0) (l0 + n, c1))

-- | A span over several lines cut down to its first line.
shrinkSpan :: Span -> [Span]
shrinkSpan s =
  [ mkSpan
      (spanStartLine s, spanStartColumn s)
      (spanStartLine s, max (spanStartColumn s) (spanEndColumn s))
  | spanStartLine s /= spanEndLine s
  ]

----------------------------------------------------------------------------
-- Documents

-- | Text for a 'DText' node.
genText :: Gen Text
genText = T.pack <$> resize 4 (listOf1 (elements "abcxyz(),;"))

-- | Any document at all.
newtype AnyDoc = AnyDoc Doc
  deriving (Eq, Show)

instance Arbitrary AnyDoc where
  arbitrary = AnyDoc <$> sized (genDoc True True)
  shrink (AnyDoc d) = AnyDoc <$> shrinkDoc d

-- | A document with no 'DVariant', no 'DPrefer' and no comment held back,
-- whose text comes out in the order it is written in.
newtype PlainDoc = PlainDoc Doc
  deriving (Eq, Show)

instance Arbitrary PlainDoc where
  arbitrary = PlainDoc <$> sized (genDoc False True)
  shrink (PlainDoc d) = PlainDoc <$> shrinkDoc d

-- | A document that cannot break on its own.
newtype FlatSafeDoc = FlatSafeDoc Doc
  deriving (Eq, Show)

instance Arbitrary FlatSafeDoc where
  arbitrary = FlatSafeDoc <$> sized (genDoc False False)
  shrink (FlatSafeDoc d) = FlatSafeDoc <$> shrinkDoc d

-- | Build a document, in which the text before a 'DVerbatimBreak' may end
-- in a tab where the break keeps whitespace and in a space where it trims
-- it.
genDoc ::
  -- | Whether 'DVariant', 'DPrefer' and comments held back may appear.
  Bool ->
  -- | Whether things that force a break may appear.
  Bool ->
  -- | The size parameter.
  Int ->
  Gen Doc
genDoc withVariant withBreaks = go
  where
    go n
      | n <= 1 = leaf
      | otherwise = oneof (leaf : branches)
      where
        half = n `div` 2
        branches =
          [ DCat <$> go half <*> go half,
            DAligned <$> choose (0, 2) <*> go (n - 1),
            DAligned 2 . (separatingSemicolon <>) <$> go (n - 1),
            do
              s <- liftArbitrary genSpan
              others <- resize 2 (listOf (liftArbitrary genSpan))
              names <- NE.nub . NE.fromList <$> shuffle (s : others)
              steps <- choose (0, 2)
              a <- go half `suchThat` (/= DEmpty)
              b <- go half
              pure (DReferent s a <> DIndented steps (Ptr names) b),
            DCppMarginNote <$> go (n - 1),
            DLocated <$> genSpan <*> go (n - 1),
            DFence <$> genSpan <*> go (n - 1),
            DSeparator
              <$> elements [LeadingSeparator, TrailingSeparator]
              <*> go half
              <*> go half,
            DBracket
              <$> elements [OpeningBracket, ClosingBracket]
              <*> liftArbitrary genSpan
              <*> go (n - 1)
          ]
            <> [ DGroup <$> elements [Flat, Broken, Frangible] <*> go (n - 1)
               | withBreaks
               ]
            <> [ do
                   ds <- resize 2 (listOf1 (go half))
                   cs <- elements [[], [conditional (length ds)]]
                   DCppChoice cs (zip ("if A" : repeat "elif B") ds) <$> go half
               | withBreaks
               ]
            <> [ choice <$> go half <*> go half
               | withVariant,
                 choice <- [DVariant, DPrefer]
               ]
    leaf =
      oneof $
        [ pure DEmpty,
          DText <$> elements [Plain, Hugging, QuotationOpener] <*> genText,
          pure DSpace,
          pure DBreak,
          pure DBreak',
          pure DDeclarationsStart,
          DComment InPlace <$> genSpan <*> pure (DText Plain "{- a -}")
        ]
          <> ( if withBreaks
                 then
                   [ pure DNewline,
                     verbatim TrimWhitespace " ",
                     verbatim KeepWhitespace "\t",
                     DDeclDelimiter
                       <$> elements [DeclJoined, DeclAdjacent, DeclSeparate],
                     DCppDirective <$> genSpan <*> elements ["define A", "undef A"],
                     DComment
                       <$> elements
                         ( [EndsTheLine, OnItsOwnLines False, OnItsOwnLines True]
                             <> [ HeldBack spill
                                | withVariant,
                                  spill <-
                                    [ SpillAtIndentation,
                                      SpillUnderPrevious,
                                      SpillAtMargin
                                    ]
                                ]
                         )
                       <*> genSpan
                       <*> oneof
                         [ DText Plain <$> elements ["-- b", "-- | c", "{- d -}"],
                           verbatim TrimWhitespace " "
                         ]
                   ]
                 else []
             )
    verbatim trailing ending =
      ( \a start b ->
          DText Plain a <> DVerbatimBreak start trailing <> DText Plain b
      )
        <$> ((<>) <$> genText <*> elements ["", ending])
        <*> elements [AtIndent, AtMargin]
        <*> genText

-- | A conditional as its author wrote it, over so many alternatives.
conditional :: Int -> Conditional
conditional n =
  Conditional
    []
    (take n ("ifdef A" : repeat "elif defined(B)"))
    " /* A */"
    " /* A */"

-- | Smaller documents, none with a relation naming no referent written
-- before it.
shrinkDoc :: Doc -> [Doc]
shrinkDoc = filter (not . dangles) . smaller

-- | Smaller documents.
smaller :: Doc -> [Doc]
smaller = \case
  DEmpty -> []
  DText c t -> DText c <$> filter (not . T.null) (T.inits (T.dropEnd 1 t))
  DSpace -> [DEmpty]
  DBreak -> [DEmpty, DSpace]
  DBreak' -> [DEmpty]
  DNewline -> [DEmpty]
  DVerbatimBreak _ _ -> [DEmpty]
  DCat a b ->
    [DEmpty, a, b]
      <> [DCat a' b | a' <- smaller a]
      <> [DCat a b' | b' <- smaller b]
  DReferent k d -> [DEmpty, d] <> [DReferent k d' | d' <- smaller d]
  DIndented n p d -> [DEmpty, d] <> [DIndented n p d' | d' <- smaller d]
  DAligned n d -> [DEmpty, d] <> [DAligned n d' | d' <- smaller d]
  DCppMarginNote d -> [DEmpty, d] <> [DCppMarginNote d' | d' <- smaller d]
  DGroup l d -> [DEmpty, d] <> [DGroup l d' | d' <- smaller d]
  DVariant a b -> [DEmpty, a, b]
  DPrefer a b -> [DEmpty, a, b]
  DLocated s d -> [DEmpty, d] <> [DLocated s d' | d' <- smaller d]
  DFence s d -> [DEmpty, d] <> [DFence s d' | d' <- smaller d]
  DDeclDelimiter _ -> [DEmpty]
  DSeparator e l t ->
    [DEmpty, l, t]
      <> [DSeparator e l' t | l' <- smaller l]
      <> [DSeparator e l t' | t' <- smaller t]
  DBracket b s d -> [DEmpty, d] <> [DBracket b s d' | d' <- smaller d]
  DComment s c d -> [DEmpty, d] <> [DComment s c d' | d' <- smaller d]
  DCppChoice _ bs e -> [DEmpty, e] <> fmap snd bs
  DCppDirective _ _ -> [DEmpty]
  DDeclarationsStart -> [DEmpty]

-- | Does a relation name no referent written before it?
dangles :: Doc -> Bool
dangles = isNothing . written []
  where
    written seen = \case
      DReferent k d -> written (k : seen) d
      DIndented _ (Ptr ks) d
        | any (`elem` seen) ks -> written seen d
        | otherwise -> Nothing
      DCat a b -> written seen a >>= (`written` b)
      DVariant a b -> both seen a b
      DPrefer a b -> both seen a b
      DSeparator _ l t -> both seen l t
      DCppChoice _ bs e ->
        foldr
          (\x acc -> common <$> acc <*> written seen x)
          (written seen e)
          (fmap snd bs)
      d -> maybe (Just seen) (written seen . snd) (unwrap d)
    both seen a b = common <$> written seen a <*> written seen b
    common xs ys = filter (`elem` ys) xs

-- | Every fragment of literal text the document prints, in order.
--
-- Undefined in the presence of 'DVariant' and 'DPrefer', which contribute
-- one of two possible sequences depending on a layout or a width this
-- function cannot see, and of a comment held back past text after it; that
-- is what 'PlainDoc' exists to exclude.
docTexts :: Doc -> [Text]
docTexts = \case
  DEmpty -> []
  DText _ t -> [t]
  DSpace -> []
  DBreak -> []
  DBreak' -> []
  DNewline -> []
  DVerbatimBreak _ _ -> []
  DCat a b -> docTexts a <> docTexts b
  DReferent _ d -> docTexts d
  DIndented _ _ d -> docTexts d
  DAligned _ d -> docTexts d
  DCppMarginNote d -> docTexts d
  DGroup _ d -> docTexts d
  DVariant a _ -> docTexts a
  DPrefer a _ -> docTexts a
  DLocated _ d -> docTexts d
  DFence _ d -> docTexts d
  DDeclDelimiter _ -> []
  DSeparator LeadingSeparator l _ -> docTexts l
  DSeparator TrailingSeparator _ t -> docTexts t
  DBracket _ _ d -> docTexts d
  DComment _ _ d -> docTexts d
  DCppChoice cs bs e ->
    let c = listToMaybe cs
        guards = maybe (fmap fst bs) conditionalGuards c
        afterElse = foldMap conditionalElse c
     in concat [("#" <> g) : docTexts d | (g, d) <- zip guards (fmap snd bs)]
          <> ["#else" <> afterElse | not (printsNothing e && T.null afterElse)]
          <> docTexts e
          <> ["#endif" <> foldMap conditionalEndif c]
  DCppDirective _ t -> ["#" <> t]
  DDeclarationsStart -> []
