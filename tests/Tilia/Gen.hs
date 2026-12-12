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

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Test.QuickCheck

import Tilia.Doc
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
genText = T.pack <$> resize 4 (listOf1 (elements "abcxyz(),;#+'"))

-- | Any document at all.
newtype AnyDoc = AnyDoc Doc
  deriving (Eq, Show)

instance Arbitrary AnyDoc where
  arbitrary = AnyDoc <$> sized (genDoc True True)
  shrink (AnyDoc d) = AnyDoc <$> shrinkDoc d

-- | A document with no 'DVariant' and no comment held back, whose text
-- comes out in the order it is written in.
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

-- | Build a document.
genDoc ::
  -- | Whether 'DVariant' and comments held back may appear.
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
            DAligned 0 <$> go (n - 1),
            ( \s steps a b ->
                DReferent s a <> DIndented steps (Ptr (s :| [])) b
            )
              <$> liftArbitrary genSpan
              <*> choose (0, 2)
              <*> go half `suchThat` (/= DEmpty)
              <*> go half,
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
            <> [ DCppChoice []
                   <$> ( zip ("if A" : repeat "elif B")
                           <$> resize 2 (listOf1 (go half))
                       )
                   <*> go half
               | withBreaks
               ]
            <> [ DVariant <$> go half <*> go half
               | withVariant
               ]
    leaf =
      oneof $
        [ pure DEmpty,
          DText <$> genText,
          pure DSpace,
          DSpaceGuardAgainst
            <$> elements
              [ UnboxedOpening,
                UnboxedClosing,
                OneOperator,
                CharacterLiteral,
                Tick
              ],
          pure DBreak,
          pure DBreak',
          pure DDeclarationsStart,
          DComment InPlace <$> genSpan <*> pure (DText "{- a -}")
        ]
          <> ( if withBreaks
                 then
                   [ pure DNewline,
                     verbatim,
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
                         [ DText <$> elements ["-- b", "-- | c", "{- d -}"],
                           verbatim
                         ]
                   ]
                 else []
             )
    verbatim =
      (\a start b -> DText a <> DVerbatimBreak start TrimWhitespace <> DText b)
        <$> genText
        <*> elements [AtIndent, AtMargin]
        <*> genText

-- | Smaller documents, none with a relation naming no referent written
-- before it.
shrinkDoc :: Doc -> [Doc]
shrinkDoc = filter (not . dangles) . smaller

-- | Smaller documents.
smaller :: Doc -> [Doc]
smaller = \case
  DEmpty -> []
  DText t -> DText <$> filter (not . T.null) (T.inits t)
  DSpace -> [DEmpty]
  DSpaceGuardAgainst _ -> [DEmpty, DSpace]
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
-- Undefined in the presence of 'DVariant', which contributes one of two
-- possible sequences depending on a layout this function cannot see, and
-- of a comment held back past text after it; that is what 'PlainDoc'
-- exists to exclude.
docTexts :: Doc -> [Text]
docTexts = \case
  DEmpty -> []
  DText t -> [t]
  DSpace -> []
  DSpaceGuardAgainst _ -> []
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
  DLocated _ d -> docTexts d
  DFence _ d -> docTexts d
  DDeclDelimiter _ -> []
  DSeparator LeadingSeparator l _ -> docTexts l
  DSeparator TrailingSeparator _ t -> docTexts t
  DBracket _ _ d -> docTexts d
  DComment _ _ d -> docTexts d
  DCppChoice _ bs e ->
    concat [("#" <> c) : docTexts d | (c, d) <- bs]
      <> ["#else" | not (printsNothing e)]
      <> docTexts e
      <> ["#endif"]
  DCppDirective _ t -> ["#" <> t]
  DDeclarationsStart -> []
