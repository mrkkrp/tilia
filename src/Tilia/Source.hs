{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}

-- | The module as its author wrote it.
module Tilia.Source
  ( -- * The source
    Source (..),
    sourceOf,
    quoteEndingFrom,

    -- * Tokens
    tokensOf,
    isComment,
    isQuasiQuote,
  )
where

import Data.Choice (Choice)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import GHC.Parser.Lexer qualified as GHC
import GHC.Types.SrcLoc qualified as GHC

import Tilia.Comments (Comment, commentsOf)
import Tilia.Source.Lines (Lines)

----------------------------------------------------------------------------
-- The source

-- | What one configuration of a module says, read without its syntax tree:
-- its lines, its comments, and where its quasi-quotations end.
data Source = Source
  { -- | The lines, numbered from one as the compiler numbers them.
    sourceLines :: !Lines,
    -- | Every comment in the module, in source order.
    sourceComments :: [Comment],
    -- | The line each quasi-quotation written over several lines ends on,
    -- by the line it begins on.
    sourceQuotes :: IntMap Int
  }

-- | Read a module's source.
sourceOf ::
  -- | Does cpp read the module?
  Choice "readByCpp" ->
  -- | The lines of the module, as this configuration has them.
  Lines ->
  -- | The lines a Haddock's text is read from.
  Lines ->
  -- | The state a parse of it starts in.
  GHC.PState ->
  Source
sourceOf cpp ls haddocks start =
  Source
    { sourceLines = ls,
      sourceComments = commentsOf cpp ls haddocks comments,
      sourceQuotes = quotes
    }
  where
    (comments, quotes) = lexed start

-- | Lex every comment, in source order, and the line each quasi-quotation
-- written over several lines ends on, by the line it begins on, from the
-- state a parse starts in.
lexed :: GHC.PState -> ([(GHC.RealSrcSpan, GHC.Token)], IntMap Int)
lexed s =
  case tokensOf s of
    GHC.PFailed _ -> error "Tilia: a module that parses cannot fail to lex"
    GHC.POk _ tokens ->
      ( [ (l, t)
        | GHC.L (GHC.RealSrcSpan l _) t <- tokens,
          isComment t
        ],
        IntMap.fromList
          [ (GHC.srcSpanStartLine l, GHC.srcSpanEndLine l)
          | GHC.xtest GHC.QqBit (GHC.pExtsBitmap (GHC.options s)),
            GHC.L (GHC.RealSrcSpan l _) t <- tokens,
            isQuasiQuote t,
            GHC.srcSpanStartLine l < GHC.srcSpanEndLine l
          ]
      )

-- | The line a quasi-quotation that begins on this line ends on, if it ends
-- on another.
quoteEndingFrom :: Int -> Source -> Maybe Int
quoteEndingFrom n = IntMap.lookup n . sourceQuotes

----------------------------------------------------------------------------
-- Tokens

-- | Lex a module from the state a parse starts in, with relaxed layout:
-- with no parser to close a layout block at a token that cannot continue
-- it, a brace that opens a block left of a block left open would not lex.
tokensOf :: GHC.PState -> GHC.ParseResult [GHC.Located GHC.Token]
tokensOf s =
  GHC.lexTokenStream
    options
      { GHC.pExtsBitmap =
          GHC.xset GHC.RelaxedLayoutBit (GHC.pExtsBitmap options)
      }
    (GHC.buffer s)
    (GHC.psRealLoc (GHC.loc s))
  where
    options = GHC.options s

-- | Is this token a comment?
isComment :: GHC.Token -> Bool
isComment = \case
  GHC.ITlineComment _ _ -> True
  GHC.ITblockComment _ _ -> True
  GHC.ITdocComment _ _ -> True
  _ -> False

-- | Is this token a quasi-quotation?
isQuasiQuote :: GHC.Token -> Bool
isQuasiQuote = \case
  GHC.ITquasiQuote _ -> True
  GHC.ITqQuasiQuote _ -> True
  _ -> False
