{-# LANGUAGE OverloadedStrings #-}

-- | Turning a parsed module into a document.
module Tilia.Render
  ( RenderConfig (..),
    defaultRenderConfig,
    renderModule,
    renderConfiguration,
  )
where

import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Hs (HsModule (..))

import Tilia.Comments
  ( Comment (..),
    asOrdinary,
    carriedOnFrom,
    widenTrigger,
  )
import Tilia.Comments.Attach (attachComments)
import Tilia.Doc.Combinators
import Tilia.Fixity.Scope (capturedUses)
import Tilia.Parser (ParsedModule (..))
import Tilia.Parser.AstNodes (AstNodes)
import Tilia.Render.Context
import Tilia.Render.Declaration (decls)
import Tilia.Render.Expression (hsExpr, untypedSplice)
import Tilia.Render.Haddock (haddockSpans)
import Tilia.Render.Header
  ( HeaderPragma (..),
    carryingOnSorted,
    heldOffModuleDoc,
    hsModule,
    moduleCtx,
    takeHeaderPragmas,
    takeStackHeader,
  )
import Tilia.Render.Signature (sigDecl)
import Tilia.Source (Source (..))
import Tilia.Source.Lines (Lines, lineTexts)
import Tilia.Span
import Tilia.Span.Ghc (spanOf)

-- | Render a parsed module, comments and all.
renderModule ::
  -- | How to render it.
  RenderConfig ->
  -- | The module, parsed.
  ParsedModule ->
  Doc
renderModule render parsed = attachComments loose doc
  where
    (doc, loose) = renderConfiguration render parsed

-- | Render one configuration of a module, and return the comments the
-- syntax tree does not carry rather than attach them.
renderConfiguration ::
  -- | How to render it.
  RenderConfig ->
  -- | The configuration, parsed.
  ParsedModule ->
  (Doc, [Comment])
renderConfiguration render parsed =
  ( prologue prologueLines
      <> stackHeader
      <> hsModule ctx mctx pragmas hsMod,
    loose
  )
  where
    hsMod = pmModule parsed
    (haddocks, loose') =
      splitHaddocks
        (sourceLines (pmSource parsed))
        (pmAstNodes parsed)
        (sourceComments (pmSource parsed))
    prologueLines = prologueOf (lineTexts (sourceLines (pmSource parsed)))
    (stackHeader, rest) = takeStackHeader prologueLines loose'
    (pragmas, uncovered) =
      takeHeaderPragmas (pmSource parsed) (pmHeaderEnd parsed) rest
    held = heldOffModuleDoc hsMod haddocks pragmas uncovered
    (mctx, kept) = moduleCtx render parsed held
    loose = fmap (carryingOnSorted sorted carryingOn) kept
    carryingOn = carriedOnFrom kept
    sorted =
      IntSet.fromList . fmap spanEndLine $
        fmap hpSpan pragmas <> mapMaybe spanOf (hsmodImports hsMod)
    ctx =
      Ctx
        { ctxRenderConfig = render,
          ctxSourceType = pmSourceType parsed,
          ctxExtensions = pmExtensions parsed,
          ctxSource = pmSource parsed,
          ctxCaptured = capturedUses (pmAstNodes parsed),
          ctxHaddocks =
            Map.fromList [(startPoint (commentSpan c), c) | c <- haddocks],
          ctxKnot = knot
        }

-- | The lines above the module, put back exactly as they were written.
prologue :: [Text] -> Doc
prologue = foldMap (\l -> txt l <> newline)

-- | The @#!@ lines a file begins with, and the empty line after them.
prologueOf :: [Text] -> [Text]
prologueOf ls = case span isShebang ls of
  ([], _) -> []
  (shebangs, rest) -> shebangs <> filter T.null (take 1 rest)
  where
    isShebang = T.isPrefixOf "#!"

-- | The knot: the printers that a module below their definition needs.
knot :: Knot
knot =
  Knot
    { knotExpr = hsExpr,
      knotSplice = untypedSplice,
      knotSig = sigDecl,
      knotDecls = decls
    }

-- | Separate the comments the syntax tree also knows about from the rest.
splitHaddocks ::
  -- | The module's lines.
  Lines ->
  -- | What the tree holds.
  AstNodes ->
  -- | Every comment in the module.
  [Comment] ->
  -- | The ones the tree carries, and the ones it does not.
  ([Comment], [Comment])
splitHaddocks ls found = foldr assign ([], [])
  where
    inTree = Set.fromList (fmap startPoint (haddockSpans found))
    assign c (docs, rest)
      | startPoint (commentSpan c) `Set.member` inTree =
          (widenTrigger c : docs, rest)
      | otherwise = (docs, asOrdinary ls c <> rest)
