{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}

-- | Definitions to support editor integrations.
module Tilia.Editor
  ( editorSession,
    Compiled (..),
    compiledSession,
    formatBuffer,
  )
where

import Data.Choice (Choice)
import Data.Text (Text)

import Tilia.Cabal.Project (ProjectRoot (..), findProjectRoot)
import Tilia.Format
  ( Compiled (..),
    FormatError (NoProject),
    Session,
    compiledSession,
    newSession,
    sessionRoot,
  )
import Tilia.Ignore (isIgnoredInProject)
import Tilia.Run (Outcome (Unchanged), outcomeOf)
import Tilia.Terminal.Progress (noProgressReporting)

-- | Create a 'Session' for the project a file belongs to.
editorSession ::
  -- | The file.
  FilePath ->
  -- | Whether to read from and write to the cache.
  Choice "useCache" ->
  -- | Whether to download sources that are missing.
  Choice "download" ->
  -- | Check AST equivalence.
  Choice "checkAst" ->
  -- | Check idempotence.
  Choice "checkIdempotence" ->
  -- | Record how fixities were settled, to be read with
  -- 'Tilia.Format.fixityNotesOf'.
  Choice "debugFixity" ->
  IO (Either FormatError Session)
editorSession
  file
  caching
  downloading
  checkAst
  checkIdempotence
  debugFixity =
    findProjectRoot file >>= \case
      Nothing -> pure (Left (NoProject file))
      Just root ->
        newSession
          root
          caching
          downloading
          checkAst
          checkIdempotence
          debugFixity
          noProgressReporting

-- | Format given text on the assumption it comes from the specified
-- 'FilePath', or leave it 'Unchanged' where the project's @.tiliaignore@
-- files exclude that file.
formatBuffer ::
  -- | The session.
  Session ->
  -- | The file.
  FilePath ->
  -- | The text to format.
  Text ->
  IO Outcome
formatBuffer session file before =
  isIgnoredInProject (prPath (sessionRoot session)) file >>= \case
    True -> pure Unchanged
    False -> outcomeOf session file before
