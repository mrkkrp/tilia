{-# LANGUAGE LambdaCase #-}

-- | Write the table of an archive's entries that hackage-security keeps
-- beside Hackage's index: @runghc IndexTable.hs ARCHIVE TABLE@.
import Codec.Archive.Tar.Index qualified as Index
import Data.ByteString qualified as BS
import System.Environment (getArgs)
import System.IO (Handle, IOMode (ReadMode), withBinaryFile)

main :: IO ()
main = do
  [archive, table] <- getArgs
  entries <- withBinaryFile archive ReadMode (tabulated Index.empty 0)
  BS.writeFile table (Index.serialise entries)

-- | The table of the entries from an offset on.
tabulated ::
  -- | The table so far.
  Index.IndexBuilder ->
  -- | Where the next entry starts.
  Index.TarEntryOffset ->
  -- | The archive.
  Handle ->
  IO Index.TarIndex
tabulated builder offset h =
  Index.hReadEntryHeaderOrEof h offset >>= \case
    Nothing -> pure (Index.finalise builder)
    Just (entry, next) ->
      let added = Index.addNextEntry entry builder
       in added `seq` tabulated added next h
