-- | UTF-8 file loading and saving preserving EOL style and BOM.
module Ned.File
  ( Eol (..)
  , FileFormat (..)
  , Loaded (..)
  , loadFile
  , saveFile
  ) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM_, when)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.NanoRope.Measured as Rope
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import System.IO (IOMode (WriteMode), withBinaryFile)

data Eol = LF | CRLF
  deriving (Eq, Show)

data FileFormat = FileFormat
  { formatEol :: !Eol
  , formatBom :: !Bool
  }
  deriving (Eq, Show)

data Loaded = Loaded
  { loadedBuffer :: !Buffer
  , loadedFormat :: !FileFormat
  , loadedLossy :: !Bool -- ^ True if invalid UTF-8 bytes were replaced with U+FFFD.
  }

loadFile :: FilePath -> IO (Either Text Loaded)
loadFile path =
  try @SomeException (BS.readFile path) >>= \case
    Left e -> pure (Left (T.pack (show e)))
    Right raw ->
      let (bom, bytes) = maybe (False, raw) (True,) (BS.stripPrefix utf8Bom raw)
          (lossy, text) = case TE.decodeUtf8' bytes of
            Right t -> (False, t)
            Left _ -> (True, TE.decodeUtf8Lenient bytes)
          eol = if "\r\n" `T.isInfixOf` T.take 65536 text then CRLF else LF
          unix = if eol == CRLF then T.replace "\r\n" "\n" text else text
       in pure (Right (Loaded (B.fromText unix) (FileFormat eol bom) lossy))

utf8Bom :: BS.ByteString
utf8Bom = "\xEF\xBB\xBF"

saveFile :: FilePath -> FileFormat -> Buffer -> IO (Either Text ())
saveFile path format buf =
  either (Left . T.pack . show) Right <$> try @SomeException write
  where
    write = do
      -- Force the rope before opening/truncating the destination file.
      rope <- evaluate (B.bufRope buf)
      withBinaryFile path WriteMode $ \h -> do
        when (formatBom format) (BS.hPut h utf8Bom)
        case formatEol format of
          LF -> Rope.hPutUtf8 h rope
          CRLF -> forM_ (Rope.toChunks rope) (BS.hPut h . TE.encodeUtf8 . T.replace "\n" "\r\n")
