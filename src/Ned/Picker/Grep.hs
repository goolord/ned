-- | Live grep picker source backed by @rg --json@.
module Ned.Picker.Grep
  ( grepSource
  , grepHit
  ) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (SomeException, bracket, throwIO, try)
import Control.Monad (void, when)
import Data.Aeson.Micro (FromJSON (..), Object, Parser, decodeStrict, withObject, (.:), (.:?))
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isSpace)
import Data.List (mapAccumL)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector.Unboxed as U
import Ned.Picker.File (skippedDirs)
import Ned.Picker.Source
import System.Exit (ExitCode (..))
import System.IO (hIsEOF, hSetBinaryMode)
import System.IO.Error (isDoesNotExistError)
import System.Process (terminateProcess)
import System.Process.Typed
  ( createPipe
  , getStderr
  , getStdout
  , nullStream
  , proc
  , setStderr
  , setStdin
  , setStdout
  , unsafeProcessHandle
  , waitExitCode
  , withProcessTerm
  )

grepSource :: Source
grepSource =
  Source
    { srcTitle = "Search Files"
    , srcPrompt = "Search the files\x2026"
    , srcGather = grep
    , srcLive = True
    }

grepLimit, grepCells :: Int
grepLimit = 10000
grepCells = 400

grepArgs :: FilePath -> Text -> [String]
grepArgs root query =
  ["--json", "--no-config", "--ignore-case", "--hidden", "--no-messages", "--glob-case-insensitive"]
    <> concat [["--glob", '!' : d <> "/"] | d <- skippedDirs]
    <> ["--", T.unpack query, root]

grep :: FilePath -> Text -> Sink -> IO ()
grep root query sink
  | T.all isSpace query = pure ()
  | otherwise = do
      -- Redirect all standard handles so Windows does not spawn a console window for rg.
      let config =
            setStdin nullStream
              . setStdout createPipe
              . setStderr createPipe
              $ proc "rg" (grepArgs root query)
      started <- try $ withProcessTerm config $ \p -> do
        let out = getStdout p
        hSetBinaryMode out True
        -- Poll sink cancellation every 100ms so searches with zero hits terminate promptly.
        let watch = do
              threadDelay 100000
              wanted <- sink []
              if wanted then watch else void (try @SomeException (terminateProcess (unsafeProcessHandle p)))
            go !found batch
              | found >= grepLimit = False <$ flush batch
              | otherwise =
                  hIsEOF out >>= \case
                    True -> flush batch
                    False ->
                      decodeStrict <$> BC.hGetLine out >>= \case
                        Just (Hit item) -> go (found + 1) (item : batch)
                        Just FileEnd -> flush batch >>= \ok -> if ok then go found [] else pure False
                        _ -> go found batch
        finished <- bracket (forkIO watch) killThread (\_ -> go 0 [])
        when finished $ do
          complaint <- BS.hGetContents (getStderr p)
          code <- waitExitCode p
          when (code == ExitFailure 2 && not (BS.null complaint)) $
            throwIO (GatherFailed (complaintOf complaint))
      case started of
        Right () -> pure ()
        Left e
          | isDoesNotExistError e -> throwIO (GatherFailed "Searching needs ripgrep (rg) on the PATH.")
          | otherwise -> throwIO e
  where
    flush = sink . reverse

complaintOf :: BS.ByteString -> Text
complaintOf bytes = "ripgrep cannot search for this: " <> T.strip (fromMaybe final (T.stripPrefix "error:" final))
  where
    said = filter (not . T.null) (map T.strip (T.lines (TE.decodeUtf8Lenient bytes)))
    final = foldl' (const id) "" said

data Message = Hit !Item | FileEnd | Other

instance FromJSON Message where
  parseJSON = withObject "message" $ \o ->
    o .: "type" >>= \case
      ("match" :: Text) -> maybe Other Hit <$> (o .: "data" >>= parseHit)
      "end" -> pure FileEnd
      _ -> pure Other

grepHit :: BS.ByteString -> Maybe Item
grepHit bytes = case decodeStrict bytes of
  Just (Hit item) -> Just item
  _ -> Nothing

parseHit :: Object -> Parser (Maybe Item)
parseHit d = do
  path <- d .: "path" >>= (.:? "text")
  line <- d .: "lines" >>= (.:? "text")
  number <- d .: "line_number"
  subs <- d .: "submatches" >>= traverse (\s -> (,) <$> s .: "start" <*> s .: "end")
  pure (hitItem <$> path <*> line <*> number <*> pure subs)

-- | Convert ripgrep byte-offset submatches into character offsets for row and preview highlighting.
hitItem :: Text -> Text -> Int -> [(Int, Int)] -> Item
hitItem path raw number subs =
  Item
    { itemText = shown
    , itemPath = T.unpack path
    , itemLine = Just (number - 1)
    , itemMarks = U.fromList [k - indent | (a, b) <- takeWhile ((< end) . fst) ranges, k <- [max a indent .. min b end - 1]]
    , itemRanges = ranges
    }
  where
    line = T.dropWhileEnd (\c -> c == '\n' || c == '\r') raw
    utf8 = TE.encodeUtf8 line
    ranges = snd (mapAccumL range (0, 0) subs)
    range at (s, e) =
      let (at', a) = seek at s
          (at'', b) = seek at' e
       in (at'', (a, b))
    seek at@(!byte, !char) o
      | o <= 0 = (at, 0)
      | o < byte = seek (0, 0) o
      | otherwise =
          let char' = char + chars (BS.take (o - byte) (BS.drop byte utf8))
           in ((o, char'), char')
    chars = BS.foldl' (\n w -> if w .&. 0xC0 /= 0x80 then n + 1 else n) (0 :: Int)
    indent = T.length (T.takeWhile isSpace line)
    shown = T.map (\c -> if c < ' ' then ' ' else c) (T.take grepCells (T.drop indent line))
    end = indent + T.length shown
