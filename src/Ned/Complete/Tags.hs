-- | Ctags @tags@ file parsing, binary-search completion source, and polling watcher.
module Ned.Complete.Tags
  ( Tags
  , noTags
  , tagCount
  , parseTags
  , tagSource
  , findTagsFile
  , watchTags
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, evaluate, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isUpper)
import Data.Function (on)
import Data.List (sortOn)
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Ned.Complete (Candidate (..), Source, answers)
import System.Directory (doesFileExist, getModificationTime)
import System.FilePath (takeDirectory, takeFileName, (</>))

data Tag = Tag !Text !Text !Text -- ^ Original name, lowercased name, basename of defining file.

newtype Tags = Tags (V.Vector Tag)

noTags :: Tags
noTags = Tags V.empty

tagCount :: Tags -> Int
tagCount (Tags v) = V.length v

-- | Parse ctags output into a deduplicated, case-folded sorted index.
parseTags :: BS.ByteString -> Tags
parseTags bytes =
  Tags . V.fromList . map NE.head . NE.groupBy ((==) `on` tagName) $
    sortOn (\(Tag name folded _) -> (folded, name)) tags
  where
    tagName (Tag name _ _) = name
    tags = [tag | l <- BC.lines bytes, not ("!_" `BS.isPrefixOf` l), Just tag <- [parseLine l]]
    parseLine l = case BS.split 9 l of
      raw : file : _ | not (BS.null raw) ->
        let name = TE.decodeUtf8Lenient raw
         in Just (Tag name (if T.any isUpper name then T.toLower name else name) (T.pack (takeFileName (BC.unpack file))))
      _ -> Nothing

tagSource :: Tags -> Source
tagSource (Tags v) typed
  | T.null typed = []
  | otherwise =
      [ Candidate name file
      | Tag name _ file <- takeWhile (\(Tag _ f _) -> folded `T.isPrefixOf` f) (V.toList (V.drop (lowerBound 0 (V.length v)) v))
      , answers typed name
      ]
  where
    folded = T.toLower typed
    lowerBound lo hi
      | lo >= hi = lo
      | otherwise =
          let mid = (lo + hi) `div` 2
              Tag _ f _ = v V.! mid
           in if f < folded then lowerBound (mid + 1) hi else lowerBound lo mid

-- | Search @dir@ and its ancestors for a @tags@ file.
findTagsFile :: FilePath -> IO (Maybe FilePath)
findTagsFile dir = do
  let here = dir </> "tags"
      up = takeDirectory dir
  found <- doesFileExist here
  if found
    then pure (Just here)
    else if up == dir then pure Nothing else findTagsFile up

-- | Poll every 2 seconds for changes to the nearest @tags@ file above @root@.
watchTags :: FilePath -> ((Tags -> Tags) -> IO ()) -> IO ()
watchTags root update = go Nothing
  where
    go seen = do
      now <- stamp
      case now of
        _ | now == seen -> pure ()
        Nothing -> update (const noTags)
        Just (path, _) ->
          try @IOException (BS.readFile path) >>= \case
            Left _ -> update (const noTags)
            Right bytes -> do
              -- Force the parsed vector on the background thread rather than on a UI frame.
              let Tags v = parseTags bytes
              _ <- evaluate (V.foldl' (\n (Tag _ _ _) -> n + 1) (0 :: Int) v)
              update (const (Tags v))
      threadDelay 2000000
      go now
    stamp =
      findTagsFile root >>= \case
        Nothing -> pure Nothing
        Just path -> either (const Nothing) (Just . (path,)) <$> try @IOException (getModificationTime path)
