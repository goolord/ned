-- | Picker item and source interface shared by file and grep sources.
module Ned.Picker.Source
  ( Item (..)
  , Sink
  , Source (..)
  , GatherFailed (..)
  , relative
  ) where

import Control.Exception (Exception (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector.Unboxed as U
import System.FilePath (makeRelative)

data Item = Item
  { itemText :: !Text
  , itemPath :: !FilePath
  , itemLine :: !(Maybe Int)        -- ^ Zero-based line number for grep hits.
  , itemMarks :: !(U.Vector Int)    -- ^ Matched character indices in 'itemText' (live sources).
  , itemRanges :: ![(Int, Int)]     -- ^ Matched @[start, end)@ character ranges on the source line.
  }

-- | Delivers a batch of items; returns 'False' when the picker has moved on or closed.
-- An empty batch polls cancellation without adding items.
type Sink = [Item] -> IO Bool

data Source = Source
  { srcTitle :: !Text
  , srcPrompt :: !Text
  , srcGather :: !(FilePath -> Text -> Sink -> IO ())
  , srcLive :: !Bool -- ^ If 'True', re-runs 'srcGather' on query changes instead of filtering locally.
  }

-- | User-facing error raised by a gatherer (e.g. missing @rg@ or bad regex).
newtype GatherFailed = GatherFailed Text
  deriving (Show)

instance Exception GatherFailed where
  displayException (GatherFailed msg) = T.unpack msg

relative :: FilePath -> FilePath -> Text
relative root path = T.replace "\\" "/" (T.pack (makeRelative root path))
