-- | Recursive file source for the fuzzy finder.
module Ned.Picker.File
  ( fileSource
  , skippedDirs
  ) where

import Control.Exception (IOException, try)
import Control.Monad (void)
import Data.Char (toLower)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as U
import Ned.Picker.Source
import System.Directory (doesDirectoryExist, pathIsSymbolicLink)
import System.Directory.Recursive (getDirFiltered)
import System.FilePath (takeFileName)

fileSource :: Source
fileSource =
  Source
    { srcTitle = "Find File"
    , srcPrompt = "Find a file\x2026"
    , srcGather = \root _query sink -> walkFiles root sink
    , srcLive = False
    }

scanLimit, scanBatch :: Int
scanLimit = 200000
scanBatch = 1024

-- | VCS and build directories excluded from file finding and live grep.
skippedDirs :: [FilePath]
skippedDirs =
  [ ".git"
  , ".hg"
  , ".svn"
  , ".stack-work"
  , ".direnv"
  , ".cache"
  , ".mypy_cache"
  , ".pytest_cache"
  , ".ruff_cache"
  , ".venv"
  , ".gradle"
  , "dist-newstyle"
  , "node_modules"
  , "__pycache__"
  , "target"
  ]

skippedSet :: Set.Set FilePath
skippedSet = Set.fromList skippedDirs

skipDir :: FilePath -> Bool
skipDir name = map toLower name `Set.member` skippedSet

walkFiles :: FilePath -> Sink -> IO ()
walkFiles root feed =
  try @IOException (getDirFiltered wanted root >>= go 0 0 []) >>= \case
    Right () -> pure ()
    Left _ -> pure ()
  where
    wanted path = do
      isDir <- doesDirectoryExist path
      if isDir
        then do
          link <- pathIsSymbolicLink path
          pure (not link && not (skipDir (takeFileName path)))
        else pure True

    go _found _blen batch [] = void (feed (reverse batch))
    go !found !blen batch (path : rest) = do
      isDir <- doesDirectoryExist path
      if isDir
        then go found blen batch rest
        else
          let found' = found + 1
              blen' = blen + 1
              batch' = item path : batch
           in if blen' >= scanBatch
                then do
                  ok <- feed (reverse batch')
                  if ok && found' < scanLimit
                    then go found' 0 [] rest
                    else pure ()
                else go found' blen' batch' rest

    item path = Item {itemText = relative root path, itemPath = path, itemLine = Nothing, itemMarks = U.empty, itemRanges = []}
