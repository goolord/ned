-- | Lazy file tree state, directory loading, and flattened row list.
module Ned.FileTree.Model
  ( FileTree (..)
  , Row (..)
  , Drag (..)
  , newFileTree
  , pathKey
  , rootName
  , loadPending
  , setRoot
  , parentRoot
  , hasParentRoot
  , reveal
  , refresh
  , collapseAll
  , toggle
  , rowAt
  , selectedRow
  , selectRow
  , defaultTreeWidth
  , minTreeWidth
  ) where

import Control.Exception (SomeException, try)
import Data.Char (toLower)
import Data.Foldable (toList)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Primitive.PrimArray (PrimArray, emptyPrimArray)
import Data.Primitive.SmallArray (SmallArray, emptySmallArray, indexSmallArray, sizeofSmallArray, smallArrayFromList)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Ned.Theme (LangTint (..), langTintFor)
import Ned.Widget (SmoothAxis, stillAxis)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (dropTrailingPathSeparator, equalFilePath, normalise, takeDirectory, takeFileName, (</>))

data Row = Row
  { rowPath :: !FilePath
  , rowKey :: !FilePath
  , rowName :: !Text
  , rowDepth :: !Int
  , rowDir :: !Bool
  , rowOpen :: !Bool
  , rowTint :: !LangTint
  }
  deriving (Eq)

data Drag
  = DragNone
  | DragThumb !Float
  deriving (Eq)

data FileTree = FileTree
  { ftRoot :: !FilePath
  , ftOpen :: !(S.Set FilePath)
  , ftRead :: !(M.Map FilePath [(Text, Bool)]) -- ^ Cached directory listings: (name, isDir).
  , ftPending :: ![FilePath]                   -- ^ Open directories awaiting disk read.
  , ftRows :: !(SmallArray Row)
  , ftRowMetrics :: !(Int, Float, Float, PrimArray Float, PrimArray Float)
    -- ^ Cached @(ftVersion, lineH, ellipsisW, asciiAdvances, nameWidths)@ for zero-alloc elision.
  , ftVersion :: !Int
  , ftScroll :: !Double
  , ftSmooth :: !SmoothAxis
  , ftSelected :: !(Maybe FilePath)
  , ftReveal :: !Bool
  , ftDrag :: !Drag
  , ftPressed :: !Bool
  , ftVimPending :: !String
  , ftAppKeys :: !(Maybe String)
  }

defaultTreeWidth, minTreeWidth :: Float
defaultTreeWidth = 240
minTreeWidth = 120

newFileTree :: FilePath -> FileTree
newFileTree root =
  FileTree
    { ftRoot = root
    , ftOpen = S.empty
    , ftRead = M.empty
    , ftPending = [root]
    , ftRows = emptySmallArray
    , ftRowMetrics = (-1, 0, 0, emptyPrimArray, emptyPrimArray)
    , ftVersion = 0
    , ftScroll = 0
    , ftSmooth = stillAxis 0
    , ftSelected = Nothing
    , ftReveal = False
    , ftDrag = DragNone
    , ftPressed = False
    , ftVimPending = ""
    , ftAppKeys = Nothing
    }

rootName :: FileTree -> Text
rootName ft = if null name then T.pack (ftRoot ft) else T.pack name
  where
    name = takeFileName (ftRoot ft)

caseless :: Bool
caseless = equalFilePath "a" "A"

pathKey :: FilePath -> FilePath
pathKey p =
  let norm = dropTrailingPathSeparator (normalise p)
   in if caseless then map toLower norm else norm

rebuild :: FileTree -> FileTree
rebuild ft = ft {ftRows = smallArrayFromList (children 0 (ftRoot ft)), ftVersion = ftVersion ft + 1}
  where
    children depth dir =
      concat
        [ Row path key name depth isDir open tint : if open then children (depth + 1) path else []
        | (name, isDir) <- M.findWithDefault [] (pathKey dir) (ftRead ft)
        , let path = dir </> T.unpack name
              key = pathKey path
              open = isDir && S.member key (ftOpen ft)
              tint = if isDir then TintMuted else langTintFor path
        ]

readDir :: FilePath -> IO [(Text, Bool)]
readDir dir =
  try @SomeException (listDirectory dir) >>= \case
    Left _ -> pure []
    Right names -> do
      entries <- traverse (\n -> (T.pack n,) <$> isDir (dir </> n)) names
      pure (sortOn (\(n, d) -> (not d, T.toLower n, n)) entries)
  where
    isDir p = either (const False) id <$> try @SomeException (doesDirectoryExist p)

-- | Read all queued open directories (recursing if opened subtrees reveal more).
loadPending :: FileTree -> IO FileTree
loadPending ft
  | null (ftPending ft) = pure ft
  | otherwise = do
      let todo = [d | d <- dedup (ftPending ft), not (M.member (pathKey d) (ftRead ft))]
      entries <- traverse (\d -> (pathKey d,) <$> readDir d) todo
      let ft' = rebuild ft {ftRead = M.fromList entries <> ftRead ft, ftPending = []}
      loadPending ft' {ftPending = unread ft'}
  where
    dedup = M.elems . M.fromList . map (\d -> (pathKey d, d))
    unread f = [rowPath r | r <- toList (ftRows f), rowOpen r, not (M.member (pathKey (rowPath r)) (ftRead f))]

setRoot :: FilePath -> FileTree -> FileTree
setRoot dir = rebuild . rootedAt dir

rootedAt :: FilePath -> FileTree -> FileTree
rootedAt dir ft = ft {ftRoot = dir, ftPending = dir : ftPending ft, ftScroll = 0, ftSmooth = stillAxis 0}

hasParentRoot :: FileTree -> Bool
hasParentRoot ft = not (equalFilePath (takeDirectory (ftRoot ft)) (ftRoot ft))

parentRoot :: FileTree -> FileTree
parentRoot ft
  | not (hasParentRoot ft) = ft
  | otherwise = setRoot (takeDirectory (ftRoot ft)) ft {ftOpen = S.insert (pathKey (ftRoot ft)) (ftOpen ft)}

-- | Expand ancestors of @path@, select it, and scroll it into view (re-rooting if outside root).
reveal :: FilePath -> FileTree -> FileTree
reveal path ft0 =
  rebuild
    ft
      { ftOpen = foldr (S.insert . pathKey) (ftOpen ft) dirs
      , ftPending = [d | d <- dirs, not (M.member (pathKey d) (ftRead ft))] ++ ftPending ft
      , ftSelected = Just path
      , ftReveal = True
      }
  where
    above = ancestors path
    ft = if any (equalFilePath (ftRoot ft0)) above then ft0 else rootedAt (takeDirectory path) ft0
    dirs = takeWhile (not . equalFilePath (ftRoot ft)) above

ancestors :: FilePath -> [FilePath]
ancestors = take 64 . go . takeDirectory
  where
    go dir = dir : if equalFilePath (takeDirectory dir) dir then [] else go (takeDirectory dir)

refresh :: FileTree -> FileTree
refresh ft = rebuild ft {ftRead = M.empty, ftPending = [ftRoot ft]}

collapseAll :: FileTree -> FileTree
collapseAll ft = rebuild ft {ftOpen = S.empty}

toggle :: FilePath -> FileTree -> FileTree
toggle path ft
  | S.member k (ftOpen ft) = rebuild ft {ftOpen = S.delete k (ftOpen ft)}
  | otherwise =
      rebuild
        ft
          { ftOpen = S.insert k (ftOpen ft)
          , ftPending = if M.member k (ftRead ft) then ftPending ft else path : ftPending ft
          }
  where
    k = pathKey path

selectedRow :: FileTree -> Int
selectedRow ft = maybe (-1) (\p -> go (pathKey p) 0) (ftSelected ft)
  where
    rows = ftRows ft
    n = sizeofSmallArray rows
    go !k !i
      | i >= n = -1
      | rowKey (indexSmallArray rows i) == k = i
      | otherwise = go k (i + 1)

selectRow :: Int -> FileTree -> FileTree
selectRow i ft = maybe ft (\r -> ft {ftSelected = Just (rowPath r), ftReveal = True}) (rowAt (ftRows ft) i)

rowAt :: SmallArray Row -> Int -> Maybe Row
rowAt rows i
  | i < 0 || i >= sizeofSmallArray rows = Nothing
  | otherwise = Just (indexSmallArray rows i)
