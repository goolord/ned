-- | Fuzzy picker state, background candidate gathering, fzf scoring, and preview loading.
module Ned.Picker
  ( Picker (..)
  , openPicker
  , closePicker
  , restock
  , untilSettled
  , pickerSig
  , hitCount
  , hitItem
  , currentItem
  , matchedChars
  , Preview (..)
  , PreviewLine (..)
  , ensurePreview
  , Item (..)
  , Sink
  , Source (..)
  , GatherFailed (..)
  , fileSource
  , grepSource
  , relative
  ) where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, displayException, fromException, try)
import Control.Monad (void)
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (mapAccumL)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Primitive.SmallArray (SmallArray, emptySmallArray, smallArrayFromList)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import GHC.Clock (getMonotonicTime)
import NanoUI (contentKeyOf, keyPart)
import qualified Ned.Fuzzy as Fuzzy
import Ned.Highlight
import Ned.Picker.File (fileSource)
import Ned.Picker.Grep (grepSource)
import Ned.Picker.Source
import Ned.Text (cellOfCol)
import System.IO (IOMode (ReadMode), withBinaryFile)

--------------------------------------------------------------------------------
-- Picker state
--------------------------------------------------------------------------------

data Picker = Picker
  { pkSource :: !Source
  , pkRoot :: !FilePath
  , pkTyped :: !Text         -- ^ Current prompt input (may lead 'pkQuery' for live sources).
  , pkQuery :: !Text         -- ^ Query reflected by current results.
  , pkEditedAt :: !Double    -- ^ Monotonic time of last prompt edit (for live-source debounce).
  , pkSlab :: !Fuzzy.Slab
  , pkPattern :: !Fuzzy.Pattern
  , pkCell :: !(IORef Gathered)
  , pkGen :: !Int
  , pkTaken :: !Int
  , pkDone :: !Bool
  , pkFailed :: !(Maybe Text)
  , pkStale :: !(Maybe Double) -- ^ Deadline to retain previous results while a live query runs.
  , pkItems :: !(V.Vector Item)
  , pkCands :: !Fuzzy.Candidates
  , pkHits :: !Fuzzy.Matches
  , pkCursor :: !Int
  , pkScroll :: !Double
  , pkHovered :: !Int
  , pkToTop :: !Bool
  , pkNameCells :: !Int      -- ^ High-water mark for filename column width.
  , pkPreview :: !Preview
  }

data Gathered = Gathered
  { gatGen :: !Int
  , gatBatches :: ![[Item]] -- ^ Newest batch first.
  , gatCount :: !Int
  , gatDone :: !Bool
  , gatFailed :: !(Maybe Text)
  }

openPicker :: Source -> FilePath -> IO Picker
openPicker source root = do
  slab <- Fuzzy.newSlab
  pattern_ <- Fuzzy.compile (Fuzzy.defaultQuery "")
  cell <- newIORef (Gathered 0 [] 0 False Nothing)
  gather Nothing $
    Picker
      { pkSource = source
      , pkRoot = root
      , pkTyped = ""
      , pkQuery = ""
      , pkEditedAt = 0
      , pkSlab = slab
      , pkPattern = pattern_
      , pkCell = cell
      , pkGen = 0
      , pkTaken = 0
      , pkDone = False
      , pkFailed = Nothing
      , pkStale = Nothing
      , pkItems = V.empty
      , pkCands = Fuzzy.candidates V.empty
      , pkHits = Fuzzy.noMatches
      , pkCursor = 0
      , pkScroll = 0
      , pkHovered = -1
      , pkToTop = True
      , pkNameCells = 0
      , pkPreview = emptyPreview
      }

closePicker :: Picker -> IO ()
closePicker pk = writeIORef (pkCell pk) (Gathered (pkGen pk + 1) [] 0 True Nothing)

pickerSig :: Maybe Picker -> Int
pickerSig Nothing = 0
pickerSig (Just pk) =
  contentKeyOf
    [ keyPart (pkQuery pk), keyPart (pkTyped pk == pkQuery pk), keyPart (pkTaken pk), keyPart (hitCount pk)
    , keyPart (pkCursor pk), keyPart (pkScroll pk), keyPart (pkHovered pk), keyPart (pkDone pk)
    , keyPart (isJust (pkStale pk)), keyPart (pvVersion (pkPreview pk)), keyPart (pvScroll (pkPreview pk))
    ]

--------------------------------------------------------------------------------
-- Gathering and matching
--------------------------------------------------------------------------------

gather :: Maybe Double -> Picker -> IO Picker
gather keepUntil pk = do
  let gen = pkGen pk + 1
  writeIORef (pkCell pk) (Gathered gen [] 0 False Nothing)
  void . forkIO $ do
    ran <- try (srcGather (pkSource pk) (pkRoot pk) (pkQuery pk) (batchSink (pkCell pk) gen))
    atomicModifyIORef' (pkCell pk) $ \g ->
      ( if gatGen g == gen
          then g {gatDone = True, gatFailed = either (Just . failure) (const Nothing) ran}
          else g
      , ()
      )
  pure pk {pkGen = gen, pkTaken = 0, pkDone = False, pkFailed = Nothing, pkStale = keepUntil}
  where
    failure e = maybe (T.pack (displayException e)) (\(GatherFailed msg) -> msg) (fromException e)

batchSink :: IORef Gathered -> Int -> Sink
batchSink cell gen batch = atomicModifyIORef' cell take'
  where
    take' g
      | gatGen g /= gen = (g, False)
      | null batch = (g, True)
      | otherwise = (g {gatBatches = batch : gatBatches g, gatCount = gatCount g + length batch}, True)

-- | Ingest newly gathered items and re-score; live sources debounce re-gathering by 'settleDelay'.
restock :: Picker -> Text -> Bool -> IO Picker
restock pk0 typed submitted
  | srcLive (pkSource pk0) = do
      now <- getMonotonicTime
      let editedAt = if typed /= pkTyped pk0 then now else pkEditedAt pk0
          settled = submitted || T.null typed || now - editedAt >= settleDelay
      pk1 <-
        if settled && typed /= pkQuery pk0
          then gather (Just (now + 1)) pk0 {pkTyped = typed, pkQuery = typed, pkEditedAt = editedAt}
          else pure pk0 {pkTyped = typed, pkEditedAt = editedAt}
      pk <- harvest now pk1
      let fresh = isJust (pkStale pk1) && isNothing (pkStale pk)
      if fresh || pkTaken pk /= pkTaken pk1 then rematch fresh pk else pure pk
  | otherwise = do
      let changed = typed /= pkQuery pk0
          pk1 = pk0 {pkTyped = typed, pkQuery = typed}
      pk <- harvest 0 pk1
      if changed || pkTaken pk /= pkTaken pk1 then rematch changed pk else pure pk

settleDelay :: Double
settleDelay = 0.2

untilSettled :: Picker -> IO (Maybe Double)
untilSettled pk
  | srcLive (pkSource pk) && pkTyped pk /= pkQuery pk = do
      now <- getMonotonicTime
      pure (Just (max 0 (pkEditedAt pk + settleDelay - now) + 0.001))
  | otherwise = pure Nothing

harvest :: Double -> Picker -> IO Picker
harvest now pk = taken <$> readIORef (pkCell pk)
  where
    taken g
      | gatGen g /= pkGen pk || keepStale = pk
      | gatCount g == pkTaken pk, isNothing (pkStale pk) = settled
      | otherwise =
          settled {pkItems = items, pkCands = Fuzzy.candidates (V.map itemText items), pkTaken = gatCount g}
      where
        keepStale = maybe False (\until_ -> gatCount g == 0 && not (gatDone g) && now < until_) (pkStale pk)
        settled = pk {pkDone = gatDone g, pkFailed = gatFailed g, pkStale = Nothing}
        items = V.fromList (concat (reverse (gatBatches g)))

rematch :: Bool -> Picker -> IO Picker
rematch fresh pk = do
  pattern_ <- Fuzzy.compile (Fuzzy.defaultQuery (matchQuery pk))
  hits <- Fuzzy.matchCandidates (pkSlab pk) pattern_ (pkCands pk) 20000
  pure
    pk
      { pkPattern = pattern_
      , pkHits = hits
      , pkCursor = if fresh then 0 else min (pkCursor pk) (max 0 (U.length (Fuzzy.matchedIndices hits) - 1))
      , pkScroll = if fresh then 0 else pkScroll pk
      , pkToTop = fresh || pkToTop pk
      , pkNameCells = if fresh then 0 else pkNameCells pk
      }

matchQuery :: Picker -> Text
matchQuery pk = if srcLive (pkSource pk) then "" else pkQuery pk

--------------------------------------------------------------------------------
-- Rows
--------------------------------------------------------------------------------

hitCount :: Picker -> Int
hitCount = U.length . Fuzzy.matchedIndices . pkHits

hitItem :: Picker -> Int -> Maybe Item
hitItem pk i
  | i < 0 || i >= hitCount pk = Nothing
  | otherwise = pkItems pk V.!? U.unsafeIndex (Fuzzy.matchedIndices (pkHits pk)) i

currentItem :: Picker -> Maybe Item
currentItem pk = hitItem pk (pkCursor pk)

matchedChars :: Picker -> Item -> IO (U.Vector Int)
matchedChars pk item
  | T.null (matchQuery pk) = pure (itemMarks item)
  | otherwise = Fuzzy.matchPositions (pkSlab pk) (pkPattern pk) (itemText item)

--------------------------------------------------------------------------------
-- Preview
--------------------------------------------------------------------------------

data Preview = Preview
  { pvOf :: !(Maybe FilePath)
  , pvLines :: !(SmallArray PreviewLine)
  , pvWidest :: !Int
  , pvNote :: !Text
  , pvHit :: !(Maybe Int)
  , pvFirst :: !Int
  , pvWhole :: !(V.Vector Text)
  , pvMore :: !Bool
  , pvScroll :: !Double -- ^ Negative until initial scroll position is applied.
  , pvVersion :: !Int
  }

data PreviewLine = PreviewLine !Text ![Span] ![(Int, Int)]

emptyPreview :: Preview
emptyPreview = Preview Nothing emptySmallArray 0 "" Nothing 0 V.empty False 0 0

previewBytes, hitBytes, previewLines :: Int
previewBytes = 128 * 1024
hitBytes = 4 * 1024 * 1024
previewLines = 600

ensurePreview :: Picker -> IO Picker
ensurePreview pk = case currentItem pk of
  Nothing -> pure (if isNothing (pvOf pv0) then pk else bump emptyPreview)
  Just item
    | pvOf pv0 == Just (itemPath item) && pvHit pv0 == itemLine item -> pure pk
    | pvOf pv0 == Just (itemPath item) && not (V.null (pvWhole pv0)) ->
        pure (bump (windowPreview item (fileRanges pk (itemPath item)) (pvMore pv0) (pvWhole pv0)))
    | otherwise -> bump <$> readPreview item (fileRanges pk (itemPath item))
  where
    pv0 = pkPreview pk
    bump pv = pk {pkPreview = pv {pvVersion = pvVersion pv0 + 1}}

fileRanges :: Picker -> FilePath -> IM.IntMap [(Int, Int)]
fileRanges pk path
  | not (srcLive (pkSource pk)) = IM.empty
  | otherwise =
      IM.fromListWith
        (<>)
        [ (ln, itemRanges it)
        | it <- V.toList (pkItems pk)
        , Just ln <- [itemLine it]
        , not (null (itemRanges it))
        , itemPath it == path
        ]

readPreview :: Item -> IM.IntMap [(Int, Int)] -> IO Preview
readPreview item found = do
  let limit = if isJust (itemLine item) then hitBytes else previewBytes
  raw <- try (withBinaryFile (itemPath item) ReadMode (\h -> BS.hGet h limit))
  pure $ case raw of
    Left (_ :: SomeException) -> note "This file cannot be read."
    Right got
      | BS.null bytes -> note "This file is empty."
      | BS.elem 0 bytes -> note "This is not a text file."
      | otherwise ->
          let whole = V.fromList (T.lines (TE.decodeUtf8Lenient bytes))
              ls = if cut && not (V.null whole) then V.init whole else whole
           in windowPreview item found cut ls
      where
        bytes = fromMaybe got (BS.stripPrefix "\xEF\xBB\xBF" got)
        cut = BS.length got >= limit
  where
    note msg = (previewOf item) {pvNote = msg}

previewOf :: Item -> Preview
previewOf item = emptyPreview {pvOf = Just (itemPath item), pvHit = itemLine item, pvScroll = -1}

windowPreview :: Item -> IM.IntMap [(Int, Int)] -> Bool -> V.Vector Text -> Preview
windowPreview item found cut whole
  | Just ln <- itemLine item
  , ln >= total =
      kept
        { pvNote =
            if cut
              then "This line is further into the file than the preview reads."
              else "This line is past the end of the file, which has changed since it was searched."
        }
  | otherwise =
      kept
        { pvLines = smallArrayFromList (snd (mapAccumL lexOne LexNormal (zip [from ..] (V.toList ls))))
        , pvWidest = V.foldl' (\w l -> max w (cellOfCol l (T.length l))) 0 ls
        , pvFirst = from
        }
  where
    kept = (previewOf item) {pvWhole = whole, pvMore = cut}
    total = V.length whole
    from = maybe 0 (\ln -> max 0 (min (total - previewLines) (ln - previewLines `div` 2))) (itemLine item)
    ls = V.slice from (min previewLines (total - from)) whole
    lexOne st (ln, l) =
      let (spans, st') = lexLine (languageFor (itemPath item)) st l
       in (st', PreviewLine l spans [(cellOfCol l a, cellOfCol l b) | (a, b) <- IM.findWithDefault [] ln found])
