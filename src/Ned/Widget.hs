-- | Shared scrollbar geometry, row metrics, and vector icons for custom widgets.
module Ned.Widget
  ( -- * Scrolling
    Scroller (..)
  , thumbSpan
  , thumbGrab
  , thumbScroll
  , followRow

    -- * Lines and rows
  , lineHeight
  , rowHeight
  , rowPad
  , rowMark
  , rowIcon
  , rounding
  , rowBand
  , markOp

    -- * Icons
  , chevronOps
  , folderIcon
  , fileIcon
  , emitChevron
  , emitFolderIcon
  , emitFileIcon

    -- * DrawOp array builder
  , OpBuf
  , newOpBuf
  , pushOp
  , copyOpArray
  , freezeOpBuf
  ) where

import Control.Monad.ST (ST)
import Data.Primitive.PrimVar (PrimVar, newPrimVar, readPrimVar, writePrimVar)
import Data.Primitive.SmallArray
  ( SmallArray
  , SmallMutableArray
  , copySmallArray
  , copySmallMutableArray
  , freezeSmallArray
  , getSizeofSmallMutableArray
  , newSmallArray
  , unsafeFreezeSmallArray
  , writeSmallArray
  )
import Data.STRef (STRef, newSTRef, readSTRef, writeSTRef)
import NanoUI (Color, Rect (..))
import NanoUI.Backend (FontMetrics (..))
import NanoUI.Widgets.Custom (DrawOp (..))
import Ned.Text (clamp)

--------------------------------------------------------------------------------
-- Scrolling
--------------------------------------------------------------------------------

data Scroller = Scroller
  { scrollTrack :: !Float  -- ^ Track length in pixels.
  , scrollShown :: !Double -- ^ Visible fraction of total content.
  , scrollRange :: !Double -- ^ Maximum scroll offset in content units.
  }

-- | Thumb @(offset, length)@ within the track for scroll position @at@.
thumbSpan :: Scroller -> Double -> (Float, Float)
thumbSpan s at =
  let h = scrollTrack s
      thumbH = clamp 28 h (h * realToFrac (scrollShown s))
      frac = if scrollRange s <= 0 then 0 else realToFrac (at / scrollRange s)
   in ((h - thumbH) * frac, thumbH)

-- | Grab offset from thumb start for a press at @y@ (centers thumb on track clicks).
thumbGrab :: Scroller -> Double -> Float -> Float
thumbGrab s at y =
  let (top, thumbH) = thumbSpan s at
   in if y >= top && y <= top + thumbH then y - top else thumbH / 2

-- | Scroll offset corresponding to dragging a thumb held at @grab@ to @y@.
thumbScroll :: Scroller -> Float -> Float -> Double
thumbScroll s grab y =
  let track = scrollTrack s - snd (thumbSpan s 0)
   in if track <= 0 then 0 else realToFrac ((y - grab) / track) * scrollRange s

-- | Minimal scroll adjustment to keep @row@ visible in a viewport of @view@ rows.
followRow :: Int -> Double -> Double -> Double
followRow row view y
  | r < y = r
  | r + 1 > y + view = r + 1 - max 1 (fromIntegral (floor view :: Int))
  | otherwise = y
  where
    r = fromIntegral row

--------------------------------------------------------------------------------
-- Lines and rows
--------------------------------------------------------------------------------

-- | Code line height snapped to whole device pixels for crisp fractional-DPI stacking.
lineHeight :: FontMetrics -> Float
lineHeight fm = onDevicePixels fm (max 1 (fmLineHeight fm))

rowHeight :: FontMetrics -> Float
rowHeight fm = onDevicePixels fm (lineHeight fm + 2)

onDevicePixels :: FontMetrics -> Float -> Float
onDevicePixels fm len = fromIntegral (ceiling (len * scale - 1e-3) :: Int) / scale
  where
    scale = if fmSnapScale fm > 0 then fmSnapScale fm else 1

rowPad, rowIcon, rowMark, rounding :: Float
rowPad = 8
rowIcon = 18
rowMark = 3
rounding = 4

rowBand :: Rect -> Color -> DrawOp
rowBand (Rect x y w h) = FillRoundedRect (Rect (x + 6) (y + 1) (max 0 (w - 12)) (h - 2)) rounding

markOp :: Rect -> Color -> DrawOp
markOp (Rect x y _ h) = FillRoundedRect (Rect (x + 2) (y + 4) 2 (max 2 (h - 8))) 1

--------------------------------------------------------------------------------
-- Icons
--------------------------------------------------------------------------------

-- | Sleek stroked disclosure chevron for file-tree folders.
chevronOps :: Float -> Float -> Bool -> Color -> [DrawOp]
chevronOps cx cy open col
  | open =
      [ StrokeLineAA (cx - 3.2) (cy - 1.6) cx (cy + 1.8) 1.35 col
      , StrokeLineAA cx (cy + 1.8) (cx + 3.2) (cy - 1.6) 1.35 col
      ]
  | otherwise =
      [ StrokeLineAA (cx - 1.6) (cy - 3.2) (cx + 1.8) cy 1.35 col
      , StrokeLineAA (cx + 1.8) cy (cx - 1.6) (cy + 3.2) 1.35 col
      ]

folderIcon :: Float -> Float -> Color -> [DrawOp]
folderIcon ix cy col =
  [ FillRoundedRect (Rect fx (cy - 5) 5.5 3) 1 col
  , FillRoundedRect (Rect fx (cy - 3) 11.5 8) 1.5 col
  ]
  where
    fx = fromIntegral (round ix :: Int) + 2

-- | Notched page icon drawn without overpainting so any row backdrop shows through.
fileIcon :: Float -> Float -> Color -> [DrawOp]
fileIcon ix cy col =
  [ FillRect (Rect fx fy 5 3.5) col
  , FillRect (Rect fx (fy + 3.5) 8.5 7.5) col
  , FillTriangle (fx + 5) fy (fx + 8.5) (fy + 3.5) (fx + 5) (fy + 3.5) col
  ]
  where
    fx = fromIntegral (round ix :: Int) + 4
    fy = cy - 5.5

emitChevron :: OpBuf s -> Float -> Float -> Bool -> Color -> ST s ()
emitChevron buf cx cy open col
  | open = do
      pushOp buf (StrokeLineAA (cx - 3.2) (cy - 1.6) cx (cy + 1.8) 1.35 col)
      pushOp buf (StrokeLineAA cx (cy + 1.8) (cx + 3.2) (cy - 1.6) 1.35 col)
  | otherwise = do
      pushOp buf (StrokeLineAA (cx - 1.6) (cy - 3.2) (cx + 1.8) cy 1.35 col)
      pushOp buf (StrokeLineAA (cx + 1.8) cy (cx - 1.6) (cy + 3.2) 1.35 col)

emitFolderIcon :: OpBuf s -> Float -> Float -> Color -> ST s ()
emitFolderIcon buf ix cy col = do
  let !fx = fromIntegral (round ix :: Int) + 2
  pushOp buf (FillRoundedRect (Rect fx (cy - 5) 5.5 3) 1 col)
  pushOp buf (FillRoundedRect (Rect fx (cy - 3) 11.5 8) 1.5 col)

emitFileIcon :: OpBuf s -> Float -> Float -> Color -> ST s ()
emitFileIcon buf ix cy col = do
  let !fx = fromIntegral (round ix :: Int) + 4
      !fy = cy - 5.5
  pushOp buf (FillRect (Rect fx fy 5 3.5) col)
  pushOp buf (FillRect (Rect fx (fy + 3.5) 8.5 7.5) col)
  pushOp buf (FillTriangle (fx + 5) fy (fx + 8.5) (fy + 3.5) (fx + 5) (fy + 3.5) col)

--------------------------------------------------------------------------------
-- DrawOp array builder
--------------------------------------------------------------------------------

-- | Growable mutable DrawOp array for building custom-widget op arrays in ST
-- without intermediate list allocations or concatenation.
data OpBuf s = OpBuf
  !(STRef s (SmallMutableArray s DrawOp))
  !(PrimVar s Int)

newOpBuf :: Int -> ST s (OpBuf s)
newOpBuf cap0 = do
  let !cap = max 16 cap0
  arr <- newSmallArray cap PopClip
  OpBuf <$> newSTRef arr <*> newPrimVar 0

pushOp :: OpBuf s -> DrawOp -> ST s ()
pushOp (OpBuf arrRef lenRef) !op = do
  len <- readPrimVar lenRef
  arr0 <- readSTRef arrRef
  cap <- getSizeofSmallMutableArray arr0
  arr <-
    if len < cap
      then pure arr0
      else do
        let !newCap = cap * 2
        grown <- newSmallArray newCap PopClip
        copySmallMutableArray grown 0 arr0 0 len
        writeSTRef arrRef grown
        pure grown
  writeSmallArray arr len op
  writePrimVar lenRef (len + 1)

copyOpArray :: OpBuf s -> SmallArray DrawOp -> Int -> ST s ()
copyOpArray (OpBuf arrRef lenRef) src !count
  | count <= 0 = pure ()
  | otherwise = do
      len <- readPrimVar lenRef
      arr0 <- readSTRef arrRef
      cap <- getSizeofSmallMutableArray arr0
      let !need = len + count
      arr <-
        if need <= cap
          then pure arr0
          else do
            let growCap !c = if c >= need then c else growCap (c * 2)
                !newCap = growCap (cap * 2)
            grown <- newSmallArray newCap PopClip
            copySmallMutableArray grown 0 arr0 0 len
            writeSTRef arrRef grown
            pure grown
      copySmallArray arr len src 0 count
      writePrimVar lenRef need

freezeOpBuf :: OpBuf s -> ST s (SmallArray DrawOp)
freezeOpBuf (OpBuf arrRef lenRef) = do
  len <- readPrimVar lenRef
  arr <- readSTRef arrRef
  cap <- getSizeofSmallMutableArray arr
  if len == cap
    then unsafeFreezeSmallArray arr
    else freezeSmallArray arr 0 len
