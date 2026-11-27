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
  , folderIcon
  , fileIcon
  ) where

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
rounding = 3

rowBand :: Rect -> Color -> DrawOp
rowBand (Rect x y w h) = FillRoundedRect (Rect (x + rowMark + 2) (y + 1) (max 0 (w - rowMark - 4)) (h - 2)) rounding

markOp :: Rect -> Color -> DrawOp
markOp (Rect x y _ h) = FillRect (Rect x (y + 1) rowMark (h - 2))

--------------------------------------------------------------------------------
-- Icons
--------------------------------------------------------------------------------

folderIcon :: Float -> Float -> Color -> [DrawOp]
folderIcon ix cy col =
  [ FillRect (Rect fx (cy - 5) 5 2) col
  , FillRect (Rect fx (cy - 3) 12 8) col
  ]
  where
    fx = fromIntegral (round ix :: Int) + 2

-- | Notched page icon drawn without overpainting so any row backdrop shows through.
fileIcon :: Float -> Float -> Color -> [DrawOp]
fileIcon ix cy col =
  [ FillRect (Rect fx fy 5 4) col
  , FillRect (Rect fx (fy + 4) 9 8) col
  , FillTriangle (fx + 5) fy (fx + 9) (fy + 4) (fx + 5) (fy + 4) col
  ]
  where
    fx = fromIntegral (round ix :: Int) + 4
    fy = cy - 6
