-- | Editor cell grid, gutter width, and scrollbar geometry.
module Ned.Editor.Geometry
  ( Geometry (..)
  , geometry
  , cellWidth
  , scrollBarW
  , scrollBarH
  , textPad
  , textWidth
  , viewLinesOf
  , maxScrollY
  , maxScrollX
  , scroller
  , hscroller
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import NanoUI
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import Ned.Widget (Scroller (..), lineHeight)

scrollBarW, scrollBarH, textPad :: Float
scrollBarW = 12
scrollBarH = scrollBarW
textPad = 8

data Geometry = Geometry
  { gCellW :: !Float
  , gLineH :: !Float
  , gGutterW :: !Float
  }

geometry :: Float -> FontMetrics -> Buffer -> Geometry
geometry cellW fm buf =
  let digits = max 3 (length (show (B.lineCount buf)))
   in Geometry cellW (lineHeight fm) (fromIntegral (digits + 2) * cellW)

-- | Average monospace cell advance measured over a 256-char run.
-- Using a long run avoids drift when shaped advances differ from rounded per-glyph 'fmAdvance'.
cellWidth :: Monad m => (Text -> m Float) -> m Float
cellWidth measure = max 1 . (/ fromIntegral (T.length cellRuler)) <$> measure cellRuler

cellRuler :: Text
cellRuler = T.replicate 256 "M"

textWidth :: Geometry -> Rect -> Float
textWidth g r = max 1 (rectW r - gGutterW g - textPad - scrollBarW)

viewLinesOf :: Geometry -> Rect -> Double
viewLinesOf g r = realToFrac (rectH r / gLineH g)

maxScrollY :: Geometry -> Rect -> Buffer -> Double
maxScrollY g r buf = max 0 (fromIntegral (B.lineCount buf) - viewLinesOf g r + 1)

scroller :: Geometry -> Rect -> Buffer -> Scroller
scroller g r buf =
  let viewL = viewLinesOf g r
   in Scroller (rectH r) (viewL / (fromIntegral (B.lineCount buf) + viewL)) (maxScrollY g r buf)

hscroller :: Geometry -> Rect -> Buffer -> Scroller
hscroller g r buf =
  let travel = maxScrollX g r buf
   in Scroller (rectW r) (realToFrac ((rectW r - travel) / rectW r)) (realToFrac travel)

maxScrollX :: Geometry -> Rect -> Buffer -> Float
maxScrollX g r buf =
  max 0 (fromIntegral (B.widestLine buf + 4) * gCellW g - textWidth g r)
