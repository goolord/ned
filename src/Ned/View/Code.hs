-- | Shared cell-grid code line rendering used by the editor and picker preview.
module Ned.View.Code
  ( Grid (..)
  , boldMatchesGrid
  , codeFont
  , codeOps
  , cellBand
  , lineNumber
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import NanoUI
import NanoUI.Widgets.Custom (DrawOp (..))
import Ned.Highlight (Span (..), TokenKind (..))
import Ned.Text (cellsAt, showT)
import Ned.Theme (colGutterActive, colGutterText, tokenColor, tokenWeight)

data Grid = Grid
  { gridX :: !Float
  , gridCellW :: !Float
  , gridFontSize :: !Float
  , gridFirst :: !Int     -- ^ First visible cell column.
  , gridLast :: !Int      -- ^ Last visible cell column.
  , gridBoldRuns :: !Bool -- ^ Whether semibold ASCII glyphs match 'gridCellW' and can draw as runs.
  }

gridSample :: Text
gridSample = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_()[]{}=+-*/:.,;"

-- | Whether the monospace semibold face aligns to @cellW@ for ASCII runs.
boldMatchesGrid :: Float -> Float -> NanoUI Bool
boldMatchesGrid fontSize' cellW = do
  fmBold <- resolveFontUi fontSize' WeightSemiBold FontStyleNormal FontMono
  w <- lineWidthUi fmBold gridSample
  pure (abs (w - fromIntegral (T.length gridSample) * cellW) <= 0.5)

cellX :: Grid -> Int -> Float
cellX g c = gridX g + fromIntegral c * gridCellW g

codeFont :: Float -> TokenKind -> TextFont
codeFont size kind = TextFont size FontMono (tokenWeight kind) FontStyleNormal DecorationNone False

-- | Emit draw ops for lexed spans on a line.
-- Plain ASCII runs draw as one op (including semibold when 'gridBoldRuns' holds);
-- non-ASCII or non-grid bold chars draw per cell to stay on-grid.
-- Right-edge clipping is left to the widget clip rect for normal-length tokens so
-- horizontal resizing preserves identical token substrings in the text shaping cache.
codeOps :: Grid -> Float -> Text -> [Span] -> [DrawOp]
codeOps g y = runs 0
  where
    runs _ _ [] = []
    runs !cell t (Span n kind : rest)
      | cell > gridLast g = []
      | cell + n <= gridFirst g && T.all simple seg = runs (cell + n) t' rest
      | T.all simple seg && (tokenWeight kind == WeightNormal || gridBoldRuns g) =
          let skip = max 0 (gridFirst g - cell)
              maxEnd = if n > 128 then ((gridLast g `div` 64) + 1) * 64 else cell + n
              keep = min n (maxEnd - cell) - skip
              slice = if skip == 0 && keep == n then seg else T.take keep (T.drop skip seg)
           in [DrawTextStyled (cellX g (cell + skip)) y (font kind) slice (tokenColor kind) | keep > 0, not (T.all (== ' ') slice)]
                ++ runs (cell + n) t' rest
      | otherwise = chars kind cell (T.unpack seg) (\cell' -> runs cell' t' rest)
      where
        (seg, t') = T.splitAt n t
    chars _ !cell [] next = next cell
    chars kind !cell (c : cs) next =
      [DrawTextStyled (cellX g cell) y (font kind) (T.singleton c) (tokenColor kind) | c > ' ', cell >= gridFirst g, cell <= gridLast g]
        ++ chars kind (cell + cellsAt cell c) cs next
    simple c = c >= ' ' && c < '\x7F'
    font = codeFont (gridFontSize g)

cellBand :: Grid -> Float -> Float -> Color -> Int -> Int -> [DrawOp]
cellBand g y h color c0 c1 =
  let a = max (gridFirst g) c0
      b = min (gridLast g) c1
   in [FillRect (Rect (cellX g a) y (fromIntegral (b - a) * gridCellW g) h) color | b > a]

lineNumber :: Grid -> Float -> Float -> Bool -> Int -> DrawOp
lineNumber g right y current ln =
  DrawTextStyled (right - gridCellW g * fromIntegral (T.length num + 1)) y (codeFont (gridFontSize g) TokPlain) num $
    if current then colGutterActive else colGutterText
  where
    num = showT (ln + 1)
