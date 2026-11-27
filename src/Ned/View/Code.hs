-- | Shared cell-grid code line rendering used by the editor and picker preview.
module Ned.View.Code
  ( Grid (..)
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
  , gridFirst :: !Int -- ^ First visible cell column.
  , gridLast :: !Int  -- ^ Last visible cell column.
  }

cellX :: Grid -> Int -> Float
cellX g c = gridX g + fromIntegral c * gridCellW g

codeFont :: Float -> TokenKind -> TextFont
codeFont size kind = TextFont size FontMono (tokenWeight kind) FontStyleNormal DecorationNone False

-- | Emit draw ops for lexed spans on a line.
-- Plain ASCII runs in normal weight draw as one op; bold/non-ASCII chars draw per cell to stay on-grid.
codeOps :: Grid -> Float -> Text -> [Span] -> [DrawOp]
codeOps g y = runs 0
  where
    runs _ _ [] = []
    runs !cell t (Span n kind : rest)
      | cell > gridLast g = []
      | T.all simple seg && tokenWeight kind == WeightNormal =
          let skip = max 0 (gridFirst g - cell)
              keep = min n (gridLast g - cell + 1) - skip
           in [DrawTextStyled (cellX g (cell + skip)) y (font kind) (T.take keep (T.drop skip seg)) (tokenColor kind) | keep > 0, not (T.all (== ' ') seg)]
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
