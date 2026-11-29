-- | Shared cell-grid code line rendering used by the editor and picker preview.
module Ned.View.Code
  ( Grid (..)
  , boldMatchesGrid
  , codeFont
  , codeOps
  , splitCodeRuns
  , buildLineOps
  , emitCodeRuns
  , cellBand
  , lineNumber
  , lineNumText
  ) where

import Control.Monad (when)
import Control.Monad.ST (ST, runST)
import Data.Primitive.SmallArray (SmallArray, indexSmallArray, sizeofSmallArray, smallArrayFromList)
import Data.Text (Text)
import qualified Data.Text as T
import NanoUI
import NanoUI.Widgets.Custom (DrawOp (..))
import Ned.Editor.Types (CodeRun (..))
import Ned.Highlight (Span (..), TokenKind (..))
import Ned.Text (cellsAt, indentOf, showT)
import Ned.Theme (colGutterActive, colGutterText, tokenColor, tokenWeight)
import Ned.Widget (OpBuf, freezeOpBuf, newOpBuf, pushOp)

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

isSimpleAscii :: Char -> Bool
isSimpleAscii c = c >= ' ' && c < '\x7F'

-- | Pre-split lexed spans on a line into non-whitespace 'CodeRun's plus its
-- leading indentation width and whether all runs are <= 128 cells (eligible
-- for cached per-line DrawOp reuse across resizes).
splitCodeRuns :: Text -> [Span] -> (Int, SmallArray CodeRun, Bool)
splitCodeRuns txt spans0 = (leadCells, smallArrayFromList runs, allCacheable)
  where
    !leadCells = T.foldl' (\acc c -> acc + cellsAt acc c) 0 (indentOf txt)
    (runs, allCacheable) = go 0 txt spans0
    go _ _ [] = ([], True)
    go !cell t (Span n kind : rest)
      | simp =
          let !(rs, ok) = go (cell + n) t' rest
           in if T.all (== ' ') seg
                then (rs, ok)
                else (CodeRun cell n True kind seg : rs, ok && n <= 128)
      | otherwise =
          let !cell' = T.foldl' (\c ch -> c + cellsAt c ch) cell seg
              !(rs, ok) = go cell' t' rest
           in (CodeRun cell (cell' - cell) False kind seg : rs, ok && (cell' - cell) <= 128)
      where
        (seg, t') = T.splitAt n t
        !simp = T.all isSimpleAscii seg

-- | Build the complete DrawOp array for a cacheable line at @firstCell == 0@.
buildLineOps :: Float -> Float -> Float -> TextFont -> TextFont -> Bool -> SmallArray CodeRun -> SmallArray DrawOp
buildLineOps baseX y cellW normalFont boldFont boldRuns runs = runST $ do
  let !n = sizeofSmallArray runs
  buf <- newOpBuf (max 4 n)
  let go !i
        | i >= n = pure ()
        | otherwise = do
            let CodeRun cell _ simp kind seg = indexSmallArray runs i
                !isBold = tokenWeight kind /= WeightNormal
                !fnt = if isBold then boldFont else normalFont
                !col = tokenColor kind
            if simp && (not isBold || boldRuns)
              then pushOp buf (DrawTextStyled (baseX + fromIntegral cell * cellW) y fnt seg col)
              else emitChars cell (T.unpack seg) fnt col
            go (i + 1)
      emitChars !_ [] _ _ = pure ()
      emitChars !c (ch : cs) fnt col = do
        when (ch > ' ') $
          pushOp buf (DrawTextStyled (baseX + fromIntegral c * cellW) y fnt (T.singleton ch) col)
        emitChars (c + cellsAt c ch) cs fnt col
  go 0
  freezeOpBuf buf

-- | Emit draw ops for pre-split runs directly into an 'OpBuf' with hoisted fonts.
emitCodeRuns :: OpBuf s -> Grid -> TextFont -> TextFont -> Float -> SmallArray CodeRun -> ST s ()
emitCodeRuns buf g normalFont boldFont y runs = go 0
  where
    !n = sizeofSmallArray runs
    !firstC = gridFirst g
    !lastC = gridLast g
    !boldRuns = gridBoldRuns g
    go !i
      | i >= n = pure ()
      | otherwise = do
          let CodeRun cell len simp kind seg = indexSmallArray runs i
          if cell > lastC
            then pure ()
            else do
              let !isBold = tokenWeight kind /= WeightNormal
                  !fnt = if isBold then boldFont else normalFont
                  !col = tokenColor kind
              if simp && cell + len <= firstC
                then go (i + 1)
                else if simp && (not isBold || boldRuns)
                  then do
                    let !skip = max 0 (firstC - cell)
                        !maxEnd = if len > 128 then ((lastC `div` 64) + 1) * 64 else cell + len
                        !keep = min len (maxEnd - cell) - skip
                        slice = if skip == 0 && keep == len then seg else T.take keep (T.drop skip seg)
                    when (keep > 0 && not (T.all (== ' ') slice)) $
                      pushOp buf (DrawTextStyled (cellX g (cell + skip)) y fnt slice col)
                    go (i + 1)
                  else do
                    emitChars cell (T.unpack seg) fnt col
                    go (i + 1)
    emitChars !_ [] _ _ = pure ()
    emitChars !c (ch : cs) fnt col = do
      when (ch > ' ' && c >= firstC && c <= lastC) $
        pushOp buf (DrawTextStyled (cellX g c) y fnt (T.singleton ch) col)
      emitChars (c + cellsAt c ch) cs fnt col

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
      | cell + n <= gridFirst g && T.all isSimpleAscii seg = runs (cell + n) t' rest
      | T.all isSimpleAscii seg && (tokenWeight kind == WeightNormal || gridBoldRuns g) =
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
    font = codeFont (gridFontSize g)

cellBand :: Grid -> Float -> Float -> Color -> Int -> Int -> [DrawOp]
cellBand g y h color c0 c1 =
  let a = max (gridFirst g) c0
      b = min (gridLast g) c1
   in [FillRect (Rect (cellX g a) y (fromIntegral (b - a) * gridCellW g) h) color | b > a]

lineNumCacheSize :: Int
lineNumCacheSize = 4096

lineNumCache :: SmallArray Text
lineNumCache = smallArrayFromList [showT i | i <- [1 .. lineNumCacheSize]]

-- | Zero-allocation cached decimal line number for 0-based line indices up to 4095.
lineNumText :: Int -> Text
lineNumText ln
  | ln >= 0 && ln < lineNumCacheSize = indexSmallArray lineNumCache ln
  | otherwise = showT (ln + 1)

lineNumber :: Grid -> Float -> Float -> Bool -> Int -> DrawOp
lineNumber g right y current ln =
  DrawTextStyled (right - gridCellW g * fromIntegral (T.length num + 1)) y (codeFont (gridFontSize g) TokPlain) num $
    if current then colGutterActive else colGutterText
  where
    num = lineNumText ln
