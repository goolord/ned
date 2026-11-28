-- | Zero-lag split-pane geometry and widgets for the outer tree/editor split and inner editor panes.
-- Computes exact pane and divider rectangles from the current window size on Pass 1,
-- avoiding 'lastRect' feedback loops and widget-store writes during resize.
module Ned.View.SplitGrid
  ( SplitDrag (..)
  , SplitDrop (..)
  , SplitDiv (..)
  , dividerW
  , outerOrientation
  , outerGridNode
  , outerLayout
  , outerDropTarget
  , layoutSplitTree
  , dragSplit
  , splitPaneIn
  , closePaneIn
  , setSplitRatio
  , resolvePaneDrop
  , renderSplit
  , drawDragGhost
  ) where

import Control.Monad (void)
import Data.List (find, minimumBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import Data.Primitive.SmallArray (smallArrayFromList)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import NanoUI
import NanoUI.Widgets.Custom (CustomWidgetSpec (..), DrawOp (..), customWidget, defaultCustomWidgetSpec, drawingVersioned)
import NanoUI.Widgets.PaneGrid (GridAxis (..), GridNode (..))
import Ned.App.State (SplitDrag (..), SplitDrop (..), closePaneIn, editorPaneId, splitPaneIn, treePaneId)
import Ned.FileTree (minTreeWidth)
import Ned.Text (clamp)
import Ned.Theme (colMenu)

dividerW :: Float
dividerW = 5

data SplitDiv = SplitDiv
  { divId :: !Word64
  , divAxis :: !GridAxis
  , divRegion :: !Rect
  , divBand :: !Rect
  , divExtent :: !Float
  , divMinA :: !Float
  , divMinB :: !Float
  }

--------------------------------------------------------------------------------
-- Geometry
--------------------------------------------------------------------------------

alongAxis :: GridAxis -> Rect -> Rect
alongAxis AxisV r = r
alongAxis AxisH (Rect x y w h) = Rect y x h w

splitRect :: GridAxis -> Float -> Rect -> (Rect, Rect, Rect)
splitRect ax dA area =
  let Rect x y w h = alongAxis ax area
      dB = max 0 (w - dividerW - dA)
   in (alongAxis ax (Rect x y dA h), alongAxis ax (Rect (x + dA) y dividerW h), alongAxis ax (Rect (x + dA + dividerW) y dB h))

-- | Compute clamped @(firstExtent, ratio)@ when dragging a divider across @region@.
dragSplit :: GridAxis -> Rect -> Float -> Float -> V2 -> (Float, Float)
dragSplit ax region minA minB (V2 mx my) =
  let Rect orig _ spanLen _ = alongAxis ax region
      mCoord = if ax == AxisV then mx else my
      usable = max 0 (spanLen - dividerW)
      hi = usable - minB
      raw = mCoord - orig - dividerW / 2
      dA = if usable <= 0 then 0 else if minA <= hi then clamp minA hi raw else clamp 0 usable raw
   in (dA, if usable <= 0 then 0.5 else clamp 0 1 (dA / usable))

nearestEdge :: Float -> Rect -> V2 -> (GridAxis, Bool)
nearestEdge vertBias (Rect x y w h) (V2 mx my) =
  snd $ minimumBy (comparing fst)
    [ ((mx - x) / max 1 w, (AxisV, True))
    , ((x + w - mx) / max 1 w, (AxisV, False))
    , (vertBias * (my - y) / max 1 h, (AxisH, True))
    , (vertBias * (y + h - my) / max 1 h, (AxisH, False))
    ]

outerOrientation :: Maybe GridNode -> (GridAxis, Bool, Float)
outerOrientation (Just (Split _ ax r (Pane a) (Pane _))) = (ax, a == treePaneId, r)
outerOrientation _ = (AxisV, True, 0.2)

outerGridNode :: GridAxis -> Bool -> Float -> GridNode
outerGridNode ax treeFirst r =
  Split 3 ax r (Pane (if treeFirst then treePaneId else editorPaneId)) (Pane (if treeFirst then editorPaneId else treePaneId))

-- | Compute @(treeRect, dividerRect, editorRect, firstExtent, ratio)@ directly from @workspaceRect@.
-- Keeps the tree pinned to @treeW@ pixels across window resizes when @ax == AxisV@.
outerLayout :: Rect -> GridAxis -> Bool -> Float -> Float -> (Rect, Rect, Rect, Float, Float)
outerLayout area ax treeFirst treeW savedRatio =
  let Rect _ _ w _ = alongAxis ax area
      usable = max 0 (w - dividerW)
      wantTree = if ax == AxisV then treeW else (if treeFirst then savedRatio else 1 - savedRatio) * usable
      dTree = if usable <= 0 then 0 else clamp (min minTreeWidth usable) (max minTreeWidth (usable - minTreeWidth)) wantTree
      dA = if treeFirst then dTree else max 0 (usable - dTree)
      (rA, rDiv, rB) = splitRect ax dA area
      ratio = if usable <= 0 then 0.5 else clamp 0 1 (dA / usable)
   in if treeFirst then (rA, rDiv, rB, dA, ratio) else (rB, rDiv, rA, dA, ratio)

outerDropTarget :: Rect -> Float -> V2 -> (GridAxis, Bool, Rect)
outerDropTarget area treeW mouse =
  let (ax, treeFirst) = nearestEdge 1.4 area mouse
      (tRect, _, _, _, _) = outerLayout area ax treeFirst treeW 0.3
   in (ax, treeFirst, tRect)

layoutSplitTree :: Float -> GridNode -> Rect -> (Map Word64 Rect, [SplitDiv])
layoutSplitTree minSize = go
  where
    minDims (Split _ ax _ a b) =
      let (wa, ha) = minDims a
          (wb, hb) = minDims b
       in case ax of AxisV -> (wa + dividerW + wb, max ha hb); AxisH -> (max wa wb, ha + dividerW + hb)
    minDims _ = (minSize, minSize)

    go (Pane pid) r = (M.singleton pid r, [])
    go (PaneTabs _ _ act) r = (M.singleton act r, [])
    go (Split sid ax ratio a b) r =
      let (wa, ha) = minDims a
          (wb, hb) = minDims b
          (minA, minB) = case ax of AxisV -> (wa, wb); AxisH -> (ha, hb)
          Rect _ _ w _ = alongAxis ax r
          usable = max 0 (w - dividerW)
          hi = usable - minB
          raw = clamp 0 1 ratio * usable
          dA = if usable <= 0 then 0 else if minA <= hi then clamp minA hi raw else clamp 0 usable raw
          (rA, rDiv, rB) = splitRect ax dA r
          (regsA, divsA) = go a rA
          (regsB, divsB) = go b rB
       in (M.union regsA regsB, SplitDiv sid ax r rDiv dA minA minB : divsA <> divsB)

setSplitRatio :: Word64 -> Float -> GridNode -> GridNode
setSplitRatio sid ratio = go
  where
    go (Split s a r l rt)
      | s == sid = Split s a (clamp 0 1 ratio) l rt
      | otherwise = Split s a r (go l) (go rt)
    go leaf = leaf

resolvePaneDrop :: Rect -> Map Word64 Rect -> V2 -> Maybe SplitDrop
resolvePaneDrop area regions mouse
  | not (rectContains area mouse) = Nothing
  | otherwise = do
      (pid, r@(Rect rx ry rw rh)) <- find (flip rectContains mouse . snd) (M.toList regions)
      let (ax, onA) = nearestEdge 1.0 r mouse
          preview = case (ax, onA) of
            (AxisV, True) -> Rect rx ry (rw / 2) rh
            (AxisV, False) -> Rect (rx + rw / 2) ry (rw / 2) rh
            (AxisH, True) -> Rect rx ry rw (rh / 2)
            (AxisH, False) -> Rect rx (ry + rh / 2) rw (rh / 2)
      pure (SplitDrop pid ax onA preview)

--------------------------------------------------------------------------------
-- Widgets
--------------------------------------------------------------------------------

renderSplit :: GridAxis -> Float -> Bool -> NanoUI a -> NanoUI b -> NanoUI (a, b)
renderSplit ax dA dragging a b =
  (if ax == AxisV then rowWith else columnWith) (grow . gap 0 . padAll 0) $ do
    ra <- columnWith (layA . gap 0 . padAll 0) a
    renderDivider ax dragging
    rb <- columnWith (grow . gap 0 . padAll 0) b
    pure (ra, rb)
  where
    layA = case ax of AxisV -> fixedW dA . fillH; AxisH -> fixedH dA . fillW

renderDivider :: GridAxis -> Bool -> NanoUI ()
renderDivider axis dragging =
  void $ customWidget defaultCustomWidgetSpec
    { widgetLayout = tight . gap 0 . case axis of AxisV -> fixedW dividerW . fillH; AxisH -> fixedH dividerW . fillW
    , widgetContent = contentKeyOf [keyPart (axis == AxisV), keyPart dragging]
    , widgetDraw = \cdc rect ->
        let theme = cdcTheme cdc
            surf = themePanel theme
            Rect x y w h = alongAxis axis rect
            hl = if dragging || cdcPressed cdc then themeAccent theme else lerpColor (themeAccent theme) (styleBg surf) 0.45
         in smallArrayFromList $
              [ FillRect rect (lerpColor (styleBg surf) (themeSeparator theme) 0.12)
              , FillRect (alongAxis axis (Rect (x + 2) y 1 h)) (themeSeparator theme)
              ]
                ++ [FillRect (alongAxis axis (Rect (x + w / 2 - 1) y 2 h)) hl | dragging || cdcHovered cdc || cdcPressed cdc]
    , widgetCursor = Just (\_ _ _ -> if axis == AxisV then UiCursorEwResize else UiCursorNsResize)
    , widgetDamageSlop = 0
    }

drawDragGhost :: V2 -> Text -> Maybe Rect -> NanoUI ()
drawDragGhost (V2 mx my) title zone = do
  theme <- uiTheme
  fm <- uiFontMetrics
  let accent = themeAccent theme
      short = if T.length title > 14 then T.take 13 title <> "\x2026" else title
      ghost = Rect (mx + 12) (my + 12) 124 28
      rectKey (Rect x y w h) = (x, y, w, h)
      ver = contentKeyOf [keyPart short, keyPart (mx, my), keyPart (rectKey <$> zone)]
  void $ drawingVersioned ver (pinAt 0 0 . grow . pointer PointerPass) $ \_ ->
    smallArrayFromList $
      maybe [] (\z -> [FillRect z (withAlpha accent 0.12), StrokeRoundedRect z 2 1 (withAlpha accent 0.75)]) zone
        <> [ FillRoundedRect ghost 4 (withAlpha colMenu 0.94)
           , StrokeRoundedRect ghost 4 1 (withAlpha accent 0.7)
           , DrawTextStyled (mx + 20) (my + 12 + (28 - fmLineHeight fm) / 2)
               (TextFont 0 FontRegular WeightSemiBold FontStyleNormal DecorationNone False) short (styleFg (themePanel theme))
           ]
