-- | File tree panel widget and virtualized row rendering.
module Ned.View.Tree
  ( fileTreePanel
  ) where

import Control.Monad (void, when)
import Data.Maybe (fromMaybe)
import Data.Primitive.SmallArray (SmallArray, indexSmallArray, sizeofSmallArray, smallArrayFromList)
import Data.Text (Text)
import qualified Data.Text as T
import NanoUI hiding (Row)
import NanoUI.Monad (nextId)
import NanoUI.Widgets.Custom (CustomWidgetSpec (..), DrawOp (..), customWidgetWithId, defaultCustomWidgetSpec)
import Ned.Editor.Vim (Request)
import Ned.FileTree
import Ned.Theme (TreeColors (..), languageTint, treeColors)
import Ned.Widget
import System.FilePath (equalFilePath)

fileTreePanel ::
  ((Layout -> Layout) -> NanoUI () -> NanoUI ()) ->
  Bool ->
  Bool ->
  Maybe FilePath ->
  FileTree ->
  NanoUI (Response, FileTree, Maybe FilePath, [Request])
fileTreePanel header vim wantFocus current ft0 =
  columnWith (tight . gap 0 . fillW . fillH) $ do
    -- Apply padXY after tight so tight does not clear the header padding.
    header (padXY treeHeaderPad 6 . tight . fillW . gap 4 . itemsCenter) $
      labelWith (fillW . singleLine . ellipsisEnd . tight . fontSemiBold) (rootName ft0)
    separator
    treeRows vim wantFocus current ft0

treeRows :: Bool -> Bool -> Maybe FilePath -> FileTree -> NanoUI (Response, FileTree, Maybe FilePath, [Request])
treeRows vim wantFocus current ft0 = do
  wid <- nextId
  lineH <- rowHeight <$> uiFontMetrics
  rect <- fromMaybe (Rect 0 0 defaultTreeWidth 600) <$> lastRect wid

  when wantFocus (holdFocus wid)
  tf <- treeFrame vim wantFocus rect lineH ft0
  -- Request text input when Vim keys are active so typed characters reach the tree.
  when vim (void (useInputMethod wid InputNormal (Rect (rectX rect) (rectY rect) 1 lineH)))
  let ft1 = tfTree tf
      scene =
        TreeScene
          { tsRows = ftRows ft1
          , tsVersion = ftVersion ft1
          , tsScroll = ftScroll ft1
          , tsLineH = lineH
          , tsViewRows = tfViewRows tf
          , tsSelected = ftSelected ft1
          , tsCurrent = current
          , tsHovered = tfHovered tf
          , tsFocused = wantFocus
          , tsThumbHot = tfThumbHot tf
          }

  (resp, ()) <-
    customWidgetWithId
      wid
      defaultCustomWidgetSpec
        { widgetLayout = grow . fillH
        , widgetDraw = \cdc r -> drawTree cdc scene r
        , widgetContent = treeSceneKey scene
        , widgetCursor = Just (\_ _ _ -> UiCursorDefault)
        , widgetFocusable = True
        , widgetDamageSlop = 0
        , widgetTrackPointer = True
        }
  pure (resp, ft1, tfOpened tf, tfRequest tf)

data TreeScene = TreeScene
  { tsRows :: !(SmallArray Row)
  , tsVersion :: !Int
  , tsScroll :: !Double
  , tsLineH :: !Float
  , tsViewRows :: !Double
  , tsSelected :: !(Maybe FilePath)
  , tsCurrent :: !(Maybe FilePath)
  , tsHovered :: !Int
  , tsFocused :: !Bool
  , tsThumbHot :: !Bool
  }

treeSceneKey :: TreeScene -> Int
treeSceneKey sc =
  contentKeyOf
    [ keyPart (tsVersion sc)
    , keyPart (tsScroll sc)
    , keyPart (tsSelected sc)
    , keyPart (tsCurrent sc)
    , keyPart (tsHovered sc)
    , keyPart (tsFocused sc)
    , keyPart (tsThumbHot sc)
    ]

drawTree :: CustomDrawContext -> TreeScene -> Rect -> SmallArray DrawOp
drawTree cdc sc rect@(Rect x y w h) =
  smallArrayFromList (FillRect rect (tcPanel tc) : concatMap rowOps [first .. last'] ++ bar)
  where
    theme = cdcTheme cdc
    tc = treeColors theme
    fm = cdcFont cdc
    lineH = tsLineH sc
    rows = tsRows sc
    count = sizeofSmallArray rows
    first = max 0 (floor (tsScroll sc))
    last' = min (count - 1) (first + ceiling (h / lineH))
    yOff = realToFrac (fromIntegral first - tsScroll sc) * lineH
    rowY i = y + yOff + fromIntegral (i - first) * lineH
    textY ry = ry + (lineH - fmLineHeight fm) / 2
    font weight = TextFont 0 FontRegular weight FontStyleNormal DecorationNone False
    lane = if fromIntegral count > tsViewRows sc then treeBarW else 0

    rowOps i =
      let r = indexSmallArray rows i
          ry = rowY i
          indent = rowPad + fromIntegral (rowDepth r) * treeIndent
          selected = maybe False (equalFilePath (rowPath r)) (tsSelected sc)
          isCurrent = maybe False (equalFilePath (rowPath r)) (tsCurrent sc)
          rowRect = Rect x ry (w - lane) lineH
          backdrop
            | selected = [rowBand rowRect (if tsFocused sc then tcPicked tc else tcPickedAway tc)]
            | tsHovered sc == i = [rowBand rowRect (tcHover tc)]
            | otherwise = []
          spine = [FillRect (Rect (rule k) ry 1 lineH) (tcSpine tc) | k <- [0 .. rowDepth r - 1]]
          rule k = fromIntegral (round (x + rowPad + fromIntegral k * treeIndent + treeChevron / 2) :: Int)
          mark = [markOp rowRect (tcCurrent tc) | isCurrent]
          cy = ry + lineH / 2
          chevron
            | not (rowDir r) = []
            | otherwise =
                let cx = x + indent + treeChevron / 2
                 in [ if rowOpen r
                        then FillTriangle (cx - 5) (cy - 2.5) (cx + 5) (cy - 2.5) cx (cy + 3.5) (tcMuted tc)
                        else FillTriangle (cx - 2.5) (cy - 5) (cx - 2.5) (cy + 5) (cx + 3.5) cy (tcMuted tc)
                    ]
          icon
            | rowDir r = folderIcon (x + indent + treeChevron) cy (if rowOpen r then tcName tc else tcMuted tc)
            | otherwise = fileIcon (x + indent + treeChevron) cy (languageTint theme (rowPath r))
          tx = x + indent + treeChevron + rowIcon
          avail = w - (tx - x) - rowPad - lane
          (weight, color)
            | isCurrent = (WeightSemiBold, tcCurrent tc)
            | rowDir r = (WeightSemiBold, if rowOpen r then tcName tc else tcMuted tc)
            | otherwise = (WeightNormal, tcName tc)
       in backdrop ++ spine ++ mark ++ chevron ++ icon ++ [DrawTextStyled tx (textY ry) (font weight) (elide fm avail (rowName r)) color]

    bar
      | lane <= 0 = []
      | otherwise =
          let (thumbTop, thumbH) = thumbSpan (treeScroller rect count (tsViewRows sc)) (tsScroll sc)
           in [ FillRoundedRect
                  (Rect (x + w - treeBarW + 2) (y + thumbTop + 2) (treeBarW - 4) (thumbH - 4))
                  rounding
                  (if tsThumbHot sc then tcThumbHot tc else tcThumb tc)
              ]

elide :: FontMetrics -> Float -> Text -> Text
elide fm avail name
  | avail <= 0 = T.empty
  | full <= avail = name
  | otherwise = go (min (T.length name - 1) (max 1 (floor (avail / max 1 (full / fromIntegral (T.length name))))))
  where
    full = lineWidth fm name
    ellipsis = "\x2026"
    go n
      | n <= 0 = ellipsis
      | lineWidth fm (T.take n name <> ellipsis) <= avail = T.take n name <> ellipsis
      | otherwise = go (n - 1)
