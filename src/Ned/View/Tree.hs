-- | File tree panel widget and virtualized row rendering.
module Ned.View.Tree
  ( fileTreePanel
  ) where

import Control.Monad (void, when)
import Data.ByteString (ByteString)
import Data.Primitive.SmallArray (SmallArray, indexSmallArray, sizeofSmallArray, smallArrayFromList)
import Data.Text (Text)
import qualified Data.Text as T
import NanoUI hiding (Row)
import NanoUI.Monad (nextId)
import NanoUI.Widgets.Custom (CustomWidgetSpec (..), DrawOp (..), customWidgetWithId, defaultCustomWidgetSpec)
import Ned.Editor.Vim (Request)
import Ned.FileTree
import Ned.Theme (TreeColors (..), ghostButtonStyle, languageTint, treeColors)
import Ned.Widget
import System.FilePath (equalFilePath)

fileTreePanel ::
  ((Layout -> Layout) -> NanoUI Bool -> NanoUI Bool) ->
  Rect ->
  Bool ->
  Bool ->
  Maybe FilePath ->
  FileTree ->
  NanoUI (Response, FileTree, Maybe FilePath, [Request], Bool)
fileTreePanel header treeRect vim wantFocus current ft0 =
  columnWith (tight . gap 0 . fillW . fillH) $ do
    -- Fixed 33 px height puts the tree header separator at y=65, flush with the 34 px TabContained bottom rule.
    switchClicked <-
      header (padLRTB 12 6 0 0 . tight . fillW . fixedH 33 . gap 6 . itemsCenter) $ do
        theme <- uiTheme
        when wantFocus $ box (fixedWH 2 14) (themeLink theme)
        labelWith (fillW . minW 0 . singleLine . ellipsisEnd . tight . fontSemiBold . fontSizeScale 0.92) (rootName ft0)
        let fg = themeMuted theme
        resp <-
          styled (ghostButtonStyle fg) $
            buttonContentWith' (tight . fixedWH 22 22 . alignCenter . alignMiddle) $
              svgIconWith (fixedWH 12 12 . fontColor fg) switchWorkspaceIcon
        tooltip resp "Open Workspace\x2026 (Ctrl+Shift+W)"
        pure (respClicked resp)
    separator
    let rowsRect = Rect (rectX treeRect) (rectY treeRect + 34) (rectW treeRect) (max 1 (rectH treeRect - 34))
    (resp, ft1, opened, asked) <- treeRows rowsRect vim wantFocus current ft0
    pure (resp, ft1, opened, asked, switchClicked)

switchWorkspaceIcon :: Svg
switchWorkspaceIcon =
  either (error . ("Ned.View.Tree: icon did not parse: " <>)) id $
    parseSvg
      ( "<svg viewBox='0 0 16 16' fill='none' stroke='currentColor' stroke-width='1.5' stroke-linecap='round' stroke-linejoin='round'>\
        \<polyline points='4.5,6.2 8,2.8 11.5,6.2'/><polyline points='4.5,9.8 8,13.2 11.5,9.8'/></svg>" ::
          ByteString
      )

treeRows :: Rect -> Bool -> Bool -> Maybe FilePath -> FileTree -> NanoUI (Response, FileTree, Maybe FilePath, [Request])
treeRows rect vim wantFocus current ft0 = do
  wid <- nextId
  lineH <- rowHeight <$> uiFontMetrics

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
            | otherwise = chevronOps (x + indent + treeChevron / 2) cy (rowOpen r) (tcMuted tc)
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
