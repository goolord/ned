-- | The file tree's panel, and the draw ops of the rows on screen.
--
-- The panel is the root's name over one custom nano-ui widget that holds every
-- row and scrolls itself, which is why a tree of ten thousand files draws the
-- twenty that are on screen and no others. The bar that resizes the panel is
-- the pane grid's, in "Ned.View"; this is only what the pane holds.
--
-- Nothing here reads input or keeps state. What a frame of the tree works out
-- is "Ned.FileTree"'s, and what it hands back, together with the tree itself,
-- is gathered into a 'TreeScene'; 'treeSceneKey' is a number over the same
-- values, so a frame whose rows have not changed builds no ops. How far apart
-- any of it sits is "Ned.FileTree"'s to say, and what colour it is
-- "Ned.Theme"'s.
module Ned.View.Tree
  ( fileTreePanel
  ) where

import Control.Monad (when)
import Data.Maybe (fromMaybe)
import Data.Primitive.SmallArray (SmallArray, indexSmallArray, sizeofSmallArray, smallArrayFromList)
import Data.Text (Text)
import qualified Data.Text as T
-- 'Row' here is a row of the tree, not nano-ui's layout direction.
import NanoUI hiding (Row)
import NanoUI.Monad (nextId)
import NanoUI.Widgets.Custom (CustomWidgetSpec (..), DrawOp (..), customWidgetWithId, defaultCustomWidgetSpec)
import Ned.Editor.Vim (Request)
import Ned.FileTree
import Ned.Theme (TreeColors (..), languageTint, treeColors)
import Ned.Widget
import System.FilePath (equalFilePath)

--------------------------------------------------------------------------------
-- The file tree
--------------------------------------------------------------------------------

-- | The panel: the root's name, the rows, and nothing else. Pass the tree and
-- keep the result; the response is for hanging a context menu on, and the path
-- is a file the rows were asked to open.
--
-- It takes the keyboard when @wantFocus@ is set, which the application does
-- while the tree is the thing last clicked on, and answers vim's keys as well
-- as the arrows when @vim@ is. The bar that resizes the panel
-- is the pane grid's, above; this is only what the pane holds. @header@
-- lays out the header row, like 'rowWith': the pane grid's 'paneDragHandle',
-- so that a hold on the root's name drags the pane.
fileTreePanel ::
  ((Layout -> Layout) -> NanoUI () -> NanoUI ()) ->
  Bool ->
  Bool ->
  Maybe FilePath ->
  FileTree ->
  NanoUI (Response, FileTree, Maybe FilePath, [Request])
fileTreePanel header vim wantFocus current ft0 =
  columnWith (tight . gap 0 . fillW . fillH) $ do
    -- The padding goes on last: 'tight' before it would take it off again,
    -- and the name is meant to start where the rows' own names do. It is
    -- set at full strength and semibold: it names the thing the panel is
    -- about, and muted grey had it reading as a row that could not be
    -- clicked.
    header (padXY treeHeaderPad 6 . tight . fillW . gap 4 . itemsCenter) $
      labelWith (fillW . singleLine . ellipsisEnd . tight . fontSemiBold) (rootName ft0)
    separator
    treeRows vim wantFocus current ft0

-- | The rows, in one widget that scrolls itself.
treeRows :: Bool -> Bool -> Maybe FilePath -> FileTree -> NanoUI (Response, FileTree, Maybe FilePath, [Request])
treeRows vim wantFocus current ft0 = do
  wid <- nextId
  lineH <- rowHeight <$> uiFontMetrics
  rect <- fromMaybe (Rect 0 0 defaultTreeWidth 600) <$> lastRect wid

  -- The tree keeps the keyboard for as long as it is the thing being used, as
  -- the editor does with its own.
  when wantFocus (holdFocus wid)

  tf <- treeFrame vim wantFocus rect lineH ft0
  -- The window hands over typed text only while a widget asks for it, and
  -- vim's keys come to the tree as typed text.
  when vim $ do
    let Rect x y _ _ = rect
    _ <- useInputMethod wid InputNormal (Rect x y 1 lineH)
    pure ()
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
        , -- Every row is this one widget, so a pointer moving from one row
          -- to the next would otherwise ask for no frame, and the row drawn
          -- under it would stay where it was until something else wanted
          -- one. The hovered row is in the key, so a move within a row
          -- repaints nothing.
          widgetTrackPointer = True
        }
  pure (resp, ft1, tfOpened tf, tfRequest tf)

-- | Everything the tree's drawing reads.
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

-- | A number that changes when what the tree draws does. The version stands
-- for the rows, which are worked out only when they change.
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

-- | The draw ops of the rows on screen, and of the scrollbar over them when
-- there is more than the view holds.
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
    -- The lane the scrollbar has, which is nothing until there is more to
    -- show than the view holds.
    lane = if fromIntegral count > tsViewRows sc then treeBarW else 0
    -- A row's own colours are in 'TreeColors'; the tint on a file's page is
    -- the family of language it would open as.
    rowOps i =
      let r = indexSmallArray rows i
          ry = rowY i
          indent = rowPad + fromIntegral (rowDepth r) * treeIndent
          selected = maybe False (equalFilePath (rowPath r)) (tsSelected sc)
          -- The file the editor has, which is a path the application made and
          -- not one of ours, so it is matched the way the platform would.
          isCurrent = maybe False (equalFilePath (rowPath r)) (tsCurrent sc)
          rowRect = Rect x ry (w - lane) lineH
          backdrop
            | selected = [rowBand rowRect (if tsFocused sc then tcPicked tc else tcPickedAway tc)]
            | tsHovered sc == i = [rowBand rowRect (tcHover tc)]
            | otherwise = []
          -- One rule for each folder this row sits inside, down the middle of
          -- that folder's own chevron. This is what makes the rows a tree
          -- rather than a list of names: at the top level there is one root
          -- and so no rule at all.
          spine =
            [ FillRect (Rect (rule k) ry 1 lineH) (tcSpine tc)
            | k <- [0 .. rowDepth r - 1]
            ]
          rule k = fromIntegral (round (x + rowPad + fromIntegral k * treeIndent + treeChevron / 2) :: Int)
          mark = [markOp rowRect (tcCurrent tc) | isCurrent]
          -- A folder has a chevron pointing along or down; a file has none.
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

-- | A name cut to fit, with an ellipsis where it was cut.
elide :: FontMetrics -> Float -> Text -> Text
elide fm avail name
  | avail <= 0 = T.empty
  | full <= avail = name
  | otherwise = go (min (T.length name - 1) (max 1 (floor (avail / max 1 (full / fromIntegral (T.length name))))))
  where
    full = lineWidth fm name
    ellipsis = T.singleton '\x2026'
    go n
      | n <= 0 = ellipsis
      | lineWidth fm (T.take n name <> ellipsis) <= avail = T.take n name <> ellipsis
      | otherwise = go (n - 1)
