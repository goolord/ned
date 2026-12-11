-- | File tree panel widget and virtualized row rendering.
module Ned.View.Tree
  ( fileTreePanel
  ) where

import Control.Monad (void, when)
import Control.Monad.ST (runST)
import Data.ByteString (ByteString)
import Data.Char (chr, ord)
import Data.Primitive.PrimArray (PrimArray, indexPrimArray, newPrimArray, sizeofPrimArray, unsafeFreezePrimArray, writePrimArray)
import Data.Primitive.SmallArray (SmallArray, indexSmallArray, sizeofSmallArray)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Foreign as TF
import qualified Data.Text.Unsafe as TU
import NanoUI hiding (Row)
import NanoUI.Monad (nextId)
import qualified NanoUI.Shortcut as K
import NanoUI.Widgets.Custom (CustomWidgetSpec (..), DrawOp (..), customWidgetWithId, defaultCustomWidgetSpec)
import Ned.App.Commands (chordOpenWorkspace)
import Ned.Editor.Vim (Request)
import Ned.FileTree
import Ned.Theme (TreeColors (..), ghostButtonStyle, tintColor, treeColors)
import Ned.Widget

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
        tooltip resp ("Open Workspace\x2026 (" <> K.shortcutLabel chordOpenWorkspace <> ")")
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
  fm <- uiFontMetrics
  let lineH = rowHeight fm

  when wantFocus (holdFocus wid)
  tf <- treeFrame vim wantFocus rect lineH ft0
  -- Request text input when Vim keys are active so typed characters reach the tree.
  when vim (void (useInputMethod wid InputNormal (Rect (rectX rect) (rectY rect) 1 lineH)))
  let ft1 = tfTree tf
      rows1 = ftRows ft1
      ver1 = ftVersion ft1
      fmH = fmLineHeight fm
      (wVer, wH, cachedEllW, cachedAscii, cachedW) = ftRowMetrics ft1
      cacheValid =
        wVer == ver1
          && wH == fmH
          && sizeofPrimArray cachedW == sizeofSmallArray rows1
          && sizeofPrimArray cachedAscii == 128
          && cachedEllW == lineWidth fm "\x2026"
          && indexPrimArray cachedAscii (ord 'M') == lineWidth fm "M"
      (!ellW, !asciiAdv, !rowWidths)
        | cacheValid = (cachedEllW, cachedAscii, cachedW)
        | otherwise = measureRowMetrics fm rows1
      ft2 = if cacheValid then ft1 else ft1 {ftRowMetrics = (ver1, fmH, ellW, asciiAdv, rowWidths)}
      scene =
        TreeScene
          { tsRows = rows1
          , tsEllipsisW = ellW
          , tsAsciiAdv = asciiAdv
          , tsRowWidths = rowWidths
          , tsVersion = ver1
          , tsScroll = ftScroll ft2
          , tsLineH = lineH
          , tsViewRows = tfViewRows tf
          , tsSelected = ftSelected ft2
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
  when (saMoving (ftSmooth ft2)) (keepAnimating resp)
  pure (resp, ft2, tfOpened tf, tfRequest tf)

measureRowMetrics :: FontMetrics -> SmallArray Row -> (Float, PrimArray Float, PrimArray Float)
measureRowMetrics fm rows = (ellW, asciiAdv, widths)
  where
    !ellW = lineWidth fm "\x2026"
    !asciiAdv = runST $ do
      arr <- newPrimArray 128
      let go !c
            | c >= 128 = unsafeFreezePrimArray arr
            | otherwise = writePrimArray arr c (lineWidth fm (T.singleton (chr c))) >> go (c + 1)
      go 0
    !widths = runST $ do
      let !n = sizeofSmallArray rows
      arr <- newPrimArray n
      let go !i
            | i >= n = unsafeFreezePrimArray arr
            | otherwise = do
                writePrimArray arr i (lineWidth fm (rowName (indexSmallArray rows i)))
                go (i + 1)
      go 0

data TreeScene = TreeScene
  { tsRows :: !(SmallArray Row)
  , tsEllipsisW :: !Float
  , tsAsciiAdv :: !(PrimArray Float)
  , tsRowWidths :: !(PrimArray Float)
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
    , keyPart (tsLineH sc)
    , keyPart (tsEllipsisW sc)
    , keyPart (tsSelected sc)
    , keyPart (tsCurrent sc)
    , keyPart (tsHovered sc)
    , keyPart (tsFocused sc)
    , keyPart (tsThumbHot sc)
    ]

drawTree :: CustomDrawContext -> TreeScene -> Rect -> SmallArray DrawOp
drawTree cdc sc rect@(Rect x y w h) = runST $ do
  let !visCount = max 0 (last' - first + 1)
  buf <- newOpBuf (2 + visCount * 8)
  pushOp buf (FillRect rect (tcPanel tc))
  let go !i
        | i > last' = pure ()
        | otherwise = do
            let r = indexSmallArray rows i
                !ry = rowY i
                !depth = rowDepth r
                !indent = rowPad + fromIntegral depth * treeIndent
                !selected = maybe False (== rowKey r) selKey
                !isCurrent = maybe False (== rowKey r) curKey
                rowRect = Rect x ry (w - lane) lineH
            if selected
              then pushOp buf (rowBand rowRect (if tsFocused sc then tcPicked tc else tcPickedAway tc))
              else when (tsHovered sc == i) $ pushOp buf (rowBand rowRect (tcHover tc))
            let emitSpines !k
                  | k >= depth = pure ()
                  | otherwise = do
                      pushOp buf (FillRect (Rect (rule k) ry 1 lineH) (tcSpine tc))
                      emitSpines (k + 1)
            emitSpines 0
            when isCurrent $ pushOp buf (markOp rowRect (tcCurrent tc))
            let !cy = ry + lineH / 2
            if rowDir r
              then do
                emitChevron buf (x + indent + treeChevron / 2) cy (rowOpen r) (tcMuted tc)
                emitFolderIcon buf (x + indent + treeChevron) cy (if rowOpen r then tcName tc else tcMuted tc)
              else emitFileIcon buf (x + indent + treeChevron) cy (tintColor theme (rowTint r))
            let !tx = x + indent + treeChevron + rowIcon
                !avail = w - (tx - x) - rowPad - lane
                (!fnt, !color)
                  | isCurrent = (rowFontBold, tcCurrent tc)
                  | rowDir r = (rowFontBold, if rowOpen r then tcName tc else tcMuted tc)
                  | otherwise = (rowFontNormal, tcName tc)
                !fullW = if i < sizeofPrimArray rowWs then indexPrimArray rowWs i else lineWidth fm (rowName r)
                labelTxt = if avail <= 0 then T.empty else if fullW <= avail then rowName r else elideFast fm (tsEllipsisW sc) (tsAsciiAdv sc) avail fullW (rowName r)
            pushOp buf (DrawTextStyled tx (textY ry) fnt labelTxt color)
            go (i + 1)
  go first
  when (lane > 0) $ do
    let (thumbTop, thumbH) = thumbSpan (treeScroller rect count (tsViewRows sc)) (tsScroll sc)
    pushOp buf $
      FillRoundedRect
        (Rect (x + w - treeBarW + 2) (y + thumbTop + 2) (treeBarW - 4) (thumbH - 4))
        rounding
        (if tsThumbHot sc then tcThumbHot tc else tcThumb tc)
  freezeOpBuf buf
  where
    theme = cdcTheme cdc
    tc = treeColors theme
    fm = cdcFont cdc
    !lineH = tsLineH sc
    rows = tsRows sc
    rowWs = tsRowWidths sc
    !count = sizeofSmallArray rows
    !first = max 0 (floor (tsScroll sc))
    !last' = min (count - 1) (first + ceiling (h / lineH))
    !yOff = realToFrac (fromIntegral first - tsScroll sc) * lineH
    rowY i = y + yOff + fromIntegral (i - first) * lineH
    textY ry = ry + (lineH - fmLineHeight fm) / 2
    rowFontNormal = TextFont 0 FontRegular WeightNormal FontStyleNormal DecorationNone False
    rowFontBold = TextFont 0 FontRegular WeightSemiBold FontStyleNormal DecorationNone False
    !lane = if fromIntegral count > tsViewRows sc then treeBarW else 0
    !selKey = pathKey <$> tsSelected sc
    !curKey = pathKey <$> tsCurrent sc
    rule k = fromIntegral (round (x + rowPad + fromIntegral k * treeIndent + treeChevron / 2) :: Int)

-- | Fast single-pass elision using precomputed ASCII glyph advances when the
-- filename is ASCII, falling back to 'lineWidth' for non-ASCII names.
elideFast :: FontMetrics -> Float -> PrimArray Float -> Float -> Float -> Text -> Text
elideFast fm !ellW asciiAdv !avail !full name
  | avail <= 0 = T.empty
  | full <= avail = name
  | avail <= ellW = ellipsis
  | sizeofPrimArray asciiAdv == 128 && T.isAscii name =
      let !limit = avail - ellW
          !byteLen = TF.lengthWord8 name
          scan !acc !chars !off
            | off >= byteLen = chars
            | otherwise =
                let !(TU.Iter c step) = TU.iter name off
                    !w = indexPrimArray asciiAdv (ord c)
                 in if acc + w > limit then chars else scan (acc + w) (chars + 1) (off + step)
          !fit = scan 0 0 0
       in if fit <= 0 then ellipsis else T.take fit name <> ellipsis
  | otherwise = go (min (T.length name - 1) (max 1 (floor (avail / max 1 (full / fromIntegral (T.length name))))))
  where
    ellipsis = "\x2026"
    go n
      | n <= 0 = ellipsis
      | lineWidth fm (T.take n name <> ellipsis) <= avail = T.take n name <> ellipsis
      | otherwise = go (n - 1)
