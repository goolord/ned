-- | Fuzzy finder and live grep modal overlay (prompt, virtualized result list, and syntax-highlighted preview).
module Ned.View.Picker
  ( pickerOverlay
  ) where

import Control.Monad (unless, void, when)
import Data.ByteString (ByteString)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Primitive.SmallArray (SmallArray, indexSmallArray, sizeofSmallArray, smallArrayFromList)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import NanoUI
import qualified NanoUI.Adornment as A
import NanoUI.Input (foldInputKeys, inputKeysElem)
import qualified NanoUI.Shortcut as K
import NanoUI.Widgets.Custom (CustomWidgetSpec (..), DrawOp (..), customWidget, defaultCustomWidgetSpec)
import Ned.Editor (cellWidth)
import Ned.Highlight (TokenKind (..), langName, languageFor)
import Ned.Picker
import Ned.Text (clamp, showT)
import Ned.Theme
import Ned.View.Code
import Ned.Widget
import System.FilePath (takeFileName)

--------------------------------------------------------------------------------
-- Overlay layout
--------------------------------------------------------------------------------

pickerOverlay :: Float -> Float -> Maybe Picker -> NanoUI (Maybe Picker, Maybe Item)
pickerOverlay listSize previewSize mpk = do
  winW <- windowWidth
  winH <- windowHeight
  let whole v = fromIntegral (floor v :: Int)
      panelW = whole (max 500 (winW - 28))
      panelH = whole (max 320 (winH - 28))
  (dismissResp, out) <-
    styled modalSurface $
      modalPanelWith' (fixedWH panelW panelH . gap 0 . padAll 1) (constVar (isJust mpk)) $
        maybe (pure (Nothing, Nothing)) (pickerBody listSize previewSize (panelW - 2)) mpk
  let (kept, chosen) = fromMaybe (Nothing, Nothing) out
      left = if respClicked dismissResp then Nothing else kept
  when (isNothing left) (mapM_ (liftIO . closePicker) mpk)
  pure (left, chosen)

pickerBody :: Float -> Float -> Float -> Picker -> NanoUI (Maybe Picker, Maybe Item)
pickerBody listSize previewSize bodyW pk0 = do
  fm <- resolveFontUi listSize WeightNormal FontStyleNormal FontMono
  cellW <- cellWidth (lineWidthUi fm)
  pvFm <- resolveFontUi previewSize WeightNormal FontStyleNormal FontMono
  pvCellW <- cellWidth (lineWidthUi pvFm)
  let rowsW = fromIntegral (round (min (bodyW * 0.42) (60 * cellW)) :: Int)
      headH = fromIntegral (round (lineHeight fm + 10) :: Int)
  columnWith (tight . gap 0 . fillW . fillH) $ do
    (pk3, chosen, closed) <- rowWith (tight . gap 0 . fillW . grow) $ do
      (pk2, chosen, closed) <- columnWith (tight . gap 0 . fixedW rowsW . fillH) $ do
        inp <- askInput
        (resp, typed0) <- prompt listSize headH pk0
        holdFocus (respId resp)
        let scrollPreview = chorded inp 'u' || chorded inp 'd'
            typed = if scrollPreview then pkTyped pk0 else typed0
        when (scrollPreview && typed0 /= pkTyped pk0) requestFrame
        pk1 <- liftIO (restock pk0 typed (respSubmitted resp))
        liftIO (untilSettled pk1) >>= mapM_ wakeAfter
        separator
        rowsPane listSize fm cellW rowsW pk1
      separator
      pk3 <- liftIO (ensurePreview pk2) >>= \pkp ->
        columnWith (tight . gap 0 . grow . fillH) $ do
          previewHeading headH pkp
          separator
          previewBody previewSize pvFm pvCellW pkp
      pure (pk3, chosen, closed)
    separator
    pickerFooter pk3
    pure (if closed || isJust chosen then Nothing else Just pk3, chosen)

pickerFooter :: Picker -> NanoUI ()
pickerFooter pk =
  rowWith (padXY 10 4 . tight . fillW . gap 12 . itemsCenter) $ do
    let root = let n = takeFileName (pkRoot pk) in if null n then pkRoot pk else n
    labelWith (tight . fontMuted . fontSemiBold . fontSizeScale 0.8) (T.pack root)
    flex
    labelWith (tight . fontMuted . fontSizeScale 0.8) "\x2191/\x2193 Ctrl+N/P select   \x00B7   Ctrl+U/D preview   \x00B7   Enter open   \x00B7   Esc close"

prompt :: Float -> Float -> Picker -> NanoUI (Response, Text)
prompt size h pk = do
  cleared <- liftIO (newIORef False)
  let quiet t = subtle (buttonStyle (foreground (themeMuted t)) t)
      clearButton = buttonConfigured defaultButtonConfig {bcLayout = tight . fixedWH 20 20, bcAdornments = A.leading (A.iconSized 12 clearIcon)} ""
      clear = whenM (styled quiet clearButton) (liftIO (writeIORef cleared True))
  (resp, typed) <-
    styled modalInputStyle . withValue (pkTyped pk) $
      textInputConfigured'
        defaultTextInputConfig
          { ticPlaceholder = srcPrompt (pkSource pk)
          , ticLayout = fillW . fixedH h . fontSize size
          , ticAdornments =
              A.leading (A.iconSized 14 searchIcon)
                <> A.trailing (A.affix counted)
                <> (if T.null (pkTyped pk) then mempty else A.trailing (A.control clear))
          }
  wasCleared <- liftIO (readIORef cleared)
  pure (resp, if wasCleared then "" else typed)
  where
    counted
      | srcLive (pkSource pk) = showT (hitCount pk) <> pending
      | otherwise = showT (hitCount pk) <> "/" <> showT (pkTaken pk) <> pending
    pending = if pkDone pk && pkTyped pk == pkQuery pk then "" else "\x2026"

searchIcon, clearIcon :: Svg
searchIcon =
  icon
    "<svg viewBox='0 0 16 16' fill='none' stroke='currentColor' stroke-width='1.6' stroke-linecap='round'>\
    \<circle cx='6.5' cy='6.5' r='4.5'/><line x1='10' y1='10' x2='14' y2='14'/></svg>"
clearIcon =
  icon
    "<svg viewBox='0 0 16 16' fill='none' stroke='currentColor' stroke-width='1.6' stroke-linecap='round'>\
    \<line x1='4' y1='4' x2='12' y2='12'/><line x1='12' y1='4' x2='4' y2='12'/></svg>"

icon :: ByteString -> Svg
icon = either (error . ("Ned.View.Picker: an icon did not parse: " <>)) id . parseSvg

-- | Borderless scroll-container surface inside 'NodeModal' (which paints scroll wells with 'themePopup').
scrollSurface :: (Theme -> Color) -> NanoUI a -> NanoUI a
scrollSurface bg = styled (\t -> popupStyle (borderWidth 0 . cornerRadius 0 . background (bg t)) (windowStyle (borderWidth 0) t))

chorded :: Input -> Char -> Bool
chorded inp c = K.shortcutIn (K.ctrl <> K.key c) inp

--------------------------------------------------------------------------------
-- Result rows
--------------------------------------------------------------------------------

rowsPane :: Float -> FontMetrics -> Float -> Float -> Picker -> NanoUI (Picker, Maybe Item, Bool)
rowsPane size fm cellW rowsW pk0 = do
  inp <- askInput
  sid <- currentId
  closed <- takeEscape
  metrics0 <- getScrollMetrics sid
  let lineH = rowHeight fm
      count = hitCount pk0
      moved =
        foldInputKeys (\acc k -> acc + case k of KeyUp -> -1; KeyDown -> 1; _ -> 0) 0 (inputKeys inp)
          + fromEnum (chorded inp 'n')
          - fromEnum (chorded inp 'p')
      viewport = maybe (Rect 0 0 320 400) scrollViewport metrics0
      offset0 = maybe 0 (v2Y . scrollOffset) metrics0
      pointed = floor ((v2Y (inputMousePos inp) - rectY viewport + offset0) / lineH) :: Int
      onRow = rectContains viewport (inputMousePos inp) && pointed >= 0 && pointed < count
      pressed = onRow && pressedIn MouseLeft inp
      cursor = clamp 0 (max 0 (count - 1)) (if pressed then pointed else pkCursor pk0 + moved)
  setScrollStep sid (3 * lineH)
  when (pkToTop pk0) (scrollTo sid (V2 0 0) ScrollInstant)
  when (moved /= 0) (scrollRectIntoView sid (Rect 0 (fromIntegral cursor * lineH) 1 lineH) ScrollNearest ScrollInstant)
  offset <- maybe offset0 (v2Y . scrollOffset) <$> getScrollMetrics sid
  let hovered = if onRow then pointed else -1
      first = clamp 0 (max 0 (count - 1)) (floor (offset / lineH))
      last' = min (count - 1) (first + ceiling (rectH viewport / lineH))
      pk1 = pk0 {pkCursor = cursor, pkScroll = realToFrac (offset / lineH), pkHovered = hovered, pkToTop = False}
      -- Do not accept selection from stale rows left over from a previous live query.
      chosen = if (inputKeysElem KeyEnter (inputKeys inp) || pressed) && isNothing (pkStale pk0) then currentItem pk1 else Nothing
      emptyNote
        | Just msg <- pkFailed pk1 = msg
        | srcLive (pkSource pk1) && T.null (T.strip (pkQuery pk1)) = "Type to search."
        | pkTaken pk1 == 0 && not (pkDone pk1) = "Looking\x2026"
        | T.null (pkQuery pk1) = "Nothing here."
        | otherwise = "No match for " <> pkQuery pk1
  unless (pkDone pk1) (wakeAfter 0.03)
  shown <- liftIO (smallArrayFromList <$> traverse (visibleRow pk1) [first .. last'])
  let widest = foldl' (\m (PickRow item _) -> max m (T.length (rowLead item))) 0 shown
      pk2 = pk1 {pkNameCells = max (pkNameCells pk1) (min 36 widest)}
      scene =
        RowScene
          { rsRows = shown
          , rsFirst = first
          , rsFontSize = size
          , rsLineH = lineH
          , rsTextH = fmLineHeight fm
          , rsCellW = cellW
          , rsCursor = cursor
          , rsHovered = hovered
          , rsNameCells = pkNameCells pk2
          , rsMaxW = maybe (1 / 0) (rectW . scrollViewport) metrics0
          }
      key =
        contentKeyOf
          [ keyPart (pkQuery pk1), keyPart (pkTaken pk1), keyPart count, keyPart cursor, keyPart hovered
          , keyPart (pkNameCells pk2), keyPart first, keyPart last', keyPart (rsMaxW scene), keyPart size
          , keyPart cellW, keyPart lineH
          ]
      above = fromIntegral first * lineH
      inView = fromIntegral (max 0 (last' - first + 1)) * lineH
      below = fromIntegral (max 0 (count - last' - 1)) * lineH
  _ <-
    scrollSurface themeWindow . scrollWith (tight . gap 0 . fillH . fixedW rowsW) $
      if count <= 0
        then scope $ columnWith (padXY (rowMark + rowPad) 8 . tight . fillW) $
          void (richTextWith (fillW . fontMuted) [inlineText emptyNote])
        else scope $ do
          spacerH above
          _ <-
            customWidget
              defaultCustomWidgetSpec
                { widgetLayout = fillW . fixedH inView
                , widgetDraw = \cdc r -> drawRows cdc scene r
                , widgetContent = key
                , widgetCursor = Just (\_ _ _ -> UiCursorDefault)
                , widgetDamageSlop = 0
                , widgetTrackPointer = True
                }
          spacerH below
  pure (pk2, chosen, closed)
  where
    visibleRow pk i = case hitItem pk i of
      Nothing -> pure (PickRow (Item "" "" Nothing U.empty []) U.empty)
      Just item -> PickRow item <$> matchedChars pk item

data PickRow = PickRow !Item !(U.Vector Int)

data RowScene = RowScene
  { rsRows :: !(SmallArray PickRow)
  , rsFirst :: !Int
  , rsFontSize :: !Float
  , rsLineH :: !Float
  , rsTextH :: !Float
  , rsCellW :: !Float
  , rsCursor :: !Int
  , rsHovered :: !Int
  , rsNameCells :: !Int
  , rsMaxW :: !Float
  }

-- | Draw visible result rows one glyph per op so highlights stay pixel-aligned across frames.
drawRows :: CustomDrawContext -> RowScene -> Rect -> SmallArray DrawOp
drawRows cdc sc rect@(Rect x y w _) =
  smallArrayFromList (FillRect rect (tcPanel tc) : concatMap rowOps [0 .. sizeofSmallArray (rsRows sc) - 1])
  where
    theme = cdcTheme cdc
    tc = treeColors theme
    lineH = rsLineH sc
    cellW = rsCellW sc
    roomW = min w (rsMaxW sc)
    rowFont = codeFont (rsFontSize sc) TokPlain

    rowOps j =
      let PickRow item pos = indexSmallArray (rsRows sc) j
          i = rsFirst sc + j
          ry = y + fromIntegral j * lineH
          rowRect = Rect x ry roomW lineH
          picked = i == rsCursor sc
          backdrop
            | picked = [rowBand rowRect (tcPicked tc)]
            | i == rsHovered sc = [rowBand rowRect (tcHover tc)]
            | otherwise = []
          mark = [markOp rowRect (tcCurrent tc) | picked]
          ix = x + rowMark + rowPad
          tx = ix + rowIcon
          ty = ry + (lineH - rsTextH sc) / 2
          cells = max 0 (floor ((roomW - (tx - x) - rowPad - 4) / cellW))
          hitRow = isJust (itemLine item)
          name = rowLead item
          base = T.length (itemText item) - T.length name
          folder = rowTrail item
          folderCell = max (rsNameCells sc + 3) (T.length name + 3)
          nameShown = clipEnd cells name
          (folderShown, dropped)
            | hitRow = (clipEnd (cells - folderCell) folder, 0)
            | otherwise = clipFront (cells - folderCell) folder
          matched k = U.elem k pos
          nameColor k
            | hitRow = tcMuted tc
            | matched (base + k) = themeYellow theme
            | otherwise = tcName tc
          folderColor k
            | matched (k + dropped) = themeYellow theme
            | hitRow = tcName tc
            | otherwise = tcMuted tc
          glyphs cell0 txt colorOf =
            [ DrawTextStyled (tx + fromIntegral (cell0 + c) * cellW) ty rowFont (T.singleton ch) (colorOf c)
            | (c, ch) <- zip [0 :: Int ..] (T.unpack txt)
            , ch /= ' '
            ]
       in backdrop
            ++ mark
            ++ fileIcon ix (ry + lineH / 2) (languageTint theme (itemPath item))
            ++ glyphs 0 nameShown nameColor
            ++ glyphs folderCell folderShown folderColor

rowLead, rowTrail :: Item -> Text
rowLead item = case itemLine item of
  Nothing -> snd (T.breakOnEnd "/" (itemText item))
  Just ln -> T.pack (takeFileName (itemPath item)) <> ":" <> showT (ln + 1)
rowTrail item = case itemLine item of
  Nothing -> T.dropEnd 1 (fst (T.breakOnEnd "/" (itemText item)))
  Just _ -> itemText item

clipEnd :: Int -> Text -> Text
clipEnd cells txt
  | cells <= 0 = ""
  | T.length txt <= cells = txt
  | cells <= 1 = "\x2026"
  | otherwise = T.take (cells - 1) txt <> "\x2026"

clipFront :: Int -> Text -> (Text, Int)
clipFront cells txt
  | cells <= 0 = ("", 0)
  | T.length txt <= cells = (txt, 0)
  | cells <= 1 = ("\x2026", T.length txt)
  | otherwise = ("\x2026" <> T.takeEnd (cells - 1) txt, T.length txt - (cells - 1) - 1)

--------------------------------------------------------------------------------
-- Preview pane
--------------------------------------------------------------------------------

previewHeading :: Float -> Picker -> NanoUI ()
previewHeading h pk =
  rowWith (padXY rowPad 0 . tight . fillW . fixedH h . gap 12 . itemsCenter) $ case currentItem pk of
    Nothing -> labelWith (tight . fontMuted) " "
    Just item -> do
      let (folder, name) = T.breakOnEnd "/" (relative (pkRoot pk) (itemPath item))
          pv = pkPreview pk
          n = V.length (pvWhole pv)
          lines'
            | pvMore pv = "More than " <> showT n <> " lines"
            | n == 1 = "1 line"
            | otherwise = showT n <> " lines"
      rowWith (fillW . minW 0 . tight . gap 0 . itemsCenter) $ do
        unless (T.null folder) $ labelWith (maxW 240 . singleLine . ellipsisStart . tight . fontMuted) folder
        labelWith (fillW . minW 0 . singleLine . ellipsisEnd . tight . fontSemiBold) name
      when (T.null (pvNote pv) && pvOf pv == Just (itemPath item)) $ do
        labelWith (tight . fontMuted . fontTabular) lines'
        labelWith (tight . fontMuted) (langName (languageFor (itemPath item)))

previewBody :: Float -> FontMetrics -> Float -> Picker -> NanoUI Picker
previewBody size fm cellW pk0
  | not (T.null (pvNote pv)) = scope $ do
      columnWith (padXY 12 10 . tight . grow . fillH) $
        void (richTextWith (fillW . fontMuted) [inlineText (pvNote pv)])
      pure pk0
  | otherwise = scope $ do
      inp <- askInput
      sid <- currentId
      metrics <- getScrollMetrics sid
      let lineH = lineHeight fm
          topPad = 4
          lns = pvLines pv
          count = sizeofSmallArray lns
          digits = max 2 (length (show (max 1 (pvFirst pv + count))))
          gutterW = fromIntegral (digits + 2) * cellW
          Rect _ _ viewW viewH = maybe (Rect 0 0 400 400) scrollViewport metrics
          contentW = max viewW (gutterW + fromIntegral (pvWidest pv) * cellW + rowPad + 6)
          contentH = max viewH (topPad + fromIntegral count * lineH + topPad)
          hitAt = case pvHit pv of
            Just ln | ln - pvFirst pv >= 0, ln - pvFirst pv < count -> Just (ln - pvFirst pv)
            _ -> Nothing
          openY = maybe 0 (\i -> max 0 (topPad + (fromIntegral i - viewH / lineH / 3) * lineH)) hitAt
          openX = case hitAt of
            Just i
              | PreviewLine _ _ ((a, b) : _) <- indexSmallArray lns i
              , gutterW + fromIntegral b * cellW > viewW ->
                  max 0 (fromIntegral a * cellW - (viewW - gutterW) / 3)
            _ -> 0
      when (pvScroll pv < 0) (setScrollOffset sid (V2 openX openY))
      when (chorded inp 'd') (scrollPages sid (V2 0 0.5) ScrollInstant)
      when (chorded inp 'u') (scrollPages sid (V2 0 (-0.5)) ScrollInstant)
      setScrollStep sid (3 * lineH)
      offX <- maybe 0 (v2X . scrollOffset) <$> getScrollMetrics sid
      boldRuns <- boldMatchesGrid size cellW
      let scene =
            CodeScene
              { csPreview = pv
              , csFontSize = size
              , csLineH = lineH
              , csCellW = cellW
              , csBoldRuns = boldRuns
              , csGutterW = gutterW
              , csScrollX = clamp 0 (max 0 (contentW - viewW)) offX
              , csViewW = viewW
              }
      _ <-
        scrollSurface (const colBackground) . scroll2DWith (tight . gap 0 . grow . fillH) $
          customWidget
            defaultCustomWidgetSpec
              { widgetLayout = fixedWH contentW contentH
              , widgetDraw = \_ r -> drawCode scene r
              , widgetContent = contentKeyOf [keyPart (pvVersion pv), keyPart (csScrollX scene), keyPart viewW, keyPart size, keyPart cellW, keyPart lineH]
              , widgetCursor = Just (\_ _ _ -> UiCursorDefault)
              , widgetDamageSlop = 0
              }
      pure pk0 {pkPreview = pv {pvScroll = 0}}
  where
    pv = pkPreview pk0

data CodeScene = CodeScene
  { csPreview :: !Preview
  , csFontSize :: !Float
  , csLineH :: !Float
  , csCellW :: !Float
  , csBoldRuns :: !Bool
  , csGutterW :: !Float
  , csScrollX :: !Float
  , csViewW :: !Float
  }

drawCode :: CodeScene -> Rect -> SmallArray DrawOp
drawCode sc rect@(Rect x y w h) =
  smallArrayFromList (FillRect rect colBackground : concatMap lineOps [0 .. count - 1] ++ gutter)
  where
    pv = csPreview sc
    count = sizeofSmallArray (pvLines pv)
    lineH = csLineH sc
    topPad = 4
    lineY i = y + topPad + fromIntegral i * lineH
    gx = x + csScrollX sc
    firstCell = max 0 (floor (csScrollX sc / csCellW sc) - 1)
    textGrid = Grid (x + csGutterW sc + 6) (csCellW sc) (csFontSize sc) firstCell (firstCell + ceiling (csViewW sc / csCellW sc) + 2) (csBoldRuns sc)
    isHit i = pvHit pv == Just (pvFirst pv + i)

    lineOps i =
      let PreviewLine txt spans found = indexSmallArray (pvLines pv) i
       in [FillRect (Rect x (lineY i) w lineH) colCurrentLine | isHit i]
            ++ concat [cellBand textGrid (lineY i) lineH colFindMatch a b | (a, b) <- found]
            ++ codeOps textGrid (lineY i) txt spans

    gutter =
      FillRect (Rect gx y (csGutterW sc) h) colGutter
        : FillRect (Rect (gx + csGutterW sc - 1) y 1 h) colGutterRule
        : [FillRect (Rect gx (lineY i) (csGutterW sc - 1) lineH) colCurrentLine | i <- [0 .. count - 1], isHit i]
          ++ [lineNumber textGrid (gx + csGutterW sc) (lineY i) (isHit i) (pvFirst pv + i) | i <- [0 .. count - 1]]
