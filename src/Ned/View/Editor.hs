-- | Editor custom widgets (gutter, text area, vertical/horizontal scrollbars) and draw ops.
module Ned.View.Editor
  ( editorView
  ) where

import Control.Monad (forM_, unless, when)
import Control.Monad.ST (runST)
import Data.Bits (xor)
import qualified Data.IntMap.Strict as IM
import Data.Maybe (fromMaybe)
import Data.Primitive.SmallArray (SmallArray, indexSmallArray, sizeofSmallArray)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import NanoUI
import NanoUI.Backend (FontMetrics (..), onGrid)
import NanoUI.Monad (nextId)
import NanoUI.Widgets.Custom (CustomWidgetSpec (..), DrawOp (..), KeyClaim (..), customWidgetWithId, defaultCustomWidgetSpec)
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import Ned.Complete (Candidate (..), Completion (..), Contextual, Source, matchSpan, menuLimit)
import Ned.Editor
import Ned.Editor.Geometry
import Ned.Editor.Types (CachedRow (..))
import Ned.Highlight
import Ned.Text (cellOfCol, clamp, tabWidth)
import Ned.Theme
import Ned.View.Code
import Ned.Widget (SmoothAxis (..), copyOpArray, freezeOpBuf, newOpBuf, pushOp, thumbSpan)

-- | Render the editor as four custom widgets (so cursor shape updates per region),
-- returning its response, updated state, and caret rectangle for popups/IME.
editorView :: Rect -> Int -> Bool -> Bool -> (B.Matching, Text) -> [(Int, Int, Int)] -> Contextual -> Source -> Editor -> NanoUI (Response, Editor, Rect)
editorView rect textKey activePane wantFocus (matching, marks) diagnostics contextual others ed0 = do
  widGutter <- nextId
  wid <- nextId
  widBar <- nextId
  widHBar <- nextId
  fm <- resolveFontUi (edFontSize ed0) WeightNormal FontStyleNormal FontMono
  cellW <- cellWidth (lineWidthUi fm)

  when wantFocus (holdFocus wid)

  fr <- editorFrame wantFocus contextual others rect cellW fm ed0
  let ed1 = efEditor fr
      g = efGeometry fr
  boldRuns <- boldMatchesGrid (edFontSize ed1) cellW
  let firstLn = floor (edScrollY ed1) :: Int
      lastLn = min (B.lineCount (edBuffer ed1) - 1) (firstLn + ceiling (max 1 (rectH rect - scrollBarH) / gLineH g))
      snap = fmSnapScale fm
      ox = onGrid snap (rectX rect + gGutterW g)
      oy = onGrid snap (rectY rect)
      textX = ox + textPad - edScrollX ed1
      yOff = realToFrac (fromIntegral firstLn - edScrollY ed1) * gLineH g
      firstCell = max 0 (floor (edScrollX ed1 / cellW) - 1) :: Int
      rowCache'@(_, _, rowMap) =
        lexVisibleRows
          (edRowCache ed1)
          (edBuffer ed1)
          (edLang ed1)
          (efLexStart fr)
          firstLn
          lastLn
          textX
          (oy + yOff)
          (gLineH g)
          cellW
          (edFontSize ed1)
          boldRuns
          (firstCell == 0)
  _ <- useInputMethod wid InputNormal (caretRect g rect ed1)
  let scene =
        EditorScene
          { esKey = textKey
          , esActivePane = activePane
          , esBuffer = edBuffer ed1
          , esLang = edLang ed1
          , esLexStart = efLexStart fr
          , esRowMap = rowMap
          , esBoldRuns = boldRuns
          , esScrollY = edScrollY ed1
          , esScrollX = edScrollX ed1
          , esFontSize = edFontSize ed1
          , esGeometry = g
          , esCaretOn = efCaretOn fr
          , esFind = marks
          , esMatching = matching
          , esDiagnostics = diagnostics
          , esThumbHot = efThumbHot fr
          , esThumbXHot = efThumbXHot fr
          , esWhitespace = edShowWhitespace ed1
          , esBlock = efBlock fr
          , esMenu = edCompletion ed1
          }
      part which cursor layout =
        defaultCustomWidgetSpec
          { widgetLayout = layout
          , widgetDraw = \_ r -> drawEditor which scene r
          , widgetContent = editorSceneKey which scene
          , widgetCursor = Just (\_ _ _ -> cursor)
          , widgetDamageSlop = 0
          }
  resp <- columnWith (grow . gap 0 . padAll 0) $ do
    respRow <- rowWith (grow . gap 0 . padAll 0) $ do
      (respGutter, ()) <- customWidgetWithId widGutter (part PartGutter UiCursorDefault (fillH . fixedW (gGutterW g)))
      (respText, ()) <- customWidgetWithId wid (part PartText UiCursorText grow) {widgetFocusable = True, widgetKeys = KeysType}
      when (saMoving (edSmoothY ed1) || saMoving (edSmoothX ed1)) (keepAnimating respText)
      _ <- customWidgetWithId widBar (part PartBar UiCursorDefault (fillH . fixedW scrollBarW))
      pure (respGutter <> respText)
    (respHBar, ()) <- customWidgetWithId widHBar (part PartHBar UiCursorDefault (fillW . fixedH scrollBarH))
    pure (respRow <> respHBar)
  pure (resp, ed1 {edRowCache = rowCache'}, caretRect g rect ed1)

-- | Cache lexed lines, pre-split token runs, and pre-built line DrawOps for
-- @[firstLn .. lastLn]@, reusing any line whose entry lexer state matches.
lexVisibleRows ::
  (Int, Text, IM.IntMap CachedRow) ->
  Buffer ->
  Lang ->
  LexState ->
  Int ->
  Int ->
  Float ->
  Float ->
  Float ->
  Float ->
  Float ->
  Bool ->
  Bool ->
  (Int, Text, IM.IntMap CachedRow)
lexVisibleRows (cVer, cLang, cMap0) buf lang lexStart firstLn lastLn !textX !baseY !lineH !cellW !fs !boldRuns !cacheOps =
  let ver = B.bufVersion buf
      lname = langName lang
      base = if cVer == ver && cLang == lname then cMap0 else IM.empty
      normalFont = codeFont fs TokPlain
      boldFont = codeFont fs TokType
      ensureOps !ln cr
        | not (cacheOps && crAllCacheable cr) = (cr, False)
        | Just (cx, cy, cw, cfs, cb, _) <- crLineOps cr
        , cx == textX && cy == ly && cw == cellW && cfs == fs && cb == boldRuns =
            (cr, False)
        | otherwise =
            let !ops = buildLineOps textX ly cellW normalFont boldFont boldRuns (crRuns cr)
             in (cr {crLineOps = Just (textX, ly, cellW, fs, boldRuns, ops)}, True)
        where
          !ly = baseY + fromIntegral (ln - firstLn) * lineH
      go !st !ln !cache
        | ln > lastLn = cache
        | B.isLongLine buf ln = go st (ln + 1) cache
        | Just cr <- IM.lookup ln cache, crIn cr == st =
            let !(cr', updated) = ensureOps ln cr
                !cache' = if updated then IM.insert ln cr' cache else cache
             in go (crOut cr') (ln + 1) cache'
        | otherwise =
            let txt = B.lineText buf ln
                (spans, stOut) = lexLine lang st txt
                (leadCells, runs, allCacheable) = splitCodeRuns txt spans
                !ly = baseY + fromIntegral (ln - firstLn) * lineH
                !mOps
                  | cacheOps && allCacheable =
                      let !ops = buildLineOps textX ly cellW normalFont boldFont boldRuns runs
                       in Just (textX, ly, cellW, fs, boldRuns, ops)
                  | otherwise = Nothing
                !cr = CachedRow st txt spans stOut leadCells runs allCacheable mOps
             in go stOut (ln + 1) (IM.insert ln cr cache)
      cache1 = go lexStart firstLn base
      cache2 = if IM.size cache1 <= 256 then cache1 else IM.filterWithKey (\k _ -> k >= firstLn - 64 && k <= lastLn + 64) cache1
   in (ver, lname, cache2)

data EditorScene = EditorScene
  { esKey :: !Int
  , esActivePane :: !Bool
  , esBuffer :: !Buffer
  , esLang :: !Lang
  , esLexStart :: !LexState
  , esRowMap :: !(IM.IntMap CachedRow)
  , esBoldRuns :: !Bool
  , esScrollY :: !Double
  , esScrollX :: !Float
  , esFontSize :: !Float
  , esGeometry :: !Geometry
  , esCaretOn :: !Bool
  , esFind :: !Text
  , esMatching :: !B.Matching
  , esDiagnostics :: ![(Int, Int, Int)]
  , esThumbHot :: !Bool
  , esThumbXHot :: !Bool
  , esWhitespace :: !Bool
  , esBlock :: !(Maybe Int)
  , esMenu :: !(Maybe Completion)
  }

caretRect :: Geometry -> Rect -> Editor -> Rect
caretRect g (Rect x y _ _) ed =
  Rect (textX + fromIntegral (B.colToVisual buf ln col) * gCellW g) (y + realToFrac (fromIntegral ln - edScrollY ed) * gLineH g) 2 (gLineH g)
  where
    buf = edBuffer ed
    (ln, col) = B.cursorPosition buf
    textX = x + gGutterW g + textPad - edScrollX ed

data Part = PartGutter | PartText | PartBar | PartHBar

diagnosticsKey :: [(Int, Int, Int)] -> Int
diagnosticsKey = foldl' step 0
  where
    step !acc (a, b, c) = ((acc * 16777619 `xor` a) * 16777619 `xor` b) * 16777619 `xor` c

editorSceneKey :: Part -> EditorScene -> Int
editorSceneKey which sc =
  let buf = esBuffer sc
      g = esGeometry sc
      (lexTag, lexInt, lexTxt) = case esLexStart sc of
        LexNormal -> (0 :: Int, 0 :: Int, T.empty)
        LexBlock d -> (1, d, T.empty)
        LexString t -> (2, 0, t)
        LexGap c -> (3, fromEnum c, T.empty)
   in contentKeyOf $ case which of
        PartGutter ->
          [ keyPart (1 :: Int)
          , keyPart (B.lineCount buf)
          , keyPart (esScrollY sc)
          , keyPart (esFontSize sc)
          , keyPart (gCellW g)
          , keyPart (gLineH g)
          , keyPart (fst (B.cursorPosition buf))
          , keyPart (B.hasSelection buf)
          , keyPart (esActivePane sc)
          , keyPart (diagnosticsKey (esDiagnostics sc))
          ]
        PartBar ->
          [ keyPart (2 :: Int)
          , keyPart (B.lineCount buf)
          , keyPart (esScrollY sc)
          , keyPart (esFontSize sc)
          , keyPart (gLineH g)
          , keyPart (esThumbHot sc)
          , keyPart (fst (B.cursorPosition buf))
          , keyPart (B.hasSelection buf)
          , keyPart (esActivePane sc)
          ]
        PartHBar -> [keyPart (4 :: Int), keyPart (esScrollX sc), keyPart (esFontSize sc), keyPart (gCellW g), keyPart (B.lineCount buf), keyPart (B.widestLine buf), keyPart (esThumbXHot sc)]
        PartText ->
          [ keyPart (3 :: Int)
          , keyPart (esKey sc)
          , keyPart (esActivePane sc)
          , keyPart (B.bufVersion buf)
          , keyPart (B.bufCursor buf)
          , keyPart (B.bufAnchor buf)
          , keyPart (esScrollY sc)
          , keyPart (esScrollX sc)
          , keyPart (esFontSize sc)
          , keyPart (gCellW g)
          , keyPart (gLineH g)
          , keyPart (esCaretOn sc)
          , keyPart (esWhitespace sc)
          , keyPart (fromMaybe (-1) (esBlock sc))
          , keyPart (B.matchExact (esMatching sc))
          , keyPart (B.matchWord (esMatching sc))
          , keyPart (esFind sc)
          , keyPart (diagnosticsKey (esDiagnostics sc))
          , keyPart (langName (esLang sc))
          , keyPart lexTag
          , keyPart lexInt
          , keyPart lexTxt
          , keyPart (maybe (-1) cmStart (esMenu sc))
          , keyPart (maybe (-1) cmPicked (esMenu sc))
          , keyPart (maybe T.empty cmTyped (esMenu sc))
          ]

drawEditor :: Part -> EditorScene -> Rect -> SmallArray DrawOp
drawEditor which sc own@(Rect ox oy ow oh) = runST $ do
  case which of
    PartGutter -> do
      let !visLines = max 0 (lastLine - firstLine + 1)
      ob <- newOpBuf (4 + visLines)
      pushOp ob (FillRect own colGutter)
      pushOp ob (FillRect (Rect (ox + ow - 1) oy 1 oh) colGutterRule)
      when (esActivePane sc && selFrom == selTo && caretLine >= firstLine && caretLine <= lastLine) $
        pushOp ob (FillRect (Rect ox (lineY caretLine) (ow - 1) lineH) colCurrentLine)
      unless (null (esDiagnostics sc)) $ do
        let !diagByLine = IM.fromListWith min [(B.lineOf buf i, sev) | (i, _, sev) <- esDiagnostics sc]
            emitDiags !ln
              | ln > lastLine = pure ()
              | otherwise = do
                  case IM.lookup ln diagByLine of
                    Just sev -> pushOp ob (FillRoundedRect (Rect (ox + 1) (lineY ln + 2) 2 (max 2 (lineH - 4))) 1 (colDiagnostic sev))
                    Nothing -> pure ()
                  emitDiags (ln + 1)
        emitDiags firstLine
      let !right = x + gGutterW g
          emitNums !ln
            | ln > lastLine = pure ()
            | otherwise = do
                let num = lineNumText ln
                    !col = if esActivePane sc && ln == caretLine then colGutterActive else colGutterText
                pushOp ob (DrawTextStyled (right - cellW * fromIntegral (T.length num + 1)) (lineY ln) normalFont num col)
                emitNums (ln + 1)
      emitNums firstLine
      freezeOpBuf ob

    PartBar -> do
      ob <- newOpBuf 4
      pushOp ob (FillRect own colBackground)
      when (esActivePane sc && selFrom == selTo && caretLine >= firstLine && caretLine <= lastLine) $
        pushOp ob (FillRect (Rect ox (lineY caretLine) ow lineH) colCurrentLine)
      when (maxScrollY g rect buf > 0) $ do
        let (thumbTop, thumbH) = thumbSpan (scroller g rect buf) (esScrollY sc)
        pushOp ob (FillRoundedRect (Rect (ox + 3) (y + thumbTop + 2) (scrollBarW - 6) (max 12 (thumbH - 4))) 3 (if esThumbHot sc then colThumbHot else colThumb))
      freezeOpBuf ob

    PartHBar -> do
      ob <- newOpBuf 4
      pushOp ob (FillRect own colBackground)
      pushOp ob (FillRect (Rect (ox + gGutterW g - 1) oy 1 oh) colGutterRule)
      when (maxScrollX g rect buf > 0) $ do
        let (thumbLeft, thumbW) = thumbSpan (hscroller g rect buf) (realToFrac (esScrollX sc))
        pushOp ob (FillRoundedRect (Rect (x + thumbLeft + 2) (oy + 3) (max 12 (thumbW - 4)) (scrollBarH - 6)) 3 (if esThumbXHot sc then colThumbHot else colThumb))
      freezeOpBuf ob

    PartText -> do
      let !visLines = max 0 (lastLine - firstLine + 1)
          !maxX = textX + fromIntegral lastCell * cellW + cellW * 0.25
          !rowMap = esRowMap sc
      ob <- newOpBuf (max 32 (visLines * 8))
      let emitBand color !ly !c0 !c1 = do
            let !a = max firstCell c0
                !b = min lastCell c1
            when (b > a) $
              pushOp ob (FillRect (Rect (cellX a) ly (fromIntegral (b - a) * cellW) lineH) color)
          lineCell !ln !col
            | B.isLongLine buf ln = col
            | Just r <- IM.lookup ln rowMap = cellOfCol (crText r) col
            | otherwise = cellOfCol (B.lineText buf ln) col
      pushOp ob (FillRect own colBackground)

      -- 1. Current line highlight (O(1))
      when (esActivePane sc && selFrom == selTo && caretLine >= firstLine && caretLine <= lastLine) $
        pushOp ob (FillRect (Rect x (lineY caretLine) w lineH) colCurrentLine)

      -- 2. Find matches (only when a find query is active)
      unless (T.null (esFind sc)) $ do
        let !n = T.length (esFind sc)
            apart !_ [] = []
            apart !from (c : cs) = if c < from then apart from cs else c : apart (c + n) cs
            emitMatches !ln
              | ln > lastLine = pure ()
              | otherwise = do
                  let !isLong = B.isLongLine buf ln
                      txt
                        | isLong = B.lineWindow buf ln firstCell lastCell
                        | Just r <- IM.lookup ln rowMap = crText r
                        | otherwise = B.lineText buf ln
                      !base = if isLong then firstCell else 0
                      !ly = lineY ln
                      colToCell c = if isLong then c else cellOfCol txt c
                  forM_ (apart 0 (B.matchesIn (esMatching sc) (esFind sc) txt)) $ \c ->
                    emitBand colFindMatch ly (colToCell (base + c)) (colToCell (base + c + n))
                  emitMatches (ln + 1)
        emitMatches firstLine

      -- 3. Selection highlight (only over lines intersecting the selection)
      when (selFrom /= selTo) $ do
        let !s0 = max firstLine (B.lineOf buf selFrom)
            !s1 = min lastLine (B.lineOf buf selTo)
            emitSel !ln
              | ln > s1 = pure ()
              | otherwise = do
                  let !start = B.lineStart buf ln
                      !len = B.lineLength buf ln
                  when (selTo > start && selFrom <= start + len) $ do
                    let !c0 = lineCell ln (max 0 (selFrom - start))
                        !c1 = lineCell ln (min len (selTo - start))
                        !c1' = if selTo > start + len then c1 + 1 else c1
                    emitBand colSelection (lineY ln) c0 c1'
                  emitSel (ln + 1)
        emitSel s0

      -- 4. Indentation guides (uses precomputed crLeadCells, zero text scanning)
      when (esWhitespace sc) $ do
        let emitGuides !ln
              | ln > lastLine = pure ()
              | B.isLongLine buf ln = emitGuides (ln + 1)
              | otherwise = do
                  let !lead = maybe 0 crLeadCells (IM.lookup ln rowMap)
                  when (lead >= 2) $ do
                    let !ly = lineY ln
                        !stopC = min lastCell (lead - 1)
                        emitCol !c
                          | c > stopC = pure ()
                          | otherwise = do
                              when (c >= firstCell) $
                                pushOp ob (FillRect (Rect (fromIntegral (round (cellX c) :: Int)) ly 1 lineH) colIndentGuide)
                              emitCol (c + tabWidth)
                    emitCol 0
                  emitGuides (ln + 1)
        emitGuides firstLine

      -- 5. Syntax-highlighted code lines (fast zero-alloc copy from crLineOps on resize!)
      let prefixFit ops !k
            | k <= 0 = 0
            | opX (indexSmallArray ops (k - 1)) <= maxX = k
            | otherwise = prefixFit ops (k - 1)
          opX (DrawTextStyled x' _ _ _ _) = x'
          opX _ = 0
          emitTexts !st !ln
            | ln > lastLine = pure ()
            | B.isLongLine buf ln = do
                let t = B.lineWindow buf ln firstCell lastCell
                unless (T.null t) $
                  pushOp ob (DrawTextStyled (cellX firstCell) (lineY ln) normalFont (T.map (\c -> if c < ' ' then ' ' else c) t) (tokenColor TokPlain))
                emitTexts st (ln + 1)
            | Just cr <- IM.lookup ln rowMap, crIn cr == st = do
                let !ly = lineY ln
                case crLineOps cr of
                  Just (cx, cy, cw, cfs, cb, ops)
                    | firstCell == 0 && cx == textX && cy == ly && cw == cellW && cfs == fs && cb == esBoldRuns sc -> do
                        let !cnt = prefixFit ops (sizeofSmallArray ops)
                        copyOpArray ob ops cnt
                  _ -> emitCodeRuns ob textGrid normalFont boldFont ly (crRuns cr)
                emitTexts (crOut cr) (ln + 1)
            | otherwise = do
                let t = B.lineText buf ln
                    (spans, st') = lexLine (esLang sc) st t
                    (_, runs, _) = splitCodeRuns t spans
                emitCodeRuns ob textGrid normalFont boldFont (lineY ln) runs
                emitTexts st' (ln + 1)
      emitTexts (esLexStart sc) firstLine

      -- 6. Diagnostic underlines (only when diagnostics are present)
      unless (null (esDiagnostics sc)) $ do
        let emitUnderlines !ln
              | ln > lastLine = pure ()
              | otherwise = do
                  let !start = B.lineStart buf ln
                      !end = start + B.lineLength buf ln
                      !ly = lineY ln + lineH - 2
                  forM_ (esDiagnostics sc) $ \(i, j, sev) ->
                    when (i <= end && j > start) $ do
                      let !c0 = lineCell ln (max 0 (i - start))
                          !c1 = lineCell ln (min (end - start) (j - start))
                      pushOp ob (FillRect (Rect (cellX c0) ly (fromIntegral (max 1 (c1 - c0)) * cellW) 2) (colDiagnostic sev))
                  emitUnderlines (ln + 1)
        emitUnderlines firstLine

      -- 7. Caret (O(1) directly on blockLine)
      when (esCaretOn sc && blockLine >= firstLine && blockLine <= lastLine) $ do
        let !isLong = B.isLongLine buf blockLine
            !cell = lineCell blockLine blockCol
        when (cell >= firstCell && cell <= lastCell) $
          case esBlock sc of
            Nothing -> pushOp ob (FillRect (Rect (cellX cell) (lineY blockLine) 2 lineH) colCaret)
            Just _ -> do
              let !nextCell = lineCell blockLine (blockCol + 1)
              pushOp ob (FillRect (Rect (cellX cell) (lineY blockLine) (fromIntegral (max 1 (nextCell - cell)) * cellW) lineH) colCaret)
              unless isLong $ do
                let txt = maybe (B.lineText buf blockLine) crText (IM.lookup blockLine rowMap)
                when (blockCol < T.length txt) $ do
                  let !ch = T.index txt blockCol
                  when (ch > ' ') $
                    pushOp ob (DrawTextStyled (cellX cell) (lineY blockLine) normalFont (T.singleton ch) colBackground)

      -- 8. Completion popup menu (only when active)
      forM_ (esMenu sc) $ \m -> forM_ (menuOps m) (pushOp ob)

      freezeOpBuf ob
  where
    rect@(Rect x y w h) = case which of
      PartGutter -> Rect ox oy (ow + scrollBarW) oh
      PartText -> Rect (ox - gGutterW g) oy (ow + gGutterW g + scrollBarW) oh
      PartBar -> Rect (ox + ow - scrollBarW) oy scrollBarW oh
      PartHBar -> own
    buf = esBuffer sc
    g = esGeometry sc
    !cellW = gCellW g
    !lineH = gLineH g
    !fs = esFontSize sc
    normalFont = codeFont fs TokPlain
    boldFont = codeFont fs TokType
    !textX = x + gGutterW g + textPad - esScrollX sc
    !firstLine = floor (esScrollY sc) :: Int
    !yOff = realToFrac (fromIntegral firstLine - esScrollY sc) * lineH
    !lastLine = min (B.lineCount buf - 1) (firstLine + ceiling (h / lineH))
    lineY ln = y + yOff + fromIntegral (ln - firstLine) * lineH
    !firstCell = max 0 (floor (esScrollX sc / cellW) - 1) :: Int
    !lastCell = firstCell + ceiling (w / cellW) + 2
    cellX c = textX + fromIntegral c * cellW
    textGrid = Grid textX cellW fs firstCell lastCell (esBoldRuns sc)
    (selFrom, selTo) = B.selectionRange buf
    (caretLine, caretCol) = B.cursorPosition buf

    (blockLine, blockCol) = case esBlock sc of
      Nothing -> (caretLine, caretCol)
      Just off -> let ln = B.lineOf buf off in (ln, off - B.lineStart buf ln)

    menuOps m =
      FillRect (Rect (px + 2) (py + 2) panelW panelH) colMenuShadow
        : FillRect menuRect colMenu
        : StrokeRoundedRect menuRect 0 1 colMenuEdge
        : concat (zipWith menuRow [0 ..] [firstRow .. firstRow + showing - 1])
        ++ menuThumb
      where
        shown = cmShown m
        total = V.length shown
        showing = min menuLimit total
        firstRow = max 0 (cmPicked m - showing + 1)
        widest f cap = min cap (V.maximum (V.map (\c -> let t = f c in cellOfCol t (T.length t)) shown))
        wordCells = widest candWord 48
        noteCells = widest candNote 24
        panelW = fromIntegral (1 + wordCells + (if noteCells > 0 then 2 + noteCells else 0) + 1) * cellW + 2
        panelH = fromIntegral showing * lineH + 2
        sLine = B.lineOf buf (cmStart m)
        sCell = B.colToVisual buf sLine (cmStart m - B.lineStart buf sLine)
        px = clamp ox (max ox (ox + ow - panelW)) (cellX sCell - cellW - 1)
        under = lineY sLine + lineH
        py = if under + panelH > oy + oh && lineY sLine - panelH >= oy then lineY sLine - panelH else under
        menuRect = Rect px py panelW panelH
        rowY k = py + 1 + fromIntegral (k :: Int) * lineH
        menuRow k i =
          let c = shown V.! i
              picked = i == cmPicked m
              wordTxt = T.take wordCells (candWord c)
              (beforeHit, hit, afterHit) = matchSpan (cmMode m) (cmTyped m) wordTxt
              wordX = px + 1 + cellW
              hitX = wordX + fromIntegral (cellOfCol beforeHit (T.length beforeHit)) * cellW
              afterX = hitX + fromIntegral (cellOfCol hit (T.length hit)) * cellW
              noteTxt = T.take noteCells (candNote c)
              noteX = px + panelW - 1 - fromIntegral (T.length noteTxt + 1) * cellW
           in [FillRect (Rect (px + 1) (rowY k) (panelW - 2) lineH) colMenuPicked | picked]
                ++ [FillRect (Rect (px + 1) (rowY k) 2 lineH) colCaret | picked]
                ++ [DrawTextStyled wordX (rowY k) normalFont beforeHit (tokenColor TokPlain) | not (T.null beforeHit)]
                ++ [DrawTextStyled hitX (rowY k) boldFont hit colMenuMatch | not (T.null hit)]
                ++ [DrawTextStyled afterX (rowY k) normalFont afterHit (tokenColor TokPlain) | not (T.null afterHit)]
                ++ [DrawTextStyled noteX (rowY k) normalFont noteTxt colGutterText | not (T.null noteTxt)]
        menuThumb
          | total <= showing = []
          | otherwise =
              let trackH = panelH - 4
                  lane = max 6 (trackH * fromIntegral showing / fromIntegral total)
                  top = py + 2 + (trackH - lane) * fromIntegral firstRow / fromIntegral (total - showing)
               in [FillRect (Rect (px + panelW - 4) top 2 lane) colThumb]
