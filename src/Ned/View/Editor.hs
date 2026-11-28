-- | Editor custom widgets (gutter, text area, vertical/horizontal scrollbars) and draw ops.
module Ned.View.Editor
  ( editorView
  ) where

import Control.Monad (when)
import Data.Bits (xor)
import qualified Data.IntMap.Strict as IM
import Data.Maybe (fromMaybe)
import Data.Primitive.SmallArray (SmallArray, smallArrayFromList)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import NanoUI
import NanoUI.Monad (nextId)
import NanoUI.Widgets.Custom (CustomWidgetSpec (..), DrawOp (..), KeyClaim (..), customWidgetWithId, defaultCustomWidgetSpec)
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import Ned.Complete (Candidate (..), Completion (..), Source, menuLimit)
import Ned.Editor
import Ned.Editor.Geometry
import Ned.Highlight
import Ned.Text (cellOfCol, cellsAt, clamp, indentOf, tabWidth)
import Ned.Theme
import Ned.View.Code
import Ned.Widget (thumbSpan)

-- | Render the editor as four custom widgets (so cursor shape updates per region),
-- returning its response, updated state, and caret rectangle for popups/IME.
editorView :: Rect -> Int -> Bool -> Bool -> (B.Matching, Text) -> [(Int, Int, Int)] -> Source -> Editor -> NanoUI (Response, Editor, Rect)
editorView rect textKey activePane wantFocus (matching, marks) diagnostics others ed0 = do
  widGutter <- nextId
  wid <- nextId
  widBar <- nextId
  widHBar <- nextId
  fm <- resolveFontUi (edFontSize ed0) WeightNormal FontStyleNormal FontMono
  cellW <- cellWidth (lineWidthUi fm)

  when wantFocus (holdFocus wid)

  fr <- editorFrame wantFocus others rect cellW fm ed0
  let ed1 = efEditor fr
      g = efGeometry fr
  boldRuns <- boldMatchesGrid (edFontSize ed1) cellW
  let firstLn = floor (edScrollY ed1) :: Int
      lastLn = min (B.lineCount (edBuffer ed1) - 1) (firstLn + ceiling (max 1 (rectH rect - scrollBarH) / gLineH g))
      rowCache'@(_, _, rowMap) = lexVisibleRows (edRowCache ed1) (edBuffer ed1) (edLang ed1) (efLexStart fr) firstLn lastLn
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
      _ <- customWidgetWithId widBar (part PartBar UiCursorDefault (fillH . fixedW scrollBarW))
      pure (respGutter <> respText)
    (respHBar, ()) <- customWidgetWithId widHBar (part PartHBar UiCursorDefault (fillW . fixedH scrollBarH))
    pure (respRow <> respHBar)
  pure (resp, ed1 {edRowCache = rowCache'}, caretRect g rect ed1)

-- | Cache lexed lines for @[firstLn .. lastLn]@, reusing any line whose entry lexer state matches.
lexVisibleRows ::
  (Int, Text, IM.IntMap (LexState, Text, [Span], LexState)) ->
  Buffer ->
  Lang ->
  LexState ->
  Int ->
  Int ->
  (Int, Text, IM.IntMap (LexState, Text, [Span], LexState))
lexVisibleRows (cVer, cLang, cMap0) buf lang lexStart firstLn lastLn =
  let ver = B.bufVersion buf
      lname = langName lang
      base = if cVer == ver && cLang == lname then cMap0 else IM.empty
      go !st !ln !cache
        | ln > lastLn = cache
        | B.isLongLine buf ln = go st (ln + 1) cache
        | Just (stIn, _, _, stOut) <- IM.lookup ln cache, stIn == st = go stOut (ln + 1) cache
        | otherwise =
            let txt = B.lineText buf ln
                (spans, stOut) = lexLine lang st txt
             in go stOut (ln + 1) (IM.insert ln (st, txt, spans, stOut) cache)
      cache1 = go lexStart firstLn base
      cache2 = if IM.size cache1 <= 256 then cache1 else IM.filterWithKey (\k _ -> k >= firstLn - 64 && k <= lastLn + 64) cache1
   in (ver, lname, cache2)

data EditorScene = EditorScene
  { esKey :: !Int
  , esActivePane :: !Bool
  , esBuffer :: !Buffer
  , esLang :: !Lang
  , esLexStart :: !LexState
  , esRowMap :: !(IM.IntMap (LexState, Text, [Span], LexState))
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
          , keyPart (esThumbHot sc)
          , keyPart (fst (B.cursorPosition buf))
          , keyPart (B.hasSelection buf)
          , keyPart (esActivePane sc)
          ]
        PartHBar -> [keyPart (4 :: Int), keyPart (esScrollX sc), keyPart (esFontSize sc), keyPart (B.lineCount buf), keyPart (B.widestLine buf), keyPart (esThumbXHot sc)]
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
drawEditor which sc own@(Rect ox oy ow oh) =
  smallArrayFromList $
    case which of
      PartGutter ->
        FillRect own colGutter
          : FillRect (Rect (ox + ow - 1) oy 1 oh) colGutterRule
          : gutterCurrent ++ gutterDiagnostics ++ numbers
      PartText ->
        FillRect own colBackground
          : concat
            [ backdrops
            , if esWhitespace sc then concatMap indentation rows else []
            , texts
            , concatMap underlines rows
            , caret
            , maybe [] menuOps (esMenu sc)
            ]
      PartBar ->
        FillRect own colBackground
          : barCurrent
            ++ [ FillRoundedRect (Rect (ox + 3) (y + thumbTop + 2) (scrollBarW - 6) (max 12 (thumbH - 4))) 3 (if esThumbHot sc then colThumbHot else colThumb)
               | maxScrollY g rect buf > 0
               ]
      PartHBar ->
        FillRect own colBackground
          : FillRect (Rect (ox + gGutterW g - 1) oy 1 oh) colGutterRule
          : [ FillRoundedRect (Rect (x + thumbLeft + 2) (oy + 3) (max 12 (thumbW - 4)) (scrollBarH - 6)) 3 (if esThumbXHot sc then colThumbHot else colThumb)
            | maxScrollX g rect buf > 0
            ]
  where
    rect@(Rect x y w h) = case which of
      PartGutter -> Rect ox oy (ow + scrollBarW) oh
      PartText -> Rect (ox - gGutterW g) oy (ow + gGutterW g + scrollBarW) oh
      PartBar -> Rect (ox + ow - scrollBarW) oy scrollBarW oh
      PartHBar -> own
    buf = esBuffer sc
    g = esGeometry sc
    cellW = gCellW g
    lineH = gLineH g
    font = codeFont (esFontSize sc) TokPlain
    textX = x + gGutterW g + textPad - esScrollX sc
    firstLine = floor (esScrollY sc) :: Int
    yOff = realToFrac (fromIntegral firstLine - esScrollY sc) * lineH
    lastLine = min (B.lineCount buf - 1) (firstLine + ceiling (h / lineH))
    lineY ln = y + yOff + fromIntegral (ln - firstLine) * lineH
    firstCell = max 0 (floor (esScrollX sc / cellW) - 1) :: Int
    lastCell = firstCell + ceiling (w / cellW) + 2
    cellX c = textX + fromIntegral c * cellW
    textGrid = Grid textX cellW (esFontSize sc) firstCell lastCell (esBoldRuns sc)
    (thumbTop, thumbH) = thumbSpan (scroller g rect buf) (esScrollY sc)
    (thumbLeft, thumbW) = thumbSpan (hscroller g rect buf) (realToFrac (esScrollX sc))
    (selFrom, selTo) = B.selectionRange buf
    (caretLine, caretCol) = B.cursorPosition buf

    rows = lexed (esLexStart sc) [firstLine .. lastLine]
    lexed _ [] = []
    lexed st (ln : rest)
      | B.isLongLine buf ln =
          let t = B.lineWindow buf ln firstCell lastCell
           in ViewRow ln True t [Span (T.length t) TokPlain] : lexed st rest
      | Just (stIn, t, spans, st') <- IM.lookup ln (esRowMap sc)
      , stIn == st =
          ViewRow ln False t spans : lexed st' rest
      | otherwise =
          let t = B.lineText buf ln
              (spans, st') = lexLine (esLang sc) st t
           in ViewRow ln False t spans : lexed st' rest

    cellIn vr col
      | rowLong vr = col
      | otherwise = cellOfCol (rowText vr) col

    band color ln = cellBand textGrid (lineY ln) lineH color

    backdrops = concatMap backdrop rows
    backdrop vr =
      let ln = rowLine vr
          start = B.lineStart buf ln
          len = B.lineLength buf ln
          current = [FillRect (Rect x (lineY ln) w lineH) colCurrentLine | esActivePane sc && ln == caretLine && selFrom == selTo]
          selection
            | selFrom == selTo || selTo <= start || selFrom > start + len = []
            | otherwise =
                let c0 = cellIn vr (max 0 (selFrom - start))
                    c1 = cellIn vr (min len (selTo - start))
                    c1' = if selTo > start + len then c1 + 1 else c1
                 in band colSelection ln c0 c1'
       in current ++ matches vr ++ selection

    matches vr =
      let base = if rowLong vr then firstCell else 0
          n = T.length (esFind sc)
          apart !_ [] = []
          apart !from (c : cs) = if c < from then apart from cs else c : apart (c + n) cs
       in concat
            [ band colFindMatch (rowLine vr) (cellIn vr (base + c)) (cellIn vr (base + c + n))
            | c <- apart 0 (B.matchesIn (esMatching sc) (esFind sc) (rowText vr))
            ]

    indentation vr
      | rowLong vr = []
      | otherwise =
          let lead = T.foldl' (\acc c -> acc + cellsAt acc c) 0 (indentOf (rowText vr))
              ly = lineY (rowLine vr)
           in [ FillRect (Rect (fromIntegral (round (cellX c) :: Int)) ly 1 lineH) colIndentGuide
              | lead >= 2
              , c <- [0, tabWidth .. min lastCell (lead - 1)]
              , c >= firstCell
              ]

    underlines vr =
      [ FillRect (Rect (cellX c0) (lineY ln + lineH - 2) (fromIntegral (max 1 (c1 - c0)) * cellW) 2) (colDiagnostic sev)
      | let ln = rowLine vr
            start = B.lineStart buf ln
            end = start + B.lineLength buf ln
      , (i, j, sev) <- esDiagnostics sc
      , i <= end && j > start
      , let c0 = cellIn vr (max 0 (i - start))
            c1 = cellIn vr (min (end - start) (j - start))
      ]

    texts = concatMap lineOps rows
    lineOps vr
      | rowLong vr =
          [DrawTextStyled (cellX firstCell) (lineY (rowLine vr)) font (T.map (\c -> if c < ' ' then ' ' else c) (rowText vr)) (tokenColor TokPlain) | not (T.null (rowText vr))]
      | otherwise = codeOps textGrid (lineY (rowLine vr)) (rowText vr) (rowSpans vr)

    gutterCurrent =
      [ FillRect (Rect ox (lineY caretLine) (ow - 1) lineH) colCurrentLine
      | esActivePane sc, selFrom == selTo, caretLine >= firstLine, caretLine <= lastLine
      ]

    barCurrent =
      [ FillRect (Rect ox (lineY caretLine) ow lineH) colCurrentLine
      | esActivePane sc, selFrom == selTo, caretLine >= firstLine, caretLine <= lastLine
      ]

    diagByLine =
      IM.fromListWith min [(B.lineOf buf i, sev) | (i, _, sev) <- esDiagnostics sc]

    gutterDiagnostics =
      [ FillRoundedRect (Rect (ox + 1) (lineY ln + 2) 2 (max 2 (lineH - 4))) 1 (colDiagnostic sev)
      | ln <- [firstLine .. lastLine]
      , Just sev <- [IM.lookup ln diagByLine]
      ]

    numbers = [lineNumber textGrid (x + gGutterW g) (lineY ln) (esActivePane sc && ln == caretLine) ln | ln <- [firstLine .. lastLine]]

    (blockLine, blockCol) = case esBlock sc of
      Nothing -> (caretLine, caretCol)
      Just off -> let ln = B.lineOf buf off in (ln, off - B.lineStart buf ln)
    caret =
      concat
        [ case esBlock sc of
            Nothing -> [FillRect (Rect (cellX cell) (lineY blockLine) 2 lineH) colCaret]
            Just _ ->
              FillRect (Rect (cellX cell) (lineY blockLine) (fromIntegral (max 1 (cellIn vr (blockCol + 1) - cell)) * cellW) lineH) colCaret
                : [ DrawTextStyled (cellX cell) (lineY blockLine) font (T.singleton ch) colBackground
                  | not (rowLong vr)
                  , blockCol < T.length (rowText vr)
                  , let ch = T.index (rowText vr) blockCol
                  , ch > ' '
                  ]
        | esCaretOn sc
        , vr <- rows
        , rowLine vr == blockLine
        , let cell = cellIn vr blockCol
        , cell >= firstCell
        , cell <= lastCell
        ]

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
        prefixLen = T.length (cmTyped m)
        boldFont = TextFont (esFontSize sc) FontMono WeightSemiBold FontStyleNormal DecorationNone False
        menuRow k i =
          let c = shown V.! i
              picked = i == cmPicked m
              wordTxt = T.take wordCells (candWord c)
              (pre, rest) = T.splitAt (min prefixLen (T.length wordTxt)) wordTxt
              wordX = px + 1 + cellW
              noteTxt = T.take noteCells (candNote c)
              noteX = px + panelW - 1 - fromIntegral (T.length noteTxt + 1) * cellW
           in [FillRect (Rect (px + 1) (rowY k) (panelW - 2) lineH) colMenuPicked | picked]
                ++ [FillRect (Rect (px + 1) (rowY k) 2 lineH) colCaret | picked]
                ++ [DrawTextStyled wordX (rowY k) boldFont pre colMenuMatch | not (T.null pre)]
                ++ [DrawTextStyled (wordX + fromIntegral (T.length pre) * cellW) (rowY k) font rest (tokenColor TokPlain) | not (T.null rest)]
                ++ [DrawTextStyled noteX (rowY k) font noteTxt colGutterText | not (T.null noteTxt)]
        menuThumb
          | total <= showing = []
          | otherwise =
              let trackH = panelH - 4
                  lane = max 6 (trackH * fromIntegral showing / fromIntegral total)
                  top = py + 2 + (trackH - lane) * fromIntegral firstRow / fromIntegral (total - showing)
               in [FillRect (Rect (px + panelW - 4) top 2 lane) colThumb]

data ViewRow = ViewRow
  { rowLine :: !Int
  , rowLong :: !Bool
  , rowText :: !Text
  , rowSpans :: ![Span]
  }
