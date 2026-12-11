-- | Per-frame editor update: keyboard, pointer, scrolling, lexer cache, and caret blink.
module Ned.Editor
  ( editorFrame
  , EditorFrame (..)
  , Editor (..)
  , lexCacheFor
  , newEditor
  , revealCaret
  , defaultFontSize
  , clampFontSize
  , cellWidth
  , clipboardCopy
  , clipboardCut
  , clipboardPaste
  ) where

import Control.Monad (when)
import Data.Bifunctor (first)
import qualified Data.IntMap.Strict as IM
import Data.Maybe (fromMaybe, isJust, isNothing)
import NanoUI
import NanoUI.Input (inputKeysElem)
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import Ned.Complete (Contextual, Source, bufferSource, keywordSource, settleCompletion)
import Ned.Editor.Geometry
import Ned.Editor.Keys
import Ned.Editor.Types
import Ned.Editor.Vim (Mode (..), Vim (..), vimBlock, vimKeys, vimSettle)
import Ned.Highlight
import Ned.Text (clamp)
import Ned.Widget

data EditorFrame = EditorFrame
  { efEditor :: !Editor
  , efGeometry :: !Geometry
  , efLexStart :: !LexState
  , efCaretOn :: !Bool
  , efThumbHot :: !Bool
  , efThumbXHot :: !Bool
  , efBlock :: !(Maybe Int) -- ^ Character offset of Vim's block caret, if active.
  }

editorFrame :: Bool -> Contextual -> Source -> Rect -> Float -> FontMetrics -> Editor -> NanoUI EditorFrame
editorFrame focused contextual others rect cellW fm ed0 = do
  inp <- askInput
  now <- uiTime

  let buf0 = edBuffer ed0
      lang = edLang ed0
      typing = maybe True ((== Insert) . vimMode)
      sourceFor b = bufferSource lang b <> others <> keywordSource lang
      completed
        | focused && typing (edVim ed0) = completionKeysWith contextual (isJust (edVim ed0)) inp sourceFor lang (edCompletion ed0) buf0
        | otherwise = Nothing
  (vim1, buf1, menu1) <- case completed of
    Just (menu, buf) -> pure (edVim ed0, buf, menu)
    Nothing -> do
      (vim, buf) <- case edVim ed0 of
        _ | not focused -> pure (edVim ed0, buf0)
        Nothing -> (Nothing,) <$> applyKeys inp (edViewLines ed0) buf0
        Just vim -> first Just <$> vimKeys inp (edViewLines ed0) vim buf0
      let escaped = inputKeysElem KeyEscape (inputKeys inp)
      pure (vim, buf, if escaped then Nothing else edCompletion ed0 >>= \m -> settleCompletion lang m buf0 buf)

  let g = geometry cellW fm buf1
      rowRect = Rect (rectX rect) (rectY rect) (rectW rect) (max 1 (rectH rect - scrollBarH))
      mouse = inputMousePos inp
      inside = rectContains rect mouse
      overBar = inside && v2X mouse >= rectX rect + rectW rect - scrollBarW
      overGutter = inside && v2X mouse < rectX rect + gGutterW g
      overHBar = inside && not overBar && v2Y mouse >= rectY rect + rectH rect - scrollBarH
      localX = v2X mouse - rectX rect
      localY = v2Y mouse - rectY rect
      pointedLine scrollY = clamp 0 (B.lineCount buf1 - 1) (floor (scrollY + realToFrac (localY / gLineH g)))
      pointed scrollY = B.offsetAt buf1 (pointedLine scrollY) (round ((localX - gGutterW g - textPad + edScrollX ed0) / gCellW g))
      bar = scroller g rowRect buf1
      hbar = hscroller g rowRect buf1

      (drag1, bufPointed, scrollY1)
        | pressedIn MouseLeft inp && overBar =
            let grab = thumbGrab bar (edScrollY ed0) localY
             in (DragThumb grab, buf1, thumbScroll bar grab localY)
        | pressedIn MouseLeft inp && overHBar =
            let grab = thumbGrab hbar (realToFrac (edScrollX ed0)) localX
             in (DragThumbX grab, buf1, edScrollY ed0)
        | pressedIn MouseLeft inp && overGutter =
            let ln = pointedLine (edScrollY ed0)
                from = if modShift (inputModifiers inp) then B.lineOf buf1 (B.bufAnchor buf1) else ln
             in (DragLines from, B.selectLines from ln buf1, edScrollY ed0)
        | pressedIn MouseLeft inp && inside =
            let off = pointed (edScrollY ed0)
             in case inputMouseClicks inp of
                  2 ->
                    let (i, j) = B.wordRangeAt off buf1
                     in (DragWords i j, B.selectWordAt off buf1, edScrollY ed0)
                  n
                    | n >= 3 ->
                        let ln = B.lineOf buf1 off
                         in (DragLines ln, B.selectLines ln ln buf1, edScrollY ed0)
                  _ ->
                    let pressed = B.setCursor (modShift (inputModifiers inp)) off buf1
                     in (DragSelect (B.bufAnchor pressed), pressed, edScrollY ed0)
        | pressedIn MouseRight inp && inside && not overBar =
            let off = if overGutter then B.lineStart buf1 (pointedLine (edScrollY ed0)) else pointed (edScrollY ed0)
                (selFrom, selTo) = B.selectionRange buf1
                within = B.hasSelection buf1 && off >= selFrom && off <= selTo
             in (DragNone, if within then buf1 else B.setCursor False off buf1, edScrollY ed0)
        | not (heldIn MouseLeft inp) = (DragNone, buf1, edScrollY ed0)
        | otherwise = case edDrag ed0 of
            DragThumb grab -> (DragThumb grab, buf1, thumbScroll bar grab localY)
            DragSelect from -> (DragSelect from, B.setCursor True (pointed edgeScrolled) (B.setCursor False from buf1), edgeScrolled)
            DragWords i j -> (DragWords i j, B.selectWordsFrom (i, j) (pointed edgeScrolled) buf1, edgeScrolled)
            DragLines from -> (DragLines from, B.selectLines from (pointedLine edgeScrolled) buf1, edgeScrolled)
            held -> (held, buf1, edScrollY ed0)

      (vim2, buf2) = case vim1 of
        Just vim | focused -> first Just (vimSettle (drag1 /= DragNone) vim bufPointed)
        _ -> (vim1, bufPointed)
      block = vim2 >>= (`vimBlock` buf2)
      menu2
        | focused && typing vim2 && B.bufCursor buf2 == B.bufCursor buf1 && B.bufVersion buf2 == B.bufVersion buf1 = menu1
        | otherwise = Nothing
      edgeScrolled =
        let over
              | localY < 0 = realToFrac (localY / gLineH g)
              | localY > rectH rect = realToFrac ((localY - rectH rect) / gLineH g)
              | otherwise = 0
         in edScrollY ed0 + clamp (-3) 3 (over * 0.5)
      isLines = case drag1 of DragLines _ -> True; _ -> False
      selecting = case drag1 of DragSelect _ -> True; DragWords {} -> True; DragLines _ -> True; _ -> False
      autoScrolling = selecting && (localY < 0 || localY > rectH rect)

      V2 wheelX wheelY = if inside then inputScroll inp else V2 0 0
      scrollSmooth =
        wheelScrollBehavior ScrollSmoothTrackpad (inputScrollSource inp) (inputScrollPhase inp) == ScrollSmooth
      shift = modShift (inputModifiers inp)
      deltaY = realToFrac (if shift then 0 else wheelY) * 3 :: Double
      deltaX = realToFrac ((wheelX + (if shift then wheelY else 0)) * 3 * gCellW g) :: Double
      directY = autoScrolling || case drag1 of DragThumb _ -> True; _ -> False
      directX = case drag1 of DragThumbX _ -> True; _ -> False

      caretAt = fromMaybe (B.bufCursor buf2) block
      caretMoved =
        B.bufCursor buf2 /= B.bufCursor buf0
          || B.bufVersion buf2 /= B.bufVersion buf0
          || block /= (edVim ed0 >>= (`vimBlock` buf0))
          || edReveal ed0
      firstFrame = fst (edLexCache ed0) < 0
      cLine = B.lineOf buf2 caretAt
      cCell = B.colToVisual buf2 cLine (caretAt - B.lineStart buf2 cLine)
      viewL = viewLinesOf g rowRect
      maxY = maxScrollY g rowRect buf2
      maxX = realToFrac (maxScrollX g rowRect buf2) :: Double
      caretPx = realToFrac (fromIntegral cCell * gCellW g) :: Double
      tw = realToFrac (textWidth g rowRect) :: Double
      cellWD = realToFrac (gCellW g) :: Double
      followY y
        | not caretMoved || autoScrolling || isLines = y
        | otherwise = followRow cLine viewL y
      followX x
        | not caretMoved || isLines = x
        | caretPx < x = max 0 (caretPx - 4 * cellWD)
        | caretPx > x + tw - 2 * cellWD = caretPx - tw + 6 * cellWD
        | otherwise = x

      -- Vertical scroll: critically-damped spring only for unphased trackpad streams;
      -- instant for mouse wheels, platform-phased trackpads, caret/keyboard jumps,
      -- thumb drags, auto-scroll, and opening frame.
      (posYIn, smoothYIn)
        | directY =
            let p = clamp 0 maxY scrollY1
             in (p, stillAxis p)
        | firstFrame || caretMoved =
            let p = clamp 0 maxY (followY (scrollY1 + deltaY))
             in (p, stillAxis p)
        | deltaY /= 0 && not scrollSmooth =
            let p = clamp 0 maxY (scrollY1 + deltaY)
             in (p, stillAxis p)
        | deltaY /= 0 =
            let ax0 = edSmoothY ed0
                baseY = if saMoving ax0 then saTarget ax0 else scrollY1
                targetY = clamp 0 maxY (baseY + deltaY)
             in if targetY /= scrollY1
                  then
                    let jumpCapY = max 12 (viewL * 1.5)
                        (pStart, vStart)
                          | abs (targetY - scrollY1) > jumpCapY =
                              (targetY - signum (targetY - scrollY1) * jumpCapY, 0)
                          | otherwise = (scrollY1, saVel ax0)
                     in (pStart, SmoothAxis targetY vStart True)
                  else (targetY, stillAxis targetY)
        | otherwise = (scrollY1, edSmoothY ed0)

      -- Horizontal scroll: critically-damped spring only for unphased trackpad streams;
      -- instant for mouse wheels, platform-phased trackpads, caret/keyboard jumps,
      -- thumb drags, and opening frame.
      curX = realToFrac (edScrollX ed0) :: Double
      (posXIn, smoothXIn)
        | DragThumbX grab <- drag1 =
            let p = clamp 0 maxX (thumbScroll hbar grab localX)
             in (p, stillAxis p)
        | firstFrame || caretMoved =
            let p = clamp 0 maxX (followX (curX + deltaX))
             in (p, stillAxis p)
        | deltaX /= 0 && not scrollSmooth =
            let p = clamp 0 maxX (curX + deltaX)
             in (p, stillAxis p)
        | deltaX /= 0 =
            let ax0 = edSmoothX ed0
                baseX = if saMoving ax0 then saTarget ax0 else curX
                targetX = clamp 0 maxX (baseX + deltaX)
             in if targetX /= curX
                  then
                    let jumpCapX = max 200 (tw * 1.5)
                        (pStart, vStart)
                          | abs (targetX - curX) > jumpCapX =
                              (targetX - signum (targetX - curX) * jumpCapX, 0)
                          | otherwise = (curX, saVel ax0)
                     in (pStart, SmoothAxis targetX vStart True)
                  else (targetX, stillAxis targetX)
        | otherwise = (curX, edSmoothX ed0)

      dt = realToFrac (inputDeltaTime inp) :: Double
      lineHD = realToFrac (max 1 (gLineH g)) :: Double
      (scrollY3, smoothY3) = stepSmoothAxis dt smoothScrollTime maxY (0.25 / lineHD) (1.0 / lineHD) posYIn smoothYIn
      (scrollX3D, smoothX3) = stepSmoothAxis dt smoothScrollTime maxX 0.25 1.0 posXIn smoothXIn
      scrollX3 = if directX then realToFrac posXIn else realToFrac scrollX3D

  when autoScrolling (wakeAfter 0.03)

  let (lexStart, lexCache) = lexCacheFor ed0 buf0 buf2 (floor scrollY3)
      epoch = if caretMoved || drag1 /= DragNone then now else edBlinkEpoch ed0
      phase = floor ((now - epoch) / blinkPeriod) :: Int
      steady = isJust vim2
      caretOn = focused && (steady || even phase)
  when (focused && not steady) $ wakeAfter (epoch + fromIntegral (phase + 1) * blinkPeriod - now + 0.005)

  pure
    EditorFrame
      { efEditor =
          ed0
            { edBuffer = buf2
            , edVim = vim2
            , edCompletion = menu2
            , edScrollY = scrollY3
            , edScrollX = scrollX3
            , edSmoothY = smoothY3
            , edSmoothX = smoothX3
            , edDrag = drag1
            , edBlinkEpoch = epoch
            , edLexCache = lexCache
            , edReveal = False
            , edViewLines = max 1 (floor viewL - 1)
            , edPressed = (pressedIn MouseLeft inp || pressedIn MouseRight inp) && inside
            }
      , efGeometry = g
      , efLexStart = lexStart
      , efCaretOn = caretOn
      , efThumbHot = overBar || case drag1 of DragThumb _ -> True; _ -> False
      , efThumbXHot = overHBar || case drag1 of DragThumbX _ -> True; _ -> False
      , efBlock = block
      }
  where
    blinkPeriod = 0.53 :: Double

--------------------------------------------------------------------------------
-- Lexer cache
--------------------------------------------------------------------------------

-- | Advance or recompute the lexer state at @firstLine@ using periodic checkpoints
-- so backward scrolls and bottom-anchored vertical resizes avoid re-lexing 500 lines.
lexCacheFor :: Editor -> Buffer -> Buffer -> Int -> (LexState, (Int, IM.IntMap LexState))
lexCacheFor ed before after firstLine
  | stateless = (LexNormal, (version, IM.empty))
  | Just (cpLine, cpState) <- IM.lookupLE firstLine validCps
  , firstLine - cpLine <= 4 * lookBack =
      if cpLine == firstLine
        then (cpState, (version, validCps))
        else let (st', cps') = advance cpLine cpState firstLine validCps in (st', (version, trim cps'))
  | otherwise =
      let start = max 0 (firstLine - lookBack)
          (st', cps') = advance start LexNormal firstLine (IM.insert start LexNormal validCps)
       in (st', (version, trim cps'))
  where
    lang = edLang ed
    stateless = isNothing (langBlockComment lang) && null (langMultiStrings lang) && not (langStringGaps lang)
    version = B.bufVersion after
    (cVersion, cCps) = edLexCache ed
    editLine = minimum [B.lineOf b o | b <- [before, after], o <- [B.bufCursor b, B.bufAnchor b]]
    validCps
      | cVersion < 0 = IM.empty
      | cVersion == version = cCps
      | cVersion == B.bufVersion before = fst (IM.split editLine cCps)
      | otherwise = IM.empty
    lookBack = 500
    advance !ln !st !to !cps
      | ln >= to = (st, IM.insert to st cps)
      | otherwise =
          let !cps1 = if ln `rem` 32 == 0 then IM.insert ln st cps else cps
              !st1 = if B.isLongLine after ln then st else lexState lang st (B.lineText after ln)
           in advance (ln + 1) st1 to cps1
    trim cps
      | IM.size cps <= 256 = cps
      | otherwise = IM.filterWithKey (\k _ -> abs (k - firstLine) <= 4096) cps
