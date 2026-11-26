-- | One frame of the editor, as far as the editor can work it out on its own:
-- what the keys did to the text, what the pointer took hold of, where the view
-- ended up, and how far the lexer has to run to reach the top of it.
--
-- It scrolls by itself, in lines, and asks the rope for the lines it shows and
-- no others, so a frame costs the same in a document of ten lines as in one of
-- ten million.
--
-- Nothing here draws. The four widgets the editor is made of, and the ops
-- they build, are in "Ned.View"; what one of their frames runs on is here, the
-- state it runs on is in "Ned.Editor.Types", the measurements in
-- "Ned.Editor.Geometry", and what the keys do in "Ned.Editor.Keys". Read
-- 'editorFrame' top to bottom and it says what one frame of the editor does,
-- in order: keys, pointer, wheel, scroll, lexer, caret.
module Ned.Editor
  ( -- * One frame
    editorFrame
  , EditorFrame (..)

    -- * Its state
  , Editor (..)
  , newEditor
  , revealCaret
  , defaultFontSize
  , clampFontSize

    -- * For the application around it
  , cellWidth
  , clipboardCopy
  , clipboardCut
  , clipboardPaste
  ) where

import Control.Monad (when)
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe, isJust, isNothing)
import NanoUI
import NanoUI.Input (inputKeysElem)
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import Ned.Complete (Source, bufferSource, keywordSource, settleCompletion)
import Ned.Editor.Geometry
import Ned.Editor.Keys
import Ned.Editor.Types
import Ned.Editor.Vim (Mode (..), Vim (..), vimBlock, vimKeys, vimSettle)
import Ned.Highlight
import Ned.Text (clamp)
import Ned.Widget

--------------------------------------------------------------------------------
-- One frame
--------------------------------------------------------------------------------

-- | What a frame of the editor worked out: the editor as the frame leaves it,
-- and the answers the drawing needs that the editor itself does not hold.
data EditorFrame = EditorFrame
  { efEditor :: !Editor
  , efGeometry :: !Geometry
  -- ^ The grid the frame was laid out on.
  , efLexStart :: !LexState
  -- ^ The state the lexer is in at the first line on screen.
  , efCaretOn :: !Bool
  -- ^ Whether the caret shows this frame.
  , efThumbHot :: !Bool
  -- ^ Whether the pointer is over the scrollbar, or holding its thumb.
  , efThumbXHot :: !Bool
  , efBlock :: !(Maybe Int)
  -- ^ The character vim's block caret is on, in the modes that draw one.
  -- ^ Whether the pointer is over the sideways bar, or holding its thumb.
  }

-- | Run one frame of the editor over the rectangle it is laid out in.
-- @focused@ says the editor has the keyboard, which an application clears
-- while a field of its own is being typed into; @cellW@ and @fm@ are the font
-- it is set in, which whoever lays it out has resolved already.
--
-- @others@ is where words to complete come from besides the text itself and
-- its language: the other files open, say. It is read only when Tab asks.
editorFrame :: Bool -> Source -> Rect -> Float -> FontMetrics -> Editor -> NanoUI EditorFrame
editorFrame focused others rect cellW fm ed0 = do
  inp <- askInput
  now <- uiTime

  -- The completion menu has the keys it answers to first, while the text is
  -- being typed into; the rest go on to the editor, or to vim, and the menu
  -- is settled after them. Escape closes it and does what it always does.
  let buf0 = edBuffer ed0
      lang = edLang ed0
      typing = maybe True ((== Insert) . vimMode)
      sourceFor b = bufferSource lang b <> others <> keywordSource lang
      completed
        | focused && typing (edVim ed0) = completionKeys (isJust (edVim ed0)) inp sourceFor lang (edCompletion ed0) buf0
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
      -- The editor less its sideways bar, which is the rectangle the text has
      -- to itself and the one the view is worked out over. The whole of the
      -- editor is the pointer's.
      rowRect = Rect (rectX rect) (rectY rect) (rectW rect) (max 1 (rectH rect - scrollBarH))
      mouse = inputMousePos inp
      inside = rectContains rect mouse
      overBar = inside && v2X mouse >= rectX rect + rectW rect - scrollBarW
      overGutter = inside && v2X mouse < rectX rect + gGutterW g
      overHBar = inside && not overBar && v2Y mouse >= rectY rect + rectH rect - scrollBarH
      localX = v2X mouse - rectX rect
      localY = v2Y mouse - rectY rect
      -- The line and the offset under the pointer, with the view scrolled to
      -- a line. The pointer takes nothing but a selection, so it looks
      -- through the text as the keys left it.
      pointedLine scrollY = clamp 0 (B.lineCount buf1 - 1) (floor (scrollY + realToFrac (localY / gLineH g)))
      pointed scrollY =
        let x = localX - gGutterW g - textPad + edScrollX ed0
         in B.offsetAt buf1 (pointedLine scrollY) (round (x / gCellW g))
      bar = scroller g rowRect buf1
      hbar = hscroller g rowRect buf1

  -- The pointer: a press starts a selection or takes a thumb, and a held
  -- button carries on with whichever it started.
  let (drag1, bufPointed, scrollY1)
        | pressedIn MouseLeft inp && overBar =
            let grab = thumbGrab bar (edScrollY ed0) localY
             in (DragThumb grab, buf1, thumbScroll bar grab localY)
        | pressedIn MouseLeft inp && overHBar =
            -- A press on the lane brings the thumb to the pointer, as the
            -- upright bar's does.
            let grab = thumbGrab hbar (realToFrac (edScrollX ed0)) localX
             in (DragThumbX grab, buf1, edScrollY ed0)
        | pressedIn MouseLeft inp && overGutter =
            -- A press on a line's number selects the line; with Shift, the
            -- lines from the selection's anchor to it.
            let ln = pointedLine (edScrollY ed0)
                from = if modShift (inputModifiers inp) then B.lineOf buf1 (B.bufAnchor buf1) else ln
             in (DragLines from, B.selectLines from ln buf1, edScrollY ed0)
        | pressedIn MouseLeft inp && inside =
            -- The click count is the press's alone: the frames that hold the
            -- button report one click, so what the press took is kept in the
            -- drag, which goes on by words or by lines.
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
            -- A right press outside the selection moves the caret there, so
            -- that the menu it opens acts on what is under the pointer.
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
      -- Vim settles what was done to the text while it had the keyboard: what
      -- the pointer selected is its visual mode, and where it put the
      -- caret is on a character.
      (vim2, buf2) = case vim1 of
        Just vim | focused -> first Just (vimSettle (drag1 /= DragNone) vim bufPointed)
        _ -> (vim1, bufPointed)
      block = vim2 >>= (`vimBlock` buf2)
      -- What the pointer did to the text, or the editor losing the keyboard,
      -- closes the menu.
      menu2
        | focused && typing vim2 && B.bufCursor buf2 == B.bufCursor buf1 && B.bufVersion buf2 == B.bufVersion buf1 = menu1
        | otherwise = Nothing
      -- Past the top or bottom edge the view follows the pointer.
      edgeScrolled =
        let over
              | localY < 0 = realToFrac (localY / gLineH g)
              | localY > rectH rect = realToFrac ((localY - rectH rect) / gLineH g)
              | otherwise = 0
         in edScrollY ed0 + clamp (-3) 3 (over * 0.5)
      selecting = isSelect drag1 || isWords drag1 || isLines drag1
      autoScrolling = selecting && (localY < 0 || localY > rectH rect)

      -- The wheel, three lines a notch; with Shift it scrolls sideways. A
      -- sideways thumb held has the say over both, and goes where the
      -- pointer takes it.
      V2 wheelX wheelY = if inside then inputScroll inp else V2 0 0
      shift = modShift (inputModifiers inp)
      scrollY2 = scrollY1 + realToFrac (if shift then 0 else wheelY) * 3
      scrollX2 = case drag1 of
        DragThumbX grab -> realToFrac (thumbScroll hbar grab localX)
        _ -> edScrollX ed0 + (wheelX + (if shift then wheelY else 0)) * 3 * gCellW g

      -- Follow the caret when it moved, and then keep the scroll within bounds.
      -- The caret the view follows is vim's block, where it draws one: in
      -- visual mode the buffer's own is past it, or on the line after.
      caretAt = fromMaybe (B.bufCursor buf2) block
      caretMoved =
        B.bufCursor buf2 /= B.bufCursor buf0
          || B.bufVersion buf2 /= B.bufVersion buf0
          || block /= (edVim ed0 >>= (`vimBlock` buf0))
          || edReveal ed0
      cLine = B.lineOf buf2 caretAt
      cCol = caretAt - B.lineStart buf2 cLine
      cCell = B.colToVisual buf2 cLine cCol
      viewL = viewLinesOf g rowRect
      followY y
        | not caretMoved || autoScrolling || isLines drag1 = y
        | otherwise = followRow cLine viewL y
      caretPx = fromIntegral cCell * gCellW g
      tw = textWidth g rowRect
      -- A drag over the line numbers leaves the caret on the line after the
      -- ones it took, which is no reason to scroll there.
      followX x
        | not caretMoved || isLines drag1 = x
        | caretPx < x = max 0 (caretPx - 4 * gCellW g)
        | caretPx > x + tw - 2 * gCellW g = caretPx - tw + 6 * gCellW g
        | otherwise = x
      scrollY3 = clamp 0 (maxScrollY g rowRect buf2) (followY scrollY2)
      scrollX3 = clamp 0 (maxScrollX g rowRect buf2) (followX scrollX2)

  when autoScrolling (wakeAfter 0.03)

  -- The lexer state the first line on screen starts in.
  let lexCache = lexCacheFor ed0 buf0 buf2 (floor scrollY3)
      (_, _, lexStart) = lexCache

  -- The caret shows for half a second after it moved and blinks from then on,
  -- a frame for each blink and none in between. With vim's keys it holds
  -- steady, and asks for no frames at all.
  let epoch = if caretMoved || drag1 /= DragNone then now else edBlinkEpoch ed0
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
      , efThumbHot = overBar || isThumb drag1
      , efThumbXHot = overHBar || isThumbX drag1
      , efBlock = block
      }
  where
    blinkPeriod = 0.53 :: Double
    isThumb = \case DragThumb _ -> True; _ -> False
    isThumbX = \case DragThumbX _ -> True; _ -> False
    isLines = \case DragLines _ -> True; _ -> False
    isWords = \case DragWords _ _ -> True; _ -> False
    isSelect = \case DragSelect _ -> True; _ -> False

--------------------------------------------------------------------------------
-- The lexer's cache
--------------------------------------------------------------------------------

-- | The cached lexer state, brought to the first line on screen. A cache
-- from before an edit stands when the edit was below the line it is for; a
-- view that jumped far restarts a little above itself, in the normal state,
-- which is a guess that a block comment longer than that defeats.
lexCacheFor :: Editor -> Buffer -> Buffer -> Int -> (Int, Int, LexState)
lexCacheFor ed before after firstLine
  | stateless = (version, firstLine, LexNormal)
  | usable && cLine <= firstLine = (version, firstLine, advance cLine cState firstLine)
  | otherwise =
      let from = max 0 (firstLine - lookBack)
       in (version, firstLine, advance from LexNormal firstLine)
  where
    lang = edLang ed
    stateless = isNothing (langBlockComment lang) && null (langMultiStrings lang) && not (langStringGaps lang)
    version = B.bufVersion after
    (cVersion, cLine, cState) = edLexCache ed
    editLine = minimum [B.lineOf b o | b <- [before, after], o <- [B.bufCursor b, B.bufAnchor b]]
    usable =
      cVersion >= 0
        && firstLine - cLine <= 4 * lookBack
        && (cVersion == version || (cVersion == B.bufVersion before && editLine > cLine))
    lookBack = 500
    advance !ln !st !to
      | ln >= to = st
      | B.isLongLine after ln = advance (ln + 1) st to
      | otherwise = advance (ln + 1) (lexState lang st (B.lineText after ln)) to
