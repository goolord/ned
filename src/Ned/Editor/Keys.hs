-- | Non-Vim editor keybindings, completion menu keys, and clipboard operations.
module Ned.Editor.Keys
  ( applyKeys
  , completionKeys
  , clipboardCopy
  , clipboardCut
  , clipboardPaste
  ) where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Maybe (isJust)
import qualified Data.Text as T
import NanoUI
import NanoUI.Input (foldInputKeys)
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import Ned.Complete
import Ned.Highlight (Lang)

-- | Apply editing keys and typed characters to the buffer (AltGr arrives as Ctrl+Alt).
applyKeys :: Input -> Int -> Buffer -> NanoUI Buffer
applyKeys inp page buf0
  | ctrl && not alt = foldM (flip chord) buf1 [c | KeyChar c <- toList (inputKeys inp)]
  | otherwise = pure (B.insertText (T.filter (>= ' ') (inputChars inp)) buf1)
  where
    mods = inputModifiers inp
    shift = modShift mods
    ctrl = modCtrl mods
    alt = modAlt mods
    buf1 = foldInputKeys key buf0 (inputKeys inp)

    key b = \case
      KeyLeft -> (if ctrl then B.moveWordLeft else B.moveLeft) shift b
      KeyRight -> (if ctrl then B.moveWordRight else B.moveRight) shift b
      KeyUp -> (if alt then B.moveLines (negate page) else B.moveUp) shift b
      KeyDown -> (if alt then B.moveLines page else B.moveDown) shift b
      KeyHome -> (if ctrl then B.moveDocStart else B.moveHome) shift b
      KeyEnd -> (if ctrl then B.moveDocEnd else B.moveEnd) shift b
      KeyBackspace -> (if ctrl then B.deleteWordBack else B.backspace) b
      KeyDelete -> (if ctrl then B.deleteWordForward else B.deleteForward) b
      KeyEnter -> B.newline b
      KeyTab
        | ctrl || alt -> b
        | shift -> B.unindentKey b
        | otherwise -> B.indentKey b
      KeyPageUp | not ctrl -> B.moveLines (negate page) shift b
      KeyPageDown | not ctrl -> B.moveLines page shift b
      KeyEscape -> B.setCursor False (B.bufCursor b) b
      _ -> b

    chord c b = case c of
      'a' -> pure (B.selectAll b)
      'z' | shift -> pure (B.redo b)
      'z' -> pure (B.undo b)
      'y' -> pure (B.redo b)
      'c' -> clipboardCopy b
      'x' -> clipboardCut b
      'v' -> clipboardPaste b
      _ -> pure b

data MenuKey = MenuOpen | MenuStep !Int | MenuAccept | MenuCancel

-- | Handle completion menu navigation/open keys; returns 'Nothing' to fall through to normal editing.
completionKeys :: Bool -> Input -> (Buffer -> Source) -> Lang -> Maybe Completion -> Buffer -> Maybe (Maybe Completion, Buffer)
completionKeys vim inp sourceFor lang menu0 buf0 = do
  (action, n) <- pressed
  case (menu1, action) of
    (Just m, MenuStep by) -> Just (first Just (stepCompletion (by * n) m buf1))
    (Just m, MenuAccept) | cmPicked m >= 0 -> Just (Nothing, buf1)
    (Just m, MenuCancel) -> Just (Nothing, cancelCompletion m buf1)
    (Nothing, MenuOpen) -> do
      (m, b) <- openCompletion (sourceFor buf1) lang buf1
      pure (maybe (Nothing, b) (\m' -> first Just (stepCompletion (n - 1) m' b)) m)
    _ -> Nothing
  where
    mods = inputModifiers inp
    noMods = not (modShift mods || modCtrl mods || modAlt mods)
    shiftOnly = modShift mods && not (modCtrl mods) && not (modAlt mods)
    ctrlOnly = modCtrl mods && not (modShift mods) && not (modAlt mods)
    typed = T.filter (>= ' ') (inputChars inp)
    buf1 = B.insertText typed buf0
    menu1 = if T.null typed then menu0 else menu0 >>= \m -> settleCompletion lang m buf0 buf1
    open = isJust menu1
    pressed = case foldInputKeys (flip (:)) [] (inputKeys inp) of
      k : rest -> (,1 + length (takeWhile (== k) rest)) <$> meaning k
      [] -> Nothing
    meaning = \case
      KeyTab | noMods -> Just (if open then MenuStep 1 else MenuOpen)
      KeyTab | shiftOnly && open -> Just (MenuStep (-1))
      KeyDown | noMods && open -> Just (MenuStep 1)
      KeyUp | noMods && open -> Just (MenuStep (-1))
      KeyChar c | (c == 'n' || c == 'p') && ctrlOnly && not open && vim -> Just MenuOpen
      KeyChar 'n' | ctrlOnly && open -> Just (MenuStep 1)
      KeyChar 'p' | ctrlOnly && open -> Just (MenuStep (-1))
      KeyChar 'e' | ctrlOnly && open -> Just MenuCancel
      KeyEnter | noMods && open -> Just MenuAccept
      _ -> Nothing

-- | Copy, cut, and paste using the system clipboard (copies/cuts the current line when nothing is selected).
clipboardCopy, clipboardCut, clipboardPaste :: Buffer -> NanoUI Buffer
clipboardCopy b = b <$ copyFrom (orLine b)
clipboardCut b = do
  copied <- copyFrom (orLine b)
  pure (if copied then B.deleteSelection (orLine b) else b)
clipboardPaste b = maybe b (`B.insertText` b) <$> getClipboard

copyFrom :: Buffer -> NanoUI Bool
copyFrom b =
  let t = B.selectedText b
   in if T.null t then pure False else setClipboard t

orLine :: Buffer -> Buffer
orLine b = if B.hasSelection b then b else B.selectLineAt (B.bufCursor b) b
