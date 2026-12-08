-- | Non-Vim editor keybindings, completion menu keys, and clipboard operations.
module Ned.Editor.Keys
  ( Keymap (..)
  , hostKeymap
  , isPrimary
  , applyKeys
  , applyKeysWith
  , completionKeys
  , completionKeysWith
  , clipboardCopy
  , clipboardCut
  , clipboardPaste
  ) where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import NanoUI
import NanoUI.Input (foldInputKeys)
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import Ned.Complete
import Ned.Highlight (Lang)

-- | Platform keybinding convention ('Mac' uses Command/Option; 'Standard' uses Ctrl).
data Keymap = Standard | Mac
  deriving (Eq, Show)

hostKeymap :: Keymap
hostKeymap = if modSuper primaryModifiers then Mac else Standard

-- | Whether the keymap's primary editing modifier (Command on macOS, Ctrl elsewhere) is held without Alt or the other command modifier.
isPrimary :: Keymap -> Modifiers -> Bool
isPrimary km m = not (modAlt m) && case km of
  Mac -> modSuper m && not (modCtrl m)
  Standard -> modCtrl m && not (modSuper m)

-- | Apply editing keys and typed characters to the buffer (AltGr arrives as Ctrl+Alt;
-- on macOS, Command is the editing modifier and Option jumps/deletes by word).
applyKeys :: Input -> Int -> Buffer -> NanoUI Buffer
applyKeys = applyKeysWith hostKeymap getClipboard setClipboard

-- | Keymap-parameterized 'applyKeys' with injectable clipboard callbacks for headless tests.
applyKeysWith :: Monad m => Keymap -> m (Maybe Text) -> (Text -> m Bool) -> Input -> Int -> Buffer -> m Buffer
applyKeysWith km clipGet clipSet inp page buf0
  | isPrimary km mods = foldM (flip chord) buf1 [c | KeyChar c <- toList (inputKeys inp)]
  | ctrl && not alt || super = pure buf1
  | otherwise = pure (B.insertText (T.filter (>= ' ') (inputChars inp)) buf1)
  where
    mods@Modifiers {modShift = shift, modCtrl = ctrl, modAlt = alt, modSuper = super} = inputModifiers inp
    macCmd = km == Mac && super
    jump = if km == Mac then alt else ctrl
    buf1 = foldInputKeys key buf0 (inputKeys inp)

    reach line word char
      | macCmd = line
      | jump = word
      | otherwise = char

    key b = \case
      KeyLeft -> reach B.moveHome B.moveWordLeft B.moveLeft shift b
      KeyRight -> reach B.moveEnd B.moveWordRight B.moveRight shift b
      KeyUp -> (if macCmd then B.moveDocStart else if alt then B.moveLines (negate page) else B.moveUp) shift b
      KeyDown -> (if macCmd then B.moveDocEnd else if alt then B.moveLines page else B.moveDown) shift b
      KeyHome -> (if macCmd || jump then B.moveDocStart else B.moveHome) shift b
      KeyEnd -> (if macCmd || jump then B.moveDocEnd else B.moveEnd) shift b
      KeyBackspace -> reach B.deleteLineStart B.deleteWordBack B.backspace b
      KeyDelete -> reach B.deleteLineEnd B.deleteWordForward B.deleteForward b
      KeyEnter -> B.newline b
      KeyTab
        | ctrl || alt || super -> b
        | shift -> B.unindentKey b
        | otherwise -> B.indentKey b
      KeyPageUp | not ctrl && not super -> B.moveLines (negate page) shift b
      KeyPageDown | not ctrl && not super -> B.moveLines page shift b
      KeyEscape -> B.setCursor False (B.bufCursor b) b
      _ -> b

    chord = \case
      'a' -> pure . B.selectAll
      'z' | shift -> pure . B.redo
      'z' -> pure . B.undo
      'y' -> pure . B.redo
      'c' -> copyWith clipSet
      'x' -> cutWith clipSet
      'v' -> pasteWith clipGet
      _ -> pure

data MenuKey = MenuOpen | MenuStep !Int | MenuAccept | MenuCancel

-- | Handle completion menu navigation/open keys; returns 'Nothing' to fall through to normal editing.
completionKeys :: Bool -> Input -> (Buffer -> Source) -> Lang -> Maybe Completion -> Buffer -> Maybe (Maybe Completion, Buffer)
completionKeys = completionKeysWith noContextual

-- | Like 'completionKeys', with an optional context-aware completer.
completionKeysWith :: Contextual -> Bool -> Input -> (Buffer -> Source) -> Lang -> Maybe Completion -> Buffer -> Maybe (Maybe Completion, Buffer)
completionKeysWith contextual vim inp sourceFor lang menu0 buf0 = do
  (action, n) <- pressed
  case (menu1, action) of
    (Just m, MenuStep by) -> Just (first Just (stepCompletion (by * n) m buf1))
    (Just m, MenuAccept) | cmPicked m >= 0 -> Just (Nothing, buf1)
    (Just m, MenuCancel) -> Just (Nothing, cancelCompletion m buf1)
    (Nothing, MenuOpen) -> do
      (m, b) <- openCompletionWith contextual (sourceFor buf1) lang buf1
      pure (maybe (Nothing, b) (\m' -> first Just (stepCompletion (n - 1) m' b)) m)
    _ -> Nothing
  where
    mods = inputModifiers inp
    noMods = mods == noModifiers
    shiftOnly = mods == noModifiers {modShift = True}
    ctrlOnly = mods == noModifiers {modCtrl = True}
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
clipboardCopy = copyWith setClipboard
clipboardCut = cutWith setClipboard
clipboardPaste = pasteWith getClipboard

copyWith, cutWith :: Monad m => (Text -> m Bool) -> Buffer -> m Buffer
copyWith clipSet b = b <$ copyFromWith clipSet (orLine b)
cutWith clipSet b = do
  copied <- copyFromWith clipSet (orLine b)
  pure (if copied then B.deleteSelection (orLine b) else b)

pasteWith :: Monad m => m (Maybe Text) -> Buffer -> m Buffer
pasteWith clipGet b = maybe b (`B.insertText` b) <$> clipGet

copyFromWith :: Monad m => (Text -> m Bool) -> Buffer -> m Bool
copyFromWith clipSet b =
  let t = B.selectedText b
   in if T.null t then pure False else clipSet t

orLine :: Buffer -> Buffer
orLine b = if B.hasSelection b then b else B.selectLineAt (B.bufCursor b) b
