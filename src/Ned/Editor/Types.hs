-- | What the editor keeps between frames.
--
-- An 'Editor' is the buffer, where the view is scrolled to, and a handful of
-- answers a frame works out that the next one needs: what the pointer is in
-- the middle of dragging, when the caret last moved, where the lexer had got
-- to. A frame takes one of these and gives the next one back; nothing here
-- draws or reads input.
module Ned.Editor.Types
  ( Editor (..)
  , Drag (..)
  , newEditor
  , revealCaret
  , defaultFontSize
  , clampFontSize
  ) where

import Ned.Buffer (Buffer)
import Ned.Complete (Completion)
import Ned.Editor.Vim (Vim)
import Ned.Highlight (Lang, LexState (..))

data Drag
  = DragNone
  | -- | Selecting text, from the offset the press left the anchor at. The
    -- drag keeps it rather than the buffer, whose anchor vim's visual mode
    -- puts at the left of what it selects: a selection a character left of
    -- the press would take its anchor that character along with it.
    DragSelect !Int
  | -- | Selecting by words, on from the word a double click took.
    DragWords !Int !Int
  | -- | Selecting whole lines from the gutter, starting at this line.
    DragLines !Int
  | -- | Holding the scrollbar's thumb, this far below its top.
    DragThumb !Float
  | -- | Holding the sideways bar's thumb, this far right of its left.
    DragThumbX !Float
  deriving (Eq)

data Editor = Editor
  { edBuffer :: !Buffer
  , edLang :: !Lang
  , edScrollY :: !Double
  -- ^ The line at the top of the view; its fraction is how far that line is
  -- scrolled out.
  , edScrollX :: !Float
  -- ^ Pixels.
  , edFontSize :: !Float
  , edDrag :: !Drag
  , edBlinkEpoch :: !Double
  -- ^ When the caret last moved: it shows steadily from then, and blinks after.
  , edLexCache :: !(Int, Int, LexState)
  -- ^ A version of the text, a line, and the lexer state that line starts in.
  , edReveal :: !Bool
  -- ^ Asks the next frame to scroll the caret into view.
  , edViewLines :: !Int
  -- ^ Whole lines that fit the view, as of the last frame.
  , edPressed :: !Bool
  -- ^ Whether the pointer went down on the editor this frame.
  , edShowWhitespace :: !Bool
  -- ^ Whether the indentation of a line is drawn: a dot a space, a rule a tab.
  , edVim :: !(Maybe Vim)
  -- ^ Vim's modes, while the keys are vim's.
  , edCompletion :: !(Maybe Completion)
  -- ^ The menu of words for the one before the caret, while it is open.
  }

defaultFontSize :: Float
defaultFontSize = 15

-- | A text size kept to what the zoom goes between.
clampFontSize :: Float -> Float
clampFontSize = max 8 . min 48

newEditor :: Lang -> Buffer -> Editor
newEditor lang buf =
  Editor
    { edBuffer = buf
    , edLang = lang
    , edScrollY = 0
    , edScrollX = 0
    , edFontSize = defaultFontSize
    , edDrag = DragNone
    , edBlinkEpoch = 0
    , edLexCache = (-1, 0, LexNormal)
    , edReveal = True
    , edViewLines = 1
    , edPressed = False
    , edShowWhitespace = True
    , edVim = Nothing
    , edCompletion = Nothing
    }

-- | Have the next frame scroll the caret into view.
revealCaret :: Editor -> Editor
revealCaret ed = ed {edReveal = True}
