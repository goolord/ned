-- | Persistent per-tab editor state.
module Ned.Editor.Types
  ( Editor (..)
  , Drag (..)
  , newEditor
  , revealCaret
  , defaultFontSize
  , clampFontSize
  ) where

import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM
import Data.Text (Text)
import Ned.Buffer (Buffer)
import Ned.Complete (Completion)
import Ned.Editor.Vim (Vim)
import Ned.Highlight (Lang, LexState, Span)
import Ned.Text (clamp)

data Drag
  = DragNone
  | DragSelect !Int     -- ^ Anchor offset at press (kept outside buffer for Vim visual-mode drags).
  | DragWords !Int !Int -- ^ Initial double-clicked word range.
  | DragLines !Int      -- ^ Initial gutter-clicked line.
  | DragThumb !Float    -- ^ Vertical scrollbar grab offset.
  | DragThumbX !Float   -- ^ Horizontal scrollbar grab offset.
  deriving (Eq)

data Editor = Editor
  { edBuffer :: !Buffer
  , edLang :: !Lang
  , edScrollY :: !Double          -- ^ Top line index (fractional for smooth scrolling).
  , edScrollX :: !Float           -- ^ Horizontal scroll offset in pixels.
  , edFontSize :: !Float
  , edDrag :: !Drag
  , edBlinkEpoch :: !Double       -- ^ Timestamp of last caret activity for blink phase reset.
  , edLexCache :: !(Int, IntMap LexState) -- ^ Cached @(bufVersion, line -> lexState)@ checkpoints.
  , edRowCache :: !(Int, Text, IntMap (LexState, Text, [Span], LexState)) -- ^ Cached lexed visible rows.
  , edReveal :: !Bool             -- ^ Scroll caret into view on the next frame.
  , edViewLines :: !Int           -- ^ Whole visible lines from the last frame.
  , edPressed :: !Bool            -- ^ Pointer went down on the editor this frame.
  , edShowWhitespace :: !Bool
  , edVim :: !(Maybe Vim)
  , edCompletion :: !(Maybe Completion)
  }

defaultFontSize :: Float
defaultFontSize = 15

clampFontSize :: Float -> Float
clampFontSize = clamp 8 48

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
    , edLexCache = (-1, IM.empty)
    , edRowCache = (-1, "", IM.empty)
    , edReveal = True
    , edViewLines = 1
    , edPressed = False
    , edShowWhitespace = True
    , edVim = Nothing
    , edCompletion = Nothing
    }

revealCaret :: Editor -> Editor
revealCaret ed = ed {edReveal = True}
