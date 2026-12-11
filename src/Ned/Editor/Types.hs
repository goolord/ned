-- | Persistent per-tab editor state.
module Ned.Editor.Types
  ( Editor (..)
  , Drag (..)
  , CodeRun (..)
  , CachedRow (..)
  , newEditor
  , revealCaret
  , defaultFontSize
  , clampFontSize
  ) where

import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM
import Data.Primitive.SmallArray (SmallArray)
import Data.Text (Text)
import NanoUI.Widgets.Custom (DrawOp)
import Ned.Buffer (Buffer)
import Ned.Complete (Completion)
import Ned.Editor.Vim (Vim)
import Ned.Highlight (Lang, LexState, Span, TokenKind)
import Ned.Text (clamp)
import Ned.Widget (SmoothAxis, stillAxis)

-- | Pre-split non-whitespace token run on a cached source line.
data CodeRun = CodeRun
  { runCell :: {-# UNPACK #-} !Int
  , runLen :: {-# UNPACK #-} !Int
  , runSimple :: !Bool
  , runKind :: !TokenKind
  , runText :: !Text
  }

-- | Cached lexing, pre-split token runs, indentation width, and optional
-- pre-built DrawOps for one visible line.
data CachedRow = CachedRow
  { crIn :: !LexState
  , crText :: !Text
  , crSpans :: ![Span]
  , crOut :: !LexState
  , crLeadCells :: {-# UNPACK #-} !Int
  , crRuns :: !(SmallArray CodeRun)
  , crAllCacheable :: !Bool
  , crLineOps :: !(Maybe (Float, Float, Float, Float, Bool, SmallArray DrawOp))
  }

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
  , edSmoothY :: !SmoothAxis      -- ^ Smooth vertical scroll spring state (in lines).
  , edSmoothX :: !SmoothAxis      -- ^ Smooth horizontal scroll spring state (in logical pixels).
  , edFontSize :: !Float
  , edDrag :: !Drag
  , edBlinkEpoch :: !Double       -- ^ Timestamp of last caret activity for blink phase reset.
  , edLexCache :: !(Int, IntMap LexState) -- ^ Cached @(bufVersion, line -> lexState)@ checkpoints.
  , edRowCache :: !(Int, Text, IntMap CachedRow) -- ^ Cached lexed visible rows.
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
    , edSmoothY = stillAxis 0
    , edSmoothX = stillAxis 0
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
