-- | Word completion sources and menu state.
module Ned.Complete
  ( -- * Sources
    Candidate (..)
  , Source
  , bufferSource
  , buffersSource
  , keywordSource
  , gather
  , answers

    -- * Word extraction
  , identChar
  , wordsIn
  , wordBefore

    -- * Completion menu
  , Completion (..)
  , openCompletion
  , stepCompletion
  , cancelCompletion
  , settleCompletion
  , menuLimit
  ) where

import Control.Monad (guard)
import Data.Char (isAlphaNum, isDigit, isUpper)
import Data.List (sortOn)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import Ned.Highlight (Lang (..))

--------------------------------------------------------------------------------
-- Sources
--------------------------------------------------------------------------------

data Candidate = Candidate
  { candWord :: !Text
  , candNote :: !Text -- ^ Source label (e.g. filename or @"keyword"@); empty for current buffer.
  }
  deriving (Eq, Show)

-- | Lazily produces completion candidates for a typed prefix, best first.
type Source = Text -> [Candidate]

-- | True if @w@ strictly extends @typed@ using smart-case prefix matching.
answers :: Text -> Text -> Bool
answers typed w = T.length w > T.length typed && startsWith typed w

startsWith :: Text -> Text -> Bool
startsWith typed w
  | T.any isUpper typed = typed `T.isPrefixOf` w
  | otherwise = typed `T.isPrefixOf` T.toLower (T.take (T.length typed) w)

nearLines, farLines :: Int
nearLines = 5000
farLines = 20000

-- | Words in the active buffer ordered outward from the caret, excluding the word at the caret.
bufferSource :: Lang -> Buffer -> Source
bufferSource lang b typed =
  [ Candidate w T.empty
  | ln <- outward
  , not (B.isLongLine b ln)
  , (col, w) <- lineWords ln
  , not (ln == cl && col <= cc && cc <= col + T.length w)
  , answers typed w
  ]
  where
    (cl, cc) = B.cursorPosition b
    n = B.lineCount b
    outward = cl : concat [[l | l <- [cl - d, cl + d], l >= 0, l < n] | d <- [1 .. min nearLines (max cl (n - cl))]]
    lineWords ln
      | ln == cl = sortOn (\(col, _) -> abs (col - cc)) (wordsIn lang (B.lineText b ln))
      | otherwise = wordsIn lang (B.lineText b ln)

buffersSource :: [(Text, Lang, Buffer)] -> Source
buffersSource docs typed =
  [ Candidate w name
  | (name, lang, b) <- docs
  , ln <- [0 .. min farLines (B.lineCount b) - 1]
  , not (B.isLongLine b ln)
  , (_, w) <- wordsIn lang (B.lineText b ln)
  , answers typed w
  ]

keywordSource :: Lang -> Source
keywordSource lang typed =
  [Candidate w "keyword" | w <- Set.toAscList (langKeywords lang), answers typed w]
    <> [Candidate w "type" | w <- Set.toAscList (langTypes lang), answers typed w]
    <> [Candidate w "builtin" | w <- Set.toAscList (langBuiltins lang), answers typed w]

-- | Deduplicate candidates from @source@, capped at 'poolLimit'.
gather :: Source -> Text -> [Candidate]
gather source typed = take poolLimit (go Set.empty (source typed))
  where
    go _ [] = []
    go seen (c : cs)
      | Set.member (candWord c) seen = go seen cs
      | otherwise = c : go (Set.insert (candWord c) seen) cs

poolLimit :: Int
poolLimit = 500

--------------------------------------------------------------------------------
-- Word extraction
--------------------------------------------------------------------------------

identChar :: Lang -> Char -> Bool
identChar lang c = isAlphaNum c || c == '_' || c `elem` langIdentExtra lang

-- | Extract @(col, word)@ pairs from a line, skipping leading quotes and numeric literals.
wordsIn :: Lang -> Text -> [(Int, Text)]
wordsIn lang = go 0
  where
    ident = identChar lang
    go !col t
      | T.null t = []
      | otherwise =
          let (gap, rest) = T.span (not . ident) t
              (run, rest') = T.span ident rest
              at = col + T.length gap
              quotes = T.length (T.takeWhile (== '\'') run)
              w = T.drop quotes run
              next = go (at + T.length run) rest'
           in case T.uncons w of
                Just (h, _) | not (isDigit h) -> (at + quotes, w) : next
                _ -> next

-- | Identifier immediately before the caret and its buffer start offset.
wordBefore :: Lang -> Buffer -> Maybe (Int, Text)
wordBefore lang b = case wordsIn lang run of
  [(col, w)] | col + T.length w == T.length run -> Just (B.bufCursor b - T.length w, w)
  _ -> Nothing
  where
    (ln, col0) = B.cursorPosition b
    run = T.takeWhileEnd (identChar lang) (B.lineWindow b ln (max 0 (col0 - 256)) col0)

--------------------------------------------------------------------------------
-- Completion menu
--------------------------------------------------------------------------------

data Completion = Completion
  { cmStart :: !Int
  , cmOrigin :: !Text              -- ^ Prefix when the menu opened.
  , cmTyped :: !Text               -- ^ Current typed prefix (restored on cancel).
  , cmPool :: !(V.Vector Candidate) -- ^ Candidates matching 'cmOrigin'.
  , cmShown :: !(V.Vector Candidate) -- ^ Candidates matching 'cmTyped'.
  , cmPicked :: !Int               -- ^ Active candidate index, or -1 for 'cmTyped'.
  }

menuLimit :: Int
menuLimit = 10

-- | Insert the first completion and open the menu (or omit the menu if unique).
openCompletion :: Source -> Lang -> Buffer -> Maybe (Maybe Completion, Buffer)
openCompletion source lang b = do
  guard (not (B.hasSelection b))
  (start, typed) <- wordBefore lang b
  let pool = V.fromList (gather source typed)
      menu = Completion start typed typed pool pool (-1)
  guard (not (V.null pool))
  let (menu', b') = stepCompletion 1 menu b
  pure (if V.length pool == 1 then Nothing else Just menu', b')

-- | Cycle the selected candidate by @by@ steps, wrapping through the typed text at -1.
stepCompletion :: Int -> Completion -> Buffer -> (Completion, Buffer)
stepCompletion by m b = (m {cmPicked = picked}, B.completeWord (cmStart m) (B.bufCursor b) word b)
  where
    n = V.length (cmShown m)
    picked = ((cmPicked m + 1 + by) `mod` (n + 1)) - 1
    word = if picked < 0 then cmTyped m else candWord (cmShown m V.! picked)

cancelCompletion :: Completion -> Buffer -> Buffer
cancelCompletion m b
  | cmPicked m < 0 = b
  | otherwise = B.completeWord (cmStart m) (B.bufCursor b) (cmTyped m) b

-- | Reconcile an open menu after a non-menu buffer change; closes on cursor jump or mismatch.
settleCompletion :: Lang -> Completion -> Buffer -> Buffer -> Maybe Completion
settleCompletion lang m before after
  | B.bufVersion after == B.bufVersion before = m <$ guard (B.bufCursor after == B.bufCursor before)
  | otherwise = do
      guard (not (B.hasSelection after))
      (start, typed) <- wordBefore lang after
      guard (start == cmStart m && startsWith (cmOrigin m) typed)
      let shown = V.filter (answers typed . candWord) (cmPool m)
      guard (not (V.null shown))
      pure m {cmTyped = typed, cmShown = shown, cmPicked = -1}
