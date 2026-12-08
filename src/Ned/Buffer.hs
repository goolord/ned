-- | Rope-backed text buffer with cursor, selection, undo history, and search.
-- All offsets are in Unicode code points ('Chars').
module Ned.Buffer
  ( -- * Buffers
    Buffer
  , empty
  , fromText
  , bufRope
  , bufCursor
  , bufAnchor
  , bufVersion
  , isDirty
  , markSaved
  , usesTabs
  , setUsesTabs

    -- * Geometry
  , size
  , lineCount
  , lineOf
  , lineStart
  , lineLength
  , lineText
  , lineWindow
  , firstNonBlank
  , textAfter
  , textBefore
  , isLongLine
  , widestLine
  , cursorPosition
  , colToVisual
  , visualToCol
  , offsetAt

    -- * Selection
  , hasSelection
  , selectionRange
  , selectedText
  , selectAll
  , selectWordAt
  , wordRangeAt
  , selectWordsFrom
  , selectLineAt
  , selectLines
  , setCursor
  , placeCaret

    -- * Movement
  , moveLeft
  , moveRight
  , moveUp
  , moveDown
  , moveLines
  , moveHome
  , moveEnd
  , moveWordLeft
  , moveWordRight
  , moveDocStart
  , moveDocEnd
  , gotoLine

    -- * Editing
  , insertText
  , newline
  , backspace
  , deleteForward
  , deleteWordBack
  , deleteWordForward
  , deleteLineStart
  , deleteLineEnd
  , deleteSelection
  , replace
  , completeWord
  , indentUnit
  , indentKey
  , unindentKey

    -- * History
  , undo
  , redo
  , canUndo
  , canRedo

    -- * Search
  , Matching (..)
  , matchesIn
  , countMatches
  , selectsMatch
  , findNext
  , findPrev
  ) where

import Control.Applicative ((<|>))
import Data.Char (isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.NanoRope.Measured (Position (..), Rope, Unit (..))
import qualified Data.Text.NanoRope.Measured as Rope
import Ned.Text (Width, cellOfCol, cellsAt, clamp, classOf, foldCase, indentOf, longLineLimit, tabWidth, wholeWord, widest)

--------------------------------------------------------------------------------
-- Buffers
--------------------------------------------------------------------------------

data Buffer = Buffer
  { bufRope :: !(Rope Width)
  , bufCursor :: !Int
  , bufAnchor :: !Int
  , bufPrefCol :: !Int -- ^ Target visual column for vertical motion, or -1.
  , bufVersion :: !Int
  , bufNextVersion :: !Int
  , bufSavedVersion :: !Int
  , bufUndo :: ![Snapshot]
  , bufUndoDepth :: !Int
  , bufRedo :: ![Snapshot]
  , bufLastEdit :: !EditKind
  , bufLastEnd :: !Int -- ^ End offset of the previous edit for undo coalescing.
  , bufTabs :: !Bool
  }

data Snapshot = Snapshot
  { snapRope :: !(Rope Width)
  , snapCursor :: !Int
  , snapAnchor :: !Int
  , snapVersion :: !Int
  }

data EditKind = EditOther | EditType | EditSpace | EditBackspace | EditDelete | EditComplete
  deriving (Eq)

-- | Coalesce consecutive edits of the same kind; typing after spaces stays in one undo step.
continuesRun :: EditKind -> EditKind -> Bool
continuesRun _ EditOther = False
continuesRun before EditType = before == EditType || before == EditSpace
continuesRun before kind = before == kind

empty :: Buffer
empty = fromText T.empty

-- | Create a buffer from LF-normalized text, inferring tab indentation from leading lines.
fromText :: Text -> Buffer
fromText t =
  Buffer
    { bufRope = Rope.fromText t
    , bufCursor = 0
    , bufAnchor = 0
    , bufPrefCol = -1
    , bufVersion = 0
    , bufNextVersion = 1
    , bufSavedVersion = 0
    , bufUndo = []
    , bufUndoDepth = 0
    , bufRedo = []
    , bufLastEdit = EditOther
    , bufLastEnd = 0
    , bufTabs = any (T.isPrefixOf "\t") (take 2000 (T.lines (T.take 200000 t)))
    }

isDirty :: Buffer -> Bool
isDirty b = bufVersion b /= bufSavedVersion b

markSaved :: Buffer -> Buffer
markSaved b = b {bufSavedVersion = bufVersion b, bufLastEdit = EditOther}

usesTabs :: Buffer -> Bool
usesTabs = bufTabs

setUsesTabs :: Bool -> Buffer -> Buffer
setUsesTabs t b = b {bufTabs = t}

--------------------------------------------------------------------------------
-- Geometry
--------------------------------------------------------------------------------

size :: Buffer -> Int
size = Rope.length Chars . bufRope

lineCount :: Buffer -> Int
lineCount = Rope.lineCount . bufRope

lineOf :: Buffer -> Int -> Int
lineOf b off = Rope.convert Chars Lines off (bufRope b)

lineStart :: Buffer -> Int -> Int
lineStart b ln
  | ln <= 0 = 0
  | ln >= lineCount b = size b
  | otherwise = Rope.convert Lines Chars ln (bufRope b)

-- | Length of line @ln@ excluding its trailing newline.
lineLength :: Buffer -> Int -> Int
lineLength b ln
  | ln < 0 || ln >= n = 0
  | ln + 1 < n = lineStart b (ln + 1) - 1 - lineStart b ln
  | otherwise = size b - lineStart b ln
  where
    n = lineCount b

isLongLine :: Buffer -> Int -> Bool
isLongLine b ln = lineLength b ln > longLineLimit

widestLine :: Buffer -> Int
widestLine = widest . Rope.measure . bufRope

lineText :: Buffer -> Int -> Text
lineText b ln = Rope.getLine ln (bufRope b)

-- | Slice columns @[c0, c1)@ of line @ln@.
lineWindow :: Buffer -> Int -> Int -> Int -> Text
lineWindow b ln c0 c1 =
  let s = lineStart b ln
      len = lineLength b ln
      from = clamp 0 len c0
      to = clamp from len c1
   in if to <= from then T.empty else Rope.sliceText Chars (s + from) (s + to) (bufRope b)

firstNonBlank :: Buffer -> Int -> Int
firstNonBlank b ln = lineStart b ln + T.length (indentOf (lineWindow b ln 0 longLineLimit))

-- | Zero-based @(line, col)@ of the cursor in code points.
cursorPosition :: Buffer -> (Int, Int)
cursorPosition b =
  let Position ln col = Rope.offsetToPosition Chars Chars (bufCursor b) (bufRope b)
   in (ln, col)

colToVisual :: Buffer -> Int -> Int -> Int
colToVisual b ln col
  | isLongLine b ln = col
  | otherwise = cellOfCol (lineWindow b ln 0 col) col

visualToCol :: Buffer -> Int -> Int -> Int
visualToCol b ln vis
  | isLongLine b ln = clamp 0 (lineLength b ln) vis
  | otherwise = go 0 0 (lineText b ln)
  where
    go !col !v t = case T.uncons t of
      Nothing -> col
      Just (c, rest) ->
        let w = cellsAt v c
         in if vis * 2 < v * 2 + w then col else go (col + 1) (v + w) rest

offsetAt :: Buffer -> Int -> Int -> Int
offsetAt b ln vis =
  let ln' = clamp 0 (lineCount b - 1) ln
   in lineStart b ln' + visualToCol b ln' vis

--------------------------------------------------------------------------------
-- Selection
--------------------------------------------------------------------------------

hasSelection :: Buffer -> Bool
hasSelection b = bufCursor b /= bufAnchor b

selectionRange :: Buffer -> (Int, Int)
selectionRange b = (min (bufCursor b) (bufAnchor b), max (bufCursor b) (bufAnchor b))

selectedText :: Buffer -> Text
selectedText b =
  let (i, j) = selectionRange b
   in if i == j then T.empty else Rope.sliceText Chars i j (bufRope b)

selectAll :: Buffer -> Buffer
selectAll b = moved b {bufAnchor = 0, bufCursor = size b}

setCursor :: Bool -> Int -> Buffer -> Buffer
setCursor extend off b =
  let off' = clamp 0 (size b) off
   in moved b {bufCursor = off', bufAnchor = if extend then bufAnchor b else off'}

-- | Set anchor and cursor while preserving 'bufPrefCol' (used by Vim caret adjustments).
placeCaret :: Int -> Int -> Buffer -> Buffer
placeCaret anchor cursor b =
  b {bufAnchor = clamp 0 (size b) anchor, bufCursor = clamp 0 (size b) cursor, bufLastEdit = EditOther}

moved :: Buffer -> Buffer
moved b = b {bufPrefCol = -1, bufLastEdit = EditOther}

scanWindow :: Int
scanWindow = 1024

textBefore, textAfter :: Buffer -> Int -> Text
textBefore b off = Rope.sliceText Chars (max 0 (off - scanWindow)) off (bufRope b)
textAfter b off = Rope.sliceText Chars off (min (size b) (off + scanWindow)) (bufRope b)

-- | Character-class run containing @off0@ on its line, or @(off, off)@ on an empty line.
wordRangeAt :: Int -> Buffer -> (Int, Int)
wordRangeAt off0 b =
  case nonNl (fst <$> T.uncons after) <|> nonNl (snd <$> T.unsnoc before) of
    Nothing -> (off, off)
    Just k ->
      let same c = c /= '\n' && classOf c == k
       in (off - T.length (T.takeWhileEnd same before), off + T.length (T.takeWhile same after))
  where
    off = clamp 0 (size b) off0
    after = textAfter b off
    before = textBefore b off
    nonNl (Just c) | c /= '\n' = Just (classOf c)
    nonNl _ = Nothing

selectWordAt :: Int -> Buffer -> Buffer
selectWordAt off b =
  let (i, j) = wordRangeAt off b
   in moved b {bufAnchor = i, bufCursor = j}

-- | Extend a word-granularity drag from initial word @(i0, j0)@ to @off@.
selectWordsFrom :: (Int, Int) -> Int -> Buffer -> Buffer
selectWordsFrom (i0, j0) off b =
  let (i, j) = wordRangeAt off b
   in if off < i0
        then moved b {bufAnchor = j0, bufCursor = min i i0}
        else moved b {bufAnchor = i0, bufCursor = max j j0}

selectLineAt :: Int -> Buffer -> Buffer
selectLineAt off b =
  let ln = lineOf b off
   in moved b {bufAnchor = lineStart b ln, bufCursor = lineStart b (ln + 1)}

selectLines :: Int -> Int -> Buffer -> Buffer
selectLines from to b
  | to >= from = moved b {bufAnchor = lineStart b from, bufCursor = lineStart b (to + 1)}
  | otherwise = moved b {bufAnchor = lineStart b (from + 1), bufCursor = lineStart b to}

--------------------------------------------------------------------------------
-- Movement
--------------------------------------------------------------------------------

moveLeft, moveRight :: Bool -> Buffer -> Buffer
moveLeft extend b
  | not extend && hasSelection b = setCursor False (fst (selectionRange b)) b
  | otherwise = setCursor extend (bufCursor b - 1) b
moveRight extend b
  | not extend && hasSelection b = setCursor False (snd (selectionRange b)) b
  | otherwise = setCursor extend (bufCursor b + 1) b

moveUp, moveDown :: Bool -> Buffer -> Buffer
moveUp = moveLines (-1)
moveDown = moveLines 1

moveLines :: Int -> Bool -> Buffer -> Buffer
moveLines n extend b =
  let (ln, col) = cursorPosition b
      vis = if bufPrefCol b >= 0 then bufPrefCol b else colToVisual b ln col
      target = ln + n
      off
        | target < 0 = 0
        | target >= lineCount b = size b
        | otherwise = offsetAt b target vis
   in (setCursor extend off b) {bufPrefCol = vis}

-- | Toggle between the line's first non-blank character and column 0.
moveHome :: Bool -> Buffer -> Buffer
moveHome extend b =
  let (ln, col) = cursorPosition b
      indent = firstNonBlank b ln - lineStart b ln
      col' = if col == indent then 0 else indent
   in setCursor extend (lineStart b ln + col') b

moveEnd :: Bool -> Buffer -> Buffer
moveEnd extend b =
  let (ln, _) = cursorPosition b
   in setCursor extend (lineStart b ln + lineLength b ln) b

wordLeftOf, wordRightOf :: Buffer -> Int -> Int
wordLeftOf b off =
  let before = textBefore b off
      spaces = T.takeWhileEnd isSpace before
      rest = T.dropEnd (T.length spaces) before
      run = case T.unsnoc rest of
        Nothing -> T.empty
        Just (_, c) -> T.takeWhileEnd ((== classOf c) . classOf) rest
   in off - T.length spaces - T.length run
wordRightOf b off =
  let after = textAfter b off
      run = case T.uncons after of
        Just (c, _) | not (isSpace c) -> T.takeWhile ((== classOf c) . classOf) after
        _ -> T.empty
      spaces = T.takeWhile isSpace (T.drop (T.length run) after)
   in off + T.length run + T.length spaces

moveWordLeft, moveWordRight :: Bool -> Buffer -> Buffer
moveWordLeft extend b = setCursor extend (wordLeftOf b (bufCursor b)) b
moveWordRight extend b = setCursor extend (wordRightOf b (bufCursor b)) b

moveDocStart, moveDocEnd :: Bool -> Buffer -> Buffer
moveDocStart extend = setCursor extend 0
moveDocEnd extend b = setCursor extend (size b) b

-- | Move to the start of 1-based line @n@.
gotoLine :: Int -> Buffer -> Buffer
gotoLine n b = setCursor False (lineStart b (clamp 0 (lineCount b - 1) (n - 1))) b

--------------------------------------------------------------------------------
-- Editing
--------------------------------------------------------------------------------

undoLimit :: Int
undoLimit = 2000

edit :: EditKind -> Int -> Int -> Text -> Buffer -> Buffer
edit kind i j t b
  | i >= j && T.null t = b
  | otherwise = commit continues kind (Rope.replace Chars i j t (bufRope b)) end end b
  where
    end = i + T.length t
    continues =
      continuesRun (bufLastEdit b) kind
        && not (hasSelection b)
        && bufLastEnd b == (if kind == EditBackspace || kind == EditComplete then j else i)

commit :: Bool -> EditKind -> Rope Width -> Int -> Int -> Buffer -> Buffer
commit continues kind rope anchor cursor b =
  b
    { bufRope = rope
    , bufCursor = cursor
    , bufAnchor = anchor
    , bufPrefCol = -1
    , bufVersion = bufNextVersion b
    , bufNextVersion = bufNextVersion b + 1
    , bufUndo = undos
    , bufUndoDepth = depth
    , bufRedo = []
    , bufLastEdit = kind
    , bufLastEnd = cursor
    }
  where
    (undos, depth)
      | continues = (bufUndo b, bufUndoDepth b)
      | bufUndoDepth b >= 2 * undoLimit = (current b : take undoLimit (bufUndo b), undoLimit + 1)
      | otherwise = (current b : bufUndo b, bufUndoDepth b + 1)

-- | Insert text (stripping @\\r@) over the current selection; empty input is a no-op.
insertText :: Text -> Buffer -> Buffer
insertText t0 b
  | T.null t = b
  | otherwise = edit kind i j t b
  where
    t = T.filter (/= '\r') t0
    (i, j) = selectionRange b
    kind
      | i /= j || T.length t /= 1 || t == "\n" = EditOther
      | t == " " = EditSpace
      | otherwise = EditType

-- | Insert a newline preserving the current line's leading indentation.
newline :: Buffer -> Buffer
newline b =
  let (i, j) = selectionRange b
      ln = lineOf b i
      col = i - lineStart b ln
      indent = indentOf (lineWindow b ln 0 (min col longLineLimit))
   in edit EditOther i j (T.cons '\n' indent) b

deleteSelection :: Buffer -> Buffer
deleteSelection b =
  let (i, j) = selectionRange b
   in edit EditOther i j T.empty b

replace :: Int -> Int -> Text -> Buffer -> Buffer
replace = edit EditOther

-- | Replace @[i, j)@ with a completion candidate; consecutive steps coalesce into one undo entry.
completeWord :: Int -> Int -> Text -> Buffer -> Buffer
completeWord = edit EditComplete

-- | Delete selection, previous char, or back to the previous tab stop in leading spaces.
backspace :: Buffer -> Buffer
backspace b
  | hasSelection b = deleteSelection b
  | cur == 0 = b
  | otherwise =
      let (ln, col) = cursorPosition b
          lead = lineWindow b ln 0 (min col longLineLimit)
          n
            | col > 0 && col <= longLineLimit && T.all (== ' ') lead = ((col - 1) `rem` tabWidth) + 1
            | otherwise = 1
       in edit EditBackspace (cur - n) cur T.empty b
  where
    cur = bufCursor b

deleteForward :: Buffer -> Buffer
deleteForward b
  | hasSelection b = deleteSelection b
  | otherwise = edit EditDelete (bufCursor b) (min (size b) (bufCursor b + 1)) T.empty b

deleteWordBack, deleteWordForward :: Buffer -> Buffer
deleteWordBack b
  | hasSelection b = deleteSelection b
  | otherwise = edit EditOther (wordLeftOf b (bufCursor b)) (bufCursor b) T.empty b
deleteWordForward b
  | hasSelection b = deleteSelection b
  | otherwise = edit EditOther (bufCursor b) (wordRightOf b (bufCursor b)) T.empty b

deleteLineStart, deleteLineEnd :: Buffer -> Buffer
deleteLineStart b
  | hasSelection b = deleteSelection b
  | otherwise = edit EditOther (lineStart b (lineOf b (bufCursor b))) (bufCursor b) T.empty b
deleteLineEnd b
  | hasSelection b = deleteSelection b
  | otherwise =
      let ln = lineOf b (bufCursor b)
       in edit EditOther (bufCursor b) (lineStart b ln + lineLength b ln) T.empty b

indentUnit :: Buffer -> Text
indentUnit b = if bufTabs b then "\t" else T.replicate tabWidth " "

-- | Line range touched by the selection (excluding a trailing line if selection ends at col 0).
selectedLines :: Buffer -> (Int, Int)
selectedLines b =
  let (i, j) = selectionRange b
      l0 = lineOf b i
      l1 = lineOf b j
   in (l0, if l1 > l0 && j == lineStart b l1 then l1 - 1 else l1)

indentKey :: Buffer -> Buffer
indentKey b
  | l1 > l0 = reindent (const (Just (0, indentUnit b))) b
  | bufTabs b = insertText "\t" b
  | otherwise =
      let (i, j) = selectionRange b
          ln = lineOf b i
          vis = colToVisual b ln (i - lineStart b ln)
       in edit EditOther i j (T.replicate (cellsAt vis '\t') " ") b
  where
    (l0, l1) = selectedLines b

unindentKey :: Buffer -> Buffer
unindentKey = reindent $ \lead ->
  case T.uncons lead of
    Just ('\t', _) -> Just (1, T.empty)
    Just (' ', _) -> Just (T.length (T.takeWhile (== ' ') (T.take tabWidth lead)), T.empty)
    _ -> Nothing

reindent :: (Text -> Maybe (Int, Text)) -> Buffer -> Buffer
reindent f b
  | grown == 0 = b
  | otherwise = commit False EditOther (Rope.replace Chars start stop new (bufRope b)) anchor' cursor' b
  where
    (l0, l1) = selectedLines b
    start = lineStart b l0
    stop = lineStart b l1 + lineLength b l1
    old = Rope.sliceText Chars start stop (bufRope b)
    new = T.intercalate "\n" (map rehead (T.splitOn "\n" old))
    rehead l = maybe l (\(dropN, ins) -> ins <> T.drop dropN l) (f (T.take tabWidth l))
    grown = T.length new - T.length old
    caret = max start (bufCursor b + grown)
    (anchor', cursor')
      | hasSelection b = (start, lineStart b (l1 + 1) + grown)
      | otherwise = (caret, caret)

--------------------------------------------------------------------------------
-- History
--------------------------------------------------------------------------------

canUndo, canRedo :: Buffer -> Bool
canUndo = not . null . bufUndo
canRedo = not . null . bufRedo

restore :: Snapshot -> Buffer -> Buffer
restore s b =
  b
    { bufRope = snapRope s
    , bufCursor = snapCursor s
    , bufAnchor = snapAnchor s
    , bufVersion = snapVersion s
    , bufPrefCol = -1
    , bufLastEdit = EditOther
    }

current :: Buffer -> Snapshot
current b = Snapshot (bufRope b) (bufCursor b) (bufAnchor b) (bufVersion b)

undo :: Buffer -> Buffer
undo b = case bufUndo b of
  [] -> b
  s : rest ->
    (restore s b) {bufUndo = rest, bufUndoDepth = bufUndoDepth b - 1, bufRedo = current b : bufRedo b}

redo :: Buffer -> Buffer
redo b = case bufRedo b of
  [] -> b
  s : rest ->
    (restore s b) {bufRedo = rest, bufUndo = current b : bufUndo b, bufUndoDepth = bufUndoDepth b + 1}

--------------------------------------------------------------------------------
-- Search
--------------------------------------------------------------------------------

searchWindowFor :: Int -> Int
searchWindowFor n = max 65536 (2 * n)

data Matching = Matching
  { matchExact :: !Bool
  , matchWord :: !Bool
  }
  deriving (Eq, Show)

matchCase :: Matching -> Text -> Text
matchCase m = if matchExact m then id else foldCase

-- | All match start offsets (including overlapping) of @needle0@ in @t@.
matchesIn :: Matching -> Text -> Text -> [Int]
matchesIn m needle0 t
  | T.null needle = []
  | otherwise = go 0 Nothing (matchCase m t)
  where
    needle = matchCase m needle0
    n = T.length needle
    go !at prev rest = case T.breakOn needle rest of
      (_, r) | T.null r -> []
      (pre, r) ->
        let i = at + T.length pre
            before = maybe prev (Just . snd) (T.unsnoc pre)
            fits = not (matchWord m) || wholeWord needle before (fst <$> T.uncons (T.drop n r))
         in (if fits then (i :) else id) (go (i + 1) (Just (T.head r)) (T.drop 1 r))

-- | Match offsets in @[from, to)@, reading 1 extra char on each side for word-boundary checks.
matchesBetween :: Matching -> Text -> Int -> Int -> Buffer -> [Int]
matchesBetween m needle from to b =
  let lo = max 0 (from - 1)
      within i = i >= from && i + T.length needle <= to
   in filter within (map (lo +) (matchesIn m needle (Rope.sliceText Chars lo (min (size b) (to + 1)) (bufRope b))))

selectsMatch :: Matching -> Text -> Buffer -> Bool
selectsMatch m needle b =
  let (i, j) = selectionRange b
   in hasSelection b && j - i == T.length needle && matchesBetween m needle i j b == [i]

-- | First match at or after @from@, wrapping around to the start.
findFrom :: Matching -> Text -> Int -> Buffer -> Maybe Int
findFrom m needle from b
  | T.null needle = Nothing
  | otherwise = scan from (size b) <|> scan 0 (min (size b) (from + n - 1))
  where
    n = T.length needle
    scan !at !end
      | at + n > end = Nothing
      | otherwise =
          let to = min end (at + searchWindowFor n)
           in case matchesBetween m needle at to b of
                i : _ -> Just i
                [] -> if to >= end then Nothing else scan (to - n + 1) end

-- | Last match ending at or before @before@, wrapping around to the end.
findBack :: Matching -> Text -> Int -> Buffer -> Maybe Int
findBack m needle before b
  | T.null needle = Nothing
  | otherwise = scan before 0 <|> scan (size b) (max 0 (before - n + 1))
  where
    n = T.length needle
    scan !end !start
      | end - n < start = Nothing
      | otherwise =
          let from = max start (end - searchWindowFor n)
           in case lastBetween from end of
                Nothing -> if from <= start then Nothing else scan (from + n - 1) start
                found -> found
    lastBetween from end
      | matchWord m = foldl' (const Just) Nothing (matchesBetween m needle from end b)
      | otherwise =
          let (pre, _) = T.breakOnEnd (matchCase m needle) (matchCase m (Rope.sliceText Chars from end (bufRope b)))
           in if T.null pre then Nothing else Just (from + T.length pre - n)

findNext :: Matching -> Text -> Buffer -> Maybe Buffer
findNext m needle b =
  let from = if hasSelection b then fst (selectionRange b) + 1 else bufCursor b
   in select needle b <$> findFrom m needle (min (size b) from) b

findPrev :: Matching -> Text -> Buffer -> Maybe Buffer
findPrev m needle b =
  let before = if hasSelection b then snd (selectionRange b) - 1 else bufCursor b
   in select needle b <$> findBack m needle (max 0 before) b

select :: Text -> Buffer -> Int -> Buffer
select needle b i = moved b {bufAnchor = i, bufCursor = i + T.length needle}

-- | Count non-overlapping matches up to @limit@ (and the 1-based index of the current selection, if it is a match).
countMatches :: Int -> Matching -> Text -> Buffer -> (Maybe Int, Int, Bool)
countMatches limit m needle b
  | T.null needle || limit <= 0 = (Nothing, 0, False)
  | otherwise = scan 0 0 0 Nothing
  where
    n = T.length needle
    end = min (size b) (512 * 1024)
    (selFrom, selTo) = selectionRange b
    selIsMatch = hasSelection b && selTo - selFrom == n
    scan !at !minStart !total !active
      | at + n > end = (active, total, size b > end)
      | otherwise =
          let to = min end (at + searchWindowFor n)
              step !ms !tot !act [] = (ms, tot, act, False)
              step !ms !tot !act (i : rest)
                | i < ms = step ms tot act rest
                | tot >= limit = (ms, tot, act, True)
                | otherwise =
                    let nextTot = tot + 1
                        nextAct = if selIsMatch && i == selFrom then Just nextTot else act
                     in step (i + n) nextTot nextAct rest
              (ms', tot', act', hitCap) = step minStart total active (matchesBetween m needle at to b)
           in if hitCap
                then (act', tot', True)
                else if to >= end then (act', tot', size b > end) else scan (to - n + 1) ms' tot' act'
