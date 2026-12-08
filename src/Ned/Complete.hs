-- | Word completion sources and menu state.
module Ned.Complete
  ( -- * Sources
    Candidate (..)
  , Source
  , MatchMode (..)
  , Contextual
  , noContextual
  , bufferSource
  , buffersSource
  , keywordSource
  , gather
  , answers
  , matchesSub
  , matchSpan

    -- * Word extraction
  , identChar
  , wordsIn
  , wordBefore
  , stringBefore

    -- * Completion menu
  , Completion (..)
  , openCompletion
  , openCompletionWith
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

-- | How a completion menu matches typed text against candidates.
data MatchMode = MatchPrefix | MatchSubstring
  deriving (Eq, Show)

-- | Context-aware completion hook tried before the default word completer.
-- Receives the fallback 'Source' so a hook can replace or prepend to it.
type Contextual = Source -> Buffer -> Maybe (Int, Text, MatchMode, [Candidate])

noContextual :: Contextual
noContextual _ _ = Nothing

-- | True if @w@ strictly extends @typed@ using smart-case prefix matching.
answers :: Text -> Text -> Bool
answers typed w = T.length w > T.length typed && startsWith typed w

-- | Smart-case substring match used for quoted string completions (e.g. font names).
matchesSub :: Text -> Text -> Bool
matchesSub typed w
  | T.null typed = not (T.null w)
  | T.any isUpper typed = typed `T.isInfixOf` w
  | otherwise = T.toCaseFold typed `T.isInfixOf` T.toCaseFold w

-- | Split @hay@ into @(before, hit, after)@ for highlighting @needle@ in the completion menu.
matchSpan :: MatchMode -> Text -> Text -> (Text, Text, Text)
matchSpan mode needle hay
  | T.null needle = (T.empty, T.empty, hay)
  | MatchPrefix <- mode =
      let (hit, after) = T.splitAt (T.length needle) hay
       in (T.empty, hit, after)
  | T.any isUpper needle = case T.breakOn needle hay of
      (_, rest) | T.null rest -> (T.empty, T.empty, hay)
      (before, rest) ->
        let (hit, after) = T.splitAt (T.length needle) rest
         in (before, hit, after)
  | otherwise = go 0 hay
  where
    n = T.length needle
    foldN = T.toCaseFold needle
    go !i rest
      | T.length prefix < n = (T.empty, T.empty, hay)
      | T.toCaseFold prefix == foldN = (T.take i hay, prefix, after)
      | otherwise = case T.uncons rest of
          Nothing -> (T.empty, T.empty, hay)
          Just (_, rest') -> go (i + 1) rest'
      where
        (prefix, after) = T.splitAt n rest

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
gather source typed = take poolLimit (dedup (source typed))

dedup :: [Candidate] -> [Candidate]
dedup = go Set.empty
  where
    go _ [] = []
    go seen (c : cs)
      | Set.member (candWord c) seen = go seen cs
      | otherwise = c : go (Set.insert (candWord c) seen) cs

-- | Filter and rank candidates for smart-case substring matching (prefix hits first).
rankSubstring :: Text -> V.Vector Candidate -> V.Vector Candidate
rankSubstring typed cs
  | T.null typed = V.filter (not . T.null . candWord) cs
  | otherwise =
      let matching = V.filter (matchesSub typed . candWord) cs
          (pref, rest) = V.partition (startsWith typed . candWord) matching
       in pref <> rest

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

-- | If the caret is inside an open double-quoted string on the current line (outside a @--@ comment),
-- return the buffer offset just after the opening quote and the text between that quote and the caret.
stringBefore :: Buffer -> Maybe (Int, Text)
stringBefore b = do
  let (ln, col) = B.cursorPosition b
  guard (col <= 1024)
  let prefix = B.lineWindow b ln 0 col
  startCol <- openQuoteCol prefix
  pure (B.lineStart b ln + startCol, T.drop startCol prefix)

openQuoteCol :: Text -> Maybe Int
openQuoteCol = go 0 Nothing
  where
    go !col st t = case T.uncons t of
      Nothing -> st
      Just (c, rest) -> case st of
        Nothing
          | c == '-', Just ('-', _) <- T.uncons rest -> Nothing
          | c == '"' -> go (col + 1) (Just (col + 1)) rest
          | otherwise -> go (col + 1) Nothing rest
        Just _
          | c == '\\' -> case T.uncons rest of
              Nothing -> st
              Just (_, rest') -> go (col + 2) st rest'
          | c == '"' -> go (col + 1) Nothing rest
          | otherwise -> go (col + 1) st rest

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
  , cmMode :: !MatchMode           -- ^ Matching strategy (word prefix vs. quoted substring).
  }

menuLimit :: Int
menuLimit = 10

-- | Insert the first completion and open the menu (or omit the menu if unique).
openCompletion :: Source -> Lang -> Buffer -> Maybe (Maybe Completion, Buffer)
openCompletion = openCompletionWith noContextual

-- | Like 'openCompletion', trying a context-aware 'Contextual' hook first.
openCompletionWith :: Contextual -> Source -> Lang -> Buffer -> Maybe (Maybe Completion, Buffer)
openCompletionWith contextual source lang b = do
  guard (not (B.hasSelection b))
  (start, typed, mode, pool) <- case contextual source b of
    Just (s, t, MatchSubstring, cs) ->
      let ranked = rankSubstring t (V.fromList (dedup cs))
       in case V.length ranked of
            1 | candWord (V.head ranked) == t -> Nothing
            _ -> Just (s, t, MatchSubstring, ranked)
    Just (s, t, MatchPrefix, cs) -> Just (s, t, MatchPrefix, V.fromList (take poolLimit (dedup cs)))
    Nothing -> do
      (s, t) <- wordBefore lang b
      Just (s, t, MatchPrefix, V.fromList (gather source t))
  guard (not (V.null pool))
  let menu = Completion start typed typed pool pool (-1) mode
      (menu', b') = stepCompletion 1 menu b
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
      (typed, shown) <- case cmMode m of
        MatchSubstring -> do
          (start, typed) <- stringBefore after
          guard (start == cmStart m && (T.null (cmOrigin m) || matchesSub (cmOrigin m) typed))
          pure (typed, rankSubstring typed (cmPool m))
        MatchPrefix -> do
          (start, typed) <- wordBefore lang after
          guard (start == cmStart m && startsWith (cmOrigin m) typed)
          pure (typed, V.filter (answers typed . candWord) (cmPool m))
      guard (not (V.null shown))
      pure m {cmTyped = typed, cmShown = shown, cmPicked = -1}
