-- | Character cell widths, classification, and basic text utilities.
module Ned.Text
  ( -- * Utilities
    clamp
  , showT

    -- * Cell grid
  , tabWidth
  , longLineLimit
  , cellsAt
  , cellOfCol

    -- * Widest line measure
  , Width
  , widest

    -- * Character classes
  , CharClass (..)
  , classOf
  , isWordChar
  , indentOf
  , wholeWord

    -- * Case folding and fuzzy matching
  , foldCase
  , fuzzyScore
  ) where

import Data.Char (isAlphaNum, isSpace)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.NanoRope.Measured (Measure (..))

clamp :: Ord a => a -> a -> a -> a
clamp lo hi = max lo . min hi

showT :: Show a => a -> Text
showT = T.pack . show

--------------------------------------------------------------------------------
-- Cell grid
--------------------------------------------------------------------------------

tabWidth :: Int
tabWidth = 4

-- | Lines longer than this are rendered and measured in windows at 1 cell/char.
longLineLimit :: Int
longLineLimit = 4096

-- | Display width of a non-tab character in grid cells (1 or 2).
charCells :: Char -> Int
charCells c
  | c < '\x1100' = 1
  | c <= '\x115F' = 2
  | c >= '\x2E80' && c <= '\xA4CF' = 2
  | c >= '\xAC00' && c <= '\xD7A3' = 2
  | c >= '\xF900' && c <= '\xFAFF' = 2
  | c >= '\xFE30' && c <= '\xFE4F' = 2
  | c >= '\xFF00' && c <= '\xFF60' = 2
  | c >= '\xFFE0' && c <= '\xFFE6' = 2
  | c >= '\x1F300' && c <= '\x1FAFF' = 2
  | c >= '\x20000' && c <= '\x3FFFD' = 2
  | otherwise = 1

-- | Cell width of a character starting at @cell@ (tabs advance to the next tab stop).
cellsAt :: Int -> Char -> Int
cellsAt cell '\t' = tabWidth - cell `rem` tabWidth
cellsAt _ c = charCells c

-- | Visual cell offset of code-point column @col@ in @line@.
cellOfCol :: Text -> Int -> Int
cellOfCol line col = T.foldl' (\v c -> v + cellsAt v c) 0 (T.take col line)

--------------------------------------------------------------------------------
-- Widest line measure
--------------------------------------------------------------------------------

-- | Rope measure tracking the widest line in cells across edits in O(log n).
data Width
  = Within !Stretch
  | Across !Stretch !Int !Stretch

-- | Measured segment of a single line.
-- Once a tab is seen, subsequent columns are anchored to a tab stop.
data Stretch
  = Flat !Int !Int        -- ^ Char count, cell count (no tabs).
  | Tabbed !Int !Int !Int -- ^ Char count, cells before first tab, cells after first tab stop.

instance Semigroup Stretch where
  Flat c a <> Flat d b = Flat (c + d) (a + b)
  Flat c a <> Tabbed d b r = Tabbed (c + d) (a + b) r
  Tabbed c a r <> Flat d b = Tabbed (c + d) a (r + b)
  Tabbed c a r <> Tabbed d b s = Tabbed (c + d) a (tabStop (r + b) + s)

instance Semigroup Width where
  Within a <> Within b = Within (a <> b)
  Within a <> Across h w t = Across (a <> h) w t
  Across h w t <> Within b = Across h w (t <> b)
  Across h w t <> Across h' w' t' = Across h (max w (max (lineCells (t <> h')) w')) t'

instance Monoid Width where
  mempty = Within (Flat 0 0)

instance Measure Width where
  measureChunk t = case T.foldl' step (Scan Nothing 0 0 0 none) t of
    Scan Nothing _ c a r -> Within (settle c a r)
    Scan (Just first) w c a r -> Across first w (settle c a r)
    where
      step (Scan first w c a r) ch
        | ch == '\n' = case first of
            Nothing -> Scan (Just (settle c a r)) w 0 0 none
            Just _ -> Scan first (max w (lineCells (settle c a r))) 0 0 none
        | ch == '\t' = Scan first w (c + 1) a (if r == none then 0 else tabStop r)
        | r == none = Scan first w (c + 1) (a + charCells ch) r
        | otherwise = Scan first w (c + 1) a (r + charCells ch)
      settle c a r = if r == none then Flat c a else Tabbed c a r
      none = -1

data Scan = Scan !(Maybe Stretch) !Int !Int !Int !Int

-- | Widest line width in cells.
widest :: Width -> Int
widest = \case
  Within s -> lineCells s
  Across h w t -> max (lineCells h) (max w (lineCells t))

lineCells :: Stretch -> Int
lineCells = \case
  Flat c a -> if c > longLineLimit then c else a
  Tabbed c a r -> if c > longLineLimit then c else tabStop a + r

tabStop :: Int -> Int
tabStop cell = cell + cellsAt cell '\t'

--------------------------------------------------------------------------------
-- Character classes
--------------------------------------------------------------------------------

data CharClass = ClassSpace | ClassWord | ClassPunct
  deriving (Eq)

classOf :: Char -> CharClass
classOf c
  | isSpace c = ClassSpace
  | isAlphaNum c || c == '_' || c == '\'' = ClassWord
  | otherwise = ClassPunct

-- | Whether a match of @needle@ has word boundaries where its ends are word characters.
wholeWord :: Text -> Maybe Char -> Maybe Char -> Bool
wholeWord needle before after = edge T.head before && edge T.last after
  where
    edge end c = T.null needle || not (isWordChar (end needle)) || maybe True (not . isWordChar) c

isWordChar :: Char -> Bool
isWordChar c = classOf c == ClassWord

-- | Leading spaces and tabs of a line.
indentOf :: Text -> Text
indentOf = T.takeWhile (\c -> c == ' ' || c == '\t')

--------------------------------------------------------------------------------
-- Case folding
--------------------------------------------------------------------------------

-- | Fold ASCII uppercase to lowercase, preserving character offsets.
foldCase :: Text -> Text
foldCase = T.map (\c -> if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c)

-- | Case-insensitive subsequence score favoring word boundaries, runs, and early hits.
fuzzyScore :: Text -> Text -> Maybe Int
fuzzyScore query candidate
  | null needle = Just 0
  | otherwise = walk needle hay 0 Nothing Nothing 0
  where
    needle = T.unpack (T.toCaseFold (T.strip query))
    hay = T.unpack (T.toCaseFold candidate)
    walk [] _ _ _ _ !score = Just score
    walk _ [] _ _ _ _ = Nothing
    walk (wanted : rest) (h : hs) !at prevCh lastMatch !score
      | wanted == h =
          let boundary = maybe True (not . isAlphaNum) prevCh
              consecutive = lastMatch == Just (at - 1)
              points = (if boundary then 12 else 0) + (if consecutive then 9 else 0) - maybe 0 (at -) lastMatch
              startBonus = if isNothing lastMatch then max 0 (12 - at) else 0
           in walk rest hs (at + 1) (Just h) (Just at) (score + points + startBonus)
      | otherwise = walk (wanted : rest) hs (at + 1) (Just h) lastMatch score
