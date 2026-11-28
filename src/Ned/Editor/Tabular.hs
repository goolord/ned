-- | Tabularize-style columnar alignment on regex-matched delimiters.
module Ned.Editor.Tabular
  ( Align (..)
  , FormatSpec (..)
  , Matcher
  , defaultFormat
  , parseTabular
  , compilePattern
  , posix
  , splitDelim
  , expandRange
  , tabularizeLines
  ) where

import Data.Bifunctor (first)
import Data.Char (isDigit, isSpace, toLower)
import Data.Either (rights)
import Data.Foldable (toList)
import Data.List (transpose)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Ned.Text (cellsAt)
import Text.Read (readMaybe)
import Text.Regex.TDFA (ExecOption (..), defaultCompOpt, defaultExecOpt, matchAllText)
import Text.Regex.TDFA.Text (compile)

data Align = AlignLeft | AlignRight | AlignCenter
  deriving (Eq, Show)

data FormatSpec = FormatSpec !Align !Int
  deriving (Eq, Show)

newtype Matcher = Matcher {findMatches :: Text -> [(Int, Int)]}

defaultFormat :: [FormatSpec]
defaultFormat = [FormatSpec AlignLeft 1]

-- | Parse @/pattern[/format]@ (default format @l1@).
parseTabular :: Text -> Either Text (Text, [FormatSpec])
parseTabular raw = case T.unpack raw of
  '/' : body ->
    let (patRaw, fmt) = splitFormat body
        pat = T.pack (unescapeSlash patRaw)
     in if T.null pat then Left "Bad pattern: empty" else Right (pat, fmt)
  _ -> Left "Usage: :Tabularize /pattern[/format]"

splitFormat :: String -> (String, [FormatSpec])
splitFormat body = case lastSlash 0 0 Nothing body of
  Just i | (before, '/' : after) <- splitAt i body -> case after of
    "" -> (before, defaultFormat)
    _ | not (all isSpace after), Just fmt <- parseFormat (reverse (dropWhile isSpace (reverse after))) -> (before, fmt)
    _ -> (body, defaultFormat)
  _ -> (body, defaultFormat)
  where
    lastSlash :: Int -> Int -> Maybe Int -> String -> Maybe Int
    lastSlash !_ !_ acc [] = acc
    lastSlash !i !bs acc (c : r)
      | c == '\\' = lastSlash (i + 1) (bs + 1) acc r
      | c == '/' && even bs = lastSlash (i + 1) 0 (Just i) r
      | otherwise = lastSlash (i + 1) 0 acc r

unescapeSlash :: String -> String
unescapeSlash = \case
  '\\' : '/' : r -> '/' : unescapeSlash r
  '\\' : c : r -> '\\' : c : unescapeSlash r
  c : r -> c : unescapeSlash r
  [] -> []

parseFormat :: String -> Maybe [FormatSpec]
parseFormat [] = Just []
parseFormat (c : rest) = do
  align <- lookup (toLower c) [('l', AlignLeft), ('r', AlignRight), ('c', AlignCenter)]
  let (ds, rest') = span isDigit rest
  pad <- min 1000 <$> readMaybe (take 4 ds)
  (FormatSpec align pad :) <$> parseFormat rest'

-- | Compile a POSIX extended regex (with @\s@, @\d@, @\w@, @\t@, and top-level @\zs@).
compilePattern :: Text -> Either Text Matcher
compilePattern pat = splitZs (T.unpack pat) >>= \case
  Nothing -> Matcher . spans id <$> re False (T.unpack pat)
  Just ("", "") -> Left "Bad pattern: empty"
  Just ("", b) -> Matcher . spans id <$> re False b
  Just (a, "") -> Matcher . spans (\(o, n) -> (o + n, 0)) <$> re False a
  Just (a, b) -> Matcher . fromGroup <$> re True ("(" ++ a ++ ")(" ++ b ++ ")")
  where
    re groups expr = first (const ("Bad pattern: " <> pat)) (compile defaultCompOpt (defaultExecOpt {captureGroups = groups}) (T.pack (posix expr)))
    spans f r t = [f rng | arr <- matchAllText r t, (_, rng) : _ <- [toList arr]]
    fromGroup r t = [(o + p, n - p) | arr <- matchAllText r t, (_, (o, n)) : (_, (_, p)) : _ <- [toList arr]]

splitZs :: String -> Either Text (Maybe (String, String))
splitZs = go (0 :: Int) []
  where
    go !_ _ [] = Right Nothing
    go !d acc ('\\' : 'z' : 's' : r) = if d > 0 then Left "Bad pattern: \\zs inside group" else Right (Just (reverse acc, r))
    go !d acc ('\\' : c : r) = go d (c : '\\' : acc) r
    go !d acc ('[' : r) = let (cls, r') = spanBracket r in go d (reverse cls ++ '[' : acc) r'
    go !d acc ('(' : r) = go (d + 1) ('(' : acc) r
    go !d acc (')' : r) = go (max 0 (d - 1)) (')' : acc) r
    go !d acc (c : r) = go d (c : acc) r

spanBracket :: String -> (String, String)
spanBracket = \case
  '^' : r -> first ('^' :) (go True r)
  r -> go True r
  where
    go _ [] = ([], [])
    go False (']' : r) = ("]", r)
    go _ ('[' : ':' : r)
      | (name, ':' : ']' : r') <- span (/= ':') r = first (("[" ++ ":" ++ name ++ ":]") ++) (go False r')
    go _ (c : r) = first (c :) (go False r)

-- | Expand @\s@, @\S@, @\d@, @\D@, @\w@, @\W@, and @\t@ shorthands for POSIX ERE.
posix :: String -> String
posix = \case
  '\\' : c : r -> fromMaybe ['\\', c] (lookup c classes) ++ posix r
  '[' : r -> let (cls, r') = spanBracket r in '[' : inside cls ++ posix r'
  c : r -> c : posix r
  [] -> []
  where
    inside = \case
      '\\' : c : r -> fromMaybe ['\\', c] (lookup c bracketClasses) ++ inside r
      c : r -> c : inside r
      [] -> []
    classes = [('s', "[[:space:]]"), ('S', "[^[:space:]]"), ('d', "[0-9]"), ('D', "[^0-9]"), ('w', "[[:alnum:]_]"), ('W', "[^[:alnum:]_]"), ('t', "\t")]
    bracketClasses = [('s', "[:space:]"), ('d', "0-9"), ('w', "[:alnum:]_"), ('t', "\t")]

-- | Split @t@ into alternating non-delimiter (even) and delimiter (odd) fields.
splitDelim :: Matcher -> Text -> [Text]
splitDelim m t = go 0 (findMatches m t)
  where
    n = T.length t
    go !beg ((mid, len) : rest)
      | mid >= n = [T.drop beg t]
      | mid < beg || (len == 0 && mid == beg) = go beg rest
      | otherwise = T.take (mid - beg) (T.drop beg t) : T.take len (T.drop mid t) : go (mid + len) rest
    go !beg [] = [T.drop beg t]

-- | Expand a single line outwards to all contiguous lines matching @m@.
expandRange :: (Int -> Text) -> Int -> Matcher -> Int -> Maybe (Int, Int)
expandRange lineAt lastLn m cur
  | hit cur = Just (walk (-1) cur, walk 1 cur)
  | otherwise = Nothing
  where
    hit ln = ln >= 0 && ln <= lastLn && not (null (drop 1 (splitDelim m (lineAt ln))))
    walk step ln = if hit (ln + step) then walk step (ln + step) else ln

-- | Align lines on @m@ with @fmt0@. When @gMode@ is 'True', non-matching lines are untouched.
tabularizeLines :: Bool -> Matcher -> [FormatSpec] -> [Text] -> [Text]
tabularizeLines gMode m fmt0 rawLines = map (either id formatRow) rows
  where
    fmt = if null fmt0 then defaultFormat else fmt0
    splitRow orig = case splitDelim m orig of
      [_] | gMode -> Left orig
      fs@(f0 : _) -> Right (f0, zipWith (\i f -> if even i then T.strip f else f) [0 :: Int ..] fs)
      [] -> Left orig
    rows = map splitRow rawLines
    active = rights rows
    indent = longestCommonIndent (map fst active)
    maxes = map maximum (transpose (map (map displayWidth . snd) active))
    formatRow (_, fs) = T.dropWhileEnd isSpace (indent <> T.concat (zipWith3 cell (cycle fmt) fs maxes))
    cell (FormatSpec align pad) f w = alignField align w f <> T.replicate pad " "

longestCommonIndent :: [Text] -> Text
longestCommonIndent = T.pack . go . transpose . map T.unpack
  where
    go ((c : cs) : rest) | (c == ' ' || c == '\t') && all (== c) cs = c : go rest
    go _ = []

displayWidth :: Text -> Int
displayWidth = T.foldl' (\v c -> v + cellsAt v c) 0

alignField :: Align -> Int -> Text -> Text
alignField align width t = case align of
  AlignLeft -> t <> spaces pad
  AlignRight -> let (lead, rest) = T.span isSpace t in lead <> spaces pad <> rest
  AlignCenter -> let r = pad `div` 2 in spaces (pad - r) <> t <> spaces r
  where
    pad = max 0 (width - displayWidth t)
    spaces n = T.replicate n " "
