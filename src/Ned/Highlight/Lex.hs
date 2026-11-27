-- | Single-line table-driven lexer parameterized by 'Lang'.
module Ned.Highlight.Lex
  ( lexLine
  , lexState
  ) where

import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace, isUpper)
import Data.List (find)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Ned.Highlight.Lang

data Scan = Scan
  { scanRest :: !Text
  , scanSpans :: ![Span] -- ^ Accumulated in reverse order.
  , scanPrev :: !Bool    -- ^ Previous token was an operand (for application highlighting).
  , scanSig :: !Bool     -- ^ Inside a type signature (after @::@).
  }

newtype Lex a = Lex {runLex :: Scan -> (a, Scan)}

instance Functor Lex where
  fmap f (Lex g) = Lex (\s -> case g s of (a, s') -> (f a, s'))
  {-# INLINE fmap #-}

instance Applicative Lex where
  pure a = Lex (\s -> (a, s))
  {-# INLINE pure #-}
  Lex f <*> Lex g = Lex (\s -> case f s of (h, s') -> case g s' of (a, s'') -> (h a, s''))
  {-# INLINE (<*>) #-}

instance Monad Lex where
  Lex g >>= f = Lex (\s -> case g s of (a, s') -> runLex (f a) s')
  {-# INLINE (>>=) #-}

scan :: Lex Scan
scan = Lex (\s -> (s, s))
{-# INLINE scan #-}

modifyScan :: (Scan -> Scan) -> Lex ()
modifyScan f = Lex (\s -> ((), f s))
{-# INLINE modifyScan #-}

eat :: Int -> TokenKind -> Lex ()
eat n k = modifyScan (\s -> s {scanRest = T.drop n (scanRest s), scanSpans = push n k (scanSpans s)})
{-# INLINE eat #-}

eatWhile :: (Char -> Bool) -> TokenKind -> Lex ()
eatWhile p k = scan >>= \s -> eat (T.length (T.takeWhile p (scanRest s))) k
{-# INLINE eatWhile #-}

eatRest :: TokenKind -> Lex ()
eatRest k = scan >>= \s -> eat (T.length (scanRest s)) k
{-# INLINE eatRest #-}

-- | Consume up to and including the earliest matching delimiter, or the rest of the line.
eatTo :: [(Text, a)] -> TokenKind -> Lex (Maybe a)
eatTo ds k = do
  t <- scanRest <$> scan
  case foldl' (nearer t) Nothing ds of
    Nothing -> Nothing <$ eat (T.length t) k
    Just (start, d, a) -> Just a <$ eat (start + T.length d) k
  where
    nearer t best (d, a) = case T.breakOn d t of
      (pre, post)
        | T.null post -> best
        | Just (start, _, _) <- best, start <= T.length pre -> best
        | otherwise -> Just (T.length pre, d, a)

operand :: Bool -> Lex ()
operand p = modifyScan (\s -> s {scanPrev = p})
{-# INLINE operand #-}

signature :: Bool -> Lex ()
signature g = modifyScan (\s -> s {scanSig = g})
{-# INLINE signature #-}

push :: Int -> TokenKind -> [Span] -> [Span]
push 0 _ acc = acc
push n k (Span m k' : acc) | k == k' = Span (n + m) k : acc
push n k acc = Span n k : acc

-- | Lex a single line from @st0@, returning its token spans and exit state.
lexLine :: Lang -> LexState -> Text -> ([Span], LexState)
lexLine lang st0 line
  | T.null line = ([], st0)
  | langHeadings lang && st0 == LexNormal && T.isPrefixOf "#" line =
      ([Span (T.length line) TokKeyword], LexNormal)
  -- Abort a stale string gap if the next non-blank line does not resume with '\'.
  | LexGap _ <- st0
  , Just (c, _) <- T.uncons (T.stripStart line)
  , c /= '\\' =
      lexLine lang LexNormal line
  | otherwise = case runLex (start st0) (Scan line [] False sig0) of
      (st, end) -> (reverse (scanSpans end), st)
  where
    start = \case
      LexNormal -> normal
      LexBlock depth -> block depth
      LexString close -> multiString close
      LexGap q -> gap q

    normal :: Lex LexState
    normal = do
      Scan t spans prev sig <- scan
      case T.uncons t of
        Nothing -> pure LexNormal
        Just (c, after1)
          | isSpace c -> eatWhile isSpace TokPlain >> normal
          -- Check block comments before line comments (e.g. Lua's --[[ vs --).
          | Just (open, _) <- langBlockComment lang
          , open `T.isPrefixOf` t ->
              eat (T.length open) TokComment >> block 1
          | any (`T.isPrefixOf` t) (langLineComments lang) ->
              eatRest TokComment >> pure LexNormal
          | Just ms <- find ((`T.isPrefixOf` t) . multiOpen) (langMultiStrings lang) ->
              eat (T.length (multiOpen ms)) TokString >> multiString (multiClose ms)
          | c `elem` langStrings lang -> string c
          | c == '\'' && langCharLiterals lang ->
              case charLiteralLength t of
                Just n -> eat n TokString >> operand True >> normal
                Nothing -> eat 1 TokPlain >> normal
          | isDigit c ->
              eatWhile (\x -> isAlphaNum x || x == '.' || x == '_') TokNumber
                >> operand True
                >> normal
          | c == '#' && langDirectives lang ->
              eat 1 TokKeyword >> eatWhile isAlpha TokKeyword >> operand False >> normal
          | isAlpha c || c == '_' ->
              let word = T.takeWhile isIdent t
                  n = T.length word
                  after = T.drop n t
                  kind
                    | word `Set.member` langKeywords lang = TokKeyword
                    | word `Set.member` langTypes lang = TokType
                    | langQualifiers lang && isUpper c && (qualifies after || importHead t) = TokModule
                    | langCapitalTypes lang && isUpper c = TokType
                    | langCalls lang && T.isPrefixOf "(" (T.stripStart after) = TokFunction
                    | langApplication lang && (lineStart spans || not prev && not sig && applied after) = TokFunction
                    | otherwise = TokPlain
                  prev' = case kind of
                    TokKeyword -> False
                    TokModule -> prev
                    _ -> True
               in eat n kind >> operand prev' >> normal
          | c == '.'
          , Span _ TokModule : _ <- spans ->
              eat 1 TokModule >> normal
          | otherwise ->
              let prev' = c `elem` [')', ']', '}', '\\']
                  sig' = sig || langApplication lang && c == ':' && T.isPrefixOf ":" after1
               in eat 1 TokPunct >> operand prev' >> signature sig' >> normal

    block :: Int -> Lex LexState
    block depth = case langBlockComment lang of
      Nothing -> eatRest TokComment >> pure LexNormal
      Just (open, close) -> do
        hit <- eatTo ((close, False) : [(open, True) | langNestedComments lang]) TokComment
        case hit of
          Nothing -> pure (LexBlock depth)
          Just True -> block (depth + 1)
          Just False
            | depth <= 1 -> normal
            | otherwise -> block (depth - 1)

    multiString :: Text -> Lex LexState
    multiString close = do
      hit <- eatTo [(close, ())] TokString
      case hit of
        Nothing -> pure (LexString close)
        Just () -> operand True >> normal

    gap :: Char -> Lex LexState
    gap q = do
      eatWhile isSpace TokPlain
      t <- scanRest <$> scan
      if T.null t then pure (LexGap q) else string q

    string :: Char -> Lex LexState
    string q = do
      t <- scanRest <$> scan
      let (m, broken) = stringLength q (T.drop 1 t)
      eat (1 + m) TokString
      if broken && langStringGaps lang
        then pure (LexGap q)
        else operand True >> normal

    stringLength q = go 0
      where
        go !n t = case T.uncons t of
          Nothing -> (n, False)
          Just ('\\', r)
            | T.all isSpace r -> (n + 1 + T.length r, True)
            | otherwise -> go (n + 2) (T.drop 1 r)
          Just (x, r)
            | x == q -> (n + 1, False)
            | otherwise -> go (n + 1) r

    charLiteralLength t = case T.unpack (T.take 4 t) of
      '\'' : x : '\'' : _ | x /= '\\' -> Just 3
      '\'' : '\\' : _ ->
        let body = T.takeWhile (/= '\'') (T.drop 3 t)
            n = 3 + T.length body + 1
         in if n <= 12 && T.length t >= n then Just n else Nothing
      _ -> Nothing

    sig0 = langApplication lang && any (`T.isPrefixOf` T.stripStart line) ["->", "=>", "::"]
    lineStart spans = null spans && st0 == LexNormal
    importLine = langQualifiers lang && st0 == LexNormal && T.takeWhile isIdent (T.stripStart line) `elem` ["import", "module"]
    importHead t = importLine && T.length t > T.length (T.dropWhile (/= '(') line)

    qualifies after = case T.unpack (T.take 2 after) of
      ['.', x] -> isAlpha x || x == '_'
      _ -> False

    applied after =
      let next = T.stripStart after
       in T.isPrefixOf " " after && case T.uncons next of
            Just (x, _) ->
              (isAlphaNum x || x `elem` ['_', '"', '(', '[', '\\'])
                && not (T.takeWhile isIdent next `Set.member` langKeywords lang)
            Nothing -> False

    isIdent x = isAlphaNum x || x == '_' || x `elem` langIdentExtra lang

lexState :: Lang -> LexState -> Text -> LexState
lexState lang st line = snd (lexLine lang st line)
