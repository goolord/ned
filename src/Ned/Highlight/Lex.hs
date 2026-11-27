-- | Single-line table-driven lexer parameterized by 'Lang'.
module Ned.Highlight.Lex
  ( lexLine
  , lexState
  ) where

import Data.Char (isAlpha, isAlphaNum, isDigit, isHexDigit, isSpace, isUpper)
import Data.List (find)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Ned.Highlight.Lang

data Scan = Scan
  { scanRest :: !Text
  , scanSpans :: ![Span]                     -- ^ Accumulated in reverse order.
  , scanPrev :: !Bool                        -- ^ Previous token was an operand (for application highlighting).
  , scanSig :: !Bool                         -- ^ Inside a type signature (after @::@).
  , scanInterp :: ![(Int, Either Char Text)] -- ^ Active @${...}@ interpolations: @(braceDepth, stringDelim)@.
  }

data StrStop = StrEnd !Int !Bool | StrInterp !Int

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

nearer :: Text -> Maybe (Int, Text, a) -> (Text, a) -> Maybe (Int, Text, a)
nearer t best (d, a) = case T.breakOn d t of
  (pre, post)
    | T.null post -> best
    | Just (start, _, _) <- best, start <= T.length pre -> best
    | otherwise -> Just (T.length pre, d, a)

-- | Consume up to and including the earliest matching delimiter, or the rest of the line.
eatTo :: [(Text, a)] -> TokenKind -> Lex (Maybe a)
eatTo ds k = do
  t <- scanRest <$> scan
  case foldl' (nearer t) Nothing ds of
    Nothing -> Nothing <$ eat (T.length t) k
    Just (start, d, a) -> Just a <$ eat (start + T.length d) k

operand :: Bool -> Lex ()
operand p = modifyScan (\s -> s {scanPrev = p})
{-# INLINE operand #-}

signature :: Bool -> Lex ()
signature g = modifyScan (\s -> s {scanSig = g})
{-# INLINE signature #-}

setInterp :: [(Int, Either Char Text)] -> Lex ()
setInterp is = modifyScan (\s -> s {scanInterp = is})
{-# INLINE setInterp #-}

pushInterp :: Either Char Text -> Lex ()
pushInterp delim = modifyScan (\s -> s {scanInterp = (0, delim) : scanInterp s})
{-# INLINE pushInterp #-}

unclosedState :: [(Int, Either Char Text)] -> LexState
unclosedState = foldr (\(_, delim) acc -> case delim of Right close -> LexString close; Left _ -> acc) LexNormal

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
  | otherwise = case runLex (start st0) (Scan line [] False sig0 []) of
      (st, end) -> (reverse (scanSpans end), st)
  where
    start = \case
      LexNormal -> normal
      LexBlock depth -> block depth
      LexString close -> multiString close
      LexGap q -> gap q

    normal :: Lex LexState
    normal = do
      Scan t spans prev sig interp <- scan
      case T.uncons t of
        Nothing -> pure (unclosedState interp)
        Just (c, after1)
          | isSpace c -> eatWhile isSpace TokPlain >> normal
          | c == '{'
          , (d, delim) : rest <- interp ->
              eat 1 TokPunct >> setInterp ((d + 1, delim) : rest) >> operand False >> normal
          | c == '}'
          , (d, delim) : rest <- interp ->
              if d > 0
                then eat 1 TokPunct >> setInterp ((d - 1, delim) : rest) >> operand True >> normal
                else do
                  eat 1 TokPunct
                  setInterp rest
                  case delim of
                    Left q -> stringBody q
                    Right close -> multiString close
          -- Check block comments before line comments (e.g. Lua's --[[ vs --).
          | Just (open, _) <- langBlockComment lang
          , open `T.isPrefixOf` t ->
              eat (T.length open) TokComment >> block 1
          | any (`T.isPrefixOf` t) (langLineComments lang) ->
              eatRest TokComment >> pure (unclosedState interp)
          | Just ms <- find ((`T.isPrefixOf` t) . multiOpen) (langMultiStrings lang) ->
              eat (T.length (multiOpen ms)) TokString >> multiString (multiClose ms)
          | langDhall lang && c == '`' ->
              case T.breakOn "`" after1 of
                (pre, post) | not (T.null post) -> eat (T.length pre + 2) TokPlain >> operand True >> normal
                _ -> eat 1 TokPunct >> operand False >> normal
          | langDhall lang && isDhallUrl t ->
              eat (dhallUrlLength t) TokString >> operand True >> normal
          | langDhall lang && isDhallPath prev t ->
              eat (dhallPathLength t) TokString >> operand True >> normal
          | langDhall lang && isDhallEnv t -> do
              eat 3 TokKeyword
              eat 1 TokPunct
              let afterEnv = T.drop 4 t
              if T.isPrefixOf "\"" afterEnv
                then eat (1 + plainQuotedLength '"' (T.drop 1 afterEnv)) TokString >> operand True >> normal
                else eatWhile isEnvChar TokString >> operand True >> normal
          | langDhall lang && isDhallHash t ->
              eat 6 TokKeyword >> eat 1 TokPunct >> eatWhile isHexDigit TokNumber >> operand True >> normal
          | langDhall lang && "0x\"" `T.isPrefixOf` t ->
              case T.breakOn "\"" (T.drop 3 t) of
                (pre, post) | not (T.null post) -> eat (T.length pre + 4) TokString >> operand True >> normal
                _ -> eatRest TokString >> pure (unclosedState interp)
          | langDhall lang && c == '∀' ->
              eat 1 TokKeyword >> operand False >> normal
          | c `elem` langStrings lang -> string c
          | c == '\'' && langCharLiterals lang ->
              case charLiteralLength t of
                Just n -> eat n TokString >> operand True >> normal
                Nothing -> eat 1 TokPlain >> normal
          | isDigit c ->
              eat (numberLength t) TokNumber >> operand True >> normal
          | langDhall lang && not prev && (c == '+' || c == '-') && maybe False (isDigit . fst) (T.uncons after1) ->
              eat (1 + numberLength after1) TokNumber >> operand True >> normal
          | c == '#' && langDirectives lang ->
              eat 1 TokKeyword >> eatWhile isAlpha TokKeyword >> operand False >> normal
          | isAlpha c || c == '_' ->
              let word = takeIdent t
                  n = T.length word
                  after = T.drop n t
               in case builtinSlash word after of
                    Just m -> eat m TokFunction >> operand True >> normal
                    Nothing ->
                      let kind
                            | word `Set.member` langKeywords lang = TokKeyword
                            | langQualifiers lang && isUpper c && (qualifies after || importHead t) = TokModule
                            | word `Set.member` langTypes lang = TokType
                            | word `Set.member` langBuiltins lang = TokFunction
                            | langCapitalTypes lang && isUpper c = TokType
                            | langCalls lang && T.isPrefixOf "(" (T.stripStart after) = TokFunction
                            | langApplication lang && (haskellLineStart spans || not prev && not sig && applied after) = TokFunction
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
                  sig' = sig || langApplication lang && not (langDhall lang) && c == ':' && T.isPrefixOf ":" after1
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
      t <- scanRest <$> scan
      let escapes = maybe [] multiEscapes (find ((== close) . multiClose) (langMultiStrings lang))
          targets =
            [(esc, (True, False)) | esc <- escapes]
              <> [("${", (False, True)) | langInterpolation lang]
              <> [(close, (False, False))]
      case foldl' (nearer t) Nothing targets of
        Nothing -> eat (T.length t) TokString >> pure (LexString close)
        Just (startIdx, d, (isEsc, isInterp))
          | isInterp -> do
              eat startIdx TokString
              eat (T.length d) TokPunct
              pushInterp (Right close)
              operand False
              normal
          | isEsc -> eat (startIdx + T.length d) TokString >> multiString close
          | otherwise -> eat (startIdx + T.length d) TokString >> operand True >> normal

    gap :: Char -> Lex LexState
    gap q = do
      eatWhile isSpace TokPlain
      t <- scanRest <$> scan
      if T.null t then pure (LexGap q) else string q

    string :: Char -> Lex LexState
    string q = eat 1 TokString >> stringBody q

    stringBody :: Char -> Lex LexState
    stringBody q = do
      t <- scanRest <$> scan
      case scanString q t of
        StrEnd m broken -> do
          eat m TokString
          if broken && langStringGaps lang
            then pure (LexGap q)
            else operand True >> normal
        StrInterp m -> do
          eat m TokString
          eat 2 TokPunct
          pushInterp (Left q)
          operand False
          normal

    scanString q = go 0
      where
        go !n t = case T.uncons t of
          Nothing -> StrEnd n False
          Just ('\\', r)
            | T.all isSpace r -> StrEnd (n + 1 + T.length r) True
            | otherwise -> go (n + 2) (T.drop 1 r)
          Just ('$', r)
            | langInterpolation lang, T.isPrefixOf "{" r -> StrInterp n
          Just (x, r)
            | x == q -> StrEnd (n + 1) False
            | otherwise -> go (n + 1) r

    plainQuotedLength q = go 0
      where
        go !n t = case T.uncons t of
          Nothing -> n
          Just ('\\', r) -> if T.null r then n + 1 else go (n + 2) (T.drop 1 r)
          Just (x, r)
            | x == q -> n + 1
            | otherwise -> go (n + 1) r

    charLiteralLength t = case T.unpack (T.take 4 t) of
      '\'' : x : '\'' : _ | x /= '\\' -> Just 3
      '\'' : '\\' : _ ->
        let body = T.takeWhile (/= '\'') (T.drop 3 t)
            n = 3 + T.length body + 1
         in if n <= 12 && T.length t >= n then Just n else Nothing
      _ -> Nothing

    numberLength s0 = go 0 s0
      where
        radix = any (`T.isPrefixOf` s0) ["0x", "0X", "0b", "0B", "0o", "0O"]
        go !n s = case T.uncons s of
          Just (x, r)
            | not radix && (x == 'e' || x == 'E') -> case T.uncons r of
                Just (sg, r2)
                  | (sg == '+' || sg == '-') && maybe False (isDigit . fst) (T.uncons r2) ->
                      go (n + 2) r2
                _ -> go (n + 1) r
            | isAlphaNum x || x == '.' || x == '_' -> go (n + 1) r
          _ -> n

    isDhallUrl t = "https://" `T.isPrefixOf` t || "http://" `T.isPrefixOf` t
    dhallUrlLength = T.length . T.takeWhile (\x -> not (isSpace x) && x `notElem` (",;(){}[]\"" :: String))

    isDhallPath prev t =
      "./" `T.isPrefixOf` t
        || "../" `T.isPrefixOf` t
        || "~/" `T.isPrefixOf` t
        || (not prev && case T.unpack (T.take 2 t) of ['/', x] -> isPathChar x && x /= '/' && x /= '\\'; _ -> False)

    isPathChar x = not (isSpace x) && x `notElem` (",;(){}[]\"'?" :: String)

    dhallPathLength = go 0
      where
        go !n s = case T.uncons s of
          Just ('/', r)
            | T.isPrefixOf "\"" r ->
                let qn = 1 + plainQuotedLength '"' (T.drop 1 r)
                 in go (n + 1 + qn) (T.drop qn r)
          Just (x, r) | isPathChar x -> go (n + 1) r
          _ -> n

    isDhallEnv t =
      "env:" `T.isPrefixOf` t && case T.uncons (T.drop 4 t) of
        Just (x, _) -> isAlpha x || x == '_' || x == '"'
        Nothing -> False

    isEnvChar x = isAlphaNum x || x == '_'

    isDhallHash t =
      "sha256:" `T.isPrefixOf` t && maybe False (isHexDigit . fst) (T.uncons (T.drop 7 t))

    builtinSlash word after
      | not (Set.null (langBuiltins lang))
      , Just ('/', rest) <- T.uncons after
      , Just (h, _) <- T.uncons rest
      , isAlpha h =
          let word2 = takeIdent rest
              full = word <> "/" <> word2
           in if full `Set.member` langBuiltins lang then Just (T.length full) else Nothing
      | otherwise = Nothing

    sig0 = langApplication lang && not (langDhall lang) && any (`T.isPrefixOf` T.stripStart line) ["->", "=>", "::"]
    haskellLineStart spans = not (langDhall lang) && null spans && st0 == LexNormal
    importLine = langQualifiers lang && not (langDhall lang) && st0 == LexNormal && T.takeWhile isIdent (T.stripStart line) `elem` ["import", "module"]
    importHead t = importLine && T.length t > T.length (T.dropWhile (/= '(') line)

    qualifies after = case T.unpack (T.take 2 after) of
      ['.', x] -> isAlpha x || x == '_'
      _ -> False

    applied after =
      let next = T.stripStart after
       in T.isPrefixOf " " after && case T.uncons next of
            Just (x, _) ->
              not (maybe False ((`T.isPrefixOf` next) . fst) (langBlockComment lang))
                && ( isAlphaNum x
                       || x `elem` ['_', '"', '(', '[', '\\']
                       || langDhall lang && (x `elem` ['{', '`'] || "''" `T.isPrefixOf` next || isDhallPath False next)
                   )
                && not (takeIdent next `Set.member` langKeywords lang)
            Nothing -> False

    takeIdent =
      if '-' `elem` langIdentExtra lang && "--" `elem` langLineComments lang
        then \s -> T.take (identLen s) s
        else T.takeWhile isIdent
      where
        identLen = go 0
        go !n s = case T.uncons s of
          Just ('-', r)
            | any (`T.isPrefixOf` r) ["-", ">", "}"] -> n
            | otherwise -> go (n + 1) r
          Just (x, r) | isIdent x -> go (n + 1) r
          _ -> n

    isIdent x = isAlphaNum x || x == '_' || x `elem` langIdentExtra lang

lexState :: Lang -> LexState -> Text -> LexState
lexState lang st line = snd (lexLine lang st line)
