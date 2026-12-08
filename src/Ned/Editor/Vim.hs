-- | Modal Vim key handling (Normal, Insert, Visual, VisualLine) and Ex command line.
-- Everything below 'vimKeys' is pure over 'Clip' for headless testing.
module Ned.Editor.Vim
  ( Vim (..)
  , Mode (..)
  , Request (..)
  , P (..)
  , Clip (..)
  , newVim
  , vimKeys
  , vimKeysWith
  , feedKeys
  , appStep
  , vimSettle
  , vimBlock
  , vimLabel
  ) where

import Control.Applicative ((<|>))
import Control.Monad (foldM, void)
import Data.Bifunctor (first)
import Data.Char (isAlpha, isDigit, isSpace, isUpper, toLower, toUpper)
import Data.Foldable (toList)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.NanoRope.Measured as Rope
import NanoUI (Input (..), Key (..), Modifiers (..), NanoUI, getClipboard, noModifiers, setClipboard)
import NanoUI.Input (inputKeysElem)
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import Ned.Editor.Keys (Keymap, applyKeysWith, hostKeymap, isPrimary)
import Ned.Editor.Tabular (compilePattern, expandRange, parseTabular, posix, tabularizeLines)
import Ned.Text (clamp, classOf, indentOf, isWordChar, longLineLimit, showT)
import Text.Read (readMaybe)
import Text.Regex.TDFA (CompOption (..), ExecOption (..), Regex, defaultCompOpt, defaultExecOpt, matchAllText)
import Text.Regex.TDFA.Text (compile)

--------------------------------------------------------------------------------
-- State
--------------------------------------------------------------------------------

data Mode = Normal | Insert | Visual | VisualLine
  deriving (Eq, Show)

data Vim = Vim
  { vimMode :: !Mode
  , vimAnchor :: !Int
  , vimCursor :: !Int -- ^ Inclusive character offset in Visual/VisualLine modes.
  , vimPending :: !Text
  , vimLastFind :: !(Maybe (Char, Char))
  , vimLastTabular :: !(Maybe Text) -- ^ Last @:Tabularize@ argument for bare @:Tabularize@ repeat.
  , vimRequests :: ![Request]
  , vimHeld :: !Int   -- ^ Consecutive key-repeat frames for accelerated j/k scrolling.
  , vimMarks :: !(Maybe (Int, Int)) -- ^ Last visual selection endpoints for @'<@ / @'>@.
  }

-- | Application-level actions requested by Vim commands.
data Request
  = FindFile
  | Grep
  | OpenWorkspace
  | ToggleTree
  | FindBar
  | FindAgain !Bool
  | Search !Text !Bool !Bool -- ^ needle, wholeWord, forward
  | Save
  | Quit !Bool
  | QuitAll !Bool
  | NextTab !Bool
  | Edit !FilePath !Bool
  | Revert
  | NewFile !Bool
  | NewTab !(Maybe FilePath)
  | ClearFind
  | Definition
  | Hover
  | NextDiagnostic !Bool
  | Message !Text
  deriving (Eq, Show)

data Clip m = Clip
  { clipGet :: m (Maybe Text)
  , clipSet :: Text -> m ()
  }

newVim :: Vim
newVim = Vim Normal 0 0 T.empty Nothing Nothing [] 0 Nothing

isVisual :: Vim -> Bool
isVisual v = vimMode v == Visual || vimMode v == VisualLine

vimLabel :: Vim -> Text
vimLabel v = case vimMode v of
  Normal -> "NORMAL"
  Insert -> "INSERT"
  Visual -> "VISUAL"
  VisualLine -> "V-LINE"

vimBlock :: Vim -> Buffer -> Maybe Int
vimBlock v b = case vimMode v of
  Insert -> Nothing
  Normal -> Just (B.bufCursor b)
  _ -> Just (min (B.size b) (vimCursor v))

leaderKeys :: [(String, Request)]
leaderKeys =
  [ ("ff", FindFile)
  , ("fg", Grep)
  , ("fw", OpenWorkspace)
  , ("d", ToggleTree)
  ]

-- | Leader alignment bindings (@SPC a ...@); 'Nothing' opens @:Tabularize /@.
alignKeys :: [(String, Maybe Text)]
alignKeys =
  [ (" aa", Nothing)
  , (" a(", Just "/\\(/r0"), (" a)", Just "/\\)/l0")
  , (" a[", Just "/\\[/r0"), (" a]", Just "/\\]/l0")
  , (" a{", Just "/\\{"), (" a}", Just "/\\}")
  , (" a<", Just "/<\\S*>"), (" a>", Just "/\\S*>")
  , (" a:", Just "/:+"), (" a=", Just "/=\\S*"), (" a,", Just "/,/l0r1")
  ]

appKeys :: [(String, [Request])]
appKeys =
  [ ("n", [FindAgain True])
  , ("N", [FindAgain False])
  , ("/", [FindBar])
  , ("?", [FindBar])
  , ("gt", [NextTab True])
  , ("gT", [NextTab False])
  , ("gd", [Definition])
  , ("g]", [NextDiagnostic True])
  , ("g[", [NextDiagnostic False])
  , ("K", [Hover])
  , ("ZZ", [Save, Quit False])
  , ("ZQ", [Quit True])
  ]
    ++ [(" " ++ ks, [r]) | (ks, r) <- leaderKeys]

-- | Incremental matcher for buffer-independent app bindings (shared with the file tree).
appStep :: String -> P [Request]
appStep s
  | Just rs <- lookup s appKeys = Got rs
  | any ((s `isPrefixOf`) . fst) appKeys = More
  | otherwise = Bad

--------------------------------------------------------------------------------
-- Key dispatch
--------------------------------------------------------------------------------

vimKeys :: Input -> Int -> Vim -> Buffer -> NanoUI (Vim, Buffer)
vimKeys = vimKeysWith hostKeymap (Clip getClipboard (void . setClipboard))

-- | Keymap-parameterized 'vimKeys' with an injectable clipboard for headless tests.
vimKeysWith :: Monad m => Keymap -> Clip m -> Input -> Int -> Vim -> Buffer -> m (Vim, Buffer)
vimKeysWith km clip inp page v b = case vimMode v of
  Insert
    | KeyEscape `elem` keys -> applyEdits b >>= feed "\ESC"
    | ctrlOnly && KeyChar 'w' `elem` keys -> feed "\ETB" b
    | otherwise -> (v,) <$> applyEdits b
  _
    | ctrlOnly, Just cs@(_ : _) <- traverse control [c | KeyChar c <- keys] ->
        feed cs b
    | isPrimary km mods -> vimSettle True v <$> applyEdits b
    | modCtrl mods && not (modAlt mods) || modSuper mods -> pure (v, b)
    | otherwise ->
        feedKeys clip page (concatMap accelerate (mapMaybe named keys ++ T.unpack (inputChars inp))) (v {vimHeld = held}, b)
  where
    mods = inputModifiers inp
    keys = toList (inputKeys inp)
    ctrlOnly = mods == noModifiers {modCtrl = True}
    applyEdits = applyKeysWith km (clipGet clip) (\t -> True <$ clipSet clip t) inp page
    feed ks = feedKeys clip page ks . (v,)
    held
      | any repeating [KeyChar 'j', KeyChar 'k', KeyDown, KeyUp] = vimHeld v + 1
      | null keys = vimHeld v
      | otherwise = 0
    repeating k = inputKeysElem k (inputKeys inp) && not (inputKeysElem k (inputKeysNew inp))
    stride = 1 + length (takeWhile (<= held) [7, 12, 17, 21, 24, 26, 28, 30 :: Int])
    accelerate c
      | (c == 'j' || c == 'k') && stride > 1 && T.null (vimPending v) = show stride ++ [c]
      | otherwise = [c]
    control = \case
      'n' -> Just '\SO'
      'p' -> Just '\DLE'
      'r' -> Just '\DC2'
      'd' -> Just '\EOT'
      'u' -> Just '\NAK'
      _ -> Nothing
    commandLine = ":" `T.isPrefixOf` vimPending v
    named = \case
      KeyEscape -> Just '\ESC'
      KeyEnter -> Just '\r'
      KeyBackspace -> Just '\b'
      _ | commandLine -> Nothing
      KeyDelete -> Just '\DEL'
      KeyLeft -> Just 'h'
      KeyRight -> Just 'l'
      KeyUp | modAlt mods -> Just '\STX'
      KeyDown | modAlt mods -> Just '\ACK'
      KeyUp -> Just 'k'
      KeyDown -> Just 'j'
      KeyHome -> Just '0'
      KeyEnd -> Just '$'
      KeyPageUp -> Just '\STX'
      KeyPageDown -> Just '\ACK'
      _ -> Nothing

feedKeys :: Monad m => Clip m -> Int -> String -> (Vim, Buffer) -> m (Vim, Buffer)
feedKeys clip page ks st = foldM (flip (key clip page)) st ks

key :: Monad m => Clip m -> Int -> Char -> (Vim, Buffer) -> m (Vim, Buffer)
key clip page c (v, b) = marked <$> key' clip page c (v, b)
  where
    marked (v', b')
      | isVisual v && not (isVisual v') = (v' {vimMarks = Just (vimAnchor v, vimCursor v)}, b')
      | otherwise = (v', b')

key' :: Monad m => Clip m -> Int -> Char -> (Vim, Buffer) -> m (Vim, Buffer)
key' clip page c (v, b) = case vimMode v of
  Insert -> pure $ case c of
    '\ESC' -> (v {vimMode = Normal}, stepBack b)
    '\r' -> (v, B.newline b)
    '\b' -> (v, B.backspace b)
    '\DEL' -> (v, B.deleteForward b)
    '\ETB' -> (v, B.deleteWordBack b)
    _ | c >= ' ' -> (v, B.insertText (T.singleton c) b)
    _ -> (v, b)
  _ | Just (':', typed) <- T.uncons pending -> case c of
    '\ESC' -> pure (done, b)
    '\r' -> tidy <$> ex clip typed done b
    '\b' -> pure (v {vimPending = T.dropEnd 1 pending}, b)
    _ | c >= ' ' -> pure (v {vimPending = T.snoc pending c}, b)
    _ -> pure (v, b)
  _ | c == '\ESC' -> pure . tidy $ case vimMode v of
    _ | not (T.null pending) -> (done, b)
    Normal -> (v, b)
    _ -> leaveVisual v b
  _ -> case command clip page v (T.unpack keys) of
    More -> pure (v {vimPending = keys}, b)
    Bad -> pure (done, b)
    Got step -> tidy <$> step done b
  where
    pending = vimPending v
    keys = T.snoc pending c
    done = v {vimPending = T.empty}
    stepBack buf =
      let (_, col) = B.cursorPosition buf
       in B.setCursor False (if col > 0 then B.bufCursor buf - 1 else B.bufCursor buf) buf

tidy :: (Vim, Buffer) -> (Vim, Buffer)
tidy (v, b) = case vimMode v of
  Insert -> (v, b)
  Normal -> (v, onChar (if B.hasSelection b then B.setCursor False (fst (B.selectionRange b)) b else b))
  _ ->
    let v' = v {vimCursor = min (vimCursor v) (lineEnd b (lastLine b))}
     in (v', shown v' b)

-- | Reconcile Vim mode after external buffer changes (mouse drags enter Visual when @picked@).
vimSettle :: Bool -> Vim -> Buffer -> (Vim, Buffer)
vimSettle picked v b = case vimMode v of
  Insert -> (v, b)
  _ | isVisual v && same (shown v b) -> (v, b)
  _ | B.hasSelection b && picked ->
        let v' = v {vimMode = Visual, vimAnchor = if c > a then a else a - 1, vimCursor = if c > a then c - 1 else c}
         in (v', shown v' b)
  _ -> (v {vimMode = Normal}, onChar (B.setCursor False (min a c) b))
  where
    a = B.bufAnchor b
    c = B.bufCursor b
    same b' = B.bufAnchor b' == a && B.bufCursor b' == c

leaveVisual :: Vim -> Buffer -> (Vim, Buffer)
leaveVisual v b = (v {vimMode = Normal}, B.setCursor False (vimCursor v) b)

-- | Project inclusive Visual/VisualLine bounds onto the buffer's exclusive selection.
shown :: Vim -> Buffer -> Buffer
shown v b = case vimMode v of
  VisualLine
    | lc >= la -> B.placeCaret (B.lineStart b la) (B.lineStart b (lc + 1)) b
    | otherwise -> B.placeCaret (B.lineStart b (la + 1)) (B.lineStart b lc) b
  _
    | c >= a -> B.placeCaret a (c + 1) b
    | otherwise -> B.placeCaret (a + 1) c b
  where
    a = vimAnchor v
    c = vimCursor v
    la = B.lineOf b a
    lc = B.lineOf b c

-- | Clamp Normal-mode caret onto a real character (off line ends and trailing empty line).
onChar :: Buffer -> Buffer
onChar b
  | ln > lastLine b = onChar (putCaret (B.lineStart b (lastLine b)) b)
  | len > 0 && col >= len = putCaret (B.lineStart b ln + len - 1) b
  | otherwise = b
  where
    (ln, col) = B.cursorPosition b
    len = B.lineLength b ln

putCaret :: Int -> Buffer -> Buffer
putCaret p = B.placeCaret p p

--------------------------------------------------------------------------------
-- Commands
--------------------------------------------------------------------------------

data P a = More | Bad | Got a
  deriving (Functor)

orElse :: P a -> P a -> P a
orElse (Got a) _ = Got a
orElse Bad q = q
orElse More (Got a) = Got a
orElse More _ = More

type Step m = Vim -> Buffer -> m (Vim, Buffer)

command :: Monad m => Clip m -> Int -> Vim -> String -> P (Step m)
command clip page v s0 = case vimMode v of
  Normal -> case s of
    [] -> More
    o : rest | o `elem` ("dcy<>" :: String) -> operator o rest
    ":" | Nothing <- count -> More
    _ -> normalAction `orElse` alignAction `orElse` requests `orElse` (moving <$> motion page v s)
  _ -> case s of
    [] -> More
    _ -> visualAction `orElse` alignAction `orElse` requests `orElse` (object <$> textObject s) `orElse` (moving <$> motion page v s)
  where
    (count, s) = counted s0
    n = fromMaybe 1 count
    pureStep f = Got (\v' b -> pure (f v' b))
    enter m = pureStep (\v' b -> let c = B.bufCursor b in (v' {vimMode = m, vimAnchor = c, vimCursor = c}, b))
    insertAt f = pureStep (\v' b -> (v' {vimMode = Insert}, B.setCursor False (f b) b))

    normalAction = case s of
      "i" -> insertAt B.bufCursor
      "a" -> insertAt (\b -> min (lineEnd b (line b)) (B.bufCursor b + 1))
      "I" -> insertAt (\b -> B.firstNonBlank b (line b))
      "A" -> insertAt (\b -> lineEnd b (line b))
      "o" -> pureStep (\v' b -> (v' {vimMode = Insert}, B.newline (B.moveEnd False b)))
      "O" -> pureStep $ \v' b ->
        let st = B.lineStart b (line b)
            indent = indentOf (lineHead b (line b))
         in (v' {vimMode = Insert}, B.setCursor False (st + T.length indent) (B.replace st st (indent <> "\n") b))
      [k] | k == 'x' || k == '\DEL' -> operator 'd' "l"
      "X" -> operator 'd' "h"
      "s" -> operator 'c' "l"
      "S" -> operator 'c' "c"
      "D" -> operator 'd' "$"
      "C" -> operator 'c' "$"
      "Y" -> operator 'y' "y"
      [k] | k == 'p' || k == 'P' -> Got (paste clip (k == 'p') n)
      "u" -> pureStep (\v' b -> (v', times n B.undo b))
      "\DC2" -> pureStep (\v' b -> (v', times n B.redo b))
      "J" -> pureStep (\v' b -> (v', times (max 1 (n - 1)) joinLine b))
      "r" -> More
      ['r', ch] | ch >= ' ' -> pureStep (\v' b -> (v', replaceChars ch n b))
      "~" -> pureStep (\v' b -> (v', toggleCase n b))
      [k] | k == '*' || k == '#' -> pureStep $ \v' b ->
        (request [maybe (Message "No word under the caret") (\w -> Search w True (k == '*')) (wordUnder b)] v', b)
      "v" -> enter Visual
      "V" -> enter VisualLine
      _ -> Bad

    visualAction = case s of
      _ | Just (o, whole) <- lookup s visualOps -> Got $ \v' b ->
            let sp = visualSpan v' b
             in operate clip o (if whole then uncurry Lines (spanLines b sp) else sp) (min (vimAnchor v') (vimCursor v')) v' b
      [k] | k == 'p' || k == 'P' -> Got (putOver clip)
      [k] | k == '*' || k == '#' -> pureStep $ \v' b ->
        let (i, j) = spanRange b (visualSpan v' b)
            t = slice b i j
            (v'', b') = leaveVisual v' b
         in if T.any (== '\n') t
              then (request [Message "Select within one line to search for it"] v', b)
              else (request [Search t False (k == '*')] v'', B.setCursor False i b')
      "o" -> pureStep (\v' b -> (v' {vimAnchor = vimCursor v', vimCursor = vimAnchor v'}, b))
      "v" -> switch Visual
      "V" -> switch VisualLine
      "J" -> pureStep $ \v' b ->
        let (l1, l2) = spanLines b (visualSpan v' b)
         in (v' {vimMode = Normal}, times (max 1 (l2 - l1)) joinLine (B.setCursor False (B.lineStart b l1) b))
      "~" -> recase (T.map swapCase)
      "u" -> recase T.toLower
      "U" -> recase T.toUpper
      ":" -> pureStep (\v' b -> let (v'', b') = leaveVisual v' b in (v'' {vimPending = ":'<,'>"}, b'))
      _ -> Bad

    visualOps =
      [ ("d", ('d', False)), ("x", ('d', False)), ("\DEL", ('d', False)), ("D", ('d', True)), ("X", ('d', True))
      , ("y", ('y', False)), ("Y", ('y', True))
      , ("c", ('c', False)), ("s", ('c', False)), ("C", ('c', True)), ("S", ('c', True))
      , (">", ('>', False)), ("<", ('<', False))
      ]

    switch m = pureStep $ \v' b ->
      if vimMode v' == m then leaveVisual v' b else (v' {vimMode = m}, b)

    recase f = pureStep $ \v' b ->
      let (i, j) = spanRange b (visualSpan v' b)
       in (v' {vimMode = Normal}, B.setCursor False i (B.replace i j (f (slice b i j)) b))

    requests = (\rs v' b -> pure (request rs v', b)) <$> appStep s

    alignAction
      | Just target <- lookup s alignKeys = pureStep $ \v' b ->
          let (v1, b1) = if vimMode v' == Normal then (v', b) else leaveVisual v' b
           in case (target, vimMode v') of
                (Nothing, Normal) ->
                  let off = min (lastLine b - line b) (n - 1)
                   in (v1 {vimPending = (if off > 0 then ":.,+" <> showT off else ":") <> "Tabularize /"}, b1)
                (Nothing, _) -> (v1 {vimPending = ":'<,'>Tabularize /"}, b1)
                (Just arg, Normal) -> tabularize False (line b) (clampLine b (line b + n - 1)) arg v1 b1
                (Just arg, _) -> let (l1, l2) = spanLines b (visualSpan v' b) in tabularize False l1 l2 arg v1 b1
      | any ((s `isPrefixOf`) . fst) alignKeys = More
      | otherwise = Bad

    moving m v' b = pure $
      case mGo m count (putCaret (position v' b) b) of
        Nothing -> (v', b)
        Just b' ->
          let v'' = remember m v'
           in if vimMode v' == Normal then (v'', b') else (v'' {vimCursor = B.bufCursor b'}, b')

    object f v' b = pure $ case f (B.setCursor False (vimCursor v') b) of
      Just (i, j) | j > i -> (v' {vimMode = Visual, vimAnchor = i, vimCursor = j - 1}, b)
      _ -> (v', b)

    operator o rest = case s' of
      [] -> More
      [x] | x == o -> Got $ \v' b ->
        let l = line b
         in operate clip o (Lines l (max l (clampLine b (l + total - 1)))) (B.bufCursor b) v' b
      _ -> (onObject <$> textObject s') `orElse` (onMotion <$> motion page v s')
      where
        (count2, s') = counted rest
        both = ((*) <$> count <*> count2) <|> count <|> count2
        total = fromMaybe 1 both
        onObject f v' b = case f b of
          Just (i, j) -> operate clip o (Chars i j) i v' b
          Nothing -> pure (v', b)
        onMotion m v' b =
          -- In Vim, cw behaves like ce when starting on a non-space character.
          let m' = if o == 'c' && s' == "w" && not (isSpace (charAt b c)) then changeWord else m
              c = B.bufCursor b
           in case mGo m' both b of
                Nothing -> pure (v', b)
                Just b' ->
                  let t = B.bufCursor b'
                      sp = case mKind m' of
                        Linewise -> Lines (B.lineOf b (min c t)) (clampLine b (B.lineOf b (max c t)))
                        Inclusive -> Chars (min c t) (min (B.size b) (max c t + 1))
                        Exclusive -> exclusiveSpan (s' == "w") b (min c t) (max c t)
                   in operate clip o sp (min c t) (remember m' v') b

request :: [Request] -> Vim -> Vim
request rs v = v {vimRequests = vimRequests v ++ rs}

wordUnder :: Buffer -> Maybe Text
wordUnder b =
  let c = B.bufCursor b
      end = lineEnd b (line b)
      at = c + T.length (T.takeWhile (not . isWordChar) (slice b c (min end (c + longLineLimit))))
   in if at >= end then Nothing else Just (uncurry (slice b) (B.wordRangeAt at b))

remember :: Motion -> Vim -> Vim
remember m v = v {vimLastFind = mFind m <|> vimLastFind v}

counted :: String -> (Maybe Int, String)
counted s = case span isDigit s of
  (ds@(d : _), rest) | d /= '0' -> (Just (min 99999 (fromMaybe 1 (readMaybe ds))), rest)
  _ -> (Nothing, s)

position :: Vim -> Buffer -> Int
position v b = if vimMode v == Normal then B.bufCursor b else vimCursor v

--------------------------------------------------------------------------------
-- Ex command line
--------------------------------------------------------------------------------

ex :: Monad m => Clip m -> Text -> Vim -> Buffer -> m (Vim, Buffer)
ex clip typed v b = case range v b (T.unpack (T.stripStart typed)) of
  Left err -> say err
  Right (lns, rest) -> case (lns, dropSpaces rest) of
    ([], "") -> pure (v, b)
    (_ : _, "") -> pure (v, B.setCursor False (B.firstNonBlank b (clampLine b (last lns - 1))) b)
    (_, s) -> run lns (commandName s)
  where
    say msg = pure (request [Message msg] v, b)
    ask rs = pure (request rs v, b)
    dirty = B.isDirty b
    run lns (name, bang, arg)
      | name `is` ("write", 1) = ask [Save]
      | name `is` ("wq", 2) = ask [Save, Quit bang]
      | name `is` ("xit", 1) = ask ([Save | dirty] ++ [Quit bang])
      | name `is` ("quit", 1) = ask [Quit bang]
      | name `is` ("qall", 2) || name `is` ("quitall", 5) = ask [QuitAll bang]
      | name `is` ("edit", 1) = case arg of
          "" | dirty && not bang -> say "No write since last change (add ! to override)"
             | otherwise -> ask [Revert]
          path -> ask [Edit path bang]
      | name `is` ("enew", 3) = ask [NewFile bang]
      | name `is` ("tabnext", 4) = ask [NextTab True]
      | name `is` ("tabprevious", 4) || name `is` ("tabNext", 4) = ask [NextTab False]
      | name `is` ("tabnew", 6) || name `is` ("tabedit", 4) = ask [NewTab (if null arg then Nothing else Just arg)]
      | name `is` ("nohlsearch", 3) = ask [ClearFind]
      | name `is` ("substitute", 1) = within lns (\l1 l2 -> substitute l1 l2 arg v b)
      | not bang, name `is` ("Tabularize", 3) = within lns (\l1 l2 -> pure (tabularize False l1 l2 (T.pack arg) v b))
      | not bang, name `is` ("GTabularize", 4) =
          let gLns = if null lns then [1, lastLine b + 1] else lns
           in within gLns (\l1 l2 -> pure (tabularize True l1 l2 (T.pack arg) v b))
      | name `is` ("delete", 1) = within lns (\l1 l2 -> operate clip 'd' (Lines l1 l2) (B.bufCursor b) v b)
      | name `is` ("yank", 1) = within lns (\l1 l2 -> operate clip 'y' (Lines l1 l2) (B.bufCursor b) v b)
      | otherwise = say ("Not an editor command: " <> T.strip typed)
    within lns f
      | any (\n -> n < 0 || n > lastLine b + 1) lns = say "Invalid range"
      | otherwise = case reverse lns of
          [] -> f (line b) (line b)
          [n] -> f (max 0 (n - 1)) (max 0 (n - 1))
          n2 : n1 : _ -> f (max 0 (min n1 n2 - 1)) (max 0 (max n1 n2 - 1))

is :: String -> (String, Int) -> Bool
is name (full, least) = length name >= least && name `isPrefixOf` full

commandName :: String -> (String, Bool, String)
commandName s = case span isAlpha s of
  (name, '!' : rest) -> (name, True, trim rest)
  (name, rest)
    | name `is` ("substitute", 1) -> (name, False, rest)
    | name `is` ("Tabularize", 3) || name `is` ("GTabularize", 4) -> (name, False, dropSpaces rest)
    | otherwise -> (name, False, trim rest)

dropSpaces, trim :: String -> String
dropSpaces = dropWhile isSpace
trim = dropSpaces . reverse . dropSpaces . reverse

range :: Vim -> Buffer -> String -> Either Text ([Int], String)
range v b s0 = case dropSpaces s0 of
  '%' : rest -> Right ([1, lastLine b + 1], rest)
  s -> addresses [] s
  where
    current = line b + 1
    addresses acc s = do
      (at, rest) <- address s
      case (at, dropSpaces rest) of
        (Nothing, ',' : _) | null acc -> addresses acc (show current ++ rest)
        (Nothing, _) -> Right (reverse acc, rest)
        (Just n, ',' : rest') -> addresses (n : acc) rest'
        (Just n, rest') -> Right (reverse (n : acc), rest')
    address s = do
      (base, rest) <- case dropSpaces s of
        '.' : r -> Right (Just current, r)
        '$' : r -> Right (Just (lastLine b + 1), r)
        '\'' : m : r
          | m == '<' || m == '>' -> case vimMarks v of
              Just (i, j) ->
                let pick = if m == '<' then min else max
                 in Right (Just (B.lineOf b (min (B.size b) (pick i j)) + 1), r)
              Nothing -> Left "Mark not set"
          | otherwise -> Left ("Unknown mark: '" <> T.singleton m)
        r@(d : _) | isDigit d -> let (ds, r') = span isDigit r in Right (Just (number ds), r')
        r -> Right (Nothing, r)
      Right (offsets base rest)
    offsets base = \case
      c : r
        | c == '+' || c == '-' ->
            let (ds, r') = span isDigit r
                n = if null ds then 1 else number ds
             in offsets (Just (fromMaybe current base + (if c == '+' then n else negate n))) r'
      r -> (base, r)
    number = fromMaybe maxBound . readMaybe . take 9

-- | Execute @:s/pattern/replacement/[gi]@ over lines @[l1..l2]@ as a single undo step.
substitute :: Monad m => Int -> Int -> String -> Vim -> Buffer -> m (Vim, Buffer)
substitute l1 l2 arg v b = pure $ case arg of
  d : rest | not (isAlpha d || isDigit d || isSpace d || d == '\\') -> case splitOn d rest of
    (pat, rep, flags)
      | any (`notElem` ("gi" :: String)) flags -> say ("Unknown flags: " <> T.pack flags)
      | otherwise -> case compile (defaultCompOpt {caseSensitive = 'i' `notElem` flags}) (defaultExecOpt {captureGroups = True}) (T.pack (posix pat)) of
          Left _ -> say ("Bad pattern: " <> T.pack pat)
          Right re -> apply re (replacement rep) ('g' `elem` flags) pat
  _ -> say "Usage: :s/pattern/replacement/[gi]"
  where
    say msg = (request [Message msg] v, b)
    apply :: Regex -> [Either Text Int] -> Bool -> String -> (Vim, Buffer)
    apply re rep global pat =
      let done = [(l, t, subLine re rep global t) | l <- [l1 .. l2], let t = B.lineText b l]
          changed = [l | (l, _, Just _) <- done]
       in case changed of
            [] -> say ("Pattern not found: " <> T.pack pat)
            firstL : _ ->
              let final = last changed
                  new = T.intercalate "\n" [fromMaybe t t' | (l, t, t') <- done, l >= firstL, l <= final]
                  st = B.lineStart b firstL
                  b' = B.replace st (lineEnd b final) new b
               in (v, B.setCursor False (B.firstNonBlank b' (B.lineOf b' (st + T.length new))) b')

subLine :: Regex -> [Either Text Int] -> Bool -> Text -> Maybe Text
subLine re rep global t = case (if global then id else take 1) (map toList (matchAllText re t)) of
  [] -> Nothing
  ms -> Just (T.concat (go 0 ms))
  where
    go at = \case
      [] -> [T.drop at t]
      m@((_, (o, len)) : _) : rest -> T.take (o - at) (T.drop at t) : map (piece m) rep ++ go (o + len) rest
      [] : rest -> go at rest
    piece m = \case
      Left lit -> lit
      Right g -> maybe T.empty fst (listToMaybe (drop g m))

replacement :: String -> [Either Text Int]
replacement = \case
  [] -> []
  '&' : rest -> Right 0 : replacement rest
  '\\' : c : rest
    | isDigit c -> Right (fromEnum c - fromEnum '0') : replacement rest
    | c == 'r' || c == 'n' -> Left "\n" : replacement rest
    | c == 't' -> Left "\t" : replacement rest
    | otherwise -> Left (T.singleton c) : replacement rest
  c : rest -> Left (T.singleton c) : replacement rest

-- | Execute @:Tabularize@ or @:GTabularize@ over lines @[l1..l2]@ as a single undo step.
tabularize :: Bool -> Int -> Int -> Text -> Vim -> Buffer -> (Vim, Buffer)
tabularize gMode l1 l2 rawArg v b = either (\msg -> (request [Message msg] v, b)) apply $ do
  arg <- maybe (Left "No previous Tabularize pattern") Right (if T.null rawArg then vimLastTabular v else Just rawArg)
  (pat, fmt) <- parseTabular arg
  matcher <- compilePattern pat
  pure (arg, pat, fmt, matcher)
  where
    apply (arg, pat, fmt, matcher) =
      let v' = v {vimLastTabular = Just arg}
          bounds = if gMode || l1 < l2 then Just (l1, l2) else expandRange (B.lineText b) (lastLine b) matcher l1
       in case bounds of
            Nothing -> (request [Message ("Pattern not found: " <> pat)] v', b)
            Just (top, bot) ->
              let old = [B.lineText b l | l <- [top .. bot]]
                  aligned = tabularizeLines gMode matcher fmt old
                  changed = [l | (l, o, n) <- zip3 [top .. bot] old aligned, o /= n]
               in case changed of
                    [] -> (v', b)
                    firstL : _ ->
                      let final = last changed
                          curLine = line b
                          curCol = B.bufCursor b - B.lineStart b curLine
                          new = T.intercalate "\n" (take (final - firstL + 1) (drop (firstL - top) aligned))
                          b' = B.replace (B.lineStart b firstL) (lineEnd b final) new b
                       in (v', B.setCursor False (B.lineStart b' curLine + min curCol (B.lineLength b' curLine)) b')

splitOn :: Char -> String -> (String, String, String)
splitOn d s0 =
  let (pat, r1) = part s0
      (rep, r2) = part r1
   in (pat, rep, trim r2)
  where
    part = \case
      [] -> ([], [])
      '\\' : c : rest | c == d -> first (c :) (part rest)
      '\\' : c : rest -> first (\x -> '\\' : c : x) (part rest)
      c : rest
        | c == d -> ([], rest)
        | otherwise -> first (c :) (part rest)

--------------------------------------------------------------------------------
-- Motions
--------------------------------------------------------------------------------

data Kind = Exclusive | Inclusive | Linewise
  deriving (Eq)

data Motion = Motion
  { mKind :: !Kind
  , mFind :: !(Maybe (Char, Char))
  , mGo :: Maybe Int -> Buffer -> Maybe Buffer
  }

motion :: Int -> Vim -> String -> P Motion
motion page v = \case
  "h" -> left
  "\b" -> left
  "l" -> exclusive (\n b -> to b (min (lineEnd b (line b)) (B.bufCursor b + n)))
  [k] | k == 'j' || k == '\SO' -> linewise (\n b -> if line b >= lastLine b then Nothing else Just (B.moveLines (min n (lastLine b - line b)) False b))
  [k] | k == 'k' || k == '\DLE' -> linewise (\n b -> if line b <= 0 then Nothing else Just (B.moveLines (negate (min n (line b))) False b))
  [k] | k == '+' || k == '\r' -> linewise (\n b -> nonBlank b (line b + n))
  "-" -> linewise (\n b -> nonBlank b (line b - n))
  "w" -> exclusive (\n b -> Just (times n (B.moveWordRight False) b))
  "b" -> exclusive (\n b -> Just (times n (B.moveWordLeft False) b))
  "e" -> Got (Motion Inclusive Nothing (\cnt -> Just . times (fromMaybe 1 cnt) wordEnd))
  "0" -> exclusive (\_ b -> to b (B.lineStart b (line b)))
  "^" -> exclusive (\_ b -> to b (B.firstNonBlank b (line b)))
  "$" -> exclusive (\n b -> to b (lineEnd b (clampLine b (line b + n - 1))))
  "g" -> More
  "gg" -> Got (Motion Linewise Nothing (\cnt b -> nonBlank b (maybe 0 (subtract 1) cnt)))
  "G" -> Got (Motion Linewise Nothing (\cnt b -> nonBlank b (maybe (lastLine b) (subtract 1) cnt)))
  "}" -> exclusive (\n b -> Just (times n (\b' -> B.setCursor False (paragraph True b') b') b))
  "{" -> exclusive (\n b -> Just (times n (\b' -> B.setCursor False (paragraph False b') b') b))
  [k] | k `elem` ("fFtT" :: String) -> More
  [k, ch] | k `elem` ("fFtT" :: String) -> Got (findChar k ch)
  ";" -> maybe Bad (\(k, ch) -> Got (findChar k ch) {mFind = Nothing}) (vimLastFind v)
  "," -> maybe Bad (\(k, ch) -> Got (findChar (reverseFind k) ch) {mFind = Nothing}) (vimLastFind v)
  "\EOT" -> scroll (max 1 (page `div` 2))
  "\NAK" -> scroll (negate (max 1 (page `div` 2)))
  "\ACK" -> scroll page
  "\STX" -> scroll (negate page)
  _ -> Bad
  where
    scroll by = linewise (\n b -> Just (B.moveLines (n * by) False b))
    left = exclusive (\n b -> to b (max (B.lineStart b (line b)) (B.bufCursor b - n)))
    exclusive f = Got (Motion Exclusive Nothing (f . fromMaybe 1))
    linewise f = Got (Motion Linewise Nothing (f . fromMaybe 1))
    reverseFind = \case 'f' -> 'F'; 'F' -> 'f'; 't' -> 'T'; _ -> 't'

to :: Buffer -> Int -> Maybe Buffer
to b off = Just (B.setCursor False off b)

nonBlank :: Buffer -> Int -> Maybe Buffer
nonBlank b ln = to b (B.firstNonBlank b (clampLine b ln))

changeWord :: Motion
changeWord = Motion Inclusive Nothing $ \cnt b ->
  Just (times (fromMaybe 1 cnt - 1) wordEnd (B.setCursor False (fromMaybe (B.bufCursor b) (endOfWord b (B.bufCursor b))) b))

wordEnd :: Buffer -> Buffer
wordEnd b = maybe b (\e -> B.setCursor False e b) (endOfWord b (B.bufCursor b + 1))

endOfWord :: Buffer -> Int -> Maybe Int
endOfWord b off =
  let t = B.textAfter b off
      spaces = T.length (T.takeWhile isSpace t)
      rest = T.drop spaces t
   in case T.uncons rest of
        Nothing -> Nothing
        Just (x, _) -> Just (off + spaces + T.length (T.takeWhile ((== classOf x) . classOf) rest) - 1)

paragraph :: Bool -> Buffer -> Int
paragraph down b =
  case filter blank (dropWhile blank lns) of
    (_, st, _) : _ -> st
    [] -> if down then B.size b else 0
  where
    l = line b
    n = B.lineCount b
    starts = map (B.lineStart b)
    blank (i, st, next) = if i == n - 1 then next == st else next == st + 1
    lns
      | down = let ss = starts [l + 1 .. n] in zip3 [l + 1 .. n - 1] ss (drop 1 ss)
      | otherwise = let ss = starts [l, l - 1 .. 0] in zip3 [l - 1, l - 2 .. 0] (drop 1 ss) ss

findChar :: Char -> Char -> Motion
findChar k ch = Motion (if k == 'f' || k == 't' then Inclusive else Exclusive) (Just (k, ch)) $ \cnt b ->
  let n = fromMaybe 1 cnt
      st = B.lineStart b (line b)
      col = B.bufCursor b - st
      found = [i | (i, x) <- zip [0 ..] (T.unpack (lineHead b (line b))), x == ch]
      pick = listToMaybe . drop (n - 1)
   in case k of
        'f' -> to b . (st +) =<< pick (filter (> col) found)
        't' -> to b . (\i -> st + i - 1) =<< pick (filter (> col + 1) found)
        'F' -> to b . (st +) =<< pick (reverse (filter (< col) found))
        _ -> to b . (\i -> st + i + 1) =<< pick (reverse (filter (< col - 1) found))

-- | Vim exclusive-motion adjustment (linewise when crossing from indentation to col 0; trims trailing newline).
exclusiveSpan :: Bool -> Buffer -> Int -> Int -> Span
exclusiveSpan byWord b from end
  | le > ls && not byWord && atStart && from <= B.firstNonBlank b ls = Lines ls (le - 1)
  | le > ls && (byWord || atStart) = Chars from (max from (lineEnd b (le - 1)))
  | otherwise = Chars from end
  where
    ls = B.lineOf b from
    le = B.lineOf b end
    atStart = end == B.lineStart b le

--------------------------------------------------------------------------------
-- Text objects
--------------------------------------------------------------------------------

textObject :: String -> P (Buffer -> Maybe (Int, Int))
textObject = \case
  [k] | k == 'i' || k == 'a' -> More
  [k, o]
    | k == 'i' || k == 'a' -> case o of
        'w' -> Got (Just . word (k == 'a'))
        _ | Just (open, close) <- lookup o brackets -> Got (bracket (k == 'a') open close)
        _ | o `elem` ("\"'`" :: String) -> Got (quoted (k == 'a') o)
        _ -> Bad
  _ -> Bad
  where
    brackets =
      [(c, p) | p@(open, close) <- [('(', ')'), ('[', ']'), ('{', '}'), ('<', '>')], c <- [open, close]]
        ++ [('b', ('(', ')')), ('B', ('{', '}'))]

word :: Bool -> Buffer -> (Int, Int)
word around b
  | not around = (i, j)
  | trailing > 0 = (i, j + trailing)
  | otherwise = (i - leading, j)
  where
    (i, j) = B.wordRangeAt (B.bufCursor b) b
    blank c = c == ' ' || c == '\t'
    trailing = T.length (T.takeWhile blank (B.textAfter b j))
    leading = T.length (T.takeWhileEnd blank (B.textBefore b i))

bracket :: Bool -> Char -> Char -> Buffer -> Maybe (Int, Int)
bracket around open close b = do
  o <- outward (0 :: Int) c (slice b (c + 1 - reach) (c + 1))
  e <- closing (0 :: Int) (o + 1) (slice b (o + 1) (o + 1 + reach))
  pure $
    if around
      then (o, e + 1)
      else
        let i = if charAt b (o + 1) == '\n' then o + 2 else o + 1
            le = B.lineOf b e
            j = if le > B.lineOf b i && T.all isSpace (slice b (B.lineStart b le) e) then B.lineStart b le else e
         in (i, max i j)
  where
    c = min (B.bufCursor b) (B.size b - 1)
    outward !d !p t = case T.unsnoc t of
      Nothing -> Nothing
      Just (rest, x)
        | x == open -> if d == 0 then Just p else outward (d - 1) (p - 1) rest
        | x == close && p /= c -> outward (d + 1) (p - 1) rest
        | otherwise -> outward d (p - 1) rest
    closing !d !p t = case T.uncons t of
      Nothing -> Nothing
      Just (x, rest)
        | x == close -> if d == 0 then Just p else closing (d - 1) (p + 1) rest
        | x == open -> closing (d + 1) (p + 1) rest
        | otherwise -> closing d (p + 1) rest

quoted :: Bool -> Char -> Buffer -> Maybe (Int, Int)
quoted around q b =
  case [(p, p') | (p, p') <- pairs quotes, p' >= col] of
    (p, p') : _ -> Just (if around then (st + p, st + p' + 1) else (st + p + 1, st + p'))
    [] -> Nothing
  where
    st = B.lineStart b (line b)
    col = B.bufCursor b - st
    t = T.unpack (lineHead b (line b))
    quotes = [i | (i, x, prev) <- zip3 [0 :: Int ..] t ('\0' : t), x == q, prev /= '\\']
    pairs (x : y : rest) = (x, y) : pairs rest
    pairs _ = []

--------------------------------------------------------------------------------
-- Operators
--------------------------------------------------------------------------------

data Span = Chars !Int !Int | Lines !Int !Int

visualSpan :: Vim -> Buffer -> Span
visualSpan v b = case vimMode v of
  VisualLine -> Lines (clampLine b (B.lineOf b (min a c))) (clampLine b (B.lineOf b (max a c)))
  _ -> Chars (min a c) (min (B.size b) (max a c + 1))
  where
    a = vimAnchor v
    c = vimCursor v

spanRange :: Buffer -> Span -> (Int, Int)
spanRange b = \case
  Chars i j -> (i, j)
  Lines l1 l2 -> (B.lineStart b l1, B.lineStart b (l2 + 1))

spanLines :: Buffer -> Span -> (Int, Int)
spanLines b = \case
  Chars i j -> (B.lineOf b i, B.lineOf b (max i (j - 1)))
  Lines l1 l2 -> (l1, l2)

operate :: Monad m => Clip m -> Char -> Span -> Int -> Vim -> Buffer -> m (Vim, Buffer)
operate clip o sp land v b = case o of
  'y' -> do
    clipSet clip yanked
    pure (normal, B.setCursor False (case sp of Chars i _ -> i; Lines _ _ -> land) b)
  'd' -> do
    clipSet clip yanked
    pure . (normal,) $ case sp of
      Chars i j -> B.replace i j T.empty b
      Lines l1 l2 ->
        let (i, j)
              | l2 >= B.lineCount b - 1 && l1 > 0 = (B.lineStart b l1 - 1, B.size b)
              | otherwise = (B.lineStart b l1, B.lineStart b (l2 + 1))
            b' = B.replace i j T.empty b
         in B.setCursor False (B.firstNonBlank b' (clampLine b' l1)) b'
  'c' -> do
    clipSet clip yanked
    pure . (v {vimMode = Insert},) $ case sp of
      Chars i j -> B.replace i j T.empty b
      Lines l1 l2 -> B.replace (B.lineStart b l1) (lineEnd b l2) (indentOf (lineHead b l1)) b
  _ ->
    let (l1, l2) = spanLines b sp
        st = B.lineStart b l1
        shifted
          | o == '<' = B.unindentKey (B.selectLines l1 l2 b)
          | l2 > l1 = B.indentKey (B.selectLines l1 l2 b)
          | B.lineLength b l1 == 0 = b
          | otherwise = B.replace st st (B.indentUnit b) b
     in pure (normal, B.setCursor False (B.firstNonBlank shifted l1) shifted)
  where
    normal = v {vimMode = Normal}
    yanked = case sp of
      Chars i j -> slice b i j
      Lines l1 l2 ->
        let t = slice b (B.lineStart b l1) (B.lineStart b (l2 + 1))
         in if "\n" `T.isSuffixOf` t then t else t <> "\n"

readClip :: Monad m => Clip m -> m (Maybe Text)
readClip clip = do
  got <- clipGet clip
  pure $ case T.filter (/= '\r') <$> got of
    Just t | not (T.null t) -> Just t
    _ -> Nothing

paste :: Monad m => Clip m -> Bool -> Int -> Step m
paste clip after n v b =
  readClip clip >>= \case
    Nothing -> pure (v, b)
    Just t -> pure (v, if "\n" `T.isSuffixOf` t then putLines (T.replicate n t) else putChars (T.replicate n t))
  where
    c = B.bufCursor b
    l = line b
    putLines body =
      let (at, text, firstL)
            | not after = (B.lineStart b l, body, l)
            | l + 1 < B.lineCount b = (B.lineStart b (l + 1), body, l + 1)
            | otherwise = (B.size b, "\n" <> T.dropEnd 1 body, l + 1)
          b' = B.replace at at text b
       in B.setCursor False (B.firstNonBlank b' firstL) b'
    putChars body =
      let at = if after && c < lineEnd b l then c + 1 else c
       in B.setCursor False (at + T.length body - 1) (B.replace at at body b)

putOver :: Monad m => Clip m -> Step m
putOver clip v b = do
  let sp = visualSpan v b
      (i, j) = spanRange b sp
      normal = v {vimMode = Normal}
  readClip clip >>= \case
    Nothing -> pure (normal, B.setCursor False (vimCursor v) b)
    Just t ->
      let t' = case sp of
            Lines _ _
              | "\n" `T.isSuffixOf` slice b i j -> if "\n" `T.isSuffixOf` t then t else t <> "\n"
              | otherwise -> T.dropWhileEnd (== '\n') t
            Chars _ _ -> t
       in pure (normal, B.setCursor False i (B.replace i j t' b))

joinLine :: Buffer -> Buffer
joinLine b
  | l + 1 >= B.lineCount b = b
  | otherwise = B.setCursor False e (B.replace e (B.lineStart b (l + 1) + lead) sep b)
  where
    l = line b
    e = lineEnd b l
    next = lineHead b (l + 1)
    lead = T.length (T.takeWhile isSpace next)
    rest = T.drop lead next
    sep
      | T.null rest || B.lineLength b l == 0 || ")" `T.isPrefixOf` rest || charAt b (e - 1) == ' ' = T.empty
      | otherwise = " "

replaceChars :: Char -> Int -> Buffer -> Buffer
replaceChars ch n b
  | c + n > lineEnd b (line b) = b
  | otherwise = B.setCursor False (c + n - 1) (B.replace c (c + n) (T.replicate n (T.singleton ch)) b)
  where
    c = B.bufCursor b

toggleCase :: Int -> Buffer -> Buffer
toggleCase n b
  | k <= 0 = b
  | otherwise = B.setCursor False (c + k) (B.replace c (c + k) (T.map swapCase (slice b c (c + k))) b)
  where
    c = B.bufCursor b
    k = min n (lineEnd b (line b) - c)

swapCase :: Char -> Char
swapCase c = if isUpper c then toLower c else toUpper c

--------------------------------------------------------------------------------
-- Buffer helpers
--------------------------------------------------------------------------------

line :: Buffer -> Int
line b = B.lineOf b (B.bufCursor b)

lineEnd :: Buffer -> Int -> Int
lineEnd b ln = B.lineStart b ln + B.lineLength b ln

lineHead :: Buffer -> Int -> Text
lineHead b ln = B.lineWindow b ln 0 longLineLimit

clampLine :: Buffer -> Int -> Int
clampLine b = clamp 0 (lastLine b)

-- | Last navigable line index, excluding the virtual empty line after a trailing newline.
lastLine :: Buffer -> Int
lastLine b
  | n > 0 && B.lineLength b n == 0 = n - 1
  | otherwise = n
  where
    n = B.lineCount b - 1

charAt :: Buffer -> Int -> Char
charAt b i = maybe '\n' fst (T.uncons (slice b i (i + 1)))

slice :: Buffer -> Int -> Int -> Text
slice b i j
  | j' <= i' = T.empty
  | otherwise = Rope.sliceText Rope.Chars i' j' (B.bufRope b)
  where
    i' = max 0 i
    j' = min (B.size b) j

reach :: Int
reach = 65536

times :: Int -> (a -> a) -> a -> a
times n f !x
  | n <= 0 = x
  | otherwise = times (n - 1) f (f x)
