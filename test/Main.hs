-- | Tests of the editor's core, which needs no window: the buffer against a
-- model kept as one 'Text', the history, search, the lexer, files, and the
-- walk the finder looks through them with.
module Main (main) where

import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay, tryTakeMVar)
import Control.Monad (forM_, unless)
import Data.List (sortOn)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.NanoRope.Measured as Rope
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Ned.App.Layout (loadLayout, saveLayout)
import Ned.App.State (App (appLayout), WindowLayout (..), newApp)
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import Ned.Complete
import Ned.Complete.Tags (findTagsFile, parseTags, tagCount, tagSource)
import Ned.Config (Config (..), FileSettings (..), Font (..), Project (..), defaultConfig, defaultConfigText, readConfig, settingsFor, watchConfig)
import Ned.Editor.Vim (Clip (..), Mode (..), Request (..), Vim (..), feedKeys, newVim, vimSettle)
import Ned.File (Eol (..), FileFormat (..), Loaded (..), loadFile, saveFile)
import Ned.Highlight
import Ned.Picker (Item (..), Source (..), fileSource, grepSource, relative)
import Ned.Picker.Grep (grepHit)
import NanoUI.Widgets.PaneGrid (GridAxis (..), GridNode (..))
import System.Directory (createDirectoryIfMissing, findExecutable, getTemporaryDirectory, removeFile, removePathForcibly)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.Timeout (timeout)

main :: IO ()
main = do
  failures <- newIORef (0 :: Int)
  let check :: (Eq a, Show a) => String -> a -> a -> IO ()
      check = expect failures

  -- Editing ------------------------------------------------------------------
  let typed = foldl' (\b c -> B.insertText (T.singleton c) b) B.empty ("foo bar" :: String)
  check "typing" "foo bar" (text typed)
  check "undo takes a word back" "foo" (text (B.undo typed))
  check "redo" "foo bar" (text (B.redo (B.redo (B.undo (B.undo typed)))))
  check "dirty after typing" True (B.isDirty typed)
  check "clean after undoing everything" False (B.isDirty (B.undo (B.undo typed)))
  check "clean once saved" False (B.isDirty (B.markSaved typed))

  let doc = B.fromText "alpha\n  beta gamma\n\tdelta\n"
  check "line count" 4 (B.lineCount doc)
  check "line text" "  beta gamma" (B.lineText doc 1)
  check "line length" 6 (B.lineLength doc 2)
  check "last line is empty" 0 (B.lineLength doc 3)
  check "tabs detected" True (B.usesTabs doc)
  check "tab is four cells" 4 (B.colToVisual doc 2 1)
  check "cell back to column" 1 (B.visualToCol doc 2 4)
  check "cell inside a tab rounds" 0 (B.visualToCol doc 2 1)
  check "wide characters take two cells" 4 (B.colToVisual (B.fromText "\x4E2D\x6587") 0 2)

  let atBeta = B.setCursor False 8 doc
  check "position" (1, 2) (B.cursorPosition atBeta)
  check "down keeps the cell, which is the far half of a tab" (2, 1) (B.cursorPosition (B.moveDown False atBeta))
  check "down and up return" (1, 2) (B.cursorPosition (B.moveUp False (B.moveDown False atBeta)))
  check "home goes to the indent" (1, 2) (B.cursorPosition (B.moveHome False (B.moveEnd False atBeta)))
  check "home again goes to the margin" (1, 0) (B.cursorPosition (B.moveHome False (B.moveHome False (B.moveEnd False atBeta))))
  check "word right" (1, 7) (B.cursorPosition (B.moveWordRight False atBeta))
  check "word left" (1, 2) (B.cursorPosition (B.moveWordLeft False (B.moveWordRight False atBeta)))
  check "select word" "beta" (B.selectedText (B.selectWordAt 9 doc))
  check "select line" "  beta gamma\n" (B.selectedText (B.selectLineAt 9 doc))
  check "typing replaces the selection" "alpha\n  X gamma\n\tdelta\n" (text (B.insertText "X" (B.selectWordAt 9 doc)))
  check "newline carries the indent" "alpha\n  beta\n   gamma\n\tdelta\n" (text (B.newline (B.setCursor False 12 doc)))
  check "pasted line endings become newlines" "a\nb\nc" (text (B.insertText "a\r\nb\nc" B.empty))
  check "typing nothing leaves the selection be" ("beta", False) (let b = B.insertText "" (B.selectWordAt 9 doc) in (B.selectedText b, B.isDirty b))
  check "go to line" (2, 0) (B.cursorPosition (B.gotoLine 3 doc))
  check "go to line clamps" (3, 0) (B.cursorPosition (B.gotoLine 99 doc))

  let spaces = B.fromText "        x"
  check "backspace in indentation goes to the tab stop" "    x" (text (B.backspace (B.setCursor False 8 spaces)))
  check "tab goes to the tab stop" "ab  " (text (B.indentKey (B.insertText "ab" B.empty)))
  let block = B.selectAll (B.fromText "one\ntwo\nthree")
  check "indent lines" "    one\n    two\n    three" (text (B.indentKey block))
  check "unindent lines" "one\ntwo\nthree" (text (B.unindentKey (B.indentKey block)))
  check "unindent lines of every indent" "one\ntwo\nthree\n\tfour" (text (B.unindentKey (B.selectAll (B.fromText "\tone\n   two\nthree\n    \tfour"))))
  check "indenting lines is one step" "one\ntwo\nthree" (text (B.undo (B.indentKey block)))
  let undoSteps b = length (takeWhile B.canUndo (iterate B.undo b))
  check "indenting lines keeps to the undo limit" True (undoSteps (iterate B.indentKey block !! 4100) <= 4000)
  let caretIn = B.setCursor False 6 (B.fromText "    indented")
  check "shift+tab with a caret unindents" "indented" (text (B.unindentKey caretIn))
  check "and leaves a caret, moved with the text" (2, 2) (B.bufCursor (B.unindentKey caretIn), B.bufAnchor (B.unindentKey caretIn))
  check "delete word back" "foo " (text (B.deleteWordBack typed))

  -- Search -------------------------------------------------------------------
  let hay = B.fromText (T.replicate 30000 "abc " <> "Needle" <> T.replicate 30000 " xyz" <> "needle")
  check "find ignores case" (Just 120000) (B.bufAnchor <$> B.findNext (B.Matching False False) "needle" hay)
  check "find exact" (Just 240006) (B.bufAnchor <$> B.findNext (B.Matching True False) "needle" hay)
  check "find wraps" (Just 120000) (B.bufAnchor <$> (B.findNext (B.Matching False False) "needle" hay >>= B.findNext (B.Matching False False) "needle" >>= B.findNext (B.Matching False False) "needle"))
  check "find backwards wraps" (Just 240006) (B.bufAnchor <$> B.findPrev (B.Matching False False) "needle" hay)
  check "find nothing" Nothing (B.bufAnchor <$> B.findNext (B.Matching False False) "absent" hay)
  -- A match lying across the seam of two search windows.
  let seam = B.fromText (T.replicate 65530 "." <> "straddle" <> "....")
  check "find across windows" (Just 65530) (B.bufAnchor <$> B.findNext (B.Matching True False) "straddle" seam)
  check "find back across windows" (Just 65530) (B.bufAnchor <$> B.findPrev (B.Matching True False) "straddle" (B.moveDocEnd False seam))

  -- A needle longer than a search window.
  let big = T.replicate 70000 "z"
  check "find a needle longer than the window" (Just 3) (B.bufAnchor <$> B.findNext (B.Matching True False) big (B.fromText ("abc" <> big <> "def")))
  check "and miss one" Nothing (B.bufAnchor <$> B.findNext (B.Matching True False) (big <> "q") (B.fromText (T.replicate 200000 "z")))
  check "and backwards" (Just 3) (B.bufAnchor <$> B.findPrev (B.Matching True False) big (B.moveDocEnd False (B.fromText ("abc" <> big <> "def"))))

  -- Whole words.
  let words' = B.fromText "foobar foo_x foo(foo) foo"
      whole = B.Matching False True
  check "a whole word skips the longer ones" (Just 13) (B.bufAnchor <$> B.findNext whole "foo" words')
  check "and goes around to the first" (Just 13) (B.bufAnchor <$> (B.findNext whole "foo" words' >>= B.findNext whole "foo" >>= B.findNext whole "foo" >>= B.findNext whole "foo"))
  check "a whole word backwards" (Just 22) (B.bufAnchor <$> B.findPrev whole "foo" words')
  check "a needle starting in punctuation needs no boundary there" (Just 16) (B.bufAnchor <$> B.findNext whole "(foo" words')
  check "no whole word at all" Nothing (B.bufAnchor <$> B.findNext whole "oo" words')

  -- Long lines ---------------------------------------------------------------
  let long = B.fromText (T.replicate 100000 "x" <> "\nshort")
  check "long line" True (B.isLongLine long 0)
  check "long line window" "xxxx" (B.lineWindow long 0 50000 50004)
  check "long line cells are columns" 70000 (B.colToVisual long 0 70000)
  check "short line after it" "short" (B.lineText long 1)

  -- The widest line ----------------------------------------------------------
  -- What the rope keeps at its nodes, against every line measured by hand:
  -- tabs at every offset from a stop, wide characters, and more chunks than
  -- one, so that lines and tabs are cut across their seams.
  let ragged =
        B.fromText $
          T.concat
            [ T.replicate (i `mod` 3) "\t" <> T.replicate (i * 13 `mod` 97) "x" <> "\t" <> (if even i then "\x4E2D" else "y") <> "\ty\n"
            | i <- [1 .. 3000 :: Int]
            ]
  check "the widest line, across chunks" (widthByLines ragged) (B.widestLine ragged)
  let peak = B.insertText (T.replicate 500 "w" <> "\n") ragged
  check "a line wider than the rest" 500 (B.widestLine peak)
  check "and the widest once it is gone" (widthByLines ragged) (B.widestLine (B.deleteSelection (B.selectLines 0 0 peak)))
  check "a long line is a cell a character" 100000 (B.widestLine long)
  check "an empty buffer has no width" 0 (B.widestLine B.empty)

  -- The buffer against a model -----------------------------------------------
  modelRun failures 20000

  -- Vim ----------------------------------------------------------------------
  -- Keys from normal mode, with the caret at an offset: the text they leave,
  -- the caret, and the mode.
  clip <- newIORef Nothing
  let vim t at ks = do
        (v, b) <- feedKeys (Clip (readIORef clip) (modifyIORef' clip . const . Just)) 20 ks (newVim, B.setCursor False at (B.fromText t))
        pure (text b, B.bufCursor b, vimMode v)
      checkVim name t at ks want = vim t at ks >>= check name want
      src = "foo bar baz\n  qux(a, b)\nend\n"
  checkVim "w and e" src 0 "we" (src, 6, Normal)
  checkVim "a count, $ and 0" src 0 "2j$0" (src, 24, Normal)
  checkVim "$ stops on the last character" src 0 "$" (src, 10, Normal)
  checkVim "j to a shorter line keeps the column for the next" "abcdef\nab\nabcdef\n" 4 "jj" ("abcdef\nab\nabcdef\n", 14, Normal)
  checkVim "G goes to the last line, and not the empty one after it" src 5 "G" (src, 24, Normal)
  checkVim "j stops on the last line" src 24 "j" (src, 24, Normal)
  checkVim "gg" src 26 "gg" (src, 0, Normal)
  checkVim "Ctrl+N and Ctrl+P go down and up" src 0 "\SO\SO\DLE" (src, 12, Normal)
  checkVim "Ctrl+W deletes the word before the caret in insert mode" src 6 "i\ETB" ("foo r baz\n  qux(a, b)\nend\n", 4, Insert)
  checkVim "G with a count goes to that line" src 0 "2G" (src, 14, Normal)
  checkVim "f and ;" src 0 "fa;" (src, 9, Normal)
  checkVim "t stops short" src 0 "tz" (src, 9, Normal)
  checkVim "dw takes the word and its space" src 0 "dw" ("bar baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim "dw on a line's last word leaves the line break" src 8 "dw" ("foo bar \n  qux(a, b)\nend\n", 7, Normal)
  checkVim "cw changes the word and not the space" src 0 "cwx\ESC" ("x bar baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim "de" src 4 "de" ("foo  baz\n  qux(a, b)\nend\n", 4, Normal)
  checkVim "a count on an operator and its motion multiplies" src 0 "2d2w" ("\n  qux(a, b)\nend\n", 0, Normal)
  checkVim "dd, the caret on the next line's text" src 0 "dd" ("  qux(a, b)\nend\n", 2, Normal)
  checkVim "dj takes both lines" src 0 "dj" ("end\n", 0, Normal)
  checkVim "D" src 4 "D" ("foo \n  qux(a, b)\nend\n", 3, Normal)
  checkVim "x with a count" src 0 "3x" (" bar baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim "ci( keeps the brackets" src 18 "ci(z\ESC" ("foo bar baz\n  qux(z)\nend\n", 18, Normal)
  checkVim "da( takes them" src 18 "da(" ("foo bar baz\n  qux\nend\n", 16, Normal)
  checkVim "diw" src 5 "diw" ("foo  baz\n  qux(a, b)\nend\n", 4, Normal)
  checkVim "ci\" inside quotes" "say \"hi there\" now" 7 "ci\"yo\ESC" ("say \"yo\" now", 6, Normal)
  checkVim "yy and p put the line below" src 0 "yyjp" ("foo bar baz\n  qux(a, b)\nfoo bar baz\nend\n", 24, Normal)
  checkVim "yy and P put it above" src 12 "yyP" ("foo bar baz\n  qux(a, b)\n  qux(a, b)\nend\n", 14, Normal)
  checkVim "yw and p put after the caret" src 0 "ywP" ("foo foo bar baz\n  qux(a, b)\nend\n", 3, Normal)
  checkVim "p on the last line with no line break after it" "one\ntwo" 0 "yyjp" ("one\ntwo\none", 8, Normal)
  checkVim "o opens a line with the indent" src 14 "ox\ESC" ("foo bar baz\n  qux(a, b)\n  x\nend\n", 26, Normal)
  checkVim "O opens one above" src 14 "Ox\ESC" ("foo bar baz\n  x\n  qux(a, b)\nend\n", 14, Normal)
  checkVim "A appends and Escape steps back" src 0 "A!\ESC" ("foo bar baz!\n  qux(a, b)\nend\n", 11, Normal)
  checkVim "i stays in insert mode" src 0 "ix" ("xfoo bar baz\n  qux(a, b)\nend\n", 1, Insert)
  checkVim "u undoes and ctrl-r redoes" src 0 "xxu\DC2" ("o bar baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim "J joins, the indent a space" src 0 "J" ("foo bar baz qux(a, b)\nend\n", 11, Normal)
  checkVim "r replaces" src 0 "3rx" ("xxx bar baz\n  qux(a, b)\nend\n", 2, Normal)
  checkVim "~ turns the case" src 0 "2~" ("FOo bar baz\n  qux(a, b)\nend\n", 2, Normal)
  checkVim ">> indents and << takes it back" src 0 ">>" ("    foo bar baz\n  qux(a, b)\nend\n", 4, Normal)
  checkVim "<< on an indented line" src 12 "<<" ("foo bar baz\nqux(a, b)\nend\n", 12, Normal)
  checkVim "v and d take through the caret" src 0 "vld" ("o bar baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim "v backwards" src 6 "vhhd" ("foo  baz\n  qux(a, b)\nend\n", 4, Normal)
  checkVim "V and d take whole lines" src 0 "Vjd" ("end\n", 0, Normal)
  checkVim "viw selects the word" src 5 "viwc!\ESC" ("foo ! baz\n  qux(a, b)\nend\n", 4, Normal)
  checkVim "visual y and p" src 0 "vey$p" ("foo bar bazfoo\n  qux(a, b)\nend\n", 13, Normal)
  checkVim "Escape leaves visual mode" src 0 "vl\ESC" (src, 1, Normal)
  checkVim "a command line jumps to a line" src 0 ":3\r" (src, 24, Normal)
  checkVim "Escape drops a command half typed" src 0 "d\ESCx" ("oo bar baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim "dj on the last line does nothing" "a\nb\n" 2 "dj" ("a\nb\n", 2, Normal)
  checkVim "a count past the end goes to the last line" "a\nb\nc\n" 0 "9j" ("a\nb\nc\n", 4, Normal)
  checkVim "V past the last line keeps the last line break" "a\nb\nc\n" 2 "Vjjjd" ("a\n", 0, Normal)
  checkVim "d} from a line's start takes the lines whole" "a\nb\n\nc" 0 "d}" ("\nc", 0, Normal)
  checkVim "d} from within a line stops at its end" "a b\nc\n\nd" 2 "d}" ("a \n\nd", 1, Normal)
  let settled t anchor at =
        let (v, b) = vimSettle True newVim (B.setCursor True at (B.setCursor False anchor (B.fromText t)))
         in (vimMode v, vimAnchor v, vimCursor v, B.bufAnchor b, B.bufCursor b)
  check "a selection made forwards is visual mode through the caret's character" (Visual, 1, 3, 1, 4) (settled "abcdef" 1 4)
  check "and backwards, the anchor's character in it" (Visual, 3, 1, 4, 1) (settled "abcdef" 4 1)
  check "a caret put past a line's end steps back onto it" (Normal, 0, 0, 2, 2) (settled "abc\n" 3 3)
  check
    "a selection the pointer did not make, such as a find's match, leaves the caret at its start"
    (Normal, 2, 2)
    (let (v, b) = vimSettle False newVim (B.setCursor True 5 (B.setCursor False 2 (B.fromText "abcdef"))) in (vimMode v, B.bufAnchor b, B.bufCursor b))
  checkVim "} to the next empty line" "a\nb\n\nc\n\nd" 0 "}" ("a\nb\n\nc\n\nd", 4, Normal)
  checkVim "} twice, then { back" "a\nb\n\nc\n\nd" 0 "}}{" ("a\nb\n\nc\n\nd", 4, Normal)
  checkVim "} with no empty line after goes to the end" "a\n\nb\ncd" 3 "}" ("a\n\nb\ncd", 6, Normal)
  checkVim "a last line of one character is not empty" "a\n\nb\nc" 3 "d}" ("a\n\n", 2, Normal)
  let asked t ks = do
        (v, _) <- feedKeys (Clip (pure Nothing) (const (pure ()))) 20 ks (newVim, B.fromText t)
        pure (vimRequests v)
  asked src " ff" >>= check "the leader finds a file" [FindFile]
  asked src " fg" >>= check "the leader greps" [Grep]
  asked src " d" >>= check "the leader shows the tree" [ToggleTree]
  asked src ":wq\r" >>= check ":wq saves and closes" [Save, Quit False]
  asked src "ngt" >>= check "n and gt" [FindAgain True, NextTab True]
  let askedAt t at ks = do
        (v, b) <- feedKeys (Clip (pure Nothing) (const (pure ()))) 20 ks (newVim, B.setCursor False at (B.fromText t))
        pure (vimRequests v, B.bufCursor b, vimMode v)
  askedAt src 5 "*" >>= check "* finds the word the caret is on" ([Search "bar" True True], 5, Normal)
  askedAt src 3 "#" >>= check "# finds the next word along the line, backwards" ([Search "bar" True False], 3, Normal)
  askedAt src 17 "*" >>= check "* on a bracket finds the word after it" ([Search "a" True True], 17, Normal)
  askedAt src 22 "*" >>= check "* past the last word says so" ([Message "No word under the caret"], 22, Normal)
  askedAt src 5 "vl*" >>= check "* in visual mode finds the selection from its start" ([Search "ar" False True], 5, Normal)
  asked src ":nope\r" >>= check "an unknown command says so" [Message "Not an editor command: nope"]
  asked src ":e other.txt\r" >>= check ":e opens a file in the tab" [Edit "other.txt" False]
  asked src ":e\r" >>= check ":e with no changes reads the file again" [Revert]
  asked src "x:e\r" >>= check ":e with changes says so" [Message "No write since last change (add ! to override)"]
  asked src "x:e!\r" >>= check ":e! throws them away" [Revert]
  asked src ":enew\r" >>= check ":enew" [NewFile False]
  asked src ":tabnew\r:tabnew a.hs\r:tabe b.hs\r" >>= check ":tabnew and :tabe" [NewTab Nothing, NewTab (Just "a.hs"), NewTab (Just "b.hs")]
  asked src ":tabn\r:tabp\r" >>= check ":tabn and :tabp" [NextTab True, NextTab False]
  asked src ":s/zzz/y/\r" >>= check ":s with no match says so" [Message "Pattern not found: zzz"]
  asked src ":s/(/y/\r" >>= check "a pattern that does not read says so" [Message "Bad pattern: ("]
  asked src ":'<d\r" >>= check "a mark not set" [Message "Mark not set"]
  asked src ":9d\r" >>= check "a line past the end is no range" [Message "Invalid range"]
  checkVim ":s replaces the first match on the line" src 0 ":s/a/A/\r" ("foo bAr baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim ":s with g replaces them all" src 0 ":s/a/A/g\r" ("foo bAr bAz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim ":%s over every line, as one undo" src 0 ":%s/a/_/g\ru" (src, 0, Normal)
  checkVim ":%s over every line" src 0 ":%s/a/_/g\r" ("foo b_r b_z\n  qux(_, b)\nend\n", 14, Normal)
  checkVim ":s with groups, & and \\s" src 0 ":s/(\\w+)\\s(bar)/\\2-&/\r" ("bar-foo bar baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim ":s with i and another delimiter" "Foo foo\n" 0 ":s#FOO#x#gi\r" ("x x\n", 0, Normal)
  checkVim ":s with \\r breaks the line" "a,b\n" 0 ":s/,/\\r/\r" ("a\nb\n", 2, Normal)
  checkVim ":s over a range of lines" "a\na\na\na\n" 0 ":2,3s/a/b/\r" ("a\nb\nb\na\n", 4, Normal)
  checkVim ":s over lines from the current one" "a\na\na\na\n" 2 ":.,+1s/a/b/\r" ("a\nb\nb\na\n", 4, Normal)
  checkVim ":s over what was selected" "a\na\na\na\n" 2 "Vj:s/a/b/\r" ("a\nb\nb\na\n", 4, Normal)
  let pendingAfter t ks = vimPending . fst <$> feedKeys (Clip (pure Nothing) (const (pure ()))) 20 ks (newVim, B.fromText t)
  pendingAfter src "Vj:" >>= check ": in visual mode fills in its lines" ":'<,'>"
  checkVim ":$ goes to the last line" src 0 ":$\r" (src, 24, Normal)
  checkVim ":d over a range" "a\nb\nc\nd\n" 0 ":2,3d\r" ("a\nd\n", 2, Normal)

  -- Lexing -------------------------------------------------------------------
  let hs = languageFor "Main.hs"
      kinds l st t = [(T.take n (T.drop o t), k) | (o, Span n k) <- offsets (fst (lexLine l st t)), k /= TokPlain]
      offsets spans = zip (scanl (+) 0 (map spanLength spans)) spans
  check "language by name" "Makefile" (langName (languageFor "src/Makefile"))
  check "language by a name that has an extension" "Cabal" (langName (languageFor "cabal.project"))
  check "extensions in any case" "C++" (langName (languageFor "src/A.HPP"))
  check "unknown is plain" "Plain Text" (langName (languageFor "notes.xyz"))
  check
    "haskell line"
    [("import", TokKeyword), ("Data.Text", TokModule), ("(", TokPunct), ("Text", TokType), (")", TokPunct), ("-- note", TokComment)]
    (kinds hs LexNormal "import Data.Text (Text) -- note")
  check "string with an escape" [("\"a\\\"b\"", TokString), ("<>", TokPunct)] (kinds hs LexNormal "\"a\\\"b\" <> x")
  check "character, and a prime that is not one" [("'x'", TokString)] (kinds hs LexNormal "  foo' 'x'")
  check "a quote is a character of its own" [("==", TokPunct), ("'\\''", TokString)] (kinds hs LexNormal "  x == '\\''")
  check
    "the head of an application, qualified"
    [("<-", TokPunct), ("T.", TokModule), ("length", TokFunction), ("(", TokPunct), ("f", TokFunction), (")", TokPunct)]
    (kinds hs LexNormal "  n <- T.length (f x y)")
  check "a qualified argument" [("map", TokFunction), ("T.", TokModule)] (kinds hs LexNormal "  map T.length xs")
  check "a definition" [("go", TokFunction), ("=", TokPunct), ("case", TokKeyword), ("of", TokKeyword)] (kinds hs LexNormal "go acc t = case t of")
  check "a signature applies types" [("f", TokFunction), ("::", TokPunct), ("Maybe", TokType), ("->", TokPunct)] (kinds hs LexNormal "f :: Maybe a -> m b")
  check "a lambda's parameters" [("\\", TokPunct), ("->", TokPunct), ("g", TokFunction)] (kinds hs LexNormal "  \\x y -> g x")
  check "block comment opens" (LexBlock 1) (lexState hs LexNormal "x {- start")
  check "block comment nests" (LexBlock 2) (lexState hs (LexBlock 1) "still {- deeper")
  check "block comment closes" LexNormal (lexState hs (LexBlock 1) "done -} x")
  check "inside a block comment" [("all of this", TokComment)] (kinds hs (LexBlock 1) "all of this")
  check "an empty line leaves the state alone" (LexBlock 1) (lexState hs (LexBlock 1) "")
  check "string gap opens" (LexGap '"') (lexState hs LexNormal "  let kw = \"add all \\")
  check "an escaped backslash opens no gap" LexNormal (lexState hs LexNormal "  let kw = \"add all \\\\")
  check "string gap carries on" [("\\case else \\", TokString)] (kinds hs (LexGap '"') "    \\case else \\")
  check "string gap carries on, state" (LexGap '"') (lexState hs (LexGap '"') "    \\case else \\")
  check "string gap over a blank line" (LexGap '"') (lexState hs (LexGap '"') "   ")
  check
    "string resumes and ends"
    [("\\then\"", TokString), ("<>", TokPunct)]
    (kinds hs (LexGap '"') "    \\then\" <> x")
  check "string ends where it resumes" [("\\\"", TokString), ("<>", TokPunct)] (kinds hs (LexGap '"') "  \\\" <> x")
  check "string gap opens before trailing space" (LexGap '"') (lexState hs LexNormal "  let kw = \"add all \\  ")
  check "no gap after all" (kinds hs LexNormal "main = do") (kinds hs (LexGap '"') "main = do")
  check "no string gaps in c" LexNormal (lexState (languageFor "a.c") LexNormal "char *s = \"abc\\")
  let py = languageFor "a.py"
  check "python string over lines" (LexString "\"\"\"") (lexState py LexNormal "x = \"\"\"doc")
  check "python string ends" LexNormal (lexState py (LexString "\"\"\"") "end\"\"\" + 1")
  check "call and number" [("print", TokFunction), ("(", TokPunct), ("0x1F", TokNumber), (")", TokPunct)] (kinds py LexNormal "print(0x1F)")
  let lua = languageFor "a.lua"
  check "lua block comment opens" (LexBlock 1) (lexState lua LexNormal "x = 1 --[[ start")
  check "lua block comment closes" LexNormal (lexState lua (LexBlock 1) "end ]] y = 2")
  check "lua line comment" LexNormal (lexState lua LexNormal "x = 1 -- note")
  check "lua long string opens" (LexString "]]") (lexState lua LexNormal "x = [[ long")
  check "lua long string closes" LexNormal (lexState lua (LexString "]]") "more ]] y = 2")
  check "lua long string on one line" [("=", TokPunct), ("[[ long ]]", TokString)] (kinds lua LexNormal "x = [[ long ]]")
  check "spans cover the line" 31 (sum (map spanLength (fst (lexLine hs LexNormal "import Data.Text (Text) -- note"))))
  check "c directive" [("#include", TokKeyword), ("<", TokPunct), (".", TokPunct), (">", TokPunct)] (kinds (languageFor "a.c") LexNormal "#include <stdio.h>")

  -- Files --------------------------------------------------------------------
  tmp <- getTemporaryDirectory
  let path = tmp </> "ned-test-roundtrip.txt"
  BS.writeFile path "\xEF\xBB\xBFone\r\ntwo\r\nthr\xC3\xA9\&e\r\n"
  loaded <- loadFile path
  case loaded of
    Left err -> check "load" "" err
    Right (Loaded buf format lossy) -> do
      check "format detected" (FileFormat CRLF True) format
      check "valid UTF-8 is not lossy" False lossy
      check "loaded as newlines, without the mark" "one\ntwo\nthr\233e\n" (text buf)
      saved <- saveFile path format (B.insertText "zero\n" buf)
      check "saved" (Right ()) saved
      bytes <- BS.readFile path
      check "line endings and the mark restored" "\xEF\xBB\xBF\&zero\r\none\r\ntwo\r\nthr\xC3\xA9\&e\r\n" bytes
      _ <- saveFile path (FileFormat LF False) buf
      bytesLf <- BS.readFile path
      check "saved with newlines" "one\ntwo\nthr\xC3\xA9\&e\n" bytesLf
  -- A file that is not UTF-8 opens, and says that it lost something.
  BS.writeFile path "caf\xE9\n"
  latin <- loadFile path
  check "not UTF-8 is lossy" (Right True) (loadedLossy <$> latin)
  check "not UTF-8 shows replacements" (Right "caf\xFFFD\n") (text . loadedBuffer <$> latin)
  removeFile path

  -- Window layout ------------------------------------------------------------
  let layoutDir = tmp </> "ned-test-layout"
      layoutFile = layoutDir </> "layout.json"
  removePathForcibly layoutDir
  layoutBase <- newApp defaultConfig
  let outerGrid = Split 9 AxisV 0.63 (Pane 2) (Pane 1)
      layoutApp = layoutBase {appLayout = (appLayout layoutBase) {layoutOuterGrid = Just outerGrid}}
  saveLayout layoutFile layoutApp
  restoredLayout <- loadLayout layoutFile layoutBase
  check
    "the pane order and split survive a layout round-trip"
    (Just outerGrid)
    (layoutOuterGrid (appLayout restoredLayout))
  BS.writeFile layoutFile "{\"outerGrid\":{\"pane\":1}}"
  invalidLayout <- loadLayout layoutFile layoutBase
  check "an outer grid without both panes is ignored" Nothing (layoutOuterGrid (appLayout invalidLayout))
  removePathForcibly layoutDir

  -- What the finder looks through ---------------------------------------------
  -- A folder with something to skip, something nested, and more files than one
  -- batch holds, so that the gatherer hands over more than once.
  let root = tmp </> "ned-test-picker"
  removePathForcibly root
  createDirectoryIfMissing True (root </> "src" </> "deep")
  createDirectoryIfMissing True (root </> "dist-newstyle" </> "build")
  createDirectoryIfMissing True (root </> ".git")
  writeFile (root </> "README.md") ""
  writeFile (root </> "src" </> "Main.hs") ""
  writeFile (root </> "src" </> "deep" </> "Inner.hs") ""
  writeFile (root </> "dist-newstyle" </> "build" </> "Main.o") ""
  writeFile (root </> ".git" </> "HEAD") ""
  found <- newIORef ([] :: [Item])
  srcGather fileSource root "" (\items -> True <$ modifyIORef' found (<> items))
  gathered <- readIORef found
  check
    "the walk finds every file, nearest the root first, and skips what a build leaves behind"
    ["README.md", "src/Main.hs", "src/deep/Inner.hs"]
    (map itemText gathered)
  check
    "a row opens the file it was found at"
    [root </> "src" </> "Main.hs"]
    [itemPath i | i <- gathered, itemText i == "src/Main.hs"]

  -- A line of ripgrep's JSON is a row: the line without its indent, the file
  -- it is in, the line counted from zero, and the characters that matched,
  -- which ripgrep counts in bytes and a row in characters.
  -- Where on the line it matched is kept as well, counted along the line as
  -- it is in the file, indent and all, for the preview to mark.
  let row = fmap (\i -> (itemText i, itemPath i, itemLine i, U.toList (itemMarks i), itemRanges i))
  check
    "a grep hit is a row"
    (Just ("caf\xE9 = main", "src/Main.hs", Just 2, [7, 8, 9, 10], [(9, 13)]))
    ( row . grepHit $
        "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"src/Main.hs\"},\"lines\":{\"text\":\"  caf\\u00e9 = main\\n\"},\"line_number\":3,\"absolute_offset\":0,\"submatches\":[{\"match\":{\"text\":\"main\"},\"start\":10,\"end\":14}]}}"
    )
  check
    "the rest of ripgrep's messages are not rows"
    Nothing
    (row (grepHit "{\"type\":\"begin\",\"data\":{\"path\":{\"text\":\"src/Main.hs\"}}}"))
  check
    "a path that is not UTF-8 is not a row"
    Nothing
    ( row . grepHit $
        "{\"type\":\"match\",\"data\":{\"path\":{\"bytes\":\"/w==\"},\"lines\":{\"text\":\"main\\n\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}"
    )

  -- The grep itself, where there is a ripgrep to run: it finds what the file
  -- finder would offer, and passes over what a build and git leave behind.
  findExecutable "rg" >>= \case
    Nothing -> putStrLn "skip: no rg on the PATH, so the live grep is not run"
    Just _ -> do
      writeFile (root </> "src" </> "Main.hs") "module Main where\n\nmain = pure ()\n"
      -- What is skipped would answer the query if it were looked through, so
      -- that a grep that went into it would be caught.
      writeFile (root </> "dist-newstyle" </> "build" </> "Main.o") "main = build\n"
      writeFile (root </> ".git" </> "HEAD") "main = git\n"
      hits <- newIORef ([] :: [Item])
      srcGather grepSource root "MAIN =" (\items -> True <$ modifyIORef' hits (<> items))
      grepped <- readIORef hits
      check
        "a grep finds the line, whatever its case, and skips what a build leaves behind"
        [("src/Main.hs", Just 2, "main = pure ()")]
        [(relative root (itemPath i), itemLine i, itemText i) | i <- grepped]
      none <- newIORef ([] :: [Item])
      srcGather grepSource root "" (\items -> True <$ modifyIORef' none (<> items))
      readIORef none >>= check "an empty query greps for nothing" 0 . length
  removePathForcibly root

  -- Settings -----------------------------------------------------------------
  let cfgDir = tmp </> "ned-test-config"
      cfgFile = cfgDir </> "config.dhall"
      readWith t = TIO.writeFile cfgFile t >> readConfig cfgFile
      failed = either (const True) (isJust . snd)
  removePathForcibly cfgDir
  createDirectoryIfMissing True cfgDir
  readConfig cfgFile >>= check "no file is the defaults" (Right (defaultConfig, Nothing))
  readWith defaultConfigText >>= check "the defaults as written read back as the defaults" (Right (defaultConfig, Nothing))
  readWith "{ bufferFontSize = 18.0, vimKeys = False, bufferFont = Some \"Iosevka\" }"
    >>= check "a file holds only what it changes" (Right (defaultConfig {cfgBufferFontSize = 18, cfgVimKeys = False, cfgBufferFont = Just (FontFamily "Iosevka")}, Nothing))
  TIO.writeFile (cfgDir </> "size.dhall") "20.0"
  readWith "{ uiFontSize = ./size.dhall }" >>= check "imports are found beside the file" (Right (defaultConfig {cfgUiFontSize = 20}, Nothing))
  readWith "{ bufferFontSize = 200.0, scale = -1.0 }" >>= check "sizes are bounded" (Right (defaultConfig {cfgBufferFontSize = 48, cfgScale = 0}, Nothing))
  misspelt <- readWith "{ vimKey = False }"
  check "a misspelt field is an error" True (failed misspelt)
  readWith "{ bufferFontSize = 18 }" >>= check "a field of the wrong type is an error" True . failed
  readWith "{ bufferFontSize = " >>= check "a file that does not parse is an error" True . failed
  noFont <- readWith "{ uiFont = Some \"/no/such/font.ttf\", bufferFontSize = 18.0 }"
  check "a missing font file is dropped, and the rest kept" (Right (defaultConfig {cfgBufferFontSize = 18})) (fst <$> noFont)
  check "a missing font file is said" True (failed noFont)
  -- A project is the file settings laid over the ones around it: the file's,
  -- then an outer project's, then its own. Its root is from the file's folder
  -- when it is relative, and a file takes the deepest project that holds it.
  let files = cfgFiles defaultConfig
      hls = [("Haskell", "hls")]
  nested <-
    readWith
      "{ languageServers = [ { language = \"C\", command = \"clangd\" } ]\n\
      \, projects =\n\
      \  { outer = { root = \"src\", languageServers = [ { language = \"Haskell\", command = \"hls\" } ] }\n\
      \  , inner = { root = \"src/app\", languageServerShell = [ \"nix-shell\", \"--run\" ] }\n\
      \  }\n\
      \}"
  let src = cfgDir </> "src"
      app = cfgDir </> "src" </> "app"
      outer = files {fsLanguageServers = hls}
      inner = outer {fsServerShell = ["nix-shell", "--run"]}
  check "projects are laid over the settings and over each other" (Right [Project "inner" app inner, Project "outer" src outer]) (sortOn projName . cfgProjects . fst <$> nested)
  forM_ [(app </> "Main.hs", (inner, Just "inner")), (src </> "Lib.hs", (outer, Just "outer")), (cfgDir </> "x.c", (files {fsLanguageServers = [("C", "clangd")]}, Nothing))] $ \(file, want) ->
    check ("the settings for " <> file) want (fmap projName <$> settingsFor (either (const defaultConfig) fst nested) file)
  readWith "{ projects = { app = { root = \"src\", vimKeys = False } } }" >>= check "a window setting in a project is an error" True . failed
  readWith "{ projects = { app = { languageServerShell = [ \"sh\" ] } } }" >>= check "a project without a root is an error" True . failed
  readWith "{ projects = { app = { root = \"src\", languageServerShell = \"sh\" } } }" >>= check "a project setting of the wrong type is an error" True . failed

  -- The watcher hands over a reading once the file changes, and not before.
  readings <- newEmptyMVar
  watcher <- forkIO (watchConfig cfgFile (putMVar readings))
  threadDelay 700000
  quiet <- tryTakeMVar readings
  check "an unchanged file is not read again" True (isNothing quiet)
  TIO.writeFile cfgFile "{ scale = 1.5 }"
  changed <- timeout 3000000 (takeMVar readings)
  check "a changed file is read again" (Just (Right (defaultConfig {cfgScale = 1.5}, Nothing))) changed
  killThread watcher
  removePathForcibly cfgDir

  -- Completion ---------------------------------------------------------------
  let hsLang = languageFor "Main.hs"
      atEnd t = B.setCursor False (T.length t) (B.fromText t)
      wordsOf = map candWord
  check "words of a line" [(0, "foo'"), (5, "bar_1"), (15, "baz")] (wordsIn hsLang "foo' bar_1 9x 'baz")
  check "a language's own identifier characters" [(1, "foo-bar")] (wordsIn (languageFor "a.css") "(foo-bar)")
  check "the word before the caret" (Just (13, "fo")) (wordBefore hsLang (atEnd "let fooBar = fo"))
  check "no word before a space" Nothing (wordBefore hsLang (atEnd "fo "))
  check "no word in a number" Nothing (wordBefore hsLang (atEnd "x = 12"))
  let near = B.setCursor False 18 (B.fromText "football\nfoobar\n\nfo\nfoodie")
  check "the text's words, nearest first" ["foodie", "foobar", "football"] (wordsOf (bufferSource hsLang near "fo"))
  check "lower case matches any case" ["foo", "Foo"] (wordsOf (bufferSource hsLang (atEnd "Foo foo f") "f"))
  check "a capital matches its case" ["FooBar"] (wordsOf (bufferSource hsLang (atEnd "FooBar fooBaz Fo") "Fo"))
  check "a word is not its own completion" ["food"] (wordsOf (bufferSource hsLang (atEnd "foo food foo") "foo"))
  check "each word once, where it was first offered" ["whereas", "where"]
    (wordsOf (gather (bufferSource hsLang (atEnd "where whereas wh") <> keywordSource hsLang) "wh"))
  check "keywords say so" [Candidate "import" "keyword"] (keywordSource hsLang "impo")
  check "other files say which" [Candidate "helper" "Util.hs"] (buffersSource [("Util.hs", hsLang, B.fromText "helper = 1")] "hel")

  let menuOn t = openCompletion (bufferSource hsLang (atEnd t)) hsLang (atEnd t)
      opened = menuOn "foobar football\nfo"
  check "Tab puts the first word in" (Just "foobar football\nfoobar") (text . snd <$> opened)
  check "the menu has every word" (Just ["foobar", "football"]) (wordsOf . V.toList . cmShown <$> (fst =<< opened))
  case opened of
    Just (Just m0, b0) -> do
      let (m1, b1) = stepCompletion 1 m0 b0
          (m2, b2) = stepCompletion 1 m1 b1
          (m3, b3) = stepCompletion 1 m2 b2
      check "the next word" ("foobar football\nfootball", 1) (text b1, cmPicked m1)
      check "past the end is what was typed" ("foobar football\nfo", -1) (text b2, cmPicked m2)
      check "and round again" ("foobar football\nfoobar", 0) (text b3, cmPicked m3)
      check "up from the top is what was typed" ("foobar football\nfo", -1) (let (m, b) = stepCompletion (-1) m0 b0 in (text b, cmPicked m))
      check "the words tried undo as one" "foobar football\nfo" (text (B.undo b3))
      check "cancelling puts back what was typed" "foobar football\nfo" (text (cancelCompletion m1 b1))
      let typedOn = B.insertText "ot" b2
      check "typing on narrows the menu" (Just ["football"]) (wordsOf . V.toList . cmShown <$> settleCompletion hsLang m2 b2 typedOn)
      check "typing what nothing answers closes it" Nothing (cmPicked <$> settleCompletion hsLang m0 b0 (B.insertText "x" b0))
      check "moving the caret closes it" Nothing (cmPicked <$> settleCompletion hsLang m0 b0 (B.moveLeft False b0))
      check "a frame that changed nothing leaves it" (Just 0) (cmPicked <$> settleCompletion hsLang m0 b0 b0)
    _ -> check "the menu opens" True False
  check "one word is completed with no menu" (Just (True, "unique\nunique")) ((\(m, b) -> (isNothing m, text b)) <$> menuOn "unique\nun")
  check "nothing to complete after a space" True (isNothing (menuOn "foobar "))
  check "nothing to complete that nothing answers" True (isNothing (menuOn "foobar\nzz"))

  let tags =
        parseTags
          "!_TAG_FILE_FORMAT\t2\t/extended/\n\
          \FooBar\tsrc/A.hs\t/^FooBar/;\"\tt\n\
          \foo\tsrc/B.hs\t1;\"\n\
          \fooBar\tC.hs\t2\n\
          \bar\tD.hs\t3\n\
          \foo\tE.hs\t9\n"
  check "a name in two files is one tag" 4 (tagCount tags)
  check "tags a word starts, in any case" [Candidate "FooBar" "A.hs", Candidate "fooBar" "C.hs"] (tagSource tags "foo")
  check "tags in the case typed" [Candidate "fooBar" "C.hs"] (tagSource tags "fooB")
  check "no tags for another word" [] (tagSource tags "baz")
  tagsDir <- (</> "ned-tags-test") <$> getTemporaryDirectory
  createDirectoryIfMissing True (tagsDir </> "a" </> "b")
  TIO.writeFile (tagsDir </> "tags") "foo\tfoo.c\t1\n"
  findTagsFile (tagsDir </> "a" </> "b") >>= check "a tags file in a folder above" (Just (tagsDir </> "tags"))
  removePathForcibly tagsDir

  n <- readIORef failures
  if n == 0
    then putStrLn "ned-test: all passed"
    else putStrLn ("ned-test: " <> show n <> " failed") >> exitFailure

text :: Buffer -> Text
text = Rope.toText . B.bufRope

-- | The widest line of a buffer, measured a line at a time.
widthByLines :: Buffer -> Int
widthByLines b = maximum [B.colToVisual b ln (B.lineLength b ln) | ln <- [0 .. B.lineCount b - 1]]

expect :: (Eq a, Show a) => IORef Int -> String -> a -> a -> IO ()
expect failures name want got =
  unless (want == got) $ do
    modifyIORef' failures (+ 1)
    putStrLn ("FAIL " <> name <> "\n  expected " <> show want <> "\n  got      " <> show got)

--------------------------------------------------------------------------------
-- Model
--------------------------------------------------------------------------------

-- | The editor as one text and two offsets.
data Model = Model !Text !Int !Int

-- | Run random edits and movements on a buffer and on the model, and compare
-- text, caret and anchor after each.
modelRun :: IORef Int -> Int -> IO ()
modelRun failures steps = go steps (12345 :: Int) B.empty (Model T.empty 0 0)
  where
    go 0 _ _ _ = pure ()
    go n seed b m = do
      let seed' = (seed * 6364136223846793005 + 1442695040888963407) `mod` (2 ^ (62 :: Int))
          r = seed' `div` 65536
          arg = (r `div` 16) `mod` 97
          (b', m', name) = step (r `mod` 9) arg b m
          Model t c a = m'
          ok = text b' == t && B.bufCursor b' == c && B.bufAnchor b' == a && B.widestLine b' == widthByLines b'
      if ok
        then go (n - 1 :: Int) seed' b' m'
        else do
          modifyIORef' failures (+ 1)
          putStrLn ("FAIL model after " <> name <> " at step " <> show (steps - n))
          putStrLn ("  buffer " <> show (T.take 80 (text b'), B.bufCursor b', B.bufAnchor b'))
          putStrLn ("  model  " <> show (T.take 80 t, c, a))

    step :: Int -> Int -> Buffer -> Model -> (Buffer, Model, String)
    step op arg b (Model t c a) =
      let lo = min c a
          hi = max c a
          len = T.length t
          splice i j new = Model (T.take i t <> new <> T.drop j t) (i + T.length new) (i + T.length new)
          sample = T.take (1 + arg `mod` 5) (T.drop (arg `mod` 7) "ab\ncd ef\n\tgh")
       in case op of
            0 -> (B.insertText sample b, splice lo hi sample, "insert")
            1 -> (B.insertText "q" b, splice lo hi "q", "type")
            2 ->
              let off = arg * len `div` 97
               in (B.setCursor False off b, Model t off off, "set cursor")
            3 ->
              let off = arg * len `div` 97
               in (B.setCursor True off b, Model t off a, "extend")
            4
              | lo /= hi -> (B.deleteForward b, splice lo hi T.empty, "delete selection")
              | otherwise -> (B.deleteForward b, splice c (min len (c + 1)) T.empty, "delete")
            5
              | lo /= hi -> (B.moveLeft False b, Model t lo lo, "left collapses")
              | otherwise -> (B.moveLeft False b, Model t (max 0 (c - 1)) (max 0 (c - 1)), "left")
            6 -> (B.moveRight True b, Model t (min len (c + 1)) a, "right extending")
            7 -> (B.moveDocEnd False b, Model t len len, "end")
            _ -> (B.selectAll b, Model t len 0, "select all")
