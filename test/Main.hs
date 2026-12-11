-- | Unit and model-based tests for core headless modules.
module Main (main) where

import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay, tryTakeMVar)
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM, forM_, unless, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (toLower)
import Data.Foldable (toList)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.IntMap.Strict as IM
import Data.List (find, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.NanoRope.Measured as Rope
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import NanoUI (Input (..), Key (..), Modifiers (..), Rect (..), Theme (..), V2 (..), noModifiers)
import NanoUI.Backend (FontMetrics (..))
import NanoUI.Input (emptyInput, inputKeysFromList)
import NanoUI.Internal.Context (CustomDrawingEntry (..), lookupCustomDrawing)
import NanoUI.Internal.Widgets.Custom (mkCustomDrawContext)
import NanoUI.Markdown (parseMarkdown)
import qualified NanoUI.Shortcut as K
import NanoUI.Testing (Context, NodeType (..), ctxFontMetrics, newPixelContext)
import NanoUI.Testing.Assert (withInput)
import NanoUI.Testing.Harness (nodesOfType)
import qualified NanoUI.Testing.Sim as Sim
import NanoUI.Themes (tomorrowNightMinDarkTheme)
import NanoUI.Widgets.Custom (DrawOp (..))
import NanoUI.Widgets.PaneGrid (GridAxis (..), GridNode (..))
import Ned.App.Commands (PaletteCommand (..), chordCloseTab, chordCommandPalette, chordCopy, chordFindFile, chordNew, chordNextTab, chordPaste, chordPrevTab, chordQuit, chordRedo, chordSave, chordSettings, chordZoomIn, commandPaletteCommands, completionChords, onMac, vimChords)
import Ned.App.Layout (loadLayout, saveLayout)
import Ned.App.State (App (appEditor, appHover, appLayout, appPath, appStatus, appTree, appTreeShown, appWorkspaceHistory), Tip (..), WindowLayout (..), hoverAt, newApp, openDirectoryPath, openSettingsFilePath, removeWorkspaceFromHistory)
import Ned.App.Workspace
import Ned.Editor (Editor (edBuffer, edLexCache), lexCacheFor, newEditor)
import qualified Ned.FileTree as FT
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import Ned.Complete
import Ned.Complete.Config (configContextual, configHover, isConfigFile, prepareFontList)
import Ned.Complete.Tags (findTagsFile, parseTags, tagCount, tagSource)
import Ned.Config (Config (..), FileSettings (..), Font (..), Project (..), defaultConfig, defaultConfigText, readConfig, settingsFor, watchConfig)
import Ned.Editor.Keys (Keymap (..), applyKeysWith, completionKeys)
import Ned.Editor.Tabular (Align (..), FormatSpec (..), compilePattern, defaultFormat, parseTabular, splitDelim, tabularizeLines)
import Ned.Editor.Vim (Clip (..), Mode (..), Request (..), Vim (..), feedKeys, newVim, vimKeysWith, vimSettle)
import Ned.File (Eol (..), FileFormat (..), Loaded (..), loadFile, saveFile)
import Ned.Highlight
import qualified Ned.Lsp as Lsp
import Ned.Picker (Item (..), Source (..), fileSource, grepSource, relative)
import Ned.Picker.Grep (grepHit)
import Ned.Widget (SmoothAxis (..), smoothScrollTime, stepSmoothAxis, stillAxis)
import Ned.Theme (languageTint, vimModeColor)
import Ned.View (appView, parseLocalFileLink)
import Ned.View.Code (Grid (..), codeOps)
import Ned.View.SplitGrid (SplitDrop (..), closePaneIn, dividerW, layoutSplitTree, outerDropTarget, outerGridNode, outerLayout, outerOrientation, resolvePaneDrop, setSplitRatio, splitPaneIn)
import System.Directory (createDirectoryIfMissing, findExecutable, getTemporaryDirectory, removeFile, removePathForcibly)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (exitFailure)
import System.FilePath (addTrailingPathSeparator, (</>))
import System.Info (os)
import System.IO (hFlush, hSetBinaryMode, stdin, stdout)
import System.Timeout (timeout)

main :: IO ()
main =
  getArgs >>= \case
    ["--mock-lsp"] -> mockLsp
    ["--mock-lsp-stall"] -> void (try @SomeException (BS.hGetContents stdin))
    _ -> runTests

runTests :: IO ()
runTests = do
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
  check "down preserves preferred cell" (2, 1) (B.cursorPosition (B.moveDown False atBeta))
  check "down and up return" (1, 2) (B.cursorPosition (B.moveUp False (B.moveDown False atBeta)))
  check "home goes to indent" (1, 2) (B.cursorPosition (B.moveHome False (B.moveEnd False atBeta)))
  check "home toggles to column 0" (1, 0) (B.cursorPosition (B.moveHome False (B.moveHome False (B.moveEnd False atBeta))))
  check "word right" (1, 7) (B.cursorPosition (B.moveWordRight False atBeta))
  check "word left" (1, 2) (B.cursorPosition (B.moveWordLeft False (B.moveWordRight False atBeta)))
  check "select word" "beta" (B.selectedText (B.selectWordAt 9 doc))
  check "select line" "  beta gamma\n" (B.selectedText (B.selectLineAt 9 doc))
  check "typing replaces selection" "alpha\n  X gamma\n\tdelta\n" (text (B.insertText "X" (B.selectWordAt 9 doc)))
  check "newline carries indent" "alpha\n  beta\n   gamma\n\tdelta\n" (text (B.newline (B.setCursor False 12 doc)))
  check "pasted CRLF becomes LF" "a\nb\nc" (text (B.insertText "a\r\nb\nc" B.empty))
  check "empty insert preserves selection" ("beta", False) (let b = B.insertText "" (B.selectWordAt 9 doc) in (B.selectedText b, B.isDirty b))
  check "gotoLine" (2, 0) (B.cursorPosition (B.gotoLine 3 doc))
  check "gotoLine clamps" (3, 0) (B.cursorPosition (B.gotoLine 99 doc))

  let spaces = B.fromText "        x"
  check "backspace in spaces aligns to tab stop" "    x" (text (B.backspace (B.setCursor False 8 spaces)))
  check "tab aligns to tab stop" "ab  " (text (B.indentKey (B.insertText "ab" B.empty)))
  let block = B.selectAll (B.fromText "one\ntwo\nthree")
  check "indent lines" "    one\n    two\n    three" (text (B.indentKey block))
  check "unindent lines" "one\ntwo\nthree" (text (B.unindentKey (B.indentKey block)))
  check "unindent mixed indents" "one\ntwo\nthree\n\tfour" (text (B.unindentKey (B.selectAll (B.fromText "\tone\n   two\nthree\n    \tfour"))))
  check "indenting lines is one undo step" "one\ntwo\nthree" (text (B.undo (B.indentKey block)))
  let undoSteps b = length (takeWhile B.canUndo (iterate B.undo b))
  check "undo stack stays bounded" True (undoSteps (iterate B.indentKey block !! 4100) <= 4000)
  let caretIn = B.setCursor False 6 (B.fromText "    indented")
  check "shift+tab with caret unindents" "indented" (text (B.unindentKey caretIn))
  check "shift+tab shifts caret" (2, 2) (B.bufCursor (B.unindentKey caretIn), B.bufAnchor (B.unindentKey caretIn))
  check "delete word back" "foo " (text (B.deleteWordBack typed))
  let midLine = B.setCursor False 13 (B.fromText "first\n  hello world\nlast")
  check "deleteLineStart removes to col 0" "first\n world\nlast" (text (B.deleteLineStart midLine))
  check "deleteLineEnd removes to line end" "first\n  hello\nlast" (text (B.deleteLineEnd midLine))
  check "deleteLineStart at col 0 is no-op" False (B.isDirty (B.deleteLineStart (B.setCursor False 6 (B.fromText "first\nsecond"))))
  check "deleteLineEnd at EOL is no-op" False (B.isDirty (B.deleteLineEnd (B.setCursor False 5 (B.fromText "first\nsecond"))))
  check "deleteLineStart deletes active selection" "first\n  he world\nlast" (text (B.deleteLineStart (B.setCursor True 13 (B.setCursor False 10 (B.fromText "first\n  hello world\nlast")))))

  -- Search -------------------------------------------------------------------
  let nocase = B.Matching False False
      exact = B.Matching True False
      whole = B.Matching False True
      hay = B.fromText (T.replicate 30000 "abc " <> "Needle" <> T.replicate 30000 " xyz" <> "needle")
  check "find ignores case" (Just 120000) (B.bufAnchor <$> B.findNext nocase "needle" hay)
  check "find exact" (Just 240006) (B.bufAnchor <$> B.findNext exact "needle" hay)
  check "find wraps" (Just 120000) (B.bufAnchor <$> (B.findNext nocase "needle" hay >>= B.findNext nocase "needle" >>= B.findNext nocase "needle"))
  check "find prev wraps" (Just 240006) (B.bufAnchor <$> B.findPrev nocase "needle" hay)
  check "find missing" Nothing (B.bufAnchor <$> B.findNext nocase "absent" hay)

  let seam = B.fromText (T.replicate 65530 "." <> "straddle" <> "....")
  check "find across window seam" (Just 65530) (B.bufAnchor <$> B.findNext exact "straddle" seam)
  check "find back across window seam" (Just 65530) (B.bufAnchor <$> B.findPrev exact "straddle" (B.moveDocEnd False seam))

  let big = T.replicate 70000 "z"
  check "find needle longer than window" (Just 3) (B.bufAnchor <$> B.findNext exact big (B.fromText ("abc" <> big <> "def")))
  check "miss needle longer than window" Nothing (B.bufAnchor <$> B.findNext exact (big <> "q") (B.fromText (T.replicate 200000 "z")))
  check "find back needle longer than window" (Just 3) (B.bufAnchor <$> B.findPrev exact big (B.moveDocEnd False (B.fromText ("abc" <> big <> "def"))))

  let words' = B.fromText "foobar foo_x foo(foo) foo"
  check "whole word skips substrings" (Just 13) (B.bufAnchor <$> B.findNext whole "foo" words')
  check "whole word wraps" (Just 13) (B.bufAnchor <$> (B.findNext whole "foo" words' >>= B.findNext whole "foo" >>= B.findNext whole "foo" >>= B.findNext whole "foo"))
  check "whole word backwards" (Just 22) (B.bufAnchor <$> B.findPrev whole "foo" words')
  check "whole word punctuation edge" (Just 16) (B.bufAnchor <$> B.findNext whole "(foo" words')
  check "whole word missing" Nothing (B.bufAnchor <$> B.findNext whole "oo" words')
  let counted = B.fromText "foo bar foo baz foo"
  check "countMatches total" (Nothing, 3, False) (B.countMatches 999 nocase "foo" counted)
  check "countMatches active selection" (Just 2, 3, False) (B.countMatches 999 nocase "foo" (B.setCursor True 11 (B.setCursor False 8 counted)))
  check "countMatches capped" (Nothing, 2, True) (B.countMatches 2 nocase "foo" counted)

  -- Long lines and widest-line measure ---------------------------------------
  let long = B.fromText (T.replicate 100000 "x" <> "\nshort")
  check "long line" True (B.isLongLine long 0)
  check "long line window" "xxxx" (B.lineWindow long 0 50000 50004)
  check "long line 1 cell/char" 70000 (B.colToVisual long 0 70000)
  check "short line after long" "short" (B.lineText long 1)

  let ragged =
        B.fromText $
          T.concat
            [ T.replicate (i `mod` 3) "\t" <> T.replicate (i * 13 `mod` 97) "x" <> "\t" <> (if even i then "\x4E2D" else "y") <> "\ty\n"
            | i <- [1 .. 3000 :: Int]
            ]
  check "widest line across chunks" (widthByLines ragged) (B.widestLine ragged)
  let peak = B.insertText (T.replicate 500 "w" <> "\n") ragged
  check "widest line grows" 500 (B.widestLine peak)
  check "widest line shrinks on delete" (widthByLines ragged) (B.widestLine (B.deleteSelection (B.selectLines 0 0 peak)))
  check "long line width" 100000 (B.widestLine long)
  check "empty buffer width" 0 (B.widestLine B.empty)

  modelRun failures 20000

  -- Vim ----------------------------------------------------------------------
  clip <- newIORef Nothing
  let noClip = Clip (pure Nothing) (const (pure ()))
      vim t at ks = do
        (v, b) <- feedKeys (Clip (readIORef clip) (modifyIORef' clip . const . Just)) 20 ks (newVim, B.setCursor False at (B.fromText t))
        pure (text b, B.bufCursor b, vimMode v)
      checkVim name t at ks want = vim t at ks >>= check name want
      src = "foo bar baz\n  qux(a, b)\nend\n"
  checkVim "w and e" src 0 "we" (src, 6, Normal)
  checkVim "count, $, 0" src 0 "2j$0" (src, 24, Normal)
  checkVim "$ stops on last char" src 0 "$" (src, 10, Normal)
  checkVim "j preserves preferred col" "abcdef\nab\nabcdef\n" 4 "jj" ("abcdef\nab\nabcdef\n", 14, Normal)
  checkVim "G skips trailing empty line" src 5 "G" (src, 24, Normal)
  checkVim "j stops on last line" src 24 "j" (src, 24, Normal)
  checkVim "gg" src 26 "gg" (src, 0, Normal)
  checkVim "Ctrl+N / Ctrl+P" src 0 "\SO\SO\DLE" (src, 12, Normal)
  checkVim "Ctrl+W in insert" src 6 "i\ETB" ("foo r baz\n  qux(a, b)\nend\n", 4, Insert)
  checkVim "2G" src 0 "2G" (src, 14, Normal)
  checkVim "f and ;" src 0 "fa;" (src, 9, Normal)
  checkVim "t stops before char" src 0 "tz" (src, 9, Normal)
  checkVim "dw" src 0 "dw" ("bar baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim "dw at line end keeps newline" src 8 "dw" ("foo bar \n  qux(a, b)\nend\n", 7, Normal)
  checkVim "cw omits trailing space" src 0 "cwx\ESC" ("x bar baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim "de" src 4 "de" ("foo  baz\n  qux(a, b)\nend\n", 4, Normal)
  checkVim "2d2w multiplies counts" src 0 "2d2w" ("\n  qux(a, b)\nend\n", 0, Normal)
  checkVim "dd" src 0 "dd" ("  qux(a, b)\nend\n", 2, Normal)
  checkVim "dj" src 0 "dj" ("end\n", 0, Normal)
  checkVim "D" src 4 "D" ("foo \n  qux(a, b)\nend\n", 3, Normal)
  checkVim "3x" src 0 "3x" (" bar baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim "ci(" src 18 "ci(z\ESC" ("foo bar baz\n  qux(z)\nend\n", 18, Normal)
  checkVim "da(" src 18 "da(" ("foo bar baz\n  qux\nend\n", 16, Normal)
  checkVim "diw" src 5 "diw" ("foo  baz\n  qux(a, b)\nend\n", 4, Normal)
  checkVim "ci\"" "say \"hi there\" now" 7 "ci\"yo\ESC" ("say \"yo\" now", 6, Normal)
  checkVim "yyjp" src 0 "yyjp" ("foo bar baz\n  qux(a, b)\nfoo bar baz\nend\n", 24, Normal)
  checkVim "yyP" src 12 "yyP" ("foo bar baz\n  qux(a, b)\n  qux(a, b)\nend\n", 14, Normal)
  checkVim "ywP" src 0 "ywP" ("foo foo bar baz\n  qux(a, b)\nend\n", 3, Normal)
  checkVim "p on last line without LF" "one\ntwo" 0 "yyjp" ("one\ntwo\none", 8, Normal)
  checkVim "o" src 14 "ox\ESC" ("foo bar baz\n  qux(a, b)\n  x\nend\n", 26, Normal)
  checkVim "O" src 14 "Ox\ESC" ("foo bar baz\n  x\n  qux(a, b)\nend\n", 14, Normal)
  checkVim "A and Escape" src 0 "A!\ESC" ("foo bar baz!\n  qux(a, b)\nend\n", 11, Normal)
  checkVim "i stays in insert" src 0 "ix" ("xfoo bar baz\n  qux(a, b)\nend\n", 1, Insert)
  checkVim "u and Ctrl+R" src 0 "xxu\DC2" ("o bar baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim "J" src 0 "J" ("foo bar baz qux(a, b)\nend\n", 11, Normal)
  checkVim "3rx" src 0 "3rx" ("xxx bar baz\n  qux(a, b)\nend\n", 2, Normal)
  checkVim "2~" src 0 "2~" ("FOo bar baz\n  qux(a, b)\nend\n", 2, Normal)
  checkVim ">>" src 0 ">>" ("    foo bar baz\n  qux(a, b)\nend\n", 4, Normal)
  checkVim "<<" src 12 "<<" ("foo bar baz\nqux(a, b)\nend\n", 12, Normal)
  checkVim "vld" src 0 "vld" ("o bar baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim "vhhd" src 6 "vhhd" ("foo  baz\n  qux(a, b)\nend\n", 4, Normal)
  checkVim "Vjd" src 0 "Vjd" ("end\n", 0, Normal)
  checkVim "viwc" src 5 "viwc!\ESC" ("foo ! baz\n  qux(a, b)\nend\n", 4, Normal)
  checkVim "visual y and p" src 0 "vey$p" ("foo bar bazfoo\n  qux(a, b)\nend\n", 13, Normal)
  checkVim "Escape leaves visual" src 0 "vl\ESC" (src, 1, Normal)
  checkVim ":3" src 0 ":3\r" (src, 24, Normal)
  checkVim "Escape cancels pending op" src 0 "d\ESCx" ("oo bar baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim "dj on last line" "a\nb\n" 2 "dj" ("a\nb\n", 2, Normal)
  checkVim "9j clamps" "a\nb\nc\n" 0 "9j" ("a\nb\nc\n", 4, Normal)
  checkVim "V past last line" "a\nb\nc\n" 2 "Vjjjd" ("a\n", 0, Normal)
  checkVim "d} linewise from col 0" "a\nb\n\nc" 0 "d}" ("\nc", 0, Normal)
  checkVim "d} from mid-line" "a b\nc\n\nd" 2 "d}" ("a \n\nd", 1, Normal)

  let settled t anchor at =
        let (v, b) = vimSettle True newVim (B.setCursor True at (B.setCursor False anchor (B.fromText t)))
         in (vimMode v, vimAnchor v, vimCursor v, B.bufAnchor b, B.bufCursor b)
  check "vimSettle forward drag" (Visual, 1, 3, 1, 4) (settled "abcdef" 1 4)
  check "vimSettle backward drag" (Visual, 3, 1, 4, 1) (settled "abcdef" 4 1)
  check "vimSettle clamps line end" (Normal, 0, 0, 2, 2) (settled "abc\n" 3 3)
  check
    "vimSettle non-pointer selection collapses to Normal"
    (Normal, 2, 2)
    (let (v, b) = vimSettle False newVim (B.setCursor True 5 (B.setCursor False 2 (B.fromText "abcdef"))) in (vimMode v, B.bufAnchor b, B.bufCursor b))
  checkVim "}" "a\nb\n\nc\n\nd" 0 "}" ("a\nb\n\nc\n\nd", 4, Normal)
  checkVim "}}{" "a\nb\n\nc\n\nd" 0 "}}{" ("a\nb\n\nc\n\nd", 4, Normal)
  checkVim "} to EOF" "a\n\nb\ncd" 3 "}" ("a\n\nb\ncd", 6, Normal)
  checkVim "d} single-char last line" "a\n\nb\nc" 3 "d}" ("a\n\n", 2, Normal)

  let asked t ks = vimRequests . fst <$> feedKeys noClip 20 ks (newVim, B.fromText t)
      askedAt t at ks = (\(v, b) -> (vimRequests v, B.bufCursor b, vimMode v)) <$> feedKeys noClip 20 ks (newVim, B.setCursor False at (B.fromText t))
  asked src " ff" >>= check "leader ff" [FindFile]
  asked src " fg" >>= check "leader fg" [Grep]
  asked src " fw" >>= check "leader fw" [OpenWorkspace]
  asked src " d" >>= check "leader d" [ToggleTree]
  asked src ":wq\r" >>= check ":wq" [Save, Quit False]
  asked src "ngt" >>= check "n and gt" [FindAgain True, NextTab True]
  askedAt src 5 "*" >>= check "* on word" ([Search "bar" True True], 5, Normal)
  askedAt src 3 "#" >>= check "# before word" ([Search "bar" True False], 3, Normal)
  askedAt src 17 "*" >>= check "* on punctuation" ([Search "a" True True], 17, Normal)
  askedAt src 22 "*" >>= check "* past last word" ([Message "No word under the caret"], 22, Normal)
  askedAt src 5 "vl*" >>= check "* in visual" ([Search "ar" False True], 5, Normal)
  asked src ":nope\r" >>= check "unknown ex command" [Message "Not an editor command: nope"]
  asked src ":e other.txt\r" >>= check ":e file" [Edit "other.txt" False]
  asked src ":e\r" >>= check ":e clean" [Revert]
  asked src "x:e\r" >>= check ":e dirty" [Message "No write since last change (add ! to override)"]
  asked src "x:e!\r" >>= check ":e! dirty" [Revert]
  asked src ":enew\r" >>= check ":enew" [NewFile False]
  asked src ":tabnew\r:tabnew a.hs\r:tabe b.hs\r" >>= check ":tabnew / :tabe" [NewTab Nothing, NewTab (Just "a.hs"), NewTab (Just "b.hs")]
  asked src ":tabn\r:tabp\r" >>= check ":tabn / :tabp" [NextTab True, NextTab False]
  asked src ":s/zzz/y/\r" >>= check ":s missing" [Message "Pattern not found: zzz"]
  asked src ":s/(/y/\r" >>= check ":s bad regex" [Message "Bad pattern: ("]
  asked src ":'<d\r" >>= check "unset mark" [Message "Mark not set"]
  asked src ":9d\r" >>= check "out-of-bounds range" [Message "Invalid range"]
  checkVim ":s first match" src 0 ":s/a/A/\r" ("foo bAr baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim ":s global" src 0 ":s/a/A/g\r" ("foo bAr bAz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim ":%s single undo" src 0 ":%s/a/_/g\ru" (src, 0, Normal)
  checkVim ":%s" src 0 ":%s/a/_/g\r" ("foo b_r b_z\n  qux(_, b)\nend\n", 14, Normal)
  checkVim ":s groups and \\s" src 0 ":s/(\\w+)\\s(bar)/\\2-&/\r" ("bar-foo bar baz\n  qux(a, b)\nend\n", 0, Normal)
  checkVim ":s alternate delimiter and i" "Foo foo\n" 0 ":s#FOO#x#gi\r" ("x x\n", 0, Normal)
  checkVim ":s \\r newline" "a,b\n" 0 ":s/,/\\r/\r" ("a\nb\n", 2, Normal)
  checkVim ":2,3s" "a\na\na\na\n" 0 ":2,3s/a/b/\r" ("a\nb\nb\na\n", 4, Normal)
  checkVim ":.,+1s" "a\na\na\na\n" 2 ":.,+1s/a/b/\r" ("a\nb\nb\na\n", 4, Normal)
  checkVim "visual :s" "a\na\na\na\n" 2 "Vj:s/a/b/\r" ("a\nb\nb\na\n", 4, Normal)
  (vimPending . fst <$> feedKeys noClip 20 "Vj:" (newVim, B.fromText src)) >>= check "visual : fills range" ":'<,'>"
  checkVim ":$" src 0 ":$\r" (src, 24, Normal)
  checkVim ":2,3d" "a\nb\nc\nd\n" 0 ":2,3d\r" ("a\nd\n", 2, Normal)

  -- Tabularize ---------------------------------------------------------------
  check "parseTabular default format" (Right ("=", defaultFormat)) (parseTabular "/=")
  check "parseTabular trailing slash" (Right ("=", defaultFormat)) (parseTabular "/=/")
  check "parseTabular format cycling" (Right (",", [FormatSpec AlignLeft 0, FormatSpec AlignRight 1])) (parseTabular "/,/l0r1")
  check "parseTabular case-insensitive format" (Right ("=", [FormatSpec AlignRight 1, FormatSpec AlignCenter 2, FormatSpec AlignLeft 0])) (parseTabular "/=/R1c2L0")
  check "parseTabular slash inside pattern" (Right ("a/b", defaultFormat)) (parseTabular "/a/b")
  check "parseTabular escaped slashes" (Right ("//", [FormatSpec AlignLeft 0])) (parseTabular "/\\/\\//l0")
  check "parseTabular four slashes" (Right ("//", defaultFormat)) (parseTabular "////")
  check "parseTabular escaped backslash before closer" (Right ("\\\\", defaultFormat)) (parseTabular "/\\\\/")
  check "parseTabular space pattern" (Right (" ", defaultFormat)) (parseTabular "/ ")
  check "parseTabular empty pattern errors" True (either (const True) (const False) (parseTabular "/"))
  check "parseTabular missing slash errors" True (either (const True) (const False) (parseTabular "="))

  let splitWith pat line' = (`splitDelim` line') <$> compilePattern pat
  check "splitDelim basic" (Right ["a", "=", "b", "=", "c"]) (splitWith "=" "a=b=c")
  check "splitDelim zero-length class" (Right ["#", "ab", "#", "cd", "#", "ef", ""]) (splitWith "[^#]*" "#ab#cd#ef")
  check "splitDelim trailing \\zs" (Right ["#", "", "ab#", "", "cd#", "", "ef"]) (splitWith "#\\zs" "#ab#cd#ef")
  check "splitDelim first-only \\zs" (Right ["a ", "=", " b = c"]) (splitWith "^[^=]*\\zs=" "a = b = c")
  check "splitDelim \\zs in group errors" True (either (const True) (const False) (compilePattern "(a\\zsb)"))

  let tabLines gMode arg ls = case parseTabular arg >>= \(p, f) -> (,f) <$> compilePattern p of
        Left err -> [err]
        Right (m, f) -> tabularizeLines gMode m f ls
  check
    "tabularizeLines right/center/left cycling"
    ["abc , def, ghi", "  a , b", "  a , b  ,  c"]
    (tabLines False "/,/r1c1l0" ["abc,def,ghi", "a,b", "a,b,c"])
  check
    "tabularizeLines center odd spaces favors left"
    ["  a | x", "abcd| y"]
    (tabLines False "/\\|/c0l1" ["a|x", "abcd|y"])
  check
    "tabularizeLines center even spaces"
    ["  a  | x", "abcde| y"]
    (tabLines False "/\\|/c0l1" ["a|x", "abcde|y"])
  check
    "tabularizeLines preserves common indent and skips blank lines"
    ["  x    = 1", "", "  long = 2"]
    (tabLines False "/=" ["  x = 1", "", "  long = 2"])
  check
    "tabularizeLines preserves wide CJK display width"
    ["\x4E2D\x6587 = 1", "abcd = 2"]
    (tabLines False "/=" ["\x4E2D\x6587 = 1", "abcd = 2"])
  check
    "tabularizeLines GTabularize leaves non-matching lines untouched"
    ["  a  = 1", "  -- long comment line", "  bb = 2"]
    (tabLines True "/=" ["  a = 1", "  -- long comment line", "  bb = 2"])

  let vimText t at ks = text . snd <$> feedKeys noClip 20 ks (newVim, B.setCursor False at (B.fromText t))
      checkTab name t at ks want = vimText t at ks >>= check name want
      eqBlock = "header\n\n  a = 1\n  longer = 2\n\n  c = 3\n  dddd = 4\n"
  checkTab ":Tabularize auto-expands contiguous block" eqBlock 10 ":Tabularize /=\r" "header\n\n  a      = 1\n  longer = 2\n\n  c = 3\n  dddd = 4\n"
  checkTab ":Tab abbreviation and repeat" eqBlock 10 ":Tab /=\r3j:Tab\r" "header\n\n  a      = 1\n  longer = 2\n\n  c    = 3\n  dddd = 4\n"
  asked eqBlock ":Tab\r" >>= check ":Tab without prior pattern" [Message "No previous Tabularize pattern"]
  asked eqBlock ":Tab /=\r" >>= check ":Tab pattern not found" [Message "Pattern not found: ="]
  checkTab ":Tab single undo step" eqBlock 10 ":Tab /=\ru" eqBlock
  checkTab ":Tab explicit range" "a = 1\nbb = 2\nccc = 3\n" 0 ":1,2Tab /=\r" "a  = 1\nbb = 2\nccc = 3\n"
  checkTab ":Tab visual range" "a = 1\nbb = 2\nccc = 3\n" 0 "Vj:Tab /=\r" "a  = 1\nbb = 2\nccc = 3\n"
  checkTab ":Tab single space delimiter" "a 1\nlonger 2\n" 0 ":Tab / \r" "a        1\nlonger   2\n"
  checkTab ":Tab single space delimiter l0" "a 1\nlonger 2\n" 0 ":Tab / /l0\r" "a      1\nlonger 2\n"
  asked eqBlock ":Tab /(\r" >>= check ":Tab bad regex" [Message "Bad pattern: ("]
  checkTab ":Tab first-only \\zs" "a = b = c\nlonger = d = e\n" 0 ":Tab /^[^=]*\\zs=\r" "a      = b = c\nlonger = d = e\n"
  checkTab ":GTab defaults to whole buffer" eqBlock 0 ":GTab /=\r" "header\n\n  a      = 1\n  longer = 2\n\n  c      = 3\n  dddd   = 4\n"
  (B.isDirty . snd <$> feedKeys noClip 20 " a=" (newVim, B.fromText "a  = 1\nbb = 2\n")) >>= check "already-aligned buffer stays clean" False

  -- Neovim <Leader>a Tabularize keybindings ----------------------------------
  (vimPending . fst <$> feedKeys noClip 20 " aa" (newVim, B.fromText eqBlock)) >>= check "SPC a a opens prompt" ":Tabularize /"
  (vimPending . fst <$> feedKeys noClip 20 "2 aa" (newVim, B.fromText "a = 1\nbb = 2\nccc = 3\n")) >>= check "counted SPC a a fills range" ":.,+1Tabularize /"
  (vimPending . fst <$> feedKeys noClip 20 "Vj aa" (newVim, B.fromText eqBlock)) >>= check "visual SPC a a fills range" ":'<,'>Tabularize /"
  checkTab "SPC a a interactive" "foo -> 1\nlonger -> 2\n" 0 " aa->\r" "foo    -> 1\nlonger -> 2\n"
  checkTab "visual SPC a a interactive" "a = 1\nbb = 2\nccc = 3\n" 0 "Vj aa=\r" "a  = 1\nbb = 2\nccc = 3\n"
  checkTab "SPC a (" "foo(1)\nlonger(2)\n" 0 " a(" "   foo(1)\nlonger(2)\n"
  checkTab "SPC a )" "foo(a)\nfoo(longer)\n" 0 " a)" "foo(a     )\nfoo(longer)\n"
  checkTab "SPC a [" "a[1]\nlong[2]\n" 0 " a[" "   a[1]\nlong[2]\n"
  checkTab "SPC a ]" "a[x]\na[long]\n" 0 " a]" "a[x   ]\na[long]\n"
  checkTab "SPC a {" "a { 1 }\nlong { 2 }\n" 0 " a{" "a    { 1 }\nlong { 2 }\n"
  checkTab "SPC a }" "{ a }\n{ longer }\n" 0 " a}" "{ a      }\n{ longer }\n"
  checkTab "SPC a : colons" "x :: Int\nlonger :: String\n" 0 " a:" "x      :: Int\nlonger :: String\n"
  checkTab "SPC a < angle ops" "foo <$> a\nlonger <*> b\n" 0 " a<" "foo    <$> a\nlonger <*> b\n"
  checkTab "SPC a > arrows" "Just x -> x\nNothing -> 0\n" 0 " a>" "Just x  -> x\nNothing -> 0\n"
  checkTab "SPC a = equals" "x = 1\nlonger == 2\n" 0 " a=" "x      =  1\nlonger == 2\n"
  checkTab "SPC a , commas" "  foo, 1\n  longer, 200\n" 0 " a," "  foo   , 1\n  longer, 200\n"
  checkTab "visual SPC a ," "foo, 1\nbar, 2\nveryLong, 3\n" 0 "Vj a," "foo, 1\nbar, 2\nveryLong, 3\n"
  checkTab "visual SPC a = exact lines" "a = 1\nbb = 2\nccc = 3\n" 0 "Vj a=" "a  = 1\nbb = 2\nccc = 3\n"
  checkTab "counted SPC a = exact lines" "a = 1\nbb = 2\nccc = 3\n" 0 "2 a=" "a  = 1\nbb = 2\nccc = 3\n"
  (vimMode . fst <$> feedKeys noClip 20 "Vj a\ESC" (newVim, B.fromText eqBlock)) >>= check "ESC cancels pending SPC a in visual" VisualLine

  let dark = tomorrowNightMinDarkTheme
  check
    "vimModeColor maps each mode to its theme color"
    [themeAccent dark, themeGreen dark, themePurple dark, themeOrange dark]
    (map (vimModeColor dark) [Normal, Insert, Visual, VisualLine])

  -- Lexing -------------------------------------------------------------------
  let hs = languageFor "Main.hs"
      kinds l st t = [(T.take n (T.drop o t), k) | (o, Span n k) <- offsets (fst (lexLine l st t)), k /= TokPlain]
      offsets spans = zip (scanl (+) 0 (map spanLength spans)) spans
  check "language by filename" "Makefile" (langName (languageFor "src/Makefile"))
  check "language by extension" "Cabal" (langName (languageFor "cabal.project"))
  check "case-insensitive extension" "C++" (langName (languageFor "src/A.HPP"))
  check "unknown extension" "Plain Text" (langName (languageFor "notes.xyz"))
  check "haskell import" [("import", TokKeyword), ("Data.Text", TokModule), ("(", TokPunct), ("Text", TokType), (")", TokPunct), ("-- note", TokComment)] (kinds hs LexNormal "import Data.Text (Text) -- note")
  check "escaped string" [("\"a\\\"b\"", TokString), ("<>", TokPunct)] (kinds hs LexNormal "\"a\\\"b\" <> x")
  check "char literal and prime" [("'x'", TokString)] (kinds hs LexNormal "  foo' 'x'")
  check "escaped quote char" [("==", TokPunct), ("'\\''", TokString)] (kinds hs LexNormal "  x == '\\''")
  check "qualified application" [("<-", TokPunct), ("T.", TokModule), ("length", TokFunction), ("(", TokPunct), ("f", TokFunction), (")", TokPunct)] (kinds hs LexNormal "  n <- T.length (f x y)")
  check "qualified arg" [("map", TokFunction), ("T.", TokModule)] (kinds hs LexNormal "  map T.length xs")
  check "top-level binding" [("go", TokFunction), ("=", TokPunct), ("case", TokKeyword), ("of", TokKeyword)] (kinds hs LexNormal "go acc t = case t of")
  check "type signature" [("f", TokFunction), ("::", TokPunct), ("Maybe", TokType), ("->", TokPunct)] (kinds hs LexNormal "f :: Maybe a -> m b")
  check "lambda" [("\\", TokPunct), ("->", TokPunct), ("g", TokFunction)] (kinds hs LexNormal "  \\x y -> g x")
  check "block comment opens" (LexBlock 1) (lexState hs LexNormal "x {- start")
  check "block comment nests" (LexBlock 2) (lexState hs (LexBlock 1) "still {- deeper")
  check "block comment closes" LexNormal (lexState hs (LexBlock 1) "done -} x")
  check "inside block comment" [("all of this", TokComment)] (kinds hs (LexBlock 1) "all of this")
  check "empty line keeps state" (LexBlock 1) (lexState hs (LexBlock 1) "")
  check "string gap opens" (LexGap '"') (lexState hs LexNormal "  let kw = \"add all \\")
  check "escaped backslash no gap" LexNormal (lexState hs LexNormal "  let kw = \"add all \\\\")
  check "string gap continues" [("\\case else \\", TokString)] (kinds hs (LexGap '"') "    \\case else \\")
  check "string gap state" (LexGap '"') (lexState hs (LexGap '"') "    \\case else \\")
  check "string gap blank line" (LexGap '"') (lexState hs (LexGap '"') "   ")
  check "string gap closes" [("\\then\"", TokString), ("<>", TokPunct)] (kinds hs (LexGap '"') "    \\then\" <> x")
  check "string closes immediately" [("\\\"", TokString), ("<>", TokPunct)] (kinds hs (LexGap '"') "  \\\" <> x")
  check "string gap trailing spaces" (LexGap '"') (lexState hs LexNormal "  let kw = \"add all \\  ")
  check "aborted string gap" (kinds hs LexNormal "main = do") (kinds hs (LexGap '"') "main = do")
  check "no string gaps in C" LexNormal (lexState (languageFor "a.c") LexNormal "char *s = \"abc\\")
  let py = languageFor "a.py"
  check "python triple string opens" (LexString "\"\"\"") (lexState py LexNormal "x = \"\"\"doc")
  check "python triple string closes" LexNormal (lexState py (LexString "\"\"\"") "end\"\"\" + 1")
  check "call and hex literal" [("print", TokFunction), ("(", TokPunct), ("0x1F", TokNumber), (")", TokPunct)] (kinds py LexNormal "print(0x1F)")
  let lua = languageFor "a.lua"
  check "lua block comment opens" (LexBlock 1) (lexState lua LexNormal "x = 1 --[[ start")
  check "lua block comment closes" LexNormal (lexState lua (LexBlock 1) "end ]] y = 2")
  check "lua line comment" LexNormal (lexState lua LexNormal "x = 1 -- note")
  check "lua long string opens" (LexString "]]") (lexState lua LexNormal "x = [[ long")
  check "lua long string closes" LexNormal (lexState lua (LexString "]]") "more ]] y = 2")
  check "lua inline long string" [("=", TokPunct), ("[[ long ]]", TokString)] (kinds lua LexNormal "x = [[ long ]]")
  check "spans cover line" 31 (sum (map spanLength (fst (lexLine hs LexNormal "import Data.Text (Text) -- note"))))
  check "C directive" [("#include", TokKeyword), ("<", TokPunct), (".", TokPunct), (">", TokPunct)] (kinds (languageFor "a.c") LexNormal "#include <stdio.h>")

  let dh = languageFor "config.dhall"
      dhKinds = kinds dh LexNormal
      dhNonPunct t = [(tok, k) | (tok, k) <- dhKinds t, k /= TokPunct]
  check "dhall by extension" "Dhall" (langName dh)
  check "dhall by name" (Just "Dhall") (langName <$> languageNamed "dhall")
  check "dhall language tint" (themePurple dark) (languageTint dark "config.dhall")
  check
    "dhall config values"
    [("None", TokKeyword), ("Text", TokType), ("-1.0", TokNumber), ("+42", TokNumber), ("True", TokKeyword), ("-- note", TokComment)]
    (dhNonPunct ", uiFont = None Text, scale = -1.0, offset = +42, vimKeys = True -- note")
  check
    "dhall lambda, qualifiers, and slash builtins"
    [("let", TokKeyword), ("λ", TokKeyword), ("Natural", TokType), ("Prelude.List.", TokModule), ("map", TokFunction), ("Natural", TokType), ("Text", TokType), ("Natural/show", TokFunction)]
    (dhNonPunct "let f = λ(x : Natural) -> Prelude.List.map Natural Text Natural/show xs")
  check "dhall unicode forall and schema completion" [("∀", TokKeyword), ("Type", TokType), ("Config", TokType), ("mkPort", TokFunction), ("8080", TokNumber)] (dhNonPunct "∀(a : Type) -> Config::{ port = mkPort 8080 }")
  check
    "dhall string interpolation and escapes"
    [("\"hi ", TokString), ("${", TokPunct), ("Text/show", TokFunction), ("\"world\"", TokString), ("}", TokPunct), (" \\${lit} ", TokString), ("${", TokPunct), ("{", TokPunct), ("=", TokPunct), ("1", TokNumber), ("}.", TokPunct), ("}", TokPunct), ("!\"", TokString)]
    (dhKinds "\"hi ${Text/show \"world\"} \\${lit} ${ { k = 1 }.k }!\"")
  check
    "dhall multiline string escapes and interpolation"
    [("''a '''b''${x} ", TokString), ("${", TokPunct), ("}", TokPunct), ("''", TokString)]
    (dhKinds "''a '''b''${x} ${name}''")
  check "dhall multiline unclosed interpolation keeps string state" (LexString "''") (lexState dh LexNormal "''hello ${")
  check "dhall multiline closes after unclosed interpolation" LexNormal (lexState dh (LexString "''") "name}''")
  check
    "dhall local imports and merge operators"
    [("./size.dhall", TokString), ("../x.dhall", TokString), ("~/y.dhall", TokString), ("/etc/z.dhall", TokString), ("//", TokPunct), ("/\\", TokPunct)]
    (filter (\(tok, k) -> k == TokString || tok `elem` ["//", "/\\"]) (dhKinds "{ a = ./size.dhall, b = ../x.dhall, c = ~/y.dhall, d = /etc/z.dhall } // x /\\ y"))
  check
    "dhall url, hash, and env imports"
    [("https://prelude.dhall-lang.org/v23.0.0/package.dhall", TokString), ("sha256", TokKeyword), ("4aa8ff", TokNumber), ("env", TokKeyword), ("HOME", TokString), ("as", TokKeyword), ("Text", TokType)]
    (dhNonPunct "https://prelude.dhall-lang.org/v23.0.0/package.dhall sha256:4aa8ff ? env:HOME as Text")
  check
    "dhall quoted env, backtick labels, bytes, scientific number"
    [("env", TokKeyword), ("\"MY_VAR\"", TokString), ("as", TokKeyword), ("Location", TokType), ("True", TokKeyword), ("0x\"4865\"", TokString), ("1.5e-3", TokNumber)]
    (dhNonPunct "env:\"MY_VAR\" as Location // { `if` = True, `Type` = 0x\"4865\", n = 1.5e-3 }")
  check "dhall nested block comments" (LexBlock 2) (lexState dh LexNormal "{- a {- b")
  check "dhall arrow and comment after ident" [("->", TokPunct), ("--note", TokComment)] (dhKinds "a->b--note")
  check
    "dhall spans cover all defaultConfigText lines"
    True
    (all (\l -> sum (map spanLength (fst (lexLine dh LexNormal l))) == T.length l) (T.lines defaultConfigText))
  check
    "dhall keywordSource completes types and builtins"
    True
    (Candidate "Natural" "type" `elem` keywordSource dh "Nat" && Candidate "Natural/fold" "builtin" `elem` keywordSource dh "Nat")

  -- Lexer checkpoint cache & backward vertical growth ------------------------
  let commentLine i = case i `mod` 40 of
        10 -> "{- open outer comment"
        20 -> "{- nested comment"
        25 -> "-} back to depth 1"
        35 -> "-} back to normal"
        _ -> "line" <> T.pack (show i) <> " = " <> T.pack (show i)
      lexBuf = B.fromText (T.unlines (map commentLine [0 :: Int .. 199]))
      refState target = foldl' (\st ln -> lexState hs st (B.lineText lexBuf ln)) LexNormal [0 .. target - 1]
      (lexEdFinal, gotStates) =
        foldl'
          (\(ed, acc) ln -> let (st, lc') = lexCacheFor ed lexBuf lexBuf ln in (ed {edLexCache = lc'}, (ln, st) : acc))
          (newEditor hs lexBuf, [])
          [0, 15, 45, 110, 175, 160, 140, 95, 32, 22, 12, 0, 185, 63]
  forM_ gotStates $ \(ln, st) -> check ("lexCacheFor line " <> show ln) (refState ln) st
  check "lexCacheFor populates sparse checkpoints" True (IM.size (snd (edLexCache lexEdFinal)) >= 5)
  check "lexCacheFor invalidates on buffer edit" (LexBlock 1) (fst (lexCacheFor lexEdFinal lexBuf (B.insertText "{- " lexBuf) 5))

  -- Code rendering: bold run batching and right-edge stability ---------------
  let gridWith boldRuns firstCol lastCol = Grid 0 8 14 firstCol lastCol boldRuns
      opTexts ops = [txt | DrawTextStyled _ _ _ txt _ <- ops]
      boldSpans = [Span 6 TokType, Span 1 TokPlain, Span 8 TokFunction]
      boldLine = "Widget runPanel"
  check "codeOps batches bold ASCII runs when gridBoldRuns is True" ["Widget", "runPanel"] (opTexts (codeOps (gridWith True 0 20) 0 boldLine boldSpans))
  check "codeOps splits bold tokens per char when gridBoldRuns is False" 14 (length (opTexts (codeOps (gridWith False 0 20) 0 boldLine boldSpans)))
  check "codeOps skips left-clipped tokens and preserves normal right-straddling tokens" ["runPanel"] (opTexts (codeOps (gridWith True 7 10) 0 boldLine boldSpans))
  check "codeOps coarsely slices >128-char tokens at 64-cell boundary" [T.replicate 64 "a"] (opTexts (codeOps (gridWith True 0 30) 0 (T.replicate 200 "a") [Span 200 TokPlain]))

  -- Zero-lag split grid geometry ---------------------------------------------
  let areaWide = Rect 1 32 1200 700
      areaNarrow = Rect 1 32 800 700
      (tL1, dL1, eL1, _, rL1) = outerLayout areaWide AxisV True 240 0.2
      (tL2, _, eL2, _, _) = outerLayout areaNarrow AxisV True 240 rL1
      (tR1, dR1, eR1, _, rR1) = outerLayout areaWide AxisV False 240 0.8
      (tR2, _, eR2, _, _) = outerLayout areaNarrow AxisV False 240 rR1
  check "outerLayout left pins tree width across window resize" (240, 240) (rectW tL1, rectW tL2)
  check "outerLayout left partitions full area contiguously" (1, rectX dL1, rectX eL1, 1201) (rectX tL1, rectX tL1 + rectW tL1, rectX dL1 + rectW dL1, rectX eL1 + rectW eL1)
  check "outerLayout left shrinks editor width with window" (1200 - 240 - dividerW, 800 - 240 - dividerW) (rectW eL1, rectW eL2)
  check "outerLayout right pins tree width across window resize" (240, 240) (rectW tR1, rectW tR2)
  check "outerLayout right partitions full area contiguously" (1, rectX dR1, rectX tR1, 1201) (rectX eR1, rectX eR1 + rectW eR1, rectX dR1 + rectW dR1, rectX tR1 + rectW tR1)
  check "outerLayout right updates editor width with window" (800 - 240 - dividerW) (rectW eR2)
  check "outerOrientation round-trips outerGridNode" (AxisV, False, rR1) (outerOrientation (Just (outerGridNode AxisV False rR1)))
  check "outerDropTarget detects right and top edges" ((AxisV, False), (AxisH, True)) (let (a1, f1, _) = outerDropTarget areaWide 240 (V2 1150 350); (a2, f2, _) = outerDropTarget areaWide 240 (V2 600 40) in ((a1, f1), (a2, f2)))
  let splitTree = splitPaneIn 1 10 AxisV False 2 (Pane 1)
      (paneRegs, splitDivs) = layoutSplitTree FT.minTreeWidth splitTree areaWide
      (paneRegs70, _) = layoutSplitTree FT.minTreeWidth (setSplitRatio 10 0.7 splitTree) areaWide
  check "layoutSplitTree produces both panes and one divider" (2, 1) (Map.size paneRegs, length splitDivs)
  check "setSplitRatio shifts divider proportion" True (maybe 0 rectW (Map.lookup 1 paneRegs70) > maybe 0 rectW (Map.lookup 1 paneRegs))
  check "resolvePaneDrop right half of pane 2" (Just (2, AxisV, False)) ((\d -> (sdPane d, sdAxis d, sdOnA d)) <$> resolvePaneDrop areaWide paneRegs (V2 1180 350))
  check "closePaneIn collapses split to remaining sibling" (Just (Pane 1)) (closePaneIn 2 splitTree)

  -- Files --------------------------------------------------------------------
  tmp <- getTemporaryDirectory
  let path = tmp </> "ned-test-roundtrip.txt"
  BS.writeFile path "\xEF\xBB\xBFone\r\ntwo\r\nthr\xC3\xA9\&e\r\n"
  loadFile path >>= \case
    Left err -> check "load" "" err
    Right (Loaded buf format lossy) -> do
      check "format detected" (FileFormat CRLF True) format
      check "valid UTF-8 not lossy" False lossy
      check "normalized LF without BOM" "one\ntwo\nthr\233e\n" (text buf)
      saveFile path format (B.insertText "zero\n" buf) >>= check "saved" (Right ())
      BS.readFile path >>= check "CRLF and BOM preserved" "\xEF\xBB\xBF\&zero\r\none\r\ntwo\r\nthr\xC3\xA9\&e\r\n"
      _ <- saveFile path (FileFormat LF False) buf
      BS.readFile path >>= check "saved LF" "one\ntwo\nthr\xC3\xA9\&e\n"
  BS.writeFile path "caf\xE9\n"
  latin <- loadFile path
  check "invalid UTF-8 is lossy" (Right True) (loadedLossy <$> latin)
  check "invalid UTF-8 replaced" (Right "caf\xFFFD\n") (text . loadedBuffer <$> latin)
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
  check "layout outerGrid round-trip" (Just outerGrid) (layoutOuterGrid (appLayout restoredLayout))
  BS.writeFile layoutFile "{\"outerGrid\":{\"pane\":1}}"
  invalidLayout <- loadLayout layoutFile layoutBase
  check "invalid outerGrid ignored" Nothing (layoutOuterGrid (appLayout invalidLayout))
  removePathForcibly layoutDir

  -- Open directory and workspace history -------------------------------------
  let openDir = tmp </> "ned-test-open-dir"
      openSub = openDir </> "workspace"
      openOther = openDir </> "second-ws"
      openProj = openDir </> "proj-api"
      openMissing = openDir </> "gone-ws"
      openFile' = openSub </> "a.txt"
      wsHistoryFile = openDir </> "workspaces.json"
  removePathForcibly openDir
  createDirectoryIfMissing True openSub
  createDirectoryIfMissing True openOther
  createDirectoryIfMissing True openProj
  writeFile openFile' "hi\n"
  dirBase <- newApp defaultConfig {cfgShowFileTree = False}
  dirRef <- newIORef dirBase
  check "command palette includes Open Directory..." True (any ((== "Open Directory...") . paletteCommandName) (commandPaletteCommands dirRef dirBase))
  check "command palette includes Open Workspace..." True (any ((== "Open Workspace...") . paletteCommandName) (commandPaletteCommands dirRef dirBase))
  check "command palette includes Open Settings File" True (any ((== "Open Settings File") . paletteCommandName) (commandPaletteCommands dirRef dirBase))
  check "settings shortcut matches cmdOrCtrl+," (K.cmdOrCtrl <> K.key ',') chordSettings
  check "knownLanguageNames includes core languages" True (all (`elem` knownLanguageNames) ["Haskell", "Rust", "Dhall", "TypeScript"])

  -- Platform shortcuts (macOS Cmd/Option vs Ctrl elsewhere) ------------------
  let ctrlMod = noModifiers {modCtrl = True}
      cmdMod = noModifiers {modSuper = True}
      optMod = noModifiers {modAlt = True}
      shiftMod = noModifiers {modShift = True}
      keyInp mods k = emptyInput {inputKeys = inputKeysFromList [k], inputKeysNew = inputKeysFromList [k], inputModifiers = mods}
      charInp mods c = keyInp mods (KeyChar c)
  check "primary app chords match K.cmdOrCtrl" [K.cmdOrCtrl <> K.key c | c <- "vcsqw"] [chordPaste, chordCopy, chordSave, chordQuit, chordCloseTab]
  check "tab cycling keeps Ctrl+Tab" (K.ctrl <> K.key KeyTab, K.ctrl <> K.shift <> K.key KeyTab) (chordNextTab, chordPrevTab)
  check "redo matches host convention" (if onMac then K.cmdOrCtrl <> K.shift <> K.key 'z' else K.cmdOrCtrl <> K.key 'y') chordRedo
  check "vimChords only suppresses Ctrl+N/P/W" (not onMac) (any (`elem` vimChords) [chordNew, chordFindFile, chordCloseTab])
  check "completionChords only suppresses Ctrl+N/P" (not onMac) (any (`elem` completionChords) [chordNew, chordFindFile])
  check "vimChords never suppresses Cmd+N/P/W" False (any (`elem` vimChords) [K.super <> K.key c | c <- "npw"])
  check "completionChords never suppresses Cmd+N/P" False (any (`elem` completionChords) [K.super <> K.key c | c <- "np"])

  let paletteApp =
        dirBase
          { appEditor =
              (appEditor dirBase)
                { edBuffer = B.undo (B.insertText "b" (B.insertText "a " B.empty))
                }
          }
      paletteShortcut name =
        [paletteCommandShortcut c | c <- commandPaletteCommands dirRef paletteApp, paletteCommandName c == name]
  check "palette Paste label tracks chordPaste" [K.shortcutLabel chordPaste] (paletteShortcut "Paste")
  check "palette Redo label tracks chordRedo" [K.shortcutLabel chordRedo] (paletteShortcut "Redo")
  check "palette Save label tracks chordSave" [K.shortcutLabel chordSave] (paletteShortcut "Save")
  check "palette Zoom In label tracks chordZoomIn" [K.shortcutLabel chordZoomIn <> " / " <> K.shortcutLabel (K.cmdOrCtrl <> K.key '+')] (paletteShortcut "Zoom In")
  check "palette Command Palette shortcut matches chord" (K.cmdOrCtrl <> K.shift <> K.key 'p') chordCommandPalette

  keyClip <- newIORef (Just "CLIP" :: Maybe Text)
  let runKeys km inp b = applyKeysWith km (readIORef keyClip) (\t -> True <$ modifyIORef' keyClip (const (Just t))) inp 20 b
      editBuf = B.setCursor False 12 (B.fromText "alpha\n  foo bar\nomega")
  runKeys Mac (charInp cmdMod 'v') editBuf >>= check "macOS Cmd+V pastes" "alpha\n  foo CLIPbar\nomega" . text
  runKeys Mac (charInp ctrlMod 'v') editBuf >>= check "macOS Ctrl+V does not paste" "alpha\n  foo bar\nomega" . text
  runKeys Standard (charInp ctrlMod 'v') editBuf >>= check "non-macOS Ctrl+V pastes" "alpha\n  foo CLIPbar\nomega" . text
  runKeys Standard (charInp cmdMod 'v') editBuf >>= check "non-macOS Super+V does not paste" "alpha\n  foo bar\nomega" . text
  runKeys Mac (charInp cmdMod 'a') editBuf >>= check "macOS Cmd+A selects all" "alpha\n  foo bar\nomega" . B.selectedText
  runKeys Mac (charInp ctrlMod 'a') editBuf >>= check "macOS Ctrl+A does not select all" "" . B.selectedText
  _ <- runKeys Mac (charInp cmdMod 'c') (B.setCursor True 11 (B.setCursor False 8 editBuf))
  readIORef keyClip >>= check "macOS Cmd+C copies selection" (Just "foo")
  runKeys Mac (charInp cmdMod 'x') (B.setCursor True 11 (B.setCursor False 8 editBuf)) >>= check "macOS Cmd+X cuts selection" "alpha\n   bar\nomega" . text
  runKeys Mac (charInp cmdMod 'z') (B.insertText "!" editBuf) >>= check "macOS Cmd+Z undoes" "alpha\n  foo bar\nomega" . text
  runKeys Mac (charInp (cmdMod <> shiftMod) 'z') (B.undo (B.insertText "!" editBuf)) >>= check "macOS Cmd+Shift+Z redoes" "alpha\n  foo !bar\nomega" . text
  runKeys Mac (charInp ctrlMod 'z') (B.insertText "!" editBuf) >>= check "macOS Ctrl+Z does not undo" "alpha\n  foo !bar\nomega" . text
  runKeys Mac (keyInp optMod KeyLeft) (B.setCursor False 15 editBuf) >>= check "macOS Option+Left jumps one word" (1, 6) . B.cursorPosition
  runKeys Mac (keyInp cmdMod KeyLeft) (B.setCursor False 15 editBuf) >>= check "macOS Cmd+Left moves to line indent" (1, 2) . B.cursorPosition
  runKeys Mac (keyInp cmdMod KeyLeft) (B.setCursor False 8 editBuf) >>= check "macOS Cmd+Left toggles to col 0" (1, 0) . B.cursorPosition
  runKeys Standard (keyInp ctrlMod KeyLeft) (B.setCursor False 15 editBuf) >>= check "non-macOS Ctrl+Left jumps one word" (1, 6) . B.cursorPosition
  runKeys Standard (keyInp cmdMod KeyLeft) (B.setCursor False 15 editBuf) >>= check "non-macOS Super+Left steps one char" (1, 8) . B.cursorPosition
  runKeys Mac (keyInp cmdMod KeyRight) editBuf >>= check "macOS Cmd+Right moves to line end" (1, 9) . B.cursorPosition
  runKeys Mac (keyInp (cmdMod <> shiftMod) KeyRight) editBuf >>= check "macOS Cmd+Shift+Right selects to line end" "bar" . B.selectedText
  runKeys Mac (keyInp cmdMod KeyUp) editBuf >>= check "macOS Cmd+Up moves to doc start" (0, 0) . B.cursorPosition
  runKeys Mac (keyInp cmdMod KeyDown) editBuf >>= check "macOS Cmd+Down moves to doc end" (2, 5) . B.cursorPosition
  runKeys Mac (keyInp optMod KeyBackspace) editBuf >>= check "macOS Option+Backspace deletes word" "alpha\n  bar\nomega" . text
  runKeys Mac (keyInp cmdMod KeyBackspace) editBuf >>= check "macOS Cmd+Backspace deletes to line start" "alpha\nbar\nomega" . text
  runKeys Mac (keyInp cmdMod KeyDelete) editBuf >>= check "macOS Cmd+Delete deletes to line end" "alpha\n  foo \nomega" . text
  runKeys Mac (emptyInput {inputChars = "\xE9", inputModifiers = optMod}) editBuf >>= check "macOS Option types accented char" "alpha\n  foo \xE9\&bar\nomega" . text
  runKeys Standard (emptyInput {inputChars = "@", inputModifiers = ctrlMod <> optMod}) editBuf >>= check "non-macOS AltGr types char" "alpha\n  foo @bar\nomega" . text
  runKeys Mac (keyInp cmdMod KeyTab) editBuf >>= check "macOS Cmd+Tab does not indent" "alpha\n  foo bar\nomega" . text

  let vimClipRef = Clip (readIORef keyClip) (modifyIORef' keyClip . const . Just)
      runVimKey km inp st = vimKeysWith km vimClipRef inp 20 (fst st) (snd st)
      vimStart = (newVim, B.fromText "hello world")
  modifyIORef' keyClip (const (Just "XY"))
  runVimKey Mac (charInp cmdMod 'v') (newVim {vimMode = Insert}, B.fromText "abc") >>= check "macOS Vim Insert Cmd+V pastes" ("XYabc", Insert) . (\(v, b) -> (text b, vimMode v))
  runVimKey Mac (charInp ctrlMod 'v') (newVim {vimMode = Insert}, B.fromText "abc") >>= check "macOS Vim Insert Ctrl+V does not paste" ("abc", Insert) . (\(v, b) -> (text b, vimMode v))
  runVimKey Mac (charInp ctrlMod 'w') (newVim {vimMode = Insert}, B.setCursor False 4 (B.fromText "foo bar")) >>= check "macOS Vim Insert Ctrl+W deletes word" "bar" . text . snd
  runVimKey Standard (charInp (ctrlMod <> shiftMod) 'w') (newVim {vimMode = Insert}, B.setCursor False 5 (B.fromText "foo bar")) >>= check "Vim Insert Ctrl+Shift+W does not delete word" "foo bar" . text . snd
  runVimKey Mac (charInp cmdMod 'v') vimStart >>= check "macOS Vim Normal Cmd+V pastes" ("XYhello world", Normal) . (\(v, b) -> (text b, vimMode v))
  runVimKey Mac (charInp ctrlMod 'v') vimStart >>= check "macOS Vim Normal Ctrl+V does not paste" ("hello world", Normal) . (\(v, b) -> (text b, vimMode v))
  runVimKey Mac (charInp cmdMod 'a') vimStart >>= check "macOS Vim Normal Cmd+A enters Visual" (Visual, "hello world") . (\(v, b) -> (vimMode v, B.selectedText b))
  let vimVis = (newVim {vimMode = Visual, vimAnchor = 0, vimCursor = 4}, B.placeCaret 0 5 (B.fromText "hello world"))
  runVimKey Mac (charInp cmdMod 'c') vimVis >>= check "macOS Vim Visual Cmd+C keeps Visual" (Visual, "hello") . (\(v, b) -> (vimMode v, B.selectedText b))
  readIORef keyClip >>= check "macOS Vim Visual Cmd+C copies selection" (Just "hello")
  runVimKey Mac (charInp cmdMod 'x') vimVis >>= check "macOS Vim Visual Cmd+X cuts selection" (Normal, " world") . (\(v, b) -> (vimMode v, text b))
  modifyIORef' keyClip (const (Just "hi"))
  runVimKey Mac (charInp cmdMod 'v') vimVis >>= check "macOS Vim Visual Cmd+V replaces selection" (Normal, "hi world") . (\(v, b) -> (vimMode v, text b))
  runVimKey Mac (charInp ctrlMod 'r') (newVim, B.undo (B.insertText "!" (B.fromText "hello"))) >>= check "macOS Vim Normal Ctrl+R redoes" "!hello" . text . snd
  runVimKey Standard (charInp (ctrlMod <> shiftMod) 'p') (newVim, B.setCursor False 4 (B.fromText "aaa\nbbb")) >>= check "Vim Normal Ctrl+Shift+P does not move up" (1, 0) . B.cursorPosition . snd
  runVimKey Standard (charInp ctrlMod 'v') vimStart >>= check "non-macOS Vim Normal Ctrl+V pastes" "hihello world" . text . snd
  runVimKey Standard (charInp cmdMod 'v') vimStart >>= check "non-macOS Vim Normal Super+V does not paste" "hello world" . text . snd

  let compLang = languageFor "Main.hs"
      compBuf = B.setCursor False 18 (B.fromText "foobar football\nfo")
      compOpen = openCompletion (bufferSource compLang compBuf) compLang compBuf
  case compOpen of
    Just (Just m0, b0) -> do
      check "completionKeys ignores Cmd+Down" True (isNothing (completionKeys True (keyInp cmdMod KeyDown) (bufferSource compLang) compLang (Just m0) b0))
      check "completionKeys ignores Cmd+Enter" True (isNothing (completionKeys True (keyInp cmdMod KeyEnter) (bufferSource compLang) compLang (Just m0) b0))
      check "completionKeys Ctrl+N steps" (Just 1) (cmPicked <$> (fst =<< completionKeys True (charInp ctrlMod 'n') (bufferSource compLang) compLang (Just m0) b0))
    _ -> check "completion setup opened menu" True False
  let beforeVer = FT.ftVersion (appTree dirBase)
  openedDir <- openDirectoryPath (addTrailingPathSeparator openSub) dirBase {appTree = (appTree dirBase) {FT.ftSelected = Just "old"}}
  check "openDirectoryPath sets normalized root" openSub (FT.ftRoot (appTree openedDir))
  check "openDirectoryPath shows hidden tree" True (appTreeShown openedDir)
  check "openDirectoryPath clears selection" Nothing (FT.ftSelected (appTree openedDir))
  check "openDirectoryPath bumps tree version" True (FT.ftVersion (appTree openedDir) > beforeVer)
  check "openDirectoryPath status" "Opened workspace" (appStatus openedDir)
  check "openDirectoryPath records history head" (Just openSub) (case appWorkspaceHistory openedDir of x : _ -> Just x; [] -> Nothing)
  notDir <- openDirectoryPath openFile' openedDir
  check "openDirectoryPath ignores regular file" openSub (FT.ftRoot (appTree notDir))
  check "openDirectoryPath error status" True ("Could not open directory" `T.isPrefixOf` appStatus notDir)
  check "openDirectoryPath failure keeps history" (appWorkspaceHistory openedDir) (appWorkspaceHistory notDir)

  openedSecond <- openDirectoryPath openOther openedDir
  check "second directory moves to history head" [openOther, openSub] (take 2 (appWorkspaceHistory openedSecond))
  reopenedFirst <- openDirectoryPath openSub openedSecond
  check "reopening deduplicates and promotes to head" [openSub, openOther] (take 2 (appWorkspaceHistory reopenedFirst))
  let trimmed = removeWorkspaceFromHistory openOther reopenedFirst
  check "removeWorkspaceFromHistory drops entry" False (any (== openOther) (appWorkspaceHistory trimmed))

  check "recordWorkspacePath caps history" maxWorkspaceHistory (length (foldl' (flip recordWorkspacePath) [] [openDir </> ("d" <> show i) | i <- [1 .. maxWorkspaceHistory + 10]]))
  check "shortenHome exact home" "~" (shortenHome openDir openDir)
  check "shortenHome child path" (T.pack ("~" </> "workspace")) (shortenHome openDir openSub)
  check "shortenHome avoids sibling prefix match" (T.pack (openDir <> "2" </> "x")) (shortenHome openDir (openDir <> "2" </> "x"))

  loadWorkspaceHistory wsHistoryFile >>= check "missing workspaces.json returns empty" []
  saveWorkspaceHistory wsHistoryFile [addTrailingPathSeparator openSub, openOther, openSub]
  loadWorkspaceHistory wsHistoryFile >>= check "workspaces.json round-trips deduplicated" [openSub, openOther]
  BS.writeFile wsHistoryFile "{not json"
  loadWorkspaceHistory wsHistoryFile >>= check "corrupt workspaces.json returns empty" []

  let cfgProjs =
        [ Project "backend" openProj (cfgFiles defaultConfig)
        , Project "workspace-proj" openSub (cfgFiles defaultConfig)
        ]
      existsStub p = pure (p /= openMissing)
  entries <- buildWorkspaceEntries openDir openSub [openSub, openOther, openMissing] cfgProjs existsStub
  check "workspace entries order: current, MRU, projects" [openSub, openOther, openMissing, openProj] (map wsPath entries)
  check "workspace current flags" [True, False, False, False] (map wsCurrent entries)
  check "workspace project tags" [Just "workspace-proj", Nothing, Nothing, Just "backend"] (map wsProject entries)
  check "workspace existence flags" [True, True, False, True] (map wsExists entries)
  check "wsRemovable only for non-current non-project history" [False, True, True, False] (map wsRemovable entries)
  check "initialWorkspaceState highlights previous workspace" 1 (wsCursor (initialWorkspaceState entries))
  check "initialWorkspaceState single entry cursor at 0" 0 (wsCursor (initialWorkspaceState (take 1 entries)))
  check "rankWorkspaces empty query preserves order" (map wsPath entries) (map wsPath (rankWorkspaces "" entries))
  check "rankWorkspaces matches project name" [openProj] (map wsPath (rankWorkspaces "backend" entries))
  check "rankWorkspaces matches folder name" [openOther] (map wsPath (rankWorkspaces "second" entries))
  check "rankWorkspaces misses unknown query" [] (rankWorkspaces "zzzzz" entries)
  let settingsFile = openDir </> "nested-cfg" </> "config.dhall"
  createdCfg <- openSettingsFilePath settingsFile openedDir
  check "openSettingsFilePath creates and opens missing config" (Just settingsFile) (appPath createdCfg)
  check "openSettingsFilePath seeds defaultConfigText" defaultConfigText (text (edBuffer (appEditor createdCfg)))
  check "openSettingsFilePath preserves tree root" openSub (FT.ftRoot (appTree createdCfg))
  check "openSettingsFilePath creation status" "Created config.dhall" (appStatus createdCfg)
  TIO.writeFile settingsFile "{ vimKeys = False }\n"
  existingCfg <- openSettingsFilePath settingsFile openedDir
  check "openSettingsFilePath preserves existing config contents" "{ vimKeys = False }\n" (text (edBuffer (appEditor existingCfg)))
  check "openSettingsFilePath existing status" "Opened config.dhall" (appStatus existingCfg)
  removePathForcibly openDir

  -- Picker sources -----------------------------------------------------------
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
  check "file walk skips build/VCS dirs" ["README.md", "src/Main.hs", "src/deep/Inner.hs"] (map itemText gathered)
  check "itemPath matches file" [root </> "src" </> "Main.hs"] [itemPath i | i <- gathered, itemText i == "src/Main.hs"]

  let row = fmap (\i -> (itemText i, itemPath i, itemLine i, U.toList (itemMarks i), itemRanges i))
  check
    "grepHit parses match JSON"
    (Just ("caf\xE9 = main", "src/Main.hs", Just 2, [7, 8, 9, 10], [(9, 13)]))
    (row (grepHit "{\"type\":\"match\",\"data\":{\"path\":{\"text\":\"src/Main.hs\"},\"lines\":{\"text\":\"  caf\\u00e9 = main\\n\"},\"line_number\":3,\"absolute_offset\":0,\"submatches\":[{\"match\":{\"text\":\"main\"},\"start\":10,\"end\":14}]}}"))
  check "grepHit ignores non-match" Nothing (row (grepHit "{\"type\":\"begin\",\"data\":{\"path\":{\"text\":\"src/Main.hs\"}}}"))
  check "grepHit ignores non-UTF8 path" Nothing (row (grepHit "{\"type\":\"match\",\"data\":{\"path\":{\"bytes\":\"/w==\"},\"lines\":{\"text\":\"main\\n\"},\"line_number\":1,\"absolute_offset\":0,\"submatches\":[]}}"))

  findExecutable "rg" >>= \case
    Nothing -> putStrLn "skip: no rg on the PATH, so the live grep is not run"
    Just _ -> do
      writeFile (root </> "src" </> "Main.hs") "module Main where\n\nmain = pure ()\n"
      writeFile (root </> "dist-newstyle" </> "build" </> "Main.o") "main = build\n"
      writeFile (root </> ".git" </> "HEAD") "main = git\n"
      hits <- newIORef ([] :: [Item])
      srcGather grepSource root "MAIN =" (\items -> True <$ modifyIORef' hits (<> items))
      grepped <- readIORef hits
      check "grep case-insensitive and skips ignored dirs" [("src/Main.hs", Just 2, "main = pure ()")] [(relative root (itemPath i), itemLine i, itemText i) | i <- grepped]
      none <- newIORef ([] :: [Item])
      srcGather grepSource root "" (\items -> True <$ modifyIORef' none (<> items))
      readIORef none >>= check "empty grep returns nothing" 0 . length
  removePathForcibly root

  -- Config -------------------------------------------------------------------
  let cfgDir = tmp </> "ned-test-config"
      cfgFile = cfgDir </> "config.dhall"
      readWith t = TIO.writeFile cfgFile t >> readConfig cfgFile
      failed = either (const True) (isJust . snd)
  removePathForcibly cfgDir
  createDirectoryIfMissing True cfgDir
  readConfig cfgFile >>= check "missing config uses defaults" (Right (defaultConfig, Nothing))
  readWith defaultConfigText >>= check "defaultConfigText matches defaultConfig" (Right (defaultConfig, Nothing))
  readWith "{ bufferFontSize = 18.0, vimKeys = False, bufferFont = Some \"Iosevka\" }"
    >>= check "partial override" (Right (defaultConfig {cfgBufferFontSize = 18, cfgVimKeys = False, cfgBufferFont = Just (FontFamily "Iosevka")}, Nothing))
  TIO.writeFile (cfgDir </> "size.dhall") "20.0"
  readWith "{ uiFontSize = ./size.dhall }" >>= check "relative Dhall imports" (Right (defaultConfig {cfgUiFontSize = 20}, Nothing))
  readWith "{ bufferFontSize = 200.0, scale = -1.0 }" >>= check "config bounds clamped" (Right (defaultConfig {cfgBufferFontSize = 48, cfgScale = 0}, Nothing))
  readWith "{ vimKey = False }" >>= check "unknown field errors" True . failed
  readWith "{ bufferFontSize = 18 }" >>= check "wrong type errors" True . failed
  readWith "{ bufferFontSize = " >>= check "parse error" True . failed
  noFont <- readWith "{ uiFont = Some \"/no/such/font.ttf\", bufferFontSize = 18.0 }"
  check "missing font file falls back" (Right (defaultConfig {cfgBufferFontSize = 18})) (fst <$> noFont)
  check "missing font file warns" True (failed noFont)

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
  let pSrc = cfgDir </> "src"
      pApp = cfgDir </> "src" </> "app"
      outer = files {fsLanguageServers = hls}
      inner = outer {fsServerShell = ["nix-shell", "--run"]}
  check "nested project overrides" (Right [Project "inner" pApp inner, Project "outer" pSrc outer]) (sortOn projName . cfgProjects . fst <$> nested)
  forM_ [(pApp </> "Main.hs", (inner, Just "inner")), (pSrc </> "Lib.hs", (outer, Just "outer")), (cfgDir </> "x.c", (files {fsLanguageServers = [("C", "clangd")]}, Nothing))] $ \(file, want) ->
    check ("settingsFor " <> file) want (fmap projName <$> settingsFor (either (const defaultConfig) fst nested) file)
  readWith "{ projects = { app = { root = \"src\", vimKeys = False } } }" >>= check "window setting in project errors" True . failed
  readWith "{ projects = { app = { languageServerShell = [ \"sh\" ] } } }" >>= check "project missing root errors" True . failed
  readWith "{ projects = { app = { root = \"src\", languageServerShell = \"sh\" } } }" >>= check "wrong project field type errors" True . failed

  readings <- newEmptyMVar
  watcher <- forkIO (watchConfig cfgFile (putMVar readings))
  threadDelay 700000
  tryTakeMVar readings >>= check "unchanged config not reloaded" True . isNothing
  TIO.writeFile cfgFile "{ scale = 1.5 }"
  timeout 3000000 (takeMVar readings) >>= check "changed config reloaded" (Just (Right (defaultConfig {cfgScale = 1.5}, Nothing)))
  killThread watcher
  removePathForcibly cfgDir

  -- Completion and tags ------------------------------------------------------
  let hsLang = languageFor "Main.hs"
      atEnd t = B.setCursor False (T.length t) (B.fromText t)
      wordsOf = map candWord
  check "wordsIn" [(0, "foo'"), (5, "bar_1"), (15, "baz")] (wordsIn hsLang "foo' bar_1 9x 'baz")
  check "wordsIn extra ident chars" [(1, "foo-bar")] (wordsIn (languageFor "a.css") "(foo-bar)")
  check "wordBefore" (Just (13, "fo")) (wordBefore hsLang (atEnd "let fooBar = fo"))
  check "wordBefore space" Nothing (wordBefore hsLang (atEnd "fo "))
  check "wordBefore number" Nothing (wordBefore hsLang (atEnd "x = 12"))
  let near = B.setCursor False 18 (B.fromText "football\nfoobar\n\nfo\nfoodie")
  check "bufferSource nearest first" ["foodie", "foobar", "football"] (wordsOf (bufferSource hsLang near "fo"))
  check "smart case lowercase" ["foo", "Foo"] (wordsOf (bufferSource hsLang (atEnd "Foo foo f") "f"))
  check "smart case uppercase" ["FooBar"] (wordsOf (bufferSource hsLang (atEnd "FooBar fooBaz Fo") "Fo"))
  check "excludes self" ["food"] (wordsOf (bufferSource hsLang (atEnd "foo food foo") "foo"))
  check "gather deduplicates" ["whereas", "where"] (wordsOf (gather (bufferSource hsLang (atEnd "where whereas wh") <> keywordSource hsLang) "wh"))
  check "keywordSource" [Candidate "import" "keyword"] (keywordSource hsLang "impo")
  check "buffersSource" [Candidate "helper" "Util.hs"] (buffersSource [("Util.hs", hsLang, B.fromText "helper = 1")] "hel")

  let menuOn t = openCompletion (bufferSource hsLang (atEnd t)) hsLang (atEnd t)
      opened = menuOn "foobar football\nfo"
  check "openCompletion inserts first" (Just "foobar football\nfoobar") (text . snd <$> opened)
  check "openCompletion menu items" (Just ["foobar", "football"]) (wordsOf . V.toList . cmShown <$> (fst =<< opened))
  case opened of
    Just (Just m0, b0) -> do
      let (m1, b1) = stepCompletion 1 m0 b0
          (m2, b2) = stepCompletion 1 m1 b1
          (m3, b3) = stepCompletion 1 m2 b2
      check "step forward" ("foobar football\nfootball", 1) (text b1, cmPicked m1)
      check "step past end restores typed" ("foobar football\nfo", -1) (text b2, cmPicked m2)
      check "step wraps around" ("foobar football\nfoobar", 0) (text b3, cmPicked m3)
      check "step back to typed" ("foobar football\nfo", -1) (let (m, b) = stepCompletion (-1) m0 b0 in (text b, cmPicked m))
      check "completion steps coalesce in undo" "foobar football\nfo" (text (B.undo b3))
      check "cancelCompletion" "foobar football\nfo" (text (cancelCompletion m1 b1))
      check "typing narrows menu" (Just ["football"]) (wordsOf . V.toList . cmShown <$> settleCompletion hsLang m2 b2 (B.insertText "ot" b2))
      check "unmatched typing closes menu" Nothing (cmPicked <$> settleCompletion hsLang m0 b0 (B.insertText "x" b0))
      check "cursor move closes menu" Nothing (cmPicked <$> settleCompletion hsLang m0 b0 (B.moveLeft False b0))
      check "no-op keeps menu" (Just 0) (cmPicked <$> settleCompletion hsLang m0 b0 b0)
    _ -> check "menu opened" True False
  check "unique completion skips menu" (Just (True, "unique\nunique")) ((\(m, b) -> (isNothing m, text b)) <$> menuOn "unique\nun")
  check "no completion after space" True (isNothing (menuOn "foobar "))
  check "no completion without matches" True (isNothing (menuOn "foobar\nzz"))

  -- Config.dhall built-in completion and hover -------------------------------
  let sampleFonts = prepareFontList ["consola", "consolab", "consolai", "segoeui", "segoeuib", "JetBrains Mono", "Cascadia Mono", "inter", "cour"]
      dhallL = languageFor "config.dhall"
      cfgOpen t at = openCompletionWith (configContextual sampleFonts) (bufferSource dhallL (B.setCursor False at (B.fromText t)) <> keywordSource dhallL) dhallL (B.setCursor False at (B.fromText t))
      cfgOpenEnd t = cfgOpen t (T.length t)
  check "prepareFontList maps aliases, hides bold/italic stems, and sorts" ["Cascadia Mono", "Consolas", "Courier New", "Inter", "JetBrains Mono", "Segoe UI"] sampleFonts
  check "isConfigFile matches configured path" True (isConfigFile (Just (tmp </> "my.dhall")) (Just (tmp </> "my.dhall")))
  check "isConfigFile matches ned/config.dhall" True (isConfigFile Nothing (Just (tmp </> "ned" </> "config.dhall")))
  check "isConfigFile rejects unrelated config.dhall" False (isConfigFile Nothing (Just (tmp </> "other" </> "config.dhall")))

  check "stringBefore finds empty quote" (Just (17, "")) (stringBefore (B.setCursor False 17 (B.fromText "{ uiFont = Some \"\" }")))
  check "stringBefore handles spaces inside string" (Just (17, "JetBrains M")) (stringBefore (atEnd "{ uiFont = Some \"JetBrains M"))
  check "stringBefore ignores closed string" Nothing (stringBefore (atEnd "{ uiFont = Some \"Inter\""))
  check "stringBefore ignores line comments" Nothing (stringBefore (atEnd "-- uiFont = Some \"Con"))

  check "config font completion lists all fonts on empty quotes" (Just ["Cascadia Mono", "Consolas", "Courier New", "Inter", "JetBrains Mono", "Segoe UI"]) (wordsOf . V.toList . cmShown <$> (fst =<< cfgOpen "{ uiFont = Some \"\" }" 17))
  check "config font completion preserves closing quote" (Just "{ uiFont = Some \"Cascadia Mono\" }") (text . snd <$> cfgOpen "{ uiFont = Some \"\" }" 17)
  check "config font completion matches substring mono" (Just ["Cascadia Mono", "JetBrains Mono"]) (wordsOf . V.toList . cmShown <$> (fst =<< cfgOpenEnd "{ bufferFont = Some \"mono"))
  check "config font completion suppresses no-op exact unique match" True (isNothing (cfgOpenEnd "{ bufferFont = Some \"Consolas"))
  check "config font completion works across multiline assignment" (Just True) (T.isSuffixOf "Some \"Consolas" . text . snd <$> cfgOpenEnd "{\n  uiFont =\n    -- comment\n    Some \"Cons")
  check "config font completion picks nearest field on single line" (Just True) (T.isSuffixOf "bufferFont = Some \"Consolas" . text . snd <$> cfgOpenEnd "{ uiFont = Some \"Inter\", bufferFont = Some \"Cons")
  check "config language completion lists languages" True (maybe False (elem "Haskell" . wordsOf . V.toList . cmShown) (fst =<< cfgOpen "{ language = \"\" }" 14))
  check "config language completion ranks prefix matches first" (Just ["Haskell", "HTML"]) (take 2 . wordsOf . V.toList . cmShown <$> (fst =<< cfgOpenEnd "{ language = \"h"))
  check "config command string does not force font/language list" True (isNothing (cfgOpen "{ command = \"\" }" 13))
  check "config field completion prioritizes fields with type notes" (Just [Candidate "uiFont" "Optional Text · font", Candidate "uiFontSize" "Double · 16.0"]) (take 2 . V.toList . cmShown <$> (fst =<< cfgOpenEnd "{ ui"))
  check "config field completion keeps fallback candidates" True (maybe False (elem "uiCustom" . wordsOf . V.toList . cmShown) (fst =<< cfgOpenEnd "{ uiCustom = 1, ui"))
  check "matchSpan prefix" ("", "ui", "Font") (matchSpan MatchPrefix "ui" "uiFont")
  check "matchSpan substring case-insensitive" ("JetBrains ", "Mono", "") (matchSpan MatchSubstring "mono" "JetBrains Mono")
  check "matchSpan substring smart-case uppercase" ("mono", "Mono", "") (matchSpan MatchSubstring "Mono" "monoMono")
  check "matchSpan substring miss" ("", "", "Consolas") (matchSpan MatchSubstring "zz" "Consolas")
  case cfgOpen "{ uiFont = Some \"\" }" 17 of
    Just (Just m0, b0) -> do
      let bRestored = cancelCompletion m0 b0
          bTyped = B.insertText "JetBrains " bRestored
      check "config string settleCompletion keeps spaces and narrows" (Just ["JetBrains Mono"]) (wordsOf . V.toList . cmShown <$> settleCompletion dhallL m0 bRestored bTyped)
    _ -> check "config font menu opened for settle test" True False
  check "configHover documents uiFont with font count" True (maybe False (\md -> "uiFont : Optional Text" `T.isInfixOf` md && "6" `T.isInfixOf` md) (configHover sampleFonts (B.setCursor False 4 (B.fromText "{ uiFont = None Text }"))))
  check "configHover documents scale" True (maybe False ("scale : Double" `T.isInfixOf`) (configHover sampleFonts (B.setCursor False 4 (B.fromText "{ scale = 1.0 }"))))
  check "configHover ignores unknown and hyphenated identifiers" (Nothing, Nothing) (configHover sampleFonts (B.setCursor False 4 (B.fromText "{ unknownField = 1 }")), configHover sampleFonts (B.setCursor False 7 (B.fromText "{ my-uiFont = 1 }")))

  let tags =
        parseTags
          "!_TAG_FILE_FORMAT\t2\t/extended/\n\
          \FooBar\tsrc/A.hs\t/^FooBar/;\"\tt\n\
          \foo\tsrc/B.hs\t1;\"\n\
          \fooBar\tC.hs\t2\n\
          \bar\tD.hs\t3\n\
          \foo\tE.hs\t9\n"
  check "tags deduplicated" 4 (tagCount tags)
  check "tagSource lowercase" [Candidate "FooBar" "A.hs", Candidate "fooBar" "C.hs"] (tagSource tags "foo")
  check "tagSource uppercase" [Candidate "fooBar" "C.hs"] (tagSource tags "fooB")
  check "tagSource miss" [] (tagSource tags "baz")
  tagsDir <- (</> "ned-tags-test") <$> getTemporaryDirectory
  createDirectoryIfMissing True (tagsDir </> "a" </> "b")
  TIO.writeFile (tagsDir </> "tags") "foo\tfoo.c\t1\n"
  findTagsFile (tagsDir </> "a" </> "b") >>= check "findTagsFile walks ancestors" (Just (tagsDir </> "tags"))
  removePathForcibly tagsDir

  -- Language server ----------------------------------------------------------
  exe <- getExecutablePath
  let mockCmd flag =
        map T.unpack (fsServerShell (cfgFiles defaultConfig))
          <> [if os == "mingw32" then "\"" <> exe <> "\" " <> flag else "'" <> exe <> "' " <> flag]
  lspReply <-
    timeout 10000000 . bracket Lsp.newServers Lsp.stopServers $ \servers -> do
      srv <- Lsp.serverFor servers (\_ _ -> pure ()) (mockCmd "--mock-lsp") tmp
      Lsp.hover srv (tmp </> "a.hs") (0, 0)
  check "LSP launches through default shell and answers hover" (Just (Just "mock hover")) lspReply
  stallDone <- newEmptyMVar
  stallServers <- Lsp.newServers
  _ <- forkIO $ do
    _ <- try @SomeException (Lsp.serverFor stallServers (\_ _ -> pure ()) (mockCmd "--mock-lsp-stall") tmp)
    putMVar stallDone ()
  threadDelay 150000
  Lsp.stopServers stallServers
  timeout 3000000 (takeMVar stallDone) >>= check "stopServers interrupts in-flight startup" (Just ())

  -- Hover Markdown links -----------------------------------------------------
  check "parseLocalFileLink parses POSIX source file with #L line" (Just ("/Users/zach/Dev/ned/src/Ned/App.hs", Just 41)) (parseLocalFileLink "file:///Users/zach/Dev/ned/src/Ned/App.hs#L42")
  check "parseLocalFileLink parses Windows drive path with #L range" (Just ("C:/Users/zach/My Dir/Foo.hs", Just 9)) (parseLocalFileLink "file:///C:/Users/zach/My%20Dir/Foo.hs#L10-L15")
  check "parseLocalFileLink leaves local Haddock HTML docs for browser" Nothing (parseLocalFileLink "file:///Users/zach/.cabal/store/doc/html/Data-Text.html#v:pack")
  check "parseLocalFileLink leaves https URLs for browser" Nothing (parseLocalFileLink "https://hackage.haskell.org/package/base/docs/Prelude.html#v:<$>")

  hoverTarget <- (</> "ned-hover-link-target.hs") <$> getTemporaryDirectory
  TIO.writeFile hoverTarget "line1\nline2\nline3\nline4\n"
  hoverBase0 <- newApp defaultConfig {cfgShowFileTree = False}
  let hoverBg = T.unlines ["bg line " <> T.pack (show i) | i <- [1 .. 25 :: Int]]
      hoverBase = hoverBase0 {appEditor = (appEditor hoverBase0) {edBuffer = B.fromText hoverBg}}
      hoverTargetUri =
        "file://"
          <> (if take 1 hoverTarget == "/" then "" else "/")
          <> T.replace "\\" "/" (T.replace " " "%20" (T.pack hoverTarget))
          <> "#L3"
      hoverDoc = parseMarkdown ("```haskell\nfoo :: Int\n```\n\nGo to [SourceLink](" <> hoverTargetUri <> ")")
      hoverStart = hoverBase {appHover = Just (hoverAt hoverBase, TipDoc hoverDoc)}
  hoverRef <- newIORef hoverStart
  hoverCtx <- newPixelContext
  Sim.runSim hoverCtx failures (withInput 900 600) (appView hoverRef) $ do
    mPos <- Sim.onContext (drawnWordPoint "SourceLink")
    case mPos of
      Nothing -> Sim.onContext (\_ -> check "hover link word drawn" True False)
      Just pos -> do
        void (Sim.moveTo (Sim.At pos))
        void (Sim.click (Sim.At pos))
  hoverAfter <- readIORef hoverRef
  check "clicking hover link opens local source file" (Just hoverTarget) (appPath hoverAfter)
  check "clicking hover link jumps to #L3 line" (2, 0) (B.cursorPosition (edBuffer (appEditor hoverAfter)))
  check "clicking hover local link closes hover popup" True (isNothing (appHover hoverAfter))
  removeFile hoverTarget

  -- Physical smooth scrolling ------------------------------------------------
  let stepN n = go n
        where
          go 0 p a = (p, a)
          go k p a = let (p', a') = stepSmoothAxis (1 / 60) smoothScrollTime 100 0.015 0.06 p a in go (k - 1) p' a'
      (p1, a1) = stepSmoothAxis (1 / 60) smoothScrollTime 100 0.015 0.06 0 (SmoothAxis 6 0 True)
      (pEnd, aEnd) = stepN (40 :: Int) p1 a1
      (pZeroDt, aZeroDt) = stepSmoothAxis 0 smoothScrollTime 100 0.015 0.06 0 (SmoothAxis 6 0 True)
  check "smooth axis advances partially on first frame" True (p1 > 0 && p1 < 6 && saMoving a1 && saVel a1 > 0)
  check "smooth axis settles to exact target and stops animating" (6, stillAxis 6) (pEnd, aEnd)
  check "smooth axis lands immediately when dt <= 0" (6, stillAxis 6) (pZeroDt, aZeroDt)

  n <- readIORef failures
  if n == 0
    then putStrLn "ned-test: all passed"
    else putStrLn ("ned-test: " <> show n <> " failed") >> exitFailure

mockLsp :: IO ()
mockLsp = do
  mapM_ (`hSetBinaryMode` True) [stdin, stdout]
  void (try @SomeException loop)
  where
    readMsg = headers Nothing
      where
        headers len = do
          l <- BC.filter (/= '\r') <$> BC.hGetLine stdin
          case BC.break (== ':') l of
            ("", _) -> maybe (headers Nothing) (BS.hGet stdin) len
            (name, rest)
              | BC.map toLower name == "content-length"
              , Just (n, _) <- BC.readInt (BC.dropWhile (== ' ') (BS.drop 1 rest)) ->
                  headers (Just n)
              | otherwise -> headers len
    reply body = do
      BS.hPut stdout (BC.pack ("Content-Length: " <> show (BS.length body) <> "\r\n\r\n") <> body)
      hFlush stdout
    loop = do
      body <- readMsg
      if "\"initialize\"" `BS.isInfixOf` body
        then reply "{\"jsonrpc\":\"2.0\",\"id\":0,\"result\":{}}" >> loop
        else
          if "\"textDocument/hover\"" `BS.isInfixOf` body
            then reply "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"contents\":\"mock hover\"}}" >> loop
            else loop

text :: Buffer -> Text
text = Rope.toText . B.bufRope

widthByLines :: Buffer -> Int
widthByLines b = maximum [B.colToVisual b ln (B.lineLength b ln) | ln <- [0 .. B.lineCount b - 1]]

expect :: (Eq a, Show a) => IORef Int -> String -> a -> a -> IO ()
expect failures name want got =
  unless (want == got) $ do
    modifyIORef' failures (+ 1)
    putStrLn ("FAIL " <> name <> "\n  expected " <> show want <> "\n  got      " <> show got)

drawnWordPoint :: Text -> Context -> IO (Maybe V2)
drawnWordPoint needle ctx = do
  nodes <- nodesOfType NodeDrawing ctx
  ops <- fmap concat . forM nodes $ \(wid, r) -> do
    entry <- lookupCustomDrawing ctx wid
    cdc <- mkCustomDrawContext ctx (ctxFontMetrics ctx) wid
    pure [toList (cdrBuild e cdc r) | Just e <- [entry]]
  let hit = find (\case DrawTextStyled _ _ _ t _ -> t == needle; _ -> False) (concat ops)
      lh = fmLineHeight (ctxFontMetrics ctx)
  pure $ case hit of
    Just (DrawTextStyled tx ty _ _ _) -> Just (V2 (tx + 4) (ty + lh / 2))
    _ -> Nothing

--------------------------------------------------------------------------------
-- Model test
--------------------------------------------------------------------------------

data Model = Model !Text !Int !Int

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
