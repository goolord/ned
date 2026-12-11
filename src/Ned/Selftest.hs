-- | Headless SDL self-test: drives scripted input against 'appView', asserts behavior, and writes screenshots.
module Ned.Selftest (selftest) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (filterM, forM_, unless, void, when)
import Data.Foldable (toList)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import qualified Data.Text as T
import qualified Data.Text.NanoRope.Measured as Rope
import qualified Data.Vector as V
import GHC.Clock (getMonotonicTime)
import NanoUI
import NanoUI.Backend (lineWidthIO, textInputArea, withTheme)
import NanoUI.Backend.Sdl
import NanoUI.Input (buttonsFromList, emptyInput, inputKeysFromList)
import NanoUI.Internal.Context (Context (..))
import NanoUI.Markdown (markdownSource, parseMarkdown)
import NanoUI.Testing (cursorKindIs, needsRedraw, newPixelContext, uiCursorKind)
import NanoUI.Themes (tomorrowNightMinDarkTheme)
import NanoUI.Widgets.PaneGrid (GridAxis (..), GridNode (..))
import Ned.App
import Ned.App.Commands (takeReading)
import Ned.App.State (Bar (..), Doc (..), Tip (..), WindowLayout (..), activeDoc, appDocs, closeDoc, docName, everyEditor, hoverAt, openDirectoryPath, paneDocs, selectDoc)
import Ned.App.Workspace (WorkspaceState (..))
import qualified Ned.Buffer as B
import Ned.Complete (Candidate (..), Completion (..))
import Ned.Config (Config (..), FileSettings (..), Font (..), Project (..), defaultConfig)
import Ned.Editor (Editor (..), cellWidth, defaultFontSize)
import Ned.Editor.Vim (Mode (..), Vim (..), newVim)
import qualified Ned.FileTree as FT
import Ned.Lsp (Diagnostic (..))
import qualified Ned.Picker as P
import Ned.View (appView)
import Ned.Widget (SmoothAxis (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable, listDirectory, makeAbsolute, removeFile)
import System.Exit (exitFailure)
import System.FilePath (equalFilePath, takeDirectory, takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import Text.Printf (printf)

selftest :: FilePath -> Maybe FilePath -> IO ()
selftest dir mfile = do
  createDirectoryIfMissing True dir
  let logFile = dir </> "selftest.log"
  writeFile logFile ""
  try @SomeException (selftestIn dir mfile (\line -> appendFile logFile (line <> "\n") >> putStrLn line)) >>= \case
    Right () -> pure ()
    Left e -> do
      appendFile logFile ("FAILED: " <> show e <> "\n")
      hPutStrLn stderr ("FAILED: " <> show e)
      exitFailure

selftestIn :: FilePath -> Maybe FilePath -> (String -> IO ()) -> IO ()
selftestIn dir mfile say = do
  ctx0 <- newPixelContext >>= (`withTheme` tomorrowNightMinDarkTheme)
  blankApp <- newApp defaultConfig {cfgFiles = (cfgFiles defaultConfig) {fsLanguageServers = []}}
  tLoad0 <- getMonotonicTime
  app0 <- maybe pure (openPath InNewTab Nothing) mfile blankApp {appEditor = (appEditor blankApp) {edVim = Nothing}}
  tLoad1 <- B.lineCount (edBuffer (appEditor app0)) `seq` getMonotonicTime
  say (printf "loaded %d lines in %.1f ms" (B.lineCount (edBuffer (appEditor app0))) ((tLoad1 - tLoad0) * 1000))
  ref <- newIORef app0
  let size = Size 1100 760
  withSdl defaultSdlOptions {sdlWindowSettings = defaultWindowSettings {wsMode = Hidden, wsSize = size, wsResizable = False}, sdlAppVsync = False} ctx0 $ \ctx env -> do
    let base = emptyInput {inputWindowSize = size, inputMousePos = V2 600 400}
        getApp = readIORef ref
        modApp = modifyIORef' ref
        bufNow = edBuffer . appEditor <$> getApp
        text = Rope.toText . B.bufRope <$> bufNow
        selection = B.selectedText <$> bufNow
        vimOn on = modApp (everyEditor (\e -> e {edVim = if on then Just newVim else Nothing}))
        frame inp = void (sdlDrawFrame ctx (appView ref) env inp False)
        idle = frame base >> frame base
        typed t = frame base {inputChars = t} >> idle
        chordWith mods c = frame base {inputKeys = inputKeysFromList [KeyChar c], inputKeysNew = inputKeysFromList [KeyChar c], inputModifiers = mods} >> idle
        chord = chordWith primaryM
        ctrlChord = chordWith ctrlM
        key mods k = frame base {inputKeys = inputKeysFromList [k], inputKeysNew = inputKeysFromList [k], inputModifiers = mods} >> idle
        plain = noModifiers
        primaryM = primaryModifiers
        primaryShiftM = primaryModifiers <> shiftM
        ctrlM = noModifiers {modCtrl = True}
        shiftM = noModifiers {modShift = True}
        ctrlShiftM = noModifiers {modCtrl = True, modShift = True}
        leftButton = buttonsFromList [MouseLeft]
        rightButton = buttonsFromList [MouseRight]
        at x y = base {inputMousePos = V2 x y}
        press n x y = frame (at x y) {inputButtonsHeld = leftButton, inputButtonsPressed = leftButton, inputMouseClicks = n}
        hold x y = frame (at x y) {inputButtonsHeld = leftButton}
        release x y = frame (at x y) {inputButtonsReleased = leftButton} >> idle
        tap x y = do
          frame (at x y) {inputButtonsHeld = leftButton, inputButtonsPressed = leftButton}
          frame (at x y) {inputButtonsReleased = leftButton}
        click x y = tap x y >> idle
        rightClick x y = do
          frame (at x y) {inputButtonsHeld = rightButton, inputButtonsPressed = rightButton}
          frame (at x y) {inputButtonsReleased = rightButton}
        drag x0 y0 x1 y1 = do
          frame (at x0 y0) {inputButtonsHeld = leftButton, inputButtonsPressed = leftButton}
          frame (at x1 y1) {inputButtonsHeld = leftButton}
          frame (at x1 y1) {inputButtonsReleased = leftButton}
        snap name = saveScreenshot env (dir </> name) >>= \ok -> assert ok ("could not write " <> name)
        shot name = frame base >> snap name
        assert ok msg = unless ok (fail ("selftest: " <> msg))
        assertEq what want got = assert (got == want) (what <> ": expected " <> show want <> ", got " <> show got)
        expect what want = text >>= assertEq what want
        waitUntil :: Int -> Int -> String -> IO (Maybe a) -> IO a
        waitUntil delayUs n errMsg check = go n
          where
            go 0 = fail ("selftest: " <> errMsg)
            go k = idle >> check >>= maybe (threadDelay delayUs >> go (k - 1)) pure
        findCursorX x0 x1 y want errMsg = go x0
          where
            go x
              | x > x1 = fail ("selftest: " <> errMsg)
              | otherwise = do
                  let pos = at x y
                  frame pos
                  cursorKindIs ctx pos want >>= \ok -> if ok then pure x else go (x + 1)

    -- Startup, IME, tree toggle, and command palette --------------------------
    idle
    shot "01-open.bmp"
    textInputArea ctx >>= \a -> assert (isJust a) "editor with focus must request text input"

    appTreeShown <$> getApp >>= \s -> assert s "file tree should start shown"
    chord 'b'
    appTreeShown <$> getApp >>= \s -> assert (not s) "Ctrl+B did not hide file tree"

    chordWith primaryShiftM 'p'
    appCommandPalette <$> getApp >>= \p -> assert (isJust p) "command palette shortcut did not open command palette"
    shot "02b-command-palette.bmp"
    typed "toggle file tree"
    key plain KeyEnter
    paletteAfterRun <- getApp
    assert (isNothing (appCommandPalette paletteAfterRun)) "running a command left command palette open"
    assert (appTreeShown paletteAfterRun) "command palette did not run Toggle File Tree"
    chord 'b'
    chordWith primaryShiftM 'p'
    typed "not-a-real-command"
    key plain KeyEnter
    appCommandPalette <$> getApp >>= \p -> assert (isJust p) "Enter closed an empty command-palette search"
    key plain KeyEscape
    escapedPalette <- getApp
    assert (isNothing (appCommandPalette escapedPalette)) "Escape did not close command palette"
    assert (not (appTreeShown escapedPalette)) "closing command palette ran a command"

    -- Monospace cell-width alignment across zoom sizes -----------------------
    forM_ [8, 11, defaultFontSize, 16.5, 20, 33, 48] $ \pt -> do
      (fm, _) <- ctxResolveFont ctx pt WeightNormal FontStyleNormal FontMono
      cellW <- cellWidth (lineWidthIO fm)
      drawn <- lineWidthIO fm (T.replicate 150 "e")
      assert (abs (drawn - 150 * cellW) <= 1) (printf "at size %.1f a run of 150 cells is %.2f wide vs drawn %.2f" pt (150 * cellW) drawn)

    -- Editor editing, selection, scrolling, menus ----------------------------
    case mfile of
      Just _ -> do
        click 20 712
        edScrollY . appEditor <$> getApp >>= \s -> assert (s == 0) ("gutter click on last visible line scrolled to " <> show s)
        t0 <- getMonotonicTime
        forM_ [1 :: Int .. 200] $ \_ -> frame base {inputScroll = V2 0 1}
        t1 <- getMonotonicTime
        say (printf "200 scrolled frames in %.1f ms (%.2f ms a frame)" ((t1 - t0) * 1000) ((t1 - t0) * 5))
        shot "02-scrolled.bmp"
        key primaryM KeyEnd
        shot "03-end.bmp"
        t2 <- getMonotonicTime
        forM_ [1 :: Int .. 200] $ \i -> frame base {inputChars = T.singleton (toEnum (97 + i `rem` 26))}
        t3 <- getMonotonicTime
        say (printf "200 typed frames in %.1f ms (%.2f ms a frame)" ((t3 - t2) * 1000) ((t3 - t2) * 5))
        shot "04-typed.bmp"
      Nothing -> do
        typed "main :: IO ()"
        key plain KeyEnter
        typed "main = do"
        key plain KeyEnter
        key plain KeyTab
        typed "putStrLn \"hello\" -- greet"
        expect "typing" "main :: IO ()\nmain = do\n    putStrLn \"hello\" -- greet"
        key plain KeyEnter
        typed "pure ()"
        expect "auto indent" "main :: IO ()\nmain = do\n    putStrLn \"hello\" -- greet\n    pure ()"
        shot "02-typed.bmp"

        chord 'z'
        expect "undo" "main :: IO ()\nmain = do\n    putStrLn \"hello\" -- greet\n    "
        chord 'y'
        expect "redo" "main :: IO ()\nmain = do\n    putStrLn \"hello\" -- greet\n    pure ()"
        chord 'z'
        chordWith primaryShiftM 'z'
        expect "shift-z redo" "main :: IO ()\nmain = do\n    putStrLn \"hello\" -- greet\n    pure ()"

        key shiftM KeyHome
        typed "x"
        expect "replace selection" "main :: IO ()\nmain = do\n    putStrLn \"hello\" -- greet\n    x"
        key plain KeyBackspace
        key plain KeyBackspace
        expect "backspace through indent" "main :: IO ()\nmain = do\n    putStrLn \"hello\" -- greet\n"

        key plain KeyTab
        typed "ok"
        expect "tab keeps focus" "main :: IO ()\nmain = do\n    putStrLn \"hello\" -- greet\n    ok"

        chord 'c'
        chord 'v'
        expect "line copy and paste" "main :: IO ()\nmain = do\n    putStrLn \"hello\" -- greet\n    ok    ok"
        chord 'z'

        -- Find and go-to-line
        chord 'f'
        typed "main"
        shot "03-find.bmp"
        key plain KeyEnter
        B.cursorPosition <$> bufNow >>= assertEq "find next" (1, 4)
        key plain KeyEscape

        chord 'g'
        click 600 300
        appBarFocus <$> getApp >>= \f -> assert (not f) "clicking editor left focus in go-to-line field"
        click 400 707
        appBarFocus <$> getApp >>= \f -> assert f "clicking go-to-line field did not focus it"
        typed "2"
        key plain KeyEnter
        fst . B.cursorPosition <$> bufNow >>= assertEq "go to line 2" 1

        -- Indent/unindent selection
        chord 'a'
        key plain KeyTab
        expect "indent selection" "    main :: IO ()\n    main = do\n        putStrLn \"hello\" -- greet\n        ok"
        key shiftM KeyTab
        expect "unindent selection" "main :: IO ()\nmain = do\n    putStrLn \"hello\" -- greet\n    ok"
        shot "04-selected.bmp"

        click 300 300
        B.isDirty <$> bufNow >>= \d -> assert d "buffer should be dirty"
        shot "05-clicked.bmp"

        -- Gutter press/drag selection
        press 1 20 55
        selection >>= assertEq "gutter press" "main = do\n"
        hold 20 75 >> frame (at 20 75) {inputButtonsReleased = leftButton}
        length . T.lines <$> selection >>= assertEq "gutter drag line count" 2
        shot "06-gutter.bmp"

        -- Double/triple click and slow leftward drag
        let putY = 73
        press 2 100 putY >> hold 100 putY >> hold 100 putY >> release 100 putY
        selection >>= assertEq "double click" "putStrLn"
        press 2 100 putY >> hold 100 putY >> hold 180 putY >> release 180 putY
        selection >>= assertEq "double click drag" "putStrLn \"hello"
        press 3 100 putY >> hold 100 putY >> hold 100 putY >> release 100 putY
        selection >>= assertEq "triple click" "    putStrLn \"hello\" -- greet\n"

        forM_ [False, True] $ \vim -> do
          vimOn vim
          press 1 142 putY
          forM_ [138, 134 .. 82] (`hold` putY)
          release 78 putY
          selection >>= assertEq ("slow leftward drag" <> if vim then " (vim)" else "") "putStrLn"
        vimOn False

        -- Horizontal scrollbar
        key plain KeyEnd
        key plain KeyEnter
        typed (T.replicate 400 "x")
        key plain KeyHome
        idle
        edScrollX . appEditor <$> getApp >>= assertEq "scrollX after Home" 0
        drag 600 721 1000 721
        idle
        draggedX <- edScrollX . appEditor <$> getApp
        assert (draggedX > 0) ("dragging horizontal thumb left scrollX at " <> show draggedX)
        frame (at 300 400) >> idle
        edScrollX . appEditor <$> getApp >>= assertEq "scrollX after release" draggedX
        snap "06b-sideways.bmp"
        key plain KeyHome >> idle
        edScrollX . appEditor <$> getApp >>= assertEq "Home resets scrollX" 0

        forM_ [1 :: Int .. 40] (const (key plain KeyEnter))
        key shiftM KeyHome
        drag 600 721 1000 721 >> idle
        edScrollX . appEditor <$> getApp >>= \x -> assert (x > 0) ("horizontal bar with off-screen long line dragged to " <> show x)
        key shiftM KeyHome >> idle
        edScrollX . appEditor <$> getApp >>= assertEq "Shift+Home resets scrollX" 0

        -- Region cursor shapes
        let crossing name x y want = do
              frame (at x y) >> frame (at x y)
              uiCursorKind ctx (at x y) >>= assertEq ("cursor " <> name) want
        crossing "on vertical scrollbar" 1094 400 UiCursorDefault
        crossing "on horizontal scrollbar" 600 721 UiCursorDefault
        crossing "on text" 600 400 UiCursorText
        crossing "on gutter" 20 400 UiCursorDefault

        -- Context menu and Select All under Vim keys
        rightClick 300 40
        selection >>= \s -> assert (T.null s) "right click kept selection"
        frame (at 300 40) >> snap "07-context-menu.bmp"
        tap 900 500

        vimOn True
        rightClick 300 40
        frame (at 300 40) >> frame (at 350 218)
        press 1 350 218 >> hold 350 218 >> release 350 218
        whole <- text
        selection >>= assertEq "menu Select All with vim keys" whole
        vimOn False
        click 900 500

        -- Title-bar menu open/toggle and dirty frame request
        _ <- sdlDrawFrame ctx (appView ref) env (at 17 13) {inputButtonsHeld = leftButton, inputButtonsPressed = leftButton} False
        dirty1 <- sdlDrawFrame ctx (appView ref) env (at 17 13) {inputButtonsReleased = leftButton} False
        appOpenMenu <$> getApp >>= assertEq "File menu opened" "File"
        assert dirty1 "opening menu did not request a redraw"
        frame (at 17 13) >> snap "08-menu.bmp"
        click 17 13
        appOpenMenu <$> getApp >>= assertEq "File menu closed" ""
        click 17 13
        appOpenMenu <$> getApp >>= assertEq "File menu reopened" "File"
        click 17 13

    -- File tree --------------------------------------------------------------
    treeDir <- makeAbsolute (dir </> "tree")
    createDirectoryIfMissing True (treeDir </> "sub")
    writeFile (treeDir </> "sub" </> "inner.txt") "inner\n"
    writeFile (treeDir </> "outer.txt") "outer\n"
    modApp (\a -> a {appEditor = (appEditor a) {edBuffer = B.markSaved (edBuffer (appEditor a))}})
    chord 'b'
    modApp (\a -> a {appTree = FT.setRoot treeDir (appTree a)})
    idle
    let treeNow = appTree <$> getApp
        names = map FT.rowName . toList . FT.ftRows <$> treeNow
        expectRows what want = names >>= assertEq what want
    expectRows "initial tree rows" ["sub", "outer.txt"]

    chord 'f'
    click 100 600
    appBarFocus <$> getApp >>= \f -> assert (not f) "clicking tree left focus in find field"
    key plain KeyEscape

    click 100 600
    key plain KeyDown
    key plain KeyRight
    expectRows "folder opened with Right" ["sub", "inner.txt", "outer.txt"]
    shot "09-tree.bmp"
    key plain KeyLeft
    expectRows "folder closed with Left" ["sub", "outer.txt"]

    key plain KeyRight
    key plain KeyDown
    key plain KeyEnter
    idle
    openedPath <- appPath <$> getApp
    assert (maybe False (equalFilePath (treeDir </> "sub" </> "inner.txt")) openedPath) ("Enter in tree opened " <> show openedPath)
    expect "tree opened file contents" "inner\n"
    FT.ftRoot <$> treeNow >>= assertEq "tree root preserved" treeDir
    expectRows "tree after opening file" ["sub", "inner.txt", "outer.txt"]
    appTreeFocus <$> getApp >>= \f -> assert (not f) "opening file left focus in tree"
    let tabNames = map docName . appDocs <$> getApp
    tabNames >>= assertEq "tabs after in-place open" ["inner.txt"]
    typed "x"
    text >>= \t -> assert (t /= "inner\n") "editor did not accept typing after tree open"

    -- Shift+click opens in new tab; plain click focuses existing tab
    frame (at 60 114) {inputModifiers = shiftM, inputButtonsHeld = leftButton, inputButtonsPressed = leftButton}
    frame (at 60 114) {inputModifiers = shiftM, inputButtonsReleased = leftButton}
    idle
    tabNames >>= assertEq "tabs after shift-click" ["inner.txt", "outer.txt"]
    appPending <$> getApp >>= \p -> assert (isNothing p) "shift-click prompted to discard changes"
    click 60 92
    backTo <- appPath <$> getApp
    plainAsked <- appPending <$> getApp
    assert (maybe False (equalFilePath (treeDir </> "sub" </> "inner.txt")) backTo && isNothing plainAsked) ("click on open file brought " <> show backTo)

    -- Pointer hover redraw behavior (tree redraws, editor does not)
    let quiet inp n = do
          frame inp {inputDeltaTime = 0.05}
          busy <- needsRedraw ctx inp inp
          when (busy && n > (0 :: Int)) (quiet inp (n - 1))
        over = base {inputMousePos = V2 60 70}
        away = base {inputMousePos = V2 900 400}
    quiet over 100
    needsRedraw ctx over over {inputMousePos = V2 60 73} >>= \r -> assert r "pointer move over tree asked for no frame"
    quiet away 100
    needsRedraw ctx away away {inputMousePos = V2 903 400} >>= \r -> assert (not r) "pointer move over editor asked for a frame"

    click 60 70
    expectRows "folder closed by click" ["sub", "outer.txt"]

    -- Tree width preserved across hide/show
    was <- findCursorX 40 900 300 UiCursorEwResize "found no divider between tree and editor"
    chord 'b' >> chord 'b' >> idle
    back <- findCursorX 40 900 300 UiCursorEwResize "found no divider after restore"
    assert (back == was) (printf "tree restored at %.0f instead of %.0f" back was)

    -- Tree scrolling
    forM_ [1 :: Int .. 60] $ \i -> writeFile (treeDir </> printf "file-%02d.txt" i) ""
    modApp (\a -> a {appTree = FT.refresh (appTree a)}) >> idle
    frame base {inputMousePos = V2 100 300, inputScroll = V2 0 4} >> idle
    FT.ftScroll <$> treeNow >>= \s -> assert (s > 0) ("wheel left tree scroll at " <> show s)
    shot "10-tree-scrolled.bmp"

    -- Workspace / directory history modal ------------------------------------
    wsAlpha <- makeAbsolute (dir </> "ws-alpha")
    wsBeta <- makeAbsolute (dir </> "ws-beta")
    wsProject <- makeAbsolute (dir </> "ws-project")
    wsMissing <- makeAbsolute (dir </> "ws-missing")
    createDirectoryIfMissing True wsAlpha
    createDirectoryIfMissing True wsBeta
    createDirectoryIfMissing True wsProject
    cfgBeforeWs <- appConfig <$> getApp
    modApp (\a -> a {appConfig = cfgBeforeWs {cfgProjects = [Project "demo-project" wsProject (cfgFiles cfgBeforeWs)]}, appWorkspaceHistory = [wsMissing]})
    getApp >>= openDirectoryPath wsAlpha >>= openDirectoryPath wsBeta >>= openDirectoryPath treeDir >>= writeIORef ref
    idle
    chordWith primaryShiftM 'w'
    appWorkspaceModal <$> getApp >>= \case
      Just st -> assertEq "workspace modal defaults to previous workspace" 1 (wsCursor st)
      Nothing -> fail "selftest: workspace shortcut did not open workspace modal"
    shot "10b-workspace-modal.bmp"
    key plain KeyEnter >> idle
    appWorkspaceModal <$> getApp >>= \m -> assert (isNothing m) "Enter did not close workspace modal"
    FT.ftRoot <$> treeNow >>= \r -> assert (equalFilePath r wsBeta) ("Enter in workspace modal opened " <> show r)
    chordWith primaryShiftM 'w'
    typed "tree" >> idle
    key plain KeyEnter >> idle
    FT.ftRoot <$> treeNow >>= \r -> assert (equalFilePath r treeDir) ("Filtered workspace open landed on " <> show r)
    chordWith primaryShiftM 'w'
    typed "no-matching-workspace-xyz" >> idle
    key plain KeyEnter >> idle
    appWorkspaceModal <$> getApp >>= \m -> assert (isJust m) "Enter closed an empty workspace search"
    key plain KeyEscape >> idle
    appWorkspaceModal <$> getApp >>= \m -> assert (isNothing m) "Escape did not close workspace modal"
    modApp (\a -> a {appConfig = cfgBeforeWs}) >> idle

    -- Fuzzy file picker ------------------------------------------------------
    chord 'p'
    let pickerNow = appPicker <$> getApp
        waitPicker k msg pred' = waitUntil 20000 k msg $
          pickerNow >>= \case
            Just pk | pred' pk -> pure (Just pk)
            Just _ -> pure Nothing
            Nothing -> fail ("selftest: picker closed unexpectedly (" <> msg <> ")")
        settle k = waitPicker k "picker never finished gathering" P.pkDone
        landedOn what name pk = assertEq what (Just name) (P.itemText <$> P.currentItem pk)
    gathered <- settle 200
    assertEq "picker file count" 62 (P.pkTaken gathered)
    shot "11-picker.bmp"

    typed "inner" >> idle
    narrowed <- settle 20
    assertEq "picker query 'inner' hits" 1 (P.hitCount narrowed)
    landedOn "query 'inner'" "sub/inner.txt" narrowed
    shot "12-picker-query.bmp"

    tabsBefore <- length . appDocs <$> getApp
    key plain KeyEnter >> idle
    pickedPath <- appPath <$> getApp
    assert (maybe False (equalFilePath (treeDir </> "sub" </> "inner.txt")) pickedPath) ("picker opened " <> show pickedPath)
    length . appDocs <$> getApp >>= assertEq "reopening existing tab count" tabsBefore
    text >>= \t -> assert (t /= "inner\n") "reopening existing tab lost edits"
    pickerNow >>= \p -> assert (isNothing p) "picking a file left picker open"

    writeFile (treeDir </> "demo.hs") $
      unlines $
        [ "-- | Sample module for preview highlighting."
        , "module Demo (greet) where"
        , ""
        , "greet :: String -> IO ()"
        , "greet name = putStrLn (\"hello, \" <> name <> \"!\")"
        , ""
        , "-- A long comment line to exercise horizontal clipping in the preview pane."
        , "numbers :: [Int]"
        , "numbers = [1 .. 40]"
        ]
          <> concat [["", "line" <> show i <> " :: Int", "line" <> show i <> " = " <> show i] | i <- [1 :: Int .. 20]]
    chord 'p'
    _ <- settle 200
    typed "demo" >> idle
    settle 20 >>= landedOn "query 'demo'" "demo.hs"
    shot "13-picker-preview.bmp"

    -- Zooming while picker is open scales buffer & preview font size live
    sizeBeforeZoom <- edFontSize . appEditor <$> getApp
    chord '=' >> chord '=' >> idle
    sizeAfterZoom <- edFontSize . appEditor <$> getApp
    assert (sizeAfterZoom > sizeBeforeZoom) ("Ctrl+= in picker did not zoom buffer/preview: " <> show (sizeBeforeZoom, sizeAfterZoom))
    shot "13b-picker-zoomed.bmp"
    chord '0' >> idle
    edFontSize . appEditor <$> getApp >>= assertEq "Ctrl+0 in picker reset zoom" sizeBeforeZoom

    ctrlChord 'd' >> idle >> shot "14-picker-scrolled.bmp"
    ctrlChord 'u' >> idle

    listed <- listDirectory treeDir >>= filterM (doesFileExist . (treeDir </>))
    forM_ [1 .. 4 :: Int] (const (key plain KeyBackspace)) >> idle
    cleared <- settle 20
    assertEq "empty query hit count" 63 (P.hitCount cleared)
    landedOn "empty query" (T.pack (listed !! 0)) cleared
    key plain KeyDown >> key plain KeyDown >> ctrlChord 'n'
    settle 20 >>= landedOn "three steps down" (T.pack (listed !! 3))
    ctrlChord 'p'
    settle 20 >>= landedOn "one step back up" (T.pack (listed !! 2))

    thumbX <- findCursorX 400 520 130 UiCursorGrab "found no thumb beside picker rows"
    drag thumbX 130 thumbX 400 >> idle
    dragged <- settle 20
    assert (P.pkScroll dragged > 0) ("dragging picker thumb left scroll at " <> show (P.pkScroll dragged))
    frame (at thumbX 200) >> idle
    settle 20 >>= assertEq "picker scroll after release" (P.pkScroll dragged) . P.pkScroll

    frame base {inputMousePos = V2 300 250}
    frame base {inputMousePos = V2 300 250, inputScroll = V2 0 4} >> idle
    settle 20 >>= \pk -> assert (P.pkScroll pk > 0) ("wheel left picker scroll at " <> show (P.pkScroll pk))
    frame base {inputMousePos = V2 300 250, inputScroll = V2 0 (-40)} >> idle
    settle 20 >>= assertEq "picker scroll back to top" 0 . P.pkScroll

    frame (at 300 185)
    hoveredRow <- pickerNow >>= maybe (fail "selftest: picker closed") (pure . P.pkHovered)
    assert (hoveredRow >= 0) "pointer over picker rows hovered nothing"
    click 300 185 >> idle
    clicked <- appPath <$> getApp
    assert (maybe False (equalFilePath (treeDir </> (listed !! hoveredRow))) clicked) ("clicking picker row " <> show hoveredRow <> " opened " <> show clicked)

    chord 'p' >> void (settle 200)
    typed "outer"
    settle 20 >>= assertEq "query 'outer' hits" 1 . P.hitCount
    clearX <- findCursorX 400 520 28 UiCursorPointer "found no clear button in picker prompt"
    click clearX 28
    emptiedPrompt <- settle 20
    assert (T.null (P.pkTyped emptiedPrompt) && P.hitCount emptiedPrompt == 63) ("clear button left " <> show (P.pkTyped emptiedPrompt))
    typed "in"
    settle 20 >>= assertEq "typing after clear" "in" . P.pkTyped
    key plain KeyEscape >> idle
    pickerNow >>= \p -> assert (isNothing p) "Escape did not close picker"

    -- Live grep --------------------------------------------------------------
    findExecutable "rg" >>= \case
      Nothing -> say "skip: no rg on the PATH, so the live grep is not run"
      Just _ -> do
        key primaryShiftM (KeyChar 'f')
        let answered = waitPicker 200 "grep never answered" (\pk -> P.pkDone pk && P.hitCount pk > 0)
            emptied = waitPicker 200 "unanswered grep never finished" (\pk -> P.pkDone pk && P.hitCount pk == 0)
        typed "PUTSTRLN"
        grepped <- answered
        assertEq "grep 'PUTSTRLN' hits" 1 (P.hitCount grepped)
        assertEq "grep hit line" (Just (Just 4)) (P.itemLine <$> P.currentItem grepped)
        shot "15-grep.bmp"
        typed "X"
        emptied >>= assertEq "unanswered grep hits" 0 . P.hitCount
        shot "16-grep-empty.bmp"
        key plain KeyBackspace
        _ <- answered
        key plain KeyEnter >> idle
        landed <- getApp
        let buf = edBuffer (appEditor landed)
        assert (maybe False (equalFilePath (treeDir </> "demo.hs")) (appPath landed) && B.lineOf buf (B.bufCursor buf) == 4)
          ("grep opened " <> show (appPath landed) <> " at line " <> show (B.lineOf buf (B.bufCursor buf)))

    -- Tabs and tab dragging --------------------------------------------------
    modApp (\a -> selectDoc (docKey (last (appDocs a))) a) >> idle
    let docsNow = appDocs <$> getApp
        frontNow = appDocKey <$> getApp
    before <- docsNow
    chord 'n'
    opened' <- docsNow
    newKey <- frontNow
    assert (length opened' == length before + 1 && docKey (last opened') == newKey) ("Ctrl+N left tabs at " <> show (map docName opened'))
    typed "draft"
    shot "17-tabs.bmp"

    key ctrlM KeyTab
    frontNow >>= \k -> assertEq "Ctrl+Tab wrap" [k] (take 1 (map docKey opened'))
    key ctrlShiftM KeyTab
    frontNow >>= assertEq "Ctrl+Shift+Tab wrap" newKey

    chord 'w'
    appPending <$> getApp >>= \p -> assert (isJust p) "Ctrl+W closed dirty tab without prompting"
    shot "18-close-asked.bmp"
    modApp (\a -> a {appPending = Nothing, appEditor = (appEditor a) {edBuffer = B.markSaved (edBuffer (appEditor a))}}) >> idle
    chord 'w'
    closed' <- docsNow
    front' <- frontNow
    assert (map docKey closed' == map docKey before && front' == docKey (last before)) ("Ctrl+W left tabs at " <> show (map docName closed'))

    chord 'b' >> click 60 57
    frontNow >>= \k -> assertEq "tab click" [k] (take 1 (map docKey before))
    chord 'b' >> idle

    aTabs <- getApp
    let stripped = foldl' (flip closeDoc) aTabs {appPanes = [], appTabDrag = Nothing} (map docKey (appDocs aTabs))
    openPath InFrontTab Nothing (treeDir </> "outer.txt") stripped
      >>= openPath InNewTab Nothing (treeDir </> "inner.txt")
      >>= openPath InNewTab Nothing (treeDir </> "demo.hs")
      >>= writeIORef ref
    idle
    let dragTab x0 x1 y1 = do
          frame (at x0 48) {inputButtonsHeld = leftButton, inputButtonsPressed = leftButton}
          frame (at x1 y1) {inputButtonsHeld = leftButton}
          frame (at x1 y1) {inputButtonsHeld = leftButton, inputButtonsReleased = leftButton}
        paneCount = length . appPanes <$> getApp
    tabNames >>= assertEq "initial drag tabs" ["outer.txt", "inner.txt", "demo.hs"]

    dragTab 300 1000 48 >> idle
    tabNames >>= assertEq "tab reorder" ["inner.txt", "demo.hs", "outer.txt"]
    fmap takeFileName . appPath <$> getApp >>= assertEq "reordered active tab" (Just "outer.txt")

    frame (at 300 48) {inputButtonsHeld = leftButton, inputButtonsPressed = leftButton}
    frame (at 300 300) {inputButtonsHeld = leftButton}
    snap "21-tab-drag.bmp"
    frame (at 300 300) {inputButtonsHeld = leftButton, inputButtonsReleased = leftButton}
    idle
    paneCount >>= assertEq "split pane count" 1
    fmap takeFileName . appPath <$> getApp >>= assertEq "split active tab" (Just "inner.txt")
    shot "22-split.bmp"

    dragTab 730 400 300 >> idle
    movedPanes <- paneCount
    movedFront <- docName . activeDoc <$> getApp
    movedBeside <- getApp >>= \a -> case appPanes a of
      [p] -> pure (map docName (paneDocs p))
      other -> fail ("selftest: expected 1 other pane, got " <> show (length other))
    assert (movedPanes == 1 && movedFront == "demo.hs" && movedBeside == ["outer.txt"]) ("moved tab state: " <> show (movedFront, movedBeside))
    shot "23-moved.bmp"

    click 772 50 >> idle
    paneCount >>= assertEq "pane closed count" 0
    tabNames >>= assertEq "tabs after closing pane" ["inner.txt", "demo.hs"]
    shot "24-pane-closed.bmp"

    -- Completion and tags ----------------------------------------------------
    chord 'n'
    let menuNow = fmap (V.toList . cmShown) . edCompletion . appEditor <$> getApp
        tabsNow = length . appDocs <$> getApp
    tabsWere <- tabsNow
    typed "football foobar greeting" >> key plain KeyEnter >> typed "fo" >> key plain KeyTab
    expect "Tab completion" "football foobar greeting\nfootball"
    shot "18b-complete.bmp"
    ctrlChord 'n'
    expect "Ctrl+N step completion" "football foobar greeting\nfoobar"
    tabsNow >>= assertEq "Ctrl+N did not open tab" tabsWere
    key plain KeyEnter
    expect "Enter accepts completion" "football foobar greeting\nfoobar"
    menuNow >>= \m -> assert (isNothing m) "Enter left completion menu open"
    typed " gre" >> key plain KeyTab
    menuNow >>= assertEq "cross-tab completion candidates" (Just [Candidate "greeting" "", Candidate "greet" "demo.hs"])
    shot "18c-complete-sources.bmp"
    ctrlChord 'e'
    expect "Ctrl+E cancels completion" "football foobar greeting\nfoobar gre"
    menuNow >>= \m -> assert (isNothing m) "Ctrl+E left completion menu open"

    treeRoot <- FT.ftRoot . appTree <$> getApp
    assert (equalFilePath treeRoot treeDir) ("tree root is " <> treeRoot <> ", expected " <> treeDir)
    writeFile (dir </> "tags") "!_TAG_FILE_SORTED\t1\t//\nzebraStripes\tzebra.c\t/^int zebraStripes;$/;\"\tv\n"
    forM_ [1 :: Int .. 25] (\_ -> idle >> threadDelay 100000)
    typed " zeb" >> key plain KeyTab
    expect "tags completion" "football foobar greeting\nfoobar gre zebraStripes"
    removeFile (dir </> "tags")

    -- Vim completion and insert/normal chords
    vimOn True >> idle
    typed "Sfoo" >> key plain KeyTab
    expect "Vim Tab completion" "football foobar greeting\nfootball"
    key plain KeyEscape
    menuNow >>= \m -> assert (isNothing m) "Escape left completion menu open"
    fmap vimMode . edVim . appEditor <$> getApp >>= assertEq "Vim mode after Escape" (Just Normal)

    typed "Sfoo" >> ctrlChord 'n'
    expect "Vim Ctrl+N completion" "football foobar greeting\nfootball"
    ctrlChord 'n'
    expect "Vim Ctrl+N step" "football foobar greeting\nfoobar"
    ctrlChord 'p'
    expect "Vim Ctrl+P step" "football foobar greeting\nfootball"
    key plain KeyEnter >> typed " zebra" >> ctrlChord 'w'
    expect "Vim Ctrl+W delete word" "football foobar greeting\nfootball "
    key plain KeyEscape >> ctrlChord 'p'
    (\b -> B.lineOf b (B.bufCursor b)) <$> bufNow >>= assertEq "Vim Ctrl+P line up" 0
    ctrlChord 'w'
    (,) <$> tabsNow <*> (isJust . appPicker <$> getApp) >>= assertEq "Vim chords did not leak" (tabsWere, False)
    vimOn False

    -- Vim editing, tree navigation, search, Ex commands ----------------------
    chord 'n' >> vimOn True >> idle
    let vimNow = fmap vimMode . edVim . appEditor <$> getApp
        caretNow = B.bufCursor <$> bufNow
    typed "ihello world"
    expect "Vim insert" "hello world"
    key plain KeyEscape
    (,) <$> vimNow <*> caretNow >>= assertEq "Vim Escape step-back" (Just Normal, 10)
    typed "0dw"
    expect "Vim dw" "world"

    ctrlChord 'h'
    treeHas <- appTreeFocus <$> getApp
    textInputArea ctx >>= \a -> assert (isJust a) "tree with Vim focus must request text input"
    modApp (\a -> a {appTree = FT.collapseAll (appTree a)})
    let expectSelected what want = fmap takeFileName . FT.ftSelected <$> treeNow >>= assertEq ("tree vim " <> what) (Just want)
        expectFirstRows what want = take (length want) <$> names >>= assertEq what want
    typed "G" >> expectSelected "G" "outer.txt"
    typed "gg" >> expectSelected "gg" "sub"
    typed "l" >> expectFirstRows "tree vim l" ["sub", "inner.txt", "file-01.txt"]
    typed "2j" >> expectSelected "2j" "file-01.txt"
    typed "k" >> expectSelected "k" "inner.txt"
    typed "hh" >> expectFirstRows "tree vim hh" ["sub", "file-01.txt"] >> expectSelected "hh" "sub"
    typed "-"
    FT.ftRoot <$> treeNow >>= \r -> assert (equalFilePath r (takeDirectory treeDir)) ("tree '-' moved root to " <> show r)
    expectSelected "-" "tree"
    modApp (\a -> a {appTree = FT.setRoot treeDir (appTree a)}) >> idle

    let expectPickerUp what = pickerNow >>= \case
          Just pk | T.null (P.pkTyped pk) -> pure ()
          Just pk -> fail ("selftest: leader leaked keys into " <> what <> ": " <> show (P.pkTyped pk))
          Nothing -> fail ("selftest: " <> what <> " did not open")
    typed " ff" >> idle >> expectPickerUp "finder from tree" >> key plain KeyEscape
    typed " fg" >> idle >> expectPickerUp "grep from tree" >> key plain KeyEscape
    typed " fw" >> idle
    appWorkspaceModal <$> getApp >>= \m -> assert (isJust m) "SPC f w from tree did not open workspace modal"
    key plain KeyEscape >> idle
    appWorkspaceModal <$> getApp >>= \m -> assert (isNothing m) "Escape did not close workspace modal after SPC f w"
    typed " d" >> idle
    appTreeShown <$> getApp >>= \s -> assert (not s) "SPC d did not hide tree"
    chord 'b'
    appTreeShown <$> getApp >>= \s -> assert s "tree toggle did not restore tree"
    ctrlChord 'l'
    textHas <- not . appTreeFocus <$> getApp
    assert (treeHas && textHas) "Ctrl+H / Ctrl+L did not switch focus"
    shot "19-vim.bmp"
    typed " ff" >> idle >> expectPickerUp "finder from editor" >> key plain KeyEscape

    let expectFind what want = (\a -> (B.bufCursor (edBuffer (appEditor a)), appBar a == BarFind, appBarFocus a)) <$> getApp >>= assertEq what want
    typed "Sfoo foobar foo" >> key plain KeyEscape
    typed "0*" >> idle >> expectFind "* next whole word" (11, True, False)
    typed "n" >> idle >> expectFind "n wrap" (0, True, False)
    typed "/" >> idle >> expectFind "/ focuses find bar" (0, True, True)
    key plain KeyEnter >> expectFind "Enter substring match" (4, True, False)
    typed "n" >> idle >> expectFind "n after Enter" (11, True, False)
    typed "N" >> idle >> expectFind "N after Enter" (4, True, False)
    shot "20-vim-search.bmp"
    typed ":noh" >> key plain KeyEnter >> expectFind ":noh closes bar" (4, False, False)

    let command t = typed (":" <> t) >> key plain KeyEnter
    exFile <- makeAbsolute (dir </> "ex.txt")
    writeFile exFile "from disk\nand disk\n"
    tabsAtCommand <- tabsNow
    command "tabnew"
    tabsNow >>= assertEq ":tabnew count" (tabsAtCommand + 1)
    typed "ichanged" >> key plain KeyEscape
    command "enew"
    appPending <$> getApp >>= \p -> assert (isJust p) ":enew did not prompt"
    modApp (\a -> a {appPending = Nothing})
    command "enew!" >> expect ":enew!" ""
    command ("e " <> T.pack exFile) >> expect ":e" "from disk\nand disk\n"
    appPath <$> getApp >>= \p -> assert (fmap (equalFilePath exFile) p == Just True) (":e path was " <> show p)
    command "%s/disk/memory/" >> expect ":%s" "from memory\nand memory\n"
    command "e!" >> expect ":e!" "from disk\nand disk\n"
    command "q"
    tabsNow >>= assertEq ":q count" tabsAtCommand
    removeFile exFile
    vimOn False

    -- Markdown live preview --------------------------------------------------
    plainFile <- makeAbsolute (dir </> "preview.txt")
    writeFile plainFile "plain text\n"
    getApp >>= openPath InNewTab Nothing plainFile >>= writeIORef ref >> idle
    chordWith primaryShiftM 'm'
    appMarkdownPreview <$> getApp >>= \s -> assert (not s) "Markdown preview opened for non-Markdown file"
    modApp (\a -> closeDoc (appDocKey a) a)
    removeFile plainFile

    previewFile <- makeAbsolute (dir </> "preview.md")
    writeFile previewFile "# Live preview\n\nRendered before editing.\n\nSee [the reference](https://example.com) here.\n"
    modApp (\a -> a {appMarkdownPreview = False, appMarkdownCache = Map.empty})
    getApp >>= openPath InNewTab Nothing previewFile >>= writeIORef ref >> idle
    chordWith primaryShiftM 'm'
    appMarkdownPreview <$> getApp >>= \s -> assert s "Markdown preview shortcut did not open Markdown preview"
    previewPanes <- filter (any (isJust . docMarkdownPreviewOf) . paneDocs) . appPanes <$> getApp
    assertEq "Markdown preview panes" 1 (length previewPanes)
    openedPreview <- getApp
    let sourceKey = appDocKey openedPreview
    case [docKey doc | doc <- appDocs openedPreview, isJust (docMarkdownPreviewOf doc)] of
      [previewKey] -> do
        modApp (selectDoc previewKey)
        selectedPreview <- getApp
        assert (appMarkdownPreviewOf selectedPreview == Just sourceKey && appPath selectedPreview == Just previewFile)
          "selecting Preview tab did not retain Markdown source"
        modApp (selectDoc sourceKey) >> idle
      other -> fail ("selftest: expected one Preview tab, got " <> show other)

    chordWith primaryShiftM 'p' >> typed "move preview into source tabs" >> key plain KeyEnter
    mergedByCommand <- getApp
    let previewsAfterCommand = filter (isJust . docMarkdownPreviewOf) (appDocs mergedByCommand)
    assert (null (appPanes mergedByCommand) && length previewsAfterCommand == 1)
      ("merge preview command left " <> show (length (appPanes mergedByCommand)) <> " panes and " <> show (length previewsAfterCommand) <> " previews")
    modApp (selectDoc sourceKey) >> idle

    plainTab <- makeAbsolute (dir </> "preview.txt")
    writeFile plainTab "plain text\n"
    getApp >>= openPath InNewTab Nothing plainTab >>= writeIORef ref >> idle
    chordWith primaryShiftM 'm'
    appMarkdownPreview <$> getApp >>= \s -> assert (not s) "Markdown preview shortcut did not hide preview outside Markdown"
    modApp (\a -> closeDoc (appDocKey a) a)
    removeFile plainTab
    appMarkdownPreview <$> getApp >>= \s -> assert s "returning to Markdown source hid preview"
    click 95 13
    appOpenMenu <$> getApp >>= assertEq "View menu open" "View"
    shot "19d-markdown-menu.bmp"
    click 145 80
    appMarkdownPreview <$> getApp >>= \s -> assert (not s) "View menu did not hide Markdown preview"
    chordWith primaryShiftM 'm'
    shot "19d-markdown-preview.bmp"
    modApp (\a -> let ed = appEditor a in a {appEditor = ed {edBuffer = B.moveDocEnd False (edBuffer ed)}})
    typed " edited"
    preview <- getApp
    let expectedPreview = Rope.toText (B.bufRope (edBuffer (appEditor preview)))
    case Map.lookup (appDocKey preview) (appMarkdownCache preview) of
      Just (version, source, doc)
        | appMarkdownPreview preview
        , version == B.bufVersion (edBuffer (appEditor preview))
        , source == expectedPreview
        , markdownSource doc == expectedPreview -> pure ()
      _ -> fail "selftest: live Markdown preview did not follow edited buffer"
    shot "19e-markdown-preview-edited.bmp"

    dragTab 725 400 48 >> idle
    merged <- getApp
    assert (null (appPanes merged) && length (filter (isJust . docMarkdownPreviewOf) (appDocs merged)) == 1)
      ("dragging preview into source strip left " <> show (length (appPanes merged)) <> " panes")
    chordWith primaryShiftM 'm'
    appMarkdownPreview <$> getApp >>= \s -> assert (not s) "Markdown preview shortcut did not hide preview"
    Map.null . appMarkdownCache <$> getApp >>= \e -> assert e "hiding preview did not clear cache"
    modApp (\a -> closeDoc (appDocKey a) a)
    removeFile previewFile

    -- Hover and diagnostic popups --------------------------------------------
    modApp $ \a ->
      a {appHover = Just (hoverAt a, TipDoc (parseMarkdown "```haskell\ngreeting :: Text -> IO ()\n```\n\nSays hello, `greeting \"you\"`.\n\n```\nmain = greeting \"world\" -- plain text\n```"))}
    idle >> shot "19b-hover.bmp"
    modApp (\a -> a {appHover = Nothing})

    modApp $ \a ->
      a
        { appHover =
            Just
              ( hoverAt a
              , TipDiagnostics
                  [ Diagnostic (0, 0) (0, 4) 1 "\8226 Couldn't match expected type \8216Int\8217 with actual type \8216Text\8217\n\8226 In the first argument of \8216show\8217\n  |\n3 | main = print (show greeting)\n  |                     ^^^^^^^^"
                  , Diagnostic (0, 0) (0, 4) 2 "Defined but not used: \8216greeting\8217"
                  ]
              )
        }
    idle >> shot "19c-diagnostic.bmp"
    modApp (\a -> a {appHover = Nothing})

    -- Live config reload -----------------------------------------------------
    let cfgFile = dir </> "config.dhall"
        awaitReading n = void $ waitUntil 100000 30 ("settings not reloaded " <> show n <> " times") $
          appConfigSeen <$> getApp >>= \seen -> pure (if seen >= n then Just () else Nothing)
    writeFile cfgFile "{=}"
    modApp (\a -> everyEditor (\e -> e {edShowWhitespace = True}) a {appConfigPath = Just cfgFile}) >> idle
    threadDelay 700000
    writeFile cfgFile "{ bufferFontSize = 20.0, showIndentation = False }"
    awaitReading 1
    (\a -> (edFontSize (appEditor a), edShowWhitespace (appEditor a))) <$> getApp >>= assertEq "reloaded config" (20, False)
    shot "20-reloaded.bmp"
    say "  a settings error follows, on purpose:"
    writeFile cfgFile "{ bufferFontSize = 30 }"
    awaitReading 2
    edFontSize . appEditor <$> getApp >>= assertEq "invalid config kept previous font size" 20
    treeRootBeforeCfg <- FT.ftRoot . appTree <$> getApp
    chordWith primaryShiftM 'p' >> typed "open settings file" >> key plain KeyEnter >> idle
    openedCfgPath <- appPath <$> getApp
    assert (maybe False (equalFilePath cfgFile) openedCfgPath) ("Open Settings File opened " <> show openedCfgPath)
    FT.ftRoot . appTree <$> getApp >>= \r -> assert (equalFilePath r treeRootBeforeCfg) "Open Settings File changed file tree root"

    -- Built-in config.dhall font/field completion and K hover ----------------
    modApp (\a -> a {appEditor = (appEditor a) {edBuffer = B.setCursor False 17 (B.fromText "{ uiFont = Some \"\"\n, bufferFont = Some \"mono\"\n, languageServers = [ { language = \"\", command = \"\" } ]\n}\n")}}) >> idle
    key plain KeyTab >> idle
    edCompletion . appEditor <$> getApp >>= \case
      Just cm -> assert (maybe False ((== "font") . candNote) (cmShown cm V.!? 0)) "Tab inside uiFont quotes did not list installed fonts"
      Nothing -> do
        line0 <- flip B.lineText 0 . edBuffer . appEditor <$> getApp
        assert ("Some \"Inter\"" `T.isInfixOf` line0) "Tab inside uiFont quotes neither opened font menu nor inserted Inter"
    shot "20b-config-font-complete.bmp"
    ctrlChord 'e' >> idle

    -- Substring font completion inside bufferFont = Some "mono|"
    modApp (\a -> let b = edBuffer (appEditor a) in a {appEditor = (appEditor a) {edBuffer = B.setCursor False (B.lineStart b 1 + 25) b}}) >> idle
    key plain KeyTab >> idle
    shot "20c-config-mono-complete.bmp"
    key plain KeyEnter >> idle

    -- Vim K hover on uiFont in config.dhall (no external LSP required)
    vimOn True >> idle
    modApp (\a -> let b = edBuffer (appEditor a) in a {appEditor = (appEditor a) {edBuffer = B.setCursor False 4 b}}) >> idle
    typed "K" >> idle
    appHover <$> getApp >>= \h -> assert (isJust h) "K on uiFont in config.dhall did not open built-in hover"
    shot "20d-config-hover.bmp"
    modApp (\a -> a {appHover = Nothing})
    vimOn False >> idle

    modApp (\a -> a {appEditor = (appEditor a) {edBuffer = B.markSaved (edBuffer (appEditor a))}})
    modApp (\a -> closeDoc (appDocKey a) a)
    chord ',' >> idle
    appPath <$> getApp >>= \p -> assert (maybe False (equalFilePath cfgFile) p) ("Ctrl+, opened " <> show p)
    modApp (\a -> closeDoc (appDocKey a) a)
    modApp (\a -> a {appConfigPath = Nothing}) >> idle

    -- Outer pane grid drag & layout persistence ------------------------------
    drag 60 55 800 400 >> idle
    layoutOuterGrid . appLayout <$> getApp >>= \case
      Just (Split _ AxisV _ (Pane 2) (Pane 1)) -> pure ()
      other -> fail ("selftest: dragging tree to right side left outer grid at " <> show other)

    -- Single-pass resize settling (no multi-frame dirty cascade) -------------
    let assertResizeSettles tag = do
          _ <- sdlDrawFrame ctx (appView ref) env base False
          forM_ [Size 1040 720, Size 1180 800, Size 960 680, size] $ \sz -> do
            dirty <- sdlDrawFrame ctx (appView ref) env base {inputWindowSize = sz} False
            assert (not dirty) (tag <> " resize to " <> show sz <> " left context dirty (multi-pass lag)")
    treeWBefore <- layoutTreeWidth . appLayout <$> getApp
    assertResizeSettles "tree right"
    layoutTreeWidth . appLayout <$> getApp >>= assertEq "tree width preserved across resize" treeWBefore
    chord 'f' >> typed "demo"
    assertResizeSettles "find bar open"
    key plain KeyEscape
    chord 'b'
    assertResizeSettles "tree hidden"
    chord 'b'

    -- Resize benchmark -------------------------------------------------------
    let resizeRun name ui = do
          t0 <- getMonotonicTime
          forM_ [1 :: Int .. 100] $ \i -> do
            (ctx', inp') <- syncDisplay ctx env base
            when (i == 100) (say ("  window is now " <> show (inputWindowSize inp')))
            void (sdlDrawFrame ctx' (ui >> resizeWindow (Size (1500 + 8 * fromIntegral i) (900 + 4 * fromIntegral i))) env inp' True)
          t1 <- getMonotonicTime
          say (printf "100 resized frames, %s: %.1f ms (%.2f ms a frame)" (name :: String) ((t1 - t0) * 1000) ((t1 - t0) * 10))
    resizeRun "editor" (appView ref)
    resizeRun "one label" (label "resize")

    -- Trackpad-only smooth editor scrolling with non-zero dt -----------------
    let longDoc = T.unlines ["smooth line " <> T.pack (show i) | i <- [1 .. 150 :: Int]]
        resetScrollDoc =
          modApp (\a -> a {appEditor = (appEditor a) {edBuffer = B.fromText longDoc, edScrollY = 0, edSmoothY = SmoothAxis 0 0 False}}) >> idle
        dtBase = base {inputDeltaTime = 1 / 60, inputMousePos = V2 400 400}
        scrollFrame src phase s =
          void (sdlDrawFrame ctx (appView ref) env dtBase {inputScroll = s, inputScrollSource = src, inputScrollPhase = phase} False)
    -- Mouse wheel always scrolls instantly without starting a spring glide.
    resetScrollDoc
    scrollFrame ScrollMouse ScrollPhaseNone (V2 0 2)
    edMouse <- appEditor <$> getApp
    assert (not (saMoving (edSmoothY edMouse)) && abs (edScrollY edMouse - 6) < 0.01)
      ("mouse wheel notch should scroll instantly to 6, got " <> show (edScrollY edMouse, edSmoothY edMouse))
    -- Unphased trackpad scrolls smoothly and settles to exact target.
    resetScrollDoc
    scrollFrame ScrollTrackpad ScrollPhaseNone (V2 0 2)
    edMid <- appEditor <$> getApp
    assert (edScrollY edMid > 0 && edScrollY edMid < 6 && saMoving (edSmoothY edMid))
      ("unphased trackpad expected partial glide, got " <> show (edScrollY edMid, edSmoothY edMid))
    forM_ [1 :: Int .. 45] (\_ -> scrollFrame ScrollMouse ScrollPhaseNone (V2 0 0))
    edSettled <- appEditor <$> getApp
    assert (not (saMoving (edSmoothY edSettled)) && abs (edScrollY edSettled - 6) < 0.01)
      ("trackpad smooth scroll did not settle to 6: " <> show (edScrollY edSettled, edSmoothY edSettled))
    -- Platform-phased trackpad (e.g. macOS native momentum) applies 1:1 directly.
    scrollFrame ScrollTrackpad ScrollPhaseMomentum (V2 0 0.25)
    edPhased <- appEditor <$> getApp
    assert (not (saMoving (edSmoothY edPhased)) && abs (edScrollY edPhased - 6.75) < 0.01)
      ("phased trackpad delta did not apply directly: " <> show (edScrollY edPhased, edSmoothY edPhased))
    -- Mouse wheel mid-glide cancels trackpad glide immediately.
    resetScrollDoc
    scrollFrame ScrollTrackpad ScrollPhaseNone (V2 0 2)
    edMid2 <- appEditor <$> getApp
    assert (saMoving (edSmoothY edMid2)) "expected active trackpad glide before mouse cancel"
    scrollFrame ScrollMouse ScrollPhaseNone (V2 0 1)
    edCanceled <- appEditor <$> getApp
    assert (not (saMoving (edSmoothY edCanceled)) && abs (edScrollY edCanceled - (edScrollY edMid2 + 3)) < 0.01)
      ("mouse wheel mid-glide did not cancel immediately: " <> show (edScrollY edMid2, edScrollY edCanceled, edSmoothY edCanceled))
    -- Keyboard page jump is instant and cancels any active trackpad glide.
    resetScrollDoc
    scrollFrame ScrollTrackpad ScrollPhaseNone (V2 0 2)
    void (sdlDrawFrame ctx (appView ref) env dtBase {inputKeys = inputKeysFromList [KeyPageDown]} False)
    edKeyJump <- appEditor <$> getApp
    assert (not (saMoving (edSmoothY edKeyJump)))
      ("keyboard jump left smooth scroll moving: " <> show (edScrollY edKeyJump, edSmoothY edKeyJump))

    -- Live reload of uiFontSize and bufferFont (no restart needed) -----------
    cfgNow <- appConfig <$> getApp
    let liveCfg = cfgNow {cfgUiFontSize = 20, cfgBufferFont = Just (FontFamily "Inter")}
    void (sdlDrawFrame ctx (takeReading ref (Right (liveCfg, Nothing)) >> appView ref) env base False)
    appStatus <$> getApp >>= assertEq "live font reload status has no restart warning" "Settings reloaded"
    (ctxLive, inpLive) <- syncDisplay ctx env base
    assert (abs (ctxFontSize ctxLive - 20) < 0.01) ("live uiFontSize reload left ctxFontSize at " <> show (ctxFontSize ctxLive))
    void (sdlDrawFrame ctxLive (appView ref) env inpLive True)
    void (sdlDrawFrame ctxLive (takeReading ref (Right (cfgNow, Nothing)) >> appView ref) env base False)
    (ctxRestored, inpRestored) <- syncDisplay ctxLive env base
    assert (abs (ctxFontSize ctxRestored - cfgUiFontSize cfgNow) < 0.01) ("restoring uiFontSize left ctxFontSize at " <> show (ctxFontSize ctxRestored))
    void (sdlDrawFrame ctxRestored (appView ref) env inpRestored True)

    say "ned selftest: ok"
