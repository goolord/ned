-- | Imperative application commands invoked by menus, shortcuts, palette, and Vim requests.
module Ned.App.Commands
  ( -- * State access
    readApp
  , modifyApp
  , setStatus
  , onEditor
  , onBuffer
  , onBufferIO
  , selectAllText
  , onTree

    -- * Files and tabs
  , newFile
  , newFileIn
  , landHeldTabUi
  , openDialog
  , openDirectoryDialog
  , openFile
  , openSettingsFile
  , openDirectory
  , openHere
  , removeWorkspaceHistory
  , closeTab
  , showTab
  , stepTab
  , runPending
  , guarded
  , pendingQuestion
  , save
  , saveTo
  , savePicked

    -- * Shortcuts
  , onMac
  , chordNew
  , chordOpen
  , chordOpenDir
  , chordOpenWorkspace
  , chordFindFile
  , chordSave
  , chordSaveAs
  , chordQuit
  , chordCloseTab
  , chordNextTab
  , chordPrevTab
  , chordUndo
  , chordRedo
  , chordCut
  , chordCopy
  , chordPaste
  , chordSelectAll
  , chordFind
  , chordGrep
  , chordGoto
  , chordTree
  , chordCommandPalette
  , chordSettings
  , chordMarkdownPreview
  , chordZoomIn
  , chordZoomOut
  , chordZoomReset
  , chordDefinition
  , vimChords
  , completionChords

    -- * Bars, toggles, and overlays
  , openBar
  , closeBar
  , findMatch
  , findPast
  , confirmFind
  , zoom
  , resetZoom
  , toggleWhitespace
  , toggleVimKeys
  , toggleTabs
  , toggleEol

    -- * Config and views
  , takeReading
  , fontFor
  , ensureFontFamilies
  , toggleTree
  , openCommandPalette
  , openWorkspaceModal
  , toggleMarkdownPreview
  , moveMarkdownPreviewIntoTabs
  , PaletteCommand (..)
  , commandPaletteCommands
  , openPicker
  , focusToward

    -- * Language servers
  , gotoDefinition
  , showHover
  , jumpDiagnostic
  , syncServer
  , takeAnswers

    -- * Vim
  , runVimRequests
  , queueVimRequest
  ) where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, catch, displayException, evaluate, try)
import Control.Monad (foldM, unless, void, when)
import Data.Foldable (for_)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', readIORef, writeIORef)
import Data.List (find, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.NanoRope.Measured as Rope
import Data.Word (Word64)
import NanoUI
import NanoUI.Backend.Sdl
import NanoUI.Markdown (parseMarkdown)
import qualified NanoUI.Shortcut as K
import Ned.App.State
import Ned.App.Workspace (buildWorkspaceEntries, initialWorkspaceState, saveWorkspaceHistory)
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import Ned.Complete.Config (configHover, isConfigFile, prepareFontList)
import Ned.Config (Config (..), FileSettings (..), Font (..), Project (..), Reading, configPath, settingsFor)
import Ned.Editor
import qualified Ned.Editor.Vim as V
import Ned.File
import Ned.FileTree (FileTree)
import qualified Ned.FileTree as FT
import Ned.Highlight (langName, languageFor)
import qualified Ned.Lsp as Lsp
import qualified Ned.Picker as P
import Ned.Text (showT)
import System.Directory (doesDirectoryExist, getHomeDirectory, makeAbsolute)
import System.Exit (exitSuccess)
import System.FilePath (addTrailingPathSeparator, takeDirectory, takeFileName, (</>))
import System.IO (hPutStrLn, stderr)

--------------------------------------------------------------------------------
-- State access
--------------------------------------------------------------------------------

readApp :: IORef App -> NanoUI App
readApp = liftIO . readIORef

modifyApp :: IORef App -> (App -> App) -> NanoUI ()
modifyApp ref change = liftIO $ modifyIORef' ref (syncPreview . change)
  where
    syncPreview app = case appMarkdownPreviewOf app of
      Nothing -> app
      Just sourceKey ->
        mapOtherDocs
          (\d -> if docKey d == sourceKey then d {docEditor = appEditor app, docPath = appPath app, docFormat = appFormat app} else d)
          app

setStatus :: IORef App -> Text -> NanoUI ()
setStatus ref msg = modifyApp ref (\a -> a {appStatus = msg})

onEditor :: IORef App -> (Editor -> Editor) -> NanoUI ()
onEditor ref f = modifyApp ref (\a -> a {appEditor = f (appEditor a)})

onBuffer :: IORef App -> (Buffer -> Buffer) -> NanoUI ()
onBuffer ref f = onEditor ref (\ed -> revealCaret ed {edBuffer = f (edBuffer ed)})

selectAllText :: IORef App -> NanoUI ()
selectAllText ref = onEditor ref $ \ed ->
  let b = B.selectAll (edBuffer ed)
   in revealCaret $ case edVim ed of
        Just v -> let (v', b') = V.vimSettle True v b in ed {edVim = Just v', edBuffer = b'}
        Nothing -> ed {edBuffer = b}

onBufferIO :: IORef App -> (Buffer -> NanoUI Buffer) -> NanoUI ()
onBufferIO ref f = readApp ref >>= f . edBuffer . appEditor >>= onBuffer ref . const

onTree :: IORef App -> (FileTree -> FileTree) -> NanoUI ()
onTree ref f = modifyApp ref (\a -> a {appTree = f (appTree a)})

--------------------------------------------------------------------------------
-- Files and tabs
--------------------------------------------------------------------------------

newFile :: IORef App -> NanoUI ()
newFile ref = modifyApp ref (\a -> (newDoc a) {appStatus = "New file"})

newFileIn :: IORef App -> Word64 -> NanoUI ()
newFileIn ref pid = modifyApp ref (focusPane pid) >> newFile ref

landHeldTabUi :: IORef App -> Maybe SplitDrop -> NanoUI ()
landHeldTabUi ref target = do
  a <- readApp ref
  case appTabDrag a of
    Just d | htPhase d == DragReleased -> modifyApp ref $ \a0 -> case (htDrop d, target) of
      (Nothing, Just sd) -> let (newPid, a1) = splitEditorPane (sdPane sd) (sdAxis sd) (sdOnA sd) a0 in landHeldTab (Just newPid) a1
      _ -> landHeldTab Nothing a0
    _ -> pure ()

openDialog :: IORef App -> NanoUI ()
openDialog ref = do
  a <- readApp ref
  dlg <- askOpenFileDialog defaultFileDialogOptions {dialogDefaultLocation = takeDirectory <$> appPath a}
  modifyApp ref (\a' -> a' {appOpenDlg = Just dlg})

openDirectoryDialog :: IORef App -> NanoUI ()
openDirectoryDialog ref = do
  a <- readApp ref
  dlg <- askOpenFolderDialog defaultFileDialogOptions {dialogDefaultLocation = Just (addTrailingPathSeparator (FT.ftRoot (appTree a)))}
  modifyApp ref (\a' -> a' {appOpenDirDlg = Just dlg})

openFile :: IORef App -> Maybe Int -> FilePath -> NanoUI ()
openFile ref = openIn ref InNewTab

openSettingsFile :: IORef App -> NanoUI ()
openSettingsFile ref = liftIO $ do
  app <- readIORef ref
  path <- maybe configPath pure (appConfigPath app)
  openSettingsFilePath path app >>= writeIORef ref

openDirectory :: IORef App -> FilePath -> NanoUI ()
openDirectory ref path = liftIO (readIORef ref >>= openDirectoryPath path >>= persistHistory ref)

removeWorkspaceHistory :: IORef App -> FilePath -> NanoUI ()
removeWorkspaceHistory ref path = liftIO (readIORef ref >>= persistHistory ref . removeWorkspaceFromHistory path)

persistHistory :: IORef App -> App -> IO ()
persistHistory ref a = writeIORef ref a >> for_ (appWorkspaceHistoryPath a) (`saveWorkspaceHistory` appWorkspaceHistory a)

openIn :: IORef App -> Placement -> Maybe Int -> FilePath -> NanoUI ()
openIn ref placement line path = liftIO (readIORef ref >>= openPath placement line path >>= writeIORef ref)

openHere :: IORef App -> FilePath -> NanoUI ()
openHere ref path = liftIO (makeAbsolute path) >>= guarded ref . PendingReplace

closeTab :: IORef App -> Int -> NanoUI ()
closeTab ref key = guarded ref (PendingClose key)

showTab :: IORef App -> Int -> NanoUI ()
showTab ref key = modifyApp ref (selectDoc key)

stepTab :: IORef App -> Bool -> NanoUI ()
stepTab ref forward = modifyApp ref (stepDoc forward)

runPending :: IORef App -> Pending -> NanoUI ()
runPending ref = \case
  PendingClose key -> modifyApp ref (closeDoc key)
  PendingReplace path -> openIn ref InFrontTab Nothing path
  PendingNew -> modifyApp ref (\a -> (blankDoc a) {appStatus = "New file"})
  PendingQuit -> liftIO exitSuccess

losing :: App -> Pending -> [Doc]
losing a = \case
  PendingClose key -> filter (\d -> docKey d == key && docDirty d) (appDocs a)
  PendingReplace path
    | isJust (findTab path a) -> []
    | otherwise -> filter docDirty [activeDoc a]
  PendingNew -> filter docDirty [activeDoc a]
  PendingQuit -> filter docDirty (appDocs a)

guarded :: IORef App -> Pending -> NanoUI ()
guarded ref action = do
  a <- readApp ref
  case losing a action of
    [] -> runPending ref action
    doc : _ -> modifyApp ref (\a' -> (selectDoc (docKey doc) a') {appPending = Just action})

pendingQuestion :: App -> Pending -> (Text, Text)
pendingQuestion a action =
  case (action, losing a action) of
    (PendingClose _, doc : _) -> (docName doc <> " has changes that are not saved.", "Discard them and close it?")
    (PendingReplace path, doc : _) -> (docName doc <> " has changes that are not saved.", "Discard them and open " <> T.pack (takeFileName path) <> " in its place?")
    (PendingNew, doc : _) -> (docName doc <> " has changes that are not saved.", "Discard them and start an untitled file in its place?")
    (PendingQuit, [doc]) -> (docName doc <> " has changes that are not saved.", "Discard them and quit?")
    (PendingQuit, lost) -> (showT (length lost) <> " files have changes that are not saved.", "Discard them and quit?")
    _ -> ("", "")

save :: IORef App -> Bool -> NanoUI ()
save ref forceDialog = do
  a <- readApp ref
  case appPath a of
    Just path | not forceDialog -> saveTo ref path
    _ -> do
      dlg <- askSaveFileDialog defaultFileDialogOptions {dialogDefaultLocation = appPath a}
      modifyApp ref (\a' -> a' {appSaveDlg = Just (dlg, appDocKey a)})

savePicked :: IORef App -> Int -> FilePath -> NanoUI ()
savePicked ref key path = do
  a <- readApp ref
  when (any ((== key) . docKey) (appDocs a)) $ showTab ref key >> saveTo ref path

saveTo :: IORef App -> FilePath -> NanoUI ()
saveTo ref path = do
  a <- readApp ref
  other <- liftIO (tabWith path a)
  case other of
    Just d | docKey d /= appDocKey a -> setStatus ref (T.pack (takeFileName path) <> " is open in another tab; close it before saving over it")
    _ -> saveFront ref path

saveFront :: IORef App -> FilePath -> NanoUI ()
saveFront ref path = do
  a <- readApp ref
  liftIO (saveFile path (appFormat a) (edBuffer (appEditor a))) >>= \case
    Left err -> setStatus ref ("Could not save " <> T.pack path <> ": " <> err)
    Right () -> modifyApp ref $ \a' ->
      a'
        { appEditor =
            (appEditor a')
              { edBuffer = B.markSaved (edBuffer (appEditor a'))
              , edLang = languageFor path
              , edLexCache = (-1, mempty)
              , edRowCache = (-1, "", mempty)
              }
        , appPath = Just path
        , appStatus = "Saved " <> T.pack (takeFileName path)
        }

--------------------------------------------------------------------------------
-- Shortcuts
--------------------------------------------------------------------------------

onMac :: Bool
onMac = modSuper primaryModifiers

chordNew, chordOpen, chordOpenDir, chordOpenWorkspace, chordFindFile, chordSave, chordSaveAs, chordQuit :: K.Shortcut
chordNew = K.cmdOrCtrl <> K.key 'n'
chordOpen = K.cmdOrCtrl <> K.key 'o'
chordOpenDir = K.cmdOrCtrl <> K.shift <> K.key 'o'
chordOpenWorkspace = K.cmdOrCtrl <> K.shift <> K.key 'w'
chordFindFile = K.cmdOrCtrl <> K.key 'p'
chordSave = K.cmdOrCtrl <> K.key 's'
chordSaveAs = K.cmdOrCtrl <> K.shift <> K.key 's'
chordQuit = K.cmdOrCtrl <> K.key 'q'

chordCloseTab, chordNextTab, chordPrevTab :: K.Shortcut
chordCloseTab = K.cmdOrCtrl <> K.key 'w'
chordNextTab = K.ctrl <> K.key KeyTab
chordPrevTab = K.ctrl <> K.shift <> K.key KeyTab

chordUndo, chordRedo, chordCut, chordCopy, chordPaste, chordSelectAll :: K.Shortcut
chordUndo = K.cmdOrCtrl <> K.key 'z'
chordRedo = if onMac then K.cmdOrCtrl <> K.shift <> K.key 'z' else K.cmdOrCtrl <> K.key 'y'
chordCut = K.cmdOrCtrl <> K.key 'x'
chordCopy = K.cmdOrCtrl <> K.key 'c'
chordPaste = K.cmdOrCtrl <> K.key 'v'
chordSelectAll = K.cmdOrCtrl <> K.key 'a'

chordFind, chordGrep, chordGoto, chordTree, chordZoomIn, chordZoomOut, chordZoomReset :: K.Shortcut
chordFind = K.cmdOrCtrl <> K.key 'f'
chordGrep = K.cmdOrCtrl <> K.shift <> K.key 'f'
chordGoto = K.cmdOrCtrl <> K.key 'g'
chordTree = K.cmdOrCtrl <> K.key 'b'
chordZoomIn = K.cmdOrCtrl <> K.key '='
chordZoomOut = K.cmdOrCtrl <> K.key '-'
chordZoomReset = K.cmdOrCtrl <> K.key '0'

chordDefinition, chordCommandPalette, chordSettings, chordMarkdownPreview :: K.Shortcut
chordDefinition = K.cmdOrCtrl <> K.key ']'
chordCommandPalette = K.cmdOrCtrl <> K.shift <> K.key 'p'
chordSettings = K.cmdOrCtrl <> K.key ','
chordMarkdownPreview = K.cmdOrCtrl <> K.shift <> K.key 'm'

-- | Chords yielded to Vim when Vim mode is enabled (still reachable via menus/leader/Ex).
-- On macOS, Cmd+N/P/W do not collide with Vim's Ctrl+N/P/W, so they remain bound.
vimChords :: [K.Shortcut]
vimChords = [K.ctrl <> K.key 'n', K.ctrl <> K.key 'p', K.ctrl <> K.key 'w']

-- | Chords yielded to the completion menu while it is open.
completionChords :: [K.Shortcut]
completionChords = [K.ctrl <> K.key 'n', K.ctrl <> K.key 'p']

--------------------------------------------------------------------------------
-- Bars, toggles, and overlays
--------------------------------------------------------------------------------

openBar :: IORef App -> Bar -> NanoUI ()
openBar ref bar = modifyApp ref $ \a ->
  let sel = B.selectedText (edBuffer (appEditor a))
      seeded = bar == BarFind && not (T.null sel) && not (T.any (== '\n') sel) && T.length sel <= 200
   in showBar bar True a {appFindText = if seeded then sel else appFindText a}

showBar :: Bar -> Bool -> App -> App
showBar bar focus a = a {appBar = bar, appBarFocus = focus, appGotoText = ""}

closeBar :: IORef App -> NanoUI ()
closeBar ref = modifyApp ref (\a -> a {appBar = BarNone, appBarFocus = False})

findMatch :: IORef App -> Bool -> NanoUI ()
findMatch ref forward = do
  a <- readApp ref
  let needle = appFindText a
      go = if forward then B.findNext else B.findPrev
  unless (T.null needle) $
    case go (appFindMatching a) needle (edBuffer (appEditor a)) of
      Just b -> onBuffer ref (const b) >> setStatus ref ""
      Nothing -> setStatus ref ("No match for " <> needle)

-- | Advance past Vim's 1-character Normal caret position before searching.
findPast :: IORef App -> Bool -> NanoUI ()
findPast ref forward = do
  onBuffer ref (\b -> if B.hasSelection b then b else B.setCursor True (B.bufCursor b + 1) b)
  findMatch ref forward

confirmFind :: IORef App -> Bool -> NanoUI ()
confirmFind ref back = do
  a <- readApp ref
  unless (not back && B.selectsMatch (appFindMatching a) (appFindText a) (edBuffer (appEditor a))) (findPast ref (not back))
  modifyApp ref (\a' -> a' {appBarFocus = False})

zoom :: IORef App -> (Float -> Float) -> NanoUI ()
zoom ref f = modifyApp ref $ \a ->
  let size = clampFontSize (f (edFontSize (appEditor a)))
   in everyEditor (\ed -> ed {edFontSize = size}) a

resetZoom :: IORef App -> NanoUI ()
resetZoom ref = readApp ref >>= zoom ref . const . cfgBufferFontSize . appConfig

toggleWhitespace :: IORef App -> NanoUI ()
toggleWhitespace ref = modifyApp ref $ \a ->
  let showWs = not (edShowWhitespace (appEditor a))
   in everyEditor (\ed -> ed {edShowWhitespace = showWs}) a

toggleVimKeys :: IORef App -> NanoUI ()
toggleVimKeys ref = modifyApp ref $ \a ->
  let nextVim = maybe (Just V.newVim) (const Nothing) (edVim (appEditor a))
   in everyEditor (\ed -> ed {edVim = nextVim}) a

toggleTabs :: IORef App -> NanoUI ()
toggleTabs ref = onBuffer ref (\b -> B.setUsesTabs (not (B.usesTabs b)) b)

toggleEol :: IORef App -> NanoUI ()
toggleEol ref = modifyApp ref $ \a ->
  a {appFormat = (appFormat a) {formatEol = if formatEol (appFormat a) == LF then CRLF else LF}}

--------------------------------------------------------------------------------
-- Config and views
--------------------------------------------------------------------------------

takeReading :: IORef App -> Reading -> NanoUI ()
takeReading ref = \case
  Left err -> do
    liftIO (hPutStrLn stderr err)
    setStatus ref "The settings were not reloaded; see the terminal"
  Right (new, problem) -> do
    old <- appConfig <$> readApp ref
    liftIO (mapM_ (hPutStrLn stderr) problem)
    let changed f = f old /= f new
        follow f cur = if changed f then f new else cur
        editor ed =
          ed
            { edFontSize = follow cfgBufferFontSize (edFontSize ed)
            , edShowWhitespace = follow cfgShowIndentation (edShowWhitespace ed)
            , edVim = if changed cfgVimKeys then (if cfgVimKeys new then Just V.newVim else Nothing) else edVim ed
            }
        status
          | Just _ <- problem = "Some reloaded settings were not used; see the terminal"
          | otherwise = "Settings reloaded"
    when (changed cfgScale) (setSdlUiScale (cfgScale new))
    when (changed cfgUiFont) (setSdlUiFont (fontFor (sdlAppFont defaultSdlOptions) (cfgUiFont new)))
    when (changed cfgBufferFont) (setSdlMonoFont (fontFor (sdlAppMonoFont defaultSdlOptions) (cfgBufferFont new)))
    when (changed cfgUiFontSize) (setSdlUiFontSize (cfgUiFontSize new))
    modifyApp ref $ \a ->
      let shown = follow cfgShowFileTree (appTreeShown a)
       in everyEditor editor
            a
              { appConfig = new
              , appTreeShown = shown
              , appTreeFocus = appTreeFocus a && shown
              , appStatus = status
              }
    requestFrame

fontFor :: NanoUIFont -> Maybe Font -> NanoUIFont
fontFor fallback = \case
  Nothing -> fallback
  Just (FontFile path) -> FontFilePath path
  Just (FontFamily name)
    | FontSearch names <- fallback -> FontSearch (name : names)
    | otherwise -> FontSearch [name]

-- | Lazily load and cache curated installed font families for @config.dhall@ completion and hover.
ensureFontFamilies :: IORef App -> NanoUI [Text]
ensureFontFamilies ref =
  appFontFamilies <$> readApp ref >>= \case
    Just cached -> pure cached
    Nothing -> do
      fonts <- liftIO $ do
        raw <- listFontFamilies `catch` \(_ :: SomeException) -> pure []
        let curated = prepareFontList raw
        _ <- evaluate (foldr seq () curated)
        pure curated
      modifyApp ref (\a -> a {appFontFamilies = Just fonts})
      pure fonts

toggleTree :: IORef App -> NanoUI ()
toggleTree ref = modifyApp ref $ \a -> a {appTreeShown = not (appTreeShown a), appTreeFocus = False}

openCommandPalette :: IORef App -> NanoUI ()
openCommandPalette ref = modifyApp ref (\a -> a {appCommandPalette = Just (PaletteState "" 0), appWorkspaceModal = Nothing})

openWorkspaceModal :: IORef App -> NanoUI ()
openWorkspaceModal ref = do
  app <- readApp ref
  entries <- liftIO $ do
    home <- either (\(_ :: SomeException) -> "") id <$> try getHomeDirectory
    buildWorkspaceEntries home (FT.ftRoot (appTree app)) (appWorkspaceHistory app) (cfgProjects (appConfig app)) doesDirectoryExist
  modifyApp ref (\a -> a {appWorkspaceModal = Just (initialWorkspaceState entries), appCommandPalette = Nothing})

data PaletteCommand = PaletteCommand
  { paletteCommandName :: !Text
  , paletteCommandShortcut :: !Text
  , paletteCommandAction :: NanoUI ()
  }

commandPaletteCommands :: IORef App -> App -> [PaletteCommand]
commandPaletteCommands ref app =
  concat
    [ [ bound "New File" chordNew (newFile ref)
      , bound "Open File..." chordOpen (openDialog ref)
      , bound "Open Workspace..." chordOpenWorkspace (openWorkspaceModal ref)
      , bound "Open Directory..." chordOpenDir (openDirectoryDialog ref)
      , bound "Open Settings File" chordSettings (openSettingsFile ref)
      , bound "Find File..." chordFindFile (openPicker ref P.fileSource)
      , bound "Save" chordSave (save ref False)
      , bound "Save As..." chordSaveAs (save ref True)
      , bound "Close Tab" chordCloseTab (closeTab ref (appDocKey app))
      , bound "Quit" chordQuit (guarded ref PendingQuit)
      , bound "Find..." chordFind (openBar ref BarFind)
      , bound "Search in Files..." chordGrep (openPicker ref P.grepSource)
      , bound "Go to Line..." chordGoto (openBar ref BarGoto)
      , bound "Go to Definition" chordDefinition (gotoDefinition ref)
      , bound "Toggle File Tree" chordTree (toggleTree ref)
      , PaletteCommand "Zoom In" (K.shortcutLabel chordZoomIn <> " / " <> K.shortcutLabel (K.cmdOrCtrl <> K.key '+')) (zoom ref (* 1.1))
      , bound "Zoom Out" chordZoomOut (zoom ref (/ 1.1))
      , bound "Reset Zoom" chordZoomReset (resetZoom ref)
      , plain "Toggle Indentation Marks" (toggleWhitespace ref)
      , plain "Toggle Vim Keys" (toggleVimKeys ref)
      , plain "Toggle Tabs and Spaces" (toggleTabs ref)
      , plain "Toggle Line Endings" (toggleEol ref)
      ]
    , [bound "Next Tab" chordNextTab (stepTab ref True) | manyTabs app]
    , [bound "Previous Tab" chordPrevTab (stepTab ref False) | manyTabs app]
    , [bound "Undo" chordUndo (onBuffer ref B.undo) | B.canUndo buf]
    , [bound "Redo" chordRedo (onBuffer ref B.redo) | B.canRedo buf]
    , [ bound "Cut" chordCut (onBufferIO ref clipboardCut)
      , bound "Copy" chordCopy (onBufferIO ref clipboardCopy)
      , bound "Paste" chordPaste (onBufferIO ref clipboardPaste)
      , bound "Select All" chordSelectAll (selectAllText ref)
      ]
    , [bound "Toggle Markdown Preview" chordMarkdownPreview (toggleMarkdownPreview ref) | langName (edLang (appEditor app)) == "Markdown"]
    , [plain "Move Preview into Source Tabs" (moveMarkdownPreviewIntoTabs ref) | hasSeparateMarkdownPreview app]
    , [plain "Reveal Current File" (for_ (appPath app) (onTree ref . FT.reveal)) | isJust (appPath app)]
    , [plain "Open Parent Folder" (onTree ref FT.parentRoot) | FT.hasParentRoot (appTree app)]
    , [ plain "Refresh File Tree" (onTree ref FT.refresh)
      , plain "Collapse File Tree" (onTree ref FT.collapseAll)
      ]
    ]
  where
    bound name chord = PaletteCommand name (K.shortcutLabel chord)
    plain name = PaletteCommand name ""
    buf = edBuffer (appEditor app)

toggleMarkdownPreview :: IORef App -> NanoUI ()
toggleMarkdownPreview ref = do
  app <- readApp ref
  let sourceKey = fromMaybe (appDocKey app) (appMarkdownPreviewOf app)
  case findMarkdownPreview sourceKey app of
    Just doc ->
      modifyApp ref (\a -> (closeDoc (docKey doc) a) {appStatus = "Markdown preview hidden"})
    Nothing
      | langName (edLang (appEditor app)) /= "Markdown" -> setStatus ref "Open a Markdown file to show its preview"
      | appRequestMarkdownPreview app == Just sourceKey ->
          modifyApp ref (\a -> a {appMarkdownPreview = False, appRequestMarkdownPreview = Nothing, appStatus = "Markdown preview hidden"})
      | otherwise ->
          modifyApp ref (\a -> a {appMarkdownPreview = True, appRequestMarkdownPreview = Just sourceKey, appStatus = "Markdown preview shown"})

moveMarkdownPreviewIntoTabs :: IORef App -> NanoUI ()
moveMarkdownPreviewIntoTabs ref = do
  app <- readApp ref
  when (hasSeparateMarkdownPreview app) $
    modifyApp ref (\a -> (mergeMarkdownPreview a) {appStatus = "Preview moved into source tabs"})

focusToward :: IORef App -> Char -> NanoUI ()
focusToward ref side = modifyApp ref $ \a ->
  case side of
    'h' | appTreeShown a && not (appBarFocus a) -> a {appTreeFocus = True, appBarFocus = False}
    'l' | appTreeFocus a -> a {appTreeFocus = False, appBarFocus = False}
    'j' | appBar a /= BarNone -> a {appTreeFocus = False, appBarFocus = True}
    'k' | appBarFocus a -> a {appTreeFocus = False, appBarFocus = False}
    _ -> a

openPicker :: IORef App -> P.Source -> NanoUI ()
openPicker ref source = do
  a <- readApp ref
  when (isNothing (appPicker a)) $ do
    pk <- liftIO (P.openPicker source (FT.ftRoot (appTree a)))
    modifyApp ref (\a' -> a' {appPicker = Just pk})

--------------------------------------------------------------------------------
-- Language servers
--------------------------------------------------------------------------------

gotoDefinition :: IORef App -> NanoUI ()
gotoDefinition ref = askServer ref $ \s path pos ->
  Lsp.definition s path pos <&> \case
    Nothing -> \a -> pure a {appStatus = "No definition found"}
    Just (file, (l, c)) -> \a -> do
      a' <- openPath InNewTab (Just l) file a
      let ed = appEditor a'
          b = edBuffer ed
          col = Lsp.fromUtf16 (B.lineText b l) c
      pure a' {appEditor = revealCaret ed {edBuffer = B.setCursor False (B.lineStart b l + col) b}}

showHover :: IORef App -> NanoUI ()
showHover ref = do
  a <- readApp ref
  let at = hoverAt a
  if isConfigFile (appConfigPath a) (appPath a)
    then do
      fonts <- ensureFontFamilies ref
      case configHover fonts (edBuffer (appEditor a)) of
        Just md -> modifyApp ref (\a' -> a' {appStatus = "", appHover = Just (at, TipDoc (parseMarkdown md))})
        Nothing -> askHover ref at
    else askHover ref at

askHover :: IORef App -> (Int, Int, Int) -> NanoUI ()
askHover ref at =
  askServer ref $ \s path pos ->
    Lsp.hover s path pos <&> \r a -> pure $ case r of
      Nothing -> a {appStatus = "Nothing to show here"}
      Just md -> a {appStatus = "", appHover = Just (at, TipDoc (parseMarkdown md))}

askServer :: IORef App -> (Lsp.Server -> FilePath -> (Int, Int) -> IO (App -> IO App)) -> NanoUI ()
askServer ref ask = do
  a <- readApp ref
  let ed = appEditor a
      b = edBuffer ed
      lang = langName (edLang ed)
      l = B.lineOf b (B.bufCursor b)
      col = Lsp.toUtf16 (B.lineText b l) (B.bufCursor b - B.lineStart b l)
  case appPath a of
    Nothing -> setStatus ref "Save the file before asking its language server"
    Just path ->
      case serverCommand (appConfig a) (FT.ftRoot (appTree a)) lang path of
        Nothing -> setStatus ref ("No language server for " <> lang)
        Just (cmd, root) -> do
          setStatus ref "Asking the language server..."
          post <- answerer ref
          let text = Rope.toText (B.bufRope b)
          void . liftIO . forkIO $ do
            r <- try $ do
              s <- startServer a post cmd root
              Lsp.syncDoc s path (Lsp.languageId lang) text
              ask s path (l, col)
            post (either serverFailed id r)

syncServer :: IORef App -> NanoUI ()
syncServer ref = do
  a <- readApp ref
  let ed = appEditor a
      b = edBuffer ed
      lang = langName (edLang ed)
  for_ (appPath a) $ \path -> when (appSynced a /= (path, B.bufVersion b)) $ do
    modifyApp ref (\a' -> a' {appSynced = (path, B.bufVersion b)})
    post <- answerer ref
    for_ (serverCommand (appConfig a) (FT.ftRoot (appTree a)) lang path) $ \(cmd, root) ->
      liftIO . Lsp.handLatest (appSync a) $ do
        gone <- Lsp.didNotStart (appServers a) cmd root
        unless gone $
          try (startServer a post cmd root >>= \s -> Lsp.syncDoc s path (Lsp.languageId lang) (Rope.toText (B.bufRope b)))
            >>= either (post . serverFailed) pure

jumpDiagnostic :: IORef App -> Bool -> NanoUI ()
jumpDiagnostic ref forward = do
  a <- readApp ref
  let b = edBuffer (appEditor a)
      here = B.bufCursor b
      found = sortOn fst [(lspOffset b (Lsp.diagStart d), d) | d <- frontDiagnostics a]
      next
        | forward = listToMaybe (filter ((> here) . fst) found <> found)
        | otherwise = listToMaybe (reverse (filter ((< here) . fst) found) <> reverse found)
  case next of
    Nothing -> setStatus ref "No diagnostics"
    Just (at, d) -> do
      onBuffer ref (B.setCursor False at)
      let there = sortOn Lsp.diagSeverity [d' | (i, d') <- found, i == at]
      modifyApp ref (\a' -> a' {appHover = Just (hoverAt a', TipDiagnostics there)})
      let kind = Lsp.severityName (Lsp.diagSeverity d)
          msg = fromMaybe "" (find (not . T.null) (map T.strip (T.lines (Lsp.diagMessage d))))
      setStatus ref (kind <> ": " <> msg)

startServer :: App -> ((App -> IO App) -> IO ()) -> [String] -> FilePath -> IO Lsp.Server
startServer a post = Lsp.serverFor (appServers a) $ \path ds ->
  post (\a' -> pure a' {appDiagnostics = Map.insert path ds (appDiagnostics a')})

serverFailed :: SomeException -> App -> IO App
serverFailed e a = pure a {appStatus = "Language server: " <> T.pack (displayException e)}

answerer :: IORef App -> NanoUI ((App -> IO App) -> IO ())
answerer ref = do
  answers <- appAnswers <$> readApp ref
  wake <- askWake
  pure (\f -> atomicModifyIORef' answers (\fs -> (fs ++ [f], ())) >> wake)

serverCommand :: Config -> FilePath -> Text -> FilePath -> Maybe ([String], FilePath)
serverCommand cfg treeRoot lang path =
  lookup (T.toLower lang) [(T.toLower name, c) | (name, c) <- fsLanguageServers fs] <&> \c ->
    (map T.unpack (fsServerShell fs) <> [T.unpack c], maybe treeRoot projRoot project)
  where
    (fs, project) = settingsFor cfg path

takeAnswers :: IORef App -> NanoUI ()
takeAnswers ref = liftIO $ do
  a <- readIORef ref
  fs <- atomicModifyIORef' (appAnswers a) ([],)
  unless (null fs) (foldM (&) a fs >>= writeIORef ref)

--------------------------------------------------------------------------------
-- Vim requests
--------------------------------------------------------------------------------

-- | Dispatch queued Vim requests at frame start so opening an overlay does not type into it.
runVimRequests :: IORef App -> NanoUI ()
runVimRequests ref = do
  a <- readApp ref
  let asked = appRequests a ++ maybe [] V.vimRequests (edVim (appEditor a))
  unless (null asked) $ do
    for_ (edVim (appEditor a)) $ \v ->
      onEditor ref (\ed -> ed {edVim = Just v {V.vimRequests = []}})
    modifyApp ref (\a' -> a' {appRequests = []})
    mapM_ (vimRequest ref) asked

queueVimRequest :: IORef App -> V.Request -> NanoUI ()
queueVimRequest ref r = modifyApp ref (\a -> a {appRequests = appRequests a ++ [r]})

vimRequest :: IORef App -> V.Request -> NanoUI ()
vimRequest ref = \case
  V.FindFile -> openPicker ref P.fileSource
  V.Grep -> openPicker ref P.grepSource
  V.OpenWorkspace -> openWorkspaceModal ref
  V.ToggleTree -> toggleTree ref
  V.FindBar -> do
    modifyApp ref (\a -> a {appFindMatching = (appFindMatching a) {B.matchWord = False}})
    openBar ref BarFind
  V.FindAgain forward -> findPast ref forward
  V.Search needle whole forward -> do
    modifyApp ref (\a -> showBar BarFind False a {appFindText = needle, appFindMatching = (appFindMatching a) {B.matchWord = whole}})
    findPast ref forward
  V.Save -> save ref False
  V.Quit force -> do
    a <- readApp ref
    let action = if manyTabs a then PendingClose (appDocKey a) else PendingQuit
    unless (isJust (appSaveDlg a) && not force) (run force action)
  V.QuitAll force -> run force PendingQuit
  V.NextTab forward -> stepTab ref forward
  V.Edit path force -> liftIO (expandPath path) >>= run force . PendingReplace
  V.Revert -> revert ref
  V.NewFile force -> run force PendingNew
  V.NewTab Nothing -> newFile ref
  V.NewTab (Just path) -> liftIO (expandPath path) >>= openFile ref Nothing
  V.ClearFind -> do
    a <- readApp ref
    when (appBar a == BarFind) (closeBar ref)
  V.Definition -> gotoDefinition ref
  V.Hover -> showHover ref
  V.NextDiagnostic forward -> jumpDiagnostic ref forward
  V.Message msg -> setStatus ref msg
  where
    run force = if force then runPending ref else guarded ref

expandPath :: FilePath -> IO FilePath
expandPath = \case
  "~" -> getHomeDirectory
  '~' : '/' : rest -> (</> rest) <$> getHomeDirectory
  path -> makeAbsolute path

revert :: IORef App -> NanoUI ()
revert ref = do
  a <- readApp ref
  case appPath a of
    Nothing -> setStatus ref "No file name"
    Just path ->
      liftIO (loadFile path) >>= \case
        Left err -> setStatus ref ("Could not open " <> T.pack path <> ": " <> err)
        Right loaded -> modifyApp ref $ \a' ->
          let ed = appEditor a'
              b = edBuffer ed
              disk = Rope.toText (B.bufRope (loadedBuffer loaded))
              b'
                | Rope.toText (B.bufRope b) == disk = b
                | otherwise = B.setCursor False (min (B.bufCursor b) (T.length disk)) (B.replace 0 (B.size b) disk b)
           in a'
                { appEditor = revealCaret ed {edBuffer = B.markSaved b', edCompletion = Nothing}
                , appFormat = loadedFormat loaded
                , appStatus = "Read " <> T.pack (takeFileName path)
                }
