{-# OPTIONS_GHC -fno-spec-constr #-}
-- | Window chrome: custom title/menu bar, context menus, tab strips, find/goto bar, and status bar.
-- SpecConstr is disabled here because inlining NanoUI builders under -O2 causes a multi-minute compile stall.
module Ned.View.Chrome
  ( titleBar
  , windowBorder
  , windowBorderFor
  , editorMenu
  , treeMenu
  , docTabs
  , editorBar
  , statusBar
  ) where

import Control.Monad (unless, void, when)
import Data.Foldable (for_)
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Primitive.SmallArray (smallArrayFromList)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import NanoUI
import qualified NanoUI.Adornment as A
import NanoUI.Backend.Sdl (CaptionOptions (..), defaultCaptionOptions, defaultResizeBorder, windowCaptionWith)
import NanoUI.Chrome (CaptionConfig (..), WindowFrame (..), captionBarHeight, defaultCaptionConfig, windowFrame)
import NanoUI.Input (inputKeysElem)
import NanoUI.Shortcut (Shortcut)
import qualified NanoUI.Shortcut as K
import NanoUI.Widgets.Custom (DrawOp (..), drawingVersioned)
import Ned.App.Commands
import Ned.App.State
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import Ned.Config (Config (..))
import Ned.Editor
import Ned.Editor.Vim (Vim (..), vimLabel)
import Ned.File (Eol (..), FileFormat (..))
import Ned.FileTree (hasParentRoot)
import qualified Ned.FileTree as FT
import Ned.Highlight (langName)
import qualified Ned.Picker as P
import Ned.Text (showT)
import Ned.Theme (closeRed, menuChrome, vimModeColor, windowEdge)
import Text.Read (readMaybe)

--------------------------------------------------------------------------------
-- Title bar and menus
--------------------------------------------------------------------------------

windowBorderWidth :: Float
windowBorderWidth = 1

windowBorder :: NanoUI a -> NanoUI a
windowBorder body = do
  theme <- uiTheme
  win <- askWindow
  windowFrame (WindowFrame (windowBorderFor win) 0 (windowEdge theme)) body

windowBorderFor :: WindowState -> Float
windowBorderFor win = if winMaximized win || winFullscreen win then 0 else windowBorderWidth

titleBar :: IORef App -> App -> NanoUI ()
titleBar ref app = do
  closing <-
    styled menuChrome $
      rowWith (padLRTB 6 0 0 0 . tight . fillW . fixedH captionBarHeight . gap 2 . itemsCenter) $ do
        taken <- menus ref app
        flex
        labelWith (tight . maxW 420 . singleLine . ellipsisMiddle . fontMuted) (titleFor app)
        flex
        rowWith (tight . gap 0 . fillH) $
          windowCaptionWith
            defaultCaptionOptions
              { capResizeBorder = windowBorderWidth
              , capResizeTop = defaultResizeBorder
              , capButtons = defaultCaptionConfig {capCornerRadius = 0, capCloseColor = Just closeRed}
              }
            taken
  when closing (guarded ref PendingQuit)

menus :: IORef App -> App -> NanoUI [Rect]
menus ref app = traverse entry (appMenus ref app)
  where
    open = appOpenMenu app
    setOpen m = modifyApp ref (\a -> a {appOpenMenu = m})
    entry (title, body) = do
      let isOpen = open == title
      btn <- menuButtonWith' fillH title isOpen
      let cfg = (defaultPopupConfig (AnchorRect (respRect btn))) {popupPlacement = PlacementBelow, popupOffset = 0}
      when (respClicked btn) (setOpen (if isOpen then "" else title))
      when (not isOpen && not (T.null open) && respHovered btn) (setOpen title)
      (popupResp, _) <- popup' (constVar isOpen) cfg (columnWith (tight . gap 0) body)
      when (respClicked popupResp) (setOpen "")
      pure (respRect btn)

menuEntry :: IORef App -> Bool -> Text -> Maybe Shortcut -> NanoUI () -> NanoUI ()
menuEntry ref ok lbl chord action
  | not ok = menuItemDisabled lbl
  | otherwise = whenM (maybe (menuItem lbl) (menuItemShortcut lbl) chord) (modifyApp ref (\a -> a {appOpenMenu = ""}) >> action)

menuRow :: IORef App -> Text -> Maybe Shortcut -> NanoUI () -> NanoUI ()
menuRow ref = menuEntry ref True

appMenus :: IORef App -> App -> [(Text, NanoUI ())]
appMenus ref app = [("File", fileMenu), ("Edit", editMenu), ("View", viewMenu)]
  where
    item = menuRow ref
    buf0 = edBuffer (appEditor app)
    bound chord
      | isJust (edVim (appEditor app)) && chord `elem` vimChords = Nothing
      | otherwise = Just chord
    fileMenu = do
      item "New" (bound chordNew) (newFile ref)
      item "Open..." (Just chordOpen) (openDialog ref)
      item "Open Directory..." (Just chordOpenDir) (openDirectoryDialog ref)
      item "Find File..." (bound chordFindFile) (openPicker ref P.fileSource)
      item "Save" (Just chordSave) (save ref False)
      item "Save As..." (Just chordSaveAs) (save ref True)
      menuSeparator
      item "Close Tab" (bound chordCloseTab) (closeTab ref (appDocKey app))
      item "Exit" (Just chordQuit) (guarded ref PendingQuit)
    editMenu = do
      editEntries ref buf0
      menuSeparator
      item "Find..." (Just chordFind) (openBar ref BarFind)
      item "Search in Files..." (Just chordGrep) (openPicker ref P.grepSource)
      item "Go to Line..." (Just chordGoto) (openBar ref BarGoto)
      menuSeparator
      item "Command Palette..." (Just chordCommandPalette) (openCommandPalette ref)
    isMarkdown = langName (edLang (appEditor app)) == "Markdown"
    viewMenu = do
      item (if appTreeShown app then "Hide File Tree" else "Show File Tree") (Just chordTree) (toggleTree ref)
      menuSeparator
      menuEntry
        ref
        (isMarkdown || appMarkdownPreview app)
        (if appMarkdownPreview app then "Hide Markdown Preview" else "Show Markdown Preview")
        (Just chordMarkdownPreview)
        (toggleMarkdownPreview ref)
      when (hasSeparateMarkdownPreview app) $
        item "Move Preview into Source Tabs" Nothing (moveMarkdownPreviewIntoTabs ref)
      menuSeparator
      item "Zoom In" (Just chordZoomIn) (zoom ref (* 1.1))
      item "Zoom Out" (Just chordZoomOut) (zoom ref (/ 1.1))
      item "Reset Zoom" (Just chordZoomReset) (resetZoom ref)
      menuSeparator
      item (if edShowWhitespace (appEditor app) then "Hide Indentation Marks" else "Show Indentation Marks") Nothing (toggleWhitespace ref)
      item (if isJust (edVim (appEditor app)) then "Turn Off Vim Keys" else "Turn On Vim Keys") Nothing (toggleVimKeys ref)
      item (if B.usesTabs buf0 then "Indent with Spaces" else "Indent with Tabs") Nothing (toggleTabs ref)
      item (if formatEol (appFormat app) == LF then "Line Endings: CRLF" else "Line Endings: LF") Nothing (toggleEol ref)

editEntries :: IORef App -> Buffer -> NanoUI ()
editEntries ref buf = do
  menuEntry ref (B.canUndo buf) "Undo" (Just (K.ctrl <> K.key 'z')) (onBuffer ref B.undo)
  menuEntry ref (B.canRedo buf) "Redo" (Just (K.ctrl <> K.key 'y')) (onBuffer ref B.redo)
  menuSeparator
  menuRow ref "Cut" (Just (K.ctrl <> K.key 'x')) (onBufferIO ref clipboardCut)
  menuRow ref "Copy" (Just (K.ctrl <> K.key 'c')) (onBufferIO ref clipboardCopy)
  menuRow ref "Paste" (Just (K.ctrl <> K.key 'v')) (onBufferIO ref clipboardPaste)
  menuSeparator
  menuRow ref "Select All" (Just (K.ctrl <> K.key 'a')) (selectAllText ref)

editorMenu :: IORef App -> Buffer -> NanoUI ()
editorMenu ref buf = do
  editEntries ref buf
  menuRow ref "Find..." (Just chordFind) (openBar ref BarFind)

treeMenu :: IORef App -> App -> NanoUI ()
treeMenu ref app = do
  menuEntry ref (isJust (appPath app)) "Reveal Current File" Nothing (for_ (appPath app) (onTree ref . FT.reveal))
  menuEntry ref (hasParentRoot (appTree app)) "Open Parent Folder" Nothing (onTree ref FT.parentRoot)
  menuSeparator
  menuRow ref "Collapse All" Nothing (onTree ref FT.collapseAll)
  menuRow ref "Refresh" Nothing (onTree ref FT.refresh)
  menuSeparator
  menuRow ref "Hide File Tree" Nothing (toggleTree ref)

--------------------------------------------------------------------------------
-- Tab strip
--------------------------------------------------------------------------------

docTabs :: IORef App -> Word64 -> Pane -> Rect -> NanoUI ()
docTabs ref pid pt paneRect = do
  let docs = map docTab (paneDocs pt)
      docTab d =
        (closableTab (docKey d) (docName d) ())
          { tabAdornments = if docDirty d then A.trailing (A.affix "\x2022") else mempty
          }
  resp <- tabBarConfigured' (TabsConfig TabContained TabTop newTab) (constVar (docKey (paneFront pt))) docs
  when (tabActive resp /= docKey (paneFront pt)) $ do
    showTab ref (tabActive resp)
    modifyApp ref (\a -> a {appTreeFocus = False, appBarFocus = False})
  for_ (tabClosed resp) (closeTab ref)

  gesture <- paneGesture ref pid
  drag <- useDrag gesture (tabHeaders resp)
  for_ drag $ \d ->
    if dragPhase d == DragCancelled
      then modifyApp ref (\a -> a {appTabDrag = Nothing})
      else modifyApp ref (holdTab (dragPayload d) pid (dragAt d) (dragPhase d))

  inp <- askInput
  held <- appTabDrag <$> readApp ref
  for_ held $ \h -> do
    let key = htDoc h
        others = [respRect r | (k, r) <- tabHeaders resp, k /= key]
        landing = case insertionIndex DragAxisX (tabStripRect resp) others (inputMousePos inp) of
          Just i -> Just i
          Nothing
            | htFrom h /= pid, rectContains paneRect (inputMousePos inp) -> Just (1 + length (paneBefore pt))
            | otherwise -> Nothing
    for_ landing $ \i -> do
      modifyApp ref $ \a -> case appTabDrag a of
        Just h' -> a {appTabDrag = Just h' {htDrop = Just (pid, i)}}
        _ -> a
      let boundary = case splitAt i others of
            (_, r : _) -> rectX r - 1
            (_, []) -> maybe 0 (\r -> rectX r + rectW r + 1) (listToMaybe (reverse others))
          Rect _ sy _ sh = tabStripRect resp
      when (boundary > 0) $ do
        theme <- uiTheme
        scope $ void $
          drawingVersioned (contentKey [boundary, sy, sh]) (pinAt 0 0 . grow . pointer PointerPass) $ \_ ->
            smallArrayFromList [FillRect (Rect (boundary - 1) sy 2 sh) (themeAccent theme)]
  where
    newTab = whenM (styled subtle (buttonWith (tight . fixedWH 28 28) "+")) (newFileIn ref pid)

paneGesture :: IORef App -> Word64 -> NanoUI (DragHandle Int)
paneGesture ref pid = do
  gestures <- appTabGestures <$> readApp ref
  liftIO (Map.lookup pid <$> readIORef gestures) >>= \case
    Just g -> pure g
    Nothing -> liftIO $ do
      g <- newDrag
      atomicModifyIORef' gestures (\m -> (Map.insert pid g m, g))

--------------------------------------------------------------------------------
-- Find / go-to-line bar
--------------------------------------------------------------------------------

editorBar :: IORef App -> App -> NanoUI ()
editorBar ref app = case appBar app of
  BarNone -> pure ()
  BarFind ->
    barRow "Find" (appFindText app) $ \query -> do
      when (query /= appFindText app) $ do
        modifyApp ref (\a -> a {appFindText = query})
        onBuffer ref (\b -> B.setCursor False (fst (B.selectionRange b)) b)
        findMatch ref True
      let matching = appFindMatching app
      (_, exact) <- withValue (B.matchExact matching) (checkbox "Match case")
      (_, word) <- withValue (B.matchWord matching) (checkbox "Whole word")
      let matching' = B.Matching exact word
      when (matching' /= matching) (modifyApp ref (\a -> a {appFindMatching = matching'}))
      separator
      styled subtle $ do
        whenM (buttonWith tight "Previous") (findMatch ref False)
        whenM (buttonWith tight "Next") (findMatch ref True)
        whenM (buttonWith tight "Close") (closeBar ref)
      enter <- pressedEnter
      shift <- modShift . inputModifiers <$> askInput
      when enter $
        if isJust (edVim (appEditor app)) then confirmFind ref shift else findMatch ref (not shift)
  BarGoto ->
    barRow "Go to line" (appGotoText app) $ \txt -> do
      when (txt /= appGotoText app) (modifyApp ref (\a -> a {appGotoText = txt}))
      separator
      go <- styled subtle (buttonWith tight "Go")
      whenM (styled subtle (buttonWith tight "Close")) (closeBar ref)
      enter <- pressedEnter
      when (enter || go) $
        case readMaybe (T.unpack (T.strip txt)) of
          Just n -> onBuffer ref (B.gotoLine n) >> closeBar ref
          Nothing -> setStatus ref "Not a line number"
  where
    pressedEnter = (\inp -> inputKeysElem KeyEnter (inputKeys inp) && appBarFocus app) <$> askInput
    barRow name value rest = do
      separator
      rowWith (padXY 12 5 . tight . fillW . gap 8 . itemsCenter) $ do
        labelWith (tight . fontSemiBold) name
        (resp, txt) <- withValue value textInput'
        when (appBarFocus app) (holdFocus (respId resp))
        when (respPressed resp) (modifyApp ref (\a -> a {appBarFocus = True}))
        rest txt

--------------------------------------------------------------------------------
-- Status bar
--------------------------------------------------------------------------------

statusBar :: App -> NanoUI ()
statusBar app = do
  theme <- uiTheme
  rowWith (padXY 12 5 . tight . gap 12 . fillW . itemsCenter) $ do
    for_ (edVim ed) $ \v -> do
      labelWith (tight . fontSemiBold . fontColor (vimModeColor theme (vimMode v))) (vimLabel v)
      let pending = vimPending v
      unless (T.null pending) $ labelWith tight (if ":" `T.isPrefixOf` pending then pending else T.replace " " "SPC " pending)
    labelWith (fillW . minW 0 . singleLine . ellipsisEnd . tight . fontMuted) (appStatus app)
    labelWith (tight . fontSemiBold) (docName doc <> (if docDirty doc then " \x2022" else ""))
    labelWith (tight . fontTabular) ("Ln " <> showT (ln + 1) <> ", Col " <> showT (col + 1))
    labelWith (tight . fontMuted . fontTabular) (showT (B.lineCount buf) <> " lines")
    labelWith (tight . fontMuted) (langName (edLang ed))
    labelWith (tight . fontMuted) (if B.usesTabs buf then "Tabs" else "Spaces")
    labelWith (tight . fontMuted) (showT (formatEol (appFormat app)))
    when (formatBom (appFormat app)) $ labelWith (tight . fontMuted) "BOM"
    when (zoomed /= 100) $ labelWith (tight . fontMuted . fontTabular) (showT zoomed <> "%")
  where
    ed = appEditor app
    buf = edBuffer ed
    doc = activeDoc app
    zoomed = round (edFontSize ed / cfgBufferFontSize (appConfig app) * 100) :: Int
    (ln, col) = B.cursorPosition buf
