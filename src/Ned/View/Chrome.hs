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
  , editorBarHeight
  , statusBar
  , statusBarHeight
  ) where

import Control.Monad (unless, void, when)
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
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
import Ned.Lsp (Diagnostic (..))
import qualified Ned.Picker as P
import Ned.Text (showT)
import Ned.Theme (closeRed, colBackground, colDiagnostic, colPreview, ghostButtonStyle, menuChrome, tabChrome, vimModeColor, windowEdge)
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
menus ref app = do
  theme <- uiTheme
  let idleFg = lerpColor (themeMuted theme) (styleFg (themePanel theme)) 0.65
      entry title = do
        let isOpen = open == title
        btn <- menuButtonWith' (fillH . (if isOpen then id else fontColor idleFg)) title isOpen
        let cfg = (defaultPopupConfig (AnchorRect (respRect btn))) {popupPlacement = PlacementBelow, popupOffset = 0}
        when (respClicked btn) (setOpen (if isOpen then "" else title))
        when (not isOpen && not (T.null open) && respHovered btn) (setOpen title)
        (popupResp, _) <- popup' (constVar isOpen) cfg (if isOpen then columnWith (tight . gap 0) (appMenuBody ref app title) else pure ())
        when (respClicked popupResp) (setOpen "")
        pure (respRect btn)
  traverse entry ["File", "Edit", "View"]
  where
    open = appOpenMenu app
    setOpen m = modifyApp ref (\a -> a {appOpenMenu = m})

menuEntry :: IORef App -> Bool -> Text -> Maybe Shortcut -> NanoUI () -> NanoUI ()
menuEntry ref ok lbl chord action
  | not ok = menuItemDisabled lbl
  | otherwise = whenM (maybe (menuItem lbl) (menuItemShortcut lbl) chord) (modifyApp ref (\a -> a {appOpenMenu = ""}) >> action)

menuRow :: IORef App -> Text -> Maybe Shortcut -> NanoUI () -> NanoUI ()
menuRow ref = menuEntry ref True

appMenuBody :: IORef App -> App -> Text -> NanoUI ()
appMenuBody ref app = \case
  "File" -> fileMenu
  "Edit" -> editMenu
  "View" -> viewMenu
  _ -> pure ()
  where
    item = menuRow ref
    buf0 = edBuffer (appEditor app)
    bound chord
      | isJust (edVim (appEditor app)) && chord `elem` vimChords = Nothing
      | otherwise = Just chord
    fileMenu = do
      item "New" (bound chordNew) (newFile ref)
      item "Open..." (Just chordOpen) (openDialog ref)
      item "Open Workspace..." (Just chordOpenWorkspace) (openWorkspaceModal ref)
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
  menuRow ref "Open Workspace..." (Just chordOpenWorkspace) (openWorkspaceModal ref)
  menuRow ref "Open Directory..." (Just chordOpenDir) (openDirectoryDialog ref)
  menuSeparator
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

docTabs :: IORef App -> Word64 -> Bool -> Pane -> Rect -> NanoUI ()
docTabs ref pid focused pt paneRect = do
  theme <- uiTheme
  let docs = map docTab (paneDocs pt)
      surface = if isJust (docMarkdownPreviewOf (paneFront pt)) then colPreview else colBackground
      dirtyDot = A.trailing (A.view (labelWith (tight . fontColor (themeYellow theme)) "\x2022"))
      docTab d =
        (closableTab (docKey d) (docName d) ())
          { tabAdornments = if docDirty d then dirtyDot else mempty
          }
  resp <-
    styled (tabChrome focused surface) $
      tabBarConfigured' (TabsConfig TabContained TabTop newTab) (constVar (docKey (paneFront pt))) docs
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
        scope $ void $
          drawingVersioned (contentKey [boundary, sy, sh]) (pinAt 0 0 . grow . pointer PointerPass) $ \_ ->
            smallArrayFromList [FillRect (Rect (boundary - 1) sy 2 sh) (themeAccent theme)]
  where
    newTab = whenM (styled subtle (buttonWith (tight . fixedWH 26 26) "+")) (newFileIn ref pid)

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

editorBarHeight :: Bar -> Float
editorBarHeight BarNone = 0
editorBarHeight _ = 39

statusBarHeight :: Float
statusBarHeight = 30

editorBar :: IORef App -> App -> NanoUI ()
editorBar ref app = case appBar app of
  BarNone -> pure ()
  BarFind -> do
    theme <- uiTheme
    cleared <- liftIO (newIORef False)
    let matching = appFindMatching app
        query0 = appFindText app
        buf = edBuffer (appEditor app)
        countKey = (appDocKey app, B.bufVersion buf, B.selectionRange buf, matching, query0)
    (activeIdx, total, capped) <- liftIO $ do
      (k0, res0) <- readIORef (appFindCountCache app)
      if k0 == countKey
        then pure res0
        else let res = B.countMatches 999 matching query0 buf in res <$ writeIORef (appFindCountCache app) (countKey, res)
    let countTxt
          | total == 0 = "No matches"
          | Just i <- activeIdx = showT i <> "/" <> showT total <> (if capped then "+" else "")
          | otherwise = showT total <> (if capped then "+" else "")
        countBg = if total == 0 then withAlpha (themeDanger theme) 0.16 else withAlpha (themeSeparator theme) 0.3
        countBorder = if total == 0 then withAlpha (themeDanger theme) 0.42 else withAlpha (themeSeparator theme) 0.55
        countView =
          styled (panelStyle (background countBg . borderColor countBorder . borderWidth 1 . cornerRadius 3))
            . panelWith (padXY 5 1 . tight)
            $ labelWith (tight . fontTabular . fontSizeScale 0.78 . (if total == 0 then fontTone Danger else fontMuted)) countTxt
        clearBtn =
          whenM (barGhostBtn 20 10 (themeMuted theme) barCloseIcon "Clear") (liftIO (writeIORef cleared True))
        adornments =
          A.leading (A.iconSized 13 findBarIcon)
            <> (if T.null query0 then mempty else A.trailing (A.view countView) <> A.trailing (A.control clearBtn))
    barShell theme $ do
      rowWith (tight . grow . maxW 580 . gap 6 . itemsCenter) $ do
        (resp, raw) <- barInput theme "Find in buffer\x2026" adornments query0
        wasCleared <- liftIO (readIORef cleared)
        let query = if wasCleared then "" else raw
        when (query /= query0) $ do
          modifyApp ref (\a -> a {appFindText = query})
          onBuffer ref (\b -> B.setCursor False (fst (B.selectionRange b)) b)
          unless (T.null query) (findMatch ref True)
        when (appBarFocus app) (holdFocus (respId resp))
        when (respPressed resp) (modifyApp ref (\a -> a {appBarFocus = True}))
        (exact, word) <- buttonGroup $ do
          ex <- barToggle theme (B.matchExact matching) "Match case" (\fg -> labelWith (tight . fontMono . fontSemiBold . fontSizeScale 0.82 . fontColor fg) "Aa")
          wd <- barToggle theme (B.matchWord matching) "Whole word" (\fg -> svgIconWith (fixedWH 14 14 . fontColor fg) wholeWordIcon)
          pure (ex, wd)
        let matching' = B.Matching exact word
        when (matching' /= matching) (modifyApp ref (\a -> a {appFindMatching = matching'}))
        buttonGroup $ do
          whenM (barFrameIconBtn theme 13 prevMatchIcon "Previous match (Shift+Enter)") (findMatch ref False)
          whenM (barFrameIconBtn theme 13 nextMatchIcon "Next match (Enter)") (findMatch ref True)
      whenM (barGhostBtn 28 12 (themeMuted theme) barCloseIcon "Close (Esc)") (closeBar ref)
      enter <- pressedEnter
      shift <- modShift . inputModifiers <$> askInput
      when enter $
        if isJust (edVim (appEditor app)) then confirmFind ref shift else findMatch ref (not shift)
  BarGoto -> do
    theme <- uiTheme
    barShell theme $ do
      let adornments = A.leading (A.iconSized 13 gotoBarIcon)
      (txt, go) <- rowWith (tight . grow . maxW 520 . gap 6 . itemsCenter) $ do
        (resp, raw) <- barInput theme "Go to line\x2026" adornments (appGotoText app)
        when (appBarFocus app) (holdFocus (respId resp))
        when (respPressed resp) (modifyApp ref (\a -> a {appBarFocus = True}))
        when (raw /= appGotoText app) (modifyApp ref (\a -> a {appGotoText = raw}))
        clicked <-
          styled barBtnStyle $
            buttonWith (padXY 12 0 . tight . fixedH 28 . fontSizeScale 0.86) "Go"
        pure (raw, clicked)
      whenM (barGhostBtn 28 12 (themeMuted theme) barCloseIcon "Close (Esc)") (closeBar ref)
      enter <- pressedEnter
      when (enter || go) $
        case readMaybe (T.unpack (T.strip txt)) of
          Just n -> onBuffer ref (B.gotoLine n) >> closeBar ref
          Nothing -> setStatus ref "Not a line number"
  where
    pressedEnter = (\inp -> inputKeysElem KeyEnter (inputKeys inp) && appBarFocus app) <$> askInput
    barShell theme body = do
      separator
      let surface = panelStyle (background (lerpColor (themeWindow theme) colBackground 0.55) . borderWidth 0 . cornerRadius 0)
      styled surface . panelWith (padXY 10 5 . fixedH 38 . tight . fillW . itemsCenter) $
        rowWith (tight . fillW . gap 8 . itemsCenter . justifyBetween) body
    barBtnFg t = lerpColor (themeMuted t) (styleFg (themePanel t)) 0.45
    barBtnStyle t =
      buttonStyle
        ( background (themeWindow t)
            . hoverBackground (lerpColor (themeWindow t) colBackground 0.85)
            . pressBackground colBackground
            . borderColor (themeSeparator t)
            . borderWidth 1
            . cornerRadius 4
            . foreground (barBtnFg t)
        )
        t
    barInput theme placeholder adorns value = do
      let fieldStyle t =
            inputStyle
              ( background (themeWindow t)
                  . hoverBackground (themeWindow t)
                  . pressBackground (themeWindow t)
                  . borderColor (themeSeparator t)
                  . cornerRadius 4
              )
              (accentColor (withAlpha (themeAccent theme) 0.72) t)
          cfg =
            defaultTextInputConfig
              { ticPlaceholder = placeholder
              , ticLayout = fillW . fixedH 28 . fontSizeScale 0.92
              , ticAdornments = adorns
              }
      styled fieldStyle (withValue value (textInputConfigured' cfg))
    barToggle theme active tip content = do
      let fg = if active then themeAccent theme else barBtnFg theme
          st t
            | active =
                buttonStyle
                  ( background (withAlpha (themeAccent theme) 0.22)
                      . hoverBackground (withAlpha (themeAccent theme) 0.30)
                      . pressBackground (withAlpha (themeAccent theme) 0.38)
                      . borderColor (withAlpha (themeAccent theme) 0.65)
                      . borderWidth 1
                      . cornerRadius 4
                      . foreground (themeAccent theme)
                  )
                  t
            | otherwise = barBtnStyle t
      resp <- styled st (buttonContentWith' (tight . fixedWH 28 28 . alignCenter . alignMiddle) (content fg))
      tooltip resp tip
      pure (if respClicked resp then not active else active)
    barFrameIconBtn theme iconSz glyph tip = do
      resp <- styled barBtnStyle (buttonContentWith' (tight . fixedWH 28 28 . alignCenter . alignMiddle) (svgIconWith (fixedWH iconSz iconSz . fontColor (barBtnFg theme)) glyph))
      tooltip resp tip
      pure (respClicked resp)
    barGhostBtn boxSz iconSz fg glyph tip = do
      resp <- styled (ghostButtonStyle fg) (buttonContentWith' (tight . fixedWH boxSz boxSz . alignCenter . alignMiddle) (svgIconWith (fixedWH iconSz iconSz . fontColor fg) glyph))
      tooltip resp tip
      pure (respClicked resp)

findBarIcon, gotoBarIcon, wholeWordIcon, prevMatchIcon, nextMatchIcon, barCloseIcon :: Svg
findBarIcon =
  barSvg
    "<svg viewBox='0 0 16 16' fill='none' stroke='currentColor' stroke-width='1.6' stroke-linecap='round'>\
    \<circle cx='6.5' cy='6.5' r='4.3'/><line x1='10' y1='10' x2='14' y2='14'/></svg>"
gotoBarIcon =
  barSvg
    "<svg viewBox='0 0 16 16' fill='none' stroke='currentColor' stroke-width='1.5' stroke-linecap='round'>\
    \<line x1='6' y1='2.5' x2='4.5' y2='13.5'/><line x1='11.5' y1='2.5' x2='10' y2='13.5'/>\
    \<line x1='2.5' y1='6' x2='13.5' y2='6'/><line x1='2' y1='10' x2='13' y2='10'/></svg>"
wholeWordIcon =
  barSvg
    "<svg viewBox='0 0 16 16' fill='none' stroke='currentColor' stroke-width='1.3' stroke-linecap='round' stroke-linejoin='round'>\
    \<path d='M2.5 11.5 L2.5 13.5 L13.5 13.5 L13.5 11.5'/>\
    \<path d='M3.5 9.5 L5.5 3.5 L7.5 9.5'/><line x1='4.2' y1='7.5' x2='6.8' y2='7.5'/>\
    \<path d='M9.5 3.5 L9.5 9.5 M9.5 6.3 C10.3 5.5 12.2 5.6 12.2 7.5 C12.2 9.4 10.3 9.7 9.5 8.8'/></svg>"
prevMatchIcon =
  barSvg
    "<svg viewBox='0 0 16 16' fill='none' stroke='currentColor' stroke-width='1.5' stroke-linecap='round' stroke-linejoin='round'>\
    \<polyline points='3.5,10 8,5.5 12.5,10'/></svg>"
nextMatchIcon =
  barSvg
    "<svg viewBox='0 0 16 16' fill='none' stroke='currentColor' stroke-width='1.5' stroke-linecap='round' stroke-linejoin='round'>\
    \<polyline points='3.5,6 8,10.5 12.5,6'/></svg>"
barCloseIcon =
  barSvg
    "<svg viewBox='0 0 16 16' fill='none' stroke='currentColor' stroke-width='1.5' stroke-linecap='round'>\
    \<line x1='4' y1='4' x2='12' y2='12'/><line x1='12' y1='4' x2='4' y2='12'/></svg>"

barSvg :: ByteString -> Svg
barSvg = either (error . ("Ned.View.Chrome: icon did not parse: " <>)) id . parseSvg

--------------------------------------------------------------------------------
-- Status bar
--------------------------------------------------------------------------------

statusBar :: App -> NanoUI ()
statusBar app = do
  theme <- uiTheme
  let sep = labelWith (tight . fontSizeScale 0.84 . fontColor (themeSeparator theme)) "\x00B7"
      meta = tight . fontSizeScale 0.86
      ds = frontDiagnostics app
      errs = length [() | d <- ds, diagSeverity d == 1]
      warns = length [() | d <- ds, diagSeverity d == 2]
      lineCountTxt =
        let n = B.lineCount buf
         in showT n <> (if n == 1 then " line" else " lines")
  rowWith (padXY 10 0 . tight . gap 8 . fillW . fixedH statusBarHeight . itemsCenter) $ do
    for_ (edVim ed) $ \v -> do
      let mc = vimModeColor theme (vimMode v)
          pill = panelStyle (background (withAlpha mc 0.16) . borderColor (withAlpha mc 0.42) . borderWidth 1 . cornerRadius 4)
      styled pill . panelWith (padXY 7 2 . tight) $
        labelWith (tight . fontBold . fontSizeScale 0.78 . fontColor mc) (vimLabel v)
      let pending = vimPending v
      unless (T.null pending) $ labelWith (meta . fontMono) (if ":" `T.isPrefixOf` pending then pending else T.replace " " "SPC " pending)
    when (errs > 0) $
      labelWith (meta . fontSemiBold . fontTabular . fontColor (colDiagnostic 1)) ("\x25CF " <> showT errs)
    when (warns > 0) $
      labelWith (meta . fontSemiBold . fontTabular . fontColor (colDiagnostic 2)) ("\x25B2 " <> showT warns)
    labelWith (fillW . minW 0 . singleLine . ellipsisEnd . meta . fontMuted) (appStatus app)
    rowWith (tight . gap 4 . itemsCenter) $ do
      labelWith (meta . fontSemiBold) (docName doc)
      when (docDirty doc) $ labelWith (meta . fontColor (themeYellow theme)) "\x2022"
    sep
    labelWith (meta . fontTabular) ("Ln " <> showT (ln + 1) <> ", Col " <> showT (col + 1))
    labelWith (meta . fontMuted . fontTabular) lineCountTxt
    sep
    labelWith (meta . fontMuted) (langName (edLang ed))
    labelWith (meta . fontMuted) (if B.usesTabs buf then "Tabs" else "Spaces")
    labelWith (meta . fontMuted) (showT (formatEol (appFormat app)))
    when (formatBom (appFormat app)) $ labelWith (meta . fontMuted) "BOM"
    when (zoomed /= 100) $ labelWith (meta . fontMuted . fontTabular) (showT zoomed <> "%")
  where
    ed = appEditor app
    buf = edBuffer ed
    doc = activeDoc app
    zoomed = round (edFontSize ed / cfgBufferFontSize (appConfig app) * 100) :: Int
    (ln, col) = B.cursorPosition buf
