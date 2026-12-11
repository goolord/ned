-- | Top-level window view: nested tree/editor pane grids, bars, hover/Markdown views, and overlays.
module Ned.View
  ( appView
  , blankView
  , tracedView
  , parseLocalFileLink
  ) where

import Control.Applicative ((<|>))
import Control.Monad (join, unless, void, when)
import Data.Char (isDigit, isSpace, toLower, toUpper)
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, intercalate)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.NanoRope.Measured as Rope
import Data.Traversable (mapAccumL)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTime)
import NanoUI
import NanoUI.Backend.Sdl (openUrl)
import NanoUI.Chrome (captionBarHeight)
import NanoUI.Markdown (Block (CodeBlock), MarkdownConfig (..), MarkdownDoc, appendMarkdown, defaultMarkdownConfig, markdownConfigured, parseMarkdown)
import NanoUI.Widgets.PaneGrid (GridAxis (..))
import qualified NanoUI.Widgets.PaneGrid as G (GridNode (..))
import Ned.App.Commands
import Ned.App.Frame
import Ned.App.State
import qualified Ned.App.State as S
import Ned.App.Workspace (WorkspaceAction (..))
import qualified Ned.Buffer as B
import Ned.Complete (noContextual)
import Ned.Complete.Config (configContextual, isConfigFile)
import Ned.Complete.Tags (Tags, noTags, watchTags)
import Ned.Config (Config (..), watchConfig)
import Ned.Editor (Editor (..))
import Ned.Editor.Vim (Vim (..))
import Ned.FileTree (FileTree (..), minTreeWidth, rootName)
import Ned.Highlight (Lang, LexState (LexNormal), Span (..), TokenKind (TokPlain), langName, languageNamed, lexLine, plainText)
import Ned.Lsp (Diagnostic (..), severityName, uriPath)
import Ned.Picker (Item (..))
import Ned.Theme (colDiagnostic, colPreview, modalSurface, paneChrome, tokenColor, tokenWeight)
import Ned.View.Chrome
import Ned.View.CommandPalette (commandPaletteOverlay)
import Ned.View.Editor (editorView)
import Ned.View.Picker (pickerOverlay)
import Ned.View.SplitGrid
import Ned.View.Tree (fileTreePanel)
import Ned.View.Workspace (workspaceOverlay)
import Ned.Widget (smoothScrollTime)
import System.Directory (doesFileExist)
import System.FilePath (takeExtension)
import Text.Printf (printf)
import Text.Read (readMaybe)

--------------------------------------------------------------------------------
-- Main frame
--------------------------------------------------------------------------------

appView :: IORef App -> NanoUI ()
appView ref = do
  tuning <- getScrollTuning
  when (scrollSmoothMode tuning /= ScrollSmoothTrackpad || scrollSmoothTime tuning == 0) $
    setScrollTuning
      defaultScrollTuning
        { scrollSmoothTime = realToFrac smoothScrollTime
        , scrollSmoothMode = ScrollSmoothTrackpad
        }
  runVimRequests ref
  takeAnswers ref
  syncServer ref
  tags <- watchedTags ref
  reloadConfig ref
  trackWindow ref
  app0 <- readApp ref
  pollDialogs ref app0
  appChords ref app0

  when (isJust (appTabDrag app0)) (modifyApp ref rewindDrag)
  drawn <- windowBorder $ columnWith (grow . gap 0 . padAll 0) $ do
    titleBar ref app0
    separator

    app1 <- readApp ref
    Size winW winH <- inputWindowSize <$> askInput
    border <- windowBorderFor <$> askWindow
    let unblocked = not (modalUp app0) && T.null (appOpenMenu app1)
        topChrome = border + captionBarHeight + 1
        botChrome = border + editorBarHeight (appBar app1) + 1 + statusBarHeight
        workspaceRect = Rect border topChrome (max 0 (winW - 2 * border)) (max 0 (winH - topChrome - botChrome))
    treeResp <- liftIO (newIORef Nothing)
    edResps <- liftIO (newIORef [])
    dropTarget <- treeEditorGrid ref workspaceRect unblocked (treePane ref app1 unblocked treeResp) (editorPane ref app1 unblocked tags edResps)
    landHeldTabUi ref dropTarget
    app2 <- readApp ref

    scope $ liftIO (readIORef treeResp) >>= traverse_ (`contextMenu` treeMenu ref app2)
    edRespList <- liftIO (readIORef edResps)
    for_ [resp | (pid, resp) <- edRespList, pid == appPaneKey app2] (`contextMenu` editorMenu ref (edBuffer (appEditor app2)))

    editorBar ref app2
    separator
    statusBar =<< readApp ref
    scope $ for_ (appTabDrag app2) $ \h ->
      when (isNothing (htDrop h)) $
        tabGhost h (appDocs app2) dropTarget
    pure (editorSig app2)

  appP <- readApp ref
  (picker, picked) <- pickerOverlay (cfgBufferFontSize (appConfig appP)) (edFontSize (appEditor appP)) (appPicker appP)
  unless (isNothing (appPicker appP) && isNothing picker) $
    modifyApp ref (\a -> a {appPicker = picker})
  for_ picked $ \item -> openFile ref (itemLine item) (itemPath item)

  appPalette <- readApp ref
  (palette, chosenCommand) <- commandPaletteOverlay ref appPalette (appCommandPalette appPalette)
  unless (isNothing (appCommandPalette appPalette) && isNothing palette) $
    modifyApp ref (\a -> a {appCommandPalette = palette})
  for_ chosenCommand paletteCommandAction

  appWs <- readApp ref
  (workspaceModal, wsAction) <- workspaceOverlay (appWorkspaceModal appWs)
  unless (isNothing (appWorkspaceModal appWs) && isNothing workspaceModal) $
    modifyApp ref (\a -> a {appWorkspaceModal = workspaceModal})
  for_ wsAction $ \case
    WorkspaceOpen path -> openDirectory ref path
    WorkspaceBrowse -> openDirectoryDialog ref
    WorkspaceRemove path -> removeWorkspaceHistory ref path

  app3 <- readApp ref
  syncTitle ref app3
  unsavedModal ref app3

  appEnd <- readApp ref
  when (chromeSig appEnd /= chromeSig app0 || editorSig appEnd /= drawn) requestFrame

treePane :: IORef App -> App -> Bool -> IORef (Maybe Response) -> Rect -> NanoUI ()
treePane ref app1 unblocked respRef treeRect = do
  (resp, ft, opened, asked, switchWorkspace) <-
    fileTreePanel
      (\lay body -> withCursorShape UiCursorGrab (rowWith lay body))
      treeRect
      (isJust (edVim (appEditor app1)))
      (appTreeFocus app1 && not (appBarFocus app1) && unblocked)
      (appPath app1)
      (appTree app1)
  liftIO (writeIORef respRef (Just resp))
  modifyApp ref $ \a ->
    a
      { appTree = ft
      , appTreeFocus = appTreeFocus a || ftPressed ft
      , appBarFocus = appBarFocus a && not (ftPressed ft)
      }
  when switchWorkspace (openWorkspaceModal ref)
  shifted <- modShift . inputModifiers <$> askInput
  for_ opened $ \path -> do
    modifyApp ref (\a -> a {appTreeFocus = False})
    if shifted then openFile ref Nothing path else openHere ref path
  for_ asked (queueVimRequest ref)
  unless (null asked) requestFrame

editorPane :: IORef App -> App -> Bool -> Tags -> IORef [(Word64, Response)] -> Word64 -> Rect -> NanoUI ()
editorPane ref app1 unblocked tags respRef pid pRect =
  columnWith (grow . gap 0 . padAll 0) $ do
    -- Scope the optional tab strip so editor widget IDs stay stable when tabs appear/disappear.
    hasTabs <- scope $ do
      appTabs <- readApp ref
      case paneOf pid appTabs of
        Just pt | length (paneDocs pt) > 1 || not (null (appPanes appTabs)) -> do
          docTabs ref pid (pid == appPaneKey appTabs) pt pRect
          pure True
        _ -> pure False
    beforePress <- readApp ref
    inp <- askInput
    for_ (paneOf pid beforePress) $ \pt ->
      when
        ( pid /= appPaneKey beforePress
            && isJust (docMarkdownPreviewOf (paneFront pt))
            && pressedIn MouseLeft inp
            && rectContains pRect (inputMousePos inp)
        )
        (modifyApp ref (focusPane pid))
    appNow <- readApp ref
    for_ (paneOf pid appNow) $ \pt -> do
      let doc = paneFront pt
          sourceKey = fromMaybe (docKey doc) (docMarkdownPreviewOf doc)
          sourceDoc = find ((== sourceKey) . docKey) (appDocs appNow)
          ed0 = maybe (docEditor doc) docEditor sourceDoc
          focused = pid == appPaneKey appNow
          isPreview = isJust (docMarkdownPreviewOf doc)
          wantFocus = focused && not isPreview && not (appBarFocus app1) && not (appTreeFocus app1) && unblocked
          marks = if focused then findMarks appNow else (B.Matching False False, "")
          diags = if focused then diagnosticSpans appNow else []
          tabH = if hasTabs then 34 else 0
          edRect = Rect (rectX pRect) (rectY pRect + tabH) (rectW pRect) (max 1 (rectH pRect - tabH))
      when
        ( not isPreview
            && appRequestMarkdownPreview appNow == Just (docKey doc)
            && isNothing (findMarkdownPreview (docKey doc) appNow)
        ) $ modifyApp ref $ \a ->
          let (previewPaneKey, a1) = splitEditorPane pid AxisV False a
              previewDoc = Doc (appNextKey a1) ed0 Nothing (docFormat doc) (Just (docKey doc))
           in a1
                { appNextKey = appNextKey a1 + 1
                , appPanes = S.Pane previewPaneKey previewDoc [] [] : appPanes a1
                , appRequestMarkdownPreview = Nothing
                , appMarkdownPreview = True
                }
      (mResp, ed, caret) <- case docMarkdownPreviewOf doc of
        Just previewSource -> do
          markdownPreview ref previewSource ed0
          pure (Nothing, ed0, Rect 0 0 0 0)
        Nothing -> do
          contextual <-
            if focused && isConfigFile (appConfigPath appNow) (docPath doc)
              then configContextual <$> ensureFontFamilies ref
              else pure noContextual
          (resp, updated, caretRect') <- editorView edRect (docKey doc) focused wantFocus marks diags contextual (otherWords tags appNow) ed0
          pure (Just resp, updated, caretRect')
      for_ mResp $ \resp -> liftIO (modifyIORef' respRef (++ [(pid, resp)]))
      when (not isPreview && any (not . null . vimRequests) (edVim ed)) requestFrame
      when (not isPreview && edPressed ed && not focused) (modifyApp ref (focusPane pid))
      for_ mResp $ \_ ->
        modifyApp ref $ \a ->
          let a' = onPane pid (\p -> p {paneFront = (paneFront p) {docEditor = ed}}) a
           in a'
                { appBarFocus = appBarFocus a' && not (edPressed ed)
                , appTreeFocus = appTreeFocus a' && not (edPressed ed)
                }
      when (focused && not isPreview) (hoverPopup ref caret)

unsavedModal :: IORef App -> App -> NanoUI ()
unsavedModal ref app = do
  let (question, ask) = maybe ("", "") (pendingQuestion app) (appPending app)
  (closeResp, _) <- styled modalSurface . modal' (constVar (isJust (appPending app))) "Unsaved changes" $ do
    labelWith fillW question
    labelWith (fillW . fontMuted) ask
    rowWith (fillW . gap 8 . itemsCenter . justifyEnd) $ do
      whenM (styled subtle (button "Cancel")) (modifyApp ref (\a -> a {appPending = Nothing}))
      whenM (styled destructive (button "Discard")) $ do
        modifyApp ref (\a -> a {appPending = Nothing})
        traverse_ (runPending ref) (appPending app)
  when (respClicked closeResp) (modifyApp ref (\a -> a {appPending = Nothing}))

--------------------------------------------------------------------------------
-- Hover, Markdown preview, and diagnostics
--------------------------------------------------------------------------------

hoverPopup :: IORef App -> Rect -> NanoUI ()
hoverPopup ref caret = do
  a <- readApp ref
  uiSize <- uiFontSize
  let shown = case appHover a of
        Just (at, tip) | at == hoverAt a -> Just tip
        _ -> Nothing
      bareScroll = defaultScrollConfig {scrollBare = True}
      hoverSize = max 12 (uiSize * 0.92)
  (resp, clicked) <-
    styled modalSurface $
      popupWith' (constVar (isJust shown)) (defaultPopupConfig (AnchorRect caret)) {popupPlacement = PlacementBelow} (fixedW 560 . maxH 420 . padXY 4 4) $
        case shown of
          Just (TipDoc doc) ->
            scrollConfigured bareScroll (fillW . padXY 4 2) $
              markdownConfigured (appMarkdownLayout a) (codeColoured (appMarkdownCodeCache a) hoverSize (edLang (appEditor a))) {mdText = fontSize hoverSize} doc
          Just (TipDiagnostics ds) ->
            Nothing
              <$ scrollConfigured
                bareScroll
                (padXY 4 2 . tight . gap 10 . fillW)
                (sequence_ (intercalate [separator] (map ((: []) . diagnosticTip hoverSize) ds)))
          Nothing -> pure Nothing
  for_ (join clicked) (openMarkdownLink ref)
  when (respClicked resp || (isJust (appHover a) && isNothing shown)) (modifyApp ref (\a' -> a' {appHover = Nothing}))

-- | Parse a @file:\/\/@ Markdown link targeting a local editable file (with an
-- optional 1-based line fragment such as @#L42@ or @#42@), returning the file
-- path and 0-based line index. Browser-rendered documents (HTML, PDF, images)
-- return 'Nothing' so they open via the system URL handler instead.
parseLocalFileLink :: Text -> Maybe (FilePath, Maybe Int)
parseLocalFileLink url = do
  let (beforeFrag, fragWithHash) = T.breakOn "#" url
      baseUri = T.takeWhile (/= '?') beforeFrag
  path <- uriPath baseUri
  when (map toLower (takeExtension path) `elem` externalFileExts) Nothing
  let frag = T.drop 1 fragWithHash
      digits = T.takeWhile isDigit (fromMaybe frag (T.stripPrefix "L" frag <|> T.stripPrefix "l" frag))
      mLine = case readMaybe (T.unpack digits) of
        Just n | n > 0 -> Just (n - 1)
        _ -> Nothing
  pure (path, mLine)
  where
    externalFileExts = [".html", ".htm", ".xhtml", ".svg", ".pdf", ".png", ".jpg", ".jpeg", ".gif", ".webp", ".bmp", ".ico"]

-- | Open a clicked Markdown link: existing local source files open inside ned
-- (jumping to the target line if present); web URLs and HTML docs open with the
-- platform handler.
openMarkdownLink :: IORef App -> Text -> NanoUI ()
openMarkdownLink ref url = case parseLocalFileLink url of
  Just (path, mLine) -> do
    exists <- liftIO (doesFileExist path)
    if exists
      then do
        a0 <- readApp ref
        a1 <- liftIO (openPath InNewTab mLine path a0)
        liftIO (writeIORef ref a1 {appHover = Nothing})
        requestFrame
      else openExternal
  Nothing -> openExternal
  where
    openExternal = do
      opened <- liftIO (openUrl url)
      setStatus ref (if opened then "Opened link" else "Could not open link")

diagnosticTip :: Float -> Diagnostic -> NanoUI ()
diagnosticTip size d =
  rowWith (tight . gap 10 . fillW) $ do
    box (fixedW 2 . fillH) (colDiagnostic (diagSeverity d))
    columnWith (tight . gap 3 . grow) $ do
      labelWith (tight . fontSemiBold . fontSize (size * 0.9) . fontColor (colDiagnostic (diagSeverity d))) (titleCase (severityName (diagSeverity d)))
      void (richTextWith (tight . fillW . fontMono . fontSize (size * 0.94)) [inlineText (T.replace "\t" "    " (T.stripEnd (diagMessage d)))])
  where
    titleCase t = case T.uncons t of
      Nothing -> t
      Just (c, rest) -> T.cons (toUpper c) rest

codeColoured :: IORef (Map (Text, Text) [Inline]) -> Float -> Lang -> MarkdownConfig
codeColoured codeCache codeSize lang =
  defaultMarkdownConfig
    { mdBlock = \own -> \case
        CodeBlock info code ->
          let name = T.takeWhile (not . isSpace) info
              fenced = if T.null name then lang else fromMaybe plainText (languageNamed name)
           in Nothing <$ codeBlock codeCache codeSize name fenced code
        b -> own b
    }

codeBlock :: IORef (Map (Text, Text) [Inline]) -> Float -> Text -> Lang -> Text -> NanoUI ()
codeBlock codeCache codeSize name lang code = do
  theme <- uiTheme
  pieces <- cachedCodePieces codeCache lang code
  let copyBtn =
        whenM (styled subtle (buttonWith (padXY 6 1 . fontSize (max 10 (codeSize * 0.8))) "Copy")) $
          void (setClipboard code)
  styled (panelStyle (background (styleBg (themeInput theme)) . borderColor (themeSeparator theme) . cornerRadius 6)) $
    panelWith (padXY 10 8 . gap 6 . fillW) $
      if T.null name
        then rowWith (tight . fillW . gap 8 . itemsStart) $ do
          void (richTextWith (tight . grow . fontMono . fontSize codeSize) pieces)
          copyBtn
        else do
          scope $ rowWith (tight . fillW . itemsCenter . justifyBetween) $ do
            labelWith (tight . fontMuted . fontSize (max 10 (codeSize * 0.8))) name
            copyBtn
          void (richTextWith (tight . fillW . fontMono . fontSize codeSize) pieces)

cachedCodePieces :: IORef (Map (Text, Text) [Inline]) -> Lang -> Text -> NanoUI [Inline]
cachedCodePieces cacheRef lang code = liftIO $ do
  m <- readIORef cacheRef
  let k = (langName lang, code)
  case Map.lookup k m of
    Just pieces -> pure pieces
    Nothing -> do
      let pieces = codePieces lang code
          m' = if Map.size m >= 512 then Map.singleton k pieces else Map.insert k pieces m
      writeIORef cacheRef m'
      pure pieces

markdownPreview :: IORef App -> Int -> Editor -> NanoUI ()
markdownPreview ref key ed = do
  app <- readApp ref
  let buf = edBuffer ed
      sz = edFontSize ed
      cfg = (codeColoured (appMarkdownCodeCache app) sz (edLang ed)) {mdText = fontSize sz}
  (source, doc) <- cachedMarkdown ref key (B.bufVersion buf) (Rope.toText (B.bufRope buf))
  let blocks = appMarkdownLayout app
  styled (pageColor colPreview) $
    if T.null (T.strip source)
      then scrollWith (grow . fillW . padXY 20 14) $
        labelWith (fillW . fontMuted . fontSize sz) "Write Markdown in the editor to see it here."
      else do
        clicked <- scrollWith (grow . fillW . padXY 20 14) (markdownConfigured blocks cfg doc)
        for_ clicked (openMarkdownLink ref)

cachedMarkdown :: IORef App -> Int -> Int -> Text -> NanoUI (Text, MarkdownDoc)
cachedMarkdown ref key version source = do
  app <- readApp ref
  case Map.lookup key (appMarkdownCache app) of
    Just (cachedVersion, cachedSource, cachedDoc)
      | cachedVersion == version -> pure (cachedSource, cachedDoc)
      | otherwise ->
          store $
            if cachedSource == source
              then cachedDoc
              else
                if cachedSource `T.isPrefixOf` source
                  then appendMarkdown (T.drop (T.length cachedSource) source) cachedDoc
                  else parseMarkdown source
    _ -> store (parseMarkdown source)
  where
    store doc = do
      modifyApp ref (\a -> a {appMarkdownCache = Map.insert key (version, source, doc) (appMarkdownCache a)})
      pure (source, doc)

codePieces :: Lang -> Text -> [Inline]
codePieces lang = intercalate [inlineText "\n"] . snd . mapAccumL line LexNormal . T.lines . T.replace "\t" "    "
  where
    line st t = let (spans, st') = lexLine lang st t in (st', pieces t spans)
    pieces t [] = [piece TokPlain t | not (T.null t)]
    pieces t (Span n kind : rest) = let (seg, t') = T.splitAt n t in piece kind seg : pieces t' rest
    piece kind = inlineWith (fontColor (tokenColor kind) . fontWeight (tokenWeight kind))

blankView :: NanoUI ()
blankView = label "blank"

tracedView :: FilePath -> NanoUI () -> NanoUI ()
tracedView file body = do
  inp <- askInput
  t0 <- liftIO getMonotonicTime
  body
  t1 <- liftIO getMonotonicTime
  let Size w h = inputWindowSize inp
  liftIO (appendFile file (printf "%.4f %.0f %.0f %.3f\n" t0 w h ((t1 - t0) * 1000)))

watchedTags :: IORef App -> NanoUI Tags
watchedTags ref = do
  app <- readApp ref
  let root = ftRoot (appTree app)
  useStream (appTagsWatch app) root noTags (watchTags root)

trackWindow :: IORef App -> NanoUI ()
trackWindow ref = do
  startedVar <- useVar False
  started <- readVar startedVar
  win <- askWindow
  app <- readApp ref
  let layout = appLayout app
  if not started
    then do
      writeVar startedVar True
      when (layoutMaximized layout) maximizeWindow
    else unless (winMinimized win) $ do
      let !nextMax = winMaximized win
          !nextSize = if nextMax || winFullscreen win then layoutSize layout else winSize win
      when (layoutMaximized layout /= nextMax || layoutSize layout /= nextSize) $
        modifyApp ref $ \a ->
          a
            { appLayout =
                (appLayout a)
                  { layoutMaximized = nextMax
                  , layoutSize = nextSize
                  }
            }

reloadConfig :: IORef App -> NanoUI ()
reloadConfig ref = do
  app <- readApp ref
  for_ (appConfigPath app) $ \path -> do
    (seen, reading) <- useStream (appConfigWatch app) path (0, Nothing) $ \update ->
      watchConfig path (\r -> update (\(n, _) -> (n + 1, Just r)))
    when (seen /= appConfigSeen app) $ do
      modifyApp ref (\a -> a {appConfigSeen = seen})
      for_ reading (takeReading ref)

--------------------------------------------------------------------------------
-- Zero-lag split grids
--------------------------------------------------------------------------------

treeEditorGrid :: IORef App -> Rect -> Bool -> (Rect -> NanoUI ()) -> (Word64 -> Rect -> NanoUI ()) -> NanoUI (Maybe SplitDrop)
treeEditorGrid ref area unblocked treePaneView editorPaneView = do
  inp <- askInput
  app <- readApp ref
  if not (appTreeShown app)
    then do
      case appSplitDrag app of
        SplitDragOuterDivider -> modifyApp ref (\a -> a {appSplitDrag = SplitDragNone})
        SplitDragTreeHeader {} -> modifyApp ref (\a -> a {appSplitDrag = SplitDragNone})
        _ -> pure ()
      editorGrid ref area unblocked editorPaneView
    else do
      let mouse@(V2 mx my) = inputMousePos inp
          released = releasedIn MouseLeft inp || not (heldIn MouseLeft inp)
          (ax, treeFirst, savedRatio) = outerOrientation (layoutOuterGrid (appLayout app))
          treeW0 = layoutTreeWidth (appLayout app)
          (treeRect, divRect, edRect, dA0, ratio) = outerLayout area ax treeFirst treeW0 savedRatio
          syncedNode = outerGridNode ax treeFirst ratio
          headerDragRect = Rect (rectX treeRect) (rectY treeRect) (max 0 (rectW treeRect - 30)) 33
      when (layoutOuterGrid (appLayout app) /= Just syncedNode) $
        modifyApp ref (\a -> a {appLayout = (appLayout a) {layoutOuterGrid = Just syncedNode}})
      when (unblocked && pressedIn MouseLeft inp && appSplitDrag app == SplitDragNone) $
        if rectContains divRect mouse
          then modifyApp ref (\a -> a {appSplitDrag = SplitDragOuterDivider})
          else when (rectContains headerDragRect mouse) $
            modifyApp ref (\a -> a {appSplitDrag = SplitDragTreeHeader mouse False})
      appDrag <- readApp ref
      (treeRect', edRect', dA', dropOverlay) <- case appSplitDrag appDrag of
        SplitDragOuterDivider
          | not unblocked || released ->
              (treeRect, edRect, dA0, Nothing) <$ (modifyApp ref (\a -> a {appSplitDrag = SplitDragNone}) >> requestFrame)
          | otherwise -> do
              let (dA, rNew) = dragSplit ax area minTreeWidth minTreeWidth mouse
                  usable = max 0 ((if ax == AxisV then rectW area else rectH area) - dividerW)
                  dTree = if treeFirst then dA else max 0 (usable - dA)
                  (tR, _, eR, dA1, _) = outerLayout area ax treeFirst dTree rNew
              modifyApp ref $ \a ->
                a {appLayout = (appLayout a) {layoutTreeWidth = if ax == AxisV then dTree else treeW0, layoutOuterGrid = Just (outerGridNode ax treeFirst rNew)}}
              requestFrame
              pure (tR, eR, dA1, Nothing)
        SplitDragTreeHeader (V2 px py) moved0
          | not unblocked ->
              (treeRect, edRect, dA0, Nothing) <$ modifyApp ref (\a -> a {appSplitDrag = SplitDragNone})
          | released -> do
              let moved = moved0 || (mx - px) * (mx - px) + (my - py) * (my - py) >= 25
              when moved $ do
                let (dropAx, dropFirst, _) = outerDropTarget area treeW0 mouse
                    (_, _, _, _, dropRatio) = outerLayout area dropAx dropFirst treeW0 0.3
                modifyApp ref (\a -> a {appLayout = (appLayout a) {layoutOuterGrid = Just (outerGridNode dropAx dropFirst dropRatio)}})
                requestFrame
              modifyApp ref (\a -> a {appSplitDrag = SplitDragNone})
              pure (treeRect, edRect, dA0, Nothing)
          | otherwise -> do
              let moved = moved0 || (mx - px) * (mx - px) + (my - py) * (my - py) >= 25
                  (_, _, dropRect) = outerDropTarget area treeW0 mouse
              when (moved /= moved0) $ modifyApp ref (\a -> a {appSplitDrag = SplitDragTreeHeader (V2 px py) moved})
              pure (treeRect, edRect, dA0, if moved then Just dropRect else Nothing)
        _ -> pure (treeRect, edRect, dA0, Nothing)
      appNow <- readApp ref
      let draggingDiv = appSplitDrag appNow == SplitDragOuterDivider
          treeCell = withKey treePaneId $ clipBox (grow . gap 0 . padAll 0) (treePaneView treeRect')
          edCell = withKey editorPaneId $ clipBox (grow . gap 0 . padAll 0) (editorGrid ref edRect' unblocked editorPaneView)
      dropRes <- styled paneChrome $
        if treeFirst
          then snd <$> renderSplit ax dA' draggingDiv treeCell edCell
          else fst <$> renderSplit ax dA' draggingDiv edCell treeCell
      for_ dropOverlay $ \z -> scope (drawDragGhost mouse (rootName (appTree appNow)) (Just z))
      pure dropRes

editorGrid :: IORef App -> Rect -> Bool -> (Word64 -> Rect -> NanoUI ()) -> NanoUI (Maybe SplitDrop)
editorGrid ref area unblocked editorPaneView = do
  inp <- askInput
  app0 <- readApp ref
  let mouse = inputMousePos inp
      released = releasedIn MouseLeft inp || not (heldIn MouseLeft inp)
      grid0 = if null (appPanes app0) then G.Pane (appPaneKey app0) else appEditorGrid app0
      (_, divs0) = layoutSplitTree minTreeWidth grid0 area
  when (unblocked && pressedIn MouseLeft inp && appSplitDrag app0 == SplitDragNone) $
    for_ (find (flip rectContains mouse . divBand) divs0) $ \d ->
      modifyApp ref (\a -> a {appSplitDrag = SplitDragInnerDivider (divId d)})
  app1 <- readApp ref
  grid1 <- case appSplitDrag app1 of
    SplitDragInnerDivider sid
      | not unblocked || released ->
          grid0 <$ (modifyApp ref (\a -> a {appSplitDrag = SplitDragNone}) >> requestFrame)
      | Just d <- find ((== sid) . divId) divs0 -> do
          let (_, rNew) = dragSplit (divAxis d) (divRegion d) (divMinA d) (divMinB d) mouse
              g' = setSplitRatio sid rNew grid0
          modifyApp ref (\a -> a {appEditorGrid = g'})
          requestFrame
          pure g'
      | otherwise -> grid0 <$ modifyApp ref (\a -> a {appSplitDrag = SplitDragNone})
    _ -> pure grid0
  let (paneRects, divs) = layoutSplitTree minTreeWidth grid1 area
      draggingSid = case appSplitDrag app1 of SplitDragInnerDivider s -> s; _ -> 0
      renderNode = \case
        G.Pane pid -> withKey pid $ clipBox (grow . gap 0 . padAll 0) (editorPaneView pid (Map.findWithDefault area pid paneRects))
        G.Split sid ax _ a b ->
          let dA = maybe 0 divExtent (find ((== sid) . divId) divs)
           in withKey sid $ void (renderSplit ax dA (draggingSid == sid) (renderNode a) (renderNode b))
        G.PaneTabs _ _ act -> renderNode (G.Pane act)
  styled paneChrome (renderNode grid1)
  appAfter <- readApp ref
  pure $ case appTabDrag appAfter of
    Just h | isNothing (htDrop h) -> resolvePaneDrop area paneRects (htPos h)
    _ -> Nothing

tabGhost :: HeldTab -> [Doc] -> Maybe SplitDrop -> NanoUI ()
tabGhost held docs target =
  drawDragGhost (htPos held) (maybe "Untitled" docName (find ((== htDoc held) . docKey) docs)) (sdRect <$> target)
