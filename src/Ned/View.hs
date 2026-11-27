-- | Top-level window view: nested tree/editor pane grids, bars, hover/Markdown views, and overlays.
module Ned.View
  ( appView
  , blankView
  , tracedView
  ) where

import Control.Applicative ((<|>))
import Control.Monad (unless, void, when)
import Data.Char (isSpace, toUpper)
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, intercalate)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Primitive.SmallArray (smallArrayFromList)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.NanoRope.Measured as Rope
import Data.Traversable (mapAccumL)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTime)
import NanoUI
import NanoUI.Backend.Sdl (openUrl)
import NanoUI.Markdown (Block (CodeBlock), MarkdownConfig (..), MarkdownDoc, appendMarkdown, defaultMarkdownConfig, markdownConfigured, parseMarkdown)
import NanoUI.Widgets.Custom (DrawOp (..), drawingVersioned)
import NanoUI.Widgets.PaneGrid
  ( GridAxis (..)
  , PaneGridConfig (..)
  , PaneGridCtx (..)
  , PaneGridDrop
  , PaneGridResponse (..)
  , PaneTree (..)
  , PaneView (..)
  , defaultPaneGridConfig
  , paneDragHandle
  , paneGrid
  , pgdRect
  )
import qualified NanoUI.Widgets.PaneGrid as G (GridNode (..))
import Ned.App.Commands
import Ned.App.Frame
import Ned.App.State
import qualified Ned.App.State as S
import Ned.App.Workspace (WorkspaceAction (..))
import qualified Ned.Buffer as B
import Ned.Complete.Tags (Tags, noTags, watchTags)
import Ned.Config (Config (..), watchConfig)
import Ned.Editor (Editor (..))
import Ned.Editor.Vim (Vim (..))
import Ned.FileTree (FileTree (..), minTreeWidth, rootName)
import Ned.Highlight (Lang, LexState (LexNormal), Span (..), TokenKind (TokPlain), languageNamed, lexLine, plainText)
import Ned.Lsp (Diagnostic (..), severityName)
import Ned.Picker (Item (..))
import Ned.Theme (colDiagnostic, colMenu, colPreview, modalSurface, paneChrome, tokenColor, tokenWeight)
import Ned.View.Chrome
import Ned.View.CommandPalette (commandPaletteOverlay)
import Ned.View.Editor (editorView)
import Ned.View.Picker (pickerOverlay)
import Ned.View.Tree (fileTreePanel)
import Ned.View.Workspace (workspaceOverlay)
import Text.Printf (printf)

--------------------------------------------------------------------------------
-- Main frame
--------------------------------------------------------------------------------

appView :: IORef App -> NanoUI ()
appView ref = do
  runVimRequests ref
  takeAnswers ref
  syncServer ref
  tags <- watchedTags ref
  reloadConfig ref
  trackWindow ref
  app0 <- readApp ref
  pollDialogs ref app0
  appChords ref app0

  modifyApp ref rewindDrag
  drawn <- windowBorder $ columnWith (grow . gap 0 . padAll 0) $ do
    titleBar ref app0
    separator

    app1 <- readApp ref
    let unblocked = not (modalUp app0) && T.null (appOpenMenu app1)
    treeResp <- liftIO (newIORef Nothing)
    edResps <- liftIO (newIORef [])
    gridResp <- treeEditorGrid ref (treePane ref app1 unblocked treeResp) (editorPane ref app1 unblocked tags edResps)
    landHeldTabUi ref (gridResp >>= pgrDropTarget)
    app2 <- readApp ref

    scope $ liftIO (readIORef treeResp) >>= traverse_ (`contextMenu` treeMenu ref app2)
    edRespList <- liftIO (readIORef edResps)
    for_ [resp | (pid, resp) <- edRespList, pid == appPaneKey app2] (`contextMenu` editorMenu ref (edBuffer (appEditor app2)))

    editorBar ref app2
    separator
    statusBar =<< readApp ref
    scope $ for_ (appTabDrag app2) $ \h ->
      when (isNothing (htDrop h)) $
        tabGhost h (appDocs app2) (gridResp >>= pgrDropTarget)
    pure (editorSig app2)

  appP <- readApp ref
  (picker, picked) <- pickerOverlay (cfgBufferFontSize (appConfig appP)) (edFontSize (appEditor appP)) (appPicker appP)
  modifyApp ref (\a -> a {appPicker = picker})
  for_ picked $ \item -> openFile ref (itemLine item) (itemPath item)

  appPalette <- readApp ref
  (palette, chosenCommand) <- commandPaletteOverlay ref appPalette (appCommandPalette appPalette)
  modifyApp ref (\a -> a {appCommandPalette = palette})
  for_ chosenCommand paletteCommandAction

  appWs <- readApp ref
  (workspaceModal, wsAction) <- workspaceOverlay (appWorkspaceModal appWs)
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

treePane :: IORef App -> App -> Bool -> IORef (Maybe Response) -> PaneGridCtx -> NanoUI PaneView
treePane ref app1 unblocked respRef pctx = do
  (resp, ft, opened, asked, switchWorkspace) <-
    fileTreePanel
      (paneDragHandle pctx)
      (isJust (edVim (appEditor app1)))
      (appTreeFocus app1 && not (appBarFocus app1) && unblocked)
      (appPath app1)
      (appTree app1)
  liftIO (writeIORef respRef (Just resp))
  let Rect _ _ treeW _ = pgcRect pctx
  modifyApp ref $ \a ->
    a
      { appTree = ft
      , appLayout = if treeW > 0 then (appLayout a) {layoutTreeWidth = treeW} else appLayout a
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
  pure (PaneView (rootName ft) False)

editorPane :: IORef App -> App -> Bool -> Tags -> IORef [(Word64, Response)] -> Word64 -> PaneGridCtx -> NanoUI PaneView
editorPane ref app1 unblocked tags respRef pid pctx =
  columnWith (grow . gap 0 . padAll 0) $ do
    -- Scope the optional tab strip so editor widget IDs stay stable when tabs appear/disappear.
    scope $ do
      appTabs <- readApp ref
      for_ (paneOf pid appTabs) $ \pt ->
        when (length (paneDocs pt) > 1 || not (null (appPanes appTabs))) (docTabs ref pid (pid == appPaneKey appTabs) pt (pgcRect pctx))
    beforePress <- readApp ref
    inp <- askInput
    for_ (paneOf pid beforePress) $ \pt ->
      when
        ( pid /= appPaneKey beforePress
            && isJust (docMarkdownPreviewOf (paneFront pt))
            && pressedIn MouseLeft inp
            && rectContains (pgcRect pctx) (inputMousePos inp)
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
      when
        ( not isPreview
            && appRequestMarkdownPreview appNow == Just (docKey doc)
            && isNothing (findMarkdownPreview (docKey doc) appNow)
        ) $ do
          when (pgcMaximized pctx) (pgcRestore pctx)
          previewPaneKey <- pgcSplit pctx AxisV
          let previewDoc = Doc (appNextKey appNow) ed0 Nothing (docFormat doc) (Just (docKey doc))
          modifyApp ref $ \a ->
            a
              { appNextKey = appNextKey a + 1
              , appPanes = S.Pane previewPaneKey previewDoc [] [] : appPanes a
              , appRequestMarkdownPreview = Nothing
              , appMarkdownPreview = True
              }
      (mResp, ed, caret) <- case docMarkdownPreviewOf doc of
        Just previewSource -> do
          markdownPreview ref previewSource ed0
          pure (Nothing, ed0, Rect 0 0 0 0)
        Nothing -> do
          (resp, updated, caretRect') <- editorView (docKey doc) focused wantFocus marks diags (otherWords tags appNow) ed0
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
    appClosed <- readApp ref
    when (appClosePane appClosed == Just pid) $ do
      pgcClose pctx
      modifyApp ref (\a -> a {appClosePane = Nothing})
    pure (PaneView (maybe T.empty (docName . paneFront) (paneOf pid appNow)) False)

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
  (resp, _) <-
    styled modalSurface $
      popupWith' (constVar (isJust shown)) (defaultPopupConfig (AnchorRect caret)) {popupPlacement = PlacementBelow} (fixedW 560 . maxH 420 . padXY 4 4) $
        for_ shown $ \case
          TipDoc doc ->
            scrollConfigured bareScroll (fillW . padXY 4 2) $
              void (markdownConfigured (appMarkdownLayout a) (codeColoured hoverSize (edLang (appEditor a))) {mdText = fontSize hoverSize} doc)
          TipDiagnostics ds ->
            scrollConfigured bareScroll (padXY 4 2 . tight . gap 10 . fillW) $
              sequence_ (intercalate [separator] (map ((: []) . diagnosticTip hoverSize) ds))
  when (respClicked resp || (isJust (appHover a) && isNothing shown)) (modifyApp ref (\a' -> a' {appHover = Nothing}))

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

codeColoured :: Float -> Lang -> MarkdownConfig
codeColoured codeSize lang =
  defaultMarkdownConfig
    { mdBlock = \own -> \case
        CodeBlock info code ->
          let name = T.takeWhile (not . isSpace) info
              fenced = if T.null name then lang else fromMaybe plainText (languageNamed name)
           in Nothing <$ codeBlock codeSize name fenced code
        b -> own b
    }

codeBlock :: Float -> Text -> Lang -> Text -> NanoUI ()
codeBlock codeSize name lang code = do
  theme <- uiTheme
  let copyBtn =
        whenM (styled subtle (buttonWith (padXY 6 1 . fontSize (max 10 (codeSize * 0.8))) "Copy")) $
          void (setClipboard code)
  styled (panelStyle (background (styleBg (themeInput theme)) . borderColor (themeSeparator theme) . cornerRadius 6)) $
    panelWith (padXY 10 8 . gap 6 . fillW) $
      if T.null name
        then rowWith (tight . fillW . gap 8 . itemsStart) $ do
          void (richTextWith (tight . grow . fontMono . fontSize codeSize) (codePieces lang code))
          copyBtn
        else do
          scope $ rowWith (tight . fillW . itemsCenter . justifyBetween) $ do
            labelWith (tight . fontMuted . fontSize (max 10 (codeSize * 0.8))) name
            copyBtn
          void (richTextWith (tight . fillW . fontMono . fontSize codeSize) (codePieces lang code))

markdownPreview :: IORef App -> Int -> Editor -> NanoUI ()
markdownPreview ref key ed = do
  let buf = edBuffer ed
      bufferText = Rope.toText (B.bufRope buf)
      sz = edFontSize ed
      cfg = (codeColoured sz (edLang ed)) {mdText = fontSize sz}
  (source, doc) <- cachedMarkdown ref key (B.bufVersion buf) bufferText
  blocks <- appMarkdownLayout <$> readApp ref
  styled (pageColor colPreview) $
    if T.null (T.strip source)
      then scrollWith (grow . fillW . padXY 20 14) $
        labelWith (fillW . fontMuted . fontSize sz) "Write Markdown in the editor to see it here."
      else do
        clicked <- scrollWith (grow . fillW . padXY 20 14) (markdownConfigured blocks cfg doc)
        for_ clicked $ \url -> do
          opened <- liftIO (openUrl url)
          setStatus ref (if opened then "Opened link" else "Could not open link")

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
    else unless (winMinimized win) $
      modifyApp ref $ \a ->
        a
          { appLayout =
              (appLayout a)
                { layoutMaximized = winMaximized win
                , layoutSize = if winMaximized win || winFullscreen win then layoutSize (appLayout a) else winSize win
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
-- Nested pane grids
--------------------------------------------------------------------------------

dividerW, paneSpacing, paneLeeway :: Float
dividerW = paneSpacing + 2 * paneLeeway
paneSpacing = 1
paneLeeway = 2

treeEditorGrid ::
  IORef App ->
  (PaneGridCtx -> NanoUI PaneView) ->
  (Word64 -> PaneGridCtx -> NanoUI PaneView) ->
  NanoUI (Maybe PaneGridResponse)
treeEditorGrid ref treePaneView editorPaneView = do
  winW <- windowWidth
  border <- windowBorderFor <$> askWindow
  app <- readApp ref
  innerResp <- liftIO (newIORef Nothing)
  let start = G.Split treeEditorSplit AxisV (treeShare (winW - 2 * border) (layoutTreeWidth (appLayout app))) (G.Pane treePaneId) (G.Pane editorPaneId)
      editorHost pctx = do
        if appTreeShown app
          then when (pgcMaximized pctx) (pgcRestore pctx)
          else unless (pgcMaximized pctx) (pgcMaximize pctx)
        resp <- editorGrid editorPaneView
        liftIO (writeIORef innerResp (Just resp))
        pure (PaneView "" False)
  outerResp <-
    styled paneChrome $
      paneGrid
        defaultPaneGridConfig
          { pgSpacing = paneSpacing
          , pgMinSize = minTreeWidth
          , pgLeeway = paneLeeway
          , pgPreserveDragSize = True
          , pgFixedPanes = (== treePaneId)
          , pgTree = InitialTree (layoutOuterGrid (appLayout app) <|> Just start)
          , pgFocusable = False
          , pgViewPane = \pid pctx -> if pid == treePaneId then treePaneView pctx else editorHost pctx
          }
  for_ (pgrTree outerResp) $ \gridTree ->
    modifyApp ref (\a -> a {appLayout = (appLayout a) {layoutOuterGrid = Just gridTree}})
  liftIO (readIORef innerResp)

treeEditorSplit :: Word64
treeEditorSplit = 3

editorGrid :: (Word64 -> PaneGridCtx -> NanoUI PaneView) -> NanoUI PaneGridResponse
editorGrid editorPaneView =
  styled paneChrome $
    paneGrid
      defaultPaneGridConfig
        { pgSpacing = paneSpacing
        , pgMinSize = minTreeWidth
        , pgLeeway = paneLeeway
        , pgPreserveDragSize = True
        , pgTree = InitialTree (Just (G.Pane editorPaneId))
        , pgFocusable = False
        , pgViewPane = editorPaneView
        }

tabGhost :: HeldTab -> [Doc] -> Maybe PaneGridDrop -> NanoUI ()
tabGhost held docs target = do
  theme <- uiTheme
  fm <- uiFontMetrics
  let V2 mx my = htPos held
      accent = themeAccent theme
      zone = pgdRect <$> target
      ghost = Rect (mx + 12) (my + 12) 124 28
      title = maybe "Untitled" (T.take 14 . docName) (find ((== htDoc held) . docKey) docs)
      version = contentKeyOf [keyPart title, keyPart (mx, my), keyPart (rectParts <$> zone)]
   in void $
        drawingVersioned version (pinAt 0 0 . grow . pointer PointerPass) $ \_ ->
          smallArrayFromList $
            maybe [] (\z -> [FillRect z (withAlpha accent 0.12), StrokeRoundedRect z 2 1 (withAlpha accent 0.75)]) zone
              <> [ FillRoundedRect ghost 4 (withAlpha colMenu 0.94)
                 , StrokeRoundedRect ghost 4 1 (withAlpha accent 0.7)
                 , DrawTextStyled
                     (mx + 20)
                     (my + 12 + (28 - fmLineHeight fm) / 2)
                     (TextFont 0 FontRegular WeightSemiBold FontStyleNormal DecorationNone False)
                     title
                     (styleFg (themePanel theme))
                 ]

rectParts :: Rect -> (Float, Float, Float, Float)
rectParts (Rect x y w h) = (x, y, w, h)

treeShare :: Float -> Float -> Float
treeShare usable treeW
  | room <= 0 = 0.5
  | otherwise = treeW / room
  where
    room = usable - dividerW
