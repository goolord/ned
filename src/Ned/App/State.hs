-- | Application state, pane/tab zipper operations, and derived queries.
module Ned.App.State
  ( App (..)
  , Doc (..)
  , Bar (..)
  , Pending (..)
  , PaletteState (..)
  , Placement (..)
  , Tip (..)
  , WindowLayout (..)
  , Pane (..)
  , HeldTab (..)
  , SplitDrag (..)
  , SplitDrop (..)
  , splitPaneIn
  , closePaneIn
  , splitEditorPane
  , newApp
  , openPath
  , openSettingsFilePath
  , openDirectoryPath
  , removeWorkspaceFromHistory

    -- * Panes
  , treePaneId
  , editorPaneId
  , paneOf
  , appAllPanes
  , focusPane
  , onPane
  , paneDocs

    -- * Tabs
  , appDocs
  , manyTabs
  , tabWith
  , findTab
  , activeDoc
  , selectDoc
  , stepDoc
  , newDoc
  , blankDoc
  , closeDoc
  , findMarkdownPreview
  , hasSeparateMarkdownPreview
  , mergeMarkdownPreview
  , mapOtherDocs
  , everyEditor
  , docName
  , docDirty

    -- * Tab dragging
  , holdTab
  , rewindDrag
  , landHeldTab

    -- * Queries
  , modalUp
  , findMarks
  , otherWords
  , titleFor
  , frontDiagnostics
  , hoverAt
  , diagnosticSpans
  , lspOffset
  ) where

import Control.Exception (IOException, try)
import Control.Monad (guard)
import qualified Data.ByteString as BS
import Data.IORef (IORef, newIORef)
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import NanoUI (DragHandle, DragPhase (..), Inline, Rect, Size (..), Stream, V2 (..), newStream)
import NanoUI.Backend.Sdl (FileDialogId)
import NanoUI.Markdown (MarkdownCache, MarkdownDoc, newMarkdownCache)
import NanoUI.Widgets.PaneGrid (GridAxis (..), GridNode)
import qualified NanoUI.Widgets.PaneGrid as G (GridNode (..))
import Ned.App.Workspace
  ( WorkspaceState (..)
  , normalizeWorkspacePath
  , recordWorkspacePath
  , removeWorkspaceEntry
  , removeWorkspacePath
  )
import qualified Ned.Buffer as B
import Ned.Complete (Source, buffersSource)
import Ned.Complete.Tags (Tags, tagSource)
import Ned.Config (Config (..), Reading, defaultConfigText)
import Ned.Editor
import Ned.Editor.Vim (Request, newVim)
import Ned.File
import Ned.FileTree (FileTree)
import qualified Ned.FileTree as FT
import Ned.Highlight (languageFor, plainText)
import Ned.Lsp (Diagnostic (..), Latest, Servers, fromUtf16, newLatest, newServers)
import Ned.Picker (Picker)
import Ned.Text (clamp)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getCurrentDirectory, makeAbsolute)
import System.FilePath (equalFilePath, takeDirectory, takeFileName)

--------------------------------------------------------------------------------
-- State types
--------------------------------------------------------------------------------

data Bar = BarNone | BarFind | BarGoto
  deriving (Eq)

-- | Destructive action awaiting confirmation when unsaved edits would be discarded.
data Pending
  = PendingClose Int
  | PendingReplace FilePath
  | PendingNew
  | PendingQuit

data PaletteState = PaletteState
  { paletteQuery :: !Text
  , paletteCursor :: !Int
  }
  deriving (Eq)

data Placement = InNewTab | InFrontTab
  deriving (Eq)

data Doc = Doc
  { docKey :: !Int
  , docEditor :: !Editor
  , docPath :: !(Maybe FilePath)
  , docFormat :: !FileFormat
  , docMarkdownPreviewOf :: !(Maybe Int) -- ^ Source tab key when this tab is a Markdown preview.
  }

-- | Tab zipper for a non-focused editor pane (the focused pane's zipper lives directly in 'App').
data Pane = Pane
  { paneKey :: !Word64
  , paneFront :: !Doc
  , paneBefore :: ![Doc] -- ^ Reversed (nearest tab first).
  , paneAfter :: ![Doc]
  }

data HeldTab = HeldTab
  { htDoc :: !Int
  , htFrom :: !Word64
  , htPos :: !V2
  , htPhase :: !DragPhase
  , htDrop :: !(Maybe (Word64, Int)) -- ^ Target @(paneId, insertionIndex)@, if over a strip/pane.
  }
  deriving (Eq)

data SplitDrag
  = SplitDragNone
  | SplitDragOuterDivider
  | SplitDragTreeHeader !V2 !Bool
  | SplitDragInnerDivider !Word64
  deriving (Eq, Show)

data SplitDrop = SplitDrop
  { sdPane :: !Word64
  , sdAxis :: !GridAxis
  , sdOnA :: !Bool
  , sdRect :: !Rect
  }
  deriving (Eq, Show)

data App = App
  { appEditor :: !Editor
  , appPath :: !(Maybe FilePath)
  , appFormat :: !FileFormat
  , appDocKey :: !Int
  , appBefore :: ![Doc]
  , appAfter :: ![Doc]
  , appNextKey :: !Int
  , appPaneKey :: !Word64
  , appPanes :: ![Pane]
  , appEditorGrid :: !GridNode
  , appEditorSeed :: !Word64
  , appSplitDrag :: !SplitDrag
  , appTabDrag :: !(Maybe HeldTab)
  , appTabGestures :: !(IORef (Map Word64 (DragHandle Int)))
  , appStatus :: !Text
  , appOpenMenu :: !Text
  , appOpenDlg :: !(Maybe FileDialogId)
  , appOpenDirDlg :: !(Maybe FileDialogId)
  , appSaveDlg :: !(Maybe (FileDialogId, Int))
  , appBar :: !Bar
  , appBarFocus :: !Bool
  , appFindText :: !Text
  , appFindMatching :: !B.Matching
  , appFindCountCache :: !(IORef ((Int, Int, (Int, Int), B.Matching, Text), (Maybe Int, Int, Bool)))
  , appGotoText :: !Text
  , appMarkdownPreview :: !Bool
  , appRequestMarkdownPreview :: !(Maybe Int)
  , appMarkdownPreviewOf :: !(Maybe Int)
  , appMarkdownCache :: !(Map Int (Int, Text, MarkdownDoc)) -- ^ Parsed previews keyed by source tab key.
  , appMarkdownCodeCache :: !(IORef (Map (Text, Text) [Inline]))
  , appMarkdownLayout :: !MarkdownCache
  , appConfigWatch :: !(Stream FilePath (Int, Maybe Reading))
  , appTagsWatch :: !(Stream FilePath Tags)
  , appCommandPalette :: !(Maybe PaletteState)
  , appWorkspaceModal :: !(Maybe WorkspaceState)
  , appWorkspaceHistory :: ![FilePath]
  , appWorkspaceHistoryPath :: !(Maybe FilePath)
  , appPending :: !(Maybe Pending)
  , appTitle :: !Text
  , appTree :: !FileTree
  , appTreeShown :: !Bool
  , appLayout :: !WindowLayout
  , appTreeFocus :: !Bool
  , appPicker :: !(Maybe Picker)
  , appConfig :: !Config
  , appConfigPath :: !(Maybe FilePath)
  , appConfigSeen :: !Int
  , appFontFamilies :: !(Maybe [Text])
  , appServers :: !Servers
  , appAnswers :: !(IORef [App -> IO App]) -- ^ Queued LSP thread callbacks applied on the next frame.
  , appSync :: !Latest
  , appSynced :: !(FilePath, Int)
  , appDiagnostics :: !(Map FilePath [Diagnostic])
  , appHover :: !(Maybe ((Int, Int, Int), Tip))
  , appRequests :: ![Request]
  }

data WindowLayout = WindowLayout
  { layoutSize :: !Size
  , layoutMaximized :: !Bool
  , layoutTreeWidth :: !Float
  , layoutOuterGrid :: !(Maybe GridNode)
  }
  deriving (Eq, Show)

data Tip
  = TipDoc MarkdownDoc
  | TipDiagnostics [Diagnostic]

newApp :: Config -> IO App
newApp cfg = do
  cwd <- normalizeWorkspacePath <$> getCurrentDirectory
  servers <- newServers
  answers <- newIORef []
  sync <- newLatest
  tabGestures <- newIORef Map.empty
  findCountCache <- newIORef ((-1, -1, (0, 0), B.Matching False False, ""), (Nothing, 0, False))
  markdownCodeCache <- newIORef Map.empty
  markdownLayout <- newMarkdownCache
  configWatch <- newStream
  tagsWatch <- newStream
  pure
    App
      { appEditor =
          (newEditor plainText B.empty)
            { edFontSize = cfgBufferFontSize cfg
            , edShowWhitespace = cfgShowIndentation cfg
            , edVim = if cfgVimKeys cfg then Just newVim else Nothing
            }
      , appPath = Nothing
      , appFormat = FileFormat LF False
      , appDocKey = 0
      , appBefore = []
      , appAfter = []
      , appNextKey = 1
      , appPaneKey = editorPaneId
      , appPanes = []
      , appEditorGrid = G.Pane editorPaneId
      , appEditorSeed = 3
      , appSplitDrag = SplitDragNone
      , appTabDrag = Nothing
      , appTabGestures = tabGestures
      , appStatus = "Ready"
      , appOpenMenu = ""
      , appOpenDlg = Nothing
      , appOpenDirDlg = Nothing
      , appSaveDlg = Nothing
      , appBar = BarNone
      , appBarFocus = False
      , appFindText = ""
      , appFindMatching = B.Matching False False
      , appFindCountCache = findCountCache
      , appGotoText = ""
      , appMarkdownPreview = False
      , appRequestMarkdownPreview = Nothing
      , appMarkdownPreviewOf = Nothing
      , appMarkdownCache = Map.empty
      , appMarkdownCodeCache = markdownCodeCache
      , appMarkdownLayout = markdownLayout
      , appConfigWatch = configWatch
      , appTagsWatch = tagsWatch
      , appCommandPalette = Nothing
      , appWorkspaceModal = Nothing
      , appWorkspaceHistory = [cwd]
      , appWorkspaceHistoryPath = Nothing
      , appPending = Nothing
      , appTitle = ""
      , appTree = FT.newFileTree cwd
      , appTreeShown = cfgShowFileTree cfg
      , appLayout =
          WindowLayout
            { layoutSize = Size (fromIntegral (cfgWindowWidth cfg)) (fromIntegral (cfgWindowHeight cfg))
            , layoutMaximized = False
            , layoutTreeWidth = FT.defaultTreeWidth
            , layoutOuterGrid = Nothing
            }
      , appTreeFocus = False
      , appPicker = Nothing
      , appConfig = cfg
      , appConfigPath = Nothing
      , appConfigSeen = 0
      , appFontFamilies = Nothing
      , appServers = servers
      , appAnswers = answers
      , appSync = sync
      , appSynced = ("", -1)
      , appDiagnostics = Map.empty
      , appHover = Nothing
      , appRequests = []
      }

--------------------------------------------------------------------------------
-- Opening files
--------------------------------------------------------------------------------

-- | Open @path0@ (focusing an existing tab if already open) and optionally jump to 0-based @line@.
openPath :: Placement -> Maybe Int -> FilePath -> App -> IO App
openPath placement line path0 app = do
  path <- makeAbsolute path0
  exists <- doesFileExist path
  let goto = maybe id (B.gotoLine . (+ 1)) line
      revealed a = a {appTree = FT.reveal path (appTree a)}
      fresh buf format msg =
        revealed $
          insertDoc
            (placement == InFrontTab || blank app)
            (newEditor (languageFor path) (goto buf))
            (Just path)
            format
            app {appStatus = msg}
  case findTab path app of
    Just doc ->
      let shown = selectDoc (docKey doc) app
       in pure . revealed $
            if isJust line
              then shown {appEditor = revealCaret (appEditor shown) {edBuffer = goto (edBuffer (appEditor shown))}}
              else shown
    Nothing
      | not exists -> pure (fresh B.empty (FileFormat LF False) ("New file " <> T.pack (takeFileName path)))
      | otherwise ->
          loadFile path >>= \case
            Left err -> pure app {appStatus = "Could not open " <> T.pack path <> ": " <> err}
            Right loaded ->
              pure . fresh (loadedBuffer loaded) (loadedFormat loaded) $
                if loadedLossy loaded
                  then "Opened " <> T.pack (takeFileName path) <> ", which is not UTF-8: its other bytes are shown as \xFFFD and saving will not bring them back"
                  else "Opened " <> T.pack (takeFileName path)
  where
    blank a = isNothing (appPath a) && B.size buf == 0 && not (B.canUndo buf)
      where
        buf = edBuffer (appEditor a)

-- | Open the settings file in a tab (creating it with 'defaultConfigText' if missing) without changing the tree root.
openSettingsFilePath :: FilePath -> App -> IO App
openSettingsFilePath path0 app = do
  path <- makeAbsolute path0
  exists <- doesFileExist path
  ready <-
    if exists
      then pure (Right ())
      else try @IOException $ do
        createDirectoryIfMissing True (takeDirectory path)
        BS.writeFile path (TE.encodeUtf8 defaultConfigText)
  case ready of
    Left err -> pure app {appStatus = "Could not create settings file " <> T.pack path <> ": " <> T.pack (show err)}
    Right () -> do
      opened <- openPath InNewTab Nothing path app
      let keptTree =
            if equalFilePath (FT.ftRoot (appTree opened)) (FT.ftRoot (appTree app))
              then appTree opened
              else appTree app
      pure
        opened
          { appTree = keptTree
          , appStatus = if exists then appStatus opened else "Created " <> T.pack (takeFileName path)
          }

-- | Set the file tree root to @path0@ (showing the tree if hidden) and record it in workspace history.
openDirectoryPath :: FilePath -> App -> IO App
openDirectoryPath path0 app = do
  path <- normalizeWorkspacePath <$> makeAbsolute path0
  exists <- doesDirectoryExist path
  if not exists
    then pure app {appStatus = "Could not open directory " <> T.pack path}
    else
      let tree = (FT.refresh (FT.collapseAll (FT.setRoot path (appTree app)))) {FT.ftSelected = Nothing, FT.ftReveal = False}
       in pure
            app
              { appTree = tree
              , appTreeShown = True
              , appWorkspaceHistory = recordWorkspacePath path (appWorkspaceHistory app)
              , appStatus = "Opened " <> FT.rootName tree
              }

-- | Remove @path@ from workspace history and any open workspace modal snapshot.
removeWorkspaceFromHistory :: FilePath -> App -> App
removeWorkspaceFromHistory path app =
  app
    { appWorkspaceHistory = removeWorkspacePath path (appWorkspaceHistory app)
    , appWorkspaceModal = removeWorkspaceEntry path <$> appWorkspaceModal app
    }

--------------------------------------------------------------------------------
-- Panes
--------------------------------------------------------------------------------

treePaneId, editorPaneId :: Word64
treePaneId = 1
editorPaneId = 2

focusedPane :: App -> Pane
focusedPane a = Pane (appPaneKey a) (activeDoc a) (appBefore a) (appAfter a)

appAllPanes :: App -> [Pane]
appAllPanes a = focusedPane a : appPanes a

paneOf :: Word64 -> App -> Maybe Pane
paneOf k a
  | k == appPaneKey a = Just (focusedPane a)
  | otherwise = find ((== k) . paneKey) (appPanes a)

putPane :: Pane -> App -> App
putPane p a
  | paneKey p == appPaneKey a = setFocusedPane p a
  | otherwise = a {appPanes = [if paneKey q == paneKey p then p else q | q <- appPanes a]}

onPane :: Word64 -> (Pane -> Pane) -> App -> App
onPane k f a = maybe a (\p -> putPane (f p) a) (paneOf k a)

focusPane :: Word64 -> App -> App
focusPane k a
  | k == appPaneKey a = a
  | otherwise = case break ((== k) . paneKey) (appPanes a) of
      (pre, p : post) -> setFocusedPane p a {appPanes = pre <> (focusedPane a : post)}
      _ -> a

setFocusedPane :: Pane -> App -> App
setFocusedPane p a =
  (showDoc (paneFront p) a)
    { appPaneKey = paneKey p
    , appBefore = paneBefore p
    , appAfter = paneAfter p
    }

paneOfDoc :: Int -> App -> Maybe Pane
paneOfDoc key = find (any ((== key) . docKey) . paneDocs) . appAllPanes

paneDocs :: Pane -> [Doc]
paneDocs p = reverse (paneBefore p) <> [paneFront p] <> paneAfter p

paneDoc :: Int -> Pane -> Maybe Doc
paneDoc key = find ((== key) . docKey) . paneDocs

paneSelect :: Int -> Pane -> Pane
paneSelect key p = case break ((== key) . docKey) (paneDocs p) of
  (before, d : after) -> p {paneFront = d, paneBefore = reverse before, paneAfter = after}
  _ -> p

paneRemove :: Int -> Pane -> Pane
paneRemove key p
  | docKey (paneFront p) /= key =
      p {paneBefore = filter ((/= key) . docKey) (paneBefore p), paneAfter = filter ((/= key) . docKey) (paneAfter p)}
  | prev : rest <- paneBefore p = p {paneFront = prev, paneBefore = rest}
  | next : rest <- paneAfter p = p {paneFront = next, paneAfter = rest}
  | otherwise = p

panePlaced :: Int -> Doc -> Pane -> Pane
panePlaced index d p =
  let others = filter ((/= docKey d) . docKey) (paneDocs p)
      (before, after) = splitAt (clamp 0 (length others) index) others
   in p {paneFront = d, paneBefore = reverse before, paneAfter = after}

paneMoveTo :: Int -> Int -> Pane -> Pane
paneMoveTo index key p = maybe p (\d -> panePlaced index d p) (paneDoc key p)

--------------------------------------------------------------------------------
-- Tabs
--------------------------------------------------------------------------------

appDocs :: App -> [Doc]
appDocs = concatMap paneDocs . appAllPanes

manyTabs :: App -> Bool
manyTabs a = length (appDocs a) > 1 || not (null (appPanes a))

tabWith :: FilePath -> App -> IO (Maybe Doc)
tabWith path app = (`findTab` app) <$> makeAbsolute path

findTab :: FilePath -> App -> Maybe Doc
findTab path = find (\doc -> isNothing (docMarkdownPreviewOf doc) && maybe False (equalFilePath path) (docPath doc)) . appDocs

activeDoc :: App -> Doc
activeDoc app = Doc (appDocKey app) (appEditor app) (appPath app) (appFormat app) (appMarkdownPreviewOf app)

showDoc :: Doc -> App -> App
showDoc doc app = case docMarkdownPreviewOf doc of
  Just sourceKey ->
    let source = fromMaybe doc (find ((== sourceKey) . docKey) (appDocs app))
     in app
          { appEditor = docEditor source
          , appPath = docPath source
          , appFormat = docFormat source
          , appDocKey = docKey doc
          , appMarkdownPreviewOf = Just sourceKey
          , appMarkdownPreview = isJust (findMarkdownPreview sourceKey app)
          }
  Nothing ->
    let changed = docKey doc /= appDocKey app
     in app
          { appEditor = docEditor doc
          , appPath = docPath doc
          , appFormat = docFormat doc
          , appDocKey = docKey doc
          , appMarkdownPreviewOf = Nothing
          , appMarkdownPreview = isJust (findMarkdownPreview (docKey doc) app)
          , appRequestMarkdownPreview = if changed then Nothing else appRequestMarkdownPreview app
          }

findMarkdownPreview :: Int -> App -> Maybe Doc
findMarkdownPreview sourceKey = find ((== Just sourceKey) . docMarkdownPreviewOf) . appDocs

pushActive :: App -> App
pushActive app = app {appBefore = activeDoc app : appBefore app}

selectDoc :: Int -> App -> App
selectDoc key a = case paneOfDoc key a of
  Just p -> focusPane (paneKey p) (putPane (paneSelect key p) a)
  Nothing -> a

stepDoc :: Bool -> App -> App
stepDoc forward app
  | forward, next : _ <- appAfter app = selectDoc (docKey next) app
  | forward, first : _ <- docs = selectDoc (docKey first) app
  | not forward, prev : _ <- appBefore app = selectDoc (docKey prev) app
  | otherwise = selectDoc (docKey (last docs)) app
  where
    docs = appDocs app

newDoc :: App -> App
newDoc = insertDoc False (newEditor plainText B.empty) Nothing (FileFormat LF False)

blankDoc :: App -> App
blankDoc = insertDoc True (newEditor plainText B.empty) Nothing (FileFormat LF False)

insertDoc :: Bool -> Editor -> Maybe FilePath -> FileFormat -> App -> App
insertDoc replace ed path format app =
  showDoc
    Doc
      { docKey = appNextKey app
      , docEditor = ed {edFontSize = edFontSize front, edShowWhitespace = edShowWhitespace front, edVim = newVim <$ edVim front}
      , docPath = path
      , docFormat = format
      , docMarkdownPreviewOf = Nothing
      }
    (if replace then app else pushActive app) {appNextKey = appNextKey app + 1}
  where
    front = appEditor app

closeDoc :: Int -> App -> App
closeDoc key a =
  let previewKeys = [docKey doc | doc <- appDocs a, docMarkdownPreviewOf doc == Just key]
      sourceKeys = mapMaybe docMarkdownPreviewOf [doc | doc <- appDocs a, docKey doc == key]
      removed = foldl' (flip closeDocOne) a previewKeys
      closed = closeDocOne key removed
      cache = foldr Map.delete (appMarkdownCache closed) (key : previewKeys <> sourceKeys)
   in (refreshMarkdownPreviewState closed) {appMarkdownCache = cache}

closeDocOne :: Int -> App -> App
closeDocOne key a = case paneOfDoc key a of
  Just p
    | length (paneDocs p) > 1 -> onPane (paneKey p) (paneRemove key) a
    | otherwise -> closePane (paneKey p) a
  Nothing -> a

hasSeparateMarkdownPreview :: App -> Bool
hasSeparateMarkdownPreview = isJust . separateMarkdownPreview

mergeMarkdownPreview :: App -> App
mergeMarkdownPreview app = case separateMarkdownPreview app of
  Just (preview, sourcePane, previewPane) ->
    moveDocAcross (paneKey previewPane) (docKey preview) (paneKey sourcePane) (length (paneDocs sourcePane)) app
  Nothing -> app

separateMarkdownPreview :: App -> Maybe (Doc, Pane, Pane)
separateMarkdownPreview app = do
  let sourceKey = fromMaybe (appDocKey app) (appMarkdownPreviewOf app)
  preview <- findMarkdownPreview sourceKey app
  sourcePane <- paneOfDoc sourceKey app
  previewPane <- paneOfDoc (docKey preview) app
  guard (paneKey sourcePane /= paneKey previewPane)
  pure (preview, sourcePane, previewPane)

closePane :: Word64 -> App -> App
closePane pid a
  | null (appPanes a) = refreshMarkdownPreviewState ((newDoc a) {appBefore = [], appEditorGrid = G.Pane (appPaneKey a)})
  | otherwise =
      let a1 = if pid == appPaneKey a then focusBeside pid a else a
          removedSourceKeys = maybe [] (mapMaybe docMarkdownPreviewOf . paneDocs) (paneOf pid a)
          panes' = filter ((/= pid) . paneKey) (appPanes a1)
          grid' = fromMaybe (G.Pane (appPaneKey a1)) (closePaneIn pid (appEditorGrid a1))
          closed = refreshMarkdownPreviewState a1 {appPanes = panes', appEditorGrid = if null panes' then G.Pane (appPaneKey a1) else grid'}
       in closed {appMarkdownCache = foldr Map.delete (appMarkdownCache closed) removedSourceKeys}

closePaneIn :: Word64 -> GridNode -> Maybe GridNode
closePaneIn target = go
  where
    go (G.Pane p) = if p == target then Nothing else Just (G.Pane p)
    go (G.Split s ax r l rt) = case (go l, go rt) of
      (Nothing, mb) -> mb
      (ma, Nothing) -> ma
      (Just l', Just rt') -> Just (G.Split s ax r l' rt')
    go other = Just other

splitPaneIn :: Word64 -> Word64 -> GridAxis -> Bool -> Word64 -> GridNode -> GridNode
splitPaneIn target sid ax onA newPid = go
  where
    go (G.Pane p)
      | p == target = if onA then G.Split sid ax 0.5 (G.Pane newPid) (G.Pane p) else G.Split sid ax 0.5 (G.Pane p) (G.Pane newPid)
      | otherwise = G.Pane p
    go (G.Split s a r l rt) = G.Split s a r (go l) (go rt)
    go other = other

splitEditorPane :: Word64 -> GridAxis -> Bool -> App -> (Word64, App)
splitEditorPane target ax onA a =
  let base = if null (appPanes a) then G.Pane (appPaneKey a) else appEditorGrid a
      sid = appEditorSeed a
      newPid = sid + 1
   in (newPid, a {appEditorGrid = splitPaneIn target sid ax onA newPid base, appEditorSeed = sid + 2})

refreshMarkdownPreviewState :: App -> App
refreshMarkdownPreviewState app =
  let sourceKey = fromMaybe (appDocKey app) (appMarkdownPreviewOf app)
      open = isJust (findMarkdownPreview sourceKey app)
      sourceExists = any ((== sourceKey) . docKey) (appDocs app)
   in app
        { appMarkdownPreview = open
        , appRequestMarkdownPreview = if open || sourceExists then appRequestMarkdownPreview app else Nothing
        }

focusBeside :: Word64 -> App -> App
focusBeside pid a = maybe a (`focusPane` a) (listToMaybe (after <> before))
  where
    ids = map paneKey (appAllPanes a)
    after = drop 1 (dropWhile (/= pid) ids)
    before = reverse (takeWhile (/= pid) ids)

-- | Transform every tab stored outside the active focus slot ('appBefore', 'appAfter', and 'appPanes').
mapOtherDocs :: (Doc -> Doc) -> App -> App
mapOtherDocs f app =
  app
    { appBefore = map f (appBefore app)
    , appAfter = map f (appAfter app)
    , appPanes = map onPaneRec (appPanes app)
    }
  where
    onPaneRec p = p {paneFront = f (paneFront p), paneBefore = map f (paneBefore p), paneAfter = map f (paneAfter p)}

everyEditor :: (Editor -> Editor) -> App -> App
everyEditor f app = mapOtherDocs (\d -> d {docEditor = f (docEditor d)}) app {appEditor = f (appEditor app)}

docName :: Doc -> Text
docName doc
  | isJust (docMarkdownPreviewOf doc) = "Preview"
  | otherwise = maybe "Untitled" (T.pack . takeFileName) (docPath doc)

docDirty :: Doc -> Bool
docDirty doc = isNothing (docMarkdownPreviewOf doc) && B.isDirty (edBuffer (docEditor doc))

--------------------------------------------------------------------------------
-- Tab dragging
--------------------------------------------------------------------------------

holdTab :: Int -> Word64 -> V2 -> DragPhase -> App -> App
holdTab key pid pos phase a =
  (selectDoc key a)
    { appTabDrag = Just held
    , appTreeFocus = False
    , appBarFocus = False
    }
  where
    held = case appTabDrag a of
      Just h | htFrom h == pid, htDoc h == key -> h {htPos = pos, htPhase = phase}
      _ -> HeldTab key pid pos phase Nothing

rewindDrag :: App -> App
rewindDrag a = a {appTabDrag = (\d -> d {htDrop = Nothing}) <$> appTabDrag a}

landHeldTab :: Maybe Word64 -> App -> App
landHeldTab made a0 = case appTabDrag a0 of
  Just d | htPhase d == DragReleased -> (land d) {appTabDrag = Nothing}
  _ -> a0
  where
    land d = case htDrop d of
      Just (pid, i)
        | pid == htFrom d -> onPane pid (paneMoveTo i (htDoc d)) a0
        | otherwise -> moveDocAcross (htFrom d) (htDoc d) pid i a0
      Nothing -> maybe a0 (\np -> toNewPane (htFrom d) (htDoc d) np a0) made

liftDocFrom :: Word64 -> Int -> App -> (Maybe Doc, App)
liftDocFrom pid key a = case paneOf pid a of
  Nothing -> (Nothing, a)
  Just p
    | [d] <- paneDocs p, pid /= appPaneKey a -> (Just d, closePane pid a)
    | otherwise -> (paneDoc key p, onPane pid (paneRemove key) a)

moveDocAcross :: Word64 -> Int -> Word64 -> Int -> App -> App
moveDocAcross src key pid index a0
  | src /= pid =
      let (md, a2) = liftDocFrom src key (focusPane pid a0)
       in maybe a2 (\d -> onPane pid (panePlaced index d) a2) md
  | otherwise = a0

toNewPane :: Word64 -> Int -> Word64 -> App -> App
toNewPane src key npid a0 = case paneOf src a0 >>= paneDoc key of
  Nothing -> a0
  Just doc -> snd (liftDocFrom src key (focusPane npid a0 {appPanes = Pane npid doc [] [] : appPanes a0}))

--------------------------------------------------------------------------------
-- Queries
--------------------------------------------------------------------------------

modalUp :: App -> Bool
modalUp app = isJust (appPending app) || isJust (appPicker app) || isJust (appCommandPalette app) || isJust (appWorkspaceModal app)

findMarks :: App -> (B.Matching, Text)
findMarks app = (appFindMatching app, if appBar app == BarFind then appFindText app else "")

otherWords :: Tags -> App -> Source
otherWords tags app =
  buffersSource [(docName d, edLang (docEditor d), edBuffer (docEditor d)) | d <- appDocs app, docKey d /= appDocKey app]
    <> tagSource tags

hoverAt :: App -> (Int, Int, Int)
hoverAt app = (appDocKey app, B.bufVersion b, B.bufCursor b)
  where
    b = edBuffer (appEditor app)

frontDiagnostics :: App -> [Diagnostic]
frontDiagnostics app = maybe [] (\p -> Map.findWithDefault [] p (appDiagnostics app)) (appPath app)

diagnosticSpans :: App -> [(Int, Int, Int)]
diagnosticSpans app =
  [ (i, max (i + 1) (lspOffset b (diagEnd d)), diagSeverity d)
  | d <- frontDiagnostics app
  , let i = lspOffset b (diagStart d)
  ]
  where
    b = edBuffer (appEditor app)

lspOffset :: B.Buffer -> (Int, Int) -> Int
lspOffset b (l, c) = B.lineStart b l' + min (B.lineLength b l') (fromUtf16 (B.lineText b l') c)
  where
    l' = clamp 0 (B.lineCount b - 1) l

titleFor :: App -> Text
titleFor app =
  docName (activeDoc app)
    <> (if docDirty (activeDoc app) then " *" else "")
    <> " - ned"
