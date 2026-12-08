-- | Per-frame non-rendering hooks: file dialogs, drops, shortcuts, title sync, and redraw signatures.
module Ned.App.Frame
  ( pollDialogs
  , appChords
  , syncTitle
  , chromeSig
  , editorSig
  ) where

import Control.Monad (forM_, unless, when)
import Data.Foldable (for_, toList)
import Data.IORef (IORef)
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import NanoUI
import NanoUI.Backend.Sdl
import NanoUI.Input (inputKeysElem)
import qualified NanoUI.Shortcut as K
import Ned.App.Commands
import Ned.App.State
import Ned.App.Workspace (WorkspaceState)
import qualified Ned.Buffer as B
import Ned.Editor
import qualified Ned.FileTree as FT
import Ned.Highlight (langName)
import Ned.Picker (fileSource, grepSource, pickerSig)
import System.Directory (doesDirectoryExist)

pollDialogs :: IORef App -> App -> NanoUI ()
pollDialogs ref app = do
  inp <- askInput
  let pollDialog did forget onPick =
        pollFileDialogUi did >>= \case
          FileDialogPending -> pure ()
          FileDialogSelected paths -> modifyApp ref forget >> for_ (listToMaybe paths) onPick
          _ -> modifyApp ref forget
  for_ (appOpenDlg app) $ \did -> pollDialog did (\a -> a {appOpenDlg = Nothing}) (openFile ref Nothing)
  for_ (appOpenDirDlg app) $ \did -> pollDialog did (\a -> a {appOpenDirDlg = Nothing}) (openDirectory ref)
  for_ (appSaveDlg app) $ \(did, key) -> pollDialog did (\a -> a {appSaveDlg = Nothing}) (savePicked ref key)
  for_ [T.unpack (dropEventData d) | d <- toList (inputDrops inp), dropEventType d == DropFile] $ \p ->
    liftIO (doesDirectoryExist p) >>= \isDir -> if isDir then openDirectory ref p else openFile ref Nothing p

appChords :: IORef App -> App -> NanoUI ()
appChords ref app = do
  inp <- askInput
  unless (null (inputKeys inp)) $
    if modalUp app
      then when (isJust (appPicker app)) (forM_ (zoomBindings ref) (\(chord, action) -> when (K.shortcutIn chord inp) action))
      else do
        forM_ bindings $ \(chord, action) ->
          unless (isJust (edCompletion (appEditor app)) && chord `elem` completionChords) $
            whenM (shortcut chord) action
        -- Dispatch Vim pane navigation directly so macOS Emacs Ctrl+H/Ctrl+K claims do not swallow it.
        when (vimOn && T.null (appOpenMenu app)) $
          forM_ ("hjkl" :: String) $ \c ->
            when (K.shortcutIn (K.ctrl <> K.key c) inp) (focusToward ref c)
  when (inputKeysElem KeyEscape (inputKeys inp) && appBar app /= BarNone && not (modalUp app)) (closeBar ref)
  where
    vimOn = isJust (edVim (appEditor app))
    bindings
      | vimOn = filter ((`notElem` vimChords) . fst) (appBindings ref) <> [(K.ctrl <> K.key ']', gotoDefinition ref) | onMac]
      | otherwise = appBindings ref

zoomBindings :: IORef App -> [(K.Shortcut, NanoUI ())]
zoomBindings ref =
  [ (chordZoomIn, zoom ref (* 1.1))
  , (K.cmdOrCtrl <> K.shift <> K.key '=', zoom ref (* 1.1))
  , (K.cmdOrCtrl <> K.key '+', zoom ref (* 1.1))
  , (chordZoomOut, zoom ref (/ 1.1))
  , (chordZoomReset, resetZoom ref)
  ]

appBindings :: IORef App -> [(K.Shortcut, NanoUI ())]
appBindings ref =
  [ (chordSave, save ref False)
  , (chordSaveAs, save ref True)
  , (chordOpen, openDialog ref)
  , (chordOpenDir, openDirectoryDialog ref)
  , (chordOpenWorkspace, openWorkspaceModal ref)
  , (chordNew, newFile ref)
  , (chordQuit, guarded ref PendingQuit)
  , (chordCloseTab, readApp ref >>= closeTab ref . appDocKey)
  , (chordNextTab, stepTab ref True)
  , (chordPrevTab, stepTab ref False)
  , (K.ctrl <> K.key KeyPageDown, stepTab ref True)
  , (K.ctrl <> K.key KeyPageUp, stepTab ref False)
  , (chordGrep, openPicker ref grepSource)
  , (chordFind, openBar ref BarFind)
  , (chordGoto, openBar ref BarGoto)
  , (chordTree, toggleTree ref)
  , (chordCommandPalette, openCommandPalette ref)
  , (chordSettings, openSettingsFile ref)
  , (chordMarkdownPreview, toggleMarkdownPreview ref)
  , (chordFindFile, openPicker ref fileSource)
  , (chordDefinition, gotoDefinition ref)
  ]
    <> [(K.super <> K.shift <> K.key c, stepTab ref fwd) | onMac, (c, fwd) <- [(']', True), ('[', False)]]
    <> zoomBindings ref

syncTitle :: IORef App -> App -> NanoUI ()
syncTitle ref app =
  let t = titleFor app
   in when (t /= appTitle app) $ do
        modifyApp ref (\a -> a {appTitle = t})
        setWindowTitle t

-- | Snapshot of chrome-visible state used to trigger a follow-up frame after in-frame IORef mutations.
chromeSig :: App -> (Text, Bool, Bool, Bool, Bool, Maybe PaletteState, Maybe WorkspaceState, Text, (Bool, Bool, Int), [Word64], (Int, Int, [(Int, Bool)], (Int, Maybe FilePath)))
chromeSig a =
  ( appOpenMenu a
  , appBar a == BarNone
  , appBarFocus a
  , isJust (appPending a)
  , appMarkdownPreview a
  , appCommandPalette a
  , appWorkspaceModal a
  , appStatus a
  , (appTreeShown a, appTreeFocus a, FT.ftVersion (appTree a))
  , map paneKey (appPanes a)
  , ( pickerSig (appPicker a)
    , length (frontDiagnostics a)
    , [(docKey d, docDirty d) | d <- appDocs a]
    , (appDocKey a, appPath a)
    )
  )

editorSig :: App -> (Int, Int, Int, (B.Matching, Text), (Bool, Bool), Float, Text, Bool)
editorSig a =
  ( B.bufVersion buf
  , B.bufCursor buf
  , B.bufAnchor buf
  , findMarks a
  , (edReveal ed, edShowWhitespace ed)
  , edFontSize ed
  , langName (edLang ed)
  , appMarkdownPreview a
  )
  where
    ed = appEditor a
    buf = edBuffer ed
