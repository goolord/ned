-- | Application entry point: config/layout loading, SDL window setup, and shutdown persistence.
module Ned.App
  ( runNed
  , App (..)
  , newApp
  , Placement (..)
  , openPath
  ) where

import Control.Exception (finally)
import Control.Monad (foldM)
import Data.IORef (newIORef, readIORef)
import qualified Data.Text as T
import NanoUI.Backend.Sdl
import NanoUI.Themes (tomorrowNightMinDarkTheme)
import Ned.App.Commands (fontFor)
import Ned.App.Layout
import Ned.App.State
import Ned.App.Workspace (loadWorkspaceHistory, recordWorkspacePath, saveWorkspaceHistory, workspaceHistoryPath)
import Ned.Config
import qualified Ned.FileTree as FT
import Ned.Lsp (stopServers)
import Ned.View (appView, blankView, tracedView)
import System.Directory (doesDirectoryExist)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)

runNed :: [FilePath] -> IO ()
runNed paths = do
  path <- configPath
  (cfg, problem) <- either (\e -> (defaultConfig, Just e)) id <$> readConfig path
  mapM_ (hPutStrLn stderr) problem
  layout <- layoutPath
  historyFile <- workspaceHistoryPath
  saved <- loadWorkspaceHistory historyFile
  base <- (\a -> a {appWorkspaceHistory = saved}) <$> (loadLayout layout =<< newApp cfg)
  let openArg app p =
        doesDirectoryExist p >>= \isDir ->
          if isDir then openDirectoryPath p app else openPath InNewTab Nothing p app
  opened0 <- foldM openArg base paths
  let opened = opened0 {appWorkspaceHistory = recordWorkspacePath (FT.ftRoot (appTree opened0)) (appWorkspaceHistory opened0)}
  saveWorkspaceHistory historyFile (appWorkspaceHistory opened)
  let app0 =
        (maybe opened (const opened {appStatus = "Some settings in " <> T.pack path <> " were not used; see the terminal"}) problem)
          { appConfigPath = Just path
          , appWorkspaceHistoryPath = Just historyFile
          }
  ref <- newIORef app0
  -- Diagnostic env vars: NED_TRACE=<file> logs frame timings; NED_BLANK renders a single label.
  trace <- lookupEnv "NED_TRACE"
  blank <- lookupEnv "NED_BLANK"
  let body = maybe (appView ref) (const blankView) blank
      view = maybe body (`tracedView` body) trace
  runSdlApp
    defaultSdlOptions
      { sdlWindowSettings =
          defaultWindowSettings
            { wsTitle = titleFor app0
            , wsSize = layoutSize (appLayout app0)
            }
      , sdlWindowDecorations = DecorationsFrame
      , sdlAppTheme = Just tomorrowNightMinDarkTheme
      , sdlAppFontSize = cfgUiFontSize cfg
      , sdlAppUiScale = cfgScale cfg
      , sdlAppFont = fontFor (sdlAppFont defaultSdlOptions) (cfgUiFont cfg)
      , sdlAppMonoFont = fontFor (sdlAppMonoFont defaultSdlOptions) (cfgBufferFont cfg)
      }
    view
    `finally` (readIORef ref >>= \a -> stopServers (appServers a) `finally` saveLayout layout a)
