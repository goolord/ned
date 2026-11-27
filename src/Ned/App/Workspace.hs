-- | Recent workspace directory history, config project merging, fuzzy ranking, and @workspaces.json@ persistence.
module Ned.App.Workspace
  ( WorkspaceEntry (..)
  , WorkspaceState (..)
  , WorkspaceAction (..)
  , maxWorkspaceHistory
  , normalizeWorkspacePath
  , recordWorkspacePath
  , removeWorkspacePath
  , workspaceHistoryPath
  , loadWorkspaceHistory
  , saveWorkspaceHistory
  , shortenHome
  , buildWorkspaceEntries
  , defaultWorkspaceCursor
  , initialWorkspaceState
  , removeWorkspaceEntry
  , rankWorkspaces
  ) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import Data.Aeson.Micro (decodeStrict, encodeStrict, object, parseMaybe, withObject, (.!=), (.:?), (.=))
import qualified Data.ByteString as BS
import Data.List (find, nubBy, sortOn)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Ned.Config (Project (..))
import Ned.Text (clamp, fuzzyScore)
import System.Directory (XdgDirectory (..), createDirectoryIfMissing, getXdgDirectory, renameFile)
import System.FilePath (dropTrailingPathSeparator, equalFilePath, joinPath, normalise, splitDirectories, takeDirectory, takeFileName, (</>))
import System.IO (hPutStrLn, stderr)

data WorkspaceEntry = WorkspaceEntry
  { wsPath :: !FilePath
  , wsName :: !Text
  , wsDisplayPath :: !Text
  , wsProject :: !(Maybe Text)
  , wsCurrent :: !Bool
  , wsRemovable :: !Bool
  , wsExists :: !Bool
  }
  deriving (Eq, Show)

data WorkspaceState = WorkspaceState
  { wsQuery :: !Text
  , wsCursor :: !Int
  , wsScroll :: !Int
  , wsEntries :: ![WorkspaceEntry]
  }
  deriving (Eq, Show)

data WorkspaceAction
  = WorkspaceOpen !FilePath
  | WorkspaceBrowse
  | WorkspaceRemove !FilePath
  deriving (Eq, Show)

maxWorkspaceHistory :: Int
maxWorkspaceHistory = 50

normalizeWorkspacePath :: FilePath -> FilePath
normalizeWorkspacePath = dropTrailingPathSeparator . normalise

dedupWorkspacePaths :: [FilePath] -> [FilePath]
dedupWorkspacePaths =
  take maxWorkspaceHistory
    . nubBy equalFilePath
    . filter (not . null)
    . map normalizeWorkspacePath

recordWorkspacePath :: FilePath -> [FilePath] -> [FilePath]
recordWorkspacePath path = dedupWorkspacePaths . (path :)

removeWorkspacePath :: FilePath -> [FilePath] -> [FilePath]
removeWorkspacePath path = filter (not . equalFilePath (normalizeWorkspacePath path))

--------------------------------------------------------------------------------
-- Persistence
--------------------------------------------------------------------------------

workspaceHistoryPath :: IO FilePath
workspaceHistoryPath = (</> "workspaces.json") <$> getXdgDirectory XdgState "ned"

loadWorkspaceHistory :: FilePath -> IO [FilePath]
loadWorkspaceHistory path =
  try @IOException (BS.readFile path) >>= \case
    Left _ -> pure []
    Right bytes -> pure (fromMaybe [] (decodeStrict bytes >>= parseMaybe parseRecent))
  where
    parseRecent = withObject "workspaces" $ \o -> do
      recent <- o .:? "recent" .!= ([] :: [Text])
      pure (dedupWorkspacePaths (map T.unpack recent))

saveWorkspaceHistory :: FilePath -> [FilePath] -> IO ()
saveWorkspaceHistory path history = do
  let tmp = path <> ".new"
      payload = object ["recent" .= map T.pack (dedupWorkspacePaths history)]
  written <- try @IOException $ do
    createDirectoryIfMissing True (takeDirectory path)
    BS.writeFile tmp (encodeStrict payload)
    renameFile tmp path
  either (\e -> hPutStrLn stderr ("The workspace history was not saved: " <> show e)) pure written

--------------------------------------------------------------------------------
-- Entries and ranking
--------------------------------------------------------------------------------

shortenHome :: FilePath -> FilePath -> Text
shortenHome home0 path0 = T.pack $ case (splitDirectories home, splitDirectories path) of
  (hs@(_ : _), ps)
    | equalFilePath home path -> "~"
    | length ps > length hs && and (zipWith equalFilePath hs ps) ->
        "~" </> joinPath (drop (length hs) ps)
  _ -> path
  where
    home = normalizeWorkspacePath home0
    path = normalizeWorkspacePath path0

-- | Build ordered workspace entries: current directory, MRU history, then remaining configured projects.
buildWorkspaceEntries ::
  FilePath ->
  FilePath ->
  [FilePath] ->
  [Project] ->
  (FilePath -> IO Bool) ->
  IO [WorkspaceEntry]
buildWorkspaceEntries home current0 history0 projects checkExists =
  traverse mkEntry orderedPaths
  where
    current = normalizeWorkspacePath current0
    history = dedupWorkspacePaths history0
    normProjects =
      sortOn (T.toCaseFold . projName)
        [p {projRoot = normalizeWorkspacePath (projRoot p)} | p <- projects]
    orderedPaths =
      dedupWorkspacePaths $
        [current | not (null current)]
          <> history
          <> map projRoot normProjects
    nameOf p = let n = takeFileName p in T.pack (if null n then p else n)
    mkEntry p = do
      exists <- checkExists p
      let isCurrent = not (null current) && equalFilePath p current
          project = projName <$> find (equalFilePath p . projRoot) normProjects
          inHistory = any (equalFilePath p) history
      pure
        WorkspaceEntry
          { wsPath = p
          , wsName = nameOf p
          , wsDisplayPath = shortenHome home p
          , wsProject = project
          , wsCurrent = isCurrent
          , wsRemovable = inHistory && not isCurrent && isNothing project
          , wsExists = exists
          }

-- | Highlight the most recent other workspace when available so Open Workspace + Enter switches immediately.
defaultWorkspaceCursor :: [WorkspaceEntry] -> Int
defaultWorkspaceCursor (e : _ : _) | wsCurrent e = 1
defaultWorkspaceCursor _ = 0

initialWorkspaceState :: [WorkspaceEntry] -> WorkspaceState
initialWorkspaceState entries =
  WorkspaceState
    { wsQuery = ""
    , wsCursor = defaultWorkspaceCursor entries
    , wsScroll = 0
    , wsEntries = entries
    }

removeWorkspaceEntry :: FilePath -> WorkspaceState -> WorkspaceState
removeWorkspaceEntry path st =
  let entries' = filter (not . equalFilePath (normalizeWorkspacePath path) . wsPath) (wsEntries st)
      hi = max 0 (length (rankWorkspaces (wsQuery st) entries') - 1)
   in st
        { wsEntries = entries'
        , wsCursor = clamp 0 hi (wsCursor st)
        , wsScroll = clamp 0 hi (wsScroll st)
        }

rankWorkspaces :: Text -> [WorkspaceEntry] -> [WorkspaceEntry]
rankWorkspaces query entries
  | T.null (T.strip query) = entries
  | otherwise =
      map snd . sortOn fst $
        [ ((negate score, order), entry)
        | (order, entry) <- zip [0 :: Int ..] entries
        , Just score <- [scoreWorkspace query entry]
        ]

scoreWorkspace :: Text -> WorkspaceEntry -> Maybe Int
scoreWorkspace query e =
  let q = T.replace "\\" "/" query
      nameTarget = maybe (wsName e) ((wsName e <> " ") <>) (wsProject e)
      byName = (+ 40) <$> fuzzyScore q nameTarget
      byPath = fuzzyScore q (T.replace "\\" "/" (wsDisplayPath e))
   in max <$> byName <*> byPath <|> byName <|> byPath
