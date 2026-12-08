-- | Dhall configuration loading, per-project overrides, and polling watcher.
module Ned.Config
  ( Config (..)
  , FileSettings (..)
  , Project (..)
  , settingsFor
  , Font (..)
  , defaultConfig
  , defaultConfigText
  , configPath
  , Reading
  , readConfig
  , watchConfig
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, SomeException, displayException, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.Either.Validation (Validation (..))
import Data.List (isPrefixOf, sortOn)
import Data.Maybe (catMaybes)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Traversable (for)
import Data.Void (Void, absurd)
import Dhall (Decoder)
import qualified Dhall as D
import Dhall.Core (Chunks (..), Expr (Prefer, Record, RecordLit, TextLit), PreferAnnotation (..), RecordField (..), normalize)
import qualified Dhall.Map as DM
import Dhall.Src (Src)
import Lens.Micro (set)
import Ned.Editor.Types (clampFontSize, defaultFontSize)
import Ned.Text (clamp)
import Numeric.Natural (Natural)
import System.Directory (XdgDirectory (..), doesFileExist, getHomeDirectory, getModificationTime, getXdgDirectory)
import System.FilePath (normalise, splitDirectories, takeDirectory, takeExtension, (</>))
import System.Info (os)

data Config = Config
  { cfgUiFontSize :: !Float
  , cfgBufferFontSize :: !Float
  , cfgScale :: !Float -- ^ Window UI scale; <= 0 follows display DPI.
  , cfgUiFont :: !(Maybe Font)
  , cfgBufferFont :: !(Maybe Font)
  , cfgWindowWidth :: !Int
  , cfgWindowHeight :: !Int
  , cfgVimKeys :: !Bool
  , cfgShowFileTree :: !Bool
  , cfgShowIndentation :: !Bool
  , cfgFiles :: !FileSettings
  , cfgProjects :: ![Project]
  }
  deriving (Eq, Show)

-- | Settings that can be overridden per project.
data FileSettings = FileSettings
  { fsServerShell :: ![Text]
  , fsLanguageServers :: ![(Text, Text)]
  }
  deriving (Eq, Show)

data Project = Project
  { projName :: !Text
  , projRoot :: !FilePath
  , projFiles :: !FileSettings
  }
  deriving (Eq, Show)

-- | Effective settings and deepest matching project for @path@.
settingsFor :: Config -> FilePath -> (FileSettings, Maybe Project)
settingsFor cfg path =
  case sortOn (Down . depth . projRoot) [p | p <- cfgProjects cfg, projRoot p `holds` path] of
    p : _ -> (projFiles p, Just p)
    [] -> (cfgFiles cfg, Nothing)

holds :: FilePath -> FilePath -> Bool
holds root path = splitDirectories root `isPrefixOf` splitDirectories path

depth :: FilePath -> Int
depth = length . splitDirectories

data Font = FontFile FilePath | FontFamily String
  deriving (Eq, Show)

-- | Default Dhall config template printed by @ned --default-config@ and merged under user configs.
defaultConfigText :: Text
defaultConfigText =
  T.unlines
    [ "-- ned configuration. Include only the fields you want to override."
    , "{ -- UI font size (menus, bars, file tree), in points."
    , "  uiFontSize = 16.0"
    , "  -- Buffer and picker font size, in points (" <> (if isMac then "Cmd+0" else "Ctrl+0") <> " resets zoom to this)."
    , ", bufferFontSize = 15.0"
    , "  -- UI scale multiplier (0.0 follows display DPI)."
    , ", scale = 1.0"
    , "  -- Font family (e.g. Some \"Inter\") or path to a .ttf/.otf file; None Text uses the default."
    , "  -- Press Tab inside quotes (Some \"\") to list and filter installed fonts; press K on a field for docs."
    , ", uiFont = None Text"
    , "  -- Monospace buffer font family or font file path."
    , ", bufferFont = None Text"
    , "  -- Initial window size (subsequent runs restore saved layout.json)."
    , ", windowWidth = 1100"
    , ", windowHeight = 760"
    , ", vimKeys = True"
    , ", showFileTree = True"
    , ", showIndentation = True"
    , "  -- Shell command prefix used to launch language servers."
    , ", languageServerShell = " <> (if isWindows then "[ \"cmd\", \"/c\" ]" else "[ \"sh\", \"-c\" ]")
    , "  -- Language servers keyed by status-bar language name (press Tab inside \"\" to list languages)."
    , ", languageServers ="
    , "  [ { language = \"Haskell\", command = \"haskell-language-server-wrapper --lsp\" } ]"
    , "  -- Per-project overrides (root, languageServerShell, languageServers)."
    , "  -- Example: { app = { root = \"~/src/app\", languageServerShell = [ \"nix\", \"develop\", \"-c\", \"sh\", \"-c\" ] } }"
    , ", projects = {=}"
    , "}"
    ]

defaultConfig :: Config
defaultConfig =
  Config
    { cfgUiFontSize = 16
    , cfgBufferFontSize = defaultFontSize
    , cfgScale = 1
    , cfgUiFont = Nothing
    , cfgBufferFont = Nothing
    , cfgWindowWidth = 1100
    , cfgWindowHeight = 760
    , cfgVimKeys = True
    , cfgShowFileTree = True
    , cfgShowIndentation = True
    , cfgFiles =
        FileSettings
          { fsServerShell = if isWindows then ["cmd", "/c"] else ["sh", "-c"]
          , fsLanguageServers = [("Haskell", "haskell-language-server-wrapper --lsp")]
          }
    , cfgProjects = []
    }

configDecoder :: Decoder Config
configDecoder =
  D.record $
    Config
      <$> D.field "uiFontSize" float
      <*> D.field "bufferFontSize" float
      <*> D.field "scale" float
      <*> D.field "uiFont" (D.maybe font)
      <*> D.field "bufferFont" (D.maybe font)
      <*> D.field "windowWidth" int
      <*> D.field "windowHeight" int
      <*> D.field "vimKeys" D.bool
      <*> D.field "showFileTree" D.bool
      <*> D.field "showIndentation" D.bool
      <*> fileFields
      <*> pure []
  where
    float = realToFrac <$> D.double
    font = (\name -> if isFontFile name then FontFile name else FontFamily name) . T.unpack <$> D.strictText
    int = fromIntegral . min 100000 <$> (D.natural :: Decoder Natural)

fileFields :: D.RecordDecoder FileSettings
fileFields =
  FileSettings
    <$> D.field "languageServerShell" (D.list D.strictText)
    <*> D.field "languageServers" (D.list (D.record ((,) <$> D.field "language" D.strictText <*> D.field "command" D.strictText)))

fileKeys :: [Text]
fileKeys = case D.expected (D.record fileFields) of
  Success (Record m) -> DM.keys m
  _ -> []

configPath :: IO FilePath
configPath = (</> "config.dhall") <$> getXdgDirectory XdgConfig "ned"

-- | Parse error, or loaded 'Config' with an optional non-fatal warning.
type Reading = Either String (Config, Maybe String)

readConfig :: FilePath -> IO Reading
readConfig path =
  doesFileExist path >>= \case
    False -> pure (Right (defaultConfig, Nothing))
    True ->
      try readMerged >>= \case
        Left (e :: SomeException) -> pure (Left (path <> ":\n" <> displayException e))
        Right cfg -> Right <$> checkFonts (bounded cfg)
  where
    readMerged = do
      let settings = set D.rootDirectory (takeDirectory path) (set D.sourceName path D.defaultInputSettings)
      user <- D.inputExprWithSettings settings . T.decodeUtf8Lenient =<< BS.readFile path
      defaults <- D.inputExpr defaultConfigText
      -- Projects have heterogeneous optional fields, so extract and merge them separately.
      case normalize (Prefer Nothing PreferFromSource defaults user) of
        RecordLit top -> do
          let rest = DM.delete "projects" top
          cfg <- D.fromExpr configDecoder (absurd <$> RecordLit rest)
          projects <- readProjects (takeDirectory path) rest (recordFieldValue <$> DM.lookup "projects" top)
          pure cfg {cfgProjects = projects}
        _ -> ioError (userError "The settings are not a record")

readProjects :: FilePath -> DM.Map Text (RecordField Src Void) -> Maybe (Expr Src Void) -> IO [Project]
readProjects dir top = \case
  Nothing -> pure []
  Just (RecordLit ps) -> do
    raw <- for (DM.toList ps) $ \(name, field) -> case recordFieldValue field of
      RecordLit m | Just (TextLit (Chunks [] root)) <- recordFieldValue <$> DM.lookup "root" m -> do
        let own = DM.delete "root" m
            stray = filter (`notElem` fileKeys) (DM.keys own)
        unless (null stray) . ioError . userError $
          "projects." <> T.unpack name <> ": " <> T.unpack (T.intercalate ", " stray) <> " cannot be set for a project; "
            <> T.unpack (T.intercalate " and " fileKeys) <> " can"
        (name,,own) <$> rootPath (T.unpack root)
      _ -> ioError (userError ("projects." <> T.unpack name <> " needs a root, as in { root = \"~/src/app\", languageServerShell = [ \"sh\", \"-c\" ] }"))
    for raw $ \(name, root, _) -> do
      let around = [own | (_, r, own) <- sortOn (\(n, r, _) -> (depth r, n)) raw, r `holds` root]
          base = RecordLit (DM.restrictKeys top (Set.fromList fileKeys))
          laid = foldl' (\acc own -> Prefer Nothing PreferFromSource acc (RecordLit own)) base around
      try (D.fromExpr (D.record fileFields) (absurd <$> laid)) >>= \case
        Left (e :: SomeException) -> ioError (userError ("projects." <> T.unpack name <> ":\n" <> displayException e))
        Right fs -> pure (Project name root fs)
  Just _ -> ioError (userError "projects is a record of projects, as in { app = { root = \"~/src/app\", languageServerShell = [ \"sh\", \"-c\" ] } }")
  where
    rootPath = \case
      "~" -> getHomeDirectory
      '~' : '/' : rest -> (</> rest) <$> getHomeDirectory
      p -> pure (normalise (dir </> p))

-- | Poll @path@ every 500ms for mtime changes (including deletion) and invoke @found@.
watchConfig :: FilePath -> (Reading -> IO ()) -> IO ()
watchConfig path found = stamp >>= go
  where
    stamp = either (const Nothing) Just <$> try @IOException (getModificationTime path)
    go seen = do
      threadDelay 500000
      now <- stamp
      when (now /= seen) (readConfig path >>= found)
      go now

bounded :: Config -> Config
bounded cfg =
  cfg
    { cfgUiFontSize = clamp 6 48 (cfgUiFontSize cfg)
    , cfgBufferFontSize = clampFontSize (cfgBufferFontSize cfg)
    , cfgScale = if cfgScale cfg <= 0 then 0 else clamp 0.25 8 (cfgScale cfg)
    , cfgWindowWidth = max 320 (cfgWindowWidth cfg)
    , cfgWindowHeight = max 240 (cfgWindowHeight cfg)
    }

checkFonts :: Config -> IO (Config, Maybe String)
checkFonts cfg = do
  (ui, uiErr) <- check (cfgUiFont cfg)
  (buf, bufErr) <- check (cfgBufferFont cfg)
  let errs = catMaybes [uiErr, bufErr]
  pure (cfg {cfgUiFont = ui, cfgBufferFont = buf}, if null errs then Nothing else Just (unlines errs))
  where
    check = \case
      Just (FontFile path) ->
        doesFileExist path >>= \case
          True -> pure (Just (FontFile path), Nothing)
          False -> pure (Nothing, Just ("No font file at " <> path <> "; using the default"))
      font -> pure (font, Nothing)

isWindows :: Bool
isWindows = os == "mingw32"

isMac :: Bool
isMac = os == "darwin"

isFontFile :: FilePath -> Bool
isFontFile path = map toLower (takeExtension path) `elem` [".ttf", ".otf", ".ttc", ".otc"]
