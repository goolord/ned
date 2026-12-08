-- | Built-in completion and hover assistance for editing @config.dhall@.
module Ned.Complete.Config
  ( isConfigFile
  , prepareFontList
  , configContextual
  , configHover
  ) where

import Control.Monad (guard)
import Data.Char (toLower)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Ned.Buffer (Buffer)
import qualified Ned.Buffer as B
import Ned.Complete (Candidate (..), Contextual, MatchMode (..), Source, answers, identChar, stringBefore, wordBefore)
import Ned.Highlight (Lang, knownLanguageNames, languageFor)
import System.FilePath (equalFilePath, takeDirectory, takeFileName)
import System.Info (os)

data ConfigField = ConfigField
  { cfName :: !Text
  , cfType :: !Text
  , cfDefault :: !Text
  , cfNote :: !Text
  , cfReload :: !Text
  , cfDoc :: !Text
  }
  deriving (Eq, Show)

-- | True when @mPath@ is the active @config.dhall@ or a @ned/config.dhall@ file.
isConfigFile :: Maybe FilePath -> Maybe FilePath -> Bool
isConfigFile mCfgPath = \case
  Nothing -> False
  Just path ->
    maybe False (`equalFilePath` path) mCfgPath
      || (map toLower (takeFileName path) == "config.dhall" && map toLower (takeFileName (takeDirectory path)) == "ned")

-- | Curate installed font names from @listFontFamilies@: map known OS short stems to
-- familiar names, hide redundant Windows bold/italic short-stem duplicates, include
-- bundled Inter, deduplicate, and sort case-insensitively.
prepareFontList :: [String] -> [Text]
prepareFontList raw =
  Map.elems $
    Map.fromListWith
      (\_ existing -> existing)
      [ (T.toCaseFold name, name)
      | name <-
          "Inter"
            : [ Map.findWithDefault (T.pack s) low friendlyStems
              | s <- raw
              , let low = map toLower s
              , not (null low)
              , Set.notMember low hiddenStyleStems
              ]
      ]

friendlyStems :: Map.Map String Text
friendlyStems =
  Map.fromList
    [ ("arial", "Arial")
    , ("arialuni", "Arial Unicode MS")
    , ("calibri", "Calibri")
    , ("cambria", "Cambria")
    , ("consola", "Consolas")
    , ("cour", "Courier New")
    , ("georgia", "Georgia")
    , ("kohinoor", "Kohinoor Devanagari")
    , ("leelawui", "Leelawadee UI")
    , ("malgun", "Malgun Gothic")
    , ("msyh", "Microsoft YaHei")
    , ("nirmala", "Nirmala UI")
    , ("pingfang", "PingFang SC")
    , ("segoeui", "Segoe UI")
    , ("seguisym", "Segoe UI Symbol")
    , ("tahoma", "Tahoma")
    , ("times", "Times New Roman")
    , ("verdana", "Verdana")
    , ("yugothr", "Yu Gothic")
    ]

-- | Windows base-font style variants whose bold/italic faces nano-ui resolves automatically.
hiddenStyleStems :: Set.Set String
hiddenStyleStems =
  Set.fromList
    [ "arialbd", "arialbi", "ariali"
    , "calibrib", "calibrii", "calibril", "calibrili", "calibriz"
    , "cambriab", "cambriai", "cambriaz"
    , "consolab", "consolai", "consolaz"
    , "courbd", "courbi", "couri"
    , "georgiab", "georgiai", "georgiaz"
    , "segoeuib", "segoeuii", "segoeuil", "segoeuiz"
    , "seguibl", "seguibli", "seguili", "seguisb", "seguisbi", "seguisli"
    , "tahomabd"
    , "timesbd", "timesbi", "timesi"
    , "verdanab", "verdanai", "verdanaz"
    ]

--------------------------------------------------------------------------------
-- Schema metadata
--------------------------------------------------------------------------------

configFields :: [ConfigField]
configFields =
  [ ConfigField
      "uiFontSize"
      "Double"
      "16.0"
      "Double · 16.0"
      "Takes effect on restart."
      "UI font size (menus, tabs, bars, file tree) in points (`6.0`–`48.0`)."
  , ConfigField
      "bufferFontSize"
      "Double"
      "15.0"
      "Double · 15.0"
      "Applies live on save."
      "Default buffer and picker font size in points (`8.0`–`48.0`). Reset zoom returns to this size."
  , ConfigField
      "scale"
      "Double"
      "1.0"
      "Double · 1.0 (0=DPI)"
      "Applies live on save."
      "Window UI scale multiplier (`0.25`–`8.0`). Set to `0.0` to follow the display DPI automatically."
  , ConfigField
      "uiFont"
      "Optional Text"
      "None Text"
      "Optional Text · font"
      "Applies live on save."
      "UI font family (e.g. `Some \"Segoe UI\"`) or path to a `.ttf`/`.otf` file. `None Text` uses the default."
  , ConfigField
      "bufferFont"
      "Optional Text"
      "None Text"
      "Optional Text · mono"
      "Takes effect on restart."
      "Monospace buffer and picker font family (e.g. `Some \"Consolas\"`) or path to a `.ttf`/`.otf` file. `None Text` uses the default."
  , ConfigField
      "windowWidth"
      "Natural"
      "1100"
      "Natural · 1100"
      "Used on first launch."
      "Initial window width in logical pixels (minimum `320`). Subsequent runs restore saved `layout.json`."
  , ConfigField
      "windowHeight"
      "Natural"
      "760"
      "Natural · 760"
      "Used on first launch."
      "Initial window height in logical pixels (minimum `240`). Subsequent runs restore saved `layout.json`."
  , ConfigField
      "vimKeys"
      "Bool"
      "True"
      "Bool · True"
      "Applies live on save."
      "Enable modal Vim keybindings, motions, Ex commands, and Space leader shortcuts."
  , ConfigField
      "showFileTree"
      "Bool"
      "True"
      "Bool · True"
      "Applies live on save."
      "Show the workspace file tree panel on startup and on reload."
  , ConfigField
      "showIndentation"
      "Bool"
      "True"
      "Bool · True"
      "Applies live on save."
      "Draw indentation guides and whitespace markers in code buffers."
  , ConfigField
      "languageServerShell"
      "List Text"
      (if os == "mingw32" then "[ \"cmd\", \"/c\" ]" else "[ \"sh\", \"-c\" ]")
      "List Text · shell"
      "Applies live on save."
      "Shell command prefix used to launch language servers. Can also be overridden per project."
  , ConfigField
      "languageServers"
      "List { language : Text, command : Text }"
      "[ { language = \"Haskell\", command = \"haskell-language-server-wrapper --lsp\" } ]"
      "List · LSP servers"
      "Applies live on save."
      "Language server commands keyed by status-bar language name (case-insensitive). Can also be overridden per project."
  , ConfigField
      "projects"
      "Record of { root : Text, ... }"
      "{=}"
      "Record · projects"
      "Applies live on save."
      "Per-project overrides keyed by name. Each entry requires `root` and may override `languageServerShell` and `languageServers`. Nested projects stack."
  , ConfigField
      "root"
      "Text"
      "\"~/src/app\""
      "Text · project root"
      "Applies live on save."
      "Project root directory inside an entry of `projects`. May be absolute, start with `~`, or be relative to `config.dhall`'s folder."
  , ConfigField
      "language"
      "Text"
      "\"Haskell\""
      "Text · language name"
      "Applies live on save."
      "Status-bar language name for a `languageServers` entry (case-insensitive)."
  , ConfigField
      "command"
      "Text"
      "\"haskell-language-server-wrapper --lsp\""
      "Text · LSP command"
      "Applies live on save."
      "Shell command executed via `languageServerShell` to start the language server."
  ]

--------------------------------------------------------------------------------
-- Context-aware completion
--------------------------------------------------------------------------------

dhallLang :: Lang
dhallLang = languageFor "config.dhall"

sortedFields :: [ConfigField]
sortedFields = sortOn (T.toCaseFold . cfName) configFields

configFieldMap :: Map.Map Text ConfigField
configFieldMap = Map.fromList [(cfName f, f) | f <- configFields]

configFieldSource :: Source
configFieldSource typed =
  [Candidate (cfName f) (cfNote f) | f <- sortedFields, answers typed (cfName f)]

-- | Context-aware completer for @config.dhall@:
--
-- * Inside quotes of @uiFont@ / @bufferFont@: completes installed system fonts (including empty prefix and substring match).
-- * Inside quotes of @language@: completes built-in language names.
-- * On bare identifiers matching config fields: prioritizes @ned@ config fields with type/default notes.
configContextual :: [Text] -> Contextual
configContextual fonts fallback buf =
  case stringBefore buf of
    Just (start, typed) -> case fieldBeforeQuote buf start of
      Just f | f == "uiFont" || f == "bufferFont" -> Just (start, typed, MatchSubstring, [Candidate w "font" | w <- fonts])
      Just "language" -> Just (start, typed, MatchSubstring, [Candidate l "language" | l <- knownLanguageNames])
      _ -> Nothing
    Nothing -> do
      (start, typed) <- wordBefore dhallLang buf
      let fields = configFieldSource typed
      guard (not (null fields))
      pure (start, typed, MatchPrefix, fields <> fallback typed)

-- | Identify the Dhall record field name assigned just before the opening quote at @start - 1@.
fieldBeforeQuote :: Buffer -> Int -> Maybe Text
fieldBeforeQuote buf start =
  let ln = B.lineOf buf start
      firstLn = max 0 (ln - 3)
      quoteCol = max 0 (start - 1 - B.lineStart buf ln)
      prevLines = [stripLineComment (B.lineText buf l) | l <- [firstLn .. ln - 1]]
      curBefore = B.lineWindow buf ln 0 quoteCol
      combined = T.stripEnd (T.unwords (prevLines <> [curBefore]))
      withoutSome = stripTrailingKeyword "Some" combined
   in case T.unsnoc withoutSome of
        Just (pre, '=') | not ("=" `T.isSuffixOf` pre) ->
          let ident = T.takeWhileEnd (identChar dhallLang) (T.stripEnd pre)
           in ident <$ guard (not (T.null ident))
        _ -> Nothing

stripTrailingKeyword :: Text -> Text -> Text
stripTrailingKeyword kw txt = case T.stripSuffix kw txt of
  Just pre | maybe True (not . identChar dhallLang . snd) (T.unsnoc pre) -> T.stripEnd pre
  _ -> txt

stripLineComment :: Text -> Text
stripLineComment line = go False 0 line
  where
    go inStr !i remTxt = case T.uncons remTxt of
      Nothing -> line
      Just (c, rest)
        | not inStr, c == '-', Just ('-', _) <- T.uncons rest -> T.take i line
        | not inStr, c == '"' -> go True (i + 1) rest
        | inStr, c == '\\' -> case T.uncons rest of
            Nothing -> line
            Just (_, rest') -> go True (i + 2) rest'
        | inStr, c == '"' -> go False (i + 1) rest
        | otherwise -> go inStr (i + 1) rest

--------------------------------------------------------------------------------
-- Hover documentation
--------------------------------------------------------------------------------

-- | Markdown documentation for the config field under the caret in @config.dhall@.
configHover :: [Text] -> Buffer -> Maybe Text
configHover fonts buf = do
  word <- wordAtCaret buf
  field <- Map.lookup word configFieldMap
  pure (renderHover fonts field)

wordAtCaret :: Buffer -> Maybe Text
wordAtCaret buf =
  let (ln, col) = B.cursorPosition buf
      (before, after) = T.splitAt col (B.lineText buf ln)
      w = T.takeWhileEnd isIdent before <> T.takeWhile isIdent after
   in w <$ guard (not (T.null w))
  where
    isIdent = identChar dhallLang

renderHover :: [Text] -> ConfigField -> Text
renderHover fonts f =
  T.intercalate "\n\n" $
    [ "```dhall\n" <> cfName f <> " : " <> cfType f <> "\n```"
    , cfDoc f
    , "**Default:** `" <> cfDefault f <> "` · " <> cfReload f
    ]
      <> extra
  where
    extra
      | cfName f `elem` ["uiFont", "bufferFont"] =
          [ "Press `Tab` inside quotes (e.g. `Some \"\"`) to list and filter **"
              <> T.pack (show (length fonts))
              <> "** installed fonts — substring search works too (e.g. `\"mono\"`)."
          ]
      | cfName f `elem` ["language", "languageServers"] =
          [ "Press `Tab` inside `language = \"\"` to list recognized languages: "
              <> T.intercalate ", " (map (\l -> "`" <> l <> "`") knownLanguageNames)
          ]
      | otherwise = []
