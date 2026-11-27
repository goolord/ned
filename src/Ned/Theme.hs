-- | Editor palette (Tomorrow Night Min) and chrome colors derived from the active nano-ui theme.
module Ned.Theme
  ( -- * Editor surface
    colBackground
  , colGutter
  , colGutterText
  , colGutterActive
  , colCurrentLine
  , colSelection
  , colFindMatch
  , colCaret
  , colTrack
  , colThumb
  , colThumbHot
  , colWhitespace
  , colDiagnostic
  , colMenu
  , colMenuEdge
  , colMenuPicked

    -- * Syntax tokens
  , tokenColor
  , tokenWeight

    -- * Chrome
  , menuChrome
  , paneChrome
  , windowEdge
  , closeRed
  , TreeColors (..)
  , treeColors
  , languageTint
  , vimModeColor
  ) where

import Data.Bits (shiftR)
import NanoUI
import Ned.Editor.Vim (Mode (..))
import Ned.Highlight (TokenKind (..), langName, languageFor)

rgb :: Int -> Color
rgb v = rgba v 255

rgba :: Int -> Int -> Color
rgba v a = colorRGBA (fromIntegral (v `shiftR` 16)) (fromIntegral (v `shiftR` 8)) (fromIntegral v) (fromIntegral a)

--------------------------------------------------------------------------------
-- Editor surface (Tomorrow Night Min)
--------------------------------------------------------------------------------

colBackground, colGutter, colGutterText, colGutterActive, colCurrentLine, colSelection, colFindMatch, colCaret, colTrack, colThumb, colThumbHot, colWhitespace :: Color
colBackground = rgb 0x1E1F21
colGutter = rgb 0x1E1F21
colGutterText = rgb 0x7A7D85   -- 4.0:1 contrast on colBackground
colGutterActive = rgb 0xFFFFFF
colCurrentLine = rgba 0x373B41 0x80
colSelection = rgba 0x373B41 0xC0
colFindMatch = rgba 0xF0C674 0x3E
colCaret = rgb 0x8ABEB7
colTrack = rgba 0x1D1F21 0xC0
colThumb = rgb 0x63666E
colThumbHot = rgb 0x7A7D85
colWhitespace = rgb 0x4D5057

-- | LSP diagnostic underline color by severity (1=error, 2=warning, other=info/hint).
colDiagnostic :: Int -> Color
colDiagnostic = \case
  1 -> rgb 0xCC6666
  2 -> rgb 0xF0C674
  _ -> rgb 0x81A2BE

colMenu, colMenuEdge, colMenuPicked :: Color
colMenu = rgb 0x282A2E
colMenuEdge = rgb 0x373B41
colMenuPicked = rgb 0x373B41

--------------------------------------------------------------------------------
-- Syntax tokens
--------------------------------------------------------------------------------

tokenColor :: TokenKind -> Color
tokenColor = \case
  TokPlain -> rgb 0xC5C8C6
  TokKeyword -> rgb 0xB294BB
  TokType -> rgb 0x81A2BE
  TokFunction -> rgb 0xDE935F
  TokModule -> rgb 0xB294BB
  TokString -> rgb 0xB5BD68
  TokNumber -> rgb 0xDE935F
  TokComment -> rgb 0x969896
  TokPunct -> rgb 0xC5C8C6

tokenWeight :: TokenKind -> FontWeight
tokenWeight = \case
  TokType -> WeightSemiBold
  TokFunction -> WeightSemiBold
  _ -> WeightNormal

--------------------------------------------------------------------------------
-- Chrome
--------------------------------------------------------------------------------

-- | Neutral grey accent for menus so open/hovered menu chrome stays achromatic.
menuChrome :: Theme -> Theme
menuChrome theme = accentColor (lerpColor (themeWindow theme) (styleFg (themePanel theme)) 0.7) theme

-- | Muted grey accent for pane splitters and focus rings.
paneChrome :: Theme -> Theme
paneChrome theme = accentColor (themeMuted theme) theme

-- | 1 px outer border separating the frameless window from the desktop.
windowEdge :: Theme -> Color
windowEdge theme = lerpColor (themeSeparator theme) (styleFg (themePanel theme)) 0.25

closeRed :: Color
closeRed = rgb 0x9C2C21

data TreeColors = TreeColors
  { tcPanel :: !Color
  , tcName :: !Color
  , tcMuted :: !Color
  , tcCurrent :: !Color
  , tcSpine :: !Color
  , tcHover :: !Color
  , tcPicked :: !Color
  , tcPickedAway :: !Color
  , tcThumb :: !Color
  , tcThumbHot :: !Color
  }

treeColors :: Theme -> TreeColors
treeColors theme =
  TreeColors
    { tcPanel = themeWindow theme
    , tcName = styleFg surface
    , tcMuted = themeMuted theme
    , tcCurrent = colCaret
    , tcSpine = lerpColor (themeWindow theme) (themeSeparator theme) 0.8
    , tcHover = lerpColor (themeWindow theme) (styleHoverBg surface) 0.45
    , tcPicked = lerpColor (themeSeparator theme) (styleFg surface) 0.1
    , tcPickedAway = styleHoverBg surface
    , tcThumb = lerpColor (themeWindow theme) (styleFg surface) 0.3
    , tcThumbHot = lerpColor (themeWindow theme) (styleFg surface) 0.42
    }
  where
    surface = themePanel theme

-- | File icon tint grouped by language family.
languageTint :: Theme -> FilePath -> Color
languageTint theme path = case langName (languageFor path) of
  l | l `elem` ["Haskell", "Cabal", "Nix"] -> themePurple theme
  l | l `elem` ["C", "C++", "C#", "Rust", "Go", "Zig", "Java"] -> themeOrange theme
  l | l `elem` ["JavaScript", "TypeScript", "Python", "Lua", "Shell", "PowerShell", "SQL"] -> themeYellow theme
  l | l `elem` ["JSON", "TOML", "YAML", "XML", "CSS", "HTML", "Dockerfile", "Makefile"] -> themeGreen theme
  "Markdown" -> themeRed theme
  _ -> themeMuted theme

-- | Status bar color for each Vim mode.
vimModeColor :: Theme -> Mode -> Color
vimModeColor theme = \case
  Normal -> themeAccent theme
  Insert -> themeGreen theme
  Visual -> themePurple theme
  VisualLine -> themeOrange theme
