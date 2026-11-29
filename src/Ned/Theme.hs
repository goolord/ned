-- | Editor palette (Tomorrow Night Min) and chrome colors derived from the active nano-ui theme.
module Ned.Theme
  ( -- * Editor surface
    colBackground
  , colPreview
  , colGutter
  , colGutterText
  , colGutterActive
  , colGutterRule
  , colCurrentLine
  , colSelection
  , colFindMatch
  , colCaret
  , colTrack
  , colThumb
  , colThumbHot
  , colWhitespace
  , colIndentGuide
  , colDiagnostic
  , colMenu
  , colMenuEdge
  , colMenuPicked
  , colMenuShadow
  , colMenuMatch

    -- * Syntax tokens
  , tokenColor
  , tokenWeight

    -- * Chrome
  , menuChrome
  , paneChrome
  , modalSurface
  , modalInputStyle
  , ghostButtonStyle
  , tabChrome
  , windowEdge
  , closeRed
  , TreeColors (..)
  , treeColors
  , LangTint (..)
  , langTintFor
  , tintColor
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

colBackground, colPreview, colGutter, colGutterText, colGutterActive, colGutterRule, colCurrentLine, colSelection, colFindMatch, colCaret, colTrack, colThumb, colThumbHot, colWhitespace, colIndentGuide :: Color
colBackground = rgb 0x1E1F21
colPreview = rgb 0x1A1B1D
colGutter = rgb 0x1E1F21
colGutterText = rgb 0x5C6069
colGutterActive = rgb 0xE2E4E6
colGutterRule = rgba 0x373B41 0x70
colCurrentLine = rgba 0x2F333B 0x88
colSelection = rgba 0x3D4E68 0xB8
colFindMatch = rgba 0xF0C674 0x3C
colCaret = rgb 0x8ABEB7
colTrack = rgba 0x1D1F21 0xC0
colThumb = rgba 0x7A7D85 0x6E
colThumbHot = rgba 0x9FA3AD 0xB8
colWhitespace = rgb 0x4D5057
colIndentGuide = rgba 0x4D5057 0x4E

-- | LSP diagnostic underline color by severity (1=error, 2=warning, other=info/hint).
colDiagnostic :: Int -> Color
colDiagnostic = \case
  1 -> rgb 0xCC6666
  2 -> rgb 0xF0C674
  _ -> rgb 0x81A2BE

colMenu, colMenuEdge, colMenuPicked, colMenuShadow, colMenuMatch :: Color
colMenu = rgb 0x23252A
colMenuEdge = rgb 0x3E424A
colMenuPicked = rgb 0x313640
colMenuShadow = rgba 0x000000 0x68
colMenuMatch = rgb 0xF0C674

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

-- | Floating modal/popup surface with crisp rounding and a calm hairline border.
modalSurface :: Theme -> Theme
modalSurface theme = popupStyle (cornerRadius 4 . borderColor (themeSeparator theme)) theme

-- | Borderless search prompt style shared by modal overlays.
modalInputStyle :: Theme -> Theme
modalInputStyle theme =
  inputStyle
    ( borderWidth 0
        . cornerRadius 0
        . background bg
        . hoverBackground bg
        . pressBackground bg
    )
    theme
  where
    bg = themeWindow theme

-- | Subtle rounded icon-button style with an explicit foreground tint.
ghostButtonStyle :: Color -> Theme -> Theme
ghostButtonStyle fg theme = subtle (buttonStyle (cornerRadius 4 . foreground fg) theme)

-- | Physical tab-strip styling matching the tree separator and distinguishing focused vs unfocused split panes.
tabChrome :: Bool -> Color -> Theme -> Theme
tabChrome focused surface theme
  | focused =
      panelStyle (background surface . borderColor (themeSeparator theme)) theme
  | otherwise =
      panelStyle
        ( background (lerpColor (themeWindow theme) surface 0.45)
            . foreground (lerpColor (themeMuted theme) (styleFg (themePanel theme)) 0.35)
            . borderColor (themeSeparator theme)
        )
        theme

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
    , tcSpine = lerpColor (themeWindow theme) (themeSeparator theme) 0.55
    , tcHover = lerpColor (themeWindow theme) (styleHoverBg surface) 0.38
    , tcPicked = lerpColor (themeWindow theme) (themeLink theme) 0.22
    , tcPickedAway = lerpColor (themeWindow theme) (styleHoverBg surface) 0.52
    , tcThumb = colThumb
    , tcThumbHot = colThumbHot
    }
  where
    surface = themePanel theme

-- | Precomputed file-icon tint family stored on tree rows to avoid per-frame path parsing.
data LangTint
  = TintPurple
  | TintOrange
  | TintYellow
  | TintGreen
  | TintRed
  | TintMuted
  deriving (Eq, Show)

langTintFor :: FilePath -> LangTint
langTintFor path = case langName (languageFor path) of
  "Haskell" -> TintPurple
  "Cabal" -> TintPurple
  "Dhall" -> TintPurple
  "Nix" -> TintPurple
  "C" -> TintOrange
  "C++" -> TintOrange
  "C#" -> TintOrange
  "Rust" -> TintOrange
  "Go" -> TintOrange
  "Zig" -> TintOrange
  "Java" -> TintOrange
  "JavaScript" -> TintYellow
  "TypeScript" -> TintYellow
  "Python" -> TintYellow
  "Lua" -> TintYellow
  "Shell" -> TintYellow
  "PowerShell" -> TintYellow
  "SQL" -> TintYellow
  "JSON" -> TintGreen
  "TOML" -> TintGreen
  "YAML" -> TintGreen
  "XML" -> TintGreen
  "CSS" -> TintGreen
  "HTML" -> TintGreen
  "Dockerfile" -> TintGreen
  "Makefile" -> TintGreen
  "Markdown" -> TintRed
  _ -> TintMuted

tintColor :: Theme -> LangTint -> Color
tintColor theme = \case
  TintPurple -> themePurple theme
  TintOrange -> themeOrange theme
  TintYellow -> themeYellow theme
  TintGreen -> themeGreen theme
  TintRed -> themeRed theme
  TintMuted -> themeMuted theme

-- | File icon tint grouped by language family.
languageTint :: Theme -> FilePath -> Color
languageTint theme = tintColor theme . langTintFor

-- | Status bar color for each Vim mode.
vimModeColor :: Theme -> Mode -> Color
vimModeColor theme = \case
  Normal -> themeAccent theme
  Insert -> themeGreen theme
  Visual -> themePurple theme
  VisualLine -> themeOrange theme
