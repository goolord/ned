-- | Searchable command palette modal overlay.
module Ned.View.CommandPalette
  ( commandPaletteOverlay
  ) where

import Control.Applicative ((<|>))
import Control.Monad (forM, unless, when)
import Data.ByteString (ByteString)
import Data.Foldable (asum)
import Data.IORef (IORef)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import NanoUI
import qualified NanoUI.Adornment as A
import NanoUI.Input (foldInputKeys)
import Ned.App.Commands
import Ned.App.State
import Ned.Text (clamp, fuzzyScore, showT)
import Ned.Theme (modalInputStyle, modalSurface)

commandPaletteOverlay :: IORef App -> App -> Maybe PaletteState -> NanoUI (Maybe PaletteState, Maybe PaletteCommand)
commandPaletteOverlay ref app openState = do
  winW <- windowWidth
  winH <- windowHeight
  size <- uiFontSize
  let width = fromIntegral (floor (clamp 300 620 (winW - 32)) :: Int)
      promptH = size + 20
      rowH = max 30 (size + 12)
      pageSize = 9
      commands = if isJust openState then commandPaletteCommands ref app else []
      panelRows = clamp 1 pageSize (if isJust openState then length commands else 1)
      listH = 12 + (rowH + 2) * fromIntegral panelRows
      footH = 26
      height = fromIntegral (floor (clamp 140 (winH - 48) (promptH + 1 + listH + 1 + footH + 2)) :: Int)
  (closeResp, result) <-
    styled modalSurface $
      modalPanelWith' (fixedWH width height . gap 0 . padAll 1) (constVar (isJust openState)) $
        maybe (pure (Nothing, Nothing, Nothing)) (paletteBody size promptH rowH commands) openState
  let (kept, chosen, mSid) = fromMaybe (Nothing, Nothing, Nothing) result
      next = if respClicked closeResp || isNothing kept || isJust chosen then Nothing else kept
  when (isNothing next) $ mapM_ (\sid -> scrollTo sid (V2 0 0) ScrollInstant) mSid
  pure (next, chosen)

paletteBody :: Float -> Float -> Float -> [PaletteCommand] -> PaletteState -> NanoUI (Maybe PaletteState, Maybe PaletteCommand, Maybe WidgetId)
paletteBody size promptH rowH commands state = do
  let inputConfig =
        defaultTextInputConfig
          { ticPlaceholder = "Run a command\x2026"
          , ticLayout = fillW . fixedH promptH . fontSize size
          , ticAdornments = A.leading (A.iconSized 13 promptIcon)
          }
  columnWith (tight . gap 0 . fillW . fillH) $ do
    (inputResp, query) <- styled modalInputStyle (withValue (paletteQuery state) (textInputConfigured' inputConfig))
    holdFocus (respId inputResp)
    separator
    inp <- askInput
    let moved = foldInputKeys (\n key -> n + case key of KeyUp -> -1; KeyDown -> 1; _ -> 0) 0 (inputKeys inp)
        ranked = rankCommands query commands
        count = length ranked
        queryChanged = query /= paletteQuery state
        cursor0 = if queryChanged then 0 else paletteCursor state
        cursor = clamp 0 (max 0 (count - 1)) (cursor0 + moved)
        nextState = state {paletteQuery = query, paletteCursor = cursor}
        scrollSurface = styled (\t -> popupStyle (borderWidth 0 . cornerRadius 0 . background (themeWindow t)) (windowStyle (borderWidth 0) t))
    closed <- takeEscape
    sid <- currentId
    setScrollStep sid ((rowH + 2) * 3)
    when queryChanged (scrollTo sid (V2 0 0) ScrollInstant)
    when (moved /= 0) $
      scrollRectIntoView sid (Rect 0 (fromIntegral cursor * (rowH + 2)) 1 rowH) ScrollNearest ScrollInstant
    clickResults <-
      scrollSurface . scrollWith (fillW . grow . gap 2 . padAll 6) $
        if null ranked
          then do
            labelWith (tight . fillW . padXY 8 10 . fontMuted) (if T.null query then "No commands available." else "No matching commands.")
            pure []
          else
            forM (zip [0 :: Int ..] ranked) $ \(index, cmd) -> withKey index $ do
              let selected = index == cursor
                  shortcutTxt = paletteCommandShortcut cmd
              (_, response) <-
                selectableRowWith' selected (fillW . fixedH rowH . padXY 10 0 . gap 10 . itemsCenter) $ do
                  labelWith (tight . fixedW 10 . (if selected then fontSemiBold . fontTone Accent else fontMuted)) (if selected then "\x203A" else " ")
                  labelWith (fillW . minW 0 . singleLine . ellipsisEnd . tight . (if selected then fontSemiBold else id)) (paletteCommandName cmd)
                  unless (T.null shortcutTxt) $ keycap shortcutTxt
              pure (if respClicked response then Just cmd else Nothing)
    let clicked = asum clickResults
        submitted = if respSubmitted inputResp && cursor >= 0 then listToMaybe (drop cursor ranked) else Nothing
    separator
    rowWith (padXY 10 5 . tight . fillW . gap 8 . itemsCenter) $ do
      labelWith (tight . fontMuted . fontTabular . fontSizeScale 0.8) $
        if count == 0 then "0 commands" else showT (cursor + 1) <> " of " <> showT count
      flex
      labelWith (tight . fontMuted . fontSizeScale 0.8) "\x2191/\x2193 select   \x00B7   Enter run   \x00B7   Esc close"
    pure $
      if closed || isJust clicked || isJust submitted
        then (Nothing, submitted <|> clicked, Just sid)
        else (Just nextState, Nothing, Just sid)

keycap :: Text -> NanoUI ()
keycap txt = do
  theme <- uiTheme
  styled (panelStyle (background (themeWindow theme) . borderColor (themeSeparator theme) . borderWidth 1 . cornerRadius 4)) $
    panelWith (padXY 6 1 . tight) $
      labelWith (tight . fontMono . fontMuted . fontSizeScale 0.78) txt

promptIcon :: Svg
promptIcon =
  either (error . ("Ned.View.CommandPalette: icon did not parse: " <>)) id $
    parseSvg
      ( "<svg viewBox='0 0 16 16' fill='none' stroke='currentColor' stroke-width='1.8' stroke-linecap='round' stroke-linejoin='round'>\
        \<polyline points='5,3.5 10.5,8 5,12.5'/></svg>" ::
          ByteString
      )

rankCommands :: Text -> [PaletteCommand] -> [PaletteCommand]
rankCommands query commands
  | T.null (T.strip query) = commands
  | otherwise =
      map snd . sortOn fst $
        [ ((negate score, order), cmd)
        | (order, cmd) <- zip [0 :: Int ..] commands
        , Just score <- [fuzzyScore query (paletteCommandName cmd <> " " <> paletteCommandShortcut cmd)]
        ]
