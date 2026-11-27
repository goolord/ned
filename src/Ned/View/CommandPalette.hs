-- | Searchable command palette modal overlay.
module Ned.View.CommandPalette
  ( commandPaletteOverlay
  ) where

import Control.Applicative ((<|>))
import Control.Monad (forM, unless)
import Data.Char (isAlphaNum)
import Data.Foldable (asum)
import Data.IORef (IORef)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import NanoUI
import NanoUI.Input (foldInputKeys)
import Ned.App.Commands
import Ned.App.State
import Ned.Text (clamp, showT)

commandPaletteOverlay :: IORef App -> App -> Maybe PaletteState -> NanoUI (Maybe PaletteState, Maybe PaletteCommand)
commandPaletteOverlay ref app openState = do
  winW <- windowWidth
  winH <- windowHeight
  size <- uiFontSize
  let width = fromIntegral (floor (clamp 280 680 (winW - 32)) :: Int)
      rowH = max 30 (size + 12)
      pageSize = 8
      commands = commandPaletteCommands ref app
      panelRows = clamp 1 pageSize (length commands)
      height = fromIntegral (floor (clamp 200 (winH - 32) (156 + (rowH + 2) * fromIntegral panelRows)) :: Int)
  (closeResp, result) <-
    modalWith' (fixedWH width height . gap 8 . padLRTB 14 14 12 14) (constVar (isJust openState)) "Command Palette" $
      maybe (pure (Nothing, Nothing)) (paletteBody size rowH pageSize commands) openState
  let (kept, chosen) = fromMaybe (Nothing, Nothing) result
      next = if respClicked closeResp || isNothing kept || isJust chosen then Nothing else kept
  pure (next, chosen)

paletteBody :: Float -> Float -> Int -> [PaletteCommand] -> PaletteState -> NanoUI (Maybe PaletteState, Maybe PaletteCommand)
paletteBody size rowH pageSize commands state = do
  let searchStyle theme = inputStyle (borderWidth 0 . cornerRadius 4 . background (themeWindow theme)) theme
      inputConfig =
        defaultTextInputConfig
          { ticPlaceholder = "Type to search commands"
          , ticLayout = fillW . fixedH (size + 16) . fontSize size
          }
  (inputResp, query) <- styled searchStyle (withValue (paletteQuery state) (textInputConfigured' inputConfig))
  holdFocus (respId inputResp)
  inp <- askInput
  let moved = foldInputKeys (\n key -> n + case key of KeyUp -> -1; KeyDown -> 1; _ -> 0) 0 (inputKeys inp)
      ranked = rankCommands query commands
      count = length ranked
      cursor0 = if query /= paletteQuery state then 0 else paletteCursor state
      cursor = clamp 0 (max 0 (count - 1)) (cursor0 + moved)
      pageStart = clamp 0 (max 0 (count - pageSize)) (cursor - pageSize `div` 2)
      visible = zip [pageStart ..] (take pageSize (drop pageStart ranked))
      nextState = state {paletteQuery = query, paletteCursor = cursor}
  closed <- takeEscape
  clickResults <-
    columnWith (fillW . gap 2 . tight) $
      if null ranked
        then do
          labelWith (tight . fillW . padXY 8 10 . fontMuted) (if T.null query then "No commands available." else "No matching commands.")
          pure []
        else
          forM visible $ \(index, cmd) -> withKey index $ do
            let selected = index == cursor
                shortcutTxt = paletteCommandShortcut cmd
            (_, response) <-
              selectableRowWith' selected (fillW . fixedH rowH . padXY 10 0 . gap 10 . itemsCenter) $ do
                labelWith (tight . fixedW 10 . (if selected then fontSemiBold . fontTone Accent else fontMuted)) (if selected then "›" else " ")
                labelWith (fillW . minW 0 . singleLine . ellipsisEnd . tight . (if selected then fontSemiBold else id)) (paletteCommandName cmd)
                unless (T.null shortcutTxt) $
                  labelWith (tight . fontMono . fontMuted . fontSizeScale 0.85) shortcutTxt
            pure (if respClicked response then Just cmd else Nothing)
  let clicked = asum clickResults
      submitted = if respSubmitted inputResp && cursor >= 0 then listToMaybe (drop cursor ranked) else Nothing
  rowWith (tight . fillW . gap 8 . padXY 2 4 . itemsCenter) $
    labelWith (tight . fontMuted . fontTabular . fontSizeScale 0.82) $
      if count == 0
        then "Esc to close"
        else showT (cursor + 1) <> " of " <> showT count <> "   ·   ↑/↓ select   Enter run   Esc close"
  pure $
    if closed || isJust clicked || isJust submitted
      then (Nothing, submitted <|> clicked)
      else (Just nextState, Nothing)

rankCommands :: Text -> [PaletteCommand] -> [PaletteCommand]
rankCommands query commands
  | T.null (T.strip query) = commands
  | otherwise =
      map (\(_, _, cmd) -> cmd) . sortOn (\(score, order, _) -> (negate score, order)) $
        [ (score, order, cmd)
        | (order, cmd) <- zip [0 :: Int ..] commands
        , Just score <- [fuzzyScore query (paletteCommandName cmd <> " " <> paletteCommandShortcut cmd)]
        ]

fuzzyScore :: Text -> Text -> Maybe Int
fuzzyScore query candidate
  | null needle = Just 0
  | otherwise = walk needle hay 0 Nothing Nothing 0
  where
    needle = T.unpack (T.toCaseFold (T.strip query))
    hay = T.unpack (T.toCaseFold candidate)
    walk [] _ _ _ _ !score = Just score
    walk _ [] _ _ _ _ = Nothing
    walk (wanted : rest) (h : hs) !at prevCh lastMatch !score
      | wanted == h =
          let boundary = maybe True (not . isAlphaNum) prevCh
              consecutive = lastMatch == Just (at - 1)
              points = (if boundary then 12 else 0) + (if consecutive then 9 else 0) - maybe 0 (at -) lastMatch
              startBonus = if isNothing lastMatch then max 0 (12 - at) else 0
           in walk rest hs (at + 1) (Just h) (Just at) (score + points + startBonus)
      | otherwise = walk (wanted : rest) hs (at + 1) (Just h) lastMatch score
