-- | Searchable workspace / recent directory history modal overlay.
module Ned.View.Workspace
  ( workspaceOverlay
  ) where

import Control.Applicative ((<|>))
import Control.Monad (forM, guard, unless, when)
import Data.ByteString (ByteString)
import Data.Foldable (asum, for_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import NanoUI
import qualified NanoUI.Adornment as A
import NanoUI.Input (foldInputKeys)
import qualified NanoUI.Shortcut as K
import Ned.App.Commands (chordOpenDir)
import Ned.App.Workspace
import Ned.Text (clamp, showT)
import Ned.Theme (colBackground, colCaret, ghostButtonStyle, modalInputStyle, modalSurface)

workspaceOverlay :: Maybe WorkspaceState -> NanoUI (Maybe WorkspaceState, Maybe WorkspaceAction)
workspaceOverlay openState = do
  winW <- windowWidth
  winH <- windowHeight
  size <- uiFontSize
  let width = fromIntegral (floor (clamp 360 680 (winW - 32)) :: Int)
      promptH = size + 22
      rowH = max 50 (fromIntegral (round (size * 3.1) :: Int))
      footH = 28
      maxAvailH = max 160 (winH - 48)
      maxPageSize = max 1 (min 8 (floor ((maxAvailH - promptH - footH - 16) / (rowH + 2))))
      panelRows = clamp 1 maxPageSize (maybe 1 (length . wsEntries) openState)
      listH = 12 + (rowH + 2) * fromIntegral panelRows
      height = fromIntegral (floor (clamp 160 maxAvailH (promptH + 1 + listH + 1 + footH + 2)) :: Int)
  (closeResp, result) <-
    styled modalSurface $
      modalPanelWith' (fixedWH width height . gap 0 . padAll 1) (constVar (isJust openState)) $
        maybe (pure (Nothing, Nothing, Nothing)) (workspaceBody size promptH rowH) openState
  let (kept, action, mSid) = fromMaybe (Nothing, Nothing, Nothing) result
      next = if respClicked closeResp then Nothing else kept
  when (isNothing next) $ mapM_ (\sid -> scrollTo sid (V2 0 0) ScrollInstant) mSid
  pure (next, action)

workspaceBody :: Float -> Float -> Float -> WorkspaceState -> NanoUI (Maybe WorkspaceState, Maybe WorkspaceAction, Maybe WidgetId)
workspaceBody size promptH rowH state = do
  theme <- uiTheme
  cleared <- liftIO (newIORef False)
  let headerSurface t = panelStyle (background (themeWindow t) . borderWidth 0 . cornerRadius 0) t
      browseStyle t =
        buttonStyle
          ( background (lerpColor (themeWindow t) colBackground 0.35)
              . hoverBackground (lerpColor (themeWindow t) colBackground 0.8)
              . pressBackground colBackground
              . borderColor (themeSeparator t)
              . borderWidth 1
              . cornerRadius 4
              . foreground (lerpColor (themeMuted t) (styleFg (themePanel t)) 0.55)
          )
          t
      clearBtn = whenM (ghostCloseBtn theme 20 "Clear") (liftIO (writeIORef cleared True))
      inputConfig =
        defaultTextInputConfig
          { ticPlaceholder = "Switch workspace or filter recent directories\x2026"
          , ticLayout = fillW . fixedH promptH . fontSize size
          , ticAdornments =
              A.leading (A.iconSized 14 folderIcon)
                <> (if T.null (wsQuery state) then mempty else A.trailing (A.control clearBtn))
          }
  columnWith (tight . gap 0 . fillW . fillH) $ do
    (inputResp, rawQuery, browseClicked) <-
      styled headerSurface . panelWith (tight . fillW . padLRTB 0 8 0 0) $
        rowWith (tight . fillW . gap 6 . itemsCenter) $ do
          (resp, q) <- styled modalInputStyle (withValue (wsQuery state) (textInputConfigured' inputConfig))
          holdFocus (respId resp)
          bResp <-
            styled browseStyle $
              buttonContentWith' (tight . padXY 10 0 . fixedH 26 . gap 6 . itemsCenter) $ do
                svgIconWith (fixedWH 13 13) folderOpenIcon
                labelWith (tight . fontSizeScale 0.84) "Browse\x2026"
          tooltip bResp ("Open directory dialog (" <> K.shortcutLabel chordOpenDir <> ")")
          pure (resp, q, respClicked bResp)
    wasCleared <- liftIO (readIORef cleared)
    let query = if wasCleared then "" else rawQuery
    separator
    inp <- askInput
    let moved =
          foldInputKeys (\n k -> n + case k of KeyUp -> -1; KeyDown -> 1; _ -> 0) 0 (inputKeys inp)
            + fromEnum (K.shortcutIn (K.ctrl <> K.key 'n') inp)
            - fromEnum (K.shortcutIn (K.ctrl <> K.key 'p') inp)
        ranked = rankWorkspaces query (wsEntries state)
        count = length ranked
        queryChanged = query /= wsQuery state
        cursor0
          | not queryChanged = wsCursor state
          | T.null (T.strip query) = defaultWorkspaceCursor ranked
          | otherwise = 0
        cursor = clamp 0 (max 0 (count - 1)) (cursor0 + moved)
        nextState = state {wsQuery = query, wsCursor = cursor, wsScroll = 0}
        scrollSurface = styled (\t -> popupStyle (borderWidth 0 . cornerRadius 0 . background (themeWindow t)) (windowStyle (borderWidth 0) t))
    closed <- takeEscape
    sid <- currentId
    setScrollStep sid ((rowH + 2) * 2)
    when queryChanged (scrollTo sid (V2 0 0) ScrollInstant)
    when (moved /= 0) $
      scrollRectIntoView sid (Rect 0 (fromIntegral cursor * (rowH + 2)) 1 rowH) ScrollNearest ScrollInstant
    rowActions <-
      scrollSurface . scrollWith (fillW . grow . gap 2 . padAll 6) $
        if null ranked
          then do
            let emptyMsg
                  | T.null (T.strip query) = "No recent workspaces yet. Click Browse\x2026 to open a directory."
                  | otherwise = "No matching workspaces."
            labelWith (tight . fillW . padXY 10 12 . fontMuted) emptyMsg
            pure []
          else forM (zip [0 :: Int ..] ranked) $ \(idx, entry) -> workspaceRow theme rowH (idx == cursor) entry
    let chosenAction =
          (WorkspaceBrowse <$ guard (browseClicked || K.shortcutIn chordOpenDir inp))
            <|> (guard (respSubmitted inputResp) >> WorkspaceOpen . wsPath <$> listToMaybe (drop cursor ranked))
            <|> asum rowActions
    separator
    rowWith (padXY 10 5 . tight . fillW . gap 8 . itemsCenter) $ do
      labelWith (tight . fontMuted . fontTabular . fontSizeScale 0.8) $
        case count of
          0 -> "0 workspaces"
          1 -> "1 workspace"
          _ -> showT (cursor + 1) <> " of " <> showT count
      flex
      labelWith (tight . fontMuted . fontSizeScale 0.8) ("\x2191/\x2193 select   \x00B7   Enter open   \x00B7   " <> K.shortcutLabel chordOpenDir <> " browse   \x00B7   Esc close")
    pure $ case chosenAction of
      Just (WorkspaceRemove p) -> (Just (removeWorkspaceEntry p nextState), Just (WorkspaceRemove p), Just sid)
      Just act -> (Nothing, Just act, Just sid)
      Nothing -> (if closed then Nothing else Just nextState, Nothing, Just sid)

workspaceRow :: Theme -> Float -> Bool -> WorkspaceEntry -> NanoUI (Maybe WorkspaceAction)
workspaceRow theme rowH selected entry = withKey (T.pack (wsPath entry)) $ do
  let iconColor
        | not (wsExists entry) = themeMuted theme
        | wsCurrent entry = colCaret
        | isJust (wsProject entry) = themePurple theme
        | selected = themeAccent theme
        | otherwise = lerpColor (themeMuted theme) (styleFg (themePanel theme)) 0.45
      nameStyle
        | not (wsExists entry) = fontMuted
        | selected || wsCurrent entry = fontSemiBold
        | otherwise = id
  (removed, response) <-
    selectableRowWith' selected (fillW . fixedH rowH . padXY 10 4 . gap 8 . itemsCenter) $ do
      labelWith (tight . fixedW 10 . (if selected then fontSemiBold . fontTone Accent else fontMuted)) (if selected then "\x203A" else " ")
      svgIconWith (fixedWH 15 15 . fontColor iconColor) folderIcon
      columnWith (grow . minW 0 . tight . gap 2) $ do
        rowWith (fillW . minW 0 . tight . gap 6 . itemsCenter) $ do
          labelWith (maxW 380 . minW 0 . singleLine . ellipsisEnd . tight . nameStyle) (wsName entry)
          when (wsCurrent entry) $ badge colCaret "Current"
          for_ (wsProject entry) $ \proj ->
            let tag = if T.toCaseFold proj == T.toCaseFold (wsName entry) then "Project" else proj
             in badge (themePurple theme) tag
          unless (wsExists entry) $ badge (themeDanger theme) "Missing"
        labelWith (fillW . minW 0 . singleLine . ellipsisMiddle . tight . fontMuted . fontSizeScale 0.82) (wsDisplayPath entry)
      if wsRemovable entry then ghostCloseBtn theme 22 "Remove from history" else pure False
  pure $
    (WorkspaceRemove (wsPath entry) <$ guard removed)
      <|> (WorkspaceOpen (wsPath entry) <$ guard (respClicked response))

ghostCloseBtn :: Theme -> Float -> Text -> NanoUI Bool
ghostCloseBtn theme sz tip = do
  let fg = themeMuted theme
  resp <-
    styled (ghostButtonStyle fg) $
      buttonContentWith' (tight . fixedWH sz sz . alignCenter . alignMiddle) $
        svgIconWith (fixedWH 10 10 . fontColor fg) closeIcon
  tooltip resp tip
  pure (respClicked resp)

badge :: Color -> Text -> NanoUI ()
badge col txt =
  let st = panelStyle (background (withAlpha col 0.16) . borderColor (withAlpha col 0.42) . borderWidth 1 . cornerRadius 3)
   in styled st . panelWith (padXY 5 1 . tight) $
        labelWith (tight . fontSemiBold . fontSizeScale 0.74 . fontColor col) txt

folderIcon, folderOpenIcon, closeIcon :: Svg
folderIcon =
  icon
    "<svg viewBox='0 0 16 16' fill='none' stroke='currentColor' stroke-width='1.4' stroke-linecap='round' stroke-linejoin='round'>\
    \<path d='M1.8 4.3C1.8 3.6 2.4 3 3.1 3H6.1L7.5 4.5H12.9C13.6 4.5 14.2 5.1 14.2 5.8V11.7C14.2 12.4 13.6 13 12.9 13H3.1C2.4 13 1.8 12.4 1.8 11.7V4.3Z'/></svg>"
folderOpenIcon =
  icon
    "<svg viewBox='0 0 16 16' fill='none' stroke='currentColor' stroke-width='1.4' stroke-linecap='round' stroke-linejoin='round'>\
    \<path d='M1.8 4.4C1.8 3.7 2.4 3.1 3.1 3.1H6L7.3 4.5H12.4C13.1 4.5 13.6 5 13.6 5.7V6.6H3.6L2.2 12.1C2 12 1.8 11.7 1.8 11.3V4.4Z'/>\
    \<path d='M2.3 12.2L3.6 6.8H14.2L12.8 12.2C12.7 12.6 12.3 12.9 11.8 12.9H3.1C2.6 12.9 2.2 12.6 2.3 12.2Z'/></svg>"
closeIcon =
  icon
    "<svg viewBox='0 0 16 16' fill='none' stroke='currentColor' stroke-width='1.6' stroke-linecap='round'>\
    \<line x1='4' y1='4' x2='12' y2='12'/><line x1='12' y1='4' x2='4' y2='12'/></svg>"

icon :: ByteString -> Svg
icon = either (error . ("Ned.View.Workspace: icon did not parse: " <>)) id . parseSvg
