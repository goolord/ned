-- | Per-frame file tree interaction (pointer, scrollbar, arrow keys, and Vim keys).
module Ned.FileTree
  ( treeFrame
  , TreeFrame (..)
  , FileTree (..)
  , Row (..)
  , newFileTree
  , pathKey
  , setRoot
  , parentRoot
  , hasParentRoot
  , reveal
  , refresh
  , collapseAll
  , rootName
  , defaultTreeWidth
  , minTreeWidth
  , treeIndent
  , treeChevron
  , treeBarW
  , treeHeaderPad
  , treeScroller
  ) where

import Control.Applicative ((<|>))
import Data.Char (isDigit)
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Primitive.SmallArray (indexSmallArray, sizeofSmallArray)
import qualified Data.Text as T
import NanoUI hiding (Row)
import NanoUI.Input (foldInputKeys)
import Ned.Editor.Vim (P (..), Request, appStep)
import Ned.FileTree.Model
import Ned.Text (clamp)
import Ned.Widget
import Text.Read (readMaybe)

data TreeFrame = TreeFrame
  { tfTree :: !FileTree
  , tfOpened :: !(Maybe FilePath)
  , tfRequest :: ![Request]
  , tfHovered :: !Int
  , tfThumbHot :: !Bool
  , tfViewRows :: !Double
  }

treeFrame :: Bool -> Bool -> Rect -> Float -> FileTree -> NanoUI TreeFrame
treeFrame vim wantFocus rect lineH ft0 = do
  inp <- askInput
  let viewRows = realToFrac (rectH rect / lineH) :: Double
      mouse = inputMousePos inp
      inside = rectContains rect mouse
      localY = v2Y mouse - rectY rect
      rowsNow = ftRows ft0
      rowCount = sizeofSmallArray rowsNow
      overBar = inside && v2X mouse >= rectX rect + rectW rect - treeBarW && fromIntegral rowCount > viewRows
      bar = treeScroller rect rowCount viewRows
      pointedRow = floor (ftScroll ft0 + realToFrac (localY / lineH)) :: Int
      pressedNow = (pressedIn MouseLeft inp || pressedIn MouseRight inp) && inside

      (ftMouse, openedByMouse)
        | pressedIn MouseLeft inp && overBar =
            let grab = thumbGrab bar (ftScroll ft0) localY
             in (ft0 {ftDrag = DragThumb grab, ftScroll = thumbScroll bar grab localY}, Nothing)
        | pressedNow =
            case rowAt rowsNow pointedRow of
              Nothing -> (ft0, Nothing)
              Just hit ->
                let picked = ft0 {ftSelected = Just (rowPath hit)}
                 in if pressedIn MouseRight inp
                      then (picked, Nothing)
                      else
                        if rowDir hit
                          then (toggle (rowPath hit) picked, Nothing)
                          else (picked, Just (rowPath hit))
        | not (heldIn MouseLeft inp) =
            (ft0 {ftDrag = DragNone}, Nothing)
        | otherwise = case ftDrag ft0 of
            DragThumb grab -> (ft0 {ftScroll = thumbScroll bar grab localY}, Nothing)
            DragNone -> (ft0, Nothing)

  ftLoaded <- liftIO (loadPending ftMouse)

  let named = foldInputKeys applyKey (ftLoaded, Nothing, []) (inputKeys inp)
      halfView = max 1 (floor (viewRows / 2))
      (ftKeys, openedByKey, asked)
        | not wantFocus = (ftLoaded, Nothing, [])
        | vim = foldl' (vimKey halfView) named (vimTyped inp)
        | otherwise = named

      V2 _ wheelY = if inside then inputScroll inp else V2 0 0
      scrollSmooth =
        wheelScrollBehavior ScrollSmoothTrackpad (inputScrollSource inp) (inputScrollPhase inp) == ScrollSmooth
      deltaY = realToFrac wheelY * 3 :: Double
      directThumb = ftDrag ftKeys /= DragNone
      rows1 = ftRows ftKeys
      count1 = sizeofSmallArray rows1
      sel1 = selectedRow ftKeys
      maxY = maxScroll count1 viewRows
      revealing = ftReveal ftKeys && sel1 >= 0
      curY = ftScroll ftKeys
      (posIn, smoothIn)
        | directThumb =
            let p = clamp 0 maxY curY
             in (p, stillAxis p)
        | revealing =
            let p = clamp 0 maxY (followRow sel1 viewRows (curY + deltaY))
             in (p, stillAxis p)
        | deltaY /= 0 && not scrollSmooth =
            let p = clamp 0 maxY (curY + deltaY)
             in (p, stillAxis p)
        | deltaY /= 0 =
            let ax0 = ftSmooth ftKeys
                baseY = if saMoving ax0 then saTarget ax0 else curY
                targetY = clamp 0 maxY (baseY + deltaY)
             in if targetY /= curY
                  then
                    let jumpCap = max 12 (viewRows * 1.5)
                        (pStart, vStart)
                          | abs (targetY - curY) > jumpCap =
                              (targetY - signum (targetY - curY) * jumpCap, 0)
                          | otherwise = (curY, saVel ax0)
                     in (pStart, SmoothAxis targetY vStart True)
                  else (targetY, stillAxis targetY)
        | otherwise = (curY, ftSmooth ftKeys)
      dt = realToFrac (inputDeltaTime inp) :: Double
      lineHD = realToFrac (max 1 lineH) :: Double
      (scroll1, smooth1) = stepSmoothAxis dt smoothScrollTime maxY (0.25 / lineHD) (1.0 / lineHD) posIn smoothIn
      ft1 =
        ftKeys
          { ftScroll = scroll1
          , ftSmooth = smooth1
          , ftReveal = ftReveal ftKeys && sel1 < 0 && not (null (ftPending ftKeys))
          , ftPressed = pressedNow
          }
      hovered = if inside && not overBar then floor (scroll1 + realToFrac (localY / lineH)) else -1

  pure
    TreeFrame
      { tfTree = ft1
      , tfOpened = openedByMouse <|> openedByKey
      , tfRequest = asked
      , tfHovered = if hovered >= 0 && hovered < count1 then hovered else -1
      , tfThumbHot = overBar || ftDrag ft1 /= DragNone
      , tfViewRows = viewRows
      }
  where
    applyKey (ft0', op, ask) k =
      let ft = ft0' {ftAppKeys = Nothing}
          rows = ftRows ft
          n = sizeofSmallArray rows
          here = selectedRow ft
          sel = rowAt rows here
       in case k of
            KeyUp -> (selectRow (if here < 0 then n - 1 else here - 1) ft, op, ask)
            KeyDown -> (selectRow (if here < 0 then 0 else here + 1) ft, op, ask)
            KeyHome -> (selectRow 0 ft, op, ask)
            KeyEnd -> (selectRow (n - 1) ft, op, ask)
            KeyLeft -> case sel of
              Just r | rowOpen r -> (toggle (rowPath r) ft, op, ask)
              Just r -> (selectRow (parentOf rows here (rowDepth r)) ft, op, ask)
              Nothing -> (ft, op, ask)
            KeyRight -> case sel of
              Just r | rowDir r && not (rowOpen r) -> (toggle (rowPath r) ft, op, ask)
              Just r | rowDir r -> (selectRow (here + 1) ft, op, ask)
              _ -> (ft, op, ask)
            KeyEnter -> case sel of
              Just r | rowDir r -> (toggle (rowPath r) ft, op, ask)
              Just r -> (ft, Just (rowPath r), ask)
              Nothing -> (ft, op, ask)
            KeyEscape -> (ft {ftVimPending = ""}, op, ask)
            _ -> (ft, op, ask)

    vimTyped inp
      | modCtrl mods && not (modAlt mods) && not (modSuper mods) = [c' | KeyChar c <- toList (inputKeys inp), Just c' <- [control c]]
      | modSuper mods = []
      | otherwise = T.unpack (inputChars inp)
      where
        mods = inputModifiers inp
        control = \case
          'd' -> Just '\EOT'
          'u' -> Just '\NAK'
          _ -> Nothing

    -- Try Vim app/leader sequences first; replay buffered chars as tree keys if none match.
    vimKey half (ft0', op, asks) c =
      let ks = fromMaybe "" (ftAppKeys ft0')
          ft = ft0' {ftAppKeys = Nothing}
       in case appStep (ks <> [c]) of
            Got rs -> (ft, op, asks ++ rs)
            More -> (ft0' {ftAppKeys = Just (ks <> [c])}, op, asks)
            Bad -> foldl' (treeKey half) (ft, op, asks) (ks <> [c])

    treeKey half (ft0', op, ask) c
      | isDigit c && (c /= '0' || not (null digits)) && null prefix =
          (ft0' {ftVimPending = take 6 (pending ++ [c])}, op, ask)
      | otherwise = case (prefix, c) of
          ("g", 'g') -> (goRow (maybe 0 (subtract 1) counted), op, ask)
          ("", 'g') -> (ft {ftVimPending = pending ++ "g"}, op, ask)
          ("", 'G') -> (goRow (maybe (n - 1) (subtract 1) counted), op, ask)
          ("", 'j') -> (walk count, op, ask)
          ("", 'k') -> (walk (negate count), op, ask)
          ("", '\EOT') -> (walk (count * half), op, ask)
          ("", '\NAK') -> (walk (negate (count * half)), op, ask)
          ("", 'h') -> applyKey (ft, op, ask) KeyLeft
          ("", 'l') -> case rowAt rows here of
            Just r | not (rowDir r) -> (ft, Just (rowPath r), ask)
            _ -> applyKey (ft, op, ask) KeyRight
          ("", k) | k == 'o' || k == 'O' -> applyKey (ft, op, ask) KeyEnter
          ("", '-') | hasParentRoot ft -> ((parentRoot ft) {ftSelected = Just (ftRoot ft), ftReveal = True}, op, ask)
          _ -> (ft, op, ask)
      where
        pending = ftVimPending ft0'
        ft = ft0' {ftVimPending = ""}
        (digits, prefix) = span isDigit pending
        counted = readMaybe digits :: Maybe Int
        count = fromMaybe 1 counted
        rows = ftRows ft
        n = sizeofSmallArray rows
        here = selectedRow ft
        goRow i = selectRow (clamp 0 (n - 1) i) ft
        walk by
          | here < 0 = goRow (if by > 0 then by - 1 else n + by)
          | otherwise = goRow (here + by)

    parentOf rows i depth = go (i - 1)
      where
        go j
          | j < 0 = -1
          | rowDepth (indexSmallArray rows j) < depth = j
          | otherwise = go (j - 1)

--------------------------------------------------------------------------------
-- Layout constants
--------------------------------------------------------------------------------

treeIndent, treeChevron, treeBarW, treeHeaderPad :: Float
treeIndent = 14
treeChevron = 14
treeBarW = 10
treeHeaderPad = rowPad + treeChevron + 2

maxScroll :: Int -> Double -> Double
maxScroll rowCount viewRows = max 0 (fromIntegral rowCount - viewRows)

treeScroller :: Rect -> Int -> Double -> Scroller
treeScroller rect rowCount viewRows =
  Scroller (rectH rect) (viewRows / max 1 (fromIntegral rowCount)) (maxScroll rowCount viewRows)
