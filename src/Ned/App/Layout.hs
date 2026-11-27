-- | Persistent window geometry and outer pane layout stored in @layout.json@.
module Ned.App.Layout
  ( layoutPath
  , loadLayout
  , saveLayout
  ) where

import Control.Exception (IOException, try)
import Data.Aeson.Micro (Object, Parser, Value, decodeStrict, encodeStrict, object, parseMaybe, withObject, (.!=), (.:), (.:?), (.=))
import qualified Data.ByteString as BS
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import NanoUI (Size (..))
import qualified NanoUI.Widgets.PaneGrid as G (GridAxis (..), GridNode (..))
import Ned.App.State
import Ned.FileTree (minTreeWidth)
import System.Directory (XdgDirectory (..), createDirectoryIfMissing, getXdgDirectory, renameFile)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)

layoutPath :: IO FilePath
layoutPath = (</> "layout.json") <$> getXdgDirectory XdgState "ned"

loadLayout :: FilePath -> App -> IO App
loadLayout path app =
  try @IOException (BS.readFile path) >>= \case
    Left _ -> pure app
    Right bytes -> pure (fromMaybe app (decodeStrict bytes >>= parseMaybe (withObject "layout" (laidOver app))))

laidOver :: App -> Object -> Parser App
laidOver app o = do
  let WindowLayout (Size w h) maximized treeW outerGrid = appLayout app
  w' <- o .:? "width" .!= w
  h' <- o .:? "height" .!= h
  maximized' <- o .:? "maximized" .!= maximized
  treeW' <- o .:? "treeWidth" .!= treeW
  shown <- o .:? "treeShown" .!= appTreeShown app
  outerGridValue <- o .:? "outerGrid"
  let outerGrid' = case outerGridValue >>= parseMaybe parseGridNode of
        Just tree | validOuterGrid tree -> Just tree
        _ -> outerGrid
  pure
    app
      { appLayout = WindowLayout (Size (max 320 w') (max 240 h')) maximized' (max minTreeWidth treeW') outerGrid'
      , appTreeShown = shown
      }

parseGridNode :: Value -> Parser G.GridNode
parseGridNode = withObject "pane grid node" $ \node ->
  node .:? "pane" >>= \case
    Just paneId -> pure (G.Pane paneId)
    Nothing -> do
      splitId <- node .: "split"
      axis <-
        (node .: "axis" :: Parser T.Text) >>= \case
          "vertical" -> pure G.AxisV
          "horizontal" -> pure G.AxisH
          _ -> fail "unknown pane grid axis"
      ratio <- node .: "ratio"
      first <- node .: "first" >>= parseGridNode
      second <- node .: "second" >>= parseGridNode
      pure (G.Split splitId axis ratio first second)

validOuterGrid :: G.GridNode -> Bool
validOuterGrid (G.Split splitId _ ratio (G.Pane first) (G.Pane second)) =
  ((first == treePaneId && second == editorPaneId) || (first == editorPaneId && second == treePaneId))
    && splitId > 0
    && splitId < (2 ^ (63 :: Int))
    && splitId /= first
    && splitId /= second
    && not (isNaN ratio || isInfinite ratio)
    && ratio >= 0
    && ratio <= 1
validOuterGrid _ = False

saveLayout :: FilePath -> App -> IO ()
saveLayout path app = do
  let tmp = path <> ".new"
  written <- try @IOException $ do
    createDirectoryIfMissing True (takeDirectory path)
    BS.writeFile tmp (encodeStrict (layoutJson app))
    renameFile tmp path
  either (\e -> hPutStrLn stderr ("The layout was not saved: " <> show e)) pure written

layoutJson :: App -> Value
layoutJson app =
  object
    [ "width" .= w
    , "height" .= h
    , "maximized" .= maximized
    , "treeWidth" .= (fromIntegral (round treeW :: Int) :: Float)
    , "treeShown" .= appTreeShown app
    , "outerGrid" .= (gridNodeValue <$> layoutOuterGrid (appLayout app))
    ]
  where
    WindowLayout (Size w h) maximized treeW _ = appLayout app

gridNodeValue :: G.GridNode -> Value
gridNodeValue (G.Pane paneId) = object ["pane" .= paneId]
gridNodeValue (G.PaneTabs _ active _) = object ["pane" .= active]
gridNodeValue (G.Split splitId axis ratio first second) =
  object
    [ "split" .= splitId
    , "axis" .= (case axis of G.AxisV -> "vertical" :: T.Text; G.AxisH -> "horizontal")
    , "ratio" .= ratio
    , "first" .= gridNodeValue first
    , "second" .= gridNodeValue second
    ]
