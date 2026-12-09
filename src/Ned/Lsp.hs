-- | Minimal JSON-RPC Language Server Protocol client (full-document sync,
-- diagnostics, go-to-definition, and hover). Blocking calls belong on worker threads.
module Ned.Lsp
  ( Servers
  , newServers
  , stopServers
  , Server
  , serverFor
  , didNotStart
  , Diagnostic (..)
  , severityName
  , syncDoc
  , definition
  , hover
  , languageId
  , toUtf16
  , fromUtf16
  , uriPath
  , Latest
  , newLatest
  , handLatest
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Exception (SomeException, finally, onException, throwIO, try)
import Control.Monad (forever, unless, void, (<=<))
import Data.Aeson.Micro (Value (..), decodeStrict, encodeStrict, object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (chr, isAlphaNum, ord, toLower)
import Data.Functor ((<&>))
import Data.IORef
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Numeric (readHex, showHex)
import System.FilePath (isPathSeparator, takeFileName)
import System.Info (os)
import System.IO
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, proc, shell, terminateProcess)

-- | Active language servers keyed by @(command, root)@; 'Nothing' marks a failed start.
data Servers = Servers
  { srvsMap :: !(MVar (Map ([String], FilePath) (Maybe Server)))
  , srvsLive :: !(IORef (Bool, Int, Map Int ProcessHandle))
  }

newServers :: IO Servers
newServers = Servers <$> newMVar Map.empty <*> newIORef (False, 0, Map.empty)

-- | Terminate all running or starting language servers without blocking on in-flight startups.
stopServers :: Servers -> IO ()
stopServers (Servers _ live) = do
  ps <- atomicModifyIORef' live $ \(_, next, m) -> ((True, next, Map.empty), Map.elems m)
  mapM_ (void . try @SomeException . terminateProcess) ps

data Server = Server
  { srvIn :: !(MVar Handle)
  , srvNext :: !(IORef Int)
  , srvWaiting :: !(IORef (Maybe (Map Int (MVar (Either Text Value))))) -- ^ Pending requests; 'Nothing' once stopped.
  , srvDocs :: !(MVar (Map FilePath (Int, Text)))                        -- ^ Last synced @(version, text)@ per file.
  , srvDiagnosed :: !(FilePath -> [Diagnostic] -> IO ())
  , srvProc :: !ProcessHandle
  , srvProcKey :: !Int
  }

data Diagnostic = Diagnostic
  { diagStart :: !(Int, Int) -- ^ @(line, utf16Col)@
  , diagEnd :: !(Int, Int)
  , diagSeverity :: !Int     -- ^ 1=error, 2=warning, 3=info, 4=hint
  , diagMessage :: !Text
  }
  deriving (Eq, Show)

severityName :: Int -> Text
severityName = \case
  1 -> "error"
  2 -> "warning"
  3 -> "info"
  4 -> "hint"
  _ -> "note"

-- | Return a running server for @(cmd, root)@, starting or restarting it if needed.
serverFor :: Servers -> (FilePath -> [Diagnostic] -> IO ()) -> [String] -> FilePath -> IO Server
serverFor servers diagnosed cmd root = either throwIO pure <=< modifyMVar (srvsMap servers) $ \running -> do
  let fresh =
        try @SomeException (start servers diagnosed cmd root) <&> \r ->
          (Map.insert (cmd, root) (either (const Nothing) Just r) running, r)
  case Map.lookup (cmd, root) running of
    Just (Just s) ->
      readIORef (srvWaiting s) >>= \case
        Just _ -> pure (running, Right s)
        Nothing -> stopServer servers s >> fresh
    _ -> fresh

didNotStart :: Servers -> [String] -> FilePath -> IO Bool
didNotStart servers cmd root =
  withMVar (srvsMap servers) $ \running -> case Map.lookup (cmd, root) running of
    Nothing -> pure False
    Just Nothing -> pure True
    Just (Just s) -> isNothing <$> readIORef (srvWaiting s)

start :: Servers -> (FilePath -> [Diagnostic] -> IO ()) -> [String] -> FilePath -> IO Server
start servers diagnosed cmd root = do
  cp <- serverProcess cmd
  -- Redirect all standard handles so Windows sets CREATE_NO_WINDOW and does not flash a console.
  (Just hin, Just hout, Just herr, ph) <-
    createProcess
      cp
        { cwd = Just root
        , std_in = CreatePipe
        , std_out = CreatePipe
        , std_err = CreatePipe
        , use_process_jobs = True
        }
  tok <- atomicModifyIORef' (srvsLive servers) $ \(closed, next, m) ->
    if closed
      then ((True, next, m), Nothing)
      else ((False, next + 1, Map.insert next ph m), Just next)
  key <- case tok of
    Just k -> pure k
    Nothing -> do
      void (try @SomeException (terminateProcess ph))
      mapM_ (void . try @SomeException . hClose) [hin, hout, herr]
      ioError (userError "the language server stopped")
  mapM_ (`hSetBinaryMode` True) [hin, hout, herr]
  void . forkIO $ drainStderr herr
  s <- Server <$> newMVar hin <*> newIORef 0 <*> newIORef (Just Map.empty) <*> newMVar Map.empty <*> pure diagnosed <*> pure ph <*> pure key
  void . forkIO $ do
    _ <- try @SomeException (forever (readMessage hout >>= answer s))
    waiting <- atomicModifyIORef' (srvWaiting s) (Nothing,)
    mapM_ (mapM_ (`putMVar` Left "the language server stopped")) waiting
    void (try @SomeException (hClose hout))
  (`onException` stopServer servers s) $ do
    _ <- orFail =<< call s "initialize" (object ["processId" .= Null, "rootUri" .= pathUri root, "capabilities" .= capabilities])
    notify s "initialized" (object [])
  pure s

-- | Use 'shell' for Windows @cmd /c@ so 'process' does not quote @/c@ and the command string.
serverProcess :: [String] -> IO CreateProcess
serverProcess = \case
  [] -> ioError (userError "the shell to run language servers in is empty")
  [prog, flag, line]
    | os == "mingw32"
    , map toLower (takeFileName prog) `elem` ["cmd", "cmd.exe"]
    , map toLower flag == "/c" ->
        pure (shell line)
  prog : args -> pure (proc prog args)

-- | Forward server stderr when attached, and keep draining once stderr is unavailable (Windows GUI).
drainStderr :: Handle -> IO ()
drainStderr h = void (try @SomeException (go True)) `finally` void (try @SomeException (hClose h))
  where
    go forward = do
      chunk <- BS.hGetSome h 4096
      unless (BS.null chunk) $ do
        forward' <-
          if forward
            then either (const False) (const True) <$> try @SomeException (BS.hPut stderr chunk >> hFlush stderr)
            else pure False
        go forward'

stopServer :: Servers -> Server -> IO ()
stopServer servers s = do
  atomicModifyIORef' (srvsLive servers) $ \(closed, next, m) -> ((closed, next, Map.delete (srvProcKey s) m), ())
  waiting <- atomicModifyIORef' (srvWaiting s) (Nothing,)
  mapM_ (mapM_ (`putMVar` Left "the language server stopped")) waiting
  void (try @SomeException (terminateProcess (srvProc s)))
  void (try @SomeException (withMVar (srvIn s) hClose))

capabilities :: Value
capabilities = object ["textDocument" .= object ["hover" .= object ["contentFormat" .= (["markdown", "plaintext"] :: [Text])]]]

orFail :: Either Text a -> IO a
orFail = either (throwIO . userError . T.unpack) pure

answer :: Server -> Value -> IO ()
answer s = \case
  Object m
    | Just (String "textDocument/publishDiagnostics") <- Map.lookup "method" m
    , Just (Object p) <- Map.lookup "params" m
    , Just (String uri) <- Map.lookup "uri" p
    , Just path <- uriPath uri ->
        srvDiagnosed s path $ case Map.lookup "diagnostics" p of
          Just (Array ds) -> mapMaybe diagnostic ds
          _ -> []
    | Just n <- Map.lookup "id" m, Just _ <- Map.lookup "method" m ->
        send s (object ["jsonrpc" .= ("2.0" :: Text), "id" .= n, "result" .= Null])
    | Just (Number n) <- Map.lookup "id" m -> do
        let k = round n
        box <- atomicModifyIORef' (srvWaiting s) $ \case
          Nothing -> (Nothing, Nothing)
          Just w -> (Just (Map.delete k w), Map.lookup k w)
        mapM_ (`putMVar` reply m) box
  _ -> pure ()
  where
    diagnostic = \case
      Object d
        | Just (Object r) <- Map.lookup "range" d
        , Just from <- position =<< Map.lookup "start" r
        , Just to <- position =<< Map.lookup "end" r
        , Just (String msg) <- Map.lookup "message" d ->
            Just (Diagnostic from to (case Map.lookup "severity" d of Just (Number n) -> round n; _ -> 1) msg)
      _ -> Nothing
    reply m = case Map.lookup "error" m of
      Just (Object e) | Just (String msg) <- Map.lookup "message" e -> Left msg
      Just _ -> Left "the language server answered with an error"
      Nothing -> Right (Map.findWithDefault Null "result" m)

call :: Server -> Text -> Value -> IO (Either Text Value)
call s method params = do
  n <- atomicModifyIORef' (srvNext s) (\i -> (i + 1, i))
  box <- newEmptyMVar
  live <- atomicModifyIORef' (srvWaiting s) $ \case
    Nothing -> (Nothing, False)
    Just w -> (Just (Map.insert n box w), True)
  if not live
    then pure (Left "the language server stopped")
    else do
      send s (object ["jsonrpc" .= ("2.0" :: Text), "id" .= n, "method" .= method, "params" .= params])
      takeMVar box

notify :: Server -> Text -> Value -> IO ()
notify s method params = send s (object ["jsonrpc" .= ("2.0" :: Text), "method" .= method, "params" .= params])

send :: Server -> Value -> IO ()
send s msg = withMVar (srvIn s) $ \h -> do
  let body = encodeStrict msg
  BS.hPut h (BC.pack ("Content-Length: " <> show (BS.length body) <> "\r\n\r\n") <> body)
  hFlush h

readMessage :: Handle -> IO Value
readMessage h = headers Nothing
  where
    headers len = do
      l <- BC.filter (/= '\r') <$> BC.hGetLine h
      case BC.break (== ':') l of
        ("", _) -> maybe (headers Nothing) body len
        (name, rest)
          | BC.map toLower name == "content-length", Just (n, _) <- BC.readInt (BC.dropWhile (== ' ') (BS.drop 1 rest)) -> headers (Just n)
          | otherwise -> headers len
    body n = maybe (ioError (userError "the language server sent something that is not JSON")) pure . decodeStrict =<< BS.hGet h n

syncDoc :: Server -> FilePath -> Text -> Text -> IO ()
syncDoc s path lang text = modifyMVar_ (srvDocs s) $ \docs -> case Map.lookup path docs of
  Nothing -> do
    notify s "textDocument/didOpen" $
      object ["textDocument" .= object ["uri" .= pathUri path, "languageId" .= lang, "version" .= (0 :: Int), "text" .= text]]
    pure (Map.insert path (0, text) docs)
  Just (v, old)
    | old /= text -> do
        notify s "textDocument/didChange" $
          object
            [ "textDocument" .= object ["uri" .= pathUri path, "version" .= (v + 1)]
            , "contentChanges" .= [object ["text" .= text]]
            ]
        pure (Map.insert path (v + 1, text) docs)
    | otherwise -> pure docs

definition :: Server -> FilePath -> (Int, Int) -> IO (Maybe (FilePath, (Int, Int)))
definition s path pos = located <$> (orFail =<< call s "textDocument/definition" (atPosition path pos))
  where
    located = \case
      Array (v : _) -> located v
      Object m
        | Just (String uri) <- Map.lookup "uri" m <|> Map.lookup "targetUri" m
        , Just (Object r) <- Map.lookup "range" m <|> Map.lookup "targetSelectionRange" m
        , Just p <- position =<< Map.lookup "start" r ->
            (,p) <$> uriPath uri
      _ -> Nothing

hover :: Server -> FilePath -> (Int, Int) -> IO (Maybe Text)
hover s path pos = nonBlank . contents <$> (orFail =<< call s "textDocument/hover" (atPosition path pos))
  where
    contents = \case
      Object m | Just c <- Map.lookup "contents" m -> markup c
      _ -> ""
    markup = \case
      String t -> t
      Array vs -> T.intercalate "\n\n" (map markup vs)
      Object m
        | Just (String t) <- Map.lookup "value" m, Just (String lang) <- Map.lookup "language" m -> "```" <> lang <> "\n" <> t <> "\n```"
        | Just (String t) <- Map.lookup "value" m -> t
      _ -> ""
    nonBlank t = if T.null (T.strip t) then Nothing else Just t

position :: Value -> Maybe (Int, Int)
position = \case
  Object p | Just (Number l) <- Map.lookup "line" p, Just (Number c) <- Map.lookup "character" p -> Just (round l, round c)
  _ -> Nothing

atPosition :: FilePath -> (Int, Int) -> Value
atPosition path (l, c) =
  object ["textDocument" .= object ["uri" .= pathUri path], "position" .= object ["line" .= l, "character" .= c]]

languageId :: Text -> Text
languageId = \case
  "C++" -> "cpp"
  "C#" -> "csharp"
  "Shell" -> "shellscript"
  name -> T.toLower name

utf16Len :: Char -> Int
utf16Len ch = if ord ch > 0xFFFF then 2 else 1

toUtf16 :: Text -> Int -> Int
toUtf16 l c = T.foldl' (\n ch -> n + utf16Len ch) 0 (T.take c l)

fromUtf16 :: Text -> Int -> Int
fromUtf16 l u = go 0 0 l
  where
    go !col !acc t = case T.uncons t of
      Just (ch, rest) | let acc' = acc + utf16Len ch, acc' <= u -> go (col + 1) acc' rest
      _ -> col

pathUri :: FilePath -> Text
pathUri path = "file://" <> T.pack (concatMap escape (BS.unpack (T.encodeUtf8 (T.pack slashed))))
  where
    slashed = (if take 1 path == "/" then "" else "/") <> map (\c -> if isPathSeparator c then '/' else c) path
    escape w
      | isAlphaNum c && w < 128 || c `elem` ("/-._~:" :: String) = [c]
      | otherwise = '%' : (if w < 16 then "0" else "") <> showHex w ""
      where
        c = chr (fromIntegral w)

uriPath :: Text -> Maybe FilePath
uriPath uri = do
  rest0 <- T.stripPrefix "file://" uri
  let rest = fromMaybe rest0 (T.stripPrefix "localhost" rest0)
      path = T.unpack (T.decodeUtf8Lenient (BS.pack (unescape (T.unpack rest))))
  -- Strip leading slash on Windows drive paths (file:///C:/x -> C:/x).
  pure $ case path of
    '/' : d : ':' : more -> d : ':' : more
    _ -> path
  where
    unescape = \case
      '%' : a : b : more | [(w, "")] <- readHex [a, b] -> w : unescape more
      c : more -> BS.unpack (T.encodeUtf8 (T.singleton c)) <> unescape more
      [] -> []

--------------------------------------------------------------------------------
-- Coalescing worker thread
--------------------------------------------------------------------------------

-- | Single-slot worker thread that drops superseded pending jobs.
data Latest = Latest !(IORef (Maybe (IO ()))) !(MVar ())

newLatest :: IO Latest
newLatest = do
  l@(Latest next ready) <- Latest <$> newIORef Nothing <*> newEmptyMVar
  void . forkIO . forever $ do
    takeMVar ready
    atomicModifyIORef' next (Nothing,) >>= mapM_ (void . try @SomeException)
  pure l

handLatest :: Latest -> IO () -> IO ()
handLatest (Latest next ready) job = writeIORef next (Just job) >> void (tryPutMVar ready ())
