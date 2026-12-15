{- cabal:
build-depends: base >=4.16 && <5, aeson >=2, bytestring, directory, filepath, http-types, process, text, wai, warp
-}
-- Read-only explorer: agentServer ROOT HTML PORT MAX_BYTES PAGE_SIZE
{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
module Main where

import Data.Aeson (Value)
import Data.Text (Text)
import Numeric.Natural (Natural)

import Data.Aeson
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Aeson.Types (parseEither)
import qualified Data.Aeson.KeyMap as KM
import Control.Exception
import Control.Monad
import System.Directory
import System.FilePath
import System.IO
import System.IO.Error
import System.Environment
import System.Exit
import System.Process
import System.Timeout
import qualified Network.Wai as W
import qualified Network.Wai.Handler.Warp as Warp
import Network.HTTP.Types hiding (Query, parseQuery, statusCode)
import Text.Read
import Data.String (fromString)
import Data.List (isPrefixOf)
import Data.Char (isHexDigit)

-- pure code.

newtype Cursor = Cursor Natural
newtype Revision = Revision Text
newtype ByteLimit = ByteLimit Int
newtype PageSize = PageSize Int
newtype Port = Port Int
data Config = Config { root :: FilePath, html :: FilePath, port :: Port, maxBytes :: ByteLimit, pageSize :: PageSize }
data ReadError = BadRequest | Forbidden | NotFound | MethodNotAllowed | CursorAhead | CorruptLog | TooLarge | Recovering | Unavailable | Internal deriving (Eq, Show)
data Query = Html | Snapshot | Pulse | Brain | Revisions | Diffs Cursor | Diff Revision Revision
type ResponseBody = Value
data Reply = HtmlReply Text | JsonReply ResponseBody
data Constants = Constants { trackedFiles :: [FilePath], gitTimeoutMicros :: Int }
constants :: Constants
constants = Constants ["state.json","ontology.json","anticipatory.json","events.json","review.json"] 5000000
parseConfig :: [String] -> Either ReadError Config
parseConfig [r,h,p,b,s] = case (readMaybe p,readMaybe b,readMaybe s) of
  (Just pn,Just bn,Just sn) | pn>0 && pn<65536 && bn>0 && bn<(maxBound-4096) `div` 3 && sn>0 -> Right (Config r h (Port pn) (ByteLimit bn) (PageSize sn))
  _ -> Left BadRequest
parseConfig _ = Left BadRequest
parseQuery :: Text -> [(Text, Maybe Text)] -> Either ReadError Query
parseQuery path params
  | any (\k -> length (filter ((==k) . fst) params)>1) ["after","from","to"] = Left BadRequest
  | otherwise = case path of
    "/" -> Right Html
    "/snapshot" -> Right Snapshot
    "/pulse" -> Right Pulse
    "/brain" -> Right Brain
    "/revisions" -> Right Revisions
    "/diffs" -> case lookup "after" params of
      Nothing -> Right (Diffs (Cursor 0))
      Just (Just t) | not (T.null t) && T.all (\c -> c>='0' && c<='9') t -> maybe (Left BadRequest) (Right . Diffs . Cursor) (readMaybe (T.unpack t))
      _ -> Left BadRequest
    "/diff" -> Diff <$> revision "from" <*> revision "to"
    _ -> Left NotFound
    where
          revision :: Text -> Either ReadError Revision
          revision k = case lookup k params of
            Just (Just t) | T.length t `elem` [40,64] && T.all isHexDigit t -> Right (Revision t)
            _ -> Left BadRequest
statusCode :: ReadError -> Int
statusCode e = case e of
  BadRequest -> 400
  Forbidden -> 403
  NotFound -> 404
  MethodNotAllowed -> 405
  CursorAhead -> 409
  CorruptLog -> 409
  TooLarge -> 413
  Recovering -> 503
  Unavailable -> 503
  Internal -> 500
errorText :: ReadError -> Text
errorText e = case e of
  BadRequest -> "bad-request"
  Forbidden -> "forbidden"
  NotFound -> "not-found"
  MethodNotAllowed -> "method-not-allowed"
  CursorAhead -> "cursor-ahead"
  CorruptLog -> "corrupt-log"
  TooLarge -> "too-large"
  Recovering -> "recovering"
  Unavailable -> "unavailable"
  Internal -> "internal"
instance Exception ReadError
size :: Config -> Int
size c = let ByteLimit n = maxBytes c in n
page :: Config -> Int
page c = let PageSize n = pageSize c in n


-- Same wire invariants as sapi4agent.MutationLog; this service never writes logs.
data LogRecord = LogRecord { sequenceNumber :: Integer, recordValue :: Value }
decodeRecord :: B.ByteString -> Either ReadError LogRecord
decodeRecord bytes = either (const (Left CorruptLog)) Right $ do
  value <- eitherDecodeStrict bytes
  parseEither (withObject "record" (\o -> do
    n <- o .: "seq"
    tx <- o .: "tx"
    at <- o .: "at"
    file <- o .: "file"
    prior <- o .: "before"
    (present,before) <- withObject "before" (\v -> (,) <$> v .: "present" <*> v .: "value") prior
    patches <- o .: "patch"
    case patches of
      [patch] -> withObject "patch" (\v -> do
        op <- v .: "op"
        path <- v .: "path"
        unless (path == (""::Text)) (fail "non-root patch")
        if op == ("remove"::Text) then
          unless (present && not (KM.member "value" v)) (fail "invalid remove")
        else do
          after <- v .: "value"
          unless (op == (if present then "replace" else "add") &&
            (not present || after /= (before::Value))) (fail "invalid replacement")) patch
      _ -> fail "one root patch required"
    unless (n>0 && tx==show n && (at::Integer)>=0 && file `elem` trackedFiles constants &&
      (present || before==Null)) (fail "invalid record")
    pure (LogRecord n value))) value

-- io.

readQuery :: Config -> Query -> IO (Either ReadError Reply)
readQuery c q = catches (Right <$> query c q) [Handler (\(e::ReadError) -> pure (Left e)),Handler (\(_::IOException) -> pure (Left Internal))]

safe :: FilePath -> IO ()
safe p = do
  link <- pathIsSymbolicLink p `catch` (\e -> if isDoesNotExistError e then pure False else throwIO e)
  when link (throwIO Forbidden)
readBound :: FilePath -> Int -> IO B.ByteString
readBound p n = do
  safe p
  exists <- doesFileExist p
  unless exists (throwIO NotFound)
  withBinaryFile p ReadMode $ \h -> do
    b <- B.hGet h (n+1)
    when (B.length b>n) (throwIO TooLarge)
    pure b
textBytes :: B.ByteString -> IO Text
textBytes = either (const (throwIO TooLarge)) pure . TE.decodeUtf8'
pending :: Config -> IO ()
pending c = forM_ [".pending.json",".diffs.pending.json"] $ \n -> do
  let p=root c </> n
  safe p
  exists <- doesPathExist p
  when exists (throwIO Recovering)
stable :: Config -> IO a -> IO a
stable c action = do
  pending c
  value <- action `catch` (\(err::ReadError) -> pending c >> throwIO err)
  pending c
  pure value
query :: Config -> Query -> IO Reply
query c Html = HtmlReply <$> (readBound (html c) (size c) >>= textBytes)
query c Brain = JsonReply . object . (:[]) . ("source" .=) <$> (readBound (root c </> "brain.hs") (size c) >>= textBytes)
query c Pulse = do
  let path = root c </> ".pulse.json"
  safe path
  exists <- doesFileExist path
  if not exists then pure (JsonReply Null) else do
    bytes <- readBound path (min 4096 (size c))
    let parse = withObject "pulse" $ \o -> do
          run <- o .: "run"
          n <- o .: "seq"
          at <- o .: "at"
          eligible <- o .: "eligible"
          unless (not (T.null run) && (n::Integer)>0 && (at::Integer)>0 && (eligible::Integer)>=0)
            (fail "invalid pulse")
          pure (object ["run" .= run,"seq" .= n,"at" .= at,"eligible" .= eligible])
    either (const (throwIO Unavailable)) (pure . JsonReply) (eitherDecodeStrict bytes >>= parseEither parse)
query c Snapshot = stable c $ do
  pairs <- forM (trackedFiles constants) $ \n -> do
    v <- (do b <- readBound (root c </> n) (size c)
             pure $ either (const (object ["status" .= ("invalid"::Text)])) (\x -> object ["status" .= ("ok"::Text),"value" .= (x::Value)]) (eitherDecodeStrict b)) `catch` (\e -> case e of
               NotFound -> pure (object ["status" .= ("missing"::Text)])
               TooLarge -> pure (object ["status" .= ("too-large"::Text)])
               _ -> throwIO e)
    pure (T.pack n,v)
  pure (JsonReply (object ["files" .= pairsObject pairs,"consistency" .= ("per-file"::Text)]))
query c (Diffs (Cursor after)) = stable c $ do
  let path = root c </> "diffs.jsonl"
  safe path
  exists <- doesFileExist path
  (lastN,entries) <- if exists then withBinaryFile path ReadMode (readChunk 0 [] 0 0 []) else pure (0,[])
  when (toInteger after>lastN) (throwIO CursorAhead)
  let next = if null entries then toInteger after else sequenceNumber (last entries)
  pure (JsonReply (object ["entries" .= map recordValue entries, "next" .= next,
    "last" .= lastN, "hasMore" .= (next<lastN)]))
  where
  -- Bound individual lines, retain only one response page, scan the whole log.
  readChunk n selected count len parts handle = do
    chunk <- B.hGetSome handle 32768
    if B.null chunk then pure (n,reverse selected)
    else consume n selected count len parts chunk handle
  consume n selected count len parts chunk handle = do
    let (prefix,suffix) = B.break (==10) chunk
        len' = len+B.length prefix
    when (len'>3*size c+4096) (throwIO CorruptLog)
    if B.null suffix then readChunk n selected count len' (prefix:parts) handle else do
      record <- either throwIO pure (decodeRecord (B.concat (reverse (prefix:parts))))
      unless (sequenceNumber record==n+1) (throwIO CorruptLog)
      let pick = n+1>toInteger after && count<page c
          selected' = if pick then record:selected else selected
          count' = if pick then count+1 else count
          rest = B.drop 1 suffix
      if B.null rest then readChunk (n+1) selected' count' 0 [] handle
      else consume (n+1) selected' count' 0 [] rest handle
query c Revisions = do
  gitRoot c
  exists <- doesDirectoryExist (root c </> ".git")
  rows <- if not exists then pure [] else do
    (ec,out) <- git c ["log","--format=%H%x09%s","-n",show (page c),"--","brain.hs"]
    if ec==ExitSuccess then pure (T.lines out) else do
      (headCode,_) <- git c ["rev-parse","--verify","HEAD"]
      if headCode/=ExitSuccess then do
        (refsCode,refs) <- git c ["for-each-ref","--format=%(objectname)"]
        if refsCode==ExitSuccess && T.null refs then pure [] else throwIO Unavailable
      else throwIO Unavailable
  pure (JsonReply (object ["revisions" .= map (\row -> let (a,b)=T.breakOn "\t" row in object ["id" .= a,"subject" .= T.drop 1 b]) rows]))
query c (Diff (Revision from) (Revision to)) = do
  forM_ [from,to] $ \sha -> do
    (ec,_) <- git c ["cat-file","-e",T.unpack sha ++ "^{commit}"]
    unless (ec==ExitSuccess) (throwIO NotFound)
  (ec,out) <- git c ["diff","--no-ext-diff","--no-textconv",T.unpack from,T.unpack to,"--","brain.hs"]
  unless (ec==ExitSuccess) (throwIO Unavailable)
  pure (JsonReply (object ["diff" .= out]))
pairsObject :: [(Text, Value)] -> Value
pairsObject xs = object [fromString (T.unpack k) .= v | (k,v)<-xs]
git :: Config -> [String] -> IO (ExitCode, Text)
git c args = do
  gitRoot c
  absoluteRoot <- makeAbsolute (root c)
  inherited <- getEnvironment
  let cleanEnv = [(k,v) | (k,v) <- inherited, not ("GIT_" `isPrefixOf` k)] ++ [("GIT_OPTIONAL_LOCKS","0"),("GIT_NO_REPLACE_OBJECTS","1"),("GIT_CONFIG_NOSYSTEM","1"),("GIT_CONFIG_GLOBAL","/dev/null"),("GIT_TERMINAL_PROMPT","0")]
  result <- timeout (gitTimeoutMicros constants) $ withCreateProcess ((proc "git" (["--git-dir=" ++ (absoluteRoot </> ".git"), "--work-tree=" ++ absoluteRoot] ++ args)) {cwd=Just (root c),env=Just cleanEnv,std_in=NoStream,std_out=CreatePipe,std_err=NoStream}) $ \_ mout _ ph -> case mout of
    Nothing -> throwIO Unavailable
    Just h -> do
      b <- B.hGet h (size c+1)
      when (B.length b>size c) (terminateProcess ph >> throwIO TooLarge)
      ec <- waitForProcess ph
      txt <- textBytes b
      pure (ec,txt)
  maybe (throwIO Unavailable) pure result
gitRoot :: Config -> IO ()
gitRoot c = do
  safe (root c)
  let p=root c </> ".git"
  safe p
  exists <- doesPathExist p
  when exists $ do
    directory <- doesDirectoryExist p
    unless directory (throwIO Forbidden)
    forM_ ["commondir","objects/info/alternates"] $ \name -> do
      safe (p </> name)
      external <- doesPathExist (p </> name)
      when external (throwIO Forbidden)
    forM_ ["objects","refs","HEAD","config"] (safe . (p </>))
decodeRequest :: W.Request -> Either ReadError Query
decodeRequest req = do
  path <- utf (W.rawPathInfo req)
  params <- traverse (\(k,v) -> (,) <$> utf k <*> traverse utf v) (W.queryString req)
  parseQuery path params
  where
    utf :: B.ByteString -> Either ReadError Text
    utf = either (const (Left BadRequest)) Right . TE.decodeUtf8'
serve :: Config -> IO ()
serve c = do
  safe (root c)
  exists <- doesDirectoryExist (root c)
  unless exists (throwIO BadRequest)
  let Port pn=port c
  Warp.runSettings (Warp.setPort pn (Warp.setHost "127.0.0.1" Warp.defaultSettings)) $ \req respond -> do
    let host=lookup hHost (W.requestHeaders req)
        allowed=map (TE.encodeUtf8 . T.pack . (++(":"++show pn))) ["localhost","127.0.0.1"]
        origin=lookup "Origin" (W.requestHeaders req)
        auth=length (filter ((==hHost) . fst) (W.requestHeaders req))==1 && length (filter ((=="Origin") . fst) (W.requestHeaders req))<=1 && maybe False (`elem` allowed) host && maybe True (\o -> Just o == (("http://" <>) <$> host)) origin
        parsed=if W.requestMethod req/="GET" then Left MethodNotAllowed else if not auth then Left Forbidden else decodeRequest req
    result <- either (pure . Left) (readQuery c) parsed
    case result of
      Left e -> respond (W.responseLBS (mkStatus (statusCode e) "") [(hContentType,"application/json"),(hCacheControl,"no-store"),("X-Content-Type-Options","nosniff")] (encode (object ["error" .= (errorText e::Text)])))
      Right (HtmlReply t) -> respond (W.responseLBS status200 [(hContentType,"text/html; charset=utf-8"),(hCacheControl,"no-store"),("X-Content-Type-Options","nosniff")] (L.fromStrict (TE.encodeUtf8 t)))
      Right (JsonReply v) -> respond (W.responseLBS status200 [(hContentType,"application/json"),(hCacheControl,"no-store"),("X-Content-Type-Options","nosniff")] (encode v))
main :: IO ()
main = getArgs >>= either (const exitFailure) serve . parseConfig
