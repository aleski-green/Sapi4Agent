{- cabal:
build-depends: base >=4.16 && <5, aeson >=2, async, bytestring, directory, filepath, http-types, process, random, text, time, wai, warp
-}
{-# LANGUAGE TupleSections, DeriveGeneric, OverloadedStrings, ScopedTypeVariables #-}
-- Install GHC and libraries: cabal install --lib aeson wai warp http-types async random
-- Or resolve dependencies automatically: cabal run sapi4agent.hs -- serve FOLDER [PORT]
-- Run: runghc sapi4agent.hs serve FOLDER [PORT]
-- Or: ghc -threaded -O0 sapi4agent.hs -o sapi4agent
-- sapi4agent contract                 prints the JSON executable interface
-- sapi4agent verify-brain PATH        checks brain.hs or a standalone executable
-- sapi4agent brain METHOD             reads one JSON request and writes one JSON value
-- Inside FOLDER, edit prompts.toml, manifest.toml, connect.toml, or supply brain.hs / brain.exe
-- (brain on Unix). A custom executable takes METHOD as its only argument.
-- connect.toml selects the worker program, argument templates and JSONL event fields.
module Main where

import Control.Applicative ((<|>))
import Control.Concurrent
import Control.Concurrent.Async (withAsync,wait)
import qualified Control.Exception as E
import Control.Monad
import Data.Aeson
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAlphaNum,isAscii)
import Data.List (find,foldl')
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX
import GHC.Generics (Generic)
import GHC.IO.Encoding (setLocaleEncoding)
import qualified GHC.IO.Handle.Lock as Lock
import Network.HTTP.Types
import qualified Network.Wai as W
import qualified Network.Wai.Handler.Warp as Warp
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.IO
import System.IO.Error (isEOFError)
import System.Info (os)
import System.Process
import System.Random (randomIO)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import Data.Word (Word64)
import Numeric (showHex)

type J = Value
type Fields = [(K.Key,J)]

obj :: Fields -> J
obj = Object . KM.fromList
field :: J -> K.Key -> J
field (Object o) k = fromMaybe Null (KM.lookup k o)
field _ _ = Null
str :: J -> Text
str (String t) = t
str _ = ""
items :: J -> [J]
items (Array a) = foldr (:) [] a
items _ = []
change :: K.Key -> J -> J -> J
change k v (Object o) = Object (KM.insert k v o)
change k v _ = obj [(k,v)]
jsonText :: J -> Text
jsonText = TE.decodeUtf8 . L.toStrict . encode
jsonIO :: FromJSON a => L.ByteString -> IO a
jsonIO = either fail pure . eitherDecode
optionalFile path fallback = doesFileExist path >>= \yes -> if yes then L.readFile path >>= jsonIO else pure fallback
atomic path bytes = E.bracketOnError (openBinaryTempFile (takeDirectory path) ".pending")
  (\(p,h) -> hClose h >> removeFile p) $ \(p,h) -> L.hPut h bytes >> hClose h >> renameFile p path
fresh = T.pack . flip showHex "" <$> (randomIO :: IO Word64)
millis = floor . (*1000) <$> getPOSIXTime :: IO Integer
roles = ["fast","slow","do","code","judge"] :: [Text]
background w = w `elem` ["code","do"]
done s = s `elem` ["succeeded","failed","stopped"]
safeId t = not (T.null t) && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("-_~."::String))) t && t `notElem` [".",".."]
key = K.fromText

data Route = Auto Text | Start Text | Resume Text Text deriving (Eq,Show)
routeWorker (Auto _) = ""
routeWorker (Start w) = w
routeWorker (Resume w _) = w
parseRoute v = case str (field v "kind") of
  "auto" -> Auto <$> nonempty (str (field v "function"))
  "start" | valid -> Just (Start w)
  "resume" | valid -> Resume w <$> nonempty (str (field v "session"))
  _ -> Nothing
 where w=str (field v "worker"); valid=w `elem` take 4 roles

data Call = Call { call_id, request, state, worker :: Text, origin :: Text, parent :: J,
  progress, pending :: [Text], result, session :: Maybe Text } deriving (Generic,Show,Eq)
instance ToJSON Call
instance FromJSON Call
data Store = Store { calls :: [Call], memory, sessions :: J } deriving (Generic,Eq)
instance ToJSON Store
instance FromJSON Store
emptyStore = Store [] (obj []) (obj [])
getCall i = find ((==i) . call_id) . calls
replace c s = s {calls = map (\x -> if call_id x == call_id c then c else x) (calls s)}
snapshot c = obj ["call_id" .= call_id c,"state" .= (case state c of "waiting-input" -> "running"; "resume-queued" -> "queued"; other -> other),"worker" .= worker c,"log" .= progress c,"result" .= result c]
ref typ ident = obj ["parent_type" .= (typ::Text),"parent_id" .= (ident::Text)]
sample = Call "example" "Hello" "queued" "fast" "extrinsic" (ref "sapi" "self") [] [] Nothing Nothing

defaults = obj $ zip (map key roles) $ map String
  ["Answer the immediate question concisely. Cite the source of a recalled rule.",
   "Work through the request. Apply matching preferences and the current skill's steps to the supplied inputs. Ask for missing details.",
   "Use the current input, saved preferences and relevant skills to produce the requested output. Use a worked example only as an illustration. A one-time exception overrides the saved preference for this call. When asked for fields or a draft, return them directly. Honor later instructions in pending, including a request for a narrower result. Verify any claimed external actions.",
   "Propose a complete candidate for review. Preserve the active id and open path. For a skill supply trigger, steps and workedExample. Record an explicitly taught preference separately in updates on the same turn. When revising a skill, copy unrelated steps and example details verbatim. For a sapp revise the current HTML supplied in the catalog and return its full replacement in value.html. Address specific judge feedback.",
   "Review the proposed change against the request, previous version and interface check. Reply with JSON {verdict: approve or criticize, rationale: string}."]
has t = any (\p -> p `T.isInfixOf` T.toLower t)
wordsOf = T.words . T.map (\c -> if isAlphaNum c then c else ' ') . T.toCaseFold
tokens = filter useful . map (\w -> fromMaybe w (T.stripSuffix "s" w)) . wordsOf
  where useful w = T.length w>2 && w `notElem` T.words "the use for and from with when this that their field form input prepare fill out address show saved user current review return only step card draft task match need apply property preference resolve"
matches t entry = let v = field entry "value"
                      scope = T.unwords (filter (not . T.null) [str (field v k) | k <- ["trigger","appliesTo","name","meaning","purpose"]])
                  in has scope ["all tasks","everything","global"] || any (`elem` tokens t) (tokens scope)
                     || (not (T.null scope) && T.toCaseFold (T.strip scope) `T.isInfixOf` T.toCaseFold t)

idleNotice t | "?" `T.isInfixOf` t = False
idleNotice t = case wordsOf t of
  [] -> True
  ws -> ws `elem` map T.words ["idle","heartbeat","idle signal","no action needed","nothing to do"] ||
        (length ws==3 && drop 1 ws==["idle","signal"] && head ws `notElem` T.words "explain send simulate stop describe generate")

chooseWorker t
  | any (`elem` ws) (T.words "app application skill procedure sapp prompt brain") &&
    any (`elem` ws) (T.words "build create edit update change revise save add learn teach improve") = "code"
  | has t ["computer use","computer-use","use the browser","open ","download ","click ","workspace task","fill out","fill in"] = "do"
  | any (`elem` ws) ["prepare","complete","fill"] && any (`elem` ws) ["listing","form","card","worksheet"] = "do"
  | has t ["analyze","analyse","compare","reasoning","explain","make a plan","from now on","going forward"] = "slow"
  | otherwise = "fast"
 where ws=wordsOf t
revisionTag e = str (field e "id") <> "@" <> jsonText (field e "revision")
records mem group = items (field mem group)
revise history proposal =
  let ident = field proposal "id"
      old = find ((==ident) . flip field "id") (reverse history)
      number e = fromMaybe 0 (readMaybe (T.unpack (jsonText (field e "revision"))) :: Maybe Int)
  in change "revision" (toJSON (maybe 1 ((+1) . number) old)) $
     maybe proposal (\e -> change "parent" (field e "parent") proposal) old
merge mem e = let group = key (str (field e "kind"))
                  rows = records mem group
                  current = revise rows e
              in change group (toJSON (filter ((/=field e "id") . flip field "id") rows ++ [current])) mem

-- The default executable brain. All service-to-brain traffic uses the same JSON API.
methods = T.words "pulse impulse retrieve callSolver preparePrompt autoReply classifyFollowUp correctionScope extractMemo updateEpisodic consolidateMemo needUpdate"
defaultBrain :: Text -> J -> J
defaultBrain method p = case method of
  "pulse" -> fromMaybe Null $ listToMaybe [obj ["text" .= meaning,"parent" .= r] |
    e <- records mem "anticipatory", let v=field e "value"; r=ref "expectation" (str (field e "id")); meaning=str (field v "meaning"),
    Number due <- [field v "due"], Number now <- [field p "now"], due<=now, not (T.null meaning),
    all ((/=r) . flip field "parent") (items (field ctx "calls"))]
  "impulse" -> if idleNotice input then Null else obj ["text" .= input]
  "retrieve" -> toJSON [e | group <- ["skills","preferences","entities","associations","anticipatory","sapps"] ++ ["episodic" | recall],
                              e <- records mem group, matches subject e]
  "callSolver" -> let w = chooseWorker subject
                      prev = field c "session"
                      role = if prev/=Null then str (field c "worker") else w
                      sid = if prev/=Null then prev else field (field ctx "sessions") (key role)
                  in if T.toLower subject `elem` ["ping","health check"] then auto "ping"
                     else if has subject ["call status","how far along","work in progress"] then auto "progress"
                     else if recall then auto "recall"
                     else if sid/=Null && (prev/=Null || has subject ["continue","resume"]) then obj ["kind" .= String "resume","worker" .= role,"session" .= sid]
                     else obj ["kind" .= String "start","worker" .= role]
  "preparePrompt" -> obj ["roleInstructions" .= field (field p "prompts") (key (str (field p "worker"))),
      "request" .= field c "request","pending" .= field c "pending","inputs" .= field p "findings",
      "preferences" .= select "preferences","skills" .= select "skills"]
  "autoReply" -> String $ case str (field p "function") of
    "progress" -> case filter ((/=field c "call_id") . flip field "call_id") (items (field ctx "calls")) of
      [] -> "No earlier calls."
      xs -> T.unlines [str (field x "call_id")<>": "<>str (field x "state")<>" "<>str (field x "result") | x<-take 4 (reverse xs)]
    "recall" -> case select "preferences" of
      [] -> "I have no matching saved records."
      xs -> T.unlines [revisionTag e <> ": " <> str (field (field e "value") "instruction") <> " (source call " <> str (field e "causedBy") <> ")" | e<-xs]
    _ -> "pong"
  "classifyFollowUp" -> String $ if T.isSuffixOf "?" (T.strip input) || has input ["how far","progress","status"] then "question" else "instruction"
  "correctionScope" -> String $ if has input ["from now on","in future","always","going forward","remember"] then "futureCalls"
      else if has input ["this time","only","this form","this call"] then "thisCall" else "clarify"
  "extractMemo" -> toJSON $ obj ["kind" .= String "episodic","id" .= field c "call_id","value" .= obj
      ["meaning" .= T.unlines [subject,str (field c "result")],"experiencedAt" .= field p "now","tags" .= items (field p "tags")]] : items (field p "updates")
  "updateEpisodic" -> toJSON (items (field p "history") ++ [field p "entry"])
  "consolidateMemo" -> foldl' merge mem (items (field p "batch"))
  "needUpdate" -> Bool (str (field p "worker")=="code")
  _ -> Null
 where
  ctx = field p "context"; mem = field ctx "memory"; c = field p "call"; input = str (field p "text")
  subject = T.unwords (str (field c "request") : map str (items (field c "pending")))
  recall = has subject ["what do you remember","what do you recall","recall my","which saved","where did you learn"]
  auto name = obj ["kind" .= String "auto","function" .= String name]
  select group = filter ((==String group) . flip field "kind") (items (field p "findings"))

example = obj ["context" .= emptyStore,"call" .= sample,"text" .= String "Hello","now" .= (0::Int),"worker" .= String "fast",
  "findings" .= ([]::[J]),"prompts" .= defaults,"function" .= String "ping","updates" .= ([]::[J]),
  "history" .= ([]::[J]),"entry" .= obj ["id" .= String "example"],"batch" .= ([]::[J])]
isObj (Object _) = True
isObj _ = False
isArray (Array _) = True
isArray _ = False
isText (String _) = True
isText _ = False
shape method v = case method of
  "pulse" -> candidate
  "impulse" -> candidate
  "retrieve" -> arr
  "extractMemo" -> arr
  "updateEpisodic" -> arr
  "callSolver" -> isJust (parseRoute v)
  "preparePrompt" -> all (isText . field v) ["request","roleInstructions"] && all (isArray . field v) ["skills","preferences"]
  "classifyFollowUp" -> str v `elem` ["question","instruction"]
  "correctionScope" -> str v `elem` ["futureCalls","thisCall","clarify"]
  "autoReply" -> isText v
  "needUpdate" -> v `elem` [Bool True,Bool False]
  "consolidateMemo" -> isObj v
  _ -> False
 where candidate = v==Null || label "text"; label k = not (T.null (T.strip (str (field v k))))
       arr = isArray v

suffix = if os=="mingw32" then ".exe" else ""
type Command = (FilePath,[String])
invoke (exe,args) method packet = do
  reply <- timeout 30000000 $ readProcessWithExitCode exe (args++[T.unpack method]) (T.unpack (jsonText packet))
  case reply of
    Just (ExitSuccess,out,_) -> do
      v <- jsonIO (L.fromStrict (TE.encodeUtf8 (T.pack out)))
      unless (shape method v) (fail ("Invalid JSON response for "++T.unpack method))
      pure v
    Just (_,_,err) -> fail (take 600 err)
    Nothing -> fail ("Brain timeout in "++T.unpack method)
verify cmd = mapM_ (\m -> invoke cmd m example) methods
compile tmp src = do
  n <- fresh
  let build = tmp </> T.unpack n
      binary = build </> ("brain"++suffix)
  createDirectory build
  bytes <- B.readFile src
  cabal <- findExecutable "cabal"
  if "{- cabal:" `B.isInfixOf` B.take 4096 bytes && isJust cabal then do
    let project = build </> "brain.hs"
        run command = readCreateProcessWithExitCode ((proc "cabal" [command,"-v0",project]){cwd=Just build}) ""
    B.writeFile project bytes
    (built,_,err) <- run "build"
    unless (built==ExitSuccess) (fail err)
    (found,path,reason) <- run "list-bin"
    unless (found==ExitSuccess) (fail reason)
    pure (T.unpack (T.strip (T.pack path)))
  else callProcess "ghc" ["-v0","-O0","-threaded","-outputdir",build,src,"-o",binary] >> pure binary
asCommand tmp path = do
  absPath <- makeAbsolute path
  exe <- if takeExtension path==".hs" then compile tmp absPath else pure absPath
  pure (exe,[])
withScratch action = do
  tmp <- getTemporaryDirectory
  n <- fresh
  let path = tmp </> ("sapi4agent-"++T.unpack n)
  E.bracket (createDirectory path >> pure path) removePathForcibly action

data Runtime = RT { folder, scratch :: FilePath,
  cache :: MVar (Maybe (FilePath,B.ByteString),Maybe Command), store :: MVar Store,
  threads :: MVar [(Text,ThreadId)], wake :: MVar () }
brain rt method fields = do
  cmd <- modifyMVar (cache rt) $ \old@(stamp,active) -> do
    paths <- filterM doesFileExist [folder rt </> "brain.hs",folder rt </> ("brain"++suffix)]
    case paths of
      [] -> pure ((Nothing,Nothing),Nothing)
      path:_ -> do
        bytes <- B.readFile path
        let version = Just (path,bytes)
        if stamp==version then pure (old,active) else do
          -- Copy a stable revision before validating it. In-flight turns can finish on their version.
          n <- fresh
          let copy = scratch rt </> T.unpack n <.> takeExtension path
          B.writeFile copy bytes
          getPermissions path >>= setPermissions copy
          chosen <- E.catch (asCommand (scratch rt) copy >>= \c -> verify c >> pure (Just c))
                    (\(e::E.IOException) -> hPrint stderr e >> pure active)
          pure ((version,chosen),chosen)
  maybe (pure (defaultBrain method (obj fields))) (\c -> invoke c method (obj fields)) cmd
-- Replay a pending multi-file commit before admitting more work. An episode append
-- records its byte offset so a crash during the append can replay just the suffix.
replay root = do
  let journal=root </> ".pending.json"
  exists <- doesFileExist journal
  when exists $ do
    patch <- L.readFile journal >>= jsonIO
    forM_ ["state.json","ontology.json","anticipatory.json"] $ \name -> do
      let value=field patch (K.fromString name)
      unless (value==Null) (atomic (root </> name) (encode value))
    case field patch "append" of
      String payload -> withBinaryFile (root </> "episodic.jsonl") AppendMode $ \h -> do
        size <- hFileSize h
        base <- either fail pure (eitherDecode (encode (field patch "offset")) :: Either String Integer)
        let bytes=TE.encodeUtf8 payload; written=size-base
        unless (written>=0 && written<=fromIntegral (B.length bytes)) (fail "Invalid episode journal offset")
        B.hPut h (B.drop (fromIntegral written) bytes)
      _ -> pure ()
    removeFile journal
loadStore root = do
  replay root
  public <- optionalFile (root </> "state.json") (obj ["calls" .= ([]::[Call]),"sessions" .= obj []])
  entries <- optionalFile (root </> "ontology.json") (obj [])
  future <- optionalFile (root </> "anticipatory.json") (toJSON ([]::[J]))
  let history=root </> "episodic.jsonl"
  exists <- doesFileExist history
  past <- if exists then B.readFile history >>= mapM (jsonIO . L.fromStrict) . BC.lines else pure ([]::[J])
  saved <- jsonIO (encode (field public "calls"))
  pure (Store saved (change "episodic" (toJSON past) (change "anticipatory" future entries)) (field public "sessions"))
persist root old next = do
  let before=memory old; after=memory next
      catalog (Object o)=Object (KM.delete "episodic" (KM.delete "anticipatory" o))
      catalog _=obj []
      past=records before "episodic"; future=records after "episodic"; delta=drop (length past) future
      changed name getter=[(name,getter after) | getter before/=getter after]
      files=changed "ontology.json" catalog ++ changed "anticipatory.json" (flip field "anticipatory")
  when (take (length past) future/=past) (fail "Episode history must be append-only")
  tailFields <- if null delta then pure [] else do
    offset <- withBinaryFile (root </> "episodic.jsonl") AppendMode hFileSize
    pure ["offset" .= offset,"append" .= T.unlines (map jsonText delta)]
  let public=obj ["calls" .= calls next,"sessions" .= sessions next]
  if null files && null tailFields then atomic (root </> "state.json") (encode public)
  else do
    atomic (root </> ".pending.json") (encode (obj (("state.json",public):files++tailFields)))
    replay root
transaction rt f = modifyMVar (store rt) $ \cached -> do
  interrupted <- doesFileExist (folder rt </> ".pending.json")
  s <- if interrupted then loadStore (folder rt) else pure cached
  (next,out) <- f s
  when (next/=s) $ persist (folder rt) s next
  pure (next,out)
signal rt = void (tryPutMVar (wake rt) ())
packet s c = ["context" .= s,"call" .= c]
route rt s c = do
  evidence <- brain rt "retrieve" (packet s c)
  if state c=="resume-queued" then do
    let w=fromMaybe "fast" (nonempty (worker c))
    pure (w,maybe (Start w) (Resume w) (session c),evidence)
  else do
    r <- brain rt "callSolver" (("findings",evidence):packet s c)
    selected <- maybe (fail "Unknown route") pure (parseRoute r)
    case selected of
      Resume w sid | not ((worker c==w && session c==Just sid) || field (sessions s) (key w)==String sid) ->
        fail "Brain selected a session outside its worker slot"
      _ -> pure ()
    pure (routeWorker selected,selected,evidence)

metadataMark = "\n---SAPI-METADATA---\n"
protocol role = T.unlines
  [ "Follow packet.roleInstructions and the current request. Use relevant records and supplied inputs. Preserve current-call exceptions without storing them. Reuse the id of a revised record. Emit an explicit durable preference in updates when taught one."
  , "updates is an array of {kind,id,value}. Value fields by kind: preferences {appliesTo,instruction}, entities {name,attributes}, associations {sourceId,relation,targetId}, anticipatory {kind,meaning,relevance,due}. Kinds: task, hypothesis, doubt, plannedEvent, prediction. Relevance: {kind:unscheduled}, {kind:atTime,atMs} or {kind:window,fromMs,untilMs}. Times are nonnegative integer milliseconds; due may be null. Include episode tags as a top-level array of strings named tags in the response metadata."
  , if role=="code" then "Return exactly one JSON object {result,updates,candidate:{kind,id,value}}. Supply complete skill values {trigger,steps,workedExample}, sapp values {purpose,html}, prompt values {role,text}, or brain values {source}. Use kinds skills, sapps, prompts, brain respectively. Submit the change for activation through candidate; never write live state directly."
    else "Return the user-facing result verbatim as plain text. After it put a separate line ---SAPI-METADATA--- and JSON {\"updates\":[],\"needsInput\":false}. Set needsInput true for a background task that must wait for an answer. Put only the requested output above the separator."
  ]
-- Stream JSONL so status, session continuity and cancellation work during long turns.
llmharness rt role sid payload onEvent = do
  cfg <- connectSettings (folder rt)
  let get section k = lookup (section,k) cfg
      required section k = maybe (fail ("Missing adapter field: "++T.unpack k)) pure (get section k)
      eventSetting k = str <$> required "harness" k
      setting k = get ("profiles."<>role) k <|> get "defaults" k
      vars = [("role",role),("session",fromMaybe "" sid)] ++
             [(k,t) | ((section,k),String t) <- cfg,section=="profiles."<>role]
      render arg = foldl' (\v (k,t) -> T.replace ("{"<>k<>"}") t v) arg vars
      expand (String arg) = do
        let token = T.stripPrefix "{" arg >>= T.stripSuffix "}"
            resolve "flags" = setting "mode" >>= get "modes" . str
            resolve k = setting k
        case token >>= resolve of
          Just (Array values) -> mapM stringArg (foldr (:) [] values)
          Nothing | token==Just "flags" -> fail "Unknown adapter mode"
          _ -> pure [T.unpack (render arg)]
      expand _ = fail "Adapter arguments must be strings"
      stringArg (String t) = pure (T.unpack (render t))
      stringArg _ = fail "Adapter arguments must be strings"
      at path event = foldl' field event (map key (T.splitOn "." path))
  command <- required "" "executable"
  override <- maybe (pure Nothing) (lookupEnv . T.unpack . str) (get "" "executableEnv")
  let cli = fromMaybe (T.unpack (str command)) override
  template <- required "harness" (if isJust sid then "resumeArgs" else "newArgs")
  unless (isArray template) (fail "Adapter argv must be an array")
  args <- concat <$> mapM expand (items template)
  typ <- eventSetting "typePath"
  started <- eventSetting "sessionEvent"; sessionKey <- eventSetting "sessionPath"
  progressEvent <- eventSetting "progressEvent"; progressKey <- eventSetting "progressPath"
  replied <- eventSetting "replyEvent"; replyKey <- eventSetting "replyPath"
  let matchKind event = case get "harness" "replyKindPath" of
        Nothing -> True
        Just path -> Just (at (str path) event)==get "harness" "replyKind"
  let p = (proc cli args){cwd=Just (folder rt),std_in=CreatePipe,std_out=CreatePipe,std_err=CreatePipe,create_group=True,use_process_jobs=True}
  withCreateProcess p $ \(Just hin) (Just hout) (Just herr) ph ->
    withAsync (B.hGetContents herr) $ \errors -> do
      B.hPut hin (TE.encodeUtf8 payload); hClose hin
      let loop lastMsg = do
            line <- E.catch (Just <$> B.hGetLine hout) (\e -> if isEOFError e then pure Nothing else E.throwIO e)
            case line of
              Nothing -> pure lastMsg
              Just l -> case decodeStrict' l of
                Nothing -> loop lastMsg
                Just event -> do
                  let eventType = str (at typ event)
                  when (eventType==started) $ onEvent (str (at sessionKey event)) ""
                  when (eventType==progressEvent) $ onEvent "" (str (at progressKey event))
                  loop (if eventType==replied && matchKind event then str (at replyKey event) else lastMsg)
      out <- loop ""
      exitCode <- waitForProcess ph
      err <- wait errors
      unless (exitCode==ExitSuccess && not (T.null out)) (fail (show exitCode++" "++take 600 (show err)))
      pure out
data Failure = Failure Status Text deriving Show
instance E.Exception Failure
reject code = E.throwIO . Failure code
requireCall s i = maybe (reject status404 "Unknown call") pure (getCall i s)
notify rt ident role sid msg = transaction rt $ \s -> do
  c <- requireCall s ident
  let hasId = not (T.null sid)
      ss = if hasId then change (key role) (String sid) (sessions s) else sessions s
      updated = c {session=if hasId && role/="judge" then Just sid else session c,
                   progress=progress c ++ [msg | not (T.null msg)]}
  pure ((replace updated s){sessions=ss},())

decodeMsg t = fromMaybe (obj ["result" .= t]) (decodeStrict' (TE.encodeUtf8 t))
decodeWorker t = case T.breakOnEnd metadataMark (T.replace "\r\n" "\n" t) of
  (draft,meta) | not (T.null draft) -> do
    fields <- jsonIO (L.fromStrict (TE.encodeUtf8 meta))
    pure (change "result" (String (T.dropEnd (T.length metadataMark) draft)) fields)
  _ -> pure (decodeMsg t)

-- Use the stored app id to locate its active source, even after a restart.
appOpenPath ident = "sapps/" <> ident <> "/index.html"
appSource rt entry = do
  let ident=str (field entry "id"); path=folder rt </> T.unpack (appOpenPath ident)
  exists <- if safeId ident then doesFileExist path else pure False
  if exists then do
    html <- TE.decodeUtf8 <$> B.readFile path
    pure (change "value" (change "openPath" (String (appOpenPath ident)) (change "html" (String html) (field entry "value"))) entry)
  else pure entry
turn rt c (Auto name) evidence = do
  s <- readMVar (store rt)
  answer <- brain rt "autoReply" (["findings" .= evidence,"function" .= name]++packet s c)
  pure (obj ["result" .= answer])
turn rt c r evidence = do
  s <- readMVar (store rt)
  prompts <- rolePrompts rt
  let w = worker c
      input = ["findings" .= evidence,"worker" .= w,"prompts" .= prompts] ++ packet s c
  context <- brain rt "preparePrompt" input
  forM_ (items (field context "skills")) $ \skill -> notify rt (call_id c) w "" ("Loaded " <> revisionTag skill)
  manage <- brain rt "needUpdate" input
  apps <- if w=="code" then mapM (appSource rt) (records (memory s) "sapps") else pure []
  let ask role sid p = llmharness rt role sid p (notify rt (call_id c) role)
      again attempt sid feedback = do
        let task = obj ["packet" .= context,"feedback" .= feedback,
                       "brainContract" .= if w=="code" then contract else Null,
                       "catalog" .= if w=="code" then obj ["skills" .= records (memory s) "skills","sapps" .= apps,"preferences" .= records (memory s) "preferences"] else Null]
        raw <- ask w sid (protocol w <> "\n" <> jsonText task)
        parsed <- if w=="code" then pure (decodeMsg raw) else decodeWorker raw
        let oneTime = has (request c) ["this form only","this time only","this call only","just this once"] || any (\t -> has t ["correction scope: thiscall","correction scope: clarify"]) (take 1 (reverse (pending c)))
            permitted = filter (\e -> field e "kind" `elem` ["entities","associations","anticipatory"] || (field e "kind"=="preferences" && not oneTime)) (items (field parsed "updates"))
            answer = change "updates" (toJSON permitted) parsed
            candidate = field answer "candidate"
        if candidate==Null || manage/=Bool True then pure answer else do
          review <- E.try $ do
            (fileReview,activation) <- stage rt candidate
            latest <- readMVar (store rt)
            let old = records (memory latest) (key (str (field candidate "kind")))
                prompt = obj (fileReview ++ ["instructions" .= field prompts "judge","request" .= request c,
                              "previous" .= old,"candidate" .= candidate,"memoryUpdates" .= permitted,"interfaceChecked" .= True])
            verdict <- decodeMsg <$> ask "judge" Nothing (jsonText prompt)
            unless (field verdict "verdict"=="approve") (fail (T.unpack (str (field verdict "rationale"))))
            activation
          case review of
            Right entry -> do
              let saved=change "updates" (toJSON (items (field answer "updates")++entry)) answer
              pure $ case [str (field (field app "value") "openPath") | app<-entry,field app "kind"=="sapps"] of
                path:_ | has (request c) ["only"] && has (request c) ["path","link"] -> change "result" (String path) saved
                _ -> saved
            Left (e::E.IOException) | attempt < (3::Int) -> do
              latest <- readMVar (store rt)
              again (attempt+1) (getCall (call_id c) latest >>= session) (T.pack (show e))
            Left e -> E.throwIO e
  case r of
    Start _ -> again 1 Nothing ""
    Resume _ sid -> again 1 (Just sid) ""

nonempty t = if T.null t then Nothing else Just t

-- Commit only the approved managed file; callers' unrelated changes stay outside the commit.
track root path = do
  let git args=readProcessWithExitCode "git" (["-C",root]++args) ""
      checked args=do (code,_,err)<-git args; unless (code==ExitSuccess) (fail err)
  repo <- doesDirectoryExist (root </> ".git")
  unless repo (checked ["init","--quiet"])
  checked ["add","--",path]
  (diff,_,err) <- git ["diff","--cached","--quiet","--",path]
  case diff of
    ExitSuccess -> pure ()
    ExitFailure 1 -> checked ["-c","user.name=Sapi","-c","user.email=sapi@localhost","commit","--quiet","--only","-m","Update "++path,"--",path]
    _ -> fail err
-- Snapshot one managed file, show the judge its Git diff, and install those same bytes.
stage rt cand = do
  let kind = str (field cand "kind"); ident = str (field cand "id"); v = field cand "value"
      t k = str (field v k)
      readActive path = do
        exists <- doesFileExist path
        if exists then Just <$> B.readFile path else pure Nothing
  unless (safeId ident) (fail "Candidate needs a URL-safe id")
  (rel,render,entries) <- case kind of
    "skills" | all (not . T.null . t) ["trigger","workedExample"] && not (null (items (field v "steps"))) ->
      pure ("skills/" ++ T.unpack ident ++ "/skill.json",pure (jsonText cand),[cand])
    "sapps" | not (T.null (t "html")) -> do
      let path = appOpenPath ident
      pure (T.unpack path,pure (t "html"),[change "value" (obj ["openPath" .= path,"purpose" .= t "purpose"]) cand])
    "prompts" | t "role" `elem` roles && not (T.null (t "text")) -> do
      let revised = renderPrompts . change (key (t "role")) (String (t "text")) <$> managedPrompts rt
      pure ("prompts.toml",revised,[])
    "brain" | not (T.null (t "source")) -> pure ("brain.hs",pure (t "source"),[])
    _ -> fail "Invalid candidate payload"
  let target = folder rt </> rel
  before <- readActive target
  after <- render
  patch <- withScratch $ \dir -> do
    let old = dir </> "a" </> rel; new = dir </> "b" </> rel
    createDirectoryIfMissing True (takeDirectory old)
    createDirectoryIfMissing True (takeDirectory new)
    forM_ before (B.writeFile old)
    B.writeFile new (TE.encodeUtf8 after)
    when (kind=="brain") (asCommand dir new >>= verify)
    let args = ["-c","core.autocrlf=false","diff","--no-index","--no-prefix","--no-ext-diff","--no-textconv","--text","--","a","b"]
    -- Keep CRLF bytes in patch hunks, including when the service runs on Windows.
    withCreateProcess ((proc "git" args){cwd=Just dir,std_out=CreatePipe}) $ \_ (Just out) _ ph -> do
      bytes <- B.hGetContents out
      code <- waitForProcess ph
      unless (code `elem` [ExitSuccess,ExitFailure 1]) (fail ("git diff: "++show code))
      either (fail . show) pure (TE.decodeUtf8' bytes)
  let review = ["path" .= rel,"diff" .= patch,"before" .= fmap TE.decodeUtf8 before,"after" .= after]
      activate = do
        current <- readActive target
        unless (current==before) (fail ("File changed during review: "++rel))
        createDirectoryIfMissing True (takeDirectory target)
        atomic target (L.fromStrict (TE.encodeUtf8 after))
        track (folder rt) rel
        pure entries
  pure (review,activate)

remember rt s c updates tags = do
  now <- millis
  batch <- items <$> brain rt "extractMemo" (["now" .= now,"updates" .= updates,"tags" .= tags] ++ packet s c)
  let attach e = change "causedBy" (String (call_id c)) (change "parent" (ref "call" (call_id c)) e)
      entries = map attach (filter (safeId . str . flip field "id") batch)
      episodes = filter ((=="episodic") . flip field "kind") entries
      index = filter ((/="episodic") . flip field "kind") entries
  mem <- brain rt "consolidateMemo" (("batch",toJSON index):packet s c)
  history <- foldM (\h e -> brain rt "updateEpisodic" ["history" .= h,"entry" .= revise (items h) e]) (toJSON (records mem "episodic")) episodes
  pure (change "episodic" history mem)
finish rt initial outcome = transaction rt $ \s -> do
  c <- requireCall s (call_id initial)
  let rest = drop (length (pending initial)) (pending c)
      settled phase response = c {state=phase,result=response}
  if state c=="stopping" then pure (replace (settled "stopped" (result c)) s,()) else case outcome of
    Left (e::E.SomeException) -> pure (replace (settled "failed" (Just (T.pack (E.displayException e)))) s,())
    Right answer -> do
      let phase | not (null rest) = "queued"
                | background (worker c) && field answer "needsInput"==Bool True = "waiting-input"
                | otherwise = "succeeded"
          final = (settled phase (Just (str (field answer "result")))){pending=rest}
          updates = filter (\e -> field e "kind" `elem` ["preferences","entities","associations","anticipatory","sapps","skills"]) (items (field answer "updates"))
      mem <- remember rt s final updates [tag | String tag <- items (field answer "tags")]
      pure ((replace final s){memory=mem},())

launch rt (c,r,evidence) = do
  gate <- newEmptyMVar
  tid <- forkIOWithUnmask $ \unmask -> E.mask_ $ do
    out <- E.try $ unmask $ do
      takeMVar gate
      s <- readMVar (store rt)
      unless (maybe False ((=="running").state) (getCall (call_id c) s)) (fail "Stopped")
      turn rt c r evidence
    modifyMVar_ (threads rt) (pure . filter ((/=call_id c) . fst))
    E.catch (finish rt c out) (\(e::E.IOException) -> finish rt c (Left (E.toException e)))
    signal rt
  modifyMVar_ (threads rt) (pure . ((call_id c,tid):))
  putMVar gate ()
pump rt = forever $ do
  takeMVar (wake rt)
  queued <- filter ((`elem` ["queued","resume-queued"]) . state) . calls <$> readMVar (store rt)
  forM_ queued $ \entry -> do
    job <- transaction rt $ \s -> do
      c <- requireCall s (call_id entry)
      if state c `notElem` ["queued","resume-queued"] then pure (s,Nothing) else do
        planned <- E.try (route rt s c)
        case planned of
          Left (e::E.IOException) -> pure (replace c{state="failed",result=Just (T.pack (show e))} s,Nothing)
          Right (w,r,evidence) -> do
            let busy = any (\x -> worker x==w && state x `elem` ["running","stopping","waiting-input"]) (calls s)
                next = c {worker=w,state=if busy then state c else "running"}
            pure (replace next s,if busy then Nothing else Just (next,r,evidence))
    mapM_ (launch rt) job
admit rt ident input source = transaction rt $ \s -> case getCall ident s of
  Just old | source=="extrinsic" && request old/=input -> reject status409 "Idempotency key used for different text"
           | otherwise -> pure (s,Just old)
  Nothing -> do
    now <- millis
    found <- brain rt (if source=="intrinsic" then "pulse" else "impulse") ["text" .= input,"now" .= now,"context" .= s]
    if found==Null then pure (s,Nothing) else do
      let p=field found "parent"
          c=sample {call_id=ident,request=if source=="extrinsic" then input else str (field found "text"),origin=source,
                    parent=if p==Null then ref "sapi" "self" else p}
      (w,_,_) <- route rt s c
      let next=c{worker=w}
      pure (s{calls=calls s++[next]},Just next)

respond code headers = W.responseLBS code ((hContentType,"application/json; charset=utf-8"):headers) . encode
dispatch rt c = do
  signal rt
  let status = readMVar (store rt) >>= flip requireCall (call_id c)
      await = do
        current <- status
        if done (state current) then pure current else threadDelay 40000 >> await
  if background (worker c) && not (done (state c))
    then pure (respond status202 [(hLocation,TE.encodeUtf8 ("/v1/calls/"<>call_id c))] (snapshot c))
    else respond status200 [] . snapshot <$> await
api rt req = do
  bytes <- W.strictRequestBody req
  let textBody = case decode bytes >>= nonempty . str . flip field "text" of
        Just t | not (T.null (T.strip t)), Just "application/json"==fmap (B.takeWhile (/=59)) (lookup hContentType (W.requestHeaders req)) -> pure t
        _ -> reject status400 "Expected JSON with nonblank text"
      noBody = unless (L.null bytes) (reject status400 "Expected an empty body")
      status i = readMVar (store rt) >>= flip requireCall i
      receipt i disposition extra = respond status200 [] (obj (["call_id" .= i,"disposition" .= (disposition::Text)]++extra))
  case (W.requestMethod req,W.pathInfo req) of
    ("POST",["v1","calls"]) -> do
      input <- textBody
      ident <- case lookup "Idempotency-Key" (W.requestHeaders req) of
        Nothing -> fresh
        Just b -> either (const (reject status400 "Invalid key")) pure (TE.decodeUtf8' b)
      unless (safeId ident) (reject status400 "Invalid key")
      admitted <- admit rt ident input "extrinsic"
      maybe (pure (W.responseLBS status204 [] "")) (dispatch rt) admitted
    ("GET",["v1","calls",i]) -> noBody >> respond status200 [] . snapshot <$> status i
    ("POST",["v1","calls",i,"resume"]) -> do
      noBody
      c <- transaction rt $ \s -> do
        old <- requireCall s i
        unless (state old=="stopped") (reject status409 "Call is not stopped")
        let next=old{state="resume-queued",worker=fromMaybe "fast" (nonempty (worker old))}
        pure (replace next s,next)
      dispatch rt c
    ("POST",["v1","calls",i,"stop"]) -> do
      noBody
      c <- transaction rt $ \s -> do
        old <- requireCall s i
        when (state old `elem` ["succeeded","failed"]) (reject status409 "Call has finished")
        let next=old{state=if state old `elem` ["running","stopping"] then "stopping" else "stopped"}
        pure (replace next s,next)
      when (state c=="stopping") $ readMVar (threads rt) >>= mapM_ killThread . lookup i
      signal rt
      pure (respond (if state c=="stopping" then status202 else status200) [] (snapshot c))
    ("POST",["v1","calls",i,"follow-up"]) -> do
      t <- textBody
      response <- transaction rt $ \s -> do
        c <- requireCall s i
        let p=("text",String t):packet s c
        kind <- brain rt "classifyFollowUp" p
        if kind=="question" then pure (s,receipt i "answered" ["reply" .= T.unlines (state c:progress c++maybeToList (result c))]) else do
          scope <- brain rt "correctionScope" p
          let instruction=t<>"\nCorrection scope: "<>str scope
              next=c{state=if state c `elem` ["succeeded","failed","waiting-input"] then "queued" else state c,pending=pending c++[instruction]}
          pure (replace next s,receipt i "queued" [])
      signal rt
      pure response
    _ -> reject status404 "Unknown endpoint"
-- Agent configuration uses sections, quoted scalars, argument arrays and multiline role strings.
readSettings path = do
  exists <- doesFileExist path
  if not exists then pure [] else parse "" . T.lines . TE.decodeUtf8 <$> B.readFile path
 where
  parse _ [] = []
  parse section (line:xs)
    | Just name <- T.stripSuffix "]" =<< T.stripPrefix "[" clean = parse name xs
    | T.null clean || T.isPrefixOf "#" clean || T.null rest = parse section xs
    | Just delim <- find (`T.isPrefixOf` val) ["'''","\"\"\""] =
        let (body,remaining) = multiline delim (T.drop 3 val:xs)
        in ((section,T.strip k),String (T.intercalate "\n" body)):parse section remaining
    | otherwise = ((section,T.strip k),fromMaybe (String (T.dropAround (=='\'') val)) (decodeStrict' (TE.encodeUtf8 val))):parse section xs
   where clean=T.strip line; (k,rest)=T.breakOn "=" clean; val=T.strip (T.drop 1 rest)
  multiline _ [] = ([],[])
  multiline delim (x:xs) = let (before,end)=T.breakOn delim x
                           in if T.null end then let (ys,zs)=multiline delim xs in (x:ys,zs) else ([before],xs)
-- A self-contained agent configuration wins; older partial profiles inherit adapter defaults.
connectSettings root = do
  let path = root </> "connect.toml"
  local <- readSettings path
  if isJust (lookup ("harness","typePath") local) then pure local else do
    override <- lookupEnv "SAPI_ADAPTER"
    exe <- getExecutablePath
    let paths = maybe [takeDirectory exe </> "connect.toml","implementation" </> "connect.toml","connect.toml"] pure override
    available <- filterM doesFileExist paths
    templates <- filterM (fmap (isJust . lookup ("harness","typePath")) . readSettings) available
    template <- maybe (fail "Provide an agent connect.toml or set SAPI_ADAPTER to an adapter TOML file") pure (listToMaybe templates)
    exists <- doesFileExist path
    unless exists (B.readFile template >>= atomic path . L.fromStrict)
    (local ++) <$> readSettings template

renderPrompts p = T.unlines ("[roles]":[r<>" = "<>jsonText (field p (key r)) | r<-roles])
loadRoles rt name fallback = do
  kv <- readSettings (folder rt </> name)
  pure (obj [(key r,fromMaybe (field fallback (key r)) (lookup ("roles",r) kv)) | r<-roles])
managedPrompts rt = loadRoles rt "prompts.toml" defaults
rolePrompts rt = do
  human <- loadRoles rt "manifest.toml" (obj [])
  managed <- managedPrompts rt
  pure (obj [(key r,String (T.strip (str (field human (key r))<>"\n"<>str (field managed (key r))))) | r<-roles])

contract = obj [(key m,obj ["input" .= example,"exampleOutput" .= defaultBrain m example]) | m<-methods]
serve dir requestedPort = withScratch $ \tmp -> do
  root <- makeAbsolute dir
  createDirectoryIfMissing True root
  withBinaryFile (root </> ".lock") AppendMode $ \lock -> do
    ok <- Lock.hTryLock lock Lock.ExclusiveLock
    unless ok (fail "Folder already in use")
    cfg <- connectSettings root
    let configured = lookup ("","port") cfg >>= readMaybe . T.unpack . jsonText
        port = fromMaybe 8170 (requestedPort <|> configured)
    unless (port>0 && port<=65535) (fail "Invalid port")
    stored <- loadStore root
    let recovered = stored {calls=[if state c `elem` ["running","stopping","waiting-input"] then c{state="stopped"} else c | c<-calls stored]}
    when (stored/=recovered) (persist root stored recovered)
    rt <- RT root tmp <$> newMVar (Nothing,Nothing) <*> newMVar recovered <*> newMVar [] <*> newEmptyMVar
    let initFile name body = do
          let path=root </> name
          present <- doesFileExist path
          unless present (atomic path (L.fromStrict (TE.encodeUtf8 body)))
    initFile "prompts.toml" (renderPrompts defaults)
    let privateFiles=T.lines "state.json\nontology.json\nanticipatory.json\nepisodic.jsonl\n.pending.json\n.lock"
        ignore=root </> ".gitignore"
    exists <- doesFileExist ignore
    ignores <- if exists then TE.decodeUtf8 <$> B.readFile ignore else pure ""
    let missing=filter (`notElem` T.lines ignores) privateFiles
    unless (null missing) (B.appendFile ignore (TE.encodeUtf8 ("\n"<>T.unlines missing)))
    initFile "ontology.json" "{}"
    initFile "anticipatory.json" "[]"
    initFile "episodic.jsonl" ""
    initFile "manifest.toml" "[roles]\n"
    let pulse = forever $ do
          threadDelay 1000000
          E.catch (do i<-fresh; m<-admit rt i "" "intrinsic"; forM_ m (const (signal rt))) (\(e::E.IOException)->hPrint stderr e)
        app req send = E.catches (api rt req)
              [E.Handler (\(Failure code reason) -> pure (respond code [] (obj ["error" .= reason]))),
               E.Handler (\(e::E.IOException) -> pure (respond status500 [] (obj ["error" .= show e])))] >>= send
    signal rt
    putStrLn ("Listening on http://127.0.0.1:"++show port)
    hFlush stdout
    withAsync (pump rt) $ \_ -> withAsync pulse $ \_ ->
      Warp.runSettings (Warp.setHost "127.0.0.1" (Warp.setPort port Warp.defaultSettings)) app

main = do
  setLocaleEncoding utf8
  args <- getArgs
  case args of
    ["contract"] -> L.putStr (encode contract)
    ["brain",m] | T.pack m `elem` methods -> L.getContents >>= jsonIO >>= L.putStr . encode . defaultBrain (T.pack m)
    ["verify-brain",path] -> withScratch $ \tmp -> asCommand tmp path >>= verify >> putStrLn "Executable JSON contract passed"
    ["serve",dir,port] | Just p<-readMaybe port -> serve dir (Just p)
    ["serve",dir] -> serve dir Nothing
    [m] | T.pack m `elem` methods -> L.getContents >>= jsonIO >>= L.putStr . encode . defaultBrain (T.pack m)
    [dir] -> serve dir Nothing
    [] -> serve "." Nothing
    _ -> die "Usage: sapi4agent serve FOLDER [PORT] | brain METHOD | contract | verify-brain PATH"
