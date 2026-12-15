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
-- Inside FOLDER, edit prompts.toml, manifest.toml, harnesses/*.toml, or supply brain.hs / brain.exe
-- (brain on Unix). A custom executable takes METHOD as its only argument.
-- harnesses/harness.toml links one complete harness file (worker program, argument templates,
-- JSONL event fields, profiles); a legacy connect.toml is used when no harnesses folder exists.
module Main where

import Control.Applicative ((<|>))
import Control.Concurrent
import Control.Concurrent.Async (withAsync,wait)
import qualified Control.Exception as E
import Control.Monad
import Data.Aeson
import Data.Aeson.Types (parseEither)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAlphaNum,isAscii)
import Data.Bits (xor)
import Data.List (find,foldl',nub,sortBy)
import Data.Maybe
import Data.String (IsString)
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
import System.IO.Error (isEOFError,isPermissionError,isAlreadyInUseError,isDoesNotExistError)
import System.Info (os)
import System.Process
import System.Random (randomIO)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import Data.Word (Word64,Word8)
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
optionalFile :: FromJSON b => FilePath -> b -> IO b
optionalFile path fallback = doesFileExist path >>= \yes -> if yes then L.readFile path >>= jsonIO else pure fallback
atomic :: FilePath -> L.ByteString -> IO ()
atomic path bytes = E.bracketOnError (openBinaryTempFile (takeDirectory path) ".pending")
  (\(p,h) -> hClose h >> removeFile p) $ \(p,h) -> do
    L.hPut h bytes
    hClose h
    let retryLimit = 24 :: Int
        initialDelayMicros = 17000
        maximumDelayMicros = 200000
        replace attempt = E.catch (renameFile p path) $ \(err::E.IOException) ->
          if os=="mingw32" && attempt<retryLimit && (isPermissionError err || isAlreadyInUseError err)
          then threadDelay (min maximumDelayMicros (initialDelayMicros*(attempt+1))) >> replace (attempt+1)
          else E.throwIO err
    replace 0
fresh :: IO Text
fresh = T.pack . flip showHex "" <$> (randomIO :: IO Word64)
millis :: IO Integer
millis = floor . (*1000) <$> getPOSIXTime :: IO Integer
roles :: [Text]
roles = ["fast","slow","do","code","judge"] :: [Text]
background :: (Eq a, IsString a) => a -> Bool
background w = w `elem` ["code","code:sapps","code:skills","code:brain","do"]
done :: (Eq a, IsString a) => a -> Bool
done s = s `elem` ["succeeded","failed","stopped"]
safeId :: Text -> Bool
safeId t = not (T.null t) && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("-_~."::String))) t && t `notElem` [".",".."]
key :: Text -> Key
key = K.fromText

data CodeTarget = Sapps | Skills | Brain deriving (Eq,Show)
data Worker = Fast | Slow | ComputerUse | Code CodeTarget deriving (Eq,Show)
data Agency = WorkerAgency Worker | Judge deriving (Eq,Show)
data SlotId = One | Two | Three | Four | Five deriving (Eq,Show)
data SlotPolicy = SlotPolicy { fastReplySlot, rsiAgencySlot :: SlotId } deriving (Eq,Show)
type Allocation = [(SlotId,Agency)]
isRsi :: Agency -> Bool
isRsi a = a `elem` [WorkerAgency (Code Brain),Judge]
isOrdinaryCode :: Agency -> Bool
isOrdinaryCode a = a `elem` [WorkerAgency (Code Sapps),WorkerAgency (Code Skills)]
validAllocation :: SlotPolicy -> Allocation -> Bool
validAllocation p xs = fastReplySlot p /= rsiAgencySlot p && length (nub (map fst xs))==length xs &&
  all (\(s,a)->(s/=fastReplySlot p || a==WorkerAgency Fast) && (if isRsi a then s==rsiAgencySlot p else s/=rsiAgencySlot p)) xs &&
  length (filter ((==WorkerAgency ComputerUse).snd) xs)<=1 && length (filter (isOrdinaryCode.snd) xs)<=1
eligibleSlots :: SlotPolicy -> Allocation -> Agency -> [SlotId]
eligibleSlots p xs a = filter (\s->validAllocation p ((s,a):xs)) [One,Two,Three,Four,Five]
workerType :: Text -> Worker
workerType w = case w of
  "slow" -> Slow
  "do" -> ComputerUse
  "code:brain" -> Code Brain
  "code:skills" -> Code Skills
  "code" -> Code Sapps
  "code:sapps" -> Code Sapps
  _ -> Fast
workerName :: Worker -> Text
workerName w = case w of Fast -> "fast"; Slow -> "slow"; ComputerUse -> "do"; Code Brain -> "code:brain"; Code Skills -> "code:skills"; Code Sapps -> "code"
profileName :: Text -> Text
profileName w = if "code" `T.isPrefixOf` w then "code" else w
data Route = Auto Text | Start Worker | Resume Worker Text deriving (Eq,Show)
routeWorker :: Route -> Text
routeWorker (Auto _) = ""
routeWorker (Start w) = workerName w
routeWorker (Resume w _) = workerName w
parseRoute :: Value -> Maybe Route
parseRoute v = case str (field v "kind") of
  "auto" -> Auto <$> nonempty (str (field v "function"))
  "start" | valid -> Just (Start (workerType w))
  "resume" | valid && w=="code:brain" -> Just (Start (Code Brain))
  "resume" | valid -> Resume (workerType w) <$> nonempty (str (field v "session"))
  _ -> Nothing
 where w=str (field v "worker"); valid=w `elem` (take 4 roles++["code:brain","code:skills","code:sapps"])

data Call = Call { call_id, request, state, worker :: Text, origin :: Text, parent :: J,
  progress, pending :: [Text], result, session, harness :: Maybe Text } deriving (Generic,Show,Eq)
instance ToJSON Call
instance FromJSON Call
data Store = Store { calls :: [Call], memory, sessions :: J } deriving (Generic,Eq)
instance ToJSON Store
instance FromJSON Store
emptyStore :: Store
emptyStore = Store [] (normalizeMemory (obj [])) (obj [])
getCall :: Text -> Store -> Maybe Call
getCall i = find ((==i) . call_id) . calls
replace :: Call -> Store -> Store
replace c s = s {calls = map (\x -> if call_id x == call_id c then c else x) (calls s)}
snapshot :: Call -> J
snapshot c = obj ["call_id" .= call_id c,"state" .= (case state c of "waiting-input" -> "running"; "resume-queued" -> "queued"; other -> other),"worker" .= worker c,"log" .= progress c,"result" .= result c]
ref :: Text -> Text -> J
ref typ ident = obj ["parent_type" .= (typ::Text),"parent_id" .= (ident::Text)]
sample :: Call
sample = Call "example" "Hello" "queued" "fast" "extrinsic" (ref "sapi" "self") [] [] Nothing Nothing Nothing

has :: Foldable t => Text -> t Text -> Bool
has t = any (\p -> p `T.isInfixOf` T.toLower t)
wordsOf :: Text -> [Text]
wordsOf = T.words . T.map (\c -> if isAlphaNum c then c else ' ') . T.toCaseFold
tokens :: Text -> [Text]
tokens = filter useful . map (\w -> fromMaybe w (T.stripSuffix "s" w)) . wordsOf
  where useful w = T.length w>2 && w `notElem` T.words "the use for and from with when this that their field form input prepare fill out address show saved user current review return only step card draft task match need apply property preference resolve"
matches :: Text -> Value -> Bool
matches t entry = let v = field entry "value"
                      scope = T.unwords (filter (not . T.null) [str (field v k) | k <- ["trigger","appliesTo","name","meaning","purpose"]])
                  in has scope ["all tasks","everything","global"] || any (`elem` tokens t) (tokens scope)
                     || (not (T.null scope) && T.toCaseFold (T.strip scope) `T.isInfixOf` T.toCaseFold t)

idleNotice :: Text -> Bool
idleNotice t | "?" `T.isInfixOf` t = False
idleNotice t = case wordsOf t of
  [] -> True
  ws -> ws `elem` map T.words ["idle","heartbeat","idle signal","no action needed","nothing to do"] ||
        (length ws==3 && drop 1 ws==["idle","signal"] && head ws `notElem` T.words "explain send simulate stop describe generate")

chooseWorker :: IsString a => Text -> a
chooseWorker t
  | any (`elem` ws) (T.words "app application skill procedure sapp prompt brain") &&
    any (`elem` ws) (T.words "build create edit update change revise save add learn teach improve") = "code"
  | has t ["computer use","computer-use","use the browser","open ","download ","click ","workspace task","fill out","fill in"] = "do"
  | any (`elem` ws) ["prepare","complete","fill"] && any (`elem` ws) ["listing","form","card","worksheet"] = "do"
  | has t ["analyze","analyse","compare","reasoning","explain","make a plan","from now on","going forward"] = "slow"
  | otherwise = "fast"
 where ws=wordsOf t
revisionTag :: J -> Text
revisionTag e = str (field e "id") <> "@" <> jsonText (field e "revision")
records :: J -> Key -> [J]
records mem group = items (field mem group)
revise :: [J] -> Value -> J
revise history proposal =
  let ident = field proposal "id"
      old = find ((==ident) . flip field "id") (reverse history)
      number e = fromMaybe 0 (readMaybe (T.unpack (jsonText (field e "revision"))) :: Maybe Int)
  in change "revision" (toJSON (maybe 1 ((+1) . number) old)) $
     maybe proposal (\e -> change "parent" (field e "parent") proposal) old
merge :: Value -> Value -> J
merge mem e = let group = key (str (field e "kind"))
                  rows = records mem group
                  current = revise rows e
              in change group (toJSON (filter ((/=field e "id") . flip field "id") rows ++ [current])) mem

-- The default executable brain. All service-to-brain traffic uses the same JSON API.
methods :: [Text]
methods = T.words "pulse impulse retrieve callSolver preparePrompt autoReply classifyFollowUp correctionScope extractMemo updateEpisodic consolidateMemo needUpdate"
example :: J
example = obj ["context" .= emptyStore,"call" .= sample,"text" .= String "Hello","now" .= (0::Int),"worker" .= String "fast",
  "findings" .= ([]::[J]),"prompts" .= obj [(key r,String "") | r<-roles],"function" .= String "ping","updates" .= ([]::[J]),
  "history" .= ([]::[J]),"entry" .= obj ["id" .= String "example"],"batch" .= ([]::[J])]
isObj :: Value -> Bool
isObj (Object _) = True
isObj _ = False
isArray :: Value -> Bool
isArray (Array _) = True
isArray _ = False
isText :: Value -> Bool
isText (String _) = True
isText _ = False
mutableGroups :: [K.Key]
mutableGroups = ["preferences","entities","associations","skills","sapps","anticipatory"]
normalizeMemory :: J -> J
normalizeMemory value = foldl' fill cleaned ("episodic":mutableGroups)
 where
  cleaned = case value of
    Object fields -> Object (KM.filterWithKey (\k _ -> not ("_archive" `T.isPrefixOf` K.toText k)) fields)
    other -> other
  fill current group = case current of
    Object fields | not (KM.member group fields) -> change group (toJSON ([]::[J])) current
    _ -> current
validMemoryEntry :: K.Key -> J -> Bool
validMemoryEntry group entry = isObj entry && nonemptyText (field entry "id") &&
  isObj parentRef && nonemptyText (field parentRef "parent_id") &&
  str (field parentRef "parent_type") `elem` ["sapi","call","session","episode","entity","association","expectation","preference","skill","sapp"] &&
  positiveRevision && isObj (field entry "value") &&
  (field entry "causedBy"==Null || isText (field entry "causedBy")) &&
  (not (present "kind") || field entry "kind"==String (K.toText group))
 where
  parentRef = field entry "parent"
  nonemptyText value = isText value && not (T.null (T.strip (str value)))
  positiveRevision = case fromJSON (field entry "revision") :: Result Integer of Success n -> n>0; Error _ -> False
  present name = case entry of Object fields -> KM.member name fields; _ -> False
validMutableSnapshot :: J -> Bool
validMutableSnapshot snapshot = case snapshot of
  Object fields -> all validGroup mutableGroups && all allowed (KM.keys fields) &&
    (not (KM.member "episodic" fields) || isArray (field snapshot "episodic"))
  _ -> False
 where
  allowed name = name `elem` ("episodic":mutableGroups) || "_archive" `T.isPrefixOf` K.toText name
  validGroup group = let values=records snapshot group; ids=map (flip field "id") values
    in isArray (field snapshot group) && all (validMemoryEntry group) values && length ids==length (nub ids)
validateMemorySnapshot :: J -> J -> Maybe J
validateMemorySnapshot before proposed
  | validMutableSnapshot proposed && historyMatches = Just (change "episodic" (field before "episodic") (normalizeMemory proposed))
  | otherwise = Nothing
 where historyMatches = case proposed of
         Object fields -> not (KM.member "episodic" fields) || field proposed "episodic"==field before "episodic"
         _ -> False
shape :: (Eq a, IsString a) => a -> Value -> Bool
shape method v = case method of
  "pulse" -> candidate || field v "reaction"=="ignore" || (field v "reaction"=="defer" && number (field v "retryAt")>0)
  "impulse" -> candidate
  "retrieve" -> arr
  "extractMemo" -> arr
  "updateEpisodic" -> arr
  "callSolver" -> isJust (parseRoute v)
  "preparePrompt" -> all (isText . field v) ["body","request","roleInstructions"] && all (isArray . field v) ["skills","preferences"]
  "classifyFollowUp" -> str v `elem` ["question","instruction"]
  "correctionScope" -> str v `elem` ["futureCalls","thisCall","clarify"]
  "autoReply" -> isText v
  "needUpdate" -> v `elem` [Bool True,Bool False]
  "consolidateMemo" -> validMutableSnapshot v
  _ -> False
 where candidate = v==Null || label "text"; label k = not (T.null (T.strip (str (field v k))))
       arr = isArray v

suffix :: [Char]
suffix = if os=="mingw32" then ".exe" else ""
type Command = (FilePath,[String])
invoke :: (FilePath, [String]) -> Text -> J -> IO Value
invoke command method input = invokeAt Nothing command method input
invokeAt :: Maybe FilePath -> Command -> Text -> J -> IO J
invokeAt directory (exe,args) method packet = do
  reply <- timeout 30000000 $ readCreateProcessWithExitCode ((proc exe (args++[T.unpack method])){cwd=directory}) (T.unpack (jsonText packet))
  case reply of
    Just (ExitSuccess,out,_) -> do
      v <- jsonIO (L.fromStrict (TE.encodeUtf8 (T.pack out)))
      unless (shape method v) (fail ("Invalid JSON response for "++T.unpack method))
      pure v
    Just (_,_,err) -> fail (take 600 err)
    Nothing -> fail ("Brain timeout in "++T.unpack method)
verify :: (FilePath, [String]) -> IO ()
verify cmd = mapM_ (\m -> invoke cmd m example) methods
compile :: [Char] -> FilePath -> IO String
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
asCommand :: [Char] -> FilePath -> IO (String, [a])
asCommand tmp path = do
  absPath <- makeAbsolute path
  exe <- if takeExtension path==".hs" then compile tmp absPath else pure absPath
  pure (exe,[])
withScratch :: (FilePath -> IO b) -> IO b
withScratch action = do
  tmp <- getTemporaryDirectory
  n <- fresh
  let path = tmp </> ("sapi4agent-"++T.unpack n)
      retryLimit = 24 :: Int
      initialDelayMicros = 17000
      maximumDelayMicros = 200000
      cleanup attempt directory = E.catch (removePathForcibly directory) $ \(err::E.IOException) ->
        if os=="mingw32" && attempt<retryLimit && (isPermissionError err || isAlreadyInUseError err)
        then threadDelay (min maximumDelayMicros (initialDelayMicros*(attempt+1))) >> cleanup (attempt+1) directory
        else E.throwIO err
  E.bracket (createDirectory path >> pure path) (cleanup 0) action

data Runtime = RT { folder, scratch :: FilePath,
  cache :: MVar (FilePath,B.ByteString,Command), store :: MVar Store,
  threads :: MVar [(Text,ThreadId)], wake :: MVar (),
  slotPolicy :: SlotPolicy, allocations :: MVar Allocation,
  eventLock, reviewLock :: MVar (), settings :: [((Text,Text),J)], heldSlots :: MVar [(Text,SlotId)] }
brain :: Runtime -> Text -> Fields -> IO J
brain rt method fields = withMVar (cache rt) $ \(path,source,cmd) -> do
  current <- B.readFile path
  unless (current==source) (fail "brain.hs differs from verified active revision; submit a reviewed candidate")
  invoke cmd method (obj fields)

allocateAgency :: Runtime -> Agency -> IO (Maybe SlotId)
allocateAgency rt agency = modifyMVar (allocations rt) $ \running ->
  case eligibleSlots (slotPolicy rt) running agency of
    [] -> pure (running,Nothing)
    slot:_ -> pure ((slot,agency):running,Just slot)
releaseAgency :: Runtime -> SlotId -> IO ()
releaseAgency rt slot = modifyMVar_ (allocations rt) (pure . filter ((/=slot).fst)) >> signal rt
withAgency :: Runtime -> Agency -> IO a -> IO a
withAgency rt agency action = E.bracket acquire (releaseAgency rt) (const action)
 where acquire = allocateAgency rt agency >>= maybe (threadDelay 40000 >> acquire) pure

type BrainSource = String
type BrainPath = FilePath
type FailureMessage = String
data BrainRevision = BrainRevision { brainRevisionId, brainSource :: String } deriving (Eq,Show)
data ActiveBrain = ActiveBrain { brainRevision :: BrainRevision, brainCommand :: Command } deriving (Eq,Show)
data BrainStartup = BrainReady ActiveBrain | BrainFailed FailureMessage deriving (Eq,Show)
revisionId :: B.ByteString -> Text
revisionId = T.pack . flip showHex "" . B.foldl' (\n b -> (n `xorWord` fromIntegral b)*1099511628211) (14695981039346656037::Word64)
 where xorWord = xor
loadBrain :: BrainPath -> IO BrainStartup
loadBrain path = E.catch (do
  bytes <- B.readFile path
  cmd <- asCommand (takeDirectory path) path
  verify cmd
  pure (BrainReady (ActiveBrain (BrainRevision (T.unpack (revisionId bytes)) (T.unpack (TE.decodeUtf8 bytes))) cmd)))
  (\(e::E.IOException)->pure (BrainFailed (show e)))
initializeBrain :: BrainPath -> BrainSource -> IO BrainStartup
initializeBrain path source = do
  exists <- doesFileExist path
  unless exists (atomic path (L.fromStrict (TE.encodeUtf8 (T.pack source))))
  loadBrain path
-- Prepared commits restore their original snapshots before more work is admitted.
-- Legacy journals retain their original roll-forward recovery protocol.
-- phase: prepared/committed; undo: original UTF-8 file contents or null if absent;
-- episodeOffset: the pre-append byte length, or null when there is no append.
replay :: [Char] -> IO ()
replay root = do
  recoverMutations root
  let journal=root </> ".pending.json"
  exists <- doesFileExist journal
  when exists $ do
    patch <- L.readFile journal >>= jsonIO
    case field patch "phase" of
      "committed" -> pure ()
      "prepared" -> do
        let undo=field patch "undo"
        unless (isObj undo) (fail "Invalid rollback journal")
        forM_ ["state.json","ontology.json","anticipatory.json"] $ \name ->
          case undo of
            Object fields | Just original <- KM.lookup (K.fromString name) fields ->
              case original of
                String contents -> do
                  exists <- doesFileExist (root </> name)
                  existing <- if exists then Just <$> B.readFile (root </> name) else pure Nothing
                  unless (existing==Just (TE.encodeUtf8 contents)) (writeMutable (root </> name) (L.fromStrict (TE.encodeUtf8 contents)))
                Null -> do
                  exists <- doesFileExist (root </> name)
                  when exists (removeMutable (root </> name))
                _ -> fail "Invalid rollback snapshot"
            _ -> pure ()
        unless (field patch "episodeOffset"==Null) $ do
          base <- jsonIO (encode (field patch "episodeOffset"))
          withBinaryFile (root </> "episodic.jsonl") ReadWriteMode $ \h -> do
            size <- hFileSize h
            unless (base>=0 && size>=base) (fail "Invalid rollback episode offset")
            when (size>base) (hSetFileSize h base)
      Null -> do
        forM_ ["state.json","ontology.json","anticipatory.json"] $ \name -> do
          let value=field patch (K.fromString name)
          unless (value==Null) (writeMutable (root </> name) (encode value))
        case field patch "append" of
          String payload -> withBinaryFile (root </> "episodic.jsonl") AppendMode $ \h -> do
            size <- hFileSize h
            base <- either fail pure (eitherDecode (encode (field patch "offset")) :: Either String Integer)
            let bytes=TE.encodeUtf8 payload; written=size-base
            unless (written>=0 && written<=fromIntegral (B.length bytes)) (fail "Invalid episode journal offset")
            B.hPut h (B.drop (fromIntegral written) bytes)
          _ -> pure ()
      _ -> fail "Unknown memory transaction phase"
    removeFile journal
loadStore :: [Char] -> IO Store
loadStore root = do
  replay root
  public <- optionalFile (root </> "state.json") (obj ["calls" .= ([]::[Call]),"sessions" .= obj []])
  entries <- optionalFile (root </> "ontology.json") (obj [])
  future <- optionalFile (root </> "anticipatory.json") (toJSON ([]::[J]))
  let history=root </> "episodic.jsonl"
  exists <- doesFileExist history
  past <- if exists then B.readFile history >>= mapM (jsonIO . L.fromStrict) . BC.lines else pure ([]::[J])
  saved <- jsonIO (encode (field public "calls"))
  unless (isObj entries && isArray future) (fail "Invalid persisted memory stores")
  let loaded=normalizeMemory (change "episodic" (toJSON past) (change "anticipatory" future entries))
  unless (validMutableSnapshot loaded) (fail "Invalid persisted memory snapshot")
  pure (Store saved loaded (field public "sessions"))
persist :: FilePath -> Store -> Store -> IO ()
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
  if null files && null tailFields then writeMutable (root </> "state.json") (encode public)
  else E.mask_ $ do
    let changes=("state.json",public):files
        journal=root </> ".pending.json"
    originals <- forM changes $ \(name,_) -> do
      exists <- doesFileExist (root </> K.toString name)
      bytes <- if exists then Just <$> B.readFile (root </> K.toString name) else pure Nothing
      pure (name,maybe Null (String . TE.decodeUtf8) bytes)
    let prepared=obj ["phase" .= String "prepared","undo" .= obj originals,
          "episodeOffset" .= field (obj tailFields) "offset"]
    atomic journal (encode prepared)
    outcome <- E.try $ do
      forM_ changes $ \(name,value) -> writeMutable (root </> K.toString name) (encode value)
      unless (null delta) (withBinaryFile (root </> "episodic.jsonl") AppendMode (\h -> B.hPut h (TE.encodeUtf8 (T.unlines (map jsonText delta)))))
      atomic journal (encode (change "phase" (String "committed") prepared))
    case outcome of
      Left (failure::E.SomeException) -> replay root >> E.throwIO failure
      Right () -> E.catch (removeFile journal) (\(_::E.IOException) -> pure ())
transaction :: Runtime -> (Store -> IO (Store, b)) -> IO b
transaction rt f = modifyMVar (store rt) $ \cached -> do
  interrupted <- or <$> mapM (doesFileExist . (folder rt </>)) [".pending.json", ".diffs.pending.json"]
  s <- if interrupted then loadStore (folder rt) else pure cached
  (next,out) <- f s
  when (next/=s) $ persist (folder rt) s next
  pure (next,out)
signal :: Runtime -> IO ()
signal rt = void (tryPutMVar (wake rt) ())
packet :: (KeyValue e a, ToJSON v1, ToJSON v2) => v1 -> v2 -> [a]
packet s c = ["context" .= s,"call" .= c]
route :: Runtime -> Store -> Call -> IO (Text, Route, J)
route rt s c = do
  evidence <- brain rt "retrieve" (packet s c)
  current <- harnessName (folder rt)
  -- A session belongs to the harness that created it; another linked harness starts fresh.
  let own=if harness c==current then session c else Nothing
  if state c=="resume-queued" then do
    let w=fromMaybe "fast" (nonempty (worker c)); typ=workerType w
    pure (w,if typ==Code Brain then Start typ else maybe (Start typ) (Resume typ) own,evidence)
  else do
    r <- if "review-" `T.isPrefixOf` call_id c && worker c=="code:brain" then pure (obj ["kind" .= String "start","worker" .= String "code:brain"]) else brain rt "callSolver" (("findings",evidence):packet s c)
    parsed <- maybe (fail "Unknown route") pure (parseRoute r)
    let selected=case parsed of
          Resume w sid | session c==Just sid && isNothing own -> Start w
          other -> other
    case selected of
      Resume w sid | not ((worker c==workerName w && own==Just sid) || field (sessions s) (key (scoped current (workerName w)))==String sid) ->
        fail "Brain selected a session outside its worker slot"
      _ -> pure ()
    pure (routeWorker selected,selected,evidence)

metadataMark :: Text
metadataMark = "\n---SAPI-METADATA---\n"
workerProtocol :: Runtime -> Text -> IO Text
workerProtocol rt role = do
  prompts <- readSettings (folder rt </> "prompts.toml")
  cfg <- connectSettings (folder rt)
  let part k = maybe (fail ("prompts.toml is missing protocol."++T.unpack k)) (pure . str) (lookup ("protocol",k) prompts)
  shared <- part "shared"; own <- part (if role=="code" then "code" else "worker")
  pure (T.unlines (shared:own:[str x | Just x <- [lookup ("","provider_prompt") cfg]]))
-- Stream JSONL so status, session continuity and cancellation work during long turns.
llmharness :: Runtime -> Text -> Maybe Text -> Text -> (Text -> Text -> IO ()) -> IO Text
llmharness rt agencyRole sid payload onEvent = do
  let role=profileName agencyRole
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
    withAsync (B.hGetContents herr) $ \errors -> flip E.onException (terminateProcess ph) $ do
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
reject :: Status -> Text -> IO a
reject code = E.throwIO . Failure code
requireCall :: Store -> Text -> IO Call
requireCall s i = maybe (reject status404 "Unknown call") pure (getCall i s)
notify :: Runtime -> Text -> Text -> Text -> Text -> IO ()
notify rt ident role sid msg = harnessName (folder rt) >>= \current -> transaction rt $ \s -> do
  c <- requireCall s ident
  let hasId = not (T.null sid)
      own = hasId && role/="judge"
      ss = if hasId then change (key (scoped current role)) (String sid) (sessions s) else sessions s
      updated = c {session=if own then Just sid else session c,harness=if own then current else harness c,
                   progress=progress c ++ [msg | not (T.null msg)]}
  pure ((replace updated s){sessions=ss},())
-- Role sessions are kept per linked harness; a legacy connect.toml keeps plain role keys.
scoped :: Maybe Text -> Text -> Text
scoped = maybe id (\h r -> h<>"/"<>r)

decodeMsg :: Text -> J
decodeMsg t = fromMaybe (obj ["result" .= t]) (decodeStrict' (TE.encodeUtf8 t))
unfence :: Text -> Text
unfence raw = case T.splitOn "\n" (T.strip raw) of
  first:rest@(_:_) | "```" `T.isPrefixOf` first && last rest=="```" -> T.intercalate "\n" (init rest)
  _ -> T.strip raw
decodeWorker :: Text -> IO J
decodeWorker t = case T.breakOnEnd metadataMark (T.replace "\r\n" "\n" t) of
  (draft,meta) | not (T.null draft) -> do
    fields <- jsonIO (L.fromStrict (TE.encodeUtf8 meta))
    pure (change "result" (String (T.dropEnd (T.length metadataMark) draft)) fields)
  _ -> pure (decodeMsg t)

-- Use the stored app id to locate its active source, even after a restart.
appOpenPath :: (Semigroup a, IsString a) => a -> a
appOpenPath ident = "sapps/" <> ident <> "/index.html"
appSource :: Runtime -> Value -> IO J
appSource rt entry = do
  let ident=str (field entry "id"); path=folder rt </> T.unpack (appOpenPath ident)
  exists <- if safeId ident then doesFileExist path else pure False
  if exists then do
    html <- TE.decodeUtf8 <$> B.readFile path
    pure (change "value" (change "openPath" (String (appOpenPath ident)) (change "html" (String html) (field entry "value"))) entry)
  else pure entry
turn :: ToJSON v => Runtime -> Call -> Route -> v -> IO J
turn rt c (Auto name) evidence = do
  s <- readMVar (store rt)
  answer <- brain rt "autoReply" (["findings" .= evidence,"function" .= name]++packet s c)
  pure (obj ["result" .= answer])
turn rt c r evidence = do
  let w=worker c; agency=WorkerAgency (workerType w); rsi=isRsi agency
      ask sid body = llmharness rt w (if rsi then Nothing else sid) body (notify rt (call_id c) w)
      again attempt sid feedback = do
        s <- readMVar (store rt)
        prompts <- rolePrompts rt
        protocolText <- workerProtocol rt (profileName w)
        currentEvidence <- brain rt "retrieve" (packet s c)
        apps <- if profileName w=="code" then mapM (appSource rt) (records (memory s) "sapps") else pure []
        let input=["findings" .= currentEvidence,"worker" .= w,"prompts" .= prompts,"protocol" .= protocolText,"feedback" .= feedback,
                   "brainContract" .= contract,"catalog" .= obj ["skills" .= records (memory s) "skills","sapps" .= apps,"preferences" .= records (memory s) "preferences"]]++packet s c
        unless (promptOwner agency==BrainOwner) (fail "Worker prompt owner mismatch")
        prepared <- brain rt "preparePrompt" input
        forM_ (items (field prepared "skills")) $ \skill -> notify rt (call_id c) w "" ("Loaded "<>revisionTag skill)
        raw <- (if rsi then withAgency rt agency else id) (ask sid (str (field prepared "body")))
        parsed <- if profileName w=="code" then maybe (fail "Code reply is not JSON") pure (decodeStrict' (TE.encodeUtf8 (unfence raw))) else decodeWorker raw
        let candidate=field parsed "candidate"
            oneTime=has (request c) ["this form only","this time only","this call only","just this once"] || any (\t->has t ["correction scope: thiscall","correction scope: clarify"]) (take 1 (reverse (pending c)))
            permitted=filter (\e->field e "kind" `elem` ["entities","associations","anticipatory"] || (field e "kind"=="preferences" && not oneTime)) (items (field parsed "updates"))
            answer=change "updates" (toJSON permitted) parsed
        manage <- brain rt "needUpdate" input
        if candidate==Null || (manage/=Bool True && not rsi) then pure answer else do
          outcome <- E.try $ do
            unless ((field candidate "kind"=="brain")==rsi) (fail "Brain changes require the reserved Code Brain agency")
            (review,activate) <- stage rt candidate
            when rsi (reviewCandidate rt c (obj review))
            saved <- activate
            let revised=change "updates" (toJSON (permitted++saved)) answer
            pure $ case [str (field (field entry "value") "openPath") | entry<-saved,field entry "kind"=="sapps"] of
              path:_ | has (request c) ["only"] && has (request c) ["path","link"] -> change "result" (String path) revised
              _ -> revised
          case outcome of
            Right answer' -> pure answer'
            Left (e::E.IOException) | rsi && brainReviewNext attempt False False==Revise -> again (attempt+1) Nothing (T.pack (show e))
            Left e -> E.throwIO e
  case r of
    Start _ -> again 1 Nothing ""
    Resume _ sid -> again 1 (Just sid) ""
nonempty :: Text -> Maybe Text
nonempty t = if T.null t then Nothing else Just t

-- Commit only the approved managed file; callers' unrelated changes stay outside the commit.
track :: [Char] -> String -> IO ()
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
stage :: Runtime -> J -> IO (Fields,IO [J])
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
      pure (T.unpack path,pure (t "html"),[change "value" (obj ["openPath" .= path,"purpose" .= t "purpose","hooksPath" .= ("sapps/"<>ident<>"/hooks.json")]) cand])
    "prompts" | t "role" `elem` roles && not (T.null (t "text")) -> do
      let revised = renderPrompts <$> (TE.decodeUtf8 <$> B.readFile (folder rt </> "prompts.toml"))
                      <*> (change (key (t "role")) (String (t "text")) <$> managedPrompts rt)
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
      activate = withMVar (eventLock rt) $ \_ -> do
        current <- readActive target
        unless (current==before) (fail ("File changed during review: "++rel))
        createDirectoryIfMissing True (takeDirectory target)
        if kind/="brain" then atomic target (L.fromStrict (TE.encodeUtf8 after)) else do
          ident <- fresh
          let snapshot=scratch rt </> T.unpack ident <.> "hs"
          B.writeFile snapshot (TE.encodeUtf8 after)
          cmd <- asCommand (scratch rt) snapshot
          verify cmd
          modifyMVar_ (cache rt) $ \(_,activeSource,_) -> do
            latest <- readActive target
            unless (latest==before && Just activeSource==before) (fail "Brain revision changed before acceptance")
            atomic target (L.fromStrict (TE.encodeUtf8 after))
            E.onException (track (folder rt) rel) (mapM_ (atomic target . L.fromStrict) before)
            pure (target,TE.encodeUtf8 after,cmd)
        pure entries
  pure (review,activate)

remember :: (ToJSON v1, ToJSON v2, ToJSON v3) => Runtime -> v1 -> Call -> v2 -> v3 -> IO J
remember rt s c updates tags = do
  now <- millis
  batch <- items <$> brain rt "extractMemo" (["now" .= now,"updates" .= updates,"tags" .= tags] ++ packet s c)
  origin <- provenance rt c
  let attach e = change "causedBy" (String (call_id c)) (change "parent" (ref "call" (call_id c)) e)
      entries = map attach (filter (safeId . str . flip field "id") batch)
      episodes = map (change "provenance" origin) (filter ((=="episodic") . flip field "kind") entries)
      index = filter ((/="episodic") . flip field "kind") entries
  current <- jsonIO (encode s)
  proposed <- brain rt "consolidateMemo" (["batch" .= index]++packet s c)
  mem <- maybe (fail "Invalid consolidated memory snapshot") pure (validateMemorySnapshot (memory current) proposed)
  let append h e = do
        let entry=followUp (items h) e
        next <- brain rt "updateEpisodic" ["history" .= h,"entry" .= entry]
        unless (next==toJSON (items h++[entry])) (fail "updateEpisodic must append exactly the supplied episode")
        pure next
  history <- foldM append (toJSON (records mem "episodic")) episodes
  pure (change "episodic" history mem)
-- An episode is never rewritten: a repeated id appends a follow-up parented to the previous record.
followUp :: [J] -> J -> J
followUp history e =
  let ident=str (field e "id")
      chain=[r | r<-history, let i=str (field r "id"), i==ident || (ident<>".") `T.isPrefixOf` i]
      fresh1=change "revision" (toJSON (1::Int)) e
      next=head [i | k<-[length chain ..], let i=ident<>"."<>T.pack (show k), i `notElem` map (str . flip field "id") history]
  in case reverse chain of
       [] -> fresh1
       prev:_ -> change "id" (String next)
                   (change "parent" (ref "episode" (str (field prev "id"))) fresh1)
-- Service-owned: linked harness name (legacy: executable name), role profile model and the call's latest worker session.
provenance :: Runtime -> Call -> IO J
provenance rt c = do
  cfg <- connectSettings (folder rt)
  current <- harnessName (folder rt)
  let role=profileName (worker c)
      setting k=lookup ("profiles."<>role,k) cfg <|> lookup ("defaults",k) cfg
      adapter=fromMaybe (maybe "" (T.pack . takeBaseName . T.unpack . str) (lookup ("","executable") cfg)) current
  pure (obj ["adapter" .= adapter,"model" .= fromMaybe Null (setting "model"),"session" .= session c])
finish :: Runtime -> Call -> Either E.SomeException J -> IO ()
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

launch :: ToJSON v => Runtime -> (Call,Route,v,Maybe SlotId) -> IO ()
launch rt (c,r,evidence,slot) = do
  gate <- newEmptyMVar
  tid <- forkIOWithUnmask $ \unmask -> E.mask_ $ do
    out <- E.try $ unmask $ do
      takeMVar gate
      s <- readMVar (store rt)
      unless (maybe False ((=="running").state) (getCall (call_id c) s)) (fail "Stopped")
      turn rt c r evidence
    modifyMVar_ (threads rt) (pure . filter ((/=call_id c) . fst))
    E.catch (finish rt c out) (\(e::E.IOException) -> finish rt c (Left (E.toException e)))
    finished <- getCall (call_id c) <$> readMVar (store rt)
    if maybe False ((=="waiting-input").state) finished then
      forM_ slot (\held->modifyMVar_ (heldSlots rt) (pure . ((call_id c,held):)))
    else mapM_ (releaseAgency rt) slot
    signal rt
  modifyMVar_ (threads rt) (pure . ((call_id c,tid):))
  putMVar gate ()
pump :: Runtime -> IO b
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
            let agency=WorkerAgency (workerType w)
            held <- modifyMVar (heldSlots rt) (\saved->pure (filter ((/=call_id c).fst) saved,lookup (call_id c) saved))
            running <- readMVar (allocations rt)
            let automatic=case r of Auto _ -> True; _ -> False
                available=isJust held || automatic || not (null (eligibleSlots (slotPolicy rt) running agency))
            slot <- if isJust held then pure held else if available && not automatic && not (isRsi agency) then allocateAgency rt agency else pure Nothing
            let busy=not available; next=c{worker=w,state=if busy then state c else "running"}
            pure (replace next s,if busy then Nothing else Just (next,r,evidence,slot))
    mapM_ (launch rt) job
admit :: Runtime -> Text -> Text -> Text -> IO (Maybe Call)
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

respond :: ToJSON a => Status -> [Header] -> a -> W.Response
respond code headers = W.responseLBS code ((hContentType,"application/json; charset=utf-8"):headers) . encode
dispatch :: Runtime -> Call -> IO W.Response
dispatch rt c = do
  signal rt
  let status = readMVar (store rt) >>= flip requireCall (call_id c)
      await = do
        current <- status
        if done (state current) then pure current else threadDelay 40000 >> await
  if background (worker c) && not (done (state c))
    then pure (respond status202 [(hLocation,TE.encodeUtf8 ("/v1/calls/"<>call_id c))] (snapshot c))
    else respond status200 [] . snapshot <$> await
api :: Runtime -> W.Request -> IO W.Response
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
      when (state c=="stopped") $ do
        held <- modifyMVar (heldSlots rt) (\saved->pure (filter ((/=i).fst) saved,lookup i saved))
        mapM_ (releaseAgency rt) held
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
readSettings :: FilePath -> IO [((Text, Text), Value)]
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
-- harnesses/harness.toml links one complete harness file by name; without it, connect.toml is the legacy harness.
harnessFile :: [Char] -> IO (Maybe Text,FilePath)
harnessFile root = do
  let dir = root </> "harnesses"
  linked <- doesFileExist (dir </> "harness.toml")
  link <- readSettings (dir </> "harness.toml")
  case lookup ("","use") link of
    Just (String file) | safeId file && takeExtension (T.unpack file)==".toml" && file/="harness.toml" ->
      pure (Just (T.pack (takeBaseName (T.unpack file))),dir </> T.unpack file)
    _ | linked -> fail "harnesses/harness.toml must set use = \"<name>.toml\""
    _ -> pure (Nothing,root </> "connect.toml")
harnessName :: [Char] -> IO (Maybe Text)
harnessName root = fst <$> harnessFile root
-- A fresh agent copies the harnesses folder beside the binary, in implementation/, or at SAPI_ADAPTER.
installHarnesses :: [Char] -> IO ()
installHarnesses root = do
  override <- lookupEnv "SAPI_ADAPTER"
  exe <- getExecutablePath
  found <- filterM (doesFileExist . (</> "harness.toml")) (maybe [takeDirectory exe </> "harnesses","implementation" </> "harnesses"] pure override)
  forM_ (take 1 found) $ \dir -> do
    files <- filter ((==".toml") . takeExtension) <$> listDirectory dir
    createDirectoryIfMissing True (root </> "harnesses")
    forM_ files $ \f -> B.readFile (dir </> f) >>= atomic (root </> "harnesses" </> f) . L.fromStrict
installPrompts :: [Char] -> IO ()
installPrompts root = do
  present <- doesFileExist (root </> "prompts.toml")
  exe <- getExecutablePath
  found <- filterM doesFileExist [takeDirectory exe </> "prompts.toml","implementation" </> "prompts.toml"]
  unless present $ case found of
    shipped:_ -> B.readFile shipped >>= atomic (root </> "prompts.toml") . L.fromStrict
    [] -> fail "prompts.toml not found beside the binary or in implementation/"
-- A self-contained configuration wins; an older partial connect.toml inherits adapter defaults.
connectSettings :: [Char] -> IO [((Text, Text), Value)]
connectSettings root = do
  blank <- not . or <$> mapM doesFileExist [root </> "harnesses" </> "harness.toml",root </> "connect.toml"]
  when blank (installHarnesses root)
  (name,path) <- harnessFile root
  local <- readSettings path
  if isJust (lookup ("harness","typePath") local) then pure local else do
    when (isJust name) (fail ("Linked harness file is missing or incomplete: "++path))
    override <- lookupEnv "SAPI_ADAPTER"
    exe <- getExecutablePath
    let paths = maybe [takeDirectory exe </> "connect.toml","implementation" </> "connect.toml","connect.toml"] pure override
    available <- filterM doesFileExist paths
    templates <- filterM (fmap (isJust . lookup ("harness","typePath")) . readSettings) available
    template <- maybe (fail "Provide an agent connect.toml or set SAPI_ADAPTER to an adapter TOML file") pure (listToMaybe templates)
    exists <- doesFileExist path
    unless exists (B.readFile template >>= atomic path . L.fromStrict)
    (local ++) <$> readSettings template

renderPrompts :: Text -> J -> Text
renderPrompts current p = let (before,rest)=T.breakOn "[roles]" current
  in before <> T.unlines ("[roles]":[r<>" = "<>jsonText (field p (key r)) | r<-roles]) <> snd (T.breakOn "\n[" rest)
loadRoles :: Runtime -> FilePath -> J -> IO J
loadRoles rt name fallback = do
  kv <- readSettings (folder rt </> name)
  pure (obj [(key r,fromMaybe (field fallback (key r)) (lookup ("roles",r) kv)) | r<-roles])
managedPrompts :: Runtime -> IO J
managedPrompts rt = loadRoles rt "prompts.toml" (obj [])
rolePrompts :: Runtime -> IO J
rolePrompts rt = do
  human <- loadRoles rt "manifest.toml" (obj [])
  managed <- managedPrompts rt
  pure (obj [(key r,String (T.strip (str (field human (key r))<>"\n"<>str (field managed (key r))))) | r<-roles])

contract :: J
contract = obj [(key m,obj ["input" .= example]) | m<-methods]
serve :: FilePath -> Maybe Warp.Port -> IO ()
serve dir requestedPort = withScratch $ \tmp -> do
  root <- makeAbsolute dir
  createDirectoryIfMissing True root
  withBinaryFile (root </> ".lock") AppendMode $ \lock -> do
    ok <- Lock.hTryLock lock Lock.ExclusiveLock
    unless ok (fail "Folder already in use")
    recoverMutations root
    initialized <- or <$> mapM (doesFileExist . (root </>)) [".brain-initialized","state.json","ontology.json","manifest.toml"]
    brainExists <- doesFileExist (root </> "brain.hs")
    when (initialized && not brainExists) (fail "Initialized agent is missing brain.hs")
    startup <- if initialized || brainExists then loadBrain (root </> "brain.hs") else initializeBrain (root </> "brain.hs") initialBrainTemplate
    active <- case startup of BrainReady ready -> pure ready; BrainFailed reason -> fail reason
    atomic (root </> ".brain-initialized") "ready"
    cfg <- connectSettings root
    let configured = lookup ("","port") cfg >>= readMaybe . T.unpack . jsonText
        port = fromMaybe 8170 (requestedPort <|> configured)
    unless (port>0 && port<=65535) (fail "Invalid port")
    recoverStats root
    stored <- loadStore root
    let recovered = stored {calls=[if state c `elem` ["running","stopping","waiting-input"] then c{state="stopped"} else c | c<-calls stored]}
    when (stored/=recovered) (persist root stored recovered)
    source <- B.readFile (root </> "brain.hs")
    rt <- RT root tmp <$> newMVar (root </> "brain.hs",source,brainCommand active) <*> newMVar recovered <*> newMVar [] <*> newEmptyMVar <*> pure (SlotPolicy One Five) <*> newMVar [] <*> newMVar () <*> newMVar () <*> pure cfg <*> newMVar []
    mapM_ (uncurry (configNumber rt)) [("review","everyHours"),("review","latestRelevant"),("events","leaseMs"),("events","attemptLimit"),("events","retryMs")]
    let initFile name body = do
          let path=root </> name
          present <- doesFileExist path
          unless present ((if name `elem` mutationTrackedFiles mutationConstants then writeMutable else atomic) path (L.fromStrict (TE.encodeUtf8 body)))
    installPrompts root
    let privateFiles=T.lines ".pulse.json\ndiffs.jsonl\n.diffs.pending.json\n.diffs.lock\nstate.json\nontology.json\nanticipatory.json\nepisodic.jsonl\n.pending.json\n.lock\nbrain_stat.jsonl\n.brain-stat.pending.json\nreview.json\nevents.json\nexecutions/\n.brain-initialized"
        ignore=root </> ".gitignore"
    exists <- doesFileExist ignore
    ignores <- if exists then TE.decodeUtf8 <$> B.readFile ignore else pure ""
    let missing=filter (`notElem` T.lines ignores) privateFiles
    unless (null missing) (B.appendFile ignore (TE.encodeUtf8 ("\n"<>T.unlines missing)))
    initFile "ontology.json" "{}"
    initFile "anticipatory.json" "[]"
    initFile "episodic.jsonl" ""
    initFile "manifest.toml" "[roles]\n"
    -- A single replaceable observation, separate from mutable store history.
    runId <- fresh
    let pulseLoop count = do
          threadDelay 1000000
          completed <- E.try (pulseOnce rt)
          case completed of
            Left (err::E.IOException) -> hPrint stderr err >> pulseLoop count
            Right eligible -> do
              at <- millis
              let next = count + 1
                  observation = obj ["run" .= runId,"seq" .= next,"at" .= at,"eligible" .= eligible]
              E.catch (atomic (root </> ".pulse.json") (encode observation))
                (\(err::E.IOException) -> hPrint stderr err)
              pulseLoop next
        pulse = pulseLoop (0::Integer)
        periodic = forever $ do
          threadDelay 1000000
          E.catch (millis >>= queuePeriodicJudge rt) (\(e::E.IOException)->hPrint stderr e)
        app req send = E.catches (api rt req)
              [E.Handler (\(Failure code reason) -> pure (respond code [] (obj ["error" .= reason]))),
               E.Handler (\(e::E.IOException) -> pure (respond status500 [] (obj ["error" .= show e])))] >>= send
    signal rt
    putStrLn ("Listening on http://127.0.0.1:"++show port)
    hFlush stdout
    withAsync (pump rt) $ \_ -> withAsync pulse $ \_ -> withAsync periodic $ \_ ->
      Warp.runSettings (Warp.setHost "127.0.0.1" (Warp.setPort port Warp.defaultSettings)) app

main :: IO ()
main = do
  setLocaleEncoding utf8
  args <- getArgs
  case args of
    ["contract"] -> L.putStr (encode contract)
    ["verify-brain",path] -> withScratch $ \tmp -> asCommand tmp path >>= verify >> putStrLn "Executable JSON contract passed"
    ["serve",dir,port] | Just p<-readMaybe port -> serve dir (Just p)
    ["serve",dir] -> serve dir Nothing
    [dir] -> serve dir Nothing
    [] -> serve "." Nothing
    _ -> die "Usage: sapi4agent serve FOLDER [PORT] | brain METHOD | contract | verify-brain PATH"

-- Agent-owned bootstrap source, persisted once and never evaluated as fallback.
initialBrainTemplate :: BrainSource
initialBrainTemplate = unlines [
  "{-# LANGUAGE TupleSections, DeriveGeneric, OverloadedStrings, ScopedTypeVariables #-}",
  "module Main where",
  "import Control.Applicative ((<|>))",
  "import Control.Concurrent",
  "import Control.Concurrent.Async (withAsync,wait)",
  "import qualified Control.Exception as E",
  "import Control.Monad",
  "import Data.Aeson",
  "import qualified Data.Aeson.Key as K",
  "import qualified Data.Aeson.KeyMap as KM",
  "import qualified Data.ByteString as B",
  "import qualified Data.ByteString.Lazy as L",
  "import qualified Data.ByteString.Char8 as BC",
  "import Data.Char (isAlphaNum,isAscii)",
  "import Data.List (find,foldl',nub,sortBy)",
  "import Data.Maybe",
  "import Data.Text (Text)",
  "import qualified Data.Text as T",
  "import qualified Data.Text.Encoding as TE",
  "import Data.Time.Clock.POSIX",
  "import GHC.Generics (Generic)",
  "import GHC.IO.Encoding (setLocaleEncoding)",
  "import qualified GHC.IO.Handle.Lock as Lock",
  "import Network.HTTP.Types",
  "import qualified Network.Wai as W",
  "import qualified Network.Wai.Handler.Warp as Warp",
  "import System.Directory",
  "import System.Environment",
  "import System.Exit",
  "import System.FilePath",
  "import System.IO",
  "import System.IO.Error (isEOFError)",
  "import System.Info (os)",
  "import System.Process",
  "import System.Random (randomIO)",
  "import System.Timeout (timeout)",
  "import Text.Read (readMaybe)",
  "import Data.Word (Word64)",
  "import Numeric (showHex)",
  "",
  "type J = Value",
  "type Fields = [(K.Key,J)]",
  "",
  "obj :: Fields -> J",
  "obj = Object . KM.fromList",
  "field :: J -> K.Key -> J",
  "field (Object o) k = fromMaybe Null (KM.lookup k o)",
  "field _ _ = Null",
  "str :: J -> Text",
  "str (String t) = t",
  "str _ = \"\"",
  "items :: J -> [J]",
  "items (Array a) = foldr (:) [] a",
  "items _ = []",
  "change :: K.Key -> J -> J -> J",
  "change k v (Object o) = Object (KM.insert k v o)",
  "change k v _ = obj [(k,v)]",
  "jsonText :: J -> Text",
  "jsonText = TE.decodeUtf8 . L.toStrict . encode",
  "roles = [\"fast\",\"slow\",\"do\",\"code\",\"judge\"] :: [Text]",
  "background w = w `elem` [\"code\",\"code:sapps\",\"code:skills\",\"code:brain\",\"do\"]",
  "done s = s `elem` [\"succeeded\",\"failed\",\"stopped\"]",
  "safeId t = not (T.null t) && T.all (\\c -> isAscii c && (isAlphaNum c || c `elem` (\"-_~.\"::String))) t && t `notElem` [\".\",\"..\"]",
  "key = K.fromText",
  "",
  "data CodeTarget = Sapps | Skills | Brain deriving (Eq,Show)",
  "data Worker = Fast | Slow | ComputerUse | Code CodeTarget deriving (Eq,Show)",
  "data Agency = WorkerAgency Worker | Judge deriving (Eq,Show)",
  "data SlotId = One | Two | Three | Four | Five deriving (Eq,Show)",
  "data SlotPolicy = SlotPolicy { fastReplySlot, rsiAgencySlot :: SlotId } deriving (Eq,Show)",
  "type Allocation = [(SlotId,Agency)]",
  "isRsi :: Agency -> Bool",
  "isRsi a = a `elem` [WorkerAgency (Code Brain),Judge]",
  "isOrdinaryCode :: Agency -> Bool",
  "isOrdinaryCode a = a `elem` [WorkerAgency (Code Sapps),WorkerAgency (Code Skills)]",
  "validAllocation :: SlotPolicy -> Allocation -> Bool",
  "validAllocation p xs = fastReplySlot p /= rsiAgencySlot p && length (nub (map fst xs))==length xs &&",
  "  all (\\(s,a)->(s/=fastReplySlot p || a==WorkerAgency Fast) && (if isRsi a then s==rsiAgencySlot p else s/=rsiAgencySlot p)) xs &&",
  "  length (filter ((==WorkerAgency ComputerUse).snd) xs)<=1 && length (filter (isOrdinaryCode.snd) xs)<=1",
  "eligibleSlots :: SlotPolicy -> Allocation -> Agency -> [SlotId]",
  "eligibleSlots p xs a = filter (\\s->validAllocation p ((s,a):xs)) [One,Two,Three,Four,Five]",
  "workerType :: Text -> Worker",
  "workerType w = case w of",
  "  \"slow\" -> Slow",
  "  \"do\" -> ComputerUse",
  "  \"code:brain\" -> Code Brain",
  "  \"code:skills\" -> Code Skills",
  "  \"code\" -> Code Sapps",
  "  \"code:sapps\" -> Code Sapps",
  "  _ -> Fast",
  "workerName :: Worker -> Text",
  "workerName w = case w of Fast -> \"fast\"; Slow -> \"slow\"; ComputerUse -> \"do\"; Code Brain -> \"code:brain\"; Code Skills -> \"code:skills\"; Code Sapps -> \"code\"",
  "profileName :: Text -> Text",
  "profileName w = if \"code\" `T.isPrefixOf` w then \"code\" else w",
  "data Route = Auto Text | Start Worker | Resume Worker Text deriving (Eq,Show)",
  "routeWorker (Auto _) = \"\"",
  "routeWorker (Start w) = workerName w",
  "routeWorker (Resume w _) = workerName w",
  "parseRoute v = case str (field v \"kind\") of",
  "  \"auto\" -> Auto <$> nonempty (str (field v \"function\"))",
  "  \"start\" | valid -> Just (Start (workerType w))",
  "  \"resume\" | valid && w==\"code:brain\" -> Just (Start (Code Brain))",
  "  \"resume\" | valid -> Resume (workerType w) <$> nonempty (str (field v \"session\"))",
  "  _ -> Nothing",
  " where w=str (field v \"worker\"); valid=w `elem` (take 4 roles++[\"code:brain\",\"code:skills\",\"code:sapps\"])",
  "",
  "data Call = Call { call_id, request, state, worker :: Text, origin :: Text, parent :: J,",
  "  progress, pending :: [Text], result, session :: Maybe Text } deriving (Generic,Show,Eq)",
  "instance ToJSON Call",
  "instance FromJSON Call",
  "data Store = Store { calls :: [Call], memory, sessions :: J } deriving (Generic,Eq)",
  "instance ToJSON Store",
  "instance FromJSON Store",
  "emptyStore = Store [] (obj []) (obj [])",
  "getCall i = find ((==i) . call_id) . calls",
  "replace c s = s {calls = map (\\x -> if call_id x == call_id c then c else x) (calls s)}",
  "snapshot c = obj [\"call_id\" .= call_id c,\"state\" .= (case state c of \"waiting-input\" -> \"running\"; \"resume-queued\" -> \"queued\"; other -> other),\"worker\" .= worker c,\"log\" .= progress c,\"result\" .= result c]",
  "ref typ ident = obj [\"parent_type\" .= (typ::Text),\"parent_id\" .= (ident::Text)]",
  "sample = Call \"example\" \"Hello\" \"queued\" \"fast\" \"extrinsic\" (ref \"sapi\" \"self\") [] [] Nothing Nothing",
  "",
  "has t = any (\\p -> p `T.isInfixOf` T.toLower t)",
  "wordsOf = T.words . T.map (\\c -> if isAlphaNum c then c else ' ') . T.toCaseFold",
  "tokens = filter useful . map (\\w -> fromMaybe w (T.stripSuffix \"s\" w)) . wordsOf",
  "  where useful w = T.length w>2 && w `notElem` T.words \"the use for and from with when this that their field form input prepare fill out address show saved user current review return only step card draft task match need apply property preference resolve\"",
  "matches t entry = let v = field entry \"value\"",
  "                      scope = T.unwords (filter (not . T.null) [str (field v k) | k <- [\"trigger\",\"appliesTo\",\"name\",\"meaning\",\"purpose\"]])",
  "                  in has scope [\"all tasks\",\"everything\",\"global\"] || any (`elem` tokens t) (tokens scope)",
  "                     || (not (T.null scope) && T.toCaseFold (T.strip scope) `T.isInfixOf` T.toCaseFold t)",
  "",
  "idleNotice t | \"?\" `T.isInfixOf` t = False",
  "idleNotice t = case wordsOf t of",
  "  [] -> True",
  "  ws -> ws `elem` map T.words [\"idle\",\"heartbeat\",\"idle signal\",\"no action needed\",\"nothing to do\"] ||",
  "        (length ws==3 && drop 1 ws==[\"idle\",\"signal\"] && head ws `notElem` T.words \"explain send simulate stop describe generate\")",
  "",
  "chooseWorker t",
  "  | any (`elem` ws) (T.words \"app application skill procedure sapp prompt brain\") &&",
  "    any (`elem` ws) (T.words \"build create edit update change revise save add learn teach improve\") = \"code\"",
  "  | has t [\"computer use\",\"computer-use\",\"use the browser\",\"open \",\"download \",\"click \",\"workspace task\",\"fill out\",\"fill in\"] = \"do\"",
  "  | any (`elem` ws) [\"prepare\",\"complete\",\"fill\"] && any (`elem` ws) [\"listing\",\"form\",\"card\",\"worksheet\"] = \"do\"",
  "  | has t [\"analyze\",\"analyse\",\"compare\",\"reasoning\",\"explain\",\"make a plan\",\"from now on\",\"going forward\"] = \"slow\"",
  "  | otherwise = \"fast\"",
  " where ws=wordsOf t",
  "revisionTag e = str (field e \"id\") <> \"@\" <> jsonText (field e \"revision\")",
  "records mem group = items (field mem group)",
  "revise history proposal =",
  "  let ident = field proposal \"id\"",
  "      old = find ((==ident) . flip field \"id\") (reverse history)",
  "      number e = fromMaybe 0 (readMaybe (T.unpack (jsonText (field e \"revision\"))) :: Maybe Int)",
  "  in change \"revision\" (toJSON (maybe 1 ((+1) . number) old)) $",
  "     maybe proposal (\\e -> change \"parent\" (field e \"parent\") proposal) old",
  "merge mem e = let group = key (str (field e \"kind\"))",
  "                  rows = records mem group",
  "                  current = revise rows e",
  "              in change group (toJSON (filter ((/=field e \"id\") . flip field \"id\") rows ++ [current])) mem",
  "",
  "-- The default executable brain. All service-to-brain traffic uses the same JSON API.",
  "methods = T.words \"pulse impulse retrieve callSolver preparePrompt autoReply classifyFollowUp correctionScope extractMemo updateEpisodic consolidateMemo needUpdate\"",
  "defaultBrain :: Text -> J -> J",
  "defaultBrain method p = case method of",
  "  \"pulse\" | field p \"event\"/=Null -> let e=field p \"event\" in obj [\"text\" .= (if T.null (str (field e \"text\")) then jsonText (field e \"payload\") else str (field e \"text\")),\"parent\" .= field e \"parent\"]",
  "  \"pulse\" -> fromMaybe Null $ listToMaybe [obj [\"text\" .= meaning,\"parent\" .= r] |",
  "    e <- records mem \"anticipatory\", let v=field e \"value\"; r=ref \"expectation\" (str (field e \"id\")); meaning=str (field v \"meaning\"),",
  "    Number due <- [field v \"due\"], Number now <- [field p \"now\"], due<=now, not (T.null meaning),",
  "    all ((/=r) . flip field \"parent\") (items (field ctx \"calls\"))]",
  "  \"impulse\" -> if idleNotice input then Null else obj [\"text\" .= input]",
  "  \"retrieve\" -> toJSON [e | group <- [\"skills\",\"preferences\",\"entities\",\"associations\",\"anticipatory\",\"sapps\"] ++ [\"episodic\" | recall],",
  "                              e <- records mem group, matches subject e]",
  "  \"callSolver\" -> let w = if has subject [\"brain\"] && chooseWorker subject==(\"code\"::Text) then \"code:brain\" else if has subject [\"skill\",\"procedure\"] && chooseWorker subject==(\"code\"::Text) then \"code:skills\" else chooseWorker subject",
  "                      prev = field c \"session\"",
  "                      role = if prev/=Null then str (field c \"worker\") else w",
  "                      sid = if prev/=Null then prev else field (field ctx \"sessions\") (key role)",
  "                  in if T.toLower subject `elem` [\"ping\",\"health check\"] then auto \"ping\"",
  "                     else if has subject [\"call status\",\"how far along\",\"work in progress\"] then auto \"progress\"",
  "                     else if recall then auto \"recall\"",
  "                     else if sid/=Null && (prev/=Null || has subject [\"continue\",\"resume\"]) then obj [\"kind\" .= String \"resume\",\"worker\" .= role,\"session\" .= sid]",
  "                     else obj [\"kind\" .= String \"start\",\"worker\" .= role]",
  "  \"preparePrompt\" -> change \"body\" (String (str (field p \"protocol\") <> \"\\n\" <> jsonText (obj [(\"packet\",audit),(\"feedback\",field p \"feedback\"),(\"catalog\",field p \"catalog\"),(\"brainContract\",field p \"brainContract\")]))) audit",
  "  \"unusedPreparePrompt\" -> obj [\"roleInstructions\" .= field (field p \"prompts\") (key (str (field p \"worker\"))),",
  "      \"request\" .= field c \"request\",\"pending\" .= field c \"pending\",\"inputs\" .= field p \"findings\",",
  "      \"preferences\" .= select \"preferences\",\"skills\" .= select \"skills\"]",
  "  \"autoReply\" -> String $ case str (field p \"function\") of",
  "    \"progress\" -> case filter ((/=field c \"call_id\") . flip field \"call_id\") (items (field ctx \"calls\")) of",
  "      [] -> \"No earlier calls.\"",
  "      xs -> T.unlines [str (field x \"call_id\")<>\": \"<>str (field x \"state\")<>\" \"<>str (field x \"result\") | x<-take 4 (reverse xs)]",
  "    \"recall\" -> case select \"preferences\" of",
  "      [] -> \"I have no matching saved records.\"",
  "      xs -> T.unlines [revisionTag e <> \": \" <> str (field (field e \"value\") \"instruction\") <> \" (source call \" <> str (field e \"causedBy\") <> \")\" | e<-xs]",
  "    _ -> \"pong\"",
  "  \"classifyFollowUp\" -> String $ if T.isSuffixOf \"?\" (T.strip input) || has input [\"how far\",\"progress\",\"status\"] then \"question\" else \"instruction\"",
  "  \"correctionScope\" -> String $ if has input [\"from now on\",\"in future\",\"always\",\"going forward\",\"remember\"] then \"futureCalls\"",
  "      else if has input [\"this time\",\"only\",\"this form\",\"this call\"] then \"thisCall\" else \"clarify\"",
  "  \"extractMemo\" -> toJSON $ obj [\"kind\" .= String \"episodic\",\"id\" .= field c \"call_id\",\"value\" .= obj",
  "      [\"meaning\" .= T.unlines [subject,str (field c \"result\")],\"experiencedAt\" .= field p \"now\",\"tags\" .= items (field p \"tags\")]] : items (field p \"updates\")",
  "  \"updateEpisodic\" -> toJSON (items (field p \"history\") ++ [field p \"entry\"])",
  "  \"consolidateMemo\" -> foldl' merge mem (items (field p \"batch\"))",
  "  \"needUpdate\" -> Bool (profileName (str (field p \"worker\"))==\"code\")",
  "  _ -> Null",
  " where",
  "  ctx = field p \"context\"; mem = field ctx \"memory\"; c = field p \"call\"; input = str (field p \"text\")",
  "  subject = T.unwords (str (field c \"request\") : map str (items (field c \"pending\")))",
  "  recall = has subject [\"what do you remember\",\"what do you recall\",\"recall my\",\"which saved\",\"where did you learn\"]",
  "  auto name = obj [\"kind\" .= String \"auto\",\"function\" .= String name]",
  "  audit = obj [\"roleInstructions\" .= field (field p \"prompts\") (key (profileName (str (field p \"worker\")))),\"request\" .= field c \"request\",\"pending\" .= field c \"pending\",\"inputs\" .= field p \"findings\",\"preferences\" .= select \"preferences\",\"skills\" .= select \"skills\"]",
  "  select group = filter ((==String group) . flip field \"kind\") (items (field p \"findings\"))",
  "",
  "metadataMark = \"\\n---SAPI-METADATA---\\n\"",
  "",
  "nonempty t = if T.null t then Nothing else Just t",
  "main = do",
  "  [m] <- getArgs",
  "  bytes <- L.getContents",
  "  input <- either fail pure (eitherDecode bytes)",
  "  L.putStr (encode (defaultBrain (T.pack m) input))",
  "",
  ""
  ]
-- Orchestrator-owned review. Evidence and cursor are never selected by the brain.
data JudgeScore = Terrible | Bad | Soso | Satisfactory | Good | Excelent | Fabulous deriving (Eq,Show)
data JudgeRubric = ReactionRubric | AgencySession | ContextRelevance | PromptQuality | LearningQuality | Anticipation deriving (Eq,Show)
scoreNames :: [(JudgeScore,Text)]
scoreNames = zip [Terrible,Bad,Soso,Satisfactory,Good,Excelent,Fabulous] ["terrible","bad","soso","satisfactory","good","excelent","fabulous"]
rubricNames :: [(JudgeRubric,Text)]
rubricNames = zip [ReactionRubric,AgencySession,ContextRelevance,PromptQuality,LearningQuality,Anticipation] ["reaction","agencySession","contextRelevance","promptQuality","learningQuality","anticipation"]
parseScore :: J -> Maybe JudgeScore
parseScore value = lookup (str value) [(name,score) | (score,name)<-scoreNames]
rubrics, scoreLabels :: [Text]
rubrics = map snd rubricNames
scoreLabels = map snd scoreNames
number :: J -> Integer
number v = fromMaybe 0 (readMaybe (T.unpack (jsonText v)))
configNumber :: Runtime -> Text -> Text -> IO Integer
configNumber rt section name = case lookup (section,name) (settings rt) of
  Just value | number value>0 -> pure (number value)
  _ -> fail ("Missing positive configuration: "++T.unpack section++"."++T.unpack name)
readJsonLines :: FilePath -> IO [J]
readJsonLines path = do
  exists <- doesFileExist path
  if exists then B.readFile path >>= mapM (jsonIO . L.fromStrict) . filter (not.B.null) . BC.lines else pure []
type ReviewCursor = Integer
type JudgeInstructions = Text
type PromptBody = Text
newtype HarnessPrompt = HarnessPrompt { promptBody :: PromptBody } deriving (Eq,Show)
newtype JudgePacket = JudgePacket { packetValue :: J } deriving (Eq,Show)
newtype PeriodicAssessment = PeriodicAssessment { periodicValue :: J } deriving (Eq,Show)
newtype BrainStat = BrainStat { candidateValue :: J } deriving (Eq,Show)
data BrainStatRecord = PeriodicRecord PeriodicAssessment | CandidateRecord BrainStat deriving (Eq,Show)
data JudgeInput = PeriodicInput JudgePacket | CandidateInput JudgePacket J [J] [J] deriving (Eq,Show)
data ReviewConfig = ReviewConfig { everyHours, latestRelevant :: Integer } deriving (Eq,Show)
reviewConfig :: Runtime -> IO ReviewConfig
reviewConfig rt = ReviewConfig <$> configNumber rt "review" "everyHours" <*> configNumber rt "review" "latestRelevant"
appendBrainStat :: Runtime -> BrainStatRecord -> IO ()
appendBrainStat rt record = do
  unless (case record of PeriodicRecord assessment -> groundedPeriodic assessment; CandidateRecord assessment -> groundedBrainStat assessment) (fail "Ungrounded brain statistic")
  let entry=case record of PeriodicRecord assessment -> periodicValue assessment; CandidateRecord assessment -> candidateValue assessment
      path=folder rt </> "brain_stat.jsonl"
  recoverStats (folder rt)
  saved <- readJsonLines path
  unless (any ((==field entry "id").flip field "id") saved) $ do
    offset <- withBinaryFile path AppendMode hFileSize
    atomic (folder rt </> ".brain-stat.pending.json") (encode (obj ["offset" .= offset,"payload" .= (jsonText entry<>"\n")]))
    recoverStats (folder rt)
type EvidenceRecord = J
type AssessmentSummary = J
reviewEpisodes :: ReviewCursor -> ReviewCursor -> [EvidenceRecord] -> [EvidenceRecord]
reviewEpisodes cursor boundary entries = [e | e<-entries, number (field e "sequence")>cursor,number (field e "sequence")<=boundary,
  not (any (\later->field later "id"==field e "id" && number (field later "sequence")>number (field e "sequence") && number (field later "sequence")<=boundary) entries)]
collectJudgePacket :: Runtime -> ReviewConfig -> ReviewCursor -> IO JudgePacket
collectJudgePacket rt cfg cursor = do
  s <- readMVar (store rt)
  (_,source,_) <- readMVar (cache rt)
  let limit=latestRelevant cfg
  past <- readJsonLines (folder rt </> "brain_stat.jsonl")
  let revision=revisionId source
      episodes=[obj ["id" .= field e "id","parent" .= field e "parent","sequence" .= n,"payload" .= e] | (n,e)<-zip [1::Integer ..] (records (memory s) "episodic")]
      boundary=fromIntegral (length episodes)
      history=reviewHistory revision limit past
  pure (JudgePacket (obj ["activeRevision" .= revision,"fromCursor" .= cursor,"throughCursor" .= boundary,
    "episodes" .= reviewEpisodes cursor boundary episodes,"expectations" .= records (memory s) "anticipatory","previousAssessments" .= history]))
prepareJudgePrompt :: J -> JudgeInstructions -> JudgeInput -> HarnessPrompt
prepareJudgePrompt guide instructions input = HarnessPrompt (jsonText (foldl' (\v (k,x)->change k x v) (judgeInputValue input)
  ["instructions" .= instructions,"rubrics" .= rubrics,"labels" .= scoreLabels,
   "rubricGuide" .= field guide "rubricGuide","protocol" .= field guide "protocol"]))
judgeGuide :: Runtime -> IO J
judgeGuide rt = do
  prompts <- readSettings (folder rt </> "prompts.toml")
  let part k = maybe (fail ("prompts.toml is missing judge."++T.unpack k)) pure (lookup ("judge",k) prompts)
  guide <- part "rubricGuide"; rule <- part "protocol"
  pure (obj ["rubricGuide" .= guide,"protocol" .= rule])
judgeInputValue :: JudgeInput -> J
judgeInputValue (PeriodicInput captured) = obj ["mode" .= String "periodic","packet" .= packetValue captured]
judgeInputValue (CandidateInput captured review checks executions) = obj ["mode" .= String "candidate","packet" .= packetValue captured,"review" .= review,"checks" .= checks,"executions" .= executions]
judge :: Runtime -> JudgeInput -> IO (Text,J)
judge rt input = withAgency rt Judge $ do
  unless (promptOwner Judge==OrchestratorOwner) (fail "Judge prompt owner mismatch")
  manifest <- readSettings (folder rt </> "manifest.toml")
  let instructions=maybe "" str (lookup ("roles","judge") manifest)
  guide <- judgeGuide rt
  sid <- newMVar ""
  raw <- llmharness rt "judge" Nothing (promptBody (prepareJudgePrompt guide instructions input)) (\sessionId _->unless (T.null sessionId) (modifyMVar_ sid (const (pure sessionId))))
  sessionId <- readMVar sid
  unless (not (T.null sessionId)) (fail "Judge omitted session identifier")
  answer <- jsonIO (L.fromStrict (TE.encodeUtf8 raw))
  pure (sessionId,answer)
validScores :: Bool -> [J] -> J -> Bool
validScores candidate evidence scores = all valid rubrics
 where
  ids=map (flip field "id") evidence
  valid rubric = let value=field scores (key rubric); cites=items (field value "evidence"); grounded=not (T.null (str (field value "rationale"))) && not (null cites) && all (`elem` ids) cites
                in if candidate then grounded && all (\k->isJust (parseScore (field value k))) ["previous","candidate"]
                   else (not (T.null (str (field value "insufficient")))) || (grounded && isJust (parseScore (field value "score")))
reviewCandidate :: Runtime -> Call -> J -> IO ()
reviewCandidate rt call review = withMVar (reviewLock rt) $ \_ -> do
  (_,previousSource,previousCommand) <- readMVar (cache rt)
  unless (field review "before"==String (TE.decodeUtf8 previousSource)) (fail "Candidate base is not the active revision")
  candidateId <- fresh
  let candidateSource=TE.encodeUtf8 (str (field review "after")); sourcePath=scratch rt </> T.unpack candidateId <.> "hs"
  B.writeFile sourcePath candidateSource
  candidateCommand <- asCommand (scratch rt) sourcePath
  verify candidateCommand
  snapshotStore <- readMVar (store rt)
  replayPrompts <- rolePrompts rt
  replayProtocol <- workerProtocol rt (profileName (worker call))
  clock <- millis
  let replayInput=obj (["context" .= snapshotStore,"call" .= call,"now" .= clock,"text" .= request call,"worker" .= worker call,
        "prompts" .= replayPrompts,"protocol" .= replayProtocol,"findings" .= ([]::[J]),"function" .= String "ping","updates" .= ([]::[J]),"tags" .= ([]::[J]),
        "history" .= records (memory snapshotStore) "episodic","entry" .= obj ["id" .= call_id call],"batch" .= ([]::[J])])
  let previousDir=scratch rt </> T.unpack candidateId++"-previous"; candidateDir=scratch rt </> T.unpack candidateId++"-candidate"
  mapM_ (createDirectoryIfMissing True) [previousDir,candidateDir]
  forM_ [previousDir,candidateDir] $ \directory -> atomic (directory </> "snapshot.json") (encode replayInput)
  previousOutputs <- mapM (\method->(method,) <$> invokeAt (Just previousDir) previousCommand method replayInput) methods
  candidateOutputs <- mapM (\method->(method,) <$> invokeAt (Just candidateDir) candidateCommand method replayInput) methods
  let relative="executions/"++T.unpack candidateId
      oldPath=relative++"-previous.json"; newPath=relative++"-candidate.json"
      renderTrace outputs=obj ["input" .= replayInput,"outputs" .= obj [(key m,v) | (m,v)<-outputs],"completed" .= True]
  createDirectoryIfMissing True (folder rt </> "executions")
  atomic (folder rt </> oldPath) (encode (renderTrace previousOutputs))
  atomic (folder rt </> newPath) (encode (renderTrace candidateOutputs))
  let execution=obj ["id" .= candidateId,"parent" .= ref "call" (call_id call),
        "previousRevision" .= revisionId previousSource,"candidateRevision" .= revisionId candidateSource,
        "previousInput" .= revisionId (L.toStrict (encode replayInput)),"candidateInput" .= revisionId (L.toStrict (encode replayInput)),
        "previousMemory" .= revisionId (L.toStrict (encode (memory snapshotStore))),"candidateMemory" .= revisionId (L.toStrict (encode (memory snapshotStore))),
        "previousTime" .= clock,"candidateTime" .= clock,"previousTrace" .= oldPath,"candidateTrace" .= newPath,
        "previousBehavior" .= renderTrace previousOutputs,"candidateBehavior" .= renderTrace candidateOutputs]
  cfg <- reviewConfig rt
  evidencePacket <- collectJudgePacket rt cfg 0
  (sid,answer) <- judge rt (CandidateInput evidencePacket review [obj ["method" .= m,"passed" .= True] | m<-methods] [execution])
  let approved=field answer "verdict"=="approve"
  unless (validScores True [execution] (field answer "scores") && (approved || (field answer "verdict"=="criticize" && not (T.null (str (field answer "rationale")))))) (fail "Ungrounded candidate judgment")
  timestamp <- millis
  appendBrainStat rt (CandidateRecord (BrainStat (obj ["kind" .= String "candidate","id" .= candidateId,"parent" .= ref "call" (call_id call),"recordedAt" .= timestamp,
    "previousRevision" .= revisionId previousSource,"candidateRevision" .= revisionId candidateSource,"judgeSession" .= sid,
    "scores" .= field answer "scores","executions" .= [execution],"verdict" .= field answer "verdict","feedback" .= field answer "rationale"])))
  unless approved (fail (T.unpack (str (field answer "rationale"))))
queuePeriodicJudge :: Runtime -> TimestampMs -> IO ()
queuePeriodicJudge rt clock = withMVar (reviewLock rt) $ \_ -> do
  let path=folder rt </> "review.json"
  hours <- configNumber rt "review" "everyHours"
  recoverMutationsIfPending (folder rt)
  saved <- optionalFile path Null
  when (saved==Null) (writeMutable path (encode (obj ["dueAt" .= (clock+hours*3600000),"cursor" .= (0::Integer),"pending" .= Null])))
  when (saved/=Null && clock>=number (field (field saved "pending") "capturedAt") && (field saved "pending"/=Null || periodicDue clock (number (field saved "dueAt")) False)) $ do
    pendingReview <- if field saved "pending"/=Null then pure (field saved "pending") else do
      ident <- fresh
      cfg <- reviewConfig rt
      captured <- packetValue <$> collectJudgePacket rt cfg (number (field saved "cursor"))
      let pendingReview=obj ["id" .= ident,"packet" .= captured,"capturedAt" .= clock]
      writeMutable path (encode (change "pending" pendingReview saved))
      pure pendingReview
    past <- readJsonLines (folder rt </> "brain_stat.jsonl")
    assessment <- case find ((==field pendingReview "id").flip field "id") past of
      Just recorded -> pure recorded
      Nothing -> do
        let captured=field pendingReview "packet"
        (sid,answer) <- judge rt (PeriodicInput (JudgePacket captured))
        let evidence=items (field captured "episodes")++items (field captured "expectations")
            updating=field answer "decision"=="requestUpdate"
            hasScore=any (\r->field (field answer "scores") (key r) /=Null && field (field (field answer "scores") (key r)) "score"/=Null) rubrics
        unless (validScores False evidence (field answer "scores") && (field answer "decision"=="noUpdate" || (updating && hasScore && not (T.null (str (field answer "reason")))))) (fail "Ungrounded periodic judgment")
        let recorded=obj ["kind" .= String "periodic","id" .= field pendingReview "id","parent" .= ref "sapi" "self","recordedAt" .= clock,
              "judgeSession" .= sid,"activeRevision" .= field captured "activeRevision","packet" .= captured,"scores" .= field answer "scores",
              "decision" .= field answer "decision","reason" .= field answer "reason"]
        recordPeriodicReview rt (PeriodicAssessment recorded)
        pure recorded
    (_,active,_) <- readMVar (cache rt)
    when (field assessment "decision"=="requestUpdate" && field assessment "activeRevision"==String (revisionId active)) $
      transaction rt $ \s -> do
        let ident="review-"<>str (field assessment "id")
            call=sample{call_id=ident,request="Improve brain policy using recorded review: "<>jsonText assessment,worker="code:brain",origin="intrinsic",parent=ref "sapi" "self"}
        pure (if isJust (getCall ident s) then s else s{calls=calls s++[call]},())
    let revisionMatches=field assessment "activeRevision"==String (revisionId active)
        boundary=if revisionMatches then number (field (field assessment "packet") "throughCursor") else number (field saved "cursor")
    unless (boundary>=number (field saved "cursor")) (fail "Review cursor would move backwards")
    let completed=obj ["dueAt" .= (if revisionMatches then clock+hours*3600000 else clock),"cursor" .= boundary,"pending" .= Null]
    writeMutable path (encode completed)
    signal rt
-- Serialized service-owned claim ledger; producer hook files are read-only input.
data EventStatus = Pending | Processing | Completed | Ignored | Failed deriving (Eq,Show)
data TriggerPayload = ReminderDue Text | TaskDue Text | SappReasoningRequested Text Text [Text] deriving (Eq,Show)
parseEventStatus :: J -> Maybe EventStatus
parseEventStatus value = lookup (str value) [("pending",Pending),("processing",Processing),("completed",Completed),("ignored",Ignored),("failed",Failed)]
parseTriggerPayload :: J -> Maybe TriggerPayload
parseTriggerPayload value = case field value "kind" of
  "reminderDue" -> ReminderDue <$> nonempty (str (field value "reminder"))
  "taskDue" -> TaskDue <$> nonempty (str (field value "task"))
  "sappReasoningRequested" -> SappReasoningRequested <$> nonempty (str (field value "sapp")) <*> nonempty (str (field value "hook")) <*> (if all isText (items (field value "records")) then Just (map str (items (field value "records"))) else Nothing)
  _ -> Nothing
type TriggerEvent = J
type TimestampMs = Integer
type EventId = Text
type AttemptId = Text
type HooksPath = FilePath
type AppHooks = J
data Reaction = Ignore | Defer TimestampMs | Act Route deriving (Eq,Show)
eventEligible :: TimestampMs -> TriggerEvent -> Bool
eventEligible clock event = parseEventStatus (field event "status")==Just Pending && (field event "nextRetryAt"==Null || number (field event "nextRetryAt")<=clock)
readAppHooks :: HooksPath -> IO AppHooks
readAppHooks path = optionalFile path (obj ["events" .= ([]::[J])])
readEvents :: Runtime -> IO [J]
readEvents rt = recoverMutationsIfPending (folder rt) >> optionalFile (folder rt </> "events.json") []
writeEvents :: Runtime -> [J] -> IO ()
writeEvents rt = writeMutable (folder rt </> "events.json") . encode
changeFields :: Fields -> J -> J
changeFields fields value = foldl' (\v (k,x)->change k x v) value fields
leaseEnd :: Runtime -> Integer -> IO Integer
leaseEnd rt clock = do
  duration <- configNumber rt "events" "leaseMs"
  let end=clock+duration
  unless (clock>=0 && end<=18446744073709551615 && end>clock) (fail "Event lease arithmetic overflow")
  pure end
claimEvent :: Runtime -> TimestampMs -> EventId -> IO (Maybe TriggerEvent)
claimEvent rt clock ident = withMVar (eventLock rt) $ \_ -> do
  limit <- configNumber rt "events" "attemptLimit"
  entries <- readEvents rt
  case find ((==String ident).flip field "id") entries of
    Just event | eventEligible clock event && number (field event "attemptCount")<min limit 4294967295 -> do
      attempt <- fresh
      end <- leaseEnd rt clock
      let claimed=changeFields ["status" .= String "processing","attemptId" .= attempt,"attemptCount" .= (number (field event "attemptCount")+1),
            "startedAt" .= clock,"heartbeatAt" .= clock,"updatedAt" .= clock,"leaseUntil" .= end,"finishedAt" .= Null,"nextRetryAt" .= Null] event
      writeEvents rt [if field e "id"==String ident then claimed else e | e<-entries]
      pure (Just claimed)
    Just event | eventEligible clock event -> do
      let failed=changeFields ["status" .= String "failed","updatedAt" .= clock,"finishedAt" .= clock,"lastError" .= String "Event retry limit exhausted","leaseUntil" .= Null] event
      writeEvents rt [if field e "id"==String ident then failed else e | e<-entries]
      pure Nothing
    _ -> pure Nothing
mutateEvent :: Runtime -> EventId -> AttemptId -> (J -> IO J) -> IO Bool
mutateEvent rt ident attempt action = withMVar (eventLock rt) $ \_ -> do
  entries <- readEvents rt
  case find (\e->field e "id"==String ident && field e "attemptId"==String attempt && field e "status"=="processing") entries of
    Nothing -> pure False
    Just event -> do
      revised <- action event
      writeEvents rt [if field e "id"==String ident then revised else e | e<-entries]
      pure (revised/=event)
renewEventLease :: Runtime -> TimestampMs -> EventId -> AttemptId -> IO Bool
renewEventLease rt clock ident attempt = mutateEvent rt ident attempt $ \event ->
  if number (field event "leaseUntil")<=clock then pure event else do
    end <- leaseEnd rt clock
    pure (changeFields ["heartbeatAt" .= clock,"updatedAt" .= clock,"leaseUntil" .= end] event)
finishEvent :: Runtime -> TimestampMs -> EventId -> AttemptId -> Reaction -> IO Bool
finishEvent rt clock ident attempt reaction = mutateEvent rt ident attempt $ \event -> case reaction of
  Defer retry | retry>clock -> pure (changeFields ["status" .= String "pending","updatedAt" .= clock,"nextRetryAt" .= retry,"leaseUntil" .= Null] event)
  Defer _ -> fail "Event deferral must be in the future"
  _ -> pure (changeFields ["status" .= String (if reaction==Ignore then "ignored" else "completed"),"updatedAt" .= clock,"finishedAt" .= clock,"leaseUntil" .= Null] event)
failEvent :: Runtime -> J -> Text -> IO ()
failEvent rt event reason = do
  clock <- millis
  void (mutateEvent rt (str (field event "id")) (str (field event "attemptId")) (\current -> pure (if number (field current "leaseUntil")<=clock then current else changeFields
    ["status" .= String "failed","updatedAt" .= clock,"finishedAt" .= clock,"lastError" .= reason,"leaseUntil" .= Null] current)))
recoverExpiredEvents :: Runtime -> TimestampMs -> IO ()
recoverExpiredEvents rt clock = do
  entries <- readEvents rt
  limit <- configNumber rt "events" "attemptLimit"
  retry <- configNumber rt "events" "retryMs"
  forM_ [e | e<-entries,field e "status"=="processing",number (field e "leaseUntil")<=clock] $ \event -> do
    let ident=str (field event "attemptId")
    active <- lookup ident <$> readMVar (threads rt)
    mapM_ killThread active
    let waitStopped = do
          running <- isJust . lookup ident <$> readMVar (threads rt)
          when running (threadDelay 10000 >> waitStopped)
    waitStopped
    void (mutateEvent rt (str (field event "id")) ident $ \current ->
      if number (field current "leaseUntil")>clock then pure current
      else if number (field current "attemptCount")<min limit 4294967295 then
        pure (changeFields ["status" .= String "pending","updatedAt" .= clock,"nextRetryAt" .= (clock+retry),"leaseUntil" .= Null] current)
      else pure (changeFields ["status" .= String "failed","updatedAt" .= clock,"finishedAt" .= clock,"lastError" .= String "Event retry limit exhausted","leaseUntil" .= Null] current))
collectPulseEvents :: Runtime -> TimestampMs -> IO [TriggerEvent]
collectPulseEvents rt clock = do
  s <- readMVar (store rt)
  hooks <- forM (records (memory s) "sapps") $ \sapp -> do
    let ident=str (field sapp "id"); configured=str (field (field sapp "value") "hooksPath")
        relative=if T.null configured then "sapps/"<>ident<>"/hooks.json" else configured
        parts=splitDirectories (T.unpack relative)
    unless (safeId ident && isRelative (T.unpack relative) && all (`notElem` ["..","."]) parts) (fail "Hook path must remain within the agent folder")
    canonicalRoot <- canonicalizePath (folder rt)
    canonicalHook <- canonicalizePath (folder rt </> T.unpack relative)
    unless (addTrailingPathSeparator canonicalRoot `isPrefixOfPath` canonicalHook) (fail "Hook path escapes the agent folder")
    items . flip field "events" <$> readAppHooks canonicalHook
  let expected=[obj ["id" .= ("expectation-"<>str (field e "id")<>"-"<>jsonText (field e "revision")),"parent" .= ref "expectation" (str (field e "id")),
        "payload" .= obj ["kind" .= String (if field (field e "value") "kind"=="task" then "taskDue" else "reminderDue"),"task" .= field e "id","reminder" .= field e "id"],
        "text" .= field (field e "value") "meaning"] | e<-records (memory s) "anticipatory",field (field e "value") "due"/=Null,number (field (field e "value") "due")<=clock]
      initialize e=changeFields [(k,v) | (k,v)<-["status" .= String "pending","createdAt" .= clock,"updatedAt" .= clock,"attemptCount" .= (0::Integer),
        "attemptId" .= Null,"nextRetryAt" .= Null,"startedAt" .= Null,"heartbeatAt" .= Null,"leaseUntil" .= Null,"finishedAt" .= Null,"lastError" .= Null],field e k==Null] e
  withMVar (eventLock rt) $ \_ -> do
    existing <- readEvents rt
    let candidates=expected++concat hooks
    unless (all (\e->safeId (str (field e "id")) && field e "parent"/=Null && isJust (parseTriggerPayload (field e "payload"))) candidates) (fail "Malformed hook event")
    let new=foldl' (\acc e->if any ((==field e "id").flip field "id") acc then acc else acc++[initialize e]) existing candidates
    when (new/=existing) (writeEvents rt new)
    pure (filter (eventEligible clock) new)
isPrefixOfPath :: FilePath -> FilePath -> Bool
isPrefixOfPath root path = T.toCaseFold (T.pack root) `T.isPrefixOf` T.toCaseFold (T.pack path)
classifyEvent :: Runtime -> TriggerEvent -> Store -> IO Reaction
classifyEvent rt event context = do
  clock <- millis
  found <- brain rt "pulse" ["now" .= clock,"event" .= event,"context" .= context]
  if found==Null || field found "reaction"=="ignore" then pure Ignore
  else if field found "reaction"=="defer" then pure (Defer (number (field found "retryAt")))
  else do
    let c=sample{call_id=str (field event "attemptId"),request=str (field found "text"),origin="intrinsic",parent=field event "parent"}
    (_,selected,_) <- route rt context c
    pure (Act selected)
processEvent :: Runtime -> TriggerEvent -> IO ()
processEvent rt event = E.catch (do
  duration <- configNumber rt "events" "leaseMs"
  let heartbeat = forever $ do
        threadDelay (fromIntegral (max 1000 (min 1000000 (duration*250))))
        clock <- millis
        void (renewEventLease rt clock (str (field event "id")) (str (field event "attemptId")))
  withAsync heartbeat (const work)) (\(e::E.SomeException)->failEvent rt event (T.pack (E.displayException e)))
 where
  work = do
    context <- readMVar (store rt)
    reaction <- classifyEvent rt event context
    case reaction of
      Act selected -> do
        let ident=str (field event "attemptId"); payload=field event "payload"
            description=fromMaybe (jsonText payload) (nonempty (str (field event "text")))
            call=sample{call_id=ident,request=description,worker=routeWorker selected,origin="intrinsic",parent=field event "parent"}
        withMVar (eventLock rt) $ \_ -> do
          current <- readEvents rt
          clock <- millis
          unless (any (\e->field e "id"==field event "id" && field e "attemptId"==String ident && field e "status"=="processing" && number (field e "leaseUntil")>clock) current) (fail "Event claim expired before dispatch")
          transaction rt (\s->pure (if isJust (getCall ident s) then s else s{calls=calls s++[call]},()))
        signal rt
        duration <- configNumber rt "events" "leaseMs"
        let await = do
              threadDelay (fromIntegral (min 1000000 (max 1000 (duration*250))))
              clock <- millis
              renewed <- renewEventLease rt clock (str (field event "id")) ident
              unless renewed (fail "Event attempt lost ownership")
              s <- readMVar (store rt)
              c <- requireCall s ident
              if state c=="succeeded" then pure () else if state c `elem` ["failed","stopped"] then fail "Event call failed or stopped" else await
        await
      _ -> pure ()
    clock <- millis
    void (finishEvent rt clock (str (field event "id")) (str (field event "attemptId")) reaction)
pulseOnce :: Runtime -> IO Int
pulseOnce rt = do
  clock <- millis
  recoverExpiredEvents rt clock
  pendingEvents <- collectPulseEvents rt clock
  forM_ pendingEvents $ \event -> do
    claimed <- claimEvent rt clock (str (field event "id"))
    forM_ claimed (\owned->void (forkIO (processEvent rt owned)))

  pure (length pendingEvents)

-- Domain guards are shared by persistence and scheduling, not judge policy.
data BrainReviewAction = Revise | Accept | Stop deriving (Eq,Show)
type CandidateAttempt = Int
data PromptOwner = BrainOwner | OrchestratorOwner deriving (Eq,Show)
newtype ExecutionEvidence = ExecutionEvidence { executionValue :: J } deriving (Eq,Show)
brainReviewNext :: CandidateAttempt -> Bool -> Bool -> BrainReviewAction
brainReviewNext attempt checked approved
  | attempt<1 || attempt>3 = Stop
  | checked && approved = Accept
  | attempt<3 = Revise
  | otherwise = Stop
promptOwner :: Agency -> PromptOwner
promptOwner Judge = OrchestratorOwner
promptOwner _ = BrainOwner
reviewHistory :: Text -> Integer -> [AssessmentSummary] -> [AssessmentSummary]
reviewHistory revision limit = take (fromIntegral limit) . sortBy (\a b->compare (number (field b "recordedAt")) (number (field a "recordedAt"))) . filter relevant
 where relevant e=field e "activeRevision"==String revision || field e "candidateRevision"==String revision
comparableExecution :: ExecutionEvidence -> Bool
comparableExecution (ExecutionEvidence entry) =
  all (not.T.null.str.field entry) ["id","previousRevision","candidateRevision","previousInput","previousMemory","previousTrace","candidateTrace"] &&
  field entry "previousInput"==field entry "candidateInput" && field entry "previousMemory"==field entry "candidateMemory" && field entry "previousTime"==field entry "candidateTime"
groundedBrainStat :: BrainStat -> Bool
groundedBrainStat (BrainStat entry) =
  all (not.T.null.str.field entry) ["id","judgeSession","previousRevision","candidateRevision"] && not (T.null (str (field (field entry "parent") "parent_id"))) &&
  not (null runs) && length (nub (map (flip field "id") runs))==length runs && all validRun runs && validScores True runs (field entry "scores") &&
  (field entry "verdict"=="approve" || (field entry "verdict"=="criticize" && not (T.null (str (field entry "feedback")))))
 where
  runs=items (field entry "executions")
  validRun e=comparableExecution (ExecutionEvidence e) && not (T.null (str (field (field e "parent") "parent_id"))) && all (\k->field e k==field entry k) ["previousRevision","candidateRevision"]
groundedPeriodic :: PeriodicAssessment -> Bool
groundedPeriodic (PeriodicAssessment entry) =
  all (not.T.null.str.field entry) ["id","judgeSession"] && not (T.null (str (field (field entry "parent") "parent_id"))) &&
  not (T.null (str (field captured "activeRevision"))) && number (field captured "fromCursor")<=number (field captured "throughCursor") &&
  validScores False evidence (field entry "scores") && (field entry "decision"=="noUpdate" ||
    (field entry "decision"=="requestUpdate" && not (T.null (str (field entry "reason"))) && any observed rubrics))
 where
  captured=field entry "packet"
  evidence=items (field captured "episodes")++items (field captured "expectations")
  observed rubric=isJust (parseScore (field (field (field entry "scores") (key rubric)) "score"))
periodicDue :: TimestampMs -> TimestampMs -> Bool -> Bool
periodicDue clock due outstanding = clock>=due && not outstanding
recordPeriodicReview :: Runtime -> PeriodicAssessment -> IO ()
recordPeriodicReview rt assessment = do
  unless (groundedPeriodic assessment) (fail "Invalid periodic assessment")
  appendBrainStat rt (PeriodicRecord assessment)
recoverStats :: FilePath -> IO ()
recoverStats root = do
  let journal=root </> ".brain-stat.pending.json"; path=root </> "brain_stat.jsonl"
  exists <- doesFileExist journal
  when exists $ do
    pendingWrite <- L.readFile journal >>= jsonIO
    bytes <- B.readFile path
    let offset=number (field pendingWrite "offset"); payload=TE.encodeUtf8 (str (field pendingWrite "payload")); written=fromIntegral (B.length bytes)-offset
    unless (offset>=0 && written>=0 && written<=fromIntegral (B.length payload) && B.drop (fromIntegral offset) bytes==B.take (fromIntegral written) payload) (fail "Corrupt brain statistics append journal")
    withBinaryFile path AppendMode $ \h -> B.hPut h (B.drop (fromIntegral written) payload) >> hFlush h
    removeFile journal

-- The writer owns integrity and dependencies; relevance decisions belong to brain.hs.

-- Mutation history for the five service-owned mutable JSON stores.
newtype MutationByteLimit = MutationByteLimit Int
data MutationConfig = MutationConfig { mutationRoot :: FilePath, mutationMaxBytes :: MutationByteLimit }
data MutationError = InvalidJson | TooLarge | Forbidden | CorruptJournal | CorruptLog | IoFailure deriving (Eq, Show)
data MutationPriorValue = MutationPriorValue { mutationPresent :: Bool, mutationValue :: Value } deriving (Eq, Show)
data MutationRecord = MutationRecord { mutationSequenceNumber :: Integer, mutationTransactionId :: String, mutationTimestampMs :: Integer, mutationFileName :: FilePath, mutationBefore :: MutationPriorValue, mutationReplacement :: Maybe Value } deriving (Eq, Show)
data MutationPending = MutationPending { mutationOffset :: Integer, mutationRecord :: MutationRecord, mutationTargetBytes :: Maybe L.ByteString }
data MutationConstants = MutationConstants { mutationTrackedFiles :: [FilePath], mutationLogName :: FilePath, mutationJournalName :: FilePath, mutationLockName :: FilePath, mutationDefaultMaxBytes :: Int }
mutationConstants :: MutationConstants
mutationConstants = MutationConstants ["state.json","ontology.json","anticipatory.json","events.json","review.json"] "diffs.jsonl" ".diffs.pending.json" ".diffs.lock" 8388608
parseMutationConfig :: FilePath -> String -> Either MutationError MutationConfig
parseMutationConfig r n = case readMaybe n of
  Just x | x > 0 && x <= (maxBound - 16384) `div` 8 -> Right (MutationConfig r (MutationByteLimit x))
  _ -> Left TooLarge
encodeRecord :: MutationRecord -> L.ByteString
encodeRecord r = encode $ object ["seq" .= mutationSequenceNumber r,"tx" .= mutationTransactionId r,"at" .= mutationTimestampMs r,"file" .= mutationFileName r,"before" .= object ["present" .= mutationPresent (mutationBefore r),"value" .= mutationValue (mutationBefore r)],"patch" .= [patch]]
  where patch = object $ ["path" .= (""::String)] ++ case mutationReplacement r of
          Nothing -> ["op" .= ("remove"::String)]
          Just v -> ["op" .= (if mutationPresent (mutationBefore r) then ("replace"::String) else "add"),"value" .= v]
decodeRecord :: L.ByteString -> Either MutationError MutationRecord
decodeRecord b = either (const (Left CorruptLog)) Right $ eitherDecode b >>= parseEither (withObject "record" $ \o -> do
  n <- o .: "seq"; tx <- o .: "tx"; at <- o .: "at"; f <- o .: "file"
  mutationPrior <- o .: "before" >>= withObject "before" (\v -> MutationPriorValue <$> v .: "present" <*> v .: "value")
  patches <- o .: "patch"
  v <- case patches of
    [x] -> withObject "patch" (\q -> do
      op <- q .: "op"; path <- q .: "path"
      unless (path == (""::String)) (fail "path")
      if op == ("remove"::String) then do
        unless (mutationPresent mutationPrior && not (KM.member "value" q)) (fail "remove")
        pure Nothing
      else do
        unless (op == (if mutationPresent mutationPrior then "replace" else "add" :: String)) (fail "patch")
        Just <$> q .: "value") x
    _ -> fail "patch"
  unless (n > 0 && tx == show n && at >= 0 && f `elem` mutationTrackedFiles mutationConstants && (mutationPresent mutationPrior || mutationValue mutationPrior == Null)) (fail "record")
  when (mutationPresent mutationPrior && v == Just (mutationValue mutationPrior)) (fail "no-op")
  pure (MutationRecord n tx at f mutationPrior v))

mutationDesired :: Maybe Value -> MutationPriorValue
mutationDesired = maybe (MutationPriorValue False Null) (MutationPriorValue True)
instance E.Exception MutationError
mutationLimitOf :: MutationConfig -> Int
mutationLimitOf (MutationConfig _ (MutationByteLimit n)) = n
mutationCheck :: L.ByteString -> MutationConfig -> Either MutationError Value
mutationCheck b c = if L.length b > fromIntegral (mutationLimitOf c) then Left TooLarge else either (const (Left InvalidJson)) Right (eitherDecode b)
mutationLine :: MutationRecord -> L.ByteString
mutationLine r = encodeRecord r <> "\n"


-- io.

commitFile :: MutationConfig -> FilePath -> L.ByteString -> IO (Either MutationError ())
commitFile c name bytes = mutationGuarded $ do
  v <- either E.throwIO pure (mutationCheck bytes c)
  mutationMutate c name (Just bytes) (Just v)
deleteFile :: MutationConfig -> FilePath -> IO (Either MutationError ())
deleteFile c name = mutationGuarded (mutationMutate c name Nothing Nothing)
mutationMutate :: MutationConfig -> FilePath -> Maybe L.ByteString -> Maybe Value -> IO ()
mutationMutate c name bytes requested = do
  unless (name `elem` mutationTrackedFiles mutationConstants) (E.throwIO Forbidden)
  mutationLocked c $ mutationApplyLocked c name bytes requested

mutationApplyLocked :: MutationConfig -> FilePath -> Maybe L.ByteString -> Maybe Value -> IO ()
mutationApplyLocked c name bytes requested = do
  mutationRecoverLocked c
  old <- mutationPrior c name
  unless (old == mutationDesired requested) $ do
    (n,off) <- mutationScan c Nothing
    at <- round . (*1000) <$> getPOSIXTime
    let r = MutationRecord (n+1) (show (n+1)) at name old requested
    txt <- traverse (either (const (E.throwIO InvalidJson)) pure . TE.decodeUtf8' . L.toStrict) bytes
    mutationAtomic (mutationRoot c </> mutationJournalName mutationConstants) (encode (object ["offset" .= off,"record" .= (either (const Null) id (eitherDecode (encodeRecord r)) :: Value),"targetBytes" .= txt]))
    mutationRecoverLocked c `E.catch` \(failure::E.IOException) -> do
      -- A failed replacement that changed neither target nor history can be
      -- abandoned, allowing the existing multi-store rollback to compensate.
      -- Otherwise keep the journal so restart/next write can finish it.
      void $ mutationGuarded $ do
        current <- mutationPrior c name
        boundary <- mutationScan c Nothing
        when (current == old && boundary == (n,off))
          (removeFile (mutationRoot c </> mutationJournalName mutationConstants))
      E.throwIO failure
recover :: MutationConfig -> IO (Either MutationError ())
recover c = mutationGuarded (mutationLocked c (mutationRecoverLocked c))

mutationGuarded :: IO a -> IO (Either MutationError a)
mutationGuarded action = E.catches (Right <$> action) [E.Handler (\(e::MutationError) -> pure (Left e)),E.Handler (\(_::E.IOException) -> pure (Left IoFailure))]
mutationSafe :: FilePath -> IO ()
mutationSafe p = do
  link <- pathIsSymbolicLink p `E.catch` (\(e::E.IOException) -> if isDoesNotExistError e then pure False else E.throwIO e)
  when link (E.throwIO Forbidden)
mutationLocked :: MutationConfig -> IO a -> IO a
mutationLocked c action = do
  let p = mutationRoot c </> mutationLockName mutationConstants
  mutationSafe p
  let acquire = E.catch (openBinaryFile p AppendMode) $ \(e::E.IOException) ->
        if isAlreadyInUseError e then threadDelay 1000 >> acquire else E.throwIO e
  E.bracket acquire hClose $ \h ->
    E.bracket_ (Lock.hLock h Lock.ExclusiveLock) (Lock.hUnlock h) action
mutationBounded :: FilePath -> Int -> IO L.ByteString
mutationBounded p n = do
  mutationSafe p
  withBinaryFile p ReadMode $ \h -> do
    b <- B.hGet h (n+1)
    when (B.length b > n) (E.throwIO TooLarge)
    pure (L.fromStrict b)
mutationPrior :: MutationConfig -> FilePath -> IO MutationPriorValue
mutationPrior c name = do
  let p = mutationRoot c </> name
  mutationSafe p
  exists <- doesFileExist p
  if not exists then pure (MutationPriorValue False Null) else MutationPriorValue True <$> (mutationBounded p (mutationLimitOf c) >>= either E.throwIO pure . checkBytes)
  where
    checkBytes :: L.ByteString -> Either MutationError Value
    checkBytes b = either (const (Left InvalidJson)) Right (eitherDecode b)
mutationAtomic :: FilePath -> L.ByteString -> IO ()
mutationAtomic path bytes = mutationSafe path >> atomic path bytes
mutationScan :: MutationConfig -> Maybe Integer -> IO (Integer, Integer)
mutationScan c stop = do
  let p = mutationRoot c </> mutationLogName mutationConstants
  mutationSafe p
  exists <- doesFileExist p
  if not exists then pure (0,0) else withBinaryFile p ReadMode (readChunk 0 0 0 [])
  where
  lineLimit = 3*mutationLimitOf c+4096
  readChunk n pos size parts h = do
    let amount = maybe 32768 (fromInteger . min 32768 . max 0 . subtract pos) stop
    chunk <- B.hGetSome h amount
    if B.null chunk then
      if size == 0 && maybe True (==pos) stop then pure (n,pos) else E.throwIO CorruptLog
    else consume n pos size parts chunk h
  consume n pos size parts chunk h = do
    let (prefix,suffix) = B.break (==10) chunk
        size' = size+B.length prefix
        pos' = pos+fromIntegral (B.length prefix)
    when (size' > lineLimit) (E.throwIO CorruptLog)
    if B.null suffix then readChunk n pos' size' (prefix:parts) h else do
      r <- either E.throwIO pure (decodeRecord (L.fromStrict (B.concat (reverse (prefix:parts)))))
      unless (mutationSequenceNumber r == n+1) (E.throwIO CorruptLog)
      let rest = B.drop 1 suffix
      if B.null rest then readChunk (n+1) (pos'+1) 0 [] h
      else consume (n+1) (pos'+1) 0 [] rest h
mutationRecoverLocked :: MutationConfig -> IO ()
mutationRecoverLocked c = do
  let jp = mutationRoot c </> mutationJournalName mutationConstants; lp = mutationRoot c </> mutationLogName mutationConstants
  mutationSafe jp; mutationSafe lp
  yes <- doesFileExist jp
  unless yes $ void (mutationScan c Nothing)
  when yes $ do
    b <- mutationBounded jp (6*mutationLimitOf c+16384)
    (off,r,bytes) <- either (const (E.throwIO CorruptJournal)) pure $ eitherDecode b >>= parseEither (withObject "pending" $ \o -> do
      off <- o .: "offset"; (rv::Value) <- o .: "record"; txt <- o .: "targetBytes"
      r <- either (const (fail "record")) pure (decodeRecord (encode rv))
      pure (off,r,fmap (L.fromStrict . TE.encodeUtf8) txt))
    unless (off >= 0 && traverse (`mutationCheck` c) bytes == Right (mutationReplacement r)) (E.throwIO CorruptJournal)
    (n,end) <- mutationScan c (Just off)
    unless (end == off && mutationSequenceNumber r == n+1) (E.throwIO CorruptJournal)
    old <- mutationPrior c (mutationFileName r)
    unless (old == mutationBefore r || old == mutationDesired (mutationReplacement r)) (E.throwIO CorruptJournal)
    exists <- doesFileExist lp
    tailBytes <- if exists then withBinaryFile lp ReadMode $ \h -> hSeek h AbsoluteSeek off >> L.fromStrict <$> B.hGet h (fromIntegral (L.length (mutationLine r))+1) else pure ""
    unless (tailBytes == L.take (L.length tailBytes) (mutationLine r) && L.length tailBytes <= L.length (mutationLine r)) (E.throwIO CorruptLog)
    case bytes of
      Just payload -> mutationAtomic (mutationRoot c </> mutationFileName r) payload
      Nothing -> when (mutationPresent old) (removeFile (mutationRoot c </> mutationFileName r))
    withBinaryFile lp ReadWriteMode $ \h -> hSetFileSize h off >> hSeek h AbsoluteSeek off >> L.hPut h (mutationLine r) >> hFlush h
    removeFile jp

mutationConfig :: FilePath -> MutationConfig
mutationConfig root = MutationConfig root (MutationByteLimit (mutationDefaultMaxBytes mutationConstants))
writeMutable :: FilePath -> L.ByteString -> IO ()
writeMutable path bytes = commitFile (mutationConfig (takeDirectory path)) (takeFileName path) bytes >>= either (fail . show) pure
removeMutable :: FilePath -> IO ()
removeMutable path = deleteFile (mutationConfig (takeDirectory path)) (takeFileName path) >>= either (fail . show) pure
recoverMutations :: FilePath -> IO ()
recoverMutations root = recover (mutationConfig root) >>= either (fail . show) pure
recoverMutationsIfPending :: FilePath -> IO ()
recoverMutationsIfPending root = do
  pending <- doesFileExist (root </> mutationJournalName mutationConstants)
  when pending (recoverMutations root)
