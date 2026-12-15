{-# LANGUAGE TupleSections, DeriveGeneric, OverloadedStrings, ScopedTypeVariables #-}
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
import Data.List (find,foldl',nub,sortBy)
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
roles = ["fast","slow","do","code","judge"] :: [Text]
background w = w `elem` ["code","code:sapps","code:skills","code:brain","do"]
done s = s `elem` ["succeeded","failed","stopped"]
safeId t = not (T.null t) && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("-_~."::String))) t && t `notElem` [".",".."]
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
routeWorker (Auto _) = ""
routeWorker (Start w) = workerName w
routeWorker (Resume w _) = workerName w
parseRoute v = case str (field v "kind") of
  "auto" -> Auto <$> nonempty (str (field v "function"))
  "start" | valid -> Just (Start (workerType w))
  "resume" | valid && w=="code:brain" -> Just (Start (Code Brain))
  "resume" | valid -> Resume (workerType w) <$> nonempty (str (field v "session"))
  _ -> Nothing
 where w=str (field v "worker"); valid=w `elem` (take 4 roles++["code:brain","code:skills","code:sapps"])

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
  "pulse" | field p "event"/=Null -> let e=field p "event" in obj ["text" .= (if T.null (str (field e "text")) then jsonText (field e "payload") else str (field e "text")),"parent" .= field e "parent"]
  "pulse" -> fromMaybe Null $ listToMaybe [obj ["text" .= meaning,"parent" .= r] |
    e <- records mem "anticipatory", let v=field e "value"; r=ref "expectation" (str (field e "id")); meaning=str (field v "meaning"),
    Number due <- [field v "due"], Number now <- [field p "now"], due<=now, not (T.null meaning),
    all ((/=r) . flip field "parent") (items (field ctx "calls"))]
  "impulse" -> if idleNotice input then Null else obj ["text" .= input]
  "retrieve" -> toJSON [e | group <- ["skills","preferences","entities","associations","anticipatory","sapps"] ++ ["episodic" | recall],
                              e <- records mem group, matches subject e]
  "callSolver" -> let w = if has subject ["brain"] && chooseWorker subject==("code"::Text) then "code:brain" else if has subject ["skill","procedure"] && chooseWorker subject==("code"::Text) then "code:skills" else chooseWorker subject
                      prev = field c "session"
                      role = if prev/=Null then str (field c "worker") else w
                      sid = if prev/=Null then prev else field (field ctx "sessions") (key role)
                  in if T.toLower subject `elem` ["ping","health check"] then auto "ping"
                     else if has subject ["call status","how far along","work in progress"] then auto "progress"
                     else if recall then auto "recall"
                     else if sid/=Null && (prev/=Null || has subject ["continue","resume"]) then obj ["kind" .= String "resume","worker" .= role,"session" .= sid]
                     else obj ["kind" .= String "start","worker" .= role]
  "preparePrompt" -> change "body" (String (str (field p "protocol") <> "\n" <> jsonText (obj [("packet",audit),("feedback",field p "feedback"),("catalog",field p "catalog"),("brainContract",field p "brainContract")]))) audit
  "unusedPreparePrompt" -> obj ["roleInstructions" .= field (field p "prompts") (key (str (field p "worker"))),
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
  "needUpdate" -> Bool (profileName (str (field p "worker"))=="code")
  _ -> Null
 where
  ctx = field p "context"; mem = field ctx "memory"; c = field p "call"; input = str (field p "text")
  subject = T.unwords (str (field c "request") : map str (items (field c "pending")))
  recall = has subject ["what do you remember","what do you recall","recall my","which saved","where did you learn"]
  auto name = obj ["kind" .= String "auto","function" .= String name]
  audit = obj ["roleInstructions" .= field (field p "prompts") (key (profileName (str (field p "worker")))),"request" .= field c "request","pending" .= field c "pending","inputs" .= field p "findings","preferences" .= select "preferences","skills" .= select "skills"]
  select group = filter ((==String group) . flip field "kind") (items (field p "findings"))

metadataMark = "\n---SAPI-METADATA---\n"

nonempty t = if T.null t then Nothing else Just t
main = do
  [m] <- getArgs
  bytes <- L.getContents
  input <- either fail pure (eitherDecode bytes)
  L.putStr (encode (defaultBrain (T.pack m) input))


