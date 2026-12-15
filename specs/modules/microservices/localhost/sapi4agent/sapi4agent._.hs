{-# LANGUAGE TupleSections, DeriveGeneric, OverloadedStrings, ScopedTypeVariables #-}
-- Step 4: actual sapi4agent.hs ADTs and function signatures, without bodies.
-- JSON boundary records are validated by the service; domain schemas and
-- invariants are defined in sapi4agent.spec.lean and .contract.lean.
-- Worker prompts, retrieval and memory retention/deletion policy live in agent-owned brain.hs.
-- Its twelve executable methods remain unchanged; the service serializes validated snapshots.
-- Judge prompts and evidence selection belong to the orchestrator.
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
import System.IO.Error (isEOFError,isPermissionError,isAlreadyInUseError)
import System.Info (os)
import System.Process
import System.Random (randomIO)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import Data.Word (Word64,Word8)
import Numeric (showHex)

-- Domain declarations
type J = Value
type Fields = [(K.Key,J)]
data CodeTarget = Sapps | Skills | Brain deriving (Eq,Show)
data Worker = Fast | Slow | ComputerUse | Code CodeTarget deriving (Eq,Show)
data Agency = WorkerAgency Worker | Judge deriving (Eq,Show)
data SlotId = One | Two | Three | Four | Five deriving (Eq,Show)
data SlotPolicy = SlotPolicy { fastReplySlot, rsiAgencySlot :: SlotId } deriving (Eq,Show)
type Allocation = [(SlotId,Agency)]
data Route = Auto Text | Start Worker | Resume Worker Text deriving (Eq,Show)
data Call = Call { call_id, request, state, worker :: Text, origin :: Text, parent :: J,
  progress, pending :: [Text], result, session, harness :: Maybe Text } deriving (Generic,Show,Eq)
instance ToJSON Call
instance FromJSON Call
data Store = Store { calls :: [Call], memory, sessions :: J } deriving (Generic,Eq)
instance ToJSON Store
instance FromJSON Store
type Command = (FilePath,[String])
data Runtime = RT { folder, scratch :: FilePath,
  cache :: MVar (FilePath,B.ByteString,Command), store :: MVar Store,
  threads :: MVar [(Text,ThreadId)], wake :: MVar (),
  slotPolicy :: SlotPolicy, allocations :: MVar Allocation,
  eventLock, reviewLock :: MVar (), settings :: [((Text,Text),J)], heldSlots :: MVar [(Text,SlotId)] }
type BrainSource = String
type BrainPath = FilePath
type FailureMessage = String
data BrainRevision = BrainRevision { brainRevisionId, brainSource :: String } deriving (Eq,Show)
data ActiveBrain = ActiveBrain { brainRevision :: BrainRevision, brainCommand :: Command } deriving (Eq,Show)
data BrainStartup = BrainReady ActiveBrain | BrainFailed FailureMessage deriving (Eq,Show)
data Failure = Failure Status Text deriving Show
instance E.Exception Failure
data JudgeScore = Terrible | Bad | Soso | Satisfactory | Good | Excelent | Fabulous deriving (Eq,Show)
data JudgeRubric = ReactionRubric | AgencySession | ContextRelevance | PromptQuality | LearningQuality | Anticipation deriving (Eq,Show)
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
type EvidenceRecord = J
type AssessmentSummary = J
data EventStatus = Pending | Processing | Completed | Ignored | Failed deriving (Eq,Show)
data TriggerPayload = ReminderDue Text | TaskDue Text | SappReasoningRequested Text Text [Text] deriving (Eq,Show)
type TriggerEvent = J
type TimestampMs = Integer
type EventId = Text
type AttemptId = Text
type HooksPath = FilePath
type AppHooks = J
data Reaction = Ignore | Defer TimestampMs | Act Route deriving (Eq,Show)
data BrainReviewAction = Revise | Accept | Stop deriving (Eq,Show)
type CandidateAttempt = Int
data PromptOwner = BrainOwner | OrchestratorOwner deriving (Eq,Show)
newtype ExecutionEvidence = ExecutionEvidence { executionValue :: J } deriving (Eq,Show)

-- Pure functions
obj :: Fields -> J
field :: J -> K.Key -> J
str :: J -> Text
items :: J -> [J]
change :: K.Key -> J -> J -> J
jsonText :: J -> Text
roles :: [Text]
background :: (Eq a, IsString a) => a -> Bool
done :: (Eq a, IsString a) => a -> Bool
safeId :: Text -> Bool
key :: Text -> Key
isRsi :: Agency -> Bool
isOrdinaryCode :: Agency -> Bool
validAllocation :: SlotPolicy -> Allocation -> Bool
eligibleSlots :: SlotPolicy -> Allocation -> Agency -> [SlotId]
workerType :: Text -> Worker
workerName :: Worker -> Text
profileName :: Text -> Text
routeWorker :: Route -> Text
parseRoute :: Value -> Maybe Route
emptyStore :: Store
getCall :: Text -> Store -> Maybe Call
replace :: Call -> Store -> Store
snapshot :: Call -> J
ref :: Text -> Text -> J
sample :: Call
has :: Foldable t => Text -> t Text -> Bool
wordsOf :: Text -> [Text]
tokens :: Text -> [Text]
matches :: Text -> Value -> Bool
idleNotice :: Text -> Bool
chooseWorker :: IsString a => Text -> a
revisionTag :: J -> Text
records :: J -> Key -> [J]
revise :: [J] -> Value -> J
followUp :: [J] -> J -> J
scoped :: Maybe Text -> Text -> Text
merge :: Value -> Value -> J
methods :: [Text]
example :: J
isObj :: Value -> Bool
isArray :: Value -> Bool
isText :: Value -> Bool
mutableGroups :: [K.Key]
normalizeMemory :: J -> J
validMemoryEntry :: K.Key -> J -> Bool
validMutableSnapshot :: J -> Bool
validateMemorySnapshot :: J -> J -> Maybe J
shape :: (Eq a, IsString a) => a -> Value -> Bool
suffix :: [Char]
revisionId :: B.ByteString -> Text
packet :: (KeyValue e a, ToJSON v1, ToJSON v2) => v1 -> v2 -> [a]
metadataMark :: Text
decodeMsg :: Text -> J
unfence :: Text -> Text
appOpenPath :: (Semigroup a, IsString a) => a -> a
nonempty :: Text -> Maybe Text
respond :: ToJSON a => Status -> [Header] -> a -> W.Response
renderPrompts :: Text -> J -> Text
contract :: J
initialBrainTemplate :: BrainSource
scoreNames :: [(JudgeScore,Text)]
rubricNames :: [(JudgeRubric,Text)]
parseScore :: J -> Maybe JudgeScore
rubrics, scoreLabels :: [Text]
number :: J -> Integer
reviewEpisodes :: ReviewCursor -> ReviewCursor -> [EvidenceRecord] -> [EvidenceRecord]
prepareJudgePrompt :: J -> JudgeInstructions -> JudgeInput -> HarnessPrompt
judgeInputValue :: JudgeInput -> J
validScores :: Bool -> [J] -> J -> Bool
parseEventStatus :: J -> Maybe EventStatus
parseTriggerPayload :: J -> Maybe TriggerPayload
eventEligible :: TimestampMs -> TriggerEvent -> Bool
changeFields :: Fields -> J -> J
isPrefixOfPath :: FilePath -> FilePath -> Bool
brainReviewNext :: CandidateAttempt -> Bool -> Bool -> BrainReviewAction
promptOwner :: Agency -> PromptOwner
reviewHistory :: Text -> Integer -> [AssessmentSummary] -> [AssessmentSummary]
comparableExecution :: ExecutionEvidence -> Bool
groundedBrainStat :: BrainStat -> Bool
groundedPeriodic :: PeriodicAssessment -> Bool
periodicDue :: TimestampMs -> TimestampMs -> Bool -> Bool

-- IO
jsonIO :: FromJSON a => L.ByteString -> IO a
optionalFile :: FromJSON b => FilePath -> b -> IO b
atomic :: FilePath -> L.ByteString -> IO ()
fresh :: IO Text
millis :: IO Integer
invoke :: (FilePath, [String]) -> Text -> J -> IO Value
invokeAt :: Maybe FilePath -> Command -> Text -> J -> IO J
verify :: (FilePath, [String]) -> IO ()
compile :: [Char] -> FilePath -> IO String
asCommand :: [Char] -> FilePath -> IO (String, [a])
withScratch :: (FilePath -> IO b) -> IO b
brain :: Runtime -> Text -> Fields -> IO J
allocateAgency :: Runtime -> Agency -> IO (Maybe SlotId)
releaseAgency :: Runtime -> SlotId -> IO ()
withAgency :: Runtime -> Agency -> IO a -> IO a
loadBrain :: BrainPath -> IO BrainStartup
initializeBrain :: BrainPath -> BrainSource -> IO BrainStartup
replay :: [Char] -> IO ()
loadStore :: [Char] -> IO Store
persist :: FilePath -> Store -> Store -> IO ()
transaction :: Runtime -> (Store -> IO (Store, b)) -> IO b
signal :: Runtime -> IO ()
route :: Runtime -> Store -> Call -> IO (Text, Route, J)
llmharness :: Runtime -> Text -> Maybe Text -> Text -> (Text -> Text -> IO ()) -> IO Text
reject :: Status -> Text -> IO a
requireCall :: Store -> Text -> IO Call
notify :: Runtime -> Text -> Text -> Text -> Text -> IO ()
decodeWorker :: Text -> IO J
appSource :: Runtime -> Value -> IO J
turn :: ToJSON v => Runtime -> Call -> Route -> v -> IO J
track :: [Char] -> String -> IO ()
stage :: Runtime -> J -> IO (Fields,IO [J])
remember :: (ToJSON v1, ToJSON v2, ToJSON v3) => Runtime -> v1 -> Call -> v2 -> v3 -> IO J
provenance :: Runtime -> Call -> IO J
finish :: Runtime -> Call -> Either E.SomeException J -> IO ()
launch :: ToJSON v => Runtime -> (Call,Route,v,Maybe SlotId) -> IO ()
pump :: Runtime -> IO b
admit :: Runtime -> Text -> Text -> Text -> IO (Maybe Call)
dispatch :: Runtime -> Call -> IO W.Response
slotSnapshot :: Runtime -> IO J
api :: Text -> Runtime -> W.Request -> IO W.Response
readSettings :: FilePath -> IO [((Text, Text), Value)]
harnessFile :: [Char] -> IO (Maybe Text,FilePath)
harnessName :: [Char] -> IO (Maybe Text)
installHarnesses :: [Char] -> IO ()
connectSettings :: [Char] -> IO [((Text, Text), Value)]
loadRoles :: Runtime -> FilePath -> J -> IO J
managedPrompts :: Runtime -> IO J
rolePrompts :: Runtime -> IO J
installPrompts :: [Char] -> IO ()
workerProtocol :: Runtime -> Text -> IO Text
judgeGuide :: Runtime -> IO J
serve :: FilePath -> Maybe Warp.Port -> IO ()
main :: IO ()
configNumber :: Runtime -> Text -> Text -> IO Integer
readJsonLines :: FilePath -> IO [J]
reviewConfig :: Runtime -> IO ReviewConfig
appendBrainStat :: Runtime -> BrainStatRecord -> IO ()
collectJudgePacket :: Runtime -> ReviewConfig -> ReviewCursor -> IO JudgePacket
judge :: Runtime -> JudgeInput -> IO (Text,J)
reviewCandidate :: Runtime -> Call -> J -> IO ()
queuePeriodicJudge :: Runtime -> TimestampMs -> IO ()
readAppHooks :: HooksPath -> IO AppHooks
readEvents :: Runtime -> IO [J]
writeEvents :: Runtime -> [J] -> IO ()
leaseEnd :: Runtime -> Integer -> IO Integer
claimEvent :: Runtime -> TimestampMs -> EventId -> IO (Maybe TriggerEvent)
mutateEvent :: Runtime -> EventId -> AttemptId -> (J -> IO J) -> IO Bool
renewEventLease :: Runtime -> TimestampMs -> EventId -> AttemptId -> IO Bool
finishEvent :: Runtime -> TimestampMs -> EventId -> AttemptId -> Reaction -> IO Bool
failEvent :: Runtime -> J -> Text -> IO ()
recoverExpiredEvents :: Runtime -> TimestampMs -> IO ()
collectPulseEvents :: Runtime -> TimestampMs -> IO [TriggerEvent]
classifyEvent :: Runtime -> TriggerEvent -> Store -> IO Reaction
processEvent :: Runtime -> TriggerEvent -> IO ()
pulseOnce :: Runtime -> IO Int
recordPeriodicReview :: Runtime -> PeriodicAssessment -> IO ()
recoverStats :: FilePath -> IO ()

-- Internal mutation logging declarations in sapi4agent.hs.
newtype MutationByteLimit = MutationByteLimit Int
data MutationConfig = MutationConfig { mutationRoot :: FilePath, mutationMaxBytes :: MutationByteLimit }
data MutationError = InvalidJson | TooLarge | Forbidden | CorruptJournal | CorruptLog | IoFailure deriving (Eq, Show)
data MutationPriorValue = MutationPriorValue { mutationPresent :: Bool, mutationValue :: Value } deriving (Eq, Show)
data MutationRecord = MutationRecord { mutationSequenceNumber :: Integer, mutationTransactionId :: String, mutationTimestampMs :: Integer, mutationFileName :: FilePath, mutationBefore :: MutationPriorValue, mutationReplacement :: Maybe Value } deriving (Eq, Show)
data MutationPending = MutationPending { mutationOffset :: Integer, mutationRecord :: MutationRecord, mutationTargetBytes :: Maybe L.ByteString }
data MutationConstants = MutationConstants { mutationTrackedFiles :: [FilePath], mutationLogName :: FilePath, mutationJournalName :: FilePath, mutationLockName :: FilePath, mutationDefaultMaxBytes :: Int }
mutationConstants :: MutationConstants
parseMutationConfig :: FilePath -> String -> Either MutationError MutationConfig
encodeRecord :: MutationRecord -> L.ByteString
decodeRecord :: L.ByteString -> Either MutationError MutationRecord
mutationDesired :: Maybe Value -> MutationPriorValue
mutationLimitOf :: MutationConfig -> Int
mutationCheck :: L.ByteString -> MutationConfig -> Either MutationError Value
mutationLine :: MutationRecord -> L.ByteString
commitFile :: MutationConfig -> FilePath -> L.ByteString -> IO (Either MutationError ())
deleteFile :: MutationConfig -> FilePath -> IO (Either MutationError ())
mutationMutate :: MutationConfig -> FilePath -> Maybe L.ByteString -> Maybe Value -> IO ()
mutationApplyLocked :: MutationConfig -> FilePath -> Maybe L.ByteString -> Maybe Value -> IO ()
recover :: MutationConfig -> IO (Either MutationError ())
mutationGuarded :: IO a -> IO (Either MutationError a)
mutationSafe :: FilePath -> IO ()
mutationLocked :: MutationConfig -> IO a -> IO a
mutationBounded :: FilePath -> Int -> IO L.ByteString
mutationPrior :: MutationConfig -> FilePath -> IO MutationPriorValue
mutationAtomic :: FilePath -> L.ByteString -> IO ()
mutationScan :: MutationConfig -> Maybe Integer -> IO (Integer, Integer)
mutationRecoverLocked :: MutationConfig -> IO ()
mutationConfig :: FilePath -> MutationConfig
writeMutable :: FilePath -> L.ByteString -> IO ()
removeMutable :: FilePath -> IO ()
recoverMutations :: FilePath -> IO ()
recoverMutationsIfPending :: FilePath -> IO ()
