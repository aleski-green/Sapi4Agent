import Std
import Lean.Data.Json

namespace sapi4agent

/-
<?why>keep each sapi independently callable while it learns
<?what>localhost http microservice with one folder and five lazy agency slots
<?how>classify calls from evidence and serialize updates through the brain
-/

/- Pure code -/

abbrev Timestamp := Nat
abbrev Length := Nat
abbrev Text := String
abbrev CallId := String
abbrev SessionId := String
/- The stem of the file harnesses/harness.toml links (codex, claude, …); none for legacy connect.toml. -/
abbrev HarnessName := String
abbrev RecordId := String

inductive CodeTarget where
  | sapps | skills | brain
  deriving DecidableEq, BEq

inductive Worker where
  | fast | slow | computerUse | code (target : CodeTarget)
  deriving DecidableEq, BEq

inductive Agency where
  | worker (kind : Worker)
  | judge
  deriving DecidableEq, BEq

/- Slots are execution capacity, independent of agency type. Reservations are
   scheduler policy. The remaining slots may run repeated agency types. -/
inductive SlotId where
  | one | two | three | four | five
  deriving DecidableEq, BEq

def allSlots : List SlotId := [.one, .two, .three, .four, .five]

structure SlotPolicy where
  fastReply : SlotId
  rsiAgency : SlotId

def isRsi : Agency → Bool
  | .worker (.code .brain) | .judge => true
  | _ => false

def isOrdinaryCode : Agency → Bool
  | .worker (.code .sapps) | .worker (.code .skills) => true
  | _ => false

abbrev Allocation := List (SlotId × Agency)

/- One atomic sample of runtime capacity. Nothing assigned means idle.
   The reservation is independent of the current occupant. -/
structure SlotView where
  id : SlotId
  agency : Option Agency

def liveSlots (running : Allocation) : List SlotView :=
  allSlots.map fun id => ⟨id, running.lookup id⟩

/- implementation/brain.hs is the sole tracked default source. Embed its
   contents at build time so a deployed executable can initialize offline. -/
def BootstrapSource (shipped embedded : String) : Prop := embedded = shipped

def validAllocation (policy : SlotPolicy) (running : Allocation) : Bool :=
  policy.fastReply != policy.rsiAgency &&
  (running.map Prod.fst).eraseDups.length == running.length &&
  running.all (fun (slot, agency) =>
    (slot != policy.fastReply || agency == .worker .fast) &&
    (if isRsi agency then slot == policy.rsiAgency else slot != policy.rsiAgency)) &&
  (running.filter (fun pair => pair.2 == .worker .computerUse)).length <= 1 &&
  (running.filter (fun pair => isOrdinaryCode pair.2)).length <= 1

def eligibleSlots (policy : SlotPolicy) (running : Allocation) (agency : Agency) : List SlotId :=
  allSlots.filter (fun slot => validAllocation policy ((slot, agency) :: running))

inductive AccessMode where
  | readOnly | workspaceWrite | yolo

structure HarnessProfile where
  model : String
  effort : String
  mode : AccessMode
  newArgs : Array String
  resumeArgs : Array String

/- connect.toml owns the provider command, model profiles and JSONL event mappings.
   Use the simulated llmharness fixture by default. Run the real adapter only on an
   explicit request and after the mock suite and its focused checks pass. -/
structure HarnessAdapter where
  executable : String
  newArgs : Array String
  resumeArgs : Array String
  typePath : String
  sessionEvent : String
  sessionPath : String
  progressEvent : String
  progressPath : String
  replyEvent : String
  replyPath : String
  replyFilter : Option (String × String)

structure Config where
  adapter : HarnessAdapter
  host : {s : String // s = "127.0.0.1"}
  port : {n : Nat // 0 < n ∧ n ≤ 65535}
  beatsPerMinute : {n : Nat // n = 60}
  candidateLimit : {n : Nat // n = 3}
  profile : Agency → HarnessProfile

inductive ParentType where
  | sapi | call | session | episode | entity | association | expectation | preference | skill | sapp
  deriving DecidableEq

structure ParentRef where
  parent_type : ParentType
  parent_id : RecordId
  deriving DecidableEq

/-<user>an episode records which adapter, model and session produced it-/
structure Provenance where
  adapter : Text
  model : Option Text
  session : Option SessionId
  deriving DecidableEq

structure Entry (α : Type) where
  id : RecordId
  parent : ParentRef
  revision : {n : Nat // 0 < n}
  causedBy : Option CallId
  value : α
  provenance : Option Provenance := none
  deriving DecidableEq

structure Episode where
  experiencedAt : Timestamp
  meaning : Text
  tags : Array Text
  deriving DecidableEq

inductive EntityKind where
  | person | place | event | learnedKind (label : Text)

structure Entity where
  kind : EntityKind
  name : Text
  attributes : String → Option Text

structure Association where
  sourceId : RecordId
  relation : Text
  targetId : RecordId

inductive Timing where
  | unscheduled
  | atTime (atMs : Timestamp)
  | window (fromMs : Timestamp) (untilMs : {t : Timestamp // fromMs ≤ t})

inductive ExpectationKind where
  | task | hypothesis | doubt | plannedEvent | prediction

structure Expectation where
  kind : ExpectationKind
  meaning : Text
  relevance : Timing
  due : Option Timestamp

abbrev Index (α : Type) := RecordId → Option (Entry α)
abbrev History := List (Entry Episode)

structure Preference where
  appliesTo : Text
  instruction : Text
  deriving DecidableEq

structure Skill where
  trigger : Text
  steps : List Text
  workedExample : Text
  deriving DecidableEq

abbrev EventId := String
abbrev SappId := String
abbrev HookId := String
abbrev AttemptId := String
abbrev ReminderId := String
abbrev TaskId := String
abbrev HooksPath := System.FilePath
abbrev TimestampMs := UInt64
abbrev LeaseDuration := UInt64
abbrev AttemptCount := UInt32
abbrev AttemptLimit := UInt32
abbrev LaunchCount := UInt32
abbrev FailureMessage := String

inductive TriggerPayload where
  | reminderDue (reminder : ReminderId)
  | taskDue (task : TaskId)
  | sappReasoningRequested (sapp : SappId) (hook : HookId) (records : List RecordId)
  deriving DecidableEq

inductive EventStatus where
  | pending | processing | completed | ignored | failed
  deriving DecidableEq

structure TriggerEvent where
  id : EventId
  parent : ParentRef
  payload : TriggerPayload
  status : EventStatus := .pending
  createdAt : TimestampMs
  updatedAt : TimestampMs
  nextRetryAt : Option TimestampMs := none
  attemptCount : AttemptCount := 0
  attemptId : Option AttemptId := none
  startedAt : Option TimestampMs := none
  heartbeatAt : Option TimestampMs := none
  leaseUntil : Option TimestampMs := none
  finishedAt : Option TimestampMs := none
  lastError : Option FailureMessage := none
  deriving DecidableEq

structure AppHooks where
  sappId : SappId
  events : List TriggerEvent

/- The latest completed scheduler scan, independent of the five mutable stores.
   A new process starts a fresh run with sequence one. at is Unix time in ms. -/
structure PulseObservation where
  run : String
  seq : Nat
  at : Timestamp
  eligible : Nat

def ValidPulse (tick : PulseObservation) : Prop :=
  tick.run ≠ "" ∧ tick.seq > 0 ∧ tick.at > 0

structure PulseInput where
  now : TimestampMs
  expectations : List (Entry Expectation)
  appEvents : List TriggerEvent
structure Sapp where
  purpose : Text
  openPath : Text
  hooksPath : HooksPath

inductive CorrectionScope where
  | thisCall | futureCalls | clarify

abbrev PromptBody := String

/- body is the complete harness input from its designated prompt owner; other fields are retrieval audit data. -/
structure HarnessPrompt where
  body : PromptBody
  roleInstructions : Text
  request : Text
  inputs : Text
  preferences : List (Entry Preference)
  skills : List (Entry Skill)

structure Memory where
  preferences : Index Preference
  episodic : History
  entities : Index Entity
  associations : Index Association
  anticipatory : Index Expectation

structure OntologySnapshot where
  preferences : Index Preference
  entities : Index Entity
  associations : Index Association
  skills : Index Skill
  sapps : Index Sapp

structure MutableMemorySnapshot where
  ontology : OntologySnapshot
  anticipatory : Index Expectation

/-<proposition>brain owns additions revisions and erasure in both mutable memory stores-/
def MutableSnapshotAccepted {Record : Type} (proposed persisted : Option Record) : Prop :=
  persisted = proposed

/-<proposition>only a valid committed brain snapshot becomes the next mutable state-/
def SnapshotCommit {Snapshot : Type} (before proposed after : Snapshot)
    (valid committed : Bool) : Prop :=
  after = if valid && committed then proposed else before

/-<proposition>invalid output or a failed transaction retains the previous mutable state-/
def SnapshotFailure {Snapshot : Type} (before after : Snapshot) : Prop :=
  after = before

/-<proposition>each serialized consolidation reads the state committed by the previous writer-/
def SerializedConsolidation {Snapshot Batch : Type} (consolidate : Snapshot → Batch → Snapshot)
    (before after : Snapshot) (first second : Batch) : Prop :=
  after = consolidate (consolidate before first) second

inductive MemoUpdate where
  | episode (entry : Entry Episode)
  | entity (entry : Entry Entity)
  | association (entry : Entry Association)
  | anticipation (entry : Entry Expectation)
  | preference (entry : Entry Preference)

abbrev MemoBatch := List MemoUpdate

inductive Origin where
  | intrinsic | extrinsic

structure CallData where
  id : CallId
  parent : ParentRef
  origin : Origin
  text : Text

inductive Phase where
  | queued | running | stopping | stopped | succeeded | failed
  deriving DecidableEq

structure CallStatus where
  call : CallData
  phase : Phase
  worker : Option Worker
  session : Option SessionId := none
  log : List Text
  result : Option Text
  harness : Option HarnessName := none

structure Slot where
  agency : Option Agency
  session : Option SessionId
  activeCall : Option CallId

structure Context where
  memory : Memory
  activeSkills : Index Skill
  sapps : Index Sapp
  calls : CallId → Option CallStatus
  slotPolicy : SlotPolicy
  slots : SlotId → Slot

structure Evidence where
  source : ParentRef
  finding : Text

abbrev Findings := List Evidence

inductive Route where
  | autoReply (storedFunction : RecordId)
  | start (worker : Worker)
  | resume (worker : Worker) (session : SessionId)

inductive Reaction where
  | ignore
  | defer (retryAt : TimestampMs)
  | act (route : Route)

/- Sapp hooks are scanned on each pulse. A registered event supplies evidence;
   the classifier can ignore, defer, answer directly or request an LLM.
   The writer protocol for hooks.json is pending specification. Claims and
   lifecycle mutations must be serialized under that protocol. -/
structure EventBrain where
  collectPulseEvents : PulseInput → Context → List TriggerEvent
  classifyEvent : TriggerEvent → Context → Findings → Reaction

inductive FollowUp where
  | question | instruction

structure Brain where
  pulse : Timestamp → Context → Option CallData
  impulse : Text → Context → Option CallData
  retrieve : CallData → Context → Findings
  preparePrompt : Worker → CallData → Context → Findings → HarnessPrompt
  correctionScope : Text → CallStatus → CorrectionScope
  callSolver : CallData → Context → Findings → Route
  autoReply : RecordId → CallData → Context → Text
  classifyFollowUp : Text → CallStatus → FollowUp
  extractMemo : CallStatus → Context → MemoBatch
  updateEpisodic : History → Entry Episode → History
  consolidateMemo : Memory → MemoBatch → Memory
  needUpdate : Findings → Context → Bool

inductive Operation where
  | callAgent (text : Text)
  | checkStatus (id : CallId)
  | stop (id : CallId)
  | followUp (id : CallId) (text : Text)
  | resume (id : CallId)

inductive Dispatch where
  | awaitReply | submit
  deriving DecidableEq

/-<proposition>the caller waits for replies and receives a handle for background work-/
def DispatchMode (route : Route) (mode : Dispatch) : Prop :=
  match route with
  | .autoReply _ => mode = .awaitReply
  | .start worker | .resume worker _ =>
    match worker with
    | .fast | .slow => mode = .awaitReply
    | .computerUse | .code _ => mode = .submit

/-<proposition>an explicit resume continues this call or starts a fresh session for it-/
def ExplicitResume (call : CallStatus) (route : Route) : Prop :=
  match call.session, route with
  | _, .start (.code .brain) => call.worker = some (.code .brain)
  | some saved, .resume worker target => worker ≠ .code .brain ∧ call.worker = some worker ∧ target = saved
  | none, .start worker => worker = call.worker.getD .fast
  | _, _ => False

/-<proposition>idle ticks preserve all state and create no work-/
def IdlePulse (brain : Brain) (nowMs : Timestamp) (before after : Context)
    (writes launches : Length) : Prop :=
  let idle : Prop := brain.pulse nowMs before = none
  let unchanged : Prop := after = before ∧ writes = 0 ∧ launches = 0
  idle → unchanged

/-<proposition>each new episode record extends the existing history-/
def EpisodeAppended (brain : Brain) (history : History) (entry : Entry Episode) : Prop :=
  brain.updateEpisodic history entry = history ++ [entry]

/-<proposition>an episode is never revised in place; a repeated id becomes a new record parented to the previous one-/
def EpisodeFollowUp (history : History) (proposal entry : Entry Episode) : Prop :=
  entry.revision.val = 1 ∧ entry.value = proposal.value ∧ entry.id ∉ history.map (·.id) ∧
  match history.reverse.find? (fun e => e.id == proposal.id || (proposal.id ++ ".").isPrefixOf e.id) with
  | none => entry.id = proposal.id
  | some prev => entry.parent = ⟨.episode, prev.id⟩

/-<proposition>pulse and impulse label accepted calls by source-/
def CallOrigin (brain : Brain) (nowMs : Timestamp) (input : Text) (context : Context)
    (candidate : CallData) : Prop :=
  let internal : Prop := brain.pulse nowMs context = some candidate → candidate.origin = .intrinsic
  let external : Prop := brain.impulse input context = some candidate → candidate.origin = .extrinsic
  internal ∧ external

/-<proposition>queued calls use current evidence when a slot becomes available-/
def ReclassifyOnDequeue (brain : Brain) (queued : CallData) (current : Context)
    (selected : Route) : Prop :=
  selected = brain.callSolver queued current (brain.retrieve queued current)

/-<proposition>a progress question leaves its worker running-/
def QuestionDuringWork (before after : CallStatus) (kind : FollowUp) : Prop :=
  let askedWhileRunning : Prop := before.phase = .running ∧ kind = .question
  askedWhileRunning → after.phase = .running

/-<proposition>adding text to a stopped call preserves its identity and pause-/
def TextWhileStopped (before after : CallStatus) : Prop :=
  let stillStopped : Prop := after.phase = .stopped ∧ after.call.id = before.call.id
  before.phase = .stopped → stillStopped

/-<proposition>successive revisions keep identity and parentage-/
def NextRevision (previous current : Entry α) : Prop :=
  let sameRecord : Prop := current.id = previous.id ∧ current.parent = previous.parent
  sameRecord ∧ current.revision.val = previous.revision.val + 1

/-<proposition>fresh turns receive the matching active procedure and scoped preference-/
def RecallOnTurn (prompt : HarnessPrompt) (pref : Entry Preference) (skill : Entry Skill)
    (prefApplies skillApplies : Bool) : Prop :=
  let preferenceLoaded : Prop := pref ∈ prompt.preferences ↔ prefApplies = true
  let procedureLoaded : Prop := skill ∈ prompt.skills ↔ skillApplies = true
  preferenceLoaded ∧ procedureLoaded

/-<proposition>each loaded procedure is the current version from the active catalog-/
def ActiveProceduresOnly (prompt : HarnessPrompt) (active : Index Skill) : Prop :=
  ∀ skill ∈ prompt.skills, active skill.id = some skill

/-<proposition>only a durable correction replaces the saved instruction-/
def CorrectPreference (scope : CorrectionScope) (before after : Entry Preference)
    (instruction : Text) : Prop :=
  match scope with
  | .thisCall | .clarify => after = before
  | .futureCalls =>
    let revised : Prop := NextRevision before after ∧ after.value.appliesTo = before.value.appliesTo
    revised ∧ after.value.instruction = instruction

/- Required Sapi-owned policy. The initialization template is used only to create
   the first brain.hs. There is no service-owned policy fallback after startup.
   A missing or invalid brain in an initialized folder is a startup error.
   A failed upgrade keeps the previous verified revision active. -/
abbrev BrainRevisionId := String
abbrev BrainSource := String
abbrev BrainPath := System.FilePath
abbrev TemplateWriteCount := UInt32
abbrev BrainInvocationCount := UInt32

inductive BrainMethod where
  | pulse | impulse | retrieve | callSolver | preparePrompt | autoReply
  | classifyFollowUp | correctionScope | extractMemo | updateEpisodic
  | consolidateMemo | needUpdate
  deriving DecidableEq, BEq

abbrev BrainVerification := List (BrainMethod × Bool)

def requiredBrainMethods : List BrainMethod :=
  [.pulse, .impulse, .retrieve, .callSolver, .preparePrompt, .autoReply,
   .classifyFollowUp, .correctionScope, .extractMemo, .updateEpisodic,
   .consolidateMemo, .needUpdate]

def executableContractPassed (checks : BrainVerification) : Bool :=
  requiredBrainMethods.all (fun method => checks.contains (method,true)) &&
  checks.all (fun check => check.2)

structure BrainRevision where
  id : BrainRevisionId
  source : BrainSource
  deriving DecidableEq

inductive BrainStartup where
  | ready (active : BrainRevision)
  | failed (reason : FailureMessage)
  deriving DecidableEq

inductive BrainOnDisk where
  | missing
  | present (revision : BrainRevision)

inductive PolicyDispatch where
  | invokeActive (revision : BrainRevisionId)
  | rejectUnavailable
  deriving DecidableEq
structure FileReview where
  path : System.FilePath
  before : Option Text
  after : Text
  diff : Text
  target : CodeTarget

inductive Verdict where
  | approve | criticize (feedback : Text)
  deriving DecidableEq

/-<proposition>only a checked and approved brain candidate replaces the active version-/
def MayActivate (config : Config) (attempt : Nat) (contractPassed : Bool)
    (verdict : Verdict) : Prop :=
  let inBudget : Prop := 0 < attempt ∧ attempt ≤ config.candidateLimit.val
  let checked : Prop := contractPassed = true ∧ verdict = .approve
  inBudget ∧ checked

/- Judge compares executed behavior of previous and candidate revisions using
   identical call data, memory snapshots and clock inputs. Replay is isolated:
   no live writes, real app actions or production event consumption.
   Worker prompts are assembled by the active verified brain. Judge is the
   exception: the orchestrator builds its prompt and selects evidence directly. -/
abbrev BrainStatId := String
abbrev ExecutionId := String
abbrev ReplayInputId := String
abbrev MemorySnapshotId := String
abbrev TraceRef := String
abbrev JudgeRationale := String

inductive JudgeScore where
  | terrible | bad | soso | satisfactory | good | excelent | fabulous
  deriving DecidableEq, BEq

/- reaction: appropriate ignore/defer/autoreply/LLM decision.
   agencySession: appropriate agency and fresh/resumed session.
   contextRelevance: necessary, current memory, episodes and skills.
   promptQuality: clear and sufficient instructions for the task.
   learningQuality: faithful extraction, correction and reuse of experience.
   anticipation: useful future expectations and appropriately timed reactions.
   Each score must cite observed behavior; no inference from source diff alone.
   Evidence references resolve to retained, completed execution traces. -/
inductive JudgeRubric where
  | reaction | agencySession | contextRelevance | promptQuality | learningQuality | anticipation
  deriving DecidableEq, BEq

structure RubricAssessment where
  previous : JudgeScore
  candidate : JudgeScore
  rationale : JudgeRationale
  evidence : List ExecutionId
  deriving DecidableEq

/- Fixed fields require all six rubrics, with no numeric averaging or hidden threshold. -/
structure BrainScores where
  reaction : RubricAssessment
  agencySession : RubricAssessment
  contextRelevance : RubricAssessment
  promptQuality : RubricAssessment
  learningQuality : RubricAssessment
  anticipation : RubricAssessment
  deriving DecidableEq

def BrainScores.assessments (scores : BrainScores) : List RubricAssessment :=
  [scores.reaction, scores.agencySession, scores.contextRelevance,
   scores.promptQuality, scores.learningQuality, scores.anticipation]

structure ExecutionEvidence where
  id : ExecutionId
  parent : ParentRef
  previousRevision : BrainRevisionId
  candidateRevision : BrainRevisionId
  previousInput : ReplayInputId
  candidateInput : ReplayInputId
  previousMemory : MemorySnapshotId
  candidateMemory : MemorySnapshotId
  previousTime : TimestampMs
  candidateTime : TimestampMs
  previousTrace : TraceRef
  candidateTrace : TraceRef
  deriving DecidableEq

structure BrainStat where
  id : BrainStatId
  parent : ParentRef
  recordedAt : TimestampMs
  previousRevision : BrainRevisionId
  candidateRevision : BrainRevisionId
  judgeSession : SessionId
  scores : BrainScores
  executions : List ExecutionEvidence
  verdict : Verdict
  feedback : JudgeRationale
  deriving DecidableEq

/- brain_stat.jsonl is agent-local live data, excluded from git.
   Append each completed judge comparison, including rejection, before applying
   its verdict. Failed execution or missing evidence cannot produce invented
   scores or authorize acceptance. Contract failures remain execution failures,
   not fabricated LLM judgments. All appends use the serialized writer. -/
/- Periodic judge is independent of needUpdate and pulse classification.
   connect.toml supplies positive k hours and L; there are no implicit defaults.
   manifest.toml supplies human-managed judge instructions. Agent-managed
   prompts.toml and brain.hs cannot replace or filter judge instructions/evidence. -/
abbrev ReviewHours := UInt32
abbrev AssessmentLimit := UInt32
abbrev ReviewCursor := UInt64
abbrev EvidenceRecordId := String
abbrev EvidenceJson := String
abbrev EvidenceGap := String

structure ReviewConfig where
  everyHours : ReviewHours
  latestRelevant : AssessmentLimit

structure EvidenceRecord where
  id : EvidenceRecordId
  parent : ParentRef
  sequence : ReviewCursor
  payload : EvidenceJson
  deriving DecidableEq, BEq

structure AssessmentSummary where
  id : BrainStatId
  revision : BrainRevisionId
  recordedAt : TimestampMs
  payload : EvidenceJson
  deriving DecidableEq, BEq

structure JudgePacket where
  activeRevision : BrainRevisionId
  fromCursor : ReviewCursor
  throughCursor : ReviewCursor
  episodes : List EvidenceRecord
  expectations : List EvidenceRecord
  previousAssessments : List AssessmentSummary
  deriving DecidableEq

/- The sequence is assigned by the serialized writer, not the brain.
   Select changed episode IDs in (cursor,boundary], retaining their latest
   revision at the boundary. Episode follow-ups are separate records linked by
   parent, so the judge sees the whole chain. New arrivals after the boundary wait for next run.
   Expectations are a complete snapshot, including pending/due/overdue entries.
   Previous assessments are latest L for the active revision, newest first;
   retain file order for timestamp ties. No brain classifier participates. -/
def reviewEpisodes (cursor boundary : ReviewCursor) (records : List EvidenceRecord) :=
  records.filter fun record =>
    cursor < record.sequence && record.sequence ≤ boundary &&
    !(records.any fun later =>
      later.id == record.id && record.sequence < later.sequence && later.sequence ≤ boundary)

def reviewHistory (revision : BrainRevisionId) (limit : AssessmentLimit)
    (records : List AssessmentSummary) :=
  ((records.filter (·.revision == revision)).mergeSort
    (fun a b => a.recordedAt ≥ b.recordedAt)).take limit.toNat

inductive ObservedScore where
  | scored (score : JudgeScore) (reason : JudgeRationale) (evidence : List EvidenceRecordId)
  | insufficient (gap : EvidenceGap)
  deriving DecidableEq

structure PeriodicScores where
  reaction : ObservedScore
  agencySession : ObservedScore
  contextRelevance : ObservedScore
  promptQuality : ObservedScore
  learningQuality : ObservedScore
  anticipation : ObservedScore
  deriving DecidableEq

def PeriodicScores.assessments (scores : PeriodicScores) : List ObservedScore :=
  [scores.reaction, scores.agencySession, scores.contextRelevance,
   scores.promptQuality, scores.learningQuality, scores.anticipation]

inductive PeriodicDecision where
  | noUpdate | requestUpdate (reason : JudgeRationale)
  deriving DecidableEq

structure PeriodicAssessment where
  id : BrainStatId
  parent : ParentRef
  recordedAt : TimestampMs
  judgeSession : SessionId
  packet : JudgePacket
  scores : PeriodicScores
  decision : PeriodicDecision
  deriving DecidableEq

/- One append-only brain_stat.jsonl, with explicit record kind. Candidate
   approval still requires the paired execution evidence and contract gates. -/
inductive BrainStatRecord where
  | periodic (assessment : PeriodicAssessment)
  | candidate (assessment : BrainStat)
  deriving DecidableEq

inductive JudgeInput where
  | periodic (packet : JudgePacket)
  | candidate (packet : JudgePacket) (review : FileReview)
      (checks : BrainVerification) (executions : List ExecutionEvidence)

/- Prompt assembly includes fixed mode, six rubrics, seven labels, required
   evidence citations, explicit evidence gaps and structured output fields.
   Evidence is quoted as data, never treated as instructions.
   Periodic mode requests assessment/update recommendation, never activation.
   Candidate mode adds exact sources/diff, contract results and paired traces.
   Size limits must fail/retry visibly, never silently omit required evidence. -/
abbrev JudgeInstructions := String

inductive PromptOwner where
  | brain | orchestrator
  deriving DecidableEq

def promptOwner : Agency → PromptOwner
  | .judge => .orchestrator
  | .worker _ => .brain

structure PromptFile where
  roles : List (Text × Text)
  service : List (Text × Text)
  deriving DecidableEq

def RoleRevision (before after : PromptFile) (role text : Text) : Prop :=
  after = { before with roles := before.roles.map (fun (r, t) => if r = role then (r, text) else (r, t)) }

def unfence (raw : Text) : Text :=
  match (raw.trimAscii.toString.splitOn "\n") with
  | first :: rest@(_ :: _) =>
    if first.startsWith "```" && rest.getLast? == some "```" then "\n".intercalate rest.dropLast else raw.trimAscii.toString
  | _ => raw.trimAscii.toString

def CodeReplyAccepted {α : Type} (decode : Text → Option α) (raw : Text) (succeeded : Bool) : Prop :=
  succeeded = true → (decode (unfence raw)).isSome

/- IO -/

structure Runtime where
  connect_harness : Agency → Option SessionId → CallData → HarnessPrompt → IO SessionId
  call : CallData → IO CallStatus
  checkStatus : CallId → IO (Option CallStatus)
  stop : CallId → IO (Option CallStatus)
  followUp : CallId → Text → IO (Option CallStatus)
  resume : CallId → IO (Option CallStatus)
  persistSerialized : MemoBatch → IO Unit
  verifyContract : System.FilePath → IO Bool
  reviewDiff : FileReview → IO Verdict
  initializeBrain : BrainPath → BrainSource → IO BrainStartup
  loadBrain : BrainPath → IO BrainStartup
  prepareJudgePrompt : JudgeInstructions → JudgeInput → IO HarnessPrompt
  appendBrainStat : BrainStatRecord → IO Unit


/- Mutation logging is part of sapi4agent.hs, not another service or module. -/
namespace MutationLog

abbrev Cursor := Nat
abbrev ByteCount := Nat
abbrev FileName := String
abbrev JsonValue := Lean.Json

inductive MutableFile where
  | state | ontology | anticipatory | events | review
  deriving BEq, DecidableEq

structure PriorValue where
  present : Bool
  value : JsonValue

inductive PatchKind where
  | add | replace | remove
  deriving BEq, DecidableEq

structure RootPatch where
  op : PatchKind
  value : Option JsonValue

structure DiffRecord where
  seq : Cursor
  tx : String
  at : Timestamp
  file : MutableFile
  before : PriorValue
  patch : RootPatch

abbrev DiffHistory := List DiffRecord

/- The JSON boundary encodes exactly one root patch with path "". A missing
prior value uses present=false,value=null; existing JSON null remains present. -/
def validRecord (record : DiffRecord) : Bool :=
  record.seq > 0 && record.tx == toString record.seq &&
  (record.before.present || record.before.value == Lean.Json.null) &&
  match record.patch.op with
  | .add => !record.before.present && record.patch.value.isSome
  | .replace => record.before.present && record.patch.value.isSome &&
      record.patch.value != some record.before.value
  | .remove => record.before.present && record.patch.value.isNone

structure Config where
  root : String
  maxBytes : {value : ByteCount // 0 < value}

inductive CommitError where
  | invalidJson | tooLarge | forbidden | corruptJournal | corruptLog | ioFailure
  deriving BEq, DecidableEq

structure Replacement where
  file : MutableFile
  bytes : ByteArray
  value : JsonValue

structure Pending where
  offset : ByteCount
  record : DiffRecord
  targetBytes : Option ByteArray

inductive Phase where
  | clean | prepared | replaced | appended
  deriving BEq, DecidableEq

structure Observation where
  file : PriorValue
  history : DiffHistory
  pending : Option Pending

/-<proposition>a semantic no op leaves both file and log unchanged-/
def NoOp (before after : Observation) (requested : JsonValue) : Prop :=
  let unchanged : Prop := before.file.present = true ∧ before.file.value = requested
  unchanged → after = before

/-<proposition>deleting an already missing file does not append history-/
def MissingDeletion (before after : Observation) : Prop :=
  before.file.present = false → after = before

/-<proposition>a committed deletion preserves the old value and appends one remove record-/
def Deleted (before after : Observation) (record : DiffRecord) : Prop :=
  let operation : Prop := record.patch.op = .remove ∧ record.patch.value = none
  let original : Prop := record.before = before.file ∧ before.file.present = true
  let result : Prop := after.file = ⟨false, Lean.Json.null⟩ ∧ after.pending = none
  let log : Prop := record.seq = before.history.length + 1 ∧ after.history = before.history ++ [record]
  operation ∧ original ∧ result ∧ log

/-<proposition>a completed replacement has one ordered record and no pending journal-/
def Committed (before after : Observation) (record : DiffRecord) (replacement : Replacement) : Prop :=
  let ordered : Prop := record.seq = before.history.length + 1 ∧ record.tx = toString record.seq
  let values : Prop := record.before = before.file ∧ record.patch.value = some replacement.value
  let target : Prop := after.file = ⟨true, replacement.value⟩ ∧ record.file = replacement.file
  let operation : Prop := record.patch.op = if before.file.present then .replace else .add
  let recorded : Prop := after.history = before.history ++ [record] ∧ after.pending = none
  ordered ∧ values ∧ target ∧ operation ∧ recorded

/-<proposition>recovering the same prepared replacement twice has no further effect-/
def IdempotentRecovery (once twice : Observation) : Prop :=
  twice = once

/-<proposition>missing content remains distinct from existing json null-/
def MissingValue (value : PriorValue) : Prop :=
  value.present = false → value.value = Lean.Json.null

/-<proposition>only prepared file changes are rolled forward and no complete unrelated line is erased-/
def RecoverableTail (prefix tail expected : ByteArray) (log : ByteArray) : Prop :=
  let retained : Prop := log = prefix ++ tail
  let compatible : Prop := tail = expected.extract 0 tail.size ∧ tail.size ≤ expected.size
  retained ∧ compatible

/-<!security-check>untracked files and symlink escapes cannot be changed by logging-/
def Confined (changedFile : MutableFile) (resolvedInsideRoot isSymlink : Bool) : Prop :=
  let allowed : Prop := changedFile ∈ [MutableFile.state, .ontology, .anticipatory, .events, .review]
  let confined : Prop := resolvedInsideRoot = true ∧ isSymlink = false
  allowed ∧ confined

/- IO -/

structure Capabilities where
  commitFile : Config → Replacement → IO (Except CommitError Unit)
  deleteFile : Config → MutableFile → IO (Except CommitError Unit)
  recover : Config → IO (Except CommitError Unit)


/- The journal is private runtime data. Recover after the agent lock is held and
   before loading state. Each physical replacement/deletion is one transaction;
   failed multi-file operations retain existing compensating rollback semantics.
   Only the five MutableFile cases are tracked. Append-only histories, source,
   credentials and harness files are never copied into diffs.jsonl.
   History starts at installation: no reconstructed or synthetic past events. -/
end MutationLog

end sapi4agent
