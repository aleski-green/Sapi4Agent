import Std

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
abbrev RecordId := String

inductive Worker where
  | fast | slow | computerUse | code
  deriving DecidableEq

inductive Agency where
  | worker (kind : Worker)
  | judge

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

structure Entry (α : Type) where
  id : RecordId
  parent : ParentRef
  revision : {n : Nat // 0 < n}
  causedBy : Option CallId
  value : α
  deriving DecidableEq

structure Episode where
  experiencedAt : Timestamp
  meaning : Text
  tags : Array Text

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

structure Sapp where
  purpose : Text
  openPath : Text

inductive CorrectionScope where
  | thisCall | futureCalls | clarify

structure WorkerPrompt where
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

structure Slot where
  session : Option SessionId
  activeCall : Option CallId

structure Context where
  memory : Memory
  activeSkills : Index Skill
  sapps : Index Sapp
  calls : CallId → Option CallStatus
  slots : Agency → Slot

structure Evidence where
  source : ParentRef
  finding : Text

abbrev Findings := List Evidence

inductive Route where
  | autoReply (storedFunction : RecordId)
  | start (worker : Worker)
  | resume (worker : Worker) (session : SessionId)

inductive FollowUp where
  | question | instruction

structure Brain where
  pulse : Timestamp → Context → Option CallData
  impulse : Text → Context → Option CallData
  retrieve : CallData → Context → Findings
  preparePrompt : Worker → CallData → Context → Findings → WorkerPrompt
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
    | .computerUse | .code => mode = .submit

/-<proposition>an explicit resume continues this call or starts a fresh session for it-/
def ExplicitResume (call : CallStatus) (route : Route) : Prop :=
  match call.session, route with
  | some saved, .resume worker target => call.worker = some worker ∧ target = saved
  | none, .start worker => worker = call.worker.getD .fast
  | _, _ => False

/-<proposition>idle ticks preserve all state and create no work-/
def IdlePulse (brain : Brain) (nowMs : Timestamp) (before after : Context)
    (writes launches : Length) : Prop :=
  let idle : Prop := brain.pulse nowMs before = none
  let unchanged : Prop := after = before ∧ writes = 0 ∧ launches = 0
  idle → unchanged

/-<proposition>each episode revision extends the existing history-/
def EpisodeAppended (brain : Brain) (history : History) (entry : Entry Episode) : Prop :=
  brain.updateEpisodic history entry = history ++ [entry]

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
def RecallOnTurn (prompt : WorkerPrompt) (pref : Entry Preference) (skill : Entry Skill)
    (prefApplies skillApplies : Bool) : Prop :=
  let preferenceLoaded : Prop := pref ∈ prompt.preferences ↔ prefApplies = true
  let procedureLoaded : Prop := skill ∈ prompt.skills ↔ skillApplies = true
  preferenceLoaded ∧ procedureLoaded

/-<proposition>each loaded procedure is the current version from the active catalog-/
def ActiveProceduresOnly (prompt : WorkerPrompt) (active : Index Skill) : Prop :=
  ∀ skill ∈ prompt.skills, active skill.id = some skill

/-<proposition>only a durable correction replaces the saved instruction-/
def CorrectPreference (scope : CorrectionScope) (before after : Entry Preference)
    (instruction : Text) : Prop :=
  match scope with
  | .thisCall | .clarify => after = before
  | .futureCalls =>
    let revised : Prop := NextRevision before after ∧ after.value.appliesTo = before.value.appliesTo
    revised ∧ after.value.instruction = instruction

structure FileReview where
  path : System.FilePath
  before : Option Text
  after : Text
  diff : Text

inductive Verdict where
  | approve | criticize (feedback : Text)

/-<proposition>only a checked and approved candidate replaces the active version-/
def MayActivate (config : Config) (attempt : Nat) (contractPassed : Bool)
    (verdict : Verdict) : Prop :=
  let inBudget : Prop := 0 < attempt ∧ attempt ≤ config.candidateLimit.val
  let checked : Prop := contractPassed = true ∧ verdict = .approve
  inBudget ∧ checked

/- IO -/

structure Runtime where
  connect_harness : Agency → Option SessionId → CallData → WorkerPrompt → IO SessionId
  call : CallData → IO CallStatus
  checkStatus : CallId → IO (Option CallStatus)
  stop : CallId → IO (Option CallStatus)
  followUp : CallId → Text → IO (Option CallStatus)
  resume : CallId → IO (Option CallStatus)
  persistSerialized : MemoBatch → IO Unit
  verifyContract : System.FilePath → IO Bool
  reviewDiff : FileReview → IO Verdict

end sapi4agent
