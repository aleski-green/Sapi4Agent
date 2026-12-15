import «sapi4agent.spec»

namespace sapi4agent

/-
<?why>callers need predictable results across turns corrections and restarts
<?what>public localhost HTTP contract for one sapi folder
<?how>map text requests to calls and observe their results through stable identifiers
-/

/- Pure code -/

/-<contract>configured port 8170 -> listen on 127.0.0.1 port 8170-/
/-<!security-check>other machines cannot reach the listener directly-/
def LocalListener (config : Config) (boundHost : String) (boundPort : Nat) : Prop :=
  boundHost = config.host.val ∧ boundPort = config.port.val

/-<contract>POST /v1/calls/c17/follow-up {"text":"how far along"} -> followUp c17-/
def Endpoint (op : Operation) (method path : String) (bodyText : Option Text) : Prop :=
  let postText (p t : String) : Prop := method = "POST" ∧ path = p ∧ bodyText = some t
  let noText (m p : String) : Prop := method = m ∧ path = p ∧ bodyText = none
  let callPath (id : CallId) := "/v1/calls/" ++ id
  match op with
  | .callAgent t => postText "/v1/calls" t
  | .checkStatus id => noText "GET" (callPath id)
  | .followUp id t => postText (callPath id ++ "/follow-up") t
  | .stop id => noText "POST" (callPath id ++ "/stop")
  | .resume id => noText "POST" (callPath id ++ "/resume")

/-<contract>POST /v1/calls {"text":"  "} -> 400-/
def AcceptedText (text : Text) : Prop :=
  text.trimAscii.isEmpty = false

/-<contract>ignored input -> 204 with an empty body and no worker dispatch-/
def IgnoredImpulse (status launches : Nat) (hasBody : Bool) : Prop :=
  let emptyReply : Prop := status = 204 ∧ hasBody = false
  emptyReply ∧ launches = 0

/-<contract>start code for c17 -> 202 with Location /v1/calls/c17-/
/-<contract>resume slow for c18 -> await a result and return 200 for c18-/
def AcceptedDispatch (route : Route) (callId returnedId : CallId) (status : Nat)
    (location : Option String) (observed : Phase) : Prop :=
  let complete : Prop := observed = .succeeded ∨ observed = .failed ∨ observed = .stopped
  let awaited : Prop := DispatchMode route .awaitReply ∧ status = 200 ∧ complete
  let submitted : Prop := DispatchMode route .submit ∧ status = 202 ∧ location = some ("/v1/calls/" ++ callId)
  returnedId = callId ∧ (awaited ∨ submitted)

/-<contract>retry accepted c17 with the same text -> reuse c17 without another submission-/
/-<contract>reuse c17 with different text -> 409 and no submission-/
def RetryCreation (first : CallData) (retryText : Text) (key returnedId : CallId)
    (newCalls status : Nat) : Prop :=
  let sameCall : Prop := returnedId = first.id ∧ newCalls = 0
  let replay : Prop := status = 200 ∨ status = 202
  key = first.id → sameCall ∧ (if retryText = first.text then replay else status = 409)

/-<contract>GET /v1/calls/c17 found -> 200 with current c17 snapshot-/
/-<contract>GET /v1/calls/missing -> 404-/
def ReadStatus (id : CallId) (context : Context) (status : Nat) (snapshot : Option CallStatus) : Prop :=
  match context.calls id with
  | none => status = 404 ∧ snapshot = none
  | some current => status = 200 ∧ snapshot = some current

/-<contract>stop running c17 -> 202 stopping or 200 stopped after halt-/
/-<contract>stop queued c17 -> 200 stopped and removed from queue-/
def StopOutcome (before after : CallStatus) (status : Nat) (halted inQueue : Bool) : Prop :=
  let stopped : Prop := after.phase = .stopped ∧ halted = true ∧ inQueue = false ∧ status = 200
  let stopping : Prop := after.phase = .stopping ∧ halted = false ∧ status = 202
  let sameId : Prop := after.call.id = before.call.id
  let outcome : Prop := match before.phase with
    | .running | .stopping => stopping ∨ stopped
    | .queued | .stopped => stopped
    | .succeeded | .failed => after = before ∧ status = 409
  sameId ∧ outcome

/-<contract>resume stopped c17 -> continue c17 with its pending instructions-/
/-<contract>resume running c17 -> 409 and no duplicate turn-/
def ResumeOutcome (before after : CallStatus) (route : Route) (status : Nat)
    (location : Option String) (usedPending : Bool) : Prop :=
  let continued : Prop := AcceptedDispatch route before.call.id after.call.id status location after.phase
  let valid : Prop := continued ∧ usedPending = true ∧ ExplicitResume before route
  let rejected : Prop := status = 409 ∧ after = before
  if before.phase = .stopped then valid else rejected

/-<contract>ask about c17 -> answered with c17 progress and no worker interruption-/
/-<contract>add an instruction while stopped -> queued on c17 until resume-/
def FollowUpReceipt (kind : FollowUp) (before after : CallStatus) (disposition : String) : Prop :=
  let answered : Prop := disposition = "answered" ∧ after.phase = before.phase
  let instruction : Prop := disposition = "queued" ∨ disposition = "applied"
  let pending : Prop := disposition = "queued" ∧ TextWhileStopped before after
  let receipt : Prop := match kind with
    | .question => answered
    | .instruction => if before.phase = .stopped then pending else instruction
  before.call.id = after.call.id ∧ receipt

/-<contract>POST /v1/calls {} -> 400 without creating a call-/
/-<contract>POST /v1/calls/missing/resume -> 404 without scheduling work-/
def RequestFailure (bodyValid targetKnown transitionAllowed : Bool)
    (before after : Option CallStatus) (status : Nat) : Prop :=
  let untouched : Prop := after = before
  if !bodyValid then status = 400 ∧ untouched
  else if !targetKnown then status = 404 ∧ untouched
  else if !transitionAllowed then status = 409 ∧ untouched
  else True

/-<contract>no eligible execution slot -> queue and recompute the route when capacity is released-/
def BusyWorker (worker : Worker) (context : Context) (waiting : CallStatus)
    (brain : Brain) (atRelease : Context) (nextRoute : Route) (explicitResume : Bool) : Prop :=
  let running := allSlots.filterMap fun slot =>
    if (context.slots slot).activeCall.isSome then
      (context.slots slot).agency.map (slot, ·)
    else none
  let occupied : Prop := eligibleSlots context.slotPolicy running (.worker worker) = []
  let pending : Prop := waiting.phase = .queued ∧ waiting.worker = some worker
  let rerouted : Prop := if explicitResume then ExplicitResume waiting nextRoute
    else ReclassifyOnDequeue brain waiting.call atRelease nextRoute
  occupied → pending ∧ rerouted

/-<contract>fresh listing after restart -> worker receives current listing rule and active procedure-/
def WorkerContext (brain : Brain) (worker : Worker) (callData : CallData) (context : Context)
    (packet : HarnessPrompt) (pref : Entry Preference) (skill : Entry Skill)
    (prefApplies skillApplies : Bool) : Prop :=
  let assembled := brain.preparePrompt worker callData context (brain.retrieve callData context)
  let currentPrefs : Prop := ∀ p ∈ packet.preferences, context.memory.preferences p.id = some p
  let current : Prop := packet.request = callData.text ∧ ActiveProceduresOnly packet context.activeSkills
  let recalled : Prop := RecallOnTurn packet pref skill prefApplies skillApplies
  packet = assembled ∧ current ∧ currentPrefs ∧ recalled

/-<contract>this form only -> saved listing rule is unchanged-/
/-<contract>from now on -> next lookup sees the new instruction under the same rule id-/
def PreferenceReceipt (scope : CorrectionScope) (before after : Entry Preference)
    (instruction : Text) (reloaded : Memory) : Prop :=
  let correction : Prop := CorrectPreference scope before after instruction
  correction ∧ reloaded.preferences before.id = some after

/-<contract>add a filter to the existing review app -> original link opens the revised app-/
def SameSapp (before after : Entry Sapp) : Prop :=
  NextRevision before after ∧ before.value.openPath = after.value.openPath

/-<contract>judge sees the actual patch; install the reviewed contents only on approval-/
def ReviewedFileOutcome (review : FileReview) (target : System.FilePath)
    (base current installed : Option Text) (actualDiff : Text)
    (verdict : Verdict) (checked : Bool) : Prop :=
  review.target = .brain ∧ review.path = target ∧ review.before = base ∧ review.diff = actualDiff ∧
    match verdict with
    | .approve => installed = (if checked && current == base then some review.after else current)
    | .criticize _ => installed = current

/-<contract>reloading preserves episode tags and expectation kind, timing and due date-/
def ReloadedMemory (saved loaded : Memory) : Prop :=
  loaded.episodic = saved.episodic ∧ loaded.anticipatory = saved.anticipatory

/-<contract>fixture and real workers receive the same service input through their selected adapter-/
def HarnessInvocation (adapter : HarnessAdapter) (session : Option SessionId)
    (expand : Array String → Array String) (command : String)
    (argv : Array String) (packet stdin : Text) : Prop :=
  command = adapter.executable ∧ stdin = packet ∧
    argv = expand (if session.isSome then adapter.resumeArgs else adapter.newArgs)

/- Pulse and hook lifecycle requirements. Runtime implementation is pending. -/
@[reducible] def EventEligible (now : TimestampMs) (event : TriggerEvent) : Prop :=
  event.status = .pending ∧ event.nextRetryAt.all (· ≤ now)

@[reducible] def EventIdentity (before after : TriggerEvent) : Prop :=
  after.id = before.id ∧ after.parent = before.parent ∧
  after.payload = before.payload ∧ after.createdAt = before.createdAt

@[reducible] def Claimed (now : TimestampMs) (attempt : AttemptId)
    (before after : TriggerEvent) : Prop :=
  EventEligible now before ∧ EventIdentity before after ∧
  before.attemptCount < 4294967295 ∧
  after.status = .processing ∧ after.attemptId = some attempt ∧
  before.attemptId ≠ some attempt ∧
  after.attemptCount = before.attemptCount + 1 ∧
  after.startedAt = some now ∧ after.heartbeatAt = some now ∧
  after.updatedAt = now ∧ after.leaseUntil.any (now < ·) ∧
  after.finishedAt = none ∧ after.nextRetryAt = none

@[reducible] def NoWake (reaction : Reaction) (launches : LaunchCount) : Prop :=
  match reaction with
  | .ignore | .defer _ | .act (.autoReply _) => launches = 0
  | .act _ => True

@[reducible] def MayFinish (event : TriggerEvent) (attempt : AttemptId) : Prop :=
  event.status = .processing ∧ event.attemptId = some attempt

@[reducible] def Heartbeat (now : TimestampMs) (attempt : AttemptId)
    (before after : TriggerEvent) : Prop :=
  MayFinish before attempt ∧ before.leaseUntil.any (now < ·) ∧
  after.leaseUntil.any (now < ·) ∧
  after = {before with heartbeatAt := some now, updatedAt := now, leaseUntil := after.leaseUntil}

@[reducible] def MayRetry (now : TimestampMs) (event : TriggerEvent)
    (oldExecutionStopped : Bool) (limit : AttemptLimit) : Prop :=
  event.status = .processing ∧ event.leaseUntil.any (· ≤ now) ∧
  oldExecutionStopped = true ∧ event.attemptCount < limit ∧
  event.attemptCount < 4294967295

@[reducible] def Deferred (now retryAt : TimestampMs) (attempt : AttemptId)
    (before after : TriggerEvent) : Prop :=
  MayFinish before attempt ∧ now < retryAt ∧
  after = {before with status := .pending, updatedAt := now, nextRetryAt := some retryAt, leaseUntil := none}

@[reducible] def EventFailed (now : TimestampMs) (attempt : AttemptId) (error : FailureMessage)
    (before after : TriggerEvent) : Prop :=
  MayFinish before attempt ∧ error.isEmpty = false ∧
  after = {before with status := .failed, updatedAt := now, finishedAt := some now, lastError := some error, leaseUntil := none}

@[reducible] def EventFinished (now : TimestampMs) (attempt : AttemptId) (status : EventStatus)
    (before after : TriggerEvent) : Prop :=
  MayFinish before attempt ∧ (status = .completed ∨ status = .ignored) ∧
  after = {before with status := status, updatedAt := now, finishedAt := some now, leaseUntil := none}

@[reducible] def RestartedEvents (saved loaded : List TriggerEvent) : Prop := loaded = saved

/- Claim is an atomic eligibility check and persisted transition before execution.
   A processing event is excluded from later pulses. Expiry requires recovery to
   stop or confirm termination of the prior execution before returning to pending.
   The next claim allocates a fresh attempt. Exhausted retries become failed.
   Failure records remain until explicit cleanup. Late attempts cannot mutate them.
   Lease arithmetic must reject overflow. Collection uses current pulse time,
   scans every registered sapp's hooks.json and preserves deferred events. -/
/- Initial creation persists brain.hs and verifies all executable methods before
   exposing a ready service. Initialization state and activation survive restart.
   Crashes and concurrent initialization must not overwrite an existing brain.
   The service does not evaluate the template as a substitute for a failed brain. -/
@[reducible] def BrainInitialized (candidate : BrainRevision) (checks : BrainVerification)
    (writes : TemplateWriteCount) (outcome : BrainStartup) : Prop :=
  writes = 1 ∧
  if executableContractPassed checks then outcome = .ready candidate
  else match outcome with
    | .failed reason => reason.isEmpty = false
    | .ready _ => False

/- An existing agent never regenerates its policy from the shipped template. -/
@[reducible] def BrainRestarted (disk : BrainOnDisk) (checks : BrainVerification)
    (writes : TemplateWriteCount) (outcome : BrainStartup) : Prop :=
  writes = 0 ∧
  match disk with
  | .present revision =>
    if executableContractPassed checks then outcome = .ready revision
    else match outcome with
      | .failed reason => reason.isEmpty = false
      | .ready _ => False
  | .missing => match outcome with
    | .failed reason => reason.isEmpty = false
    | .ready _ => False

/- Every policy method goes through the required active executable. -/
@[reducible] def BrainPolicyOnly (startup : BrainStartup) (dispatch : PolicyDispatch)
    (invocations : BrainInvocationCount) : Prop :=
  match startup with
  | .ready revision => dispatch = .invokeActive revision.id ∧ invocations = 1
  | .failed _ => dispatch = .rejectUnavailable ∧ invocations = 0

/- Review applies to the exact candidate and base revision. The existing
   MayActivate contract also supplies the three-candidate attempt budget. -/
@[reducible] def BrainUpgrade (current candidate : BrainRevision)
    (checks : BrainVerification) (approved baseMatches : Bool)
    (after : BrainRevision) : Prop :=
  after = if executableContractPassed checks && approved && baseMatches then candidate else current

/- Retain the current executable during verification and review. Atomically
   activate the verified, reviewed source/executable pair. Calls already using
   the previous revision can finish on it. Missing/invalid files are reported;
   a retained verified revision may continue an in-flight call, never a template. -/
/- IO -/

/- RSI shares one reserved execution slot. Release it between coding and judging.
   Every invocation gets a new session, with candidate and feedback supplied
   explicitly. No judge runs for skill or sapp changes. -/
@[reducible] def RsiSession (agency : Agency) (resumeSession : Option SessionId) : Prop :=
  isRsi agency = true → resumeSession = none

@[reducible] def ReviewScope (target : CodeTarget) (contractPassed judgeCalled : Bool) : Prop :=
  judgeCalled = (target == .brain && contractPassed)

@[reducible] def AllocationReceipt (policy : SlotPolicy) (running : Allocation)
    (agency : Agency) (selected : Option SlotId) (queued : Bool) : Prop :=
  match selected with
  | none => eligibleSlots policy running agency = [] ∧ queued = true
  | some slot => (eligibleSlots policy running agency).contains slot = true ∧ queued = false

abbrev CandidateAttempt := UInt32
abbrev GitCommitId := String

inductive BrainReviewAction where
  | revise | accept | stop
  deriving DecidableEq

/- Three total candidates, including the first. Invalid executable contracts
   never enter judge. Failed verification can request a corrected candidate.
   Transient Windows permission/in-use failures when removing scratch files
   receive bounded cleanup retries within the same candidate attempt. A cleanup
   that succeeds within that bound must not consume another candidate attempt;
   persistent cleanup failures still propagate. The candidate limit stays three. -/
@[reducible] def BrainReviewNext (attempt : CandidateAttempt) (checked approved : Bool)
    (action : BrainReviewAction) : Prop :=
  action = if attempt = 0 || attempt > 3 then .stop
    else if checked && approved then .accept
    else if attempt < 3 then .revise else .stop

/- Acceptance means applying and committing exactly the reviewed brain bytes.
   A failed commit is not successful acceptance. Preserve the active revision
   on rejected, invalid or stale candidates. No unrelated files enter the commit. -/
def BrainCommitted (review : FileReview) (current : Option Text)
    (checked approved : Bool) (installed : Option Text)
    (commit : Option GitCommitId) (committedPaths : List System.FilePath) : Prop :=
  review.target = .brain ∧ review.path = System.FilePath.mk "brain.hs" ∧
  if checked && approved && current == review.before then
    installed = some review.after ∧ commit.any (fun id => !id.isEmpty) ∧
    committedPaths = [review.path]
  else installed = current ∧ commit = none ∧ committedPaths = []

instance (policy : SlotPolicy) (running : Allocation) (agency : Agency)
    (selected : Option SlotId) (queued : Bool) :
    Decidable (AllocationReceipt policy running agency selected queued) := by
  unfold AllocationReceipt
  cases selected <;> infer_instance

instance (review : FileReview) (current : Option Text) (checked approved : Bool)
    (installed : Option Text) (commit : Option GitCommitId)
    (paths : List System.FilePath) :
    Decidable (BrainCommitted review current checked approved installed commit paths) := by
  unfold BrainCommitted
  infer_instance

/- Worker prompts have no service-owned prefix, suffix or output-format wrapper.
   Harness transport encoding may change; decoded prompt content must not. -/
@[reducible] def PromptDelivered (prepared : HarnessPrompt) (delivered : PromptBody) : Prop :=
  delivered = prepared.body

def comparableExecution (entry : ExecutionEvidence) : Bool :=
  !entry.id.isEmpty && !entry.previousRevision.isEmpty && !entry.candidateRevision.isEmpty &&
  !entry.previousInput.isEmpty && entry.previousInput == entry.candidateInput &&
  !entry.previousMemory.isEmpty && entry.previousMemory == entry.candidateMemory &&
  entry.previousTime == entry.candidateTime &&
  !entry.previousTrace.isEmpty && !entry.candidateTrace.isEmpty

def groundedBrainStat (entry : BrainStat) : Bool :=
  !entry.id.isEmpty && !entry.parent.parent_id.isEmpty && !entry.judgeSession.isEmpty &&
  !entry.executions.isEmpty &&
  (entry.executions.map (·.id)).eraseDups.length == entry.executions.length &&
  entry.executions.all (fun run => comparableExecution run &&
    !run.parent.parent_id.isEmpty &&
    run.previousRevision == entry.previousRevision &&
    run.candidateRevision == entry.candidateRevision) &&
  entry.scores.assessments.all (fun assessment =>
    !assessment.rationale.isEmpty && !assessment.evidence.isEmpty &&
    assessment.evidence.all (fun id => entry.executions.any (·.id == id))) &&
  (match entry.verdict with
   | .approve => true
   | .criticize reason => !reason.isEmpty && !entry.feedback.isEmpty)

/- A judge decision is usable only after its grounded record was appended.
   Existing executable verification, exact-base and attempt gates still apply. -/
@[reducible] def RecordedJudgment (entry : BrainStat) (before after : List BrainStat) : Prop :=
  groundedBrainStat entry = true ∧ after = before ++ [entry]

/- harnesses/harness.toml links one complete harness file. A session belongs to the
   harness that created it: resume only under that harness, otherwise start fresh. -/
@[reducible] def ResumeHarness (call : CallStatus) (current : Option HarnessName)
    (resume : Option SessionId) : Prop :=
  resume = if call.harness = current then call.session else none

@[reducible] def PromptCandidate (before after : PromptFile) (role text : Text) : Prop :=
  role ∈ before.roles.map (·.1) ∧ RoleRevision before after role text

@[reducible] def CodeTurnOutcome {α : Type} (decode : Text → Option α) (raw : Text) (call : CallStatus) : Prop :=
  CodeReplyAccepted decode raw (decide (call.phase = .succeeded))

/- Service-owned provenance. An episode extracted from a call names the linked
   harness (legacy: adapter executable), the role profile's model and the call's latest worker session.
   The service applies EpisodeFollowUp, then accepts updateEpisodic only when it
   returns exactly history ++ [entry] (EpisodeAppended); otherwise the turn fails. -/
@[reducible] def EpisodeProvenance (call : CallStatus) (adapter : Text) (model : Option Text)
    (entry : Entry Episode) : Prop :=
  entry.causedBy = some call.call.id ∧ entry.provenance = some ⟨adapter, model, call.session⟩

@[reducible] def JudgeMayAccept (entry : BrainStat) (persisted : Bool)
    (contractPassed baseMatches : Bool) : Prop :=
  groundedBrainStat entry = true ∧ persisted = true ∧
  contractPassed = true ∧ baseMatches = true ∧ entry.verdict = .approve

/- An outstanding periodic review includes queued/running/retry work. Coalesce
   ticks rather than spawning duplicates; queue through the same reserved RSI
   slot with a fresh judge session. Persist due time across restart.
   A clock rollback never advances the cursor. Retry failed reviews with the
   same captured packet; do not count them as successful review intervals. -/
@[reducible] def PeriodicDue (now dueAt : TimestampMs) (outstanding : Bool)
    (enqueue : Bool) : Prop :=
  enqueue = (now ≥ dueAt && !outstanding)

@[reducible] def ReviewConfigured (config : ReviewConfig) : Prop :=
  config.everyHours > 0 ∧ config.latestRelevant > 0

def packetMatches (packet : JudgePacket) (config : ReviewConfig)
    (episodes expectations : List EvidenceRecord) (history : List AssessmentSummary) : Bool :=
  packet.fromCursor ≤ packet.throughCursor &&
  packet.episodes == reviewEpisodes packet.fromCursor packet.throughCursor episodes &&
  packet.expectations == expectations &&
  packet.previousAssessments == reviewHistory packet.activeRevision config.latestRelevant history

def groundedPeriodic (entry : PeriodicAssessment) : Bool :=
  !entry.id.isEmpty && !entry.parent.parent_id.isEmpty && !entry.judgeSession.isEmpty &&
  !entry.packet.activeRevision.isEmpty && entry.packet.fromCursor ≤ entry.packet.throughCursor &&
  entry.scores.assessments.all (fun assessment => match assessment with
    | .insufficient gap => !gap.isEmpty
    | .scored _ reason evidence =>
      !reason.isEmpty && !evidence.isEmpty &&
      evidence.all (fun id => (entry.packet.episodes ++ entry.packet.expectations).any (·.id == id))) &&
  (match entry.decision with
   | .noUpdate => true
   | .requestUpdate reason => !reason.isEmpty &&
       entry.scores.assessments.any (fun score => match score with
         | .scored _ _ _ => true | _ => false))

/- Persist the assessment and cursor with recoverable ordering: append first,
   then cursor. Recovery recognizes the recorded review ID and does not append
   it twice or lose unreviewed episodes. Failed/invalid output leaves cursor.
   No-update and evidence-gap assessments can complete a periodic review. -/
@[reducible] def PeriodicCursor (before boundary after : ReviewCursor)
    (valid persisted : Bool) : Prop :=
  before ≤ boundary ∧ after = if valid && persisted then boundary else before

@[reducible] def PeriodicRecorded (entry : PeriodicAssessment)
    (before after : List BrainStatRecord) : Prop :=
  groundedPeriodic entry = true ∧ after = before ++ [.periodic entry]

/- Queue Code Brain only after recording a grounded recommendation.
   needUpdate cannot veto it. The recommendation itself never activates code.
   If the active revision changed during review, reassess instead of applying
   the recommendation to an unrelated revision. -/
@[reducible] def PeriodicUpdate (entry : PeriodicAssessment)
    (persisted revisionMatches queueCode activate : Bool) : Prop :=
  activate = false ∧ queueCode =
    (groundedPeriodic entry && persisted && revisionMatches &&
      match entry.decision with | .requestUpdate _ => true | .noUpdate => false)

/- consolidateMemo returns a complete mutable snapshot with six array fields:
   preferences, entities, associations, skills, sapps, anticipatory.
   Current memory is normalized to include empty arrays before invoking brain,
   so existing brains that transform current memory remain compatible.
   Missing records are deleted; an empty array clears that group. Missing
   required groups, nonobjects, malformed arrays or duplicate IDs are invalid.
   Each entry has a nonempty id, valid parent reference, positive integral
   revision and object value; optional causedBy is a string or null. A supplied
   kind must match its group. Learned value fields remain extensible.
   episodic may be omitted or equal the current history; updateEpisodic remains
   append-only. Unknown root fields are rejected except obsolete _archive*
   control fields, which are discarded and never executed or persisted.
   Neither archival nor a service-owned relevance rule is required for deletion. -/
/-<contract>entities [A,B] -> a valid committed snapshot [B] deletes A-/
def ConsolidationReceipt {Snapshot : Type} (before proposed persisted : Snapshot)
    (valid committed : Bool) : Prop :=
  SnapshotCommit before proposed persisted valid committed

/- Invoke consolidation against the latest state under the serialized writer.
   Validate before writes. A multi-store commit includes ontology, anticipatory,
   call state and the appended episode suffix. On failure restore previous
   snapshots; retain recovery data if rollback cannot finish, and admit no new
   mutation until recovery succeeds. Restart resolves incomplete transactions
   before serving. Never truncate committed episode or judge history.
   Calls, events, review schedules and brain source are not replaced by a
   mutable-memory snapshot; removing catalog records does not delete app files. -/
/-<contract>malformed entities or failed write -> previous mutable stores remain unchanged-/
def FailedConsolidation {Snapshot : Type} (before persisted : Snapshot) : Prop :=
  SnapshotFailure before persisted


namespace MutationLog
/-
<?why>preserve file changes across process interruption
<?what>internal mutation writer in the existing sapi4agent service
<?how>exclusive lock prepared journal atomic target replacement and recoverable append
-/

/- Pure code -/


/-<contract>internal commitFile ontology.json JSON -> one record in diffs.jsonl and replacement file; unchanged semantic JSON -> no new record-/
def AllowedName (name : String) : Prop :=
  name ∈ ["state.json", "ontology.json", "anticipatory.json", "events.json", "review.json"]

/-<contract>{"seq":1,"tx":"1","at":0,"file":"ontology.json","before":{"present":false,"value":null},"patch":[{"op":"add","path":"","value":null}]} -> a valid first null write-/
def RecordIdentity (record : DiffRecord) : Prop :=
  let sequenceValid : Prop := 0 < record.seq
  let transactionValid : Prop := record.tx = toString record.seq
  sequenceValid ∧ transactionValid

/-<contract>.diffs.pending.json -> {"offset":0,"record":{...},"targetBytes":"UTF8 JSON text"}; targetBytes and root patch value must decode identically-/
def JournalValue (pending : Pending) (decoded : Option JsonValue) : Prop :=
  decoded = pending.record.patch.value

/-<contract>internal recover before loading state -> complete the recorded file and line once then remove journal; no pending journal -> no mutations-/
def CleanRecovery (before after : Observation) : Prop :=
  before.pending = none → after = before

/-<contract>recovery verifies prefix byte offset sequence tx and compatible partial suffix before changing bytes; conflicting tail -> an error with all bytes preserved-/
def CorruptRecoveryPreserves (filesBefore filesAfter : FileName → Option ByteArray) : Prop :=
  ∀ name, name ≠ ".diffs.lock" → filesAfter name = filesBefore name

/-<contract>commit with invalid JSON oversize forbidden filename symlink or corrupt log -> an error; no replacement and no diff append-/
def SizeBound (config : Config) (replacement : Replacement) : Prop :=
  replacement.bytes.size ≤ config.maxBytes.val

/-<contract>process crash after preparation -> next recover rolls forward; repeated recover -> same file and same log; abrupt power loss is outside this durability contract-/
def RecoveryCompletes (pending : Pending) (after : Observation) : Prop :=
  let fileComplete : Prop := after.file = (match pending.record.patch.value with | some v => ⟨true, v⟩ | none => ⟨false, Lean.Json.null⟩)
  let logComplete : Prop := after.history.getLast? = some pending.record
  let journalRemoved : Prop := after.pending = none
  fileComplete ∧ logComplete ∧ journalRemoved

/-<!security-check>concurrent producer operations cannot interleave journal or log writes-/
def ExclusiveWriter (activeWriters : Nat) : Prop :=
  activeWriters ≤ 1

/-<contract>agent compensation writes -> separate records; one record commits one physical file replacement and never claims a multi-file transaction-/
def FileTransaction (record : DiffRecord) (replacement : Replacement) : Prop :=
  record.file = replacement.file

/-<contract>if a live replacement fails and both its prior target and log
boundary remain unchanged, abandon that operation's prepared journal so the
existing multi-file rollback can proceed. If either changed, retain the journal
for recovery; never erase a committed record to undo a higher-level operation.-/

/-<contract>internal deleteFile NAME emits remove with no value; missing file deletion is a no-op-/
def Removal (record : DiffRecord) : Prop :=
  record.patch.op = .remove → record.before.present = true ∧ record.patch.value = none

/- IO -/


/-<contract>agent .lock is held; recover mutation journal before reading mutable
state or replaying existing .pending.json compensation. All five tracked write
and rollback-delete paths use this writer. Other atomic writes keep their
existing behavior. Never reacquire .diffs.lock inside a locked operation.-/
def RecoveryBeforeState (agentLocked recovered loaded : Bool) : Prop :=
  loaded = true → agentLocked = true ∧ recovered = true

/-<contract>diffs.jsonl, .diffs.pending.json and .diffs.lock stay outside Git
alongside existing private runtime files.-/
def PrivateLogFiles (privateFiles : List String) : Prop :=
  ["diffs.jsonl", ".diffs.pending.json", ".diffs.lock"].all privateFiles.contains = true

/-<contract>one configured positive byte limit bounds each JSON file, default
8 MiB. No total log cap or rotation. Reject invalid/oversized JSON before target
replacement; do not alter file bytes for semantic no-ops. Validate journal offset,
record sequence, transaction id, target/patch agreement and compatible tail
before roll-forward. Reject symlink target, log, journal and lock. Process-crash
recovery is covered; power-loss durability and external writers are not.-/

end MutationLog

/- After a successful scheduler scan, atomically replace private .pulse.json
with run id, per-run sequence, completion time in ms and eligible event count.
Idle ticks do not append to diffs.jsonl. -/
def CompletedPulse (run : String) (previous eligible : Nat) (tick : PulseObservation) : Prop :=
  ValidPulse tick ∧ tick.run = run ∧ tick.seq = previous + 1 ∧ tick.eligible = eligible

/- Failed scans publish nothing. A failed atomic replacement leaves the last
   observation intact and the scheduler continues. Publication alone never
   advances the mutation log, even when the scan has eligible events. -/
def PulseHistoryUnchanged (before after : MutationLog.DiffHistory) : Prop :=
  after = before

/- GET /v1/slots returns {slots:[{id:1,reservation:"fast",agency:null},…]}.
   Ordered 1..5, policy reservations fast/shared/rsi, occupied agency names
   fast, slow, computer-use, code:sapps, code:skills, code:brain or judge.
   Explorer requests supply X-Agent-Run matching the current .pulse.json run.
   Reject mismatches before admission. POST /v1/calls with Prefer: respond-async
   signals the pump and returns a 202 snapshot, or 204 for ignored input.
   Existing clients retain synchronous dispatch and idempotency semantics. -/
def SlotsReply (running : Allocation) (rows : List SlotView) : Prop :=
  rows = liveSlots running

def RunMatches (active supplied : String) : Prop :=
  active ≠ "" ∧ supplied = active

end sapi4agent
