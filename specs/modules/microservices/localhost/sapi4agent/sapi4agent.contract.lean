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

/-<contract>busy code slot -> queue the accepted call and recompute its route when released-/
def BusyWorker (worker : Worker) (context : Context) (waiting : CallStatus)
    (brain : Brain) (atRelease : Context) (nextRoute : Route) (explicitResume : Bool) : Prop :=
  let exclusive : Prop := worker = .code ∨ worker = .computerUse
  let occupied : Prop := (context.slots (.worker worker)).activeCall ≠ none
  let pending : Prop := waiting.phase = .queued ∧ waiting.worker = some worker
  let rerouted : Prop := if explicitResume then ExplicitResume waiting nextRoute
    else ReclassifyOnDequeue brain waiting.call atRelease nextRoute
  exclusive ∧ occupied → pending ∧ rerouted

/-<contract>fresh listing after restart -> worker receives current listing rule and active procedure-/
def WorkerContext (brain : Brain) (worker : Worker) (callData : CallData) (context : Context)
    (packet : WorkerPrompt) (pref : Entry Preference) (skill : Entry Skill)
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
  review.path = target ∧ review.before = base ∧ review.diff = actualDiff ∧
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

/- IO -/

end sapi4agent
