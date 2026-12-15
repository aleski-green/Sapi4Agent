import «sapi4agent.spec»

namespace agentServer

/-
<?why>inspect agent files without changing agent execution
<?what>localhost microservice exposing current json brain source and retained history
<?how>read allowlisted files and git through explicit effectful capabilities
-/

/- Pure code -/

abbrev Cursor := Nat
abbrev ByteCount := Nat
abbrev Length := Nat
abbrev Revision := String
abbrev FileName := String
abbrev Timestamp := Nat
abbrev Msec := Nat
abbrev JsonValue := Lean.Json

structure Config where
  agentPort : Option {value : Nat // 0 < value ∧ value < 65536}
  root : String
  html : String
  port : {value : Nat // 0 < value ∧ value < 65536}
  maxBytes : {value : ByteCount // 0 < value}
  pageSize : {value : Length // 0 < value}
  gitTimeoutMs : {value : Msec // 0 < value}

open sapi4agent.MutationLog (MutableFile PriorValue PatchKind RootPatch DiffRecord DiffHistory)

inductive FileView where
  | ok (value : JsonValue)
  | missing | invalid | tooLarge

abbrev Snapshot := MutableFile → FileView

structure DiffPage where
  entries : DiffHistory
  next : Cursor
  last : Cursor
  hasMore : Bool

structure RevisionEntry where
  id : Revision
  subject : String

abbrev Revisions := List RevisionEntry

inductive ReadError where
  | badRequest | forbidden | notFound | methodNotAllowed
  | cursorAhead | corruptLog | tooLarge | recovering | unavailable | internal
  deriving BEq, DecidableEq

inductive Query where
  | html | snapshot | pulse | slots | brain | revisions
  | diffs (after : Cursor)
  | diff (fromRevision toRevision : Revision)

inductive Reply where
  | html (text : String)
  | snapshot (files : Snapshot)
  | pulse (latest : Option sapi4agent.PulseObservation)
  | slots (rows : List sapi4agent.SlotView)
  | brain (source : String)
  | revisions (entries : Revisions)
  | diffs (page : DiffPage)
  | diff (text : String)

structure Request where
  method : String
  path : String
  host : String
  origin : Option String
  parameters : String → Option String

structure Response where
  status : Nat
  body : JsonValue

/-<proposition>diff pages preserve order and resume without skipping retained records-/
def PageMatches (config : Config) (history : DiffHistory) (after : Cursor) (page : DiffPage) : Prop :=
  let remaining : DiffHistory := history.filter (fun record => record.seq > after)
  let expected : DiffHistory := remaining.take config.pageSize.val
  let selected : Prop := page.entries = expected
  let resumed : Prop := page.next = (expected.getLast?.map DiffRecord.seq).getD after
  let boundary : Prop := page.last = (history.getLast?.map DiffRecord.seq).getD 0
  let more : Prop := page.hasMore = decide (remaining.length > config.pageSize.val)
  selected ∧ resumed ∧ boundary ∧ more

/-<proposition>record sequence is contiguous from one-/
def Contiguous (history : DiffHistory) : Prop :=
  history.map DiffRecord.seq = List.range' 1 history.length

/-<proposition>pending writer recovery cannot appear as a completed snapshot-/
def PendingUnavailable (pendingBefore pendingAfter : Bool) (reply : Except ReadError Reply) : Prop :=
  let pending : Prop := pendingBefore = true ∨ pendingAfter = true
  pending → reply = .error .recovering

/-<!security-check>the explorer cannot mutate source files or git-/
def ReadOnly (filesBefore filesAfter : FileName → Option ByteArray) : Prop :=
  filesAfter = filesBefore

/-<!security-check>other machines cannot reach the service-/
def LoopbackOnly (boundAddress : String) : Prop :=
  boundAddress = "127.0.0.1"

/-<!security-check>foreign browser pages cannot read agent files-/
def SameOrigin (config : Config) (request : Request) : Prop :=
  let local : String := "localhost:" ++ toString config.port.val
  let numeric : String := "127.0.0.1:" ++ toString config.port.val
  let hostAllowed : Prop := request.host = local ∨ request.host = numeric
  let originAllowed : Prop := request.origin = none ∨ request.origin = some ("http://" ++ request.host)
  hostAllowed ∧ originAllowed

/-<proposition>snapshot values are independently sampled and do not imply process liveness-/
def PerFileSnapshot (consistency : String) : Prop :=
  consistency = "per-file"

/- The explorer polls every 500 ms while active. Display only the latest
   tick in All and Pulses. Missing means waiting, stale means show the last
   completion time with a flat trace. Pausing discards outstanding responses.
   A repeated observation never replays the animation. -/
def FreshPulse (now : Timestamp) (tick : sapi4agent.PulseObservation) : Prop :=
  tick.at ≤ now + 1000 ∧ now < tick.at + 3500

def AnimatePulse (now : Timestamp) (paused reducedMotion : Bool)
    (previous : Option sapi4agent.PulseObservation) (tick : sapi4agent.PulseObservation) : Prop :=
  paused = false ∧ reducedMotion = false ∧ FreshPulse now tick ∧
    previous.map (fun p => (p.run, p.seq)) ≠ some (tick.run, tick.seq)

/- All, Pulses and Calls start in message mode. Search toggles preserve a
   draft. Brain and Memo always search. Enter and Send share one submission.
   Pause blocks sends. Only an accepted response clears the draft. Refresh
   real call results from state.json. Poll visible slots until closed or paused.
   Offline or failed reads show unavailable, never an invented idle sample. -/
def CanSubmit (searching paused sending : Bool) (text : String) : Prop :=
  searching = false ∧ paused = false ∧ sending = false ∧ text.trimAscii.toString ≠ ""

/- IO -/

structure Capabilities where
  read : Config → Query → IO (Except ReadError Reply)
  send : Config → String → String → IO (Except ReadError Response)
  serve : Config → IO Unit

end agentServer
