import «sapi4agent.contract»
import TestEnv
namespace LlmHarness
open Lean

def fixtureDir : System.FilePath := "modules/microservices/localhost/sapi4agent/fixtures/sapi4agent"

def field (j : Json) (k : String) : String := (j.getObjValAs? String k).toOption.getD ""

structure Proof where
  session : String
  packet : String
  answer : String

def inspect (rows : List Json) (generation : Nat) (role request : String) (fresh : Bool) :
    Except String Proof := do
  let turns := rows.filter fun row =>
    (row.getObjValAs? Nat "generation").toOption == some generation &&
    field row "role" == role && field row "request" == request
  let some row := turns.getLast? | throw s!"missing mock {role} turn for {request}"
  let sid := field row "session"
  let input := field row "packet"
  let reply := field row "reply"
  let resumed ← row.getObjValAs? Bool "resumed"
  if sid.isEmpty || input.isEmpty || reply.isEmpty || (fresh && resumed) then
    throw s!"incomplete or unexpectedly resumed mock {role} turn"
  return ⟨sid,input,reply⟩

def proveTurn (folder : System.FilePath) (generation : Nat) (id role : String)
    (fresh : Bool) : IO Proof := do
  let state ← IO.ofExcept (Json.parse (← IO.FS.readFile (folder / "state.json")))
  let calls ← IO.ofExcept (state.getObjValAs? (List Json) "calls")
  let some call := calls.find? (fun c => field c "call_id" == id) | throw (IO.userError s!"unknown call {id}")
  let raw ← IO.FS.readFile (folder / s!"llmharness-{role}.jsonl")
  let rows ← (raw.splitOn "\n" |>.filter (!·.trimAscii.isEmpty)).mapM (fun l => IO.ofExcept (Json.parse l))
  IO.ofExcept (inspect rows generation role (field call "request") fresh)

private def get (j : Json) (k : String) := (j.getObjVal? k).toOption.getD Json.null
private def rows (j : Json) := j.getArr?.toOption.getD #[]
private def first (j : Json) := (rows j)[0]?.getD Json.null

private def logFile (role : String) : System.FilePath := s!"llmharness-{role}.jsonl"

private def appendLine (file : System.FilePath) (line : String) : IO Unit :=
  IO.FS.withFile file .append fun h => h.putStrLn line

private def record (role session : String) (resumed : Bool) (payload reply : String) (task : Json) : IO Unit := do
  let gen := (← IO.getEnv "SAPI_TEST_GENERATION").bind String.toNat?
  let req := field (if role == "judge" then task else get task "packet") "request"
  appendLine (logFile role) (json% {generation: $(gen.getD 0), role: $role, session: $session,
    resumed: $resumed, request: $req, packet: $payload, reply: $reply}).compress

private def emit (event : Json) : IO Unit := do
  let out ← IO.getStdout
  out.putStrLn event.compress
  out.flush

private def preference (instruction : String) :=
  json% {kind: "preferences", id: "listing-address", value: {appliesTo: "listing forms", instruction: $instruction}}

private def candidate (entry : Json) (updates : List Json := []) :=
  json% {result: "submitted", updates: $updates, candidate: $entry}

private def codeReply (task : Json) (request : String) : IO Json := do
  if request.contains "brain" then
    let src ← IO.FS.readFile "candidate.hs"
    return candidate (json% {kind: "brain", id: "brain", value: {source: $src}})
  let catalog := get task "catalog"
  if request.contains "procedure" || request.contains "skill" then
    let old := first (get catalog "skills")
    if old != Json.null then
      let v := get old "value"
      let steps := (rows (get v "steps")).pop.push "Start the summary with Review ID."
      return candidate (old.setObjVal! "value" (v.setObjVal! "steps" (toJson steps)))
    return candidate (json% {kind: "skills", id: "fill-listing-form", value: {trigger: "listing forms",
      steps: ["Match listing ID","Use the saved address preference","Show both fields"], workedExample: "A-11 uses 16 Oak Lane"}})
      [preference "Use the property address."]
  if request.toLower.contains "app" then
    let old := first (get catalog "sapps")
    if old != Json.null then
      let v := get old "value"
      return candidate (old.setObjVal! "value" (v.setObjVal! "html" (toJson (field v "html" ++ "<label>Missing address</label>"))))
    return candidate (json% {kind: "sapps", id: "form-review", value: {purpose: "review forms", html: "<h1>Listing Review</h1>"}})
  throw (IO.userError "unknown code fixture")

private def judgeReply (task : Json) (request : String) : IO Json := do
  appendLine "judge.jsonl" task.compress
  let rubrics := ["reaction","agencySession","contextRelevance","promptQuality","learningQuality","anticipation"]
  if field task "mode" == "periodic" then
    if (← System.FilePath.pathExists "invalid-periodic") && !(← System.FilePath.pathExists "allow-valid") then
      IO.FS.writeFile "invalid-seen" ""
      return json% {decision: "noUpdate", scores: {}}
    if ← System.FilePath.pathExists "periodic-request" then
      let evidence := rows (get (get task "packet") "episodes")
      let id := field (evidence[0]?.getD Json.null) "id"
      if id.isEmpty then throw (IO.userError "periodic update requires actual episode evidence")
      let score := json% {score: "good", rationale: "Recorded episode supports controlled improvement", evidence: $([id])}
      return json% {scores: $(Json.mkObj (rubrics.map (·,score))), decision: "requestUpdate", reason: "Review observed episode and improve brain policy"}
    let gap := json% {insufficient: "No scored behavior in this controlled review"}
    return json% {scores: $(Json.mkObj (rubrics.map (·,gap))), decision: "noUpdate", reason: "Insufficient behavior evidence"}
  let runs := rows (get task "executions")
  if runs.isEmpty then throw (IO.userError "candidate judge lacks execution evidence")
  let mut ids : List String := []
  for run in runs do
    let id := field run "id"
    let id := if id.isEmpty then field run "executionId" else id
    if id.isEmpty || field run "previousInput" != field run "candidateInput" ||
        field run "previousMemory" != field run "candidateMemory" ||
        get run "previousTime" != get run "candidateTime" ||
        field run "previousTrace" == "" || field run "candidateTrace" == "" then
      throw (IO.userError "candidate execution evidence is not comparable")
    ids := ids ++ [id]
  let request := request ++ field (get task "review") "after"
  let stale := request.contains "stale revision" && !(← System.FilePath.pathExists "outside-edit")
  if stale then
    appendLine "brain.hs" "-- external edit"
    IO.FS.writeFile "outside-edit" ""
  let verdict := if stale || request.contains "approve revision" then "approve" else "criticize"
  let assessment := json% {previous: "good", candidate: "excelent", rationale: "Compared controlled executions", evidence: $ids}
  return json% {verdict: $verdict, rationale: "controlled review", feedback: "controlled review", scores: $(Json.mkObj (rubrics.map (·,assessment)))}
private def listingId (text : String) : IO String := do
  for word in text.splitOn " " do
    let [tag,tail] := word.splitOn "-" | continue
    let digits := String.ofList (tail.toList.takeWhile Char.isDigit)
    if !tag.isEmpty && tag.toList.all Char.isUpper && !digits.isEmpty then return tag ++ "-" ++ digits
  throw (IO.userError "missing fixture identifier")

private def afterLabel (text label : String) : IO String := do
  let some tail := (text.splitOn label)[1]? | throw (IO.userError s!"missing {label}")
  return ((tail.splitOn ".").headD "").trimAscii.toString

private def ordinary (ctx : Json) : IO (String × Json) := do
  let req := field ctx "request"
  let pending := (ctx.getObjValAs? (List String) "pending").toOption.getD []
  let empty := Json.mkObj []
  -- Simulate understanding a taught command; execution must use retrieved memory,
  -- never the fixture history or a hardcoded command-to-answer lookup.
  if req.contains "command convention" then
    let parts := req.splitOn "\""
    let some name := parts[1]? | throw (IO.userError "missing command name")
    let some answer := parts[3]? | throw (IO.userError "missing command response")
    return ("Saved", json% {updates: [{kind: "preferences", id: $("command-" ++ (name.drop 1).toString),
      value: {appliesTo: $name, instruction: $answer}}]})
  if req.startsWith "/" then
    let name := (req.splitOn " ").headD ""
    let matching := (rows (get ctx "preferences")).filter fun r => field (get r "value") "appliesTo" == name
    let some rule := matching[0]? | return ("Unknown command", empty)
    if req.contains "this call only" then
      let some answer := (req.splitOn "\"")[1]? | throw (IO.userError "missing temporary response")
      return (answer, json% {updates: [{kind: "preferences", id: $(field rule "id"),
        value: {appliesTo: $name, instruction: $answer}}]})
    return (field (get rule "value") "instruction", empty)
  if !pending.isEmpty then return (← listingId (String.intercalate " " pending), empty)
  if req.toLower.contains "wait for" then return ("Waiting for the listing ID", json% {needsInput: true})
  if req.contains "contact card" then return (← afterLabel req "for ", empty)
  if req.contains "Property address " then
    let rules := rows (get ctx "preferences")
    let other := req.toLower.contains "this form only" || rules.any (fun r => (field (get r "value") "instruction").contains "correspondence")
    let addr ← afterLabel req (if other then "Correspondence address " else "Property address ")
    let revised := (rows (get ctx "skills")).any fun r => (get (get r "value") "steps").compress.contains "Review ID"
    let label := if revised then "Review ID" else "Listing ID"
    return (s!"{label}: {← listingId req}\nAddress: {addr}", empty)
  if req.contains "From now on" then return ("Saved",json% {updates: $([preference "Use the correspondence address."])})
  if req.contains "hypothesis" then
    return ("recorded", json% {tags: ["review","leasing"], updates: [{kind: "anticipatory", id: "future-lease",
      value: {kind: "hypothesis", meaning: "Lease renewal is likely", relevance: {kind: "window",
        fromMs: 4000000000000, untilMs: 4100000000000}, due: 4090000000000}}]})
  return (← listingId req, empty)

private def packetJson (s : String) := Json.parse (((s.trimAscii.toString.splitOn "\n").getLast?).getD "")

def mock (role : String) (saved : Option String) : IO UInt32 := do
  let payload ← (← IO.getStdin).readToEnd
  let task ← IO.ofExcept (packetJson payload)
  let path := logFile role
  let old ← if ← path.pathExists then IO.FS.lines path else pure #[]
  let generation := (← IO.getEnv "SAPI_TEST_GENERATION").getD "0"
  let sid := saved.getD s!"{role}-{generation}-{old.size+1}"
  if saved.isSome && !old.any (fun l => (Json.parse l).toOption.any fun j => field j "session" == sid) then
    throw (IO.userError "unknown fixture session")
  emit (json% {event: "session", session: $sid})
  emit (json% {event: "progress", message: "Processing request"})
  let ctx := get task "packet"
  let reply ← if role == "judge" then pure (← judgeReply task (field task "request")).compress
    else if role == "code" then pure ("```json\n" ++ (← codeReply task (field ctx "request")).compress ++ "\n```")
    else do
      let (text,metadata) ← ordinary ctx
      pure (text ++ "\n---SAPI-METADATA---\n" ++ metadata.compress)
  record role sid saved.isSome payload reply task
  emit (json% {event: "reply", text: $reply})
  return 0

def toml (path : System.FilePath) : IO Json := do
  let ctx := Lean.Parser.mkInputContext (← IO.FS.readFile path) path.toString
  let .ok t ← (Lake.Toml.loadToml ctx).toBaseIO | throw (IO.userError s!"invalid adapter {path}")
  return TestEnv.jsonOf (.table .missing t)

private def nested (j : Json) (path : String) := (path.splitOn ".").foldl get j

def observe (role mode cmd : String) (args : List String) : IO UInt32 := do
  let h := get (← toml "connect.toml") "harness"
  let input ← (← IO.getStdin).readToEnd
  let task ← IO.ofExcept (packetJson input)
  let (stdin,child) ← (← IO.Process.spawn {cmd, args := args.toArray, stdin := .piped, stdout := .piped}).takeStdin
  let writing ← IO.asTask (prio := .dedicated) (stdin.putStr input *> stdin.flush)
  let out ← IO.getStdout
  let mut sid := ""
  let mut reply := ""
  repeat
    let line ← child.stdout.getLine
    if line.isEmpty then break
    out.putStr line
    out.flush
    let .ok event := Json.parse line | continue
    let read := fun k => ((nested event (field h k)).getStr?).toOption.getD ""
    let kind := read "typePath"
    if kind == field h "sessionEvent" then sid := read "sessionPath"
    if kind == field h "replyEvent" && ((field h "replyKindPath").isEmpty || read "replyKindPath" == field h "replyKind") then
      reply := read "replyPath"
  let status ← child.wait
  IO.ofExcept writing.get
  if status == 0 && !sid.isEmpty && !reply.isEmpty then record role sid (mode == "resume") input reply task
  return status

def seed (folder : System.FilePath) (allowExternal := false) : IO Unit := do
  let runner ← IO.FS.realPath (fixtureDir.parent.get!.parent.get! / "sapi4agent.test.lean")
  let lean ← IO.appPath
  let dest := folder / "connect.toml"
  let root := (List.range 5).foldl (fun p _ => p.parent.get!) (← IO.FS.realPath (fixtureDir.parent.get!.parent.get!))
  IO.FS.writeFile (folder / "prompts.toml") (← IO.FS.readFile (root / "implementation" / "prompts.toml"))
  if !allowExternal then
    let profile ← IO.FS.readFile (fixtureDir / "harnesses" / "mock.toml")
    IO.FS.createDirAll (folder / "harnesses")
    IO.FS.writeFile (folder / "harnesses" / "harness.toml") (← IO.FS.readFile (fixtureDir / "harnesses" / "harness.toml"))
    IO.FS.writeFile (folder / "harnesses" / "mock.toml") ((profile.replace "\"lean\"" (toJson lean.toString).compress).replace "\"runner\"" (toJson runner.toString).compress)
    return
  let some path ← IO.getEnv "SAPI_TEST_CONNECT" | throw (IO.userError "--real-suite requires an explicit SAPI_TEST_CONNECT adapter")
  let cfg ← toml path
  let h := get cfg "harness"
  let cmd := ((← IO.getEnv (field cfg "executableEnv")).getD (field cfg "executable"))
  let mut result := #[]
  let mut tableName := ""
  for line in (← IO.FS.readFile path).splitOn "\n" do
    let clean := line.trimAscii.toString
    if clean.startsWith "[" then tableName := clean
    let key := ((clean.splitOn "=").headD "").trimAscii.toString
    if tableName == "" && key == "executableEnv" then continue
    if tableName == "" && key == "executable" then result := result.push ("executable = " ++ (toJson lean.toString).compress)
    else if tableName == "[harness]" && ["newArgs","resumeArgs"].contains key then
      let original ← IO.ofExcept (h.getObjValAs? (List String) key)
      let mode := if key == "newArgs" then "new" else "resume"
      let argv := ["--run",runner.toString,"--observe","{role}",mode,cmd] ++ original
      result := result.push (key ++ " = " ++ (toJson argv).compress)
    else result := result.push line
  IO.FS.writeFile dest (String.intercalate "\n" result.toList)

end LlmHarness

namespace SapiTests
open Lean sapi4agent


/-
<?why>verify the next task recalls a taught procedure and accepts corrections
<?what>fixture driven tests of the localhost http interface
<?how>run each case with an isolated folder and restart the service in that folder
-/

/- Pure code -/

structure Step where
  action : String
  method : String := "GET"
  path : String := ""
  key : String := ""
  body : String := ""
  statuses : List Nat := []
  id : String := ""
  states : List String := []
  has : List String := []
  lacks : List String := []
  leadLacks : List String := []
  logHas : List String := []
  logLacks : List String := []
  disp : List String := []
  workerRoles : List String := []
  forbiddenWorkerRoles : List String := []
  freshWorker : Bool := false
  packetHas : List String := []
  matchDraft : Bool := false
  skillRevision : String := ""
  error : Bool := false
  deriving FromJson, ToJson, Inhabited

instance (priority := high) : FromJson Step where
  fromJson? raw := do
    let mut full := toJson (default : Step)
    for (key, value) in (← raw.getObj?).toList do
      unless (full.getObjVal? key).isOk do throw s!"unknown step field {key}"
      full := full.setObjVal! key value
    instFromJsonStep.fromJson? full

abbrev Case := TestEnv.LoadedCase String Step

def cases : List (TestEnv.CaseSpec String) := [
  /-<user>user-taught commands survive restart, stay scoped and accept temporary and persistent corrections-/
  ⟨"learn-commands", .user, ["WorkerContext", "PreferenceReceipt"]⟩,
  /-<user>a new worker uses taught listing rules after restart and separates temporary and durable corrections-/
  ⟨"learn-restart-correct", .user, ["WorkerContext", "PreferenceReceipt"]⟩,
  /-<user>a review app opens at the same path after a later update-/
  ⟨"app-reopen", .user, ["SameSapp"]⟩,
  /-<falls>rejected text never creates the requested call-/
  ⟨"bad-input", .falls, ["RequestFailure", "ReadStatus"]⟩,
  /-<falls>busy work queues and a stopped call accepts corrections before resuming-/
  ⟨"stop-follow-resume", .falls, ["StopOutcome", "FollowUpReceipt", "ResumeOutcome", "BusyWorker"]⟩,
  /-<edge>simultaneous submissions share a key and reject conflicting reuse-/
  ⟨"key-retry", .edge, ["RetryCreation", "AcceptedDispatch"]⟩,
  /-<edge>loopback binding ignored input and awaited replies are externally visible-/
  ⟨"local-and-ignored", .edge, ["LocalListener", "IgnoredImpulse"]⟩]

structure Reply where
  code : Nat
  location : Option String
  body : String

def requireThat (b : Bool) (message : String) : Except String Unit :=
  if b then pure () else throw message

def checkWords (text : String) (wanted forbidden : List String) : Except String Unit := do
  for word in wanted do
    requireThat (text.toLower.contains word.toLower) s!"missing {word} in {text}"
  for word in forbidden do
    requireThat (!text.toLower.contains word.toLower) s!"unexpected {word} in {text}"

def verifyReply (step : Step) (reply : Reply) : Except String Unit := do
  requireThat (step.statuses.contains reply.code) s!"HTTP {reply.code}, expected {step.statuses}: {reply.body}"
  if reply.code == 204 then
    requireThat reply.body.isEmpty "204 had a body"
    return
  let json ← Json.parse reply.body
  if step.error then
    let reason ← json.getObjValAs? String "error"
    requireThat (!reason.isEmpty) "empty error"
    return
  let id ← json.getObjValAs? String "call_id"
  requireThat (!id.isEmpty && (step.id.isEmpty || id == step.id)) s!"wrong call_id {id}"
  if !step.disp.isEmpty then
    let d ← json.getObjValAs? String "disposition"
    requireThat (step.disp.contains d) s!"unexpected disposition {d}"
    if d == "answered" then
      let answer ← json.getObjValAs? String "reply"
      requireThat (!answer.trimAscii.isEmpty) "empty follow-up answer"
    return
  let state ← json.getObjValAs? String "state"
  requireThat (["queued","running","stopping","stopped","succeeded","failed"].contains state) s!"unknown state {state}"
  requireThat (step.states.isEmpty || step.states.contains state) s!"unexpected state {state}"
  if reply.code == 202 && (step.path == "/v1/calls" || step.path.endsWith "/resume") then
    requireThat (reply.location == some ("/v1/calls/" ++ id)) "missing or wrong Location"
  if reply.code == 200 && step.path == "/v1/calls" then
    requireThat (["succeeded","failed","stopped"].contains state) "awaited call still active"
  let log ← json.getObjValAs? (List String) "log"
  let result ← json.getObjValAs? (Option String) "result"
  checkWords (String.intercalate "\n" log) step.logHas step.logLacks
  checkWords (result.getD "") step.has step.lacks
  for word in step.leadLacks do
    requireThat (!((result.getD "").trimAscii.toString.toLower.startsWith word.toLower)) s!"reply leads with {word}"

def validateStep (s : Step) : Except String Unit := do
  match s.action with
  | "request" | "wait" | "race" =>
    requireThat (s.path == "/v1/calls" || s.path.startsWith "/v1/calls/") "bad fixture path"
    requireThat (["GET","POST"].contains s.method) "bad fixture method"
    if s.action == "wait" then
      requireThat (!s.states.isEmpty) "missing poll target"
    else requireThat (!s.statuses.isEmpty) "missing expected status"
    if s.action == "race" then requireThat (!s.key.isEmpty) "race needs a key"
  | "restart" | "localOnly" | "openApp" | "rememberHistory" | "checkHistory" | "commandMemory" => pure ()
  | _ => throw s!"unknown action {s.action}"

/- IO -/

def fixtures : IO (List Case) := do
  let mut loaded : List Case := []
  for kind in ["user","falls","edge"] do
    let path := s!"modules/microservices/localhost/sapi4agent/fixtures/sapi4agent/{kind}.toml"
    let (entries, _) ← TestEnv.loadCases (requirement := String) (step := Step) path
    loaded := loaded ++ entries
  for c in loaded do
    IO.ofExcept (TestEnv.checkCase cases c)
    if c.fixture.steps.isEmpty then throw (IO.userError s!"empty case {c.caseId}")
    for s in c.fixture.steps do IO.ofExcept (validateStep s)
  cases.mapM fun named => do
    let [c] := loaded.filter (fun item => item.caseId == named.caseId)
      | throw (IO.userError s!"missing or duplicate case {named.caseId}")
    pure c

def send (port : UInt16) (s : Step) : IO Reply := TestEnv.withTimeout 180000 do
  let conn ← TestEnv.Conn.open (TestEnv.loopbackAt port)
  try
    let mut headers := [("Connection", "close")]
    if s.method == "POST" then
      headers := headers ++ [("Content-Type","application/json"), ("Content-Length", toString s.body.utf8ByteSize)]
    if !s.key.isEmpty then headers := headers ++ [("Idempotency-Key",s.key)]
    conn.send (TestEnv.requestHead port s.method s.path "127.0.0.1" headers ++ s.body.toUTF8)
    let some head ← conn.readHead | throw (IO.userError "connection closed without status")
    let bytes ← IO.mkRef ByteArray.empty
    unless ← conn.readBody head (fun b => bytes.modify (· ++ b)) true do
      throw (IO.userError "truncated HTTP body")
    let some body := String.fromUTF8? (← bytes.get) | throw (IO.userError "invalid UTF-8 response")
    return ⟨TestEnv.statusOf head, head.header? "location", body⟩
  finally conn.close

abbrev Child := IO.Process.Child {stdin := .null, stdout := .null, stderr := .inherit}

structure Service where
  executable : String
  args : Array String
  folder : System.FilePath
  port : UInt16
  child : IO.Ref (Option Child)
  generation : IO.Ref Nat
  caseId : String
  skillRev : IO.Ref Nat
  oldHistory : IO.Ref String

def halt (s : Service) : IO Unit := do
  if let some p ← s.child.get then
    if (← p.tryWait).isNone then p.kill
    discard p.wait
    s.child.set none
    unless ← TestEnv.waitFor 5000 (not <$> TestEnv.canConnect (TestEnv.loopbackAt s.port)) do
      throw (IO.userError "server port remained bound after shutdown")

def start (s : Service) : IO Unit := do
  if ← TestEnv.canConnect (TestEnv.loopbackAt s.port) then throw (IO.userError "port is occupied")
  let n ← s.generation.modifyGet (fun n => (n+1,n+1))
  let p : Child ← IO.Process.spawn {
    cmd := s.executable, args := s.args, cwd := some s.folder,
    stdin := .null, stdout := .null, stderr := .inherit,
    env := #[("SAPI_TEST_PORT",some (toString s.port)),("SAPI_TEST_CASE",some s.caseId),
             ("SAPI_TEST_GENERATION",some (toString n))]}
  s.child.set (some p)
  let ready ← TestEnv.waitFor 20000 do
    if let some status ← p.tryWait then throw (IO.userError s!"service exited with {status}")
    TestEnv.canConnect (TestEnv.loopbackAt s.port)
  unless ready do throw (IO.userError "server did not listen on the test port")

def awaitState (s : Service) (step : Step) : IO Unit := TestEnv.withTimeout 180000 do
  repeat
    let reply ← send s.port step
    let read := {step with statuses := [200], states := [], has := [], lacks := [], leadLacks := [], logHas := [], logLacks := []}
    IO.ofExcept (verifyReply read reply)
    let j ← IO.ofExcept (Json.parse reply.body)
    let state ← IO.ofExcept (j.getObjValAs? String "state")
    if step.states.contains state then
      IO.ofExcept (verifyReply {step with statuses := [200]} reply)
      let generation ← s.generation.get
      for role in step.workerRoles do
        let proof ← LlmHarness.proveTurn s.folder generation step.id role step.freshWorker
        IO.ofExcept (checkWords proof.packet step.packetHas [])
        if step.matchDraft then
          let actual ← IO.ofExcept (j.getObjValAs? String "result")
          unless !actual.trimAscii.isEmpty && proof.answer.contains actual.trimAscii.toString do
            throw (IO.userError "HTTP draft differs from the recorded worker reply")
          IO.ofExcept (checkWords proof.answer step.has step.lacks)
      for role in step.forbiddenWorkerRoles do
        let path := s.folder / s!"llmharness-{role}.jsonl"
        if ← path.pathExists then
          let store ← IO.ofExcept (Json.parse (← IO.FS.readFile (s.folder / "state.json")))
          let calls ← IO.ofExcept (store.getObjValAs? (List Json) "calls")
          let some call := calls.find? (fun c => LlmHarness.field c "call_id" == step.id)
            | throw (IO.userError "missing call for forbidden-role check")
          for line in ← IO.FS.lines path do
            let row ← IO.ofExcept (Json.parse line)
            if LlmHarness.field row "request" == LlmHarness.field call "request" then
              throw (IO.userError s!"forbidden {role} turn for {step.id}")
      if !step.skillRevision.isEmpty then
        let lines ← IO.ofExcept (j.getObjValAs? (List String) "log")
        let mentions := ((String.intercalate "\n" lines).splitOn "fill-listing-form@").drop 1
        let versions := (mentions.filterMap fun t =>
          (String.ofList (t.toList.takeWhile Char.isDigit)).toNat?).eraseDups
        let [version] := versions | throw (IO.userError s!"expected one used skill revision, found {versions}")
        if version == 0 then throw (IO.userError "invalid skill revision")
        if step.skillRevision == "newer" && version ≤ (← s.skillRev.get) then
          throw (IO.userError "fresh form still used the old skill revision")
        s.skillRev.set version
      return
    if ["failed","succeeded","stopped"].contains state then
      throw (IO.userError s!"unexpected final response {reply.body}")
    TestEnv.checkCancellation
    IO.sleep 100

def runStep (s : Service) (step : Step) : IO Unit := do
  match step.action with
  | "commandMemory" =>
    let memory ← IO.ofExcept (Json.parse (← IO.FS.readFile (s.folder / "ontology.json")))
    let prefs ← IO.ofExcept (memory.getObjValAs? (List Json) "preferences")
    let expected ← IO.ofExcept (Json.parse step.body)
    let scope := LlmHarness.field expected "appliesTo"
    let scopeOf := fun p =>
      LlmHarness.field ((p.getObjVal? "value").toOption.getD Json.null) "appliesTo"
    let [entry] := prefs.filter (fun p => scopeOf p == scope)
      | throw (IO.userError "missing or duplicate command preference")
    let value ← IO.ofExcept (entry.getObjVal? "value")
    IO.ofExcept (checkWords (LlmHarness.field value "instruction") step.has step.lacks)
    unless LlmHarness.field value "appliesTo" == LlmHarness.field expected "appliesTo" do
      throw (IO.userError "command scope changed")
    for key in ["revision", "causedBy"] do
      let actual ← IO.ofExcept (entry.getObjVal? key)
      let wanted ← IO.ofExcept (expected.getObjVal? key)
      unless actual == wanted do
        throw (IO.userError s!"incorrect command {key}")
  | "request" => IO.ofExcept (verifyReply step (← send s.port step))
  | "wait" => awaitState s step
  | "race" =>
    let a ← IO.asTask (prio := .dedicated) (send s.port step)
    let b ← IO.asTask (prio := .dedicated) (send s.port step)
    let ra ← IO.wait a
    let rb ← IO.wait b
    for v in [ra,rb] do IO.ofExcept (verifyReply step (← IO.ofExcept v))
  | "restart" => halt s; start s
  | "rememberHistory" | "checkHistory" =>
    let history ← IO.FS.readFile (s.folder / "episodic.jsonl")
    let lines := history.splitOn "\n" |>.filter (fun line => !line.trimAscii.isEmpty)
    if lines.isEmpty then throw (IO.userError "empty episode history")
    for line in lines do discard <| IO.ofExcept (Json.parse line)
    discard <| IO.ofExcept (Json.parse (← IO.FS.readFile (s.folder / "ontology.json")))
    let previous ← s.oldHistory.get
    if step.action == "checkHistory" && (previous.isEmpty || !history.startsWith previous || history == previous) then
      throw (IO.userError "episode history was replaced or no learning event was appended")
    s.oldHistory.set history
  | "openApp" =>
    let content ← IO.FS.readFile (s.folder / "sapps" / "form-review" / "index.html")
    IO.ofExcept (checkWords content step.has [])
  | "localOnly" =>
    let some lan ← TestEnv.lanAddress? | throw (IO.userError "unavailable: non-loopback IPv4 for binding check")
    if ← TestEnv.withTimeout 5000 (TestEnv.canConnect (.v4 ⟨lan,s.port⟩)) then
      throw (IO.userError "service reachable from a non-loopback interface")
  | _ => throw (IO.userError "unknown action")

def runSteps (s : Service) (c : Case) : IO Unit := do
  for (step, i) in c.fixture.steps.zipIdx do
    try
      runStep s step
    catch e =>
      throw (IO.userError s!"step {i+1} {step.action} {step.path}: {e}")

def runCase (cmd : String) (args : Array String) (port : UInt16) (c : Case) (external : Bool) : IO Unit := do
  let run (folder : System.FilePath) : IO Unit := do
    LlmHarness.seed folder external
    let s : Service := ⟨cmd,args,folder,port,← IO.mkRef none,← IO.mkRef 0,c.caseId,← IO.mkRef 0,← IO.mkRef ""⟩
    try
      start s
      runSteps s c
    finally
      halt s
  if !external then return ← IO.FS.withTempDir run
  let folder ← IO.FS.createTempDir
  try run folder catch err =>
    IO.eprintln s!"kept failed agent folder: {folder}"
    throw err
  IO.FS.removeDirAll folder

def config : Config := ⟨⟨"lean",#["--run","runner","--mock","{role}"],#["--run","runner","--mock","{role}","{session}"],
  "event","session","session","progress","message","reply","text",none⟩,⟨"127.0.0.1",rfl⟩,⟨8170,by decide⟩,⟨60,rfl⟩,⟨3,rfl⟩,
  fun _ => ⟨"fixture","medium",.readOnly,#[],#[]⟩⟩

def pref : Entry Preference := ⟨"listing-address",⟨.sapi,"sapi-a"⟩,⟨1,by decide⟩,some "teach",
  ⟨"listing forms","property address"⟩,none⟩

/- Executable model checks; pulse and hooks runtime acceptance is pending. -/
def scheduledReminder : TriggerEvent := {
  id := "reminder-1", parent := ⟨.sapi,"self"⟩,
  payload := .reminderDue "reminder-1",
  createdAt := 0, updatedAt := 0, nextRetryAt := some 40500000 }

def claimedReminder : TriggerEvent := {
  scheduledReminder with status := .processing, nextRetryAt := none, attemptCount := 1, attemptId := some "attempt-1", startedAt := some 40500000, heartbeatAt := some 40500000, updatedAt := 40500000, leaseUntil := some 40560000 }

/- Brain lifecycle contract examples. Haskell initialization is pending. -/
def initialBrainRevision : BrainRevision := ⟨"initial","initial agent policy"⟩
def learnedBrainRevision : BrainRevision := ⟨"learned","agent-maintained policy"⟩
def passingBrainChecks : BrainVerification := requiredBrainMethods.map (·,true)
def comparedRun : ExecutionEvidence :=
  ⟨"run-1", ⟨.call, "call-1"⟩, "old", "new", "input-1", "input-1",
   "snapshot-1", "snapshot-1", 40500000, 40500000, "old-trace", "new-trace"⟩

def assessment : RubricAssessment := ⟨.soso, .good, "supported by paired traces", ["run-1"]⟩

def judgedBrain : BrainStat :=
  { id := "review-1", parent := ⟨.call, "upgrade-1"⟩, recordedAt := 40501000,
    previousRevision := "old", candidateRevision := "new", judgeSession := "fresh-judge",
    scores := ⟨assessment, assessment, assessment, assessment, assessment, assessment⟩,
    executions := [comparedRun], verdict := .approve, feedback := "" }
def reviewEvent (id : EvidenceRecordId) (sequence : ReviewCursor) : EvidenceRecord :=
  ⟨id, ⟨.call, "c1"⟩, sequence, "recorded behavior"⟩

def periodicPacket : JudgePacket :=
  ⟨"active", 0, 2, [reviewEvent "episode-1" 2], [reviewEvent "expectation-1" 1], []⟩

def periodicScore : ObservedScore := .scored .bad "missed deadline" ["episode-1"]

def periodicReview : PeriodicAssessment :=
  ⟨"periodic-1", ⟨.sapi, "sapi-1"⟩, 100, "fresh", periodicPacket,
    ⟨periodicScore, periodicScore, periodicScore, periodicScore, periodicScore, periodicScore⟩,
    .requestUpdate "fix missed deadline classification"⟩
def offline : IO UInt32 := do
  LSpec.lspecMain (do
    /-<user>authoritative snapshot membership supports additions revisions and erasure-/
    it "brain snapshot membership accepts insertion revision and deletion" do
      LSpec.expect (@decide (MutableSnapshotAccepted (some "new") (some "new") ∧
        MutableSnapshotAccepted (some "revised") (some "revised") ∧
        MutableSnapshotAccepted (none : Option String) none ∧
        ¬ MutableSnapshotAccepted (none : Option String) (some "retained by service"))
        (by unfold MutableSnapshotAccepted; infer_instance)) "authoritative membership"
    /-<falls>invalid output and failed multi-store commits preserve both previous stores-/
    it "snapshot validation and commit gates reject partial publication" do
      let before := (["old ontology"],["old anticipation"])
      let proposed := (["new ontology"],["new anticipation"])
      LSpec.expect (@decide (SnapshotCommit before proposed proposed true true ∧
        SnapshotCommit before proposed before false true ∧
        SnapshotCommit before proposed before true false ∧
        ¬ SnapshotCommit before proposed (proposed.1,before.2) true false ∧
        SnapshotFailure before before ∧ ¬ SnapshotFailure before proposed)
        (by unfold SnapshotCommit SnapshotFailure; infer_instance)) "all-or-nothing stores"
    /-<edge>serialized writers consume the preceding committed snapshot rather than stale memory-/
    it "serialized snapshot consolidation preserves concurrent additions" do
      let add := fun (snapshot : List String) (entry : String) => snapshot ++ [entry]
      LSpec.expect (@decide (SerializedConsolidation add ["retained"] ["retained","first","second"] "first" "second" ∧
        ¬ SerializedConsolidation add ["retained"] ["retained","second"] "first" "second")
        (by unfold SerializedConsolidation; infer_instance)) "latest committed input"
    it "judge prompt belongs to orchestrator and worker prompts remain brain owned" do
      LSpec.expect (decide (promptOwner .judge = .orchestrator ∧
        promptOwner (.worker (.code .brain)) = .brain ∧
        promptOwner (.worker .fast) = .brain)) "prompt authority"
    it "periodic schedule fires independently and coalesces outstanding reviews" do
      LSpec.expect (decide (PeriodicDue 100 100 false true ∧
        PeriodicDue 99 100 false false ∧ PeriodicDue 200 100 true false ∧
        ¬ PeriodicDue 100 100 false false ∧ ReviewConfigured ⟨6, 5⟩ ∧
        ¬ ReviewConfigured ⟨0, 5⟩ ∧ ¬ ReviewConfigured ⟨6, 0⟩)) "timer and config"
    it "episode window resolves revisions and retains arrivals for the next review" do
      let records := [reviewEvent "old" 1, reviewEvent "changed" 2,
        reviewEvent "changed" 3, reviewEvent "later" 4]
      LSpec.expect (reviewEpisodes 1 3 records == [reviewEvent "changed" 3] &&
        reviewEpisodes 3 4 records == [reviewEvent "later" 4]) "cursor boundary"
    it "history selection uses latest L for active revision without brain filtering" do
      let a : AssessmentSummary := ⟨"a","active",10,"a"⟩
      let b : AssessmentSummary := ⟨"b","active",30,"b"⟩
      let other : AssessmentSummary := ⟨"x","other",40,"x"⟩
      LSpec.expect (reviewHistory "active" 1 [a, other, b] == [b] &&
        packetMatches periodicPacket ⟨6, 5⟩ [reviewEvent "episode-1" 1, reviewEvent "episode-1" 2]
          periodicPacket.expectations [] &&
        !packetMatches {periodicPacket with expectations := []} ⟨6, 5⟩
          periodicPacket.episodes periodicPacket.expectations []) "complete evidence packet"
    it "periodic judge can report evidence gaps without inventing scores" do
      let gap := ObservedScore.insufficient "no observations in this window"
      let empty := {periodicReview with packet := {periodicPacket with episodes := [], expectations := []}, scores := ⟨gap,gap,gap,gap,gap,gap⟩, decision := .noUpdate}
      LSpec.expect (groundedPeriodic empty &&
        !groundedPeriodic {empty with decision := .requestUpdate "unsupported"} &&
        !groundedPeriodic {periodicReview with packet := {periodicPacket with episodes := []}}) "evidence gaps"
    it "periodic cursor advances only after validated assessment persistence" do
      LSpec.expect (decide (PeriodicCursor 1 4 4 true true ∧
        PeriodicCursor 1 4 1 true false ∧ PeriodicCursor 1 4 1 false true ∧
        ¬ PeriodicCursor 1 4 4 true false ∧ ¬ PeriodicCursor 4 1 1 true true)) "durable cursor"
    it "periodic assessments append to the same history as candidate reviews" do
      LSpec.expect (decide (PeriodicRecorded periodicReview [.candidate judgedBrain]
        [.candidate judgedBrain, .periodic periodicReview] ∧
        ¬ PeriodicRecorded periodicReview [.candidate judgedBrain] [.periodic periodicReview])) "shared history"
    it "recorded periodic recommendation queues brain coding but never activates it" do
      LSpec.expect (decide (PeriodicUpdate periodicReview true true true false ∧
        PeriodicUpdate periodicReview false true false false ∧
        PeriodicUpdate periodicReview true false false false ∧
        PeriodicUpdate {periodicReview with decision := .noUpdate} true true false false ∧
        ¬ PeriodicUpdate periodicReview true true true true)) "periodic RSI handoff"
    it "brain prepares the complete prompt and service delivers it unchanged" do
      let prompt : HarnessPrompt := ⟨"brain-owned final prompt", "", "", "", [], []⟩
      LSpec.expect (decide (PromptDelivered prompt prompt.body ∧
        ¬ PromptDelivered prompt ("service prefix " ++ prompt.body) ∧
        ¬ PromptDelivered prompt (prompt.body ++ " output format"))) "prompt ownership"
    it "previous and candidate executions use matching input memory and time" do
      LSpec.expect (comparableExecution comparedRun &&
        !comparableExecution {comparedRun with candidateInput := "other"} &&
        !comparableExecution {comparedRun with candidateMemory := "other"} &&
        !comparableExecution {comparedRun with candidateTime := 40501000} &&
        !comparableExecution {comparedRun with previousTrace := ""}) "comparable behavior"
    it "six rubrics include grounded anticipation scores" do
      LSpec.expect (groundedBrainStat judgedBrain &&
        judgedBrain.scores.assessments.length == 6 &&
        !groundedBrainStat {judgedBrain with scores :=
          {judgedBrain.scores with anticipation := {assessment with evidence := []}}} &&
        !groundedBrainStat {judgedBrain with scores :=
          {judgedBrain.scores with anticipation := {assessment with evidence := ["missing"]}}}) "six grounded rubrics"
    it "judgment rejects mismatched revisions and missing execution evidence" do
      LSpec.expect (!groundedBrainStat {judgedBrain with executions := []} &&
        !groundedBrainStat {judgedBrain with candidateRevision := "unreviewed"} &&
        !groundedBrainStat {judgedBrain with executions := [comparedRun, comparedRun]} &&
        !groundedBrainStat {judgedBrain with parent := ⟨.call, ""⟩}) "evidence identity"
    it "approved and rejected judgments append without replacing history" do
      let rejected := {judgedBrain with id := "review-2", verdict := .criticize "late reminder", feedback := "revise anticipation timing"}
      LSpec.expect (decide (RecordedJudgment rejected [judgedBrain] [judgedBrain, rejected] ∧
        ¬ RecordedJudgment rejected [judgedBrain] [rejected] ∧
        RecordedJudgment judgedBrain [] [judgedBrain])) "append-only history"
    it "scores never bypass persistence executable checks or stale-base checks" do
      LSpec.expect (decide (JudgeMayAccept judgedBrain true true true ∧
        ¬ JudgeMayAccept judgedBrain false true true ∧
        ¬ JudgeMayAccept judgedBrain true false true ∧
        ¬ JudgeMayAccept judgedBrain true true false ∧
        ¬ JudgeMayAccept {judgedBrain with verdict := .criticize "regression", feedback := "fix"} true true true)) "acceptance gates"
    it "execution slots allow repeated agency types and later change types" do
      let p : SlotPolicy := ⟨.one, .five⟩
      LSpec.expect (validAllocation p [(.two,.worker .slow),(.three,.worker .slow)] &&
        validAllocation p [(.two,.worker .fast)] &&
        !validAllocation p [(.two,.worker .slow),(.two,.worker .fast)]) "slot identity"
    it "fast and RSI reservations cannot be borrowed by ordinary work" do
      let p : SlotPolicy := ⟨.one, .five⟩
      LSpec.expect (!validAllocation p [(.one,.worker .slow)] &&
        !validAllocation p [(.five,.worker (.code .skills))] &&
        !validAllocation p [(.two,.judge)] &&
        !validAllocation ⟨.one,.one⟩ []) "reserved capacity"
    it "do and ordinary coding each have one concurrent allocation" do
      let p : SlotPolicy := ⟨.one, .five⟩
      LSpec.expect (!validAllocation p [(.two,.worker .computerUse),(.three,.worker .computerUse)] &&
        !validAllocation p [(.two,.worker (.code .skills)),(.three,.worker (.code .sapps))] &&
        validAllocation p [(.two,.worker (.code .sapps)),(.five,.worker (.code .brain))]) "concurrency caps"
    it "RSI releases its slot before judging and queues competing work" do
      let p : SlotPolicy := ⟨.one, .five⟩
      LSpec.expect (decide (
        AllocationReceipt p [(.five,.worker (.code .brain))] .judge none true ∧
        AllocationReceipt p [] .judge (some .five) false ∧
        ¬ AllocationReceipt p [] .judge none true ∧
        ¬ AllocationReceipt p [(.five,.judge)] (.worker (.code .brain)) (some .five) false)) "RSI handoff"
    it "brain coding and judge never resume an earlier session" do
      LSpec.expect (decide (
        RsiSession (.worker (.code .brain)) none ∧ RsiSession .judge none ∧
        ¬ RsiSession (.worker (.code .brain)) (some "old") ∧
        ¬ RsiSession .judge (some "old") ∧
        RsiSession (.worker (.code .skills)) (some "old"))) "fresh RSI"
    it "judge scope is brain only" do
      LSpec.expect (decide (ReviewScope .brain true true ∧ ReviewScope .skills true false ∧
        ReviewScope .sapps true false ∧ ¬ ReviewScope .skills true true ∧ ¬ ReviewScope .brain true false ∧ ReviewScope .brain false false)) "review scope"
    it "brain review allows three total candidates" do
      LSpec.expect (decide (BrainReviewNext 1 true false .revise ∧
        BrainReviewNext 2 false false .revise ∧ BrainReviewNext 3 true false .stop ∧
        BrainReviewNext 3 true true .accept ∧ BrainReviewNext 4 true true .stop ∧
        BrainReviewNext 0 true true .stop ∧ ¬ BrainReviewNext 1 false true .accept)) "candidate budget"
    it "brain acceptance commits only the exact reviewed file" do
      let review : FileReview := ⟨System.FilePath.mk "brain.hs", some "old", "new", "diff", .brain⟩
      LSpec.expect (decide (BrainCommitted review (some "old") true true (some "new") (some "commit") [review.path] ∧
        ¬ BrainCommitted review (some "old") true true (some "other") (some "commit") [review.path] ∧
        ¬ BrainCommitted review (some "old") true true (some "new") none [] ∧
        ¬ BrainCommitted review (some "old") true true (some "new") (some "commit") [review.path, System.FilePath.mk "prompts.toml"] ∧
        BrainCommitted review (some "concurrent") true true (some "concurrent") none [] ∧
        BrainCommitted review (some "old") true false (some "old") none [] ∧
        BrainCommitted review (some "old") false true (some "old") none [])) "exact commit"
    it "initialization creates and verifies the first required brain" do
      LSpec.expect (decide (BrainInitialized initialBrainRevision passingBrainChecks 1 (.ready initialBrainRevision) ∧
        ¬ BrainInitialized initialBrainRevision passingBrainChecks 0 (.ready initialBrainRevision))) "required initialization"
    it "all twelve executable methods are required" do
      let missing := passingBrainChecks.filter (fun c => c.1 != .pulse)
      let rejected := passingBrainChecks.map (fun c => if c.1 == .callSolver then (c.1,false) else c)
      LSpec.expect (executableContractPassed passingBrainChecks &&
        !executableContractPassed missing && !executableContractPassed rejected &&
        !executableContractPassed []) "executable coverage"
    it "failed initialization cannot expose a ready fallback" do
      LSpec.expect (decide (BrainInitialized initialBrainRevision [] 1 (.failed "contract failed") ∧
        ¬ BrainInitialized initialBrainRevision [] 1 (.ready initialBrainRevision))) "initialization failure"
    it "restart preserves the maintained brain and never rewrites the template" do
      LSpec.expect (decide (BrainRestarted (.present learnedBrainRevision) passingBrainChecks 0 (.ready learnedBrainRevision) ∧
        ¬ BrainRestarted (.present learnedBrainRevision) passingBrainChecks 1 (.ready initialBrainRevision))) "restart policy"
    it "missing or invalid established brain reports failure" do
      LSpec.expect (decide (BrainRestarted .missing [] 0 (.failed "missing brain.hs") ∧
        BrainRestarted (.present learnedBrainRevision) [] 0 (.failed "invalid brain.hs") ∧
        ¬ BrainRestarted .missing [] 0 (.ready initialBrainRevision) ∧
        ¬ BrainRestarted (.present learnedBrainRevision) [] 0 (.ready initialBrainRevision))) "no regeneration"
    it "policy dispatch invokes only the active brain" do
      LSpec.expect (decide (BrainPolicyOnly (.ready learnedBrainRevision) (.invokeActive "learned") 1 ∧
        ¬ BrainPolicyOnly (.ready learnedBrainRevision) (.invokeActive "initial") 1 ∧
        BrainPolicyOnly (.failed "unavailable") .rejectUnavailable 0)) "policy ownership"
    it "rejected invalid and stale upgrades retain the verified revision" do
      LSpec.expect (decide (BrainUpgrade initialBrainRevision learnedBrainRevision passingBrainChecks false true initialBrainRevision ∧
        BrainUpgrade initialBrainRevision learnedBrainRevision [] true true initialBrainRevision ∧
        BrainUpgrade initialBrainRevision learnedBrainRevision passingBrainChecks true false initialBrainRevision)) "upgrade rejection"
    it "approved verified upgrade activates exactly the candidate" do
      LSpec.expect (decide (BrainUpgrade initialBrainRevision learnedBrainRevision passingBrainChecks true true learnedBrainRevision ∧
        ¬ BrainUpgrade initialBrainRevision learnedBrainRevision passingBrainChecks true true initialBrainRevision)) "upgrade activation"
    it "11:15 reminder becomes eligible using pulse time" do
      LSpec.expect (decide (¬ EventEligible 40499999 scheduledReminder ∧ EventEligible 40500000 scheduledReminder)) "due time"
    it "ignore, defer and direct reply launch no LLM" do
      LSpec.expect (decide (NoWake .ignore 0 ∧ ¬ NoWake .ignore 1 ∧
        NoWake (.defer 40600000) 0 ∧ ¬ NoWake (.defer 40600000) 1 ∧
        NoWake (.act (.autoReply "reminder")) 0)) "wake policy"
    it "sapp event carries app, hook and record identity" do
      let event := {scheduledReminder with id := "app-event", parent := ⟨.sapp,"review-app"⟩, payload := .sappReasoningRequested "review-app" "new-forms" ["form-1"]}
      LSpec.expect (decide (EventEligible 40500000 event ∧ event.parent.parent_id = "review-app")) "hook event"
    it "claim records processing before another pulse can claim" do
      LSpec.expect (decide (Claimed 40500000 "attempt-1" scheduledReminder claimedReminder ∧
        ¬ EventEligible 40500001 claimedReminder)) "claim lifecycle"
    it "heartbeat extends the matching unexpired attempt" do
      let renewed := {claimedReminder with heartbeatAt := some 40550000, updatedAt := 40550000, leaseUntil := some 40610000}
      LSpec.expect (decide (Heartbeat 40550000 "attempt-1" claimedReminder renewed ∧
        ¬ Heartbeat 40550000 "old-attempt" claimedReminder renewed ∧
        ¬ MayRetry 40560001 renewed true 3)) "lease renewal"
    it "expiry requires stopped execution and available retries" do
      LSpec.expect (decide (MayRetry 40560000 claimedReminder true 3 ∧
        ¬ MayRetry 40560000 claimedReminder false 3 ∧
        ¬ MayRetry 40559999 claimedReminder true 3 ∧
        ¬ MayRetry 40560000 claimedReminder true 1)) "retry gate"
    it "retry uses a new attempt and rejects late completion" do
      let pending := {claimedReminder with status := .pending, nextRetryAt := some 40600000}
      let next := {pending with status := .processing, nextRetryAt := none, attemptCount := 2, attemptId := some "attempt-2", startedAt := some 40600000, heartbeatAt := some 40600000, updatedAt := 40600000, leaseUntil := some 40660000}
      LSpec.expect (decide (Claimed 40600000 "attempt-2" pending next ∧
        ¬ MayFinish next "attempt-1" ∧ MayFinish next "attempt-2")) "attempt ownership"
    it "defer retains event until the next eligible time" do
      let pending := {claimedReminder with status := .pending, updatedAt := 40510000, nextRetryAt := some 40600000, leaseUntil := none}
      LSpec.expect (decide (Deferred 40510000 40600000 "attempt-1" claimedReminder pending ∧
        ¬ EventEligible 40599999 pending ∧ EventEligible 40600000 pending)) "defer"
    it "failure retains identity, error and finish time across restart" do
      let failed := {claimedReminder with status := .failed, updatedAt := 40560000, finishedAt := some 40560000, lastError := some "timeout", leaseUntil := none}
      LSpec.expect (decide (EventFailed 40560000 "attempt-1" "timeout" claimedReminder failed ∧
        RestartedEvents [failed] [failed] ∧
        ¬ RestartedEvents [failed] [claimedReminder] ∧ ¬ EventEligible 40600000 failed)) "failed event"
    it "ignored and completed events have a finish timestamp" do
      let ignored := {claimedReminder with status := .ignored, updatedAt := 40510000, finishedAt := some 40510000, leaseUntil := none}
      LSpec.expect (decide (EventFinished 40510000 "attempt-1" .ignored claimedReminder ignored ∧
        ¬ EventFinished 40510000 "attempt-1" .completed claimedReminder ignored)) "completion"
    it "attempt counter cannot wrap" do
      let exhausted := {scheduledReminder with attemptCount := 4294967295}
      LSpec.expect (decide (¬ Claimed 40500000 "attempt-1" exhausted claimedReminder)) "counter overflow"
    it "a missing worker turn cannot satisfy the harness check" do
      let actual := LlmHarness.inspect [] 2 "do" "Prepare a listing" true
      LSpec.expect (!actual.isOk) "accepted missing worker evidence"
    it "blank text is rejected" do
      letI : Decidable (AcceptedText "  ") := by unfold AcceptedText; infer_instance
      TestEnv.assertRequirement "blank" (¬ AcceptedText "  ")
    it "ignored impulse cannot produce a worker" do
      letI : Decidable (IgnoredImpulse 204 0 false) := by unfold IgnoredImpulse; infer_instance
      TestEnv.assertRequirement "no worker" (IgnoredImpulse 204 0 false)
    it "resuming a slow worker awaits while new computer work submits" do
      letI : Decidable (DispatchMode (.resume .slow "s4") .awaitReply) := by unfold DispatchMode; infer_instance
      letI : Decidable (DispatchMode (.start .computerUse) .submit) := by unfold DispatchMode; infer_instance
      TestEnv.assertRequirement "dispatch" (DispatchMode (.resume .slow "s4") .awaitReply ∧ DispatchMode (.start .computerUse) .submit)
    it "ambiguous and one-form corrections preserve the saved revision" do
      let changed := {pref with value := ⟨"listing forms","correspondence address"⟩}
      letI : Decidable (CorrectPreference .clarify pref pref "") := by unfold CorrectPreference; infer_instance
      letI : Decidable (CorrectPreference .thisCall pref changed "") := by unfold CorrectPreference; infer_instance
      TestEnv.assertRequirement "scope" (CorrectPreference .clarify pref pref "" ∧ ¬ CorrectPreference .thisCall pref changed "")
    it "activation requires passing the contract and judge within three candidates" do
      let allowed (n : Nat) (passed : Bool) (v : Verdict) : Bool := by
        letI : DecidableEq Verdict := fun a b => by cases a <;> cases b <;> simp <;> infer_instance
        letI : Decidable (MayActivate config n passed v) := by unfold MayActivate; infer_instance
        exact decide (MayActivate config n passed v)
      LSpec.expect (allowed 3 true .approve && !allowed 4 true .approve &&
        !allowed 1 false .approve && !allowed 1 true (.criticize "revise")) "activation gate"
    it "a repeated episode id appends a follow-up parented to the previous record" do
      let ep (id : String) (p : ParentRef) : Entry Episode :=
        {id := id, parent := p, revision := ⟨1, by decide⟩, causedBy := some "call-a", value := ⟨1, "met", #[]⟩}
      let first := ep "call-a" ⟨.call, "call-a"⟩
      let follows (h : History) (proposal entry : Entry Episode) : Bool := by
        letI : Decidable (EpisodeFollowUp h proposal entry) := by unfold EpisodeFollowUp; split <;> infer_instance
        exact decide (EpisodeFollowUp h proposal entry)
      LSpec.expect (follows [first] first (ep "call-a.1" ⟨.episode, "call-a"⟩) && !follows [first] first first &&
        follows [] first first) "episode follow-up"
    it "a prompts candidate revises exactly one known role" do
      let file : PromptFile := ⟨[("code","a"),("fast","b")],[("shared","p")]⟩
      let ok (after : PromptFile) (role : String) : Bool := by
        letI : Decidable (PromptCandidate file after role "x") := by unfold PromptCandidate RoleRevision; infer_instance
        exact decide (PromptCandidate file after role "x")
      LSpec.expect (ok ⟨[("code","x"),("fast","b")],[("shared","p")]⟩ "code" &&
        !ok ⟨[("code","x"),("fast","b")],[("shared","q")]⟩ "code" &&
        !ok ⟨[("code","x"),("fast","x")],[("shared","p")]⟩ "code" && !ok file "judge") "prompt candidate"
    it "a code reply succeeds only when its unfenced JSON decodes" do
      let decode := fun (t : String) => (Json.parse t).toOption
      let fenced := "```json\n{\"result\":\"ok\"}\n```"
      let accepted (raw : String) (ok : Bool) : Bool := by
        letI : Decidable (CodeReplyAccepted decode raw ok) := by unfold CodeReplyAccepted; infer_instance
        exact decide (CodeReplyAccepted decode raw ok)
      LSpec.expect (unfence fenced == "{\"result\":\"ok\"}" && unfence " {\"a\":1} " == "{\"a\":1}" &&
        accepted fenced true && accepted "{\"a\":1}" true && !accepted "not json" true && accepted "not json" false) "code reply"
    it "mutation history distinguishes absent values from existing JSON null" do
      let added : MutationLog.DiffRecord :=
        ⟨1, "1", 0, .ontology, ⟨false, Lean.Json.null⟩, ⟨.add, some Lean.Json.null⟩⟩
      let removed : MutationLog.DiffRecord :=
        ⟨2, "2", 0, .ontology, ⟨true, Lean.Json.null⟩, ⟨.remove, none⟩⟩
      LSpec.expect (MutationLog.validRecord added && MutationLog.validRecord removed &&
        !MutationLog.validRecord { added with before := ⟨true, Lean.Json.null⟩ } &&
        !MutationLog.validRecord { removed with before := ⟨false, Lean.Json.null⟩ }) "presence semantics"
    it "mutation history rejects semantic no-ops and invalid sequence identity" do
      let changed : MutationLog.DiffRecord :=
        ⟨2, "2", 0, .state, ⟨true, Lean.Json.null⟩, ⟨.replace, some (.bool true)⟩⟩
      LSpec.expect (MutationLog.validRecord changed &&
        !MutationLog.validRecord { changed with patch := ⟨.replace, some Lean.Json.null⟩ } &&
        !MutationLog.validRecord { changed with tx := "other" } &&
        !MutationLog.validRecord { changed with seq := 0, tx := "0" }) "record identity and no-op"
    it "submitted work needs a matching Location" do
      let request : Step := {action := "request", path := "/v1/calls", statuses := [202], id := "c17"}
      let json := "{\"call_id\":\"c17\",\"state\":\"queued\",\"log\":[],\"result\":null}"
      LSpec.expect ((verifyReply request ⟨202,some "/v1/calls/c17",json⟩).isOk) "valid receipt rejected"
      LSpec.expect ((verifyReply request ⟨202,none,json⟩).isOk == false) "bad receipt accepted"
    it "result checks exclude request echoes in the log" do
      let step : Step := {action := "wait", statuses := [200], has := ["24 Cedar Lane"]}
      let json := "{\"call_id\":\"c17\",\"state\":\"succeeded\",\"log\":[\"24 Cedar Lane\"],\"result\":\"8 Office Road\"}"
      LSpec.expect (!(verifyReply step ⟨200,none,json⟩).isOk) "wrong form passed"
  ) []

def transportCheck (port : UInt16) : IO UInt32 := do
  let lean ← IO.appPath
  let file ← IO.FS.realPath "modules/microservices/localhost/sapi4agent/sapi4agent.test.lean"
  IO.FS.withTempDir fun folder => do
    let cmd := #["--run",file.toString,"--echo-child",toString port]
    let s : Service := ⟨lean.toString,cmd,folder,port,← IO.mkRef none,← IO.mkRef 0,"transport",← IO.mkRef 0,← IO.mkRef ""⟩
    try
      for _ in [0:2] do
        start s
        let reply ← send port {action := "request", method := "POST", path := "/probe", body := "check UTF-8 ✓"}
        unless reply.code == 200 && reply.body == "ok" do throw (IO.userError "invalid echo")
        halt s
      IO.println "PASS transport check: launched, posted, restarted, posted, stopped"
      return 0
    finally
      halt s

/- Focused executable checks. Resume checks worker session IDs; boundary scenarios use
   controlled worker responses so approval, rejection and stale approval are repeatable. -/
def check (ok : Bool) (why : String) : IO Unit :=
  unless ok do throw (IO.userError why)

def callHTTP (s : Service) (id text : String) (operation := "") : IO Json := do
  let create := operation.isEmpty
  let body := if text.isEmpty then "" else (Json.mkObj [("text",toJson text)]).compress
  let step : Step := {
    action := "request", method := "POST", key := if create then id else "",
    path := if create then "/v1/calls" else s!"/v1/calls/{id}/{operation}", body, statuses := [200,202] }
  let r ← send s.port step
  check (step.statuses.contains r.code) s!"{step.path} failed: {r.body}"
  IO.ofExcept (Json.parse r.body)

partial def readShared (p : System.FilePath) (attempt : Nat := 0) : IO String := do
  try IO.FS.readFile p
  catch err =>
    if attempt < 24 && System.Platform.isWindows then
      IO.sleep 20
      readShared p (attempt + 1)
    else throw err
def readJsonFile (p : System.FilePath) : IO Json := do
  IO.ofExcept (Json.parse (← readShared p))
def readLines (p : System.FilePath) : IO (List Json) := do
  let content ← readShared p
  ((content.splitOn "\n").filter (!·.trimAscii.isEmpty)).mapM (fun line => IO.ofExcept (Json.parse line))

def withBlockedWrites (path : System.FilePath) (action : IO Unit) : IO Unit := do
  let escaped := path.toString.replace "'" "''"
  let script := "$snapshotLock = [System.IO.File]::Open('" ++ escaped ++
    "',[System.IO.FileMode]::Open,[System.IO.FileAccess]::Read,[System.IO.FileShare]::Read); " ++
    "[Console]::Out.WriteLine('locked'); [Console]::Out.Flush(); [Console]::In.ReadLine() | Out-Null; $snapshotLock.Dispose()"
  let (input,child) ← (← IO.Process.spawn {cmd := "powershell.exe", args := #["-NoProfile","-NonInteractive","-WindowStyle","Hidden","-Command",script], stdin := .piped,stdout := .piped,stderr := .inherit}).takeStdin
  try
    let ready ← TestEnv.withTimeout 10000 child.stdout.getLine
    check (ready.trimAscii.toString == "locked") "cannot acquire snapshot write-exclusion fixture"
    let denied ← try
      IO.FS.withFile path .append fun _ => pure ()
      pure false
    catch _ => pure true
    check denied "OS fixture did not actually prevent writing the snapshot"
    action
  finally
    try input.putStrLn ""; input.flush catch _ => pure ()
    discard child.wait

def waitCall (s : Service) (id state : String) : IO Unit := do
  let ready ← TestEnv.waitFor 240000 do
    let reply ← send s.port {action := "request", path := s!"/v1/calls/{id}"}
    check (reply.code == 200) s!"unknown call {id}"
    let call ← IO.ofExcept (Json.parse reply.body)
    let phase := LlmHarness.field call "state"
    if phase == "failed" && phase != state then throw (IO.userError s!"{id} failed: {call.compress}")
    if state == "waiting-input" then
      let result ← IO.ofExcept (call.getObjValAs? (Option String) "result")
      return phase == "running" && result.isSome
    return phase == state
  check ready s!"{id} did not reach {state}"

def workerProof (s : Service) (id : String) (fresh : Bool) : IO (String × LlmHarness.Proof) := do
  let gen ← s.generation.get
  let proof ← LlmHarness.proveTurn s.folder gen id "do" fresh
  return (proof.session, proof)

def checkResumeOwnership (s : Service) : IO Unit := do
  let a := "Open the fixture listing form. Wait for the missing listing ID before filling it."
  let c := "Open the second fixture listing form."
  discard <| callHTTP s "owner-a" a
  waitCall s "owner-a" "waiting-input"
  let (first, _) ← workerProof s "owner-a" true
  discard <| callHTTP s "queued-c" c
  waitCall s "queued-c" "queued"
  for id in ["queued-c","owner-a"] do
    discard <| callHTTP s id "" "stop"
    waitCall s id "stopped"
  discard <| callHTTP s "owner-b" "Prepare listing B-31. Property address 17 Cedar Way. Return only the listing ID and property address."
  waitCall s "owner-b" "succeeded"
  let (second, _) ← workerProof s "owner-b" true
  check (first != second) "call B used A's thread"
  -- A new generation also makes the evidence for A's resumed turn unambiguous.
  halt s
  start s
  for (id, name, fresh) in [("owner-a","A-51",false),("queued-c","C-72",true)] do
    let pending := s!"Continue with listing ID {name}. The property address is 47 Birch Row. Return just the listing ID."
    discard <| callHTTP s id pending "follow-up"
    discard <| callHTTP s id "" "resume"
    waitCall s id "succeeded"
    let (sid, proof) ← workerProof s id fresh
    check (if fresh then sid != first && sid != second else sid == first) s!"wrong resume target for {id}"
    let original := if fresh then c else a
    check (proof.packet.contains original && proof.packet.contains pending && proof.answer.contains name)
      s!"{id} did not continue with its request and pending text"
  let mine := (← readLines (s.folder / "episodic.jsonl")).filter (LlmHarness.field · "causedBy" == "owner-a")
  let some last := mine.getLast? | throw (IO.userError "no episode for resumed A")
  let parent ← IO.ofExcept (last.getObjVal? "parent")
  let origin ← IO.ofExcept (last.getObjVal? "provenance")
  check (mine.length ≥ 2 && LlmHarness.field parent "parent_type" == "episode" &&
    LlmHarness.field origin "session" == first) "resumed episode not appended with latest session"
  let calls ← IO.ofExcept ((← readJsonFile (s.folder / "state.json")).getObjValAs? (List Json) "calls")
  let worker := ((calls.find? (LlmHarness.field · "call_id" == "owner-a")).map (LlmHarness.field · "worker")).getD ""
  check ((origin.getObjVal? "model").toOption == some (if worker == "fast" then Json.str "mock-fast" else Json.null))
    s!"episode model does not match {worker} profile"
  -- A session belongs to its harness: after harness.toml links another file, resume starts fresh.
  discard <| callHTTP s "owner-d" a
  waitCall s "owner-d" "waiting-input"
  let (before, _) ← workerProof s "owner-d" true
  discard <| callHTTP s "owner-d" "" "stop"
  waitCall s "owner-d" "stopped"
  let harnesses := s.folder / "harnesses"
  IO.FS.writeFile (harnesses / "other.toml") (← IO.FS.readFile (harnesses / "mock.toml"))
  IO.FS.writeFile (harnesses / "harness.toml") "use = \"other.toml\"\n"
  discard <| callHTTP s "owner-d" "Continue with listing ID D-64. The property address is 9 Elm Court. Return just the listing ID." "follow-up"
  discard <| callHTTP s "owner-d" "" "resume"
  waitCall s "owner-d" "succeeded"
  let (after, _) ← workerProof s "owner-d" true
  let switched := ((← readLines (s.folder / "episodic.jsonl")).filter (LlmHarness.field · "causedBy" == "owner-d")).getLast?
  check (after != before && (switched.bind (·.getObjVal? "provenance" |>.toOption)).map (LlmHarness.field · "adapter") == some "other")
    "resume reused a session from the previously linked harness"
  IO.FS.writeFile (harnesses / "harness.toml") "use = \"mock.toml\"\n"
  IO.println "PASS resume ownership: A reused its thread after B; sessionless C started fresh with pending text"

def demoBrain (source reply : String) : String :=
  source.replace "  L.putStr (encode (defaultBrain (T.pack m) input))"
    (String.intercalate "\n" [
      "  if m == \"retrieve\" then L.writeFile \"observed.json\" bytes else pure ()",
      "  if m == \"preparePrompt\" then L.writeFile \"prepared.json\" (encode (defaultBrain (T.pack m) input)) else pure ()",
      "  if m == \"autoReply\"",
      "    then putStr (show " ++ (toJson reply).compress ++ ")",
      "    else L.putStr (encode (defaultBrain (T.pack m) input))"])

def checkReview (s : Service) : IO Unit := do
  let target := s.folder / "brain.hs"
  let initialized ← IO.FS.readFile target
  check (initialized.contains "  L.putStr (encode (defaultBrain (T.pack m) input))") "cannot instrument initialized brain entrypoint"
  let old := ((demoBrain initialized "old pong").trimAsciiEnd.toString).replace "\n" "\r\n"
  let baseNext := (demoBrain initialized "approved pong").trimAsciiEnd.toString
  halt s
  IO.FS.writeFile target old
  start s
  let ping := fun id answer => do
    let r ← callHTTP s id "ping"
    check (LlmHarness.field r "result" == answer) s!"{id} returned {r.compress}"
  ping "before" "old pong"
  for (id, state, verdict) in [("reject","failed","reject"),("stale","failed","stale"),("approve","succeeded","approve")] do
    let before ← IO.FS.readFile target
    let oldHead ← IO.Process.output {cmd := "git", args := #["rev-parse","--verify","HEAD"], cwd := some s.folder}
    let next := baseNext ++ s!"\n-- {verdict} revision\n"
    IO.FS.writeFile (s.folder / "candidate.hs") next
    discard <| callHTTP s id s!"Update brain: {verdict} revision"
    waitCall s id state
    let packets := (← readLines (s.folder / "judge.jsonl")).filter
      (fun j => ((j.getObjVal? "review").toOption.bind (fun r => (r.getObjValAs? String "after").toOption)) == some next)
    check (!packets.isEmpty && packets.length ≤ 3) s!"unexpected judge attempts for {id}"
    if let some p := packets.head? then
      let review ← IO.ofExcept (p.getObjVal? "review")
      check (LlmHarness.field review "path" == "brain.hs" && LlmHarness.field review "before" == before &&
        LlmHarness.field review "after" == next) s!"{id}: judge did not see the actual file transition"
      let diff := LlmHarness.field review "diff"
      check (diff.contains "@@" && diff.contains "-    then putStr (show \"old pong\")" &&
        diff.contains "+    then putStr (show \"approved pong\")") s!"{id}: missing unified change"
      -- Apply the exact reviewed patch to a clean copy and compare the full file.
      IO.FS.withTempDir fun copy => do
        IO.FS.writeFile (copy / "brain.hs") before
        IO.FS.writeFile (copy / "review.diff") diff
        let applied ← IO.Process.output {cmd := "git", args := #["-c","core.autocrlf=false","apply","--binary","review.diff"], cwd := some copy}
        check (applied.exitCode == 0) s!"judge diff did not apply: {applied.stderr}"
        let actual ← IO.FS.readFile (copy / "brain.hs")
        check (actual == next) s!"judge diff produced different contents: {repr actual}; expected {repr next}"
    let expected := if id == "approve" then next else if id == "stale" then before ++ "-- external edit\n" else before
    check ((← IO.FS.readFile target) == expected) s!"{id}: wrong active source"
    if id == "approve" then
      let paths ← IO.Process.output {cmd := "git", args := #["show","--format=","--name-only","HEAD"], cwd := some s.folder}
      check (paths.exitCode == 0 && paths.stdout.trimAscii.toString == "brain.hs") "accepted commit contains wrong paths"
      let committed ← IO.Process.output {cmd := "git", args := #["show","HEAD:brain.hs"], cwd := some s.folder}
      check (committed.exitCode == 0 && committed.stdout == next) "accepted commit differs from reviewed brain bytes"
    if id == "stale" then
      let head ← IO.Process.output {cmd := "git", args := #["rev-parse","--verify","HEAD"], cwd := some s.folder}
      check (head.exitCode == oldHead.exitCode && head.stdout == oldHead.stdout) "stale candidate changed commit"
      let blocked ← send s.port {action := "request", method := "POST", path := "/v1/calls", key := "stale-integrity", body := "{\"text\":\"ping\"}"}
      check (blocked.code ≥ 400 && blocked.body.contains "verified active revision") "new call used an externally modified active brain"
      check ((← IO.FS.readFile target) == expected) "integrity rejection changed external source"
      halt s
      start s
    ping (id ++ "-ping") (if id == "approve" then "approved pong" else "old pong")
  IO.println "PASS reviewed brain: rejection and stale approval preserved the active version; approved patch changed ping"

def checkMemoryRoundTrip (s : Service) : IO Unit := do
  discard <| callHTTP s "remember" "Record a future lease hypothesis"
  let prepared ← readJsonFile (s.folder / "prepared.json")
  let proof ← LlmHarness.proveTurn s.folder (← s.generation.get) "remember" "fast" true
  check (proof.packet == LlmHarness.field prepared "body") "service altered brain-owned prompt body"
  let logged := (← readLines (s.folder / "episodic.jsonl")).find? (fun j => LlmHarness.field j "id" == "remember")
  let some episode := logged | throw (IO.userError "no episode for remember")
  let value ← IO.ofExcept (episode.getObjVal? "value")
  check ((← IO.ofExcept (value.getObjValAs? (List String) "tags")) == ["review","leasing"]) "lost episode tags"
  let origin ← IO.ofExcept (episode.getObjVal? "provenance")
  check (LlmHarness.field origin "adapter" == "mock" && LlmHarness.field origin "model" == "mock-fast" &&
    LlmHarness.field origin "session" == proof.session) "episode provenance lacks adapter, model or session"
  let expectations ← IO.ofExcept (fromJson? (← readJsonFile (s.folder / "anticipatory.json")) : Except String (List Json))
  let some e := expectations.find? (fun j => LlmHarness.field j "id" == "future-lease")
    | throw (IO.userError "no saved expectation")
  let expected ← IO.ofExcept <| Json.parse "{\"kind\":\"hypothesis\",\"meaning\":\"Lease renewal is likely\",\"relevance\":{\"kind\":\"window\",\"fromMs\":4000000000000,\"untilMs\":4100000000000},\"due\":4090000000000}"
  check ((← IO.ofExcept (e.getObjVal? "value")) == expected) "expectation fields changed"
  halt s
  start s
  discard <| callHTTP s "probe" "ping"
  let packet ← readJsonFile (s.folder / "observed.json")
  let memory ← IO.ofExcept (packet.getObjVal? "context" >>= (·.getObjVal? "memory"))
  for (key,record) in [("episodic",episode),("anticipatory",e)] do
    let records ← IO.ofExcept <| memory.getObjValAs? (List Json) key
    check (records.contains record) s!"{key} changed across restart"
  IO.println "PASS memory round trip: tags, hypothesis kind, relevance window and due time survived restart"

def focused (port : UInt16) (cmd : System.FilePath) (reviewOnly := false) : IO UInt32 := do
  let exe ← IO.FS.realPath cmd
  IO.FS.withTempDir fun folder => do
    LlmHarness.seed folder false
    IO.FS.writeFile (folder / "service.path") exe.toString
    let s : Service := ⟨exe.toString,#["serve",".",toString port],folder,port,← IO.mkRef none,← IO.mkRef 0,
      "focused",← IO.mkRef 0,← IO.mkRef ""⟩
    try
      start s
      unless reviewOnly do checkResumeOwnership s
      checkReview s
      checkMemoryRoundTrip s
      return 0
    finally halt s

def checkPeriodic (s : Service) : IO Unit := do
  let stats := s.folder / "brain_stat.jsonl"
  let completed ← TestEnv.waitFor 240000 do
    if !(← stats.pathExists) then return false
    let history ← readLines stats
    let review ← readJsonFile (s.folder / "review.json")
    return !history.isEmpty && (review.getObjVal? "pending").toOption == some Json.null
  check completed "independent periodic review was not persisted"
  let logs ← readLines (s.folder / "llmharness-judge.jsonl")
  check (logs.length == 1) "periodic tick spawned duplicate judge sessions"
  let some log := logs.head? | throw (IO.userError "missing periodic judge")
  check ((log.getObjValAs? Bool "resumed").toOption == some false) "periodic judge resumed an old session"
  let task ← IO.ofExcept (Json.parse (((LlmHarness.field log "packet").trimAscii.toString.splitOn "\n").getLast!.trimAscii.toString))
  check (LlmHarness.field task "mode" == "periodic") "judge did not run independently of candidate review"
  check ((LlmHarness.field task "instructions").contains "MANIFEST-JUDGE-OWNER" &&
    !(LlmHarness.field log "packet").contains "FORBIDDEN-PROMPTS-JUDGE") "judge instructions came from wrong owner"
  let packet ← IO.ofExcept (task.getObjVal? "packet")
  let fromCursor ← IO.ofExcept (packet.getObjValAs? Nat "fromCursor")
  let through ← IO.ofExcept (packet.getObjValAs? Nat "throughCursor")
  let review ← readJsonFile (s.folder / "review.json")
  check (fromCursor ≤ through && (review.getObjValAs? Nat "cursor").toOption == some through)
    "periodic cursor does not match captured packet"
  let due ← IO.ofExcept (review.getObjValAs? Nat "dueAt")
  check (due > 0) "periodic review did not advance due time"
  let history ← IO.FS.readFile stats
  check (history.contains "insufficient") "evidence gap assessment was not retained"
  let source ← IO.FS.readFile (s.folder / "brain.hs")
  halt s
  start s
  IO.sleep 1500
  check ((← IO.FS.readFile stats) == history) "restart duplicated completed periodic assessment"
  check ((← IO.FS.readFile (s.folder / "brain.hs")) == source) "no-update periodic review changed active source"
  check (!(← (s.folder / "llmharness-code.jsonl").pathExists)) "no-update periodic review launched coding"
  IO.println "PASS periodic runtime: independent fresh judge, evidence-gap persistence, cursor, coalescing and restart"
def checkPulse (s : Service) : IO Unit := do
  halt s
  let source := s.folder / "brain.hs"
  let original ← IO.FS.readFile source
  let marker := "defaultBrain method p = case method of"
  check (original.contains marker) "cannot instrument initialized pulse policy"
  let policy := "defaultBrain method p = if method == \"pulse\" && field p \"event\" /= Null then (case str (field (field p \"event\") \"id\") of { \"ignore-hook\" -> Null; \"defer-hook\" -> obj [\"reaction\" .= String \"defer\", \"retryAt\" .= (4100000000000 :: Integer)]; _ -> obj [\"text\" .= String \"ping\"] }) else case method of"
  IO.FS.writeFile source (original.replace marker policy)
  let parent := json% {parent_type: "sapp", parent_id: "pulse-app"}
  let hook := fun id => json% {id: $id, parent: $parent,
    payload: {kind: "sappReasoningRequested", sapp: "pulse-app", hook: $id, records: ["row-1"]},
    text: "ping", status: "pending", createdAt: 1, updatedAt: 1, attemptCount: 0}
  IO.FS.createDirAll (s.folder / "sapps" / "pulse-app")
  IO.FS.writeFile (s.folder / "sapps" / "pulse-app" / "hooks.json")
    (json% {sappId: "pulse-app", events: $([hook "ignore-hook",hook "defer-hook",hook "direct-hook"])}).compress
  let app := json% {kind: "sapps", id: "pulse-app", revision: 1, parent: {parent_type: "sapi", parent_id: "test"},
    value: {openPath: "/apps/pulse-app", hooksPath: "sapps/pulse-app/hooks.json"}}
  IO.FS.writeFile (s.folder / "ontology.json") (json% {sapps: $([app])}).compress
  let expectation := json% {kind: "anticipatory", id: "due-reminder", revision: 1,
    parent: {parent_type: "sapi", parent_id: "test"}, value: {kind: "plannedEvent", meaning: "ping", relevance: {kind: "atTime", atMs: 1}, due: 1}}
  IO.FS.writeFile (s.folder / "anticipatory.json") (toJson [expectation]).compress
  let expired := json% {id: "exhausted", parent: $parent, payload: {kind: "taskDue", task: "expired"},
    status: "processing", createdAt: 1, updatedAt: 1, attemptCount: 3, attemptId: "old-attempt", leaseUntil: 1}
  IO.FS.writeFile (s.folder / "events.json") (toJson [expired]).compress
  start s
  let readEvents := do IO.ofExcept (fromJson? (← readJsonFile (s.folder / "events.json")) : Except String (List Json))
  let complete ← TestEnv.waitFor 240000 do
    let events ← readEvents
    return [ ("ignore-hook","ignored"),("defer-hook","pending"),("direct-hook","completed"),
      ("expectation-due-reminder-1","completed"),("exhausted","failed") ].all fun (id,state) =>
        events.any (fun e => LlmHarness.field e "id" == id && LlmHarness.field e "status" == state &&
          (id != "defer-hook" || (e.getObjValAs? Nat "attemptCount").toOption == some 1))
  check complete "pulse did not complete hook/reminder lifecycle"
  let events ← readEvents
  for id in ["ignore-hook","defer-hook","direct-hook"] do
    let some e := events.find? (fun e => LlmHarness.field e "id" == id) | throw (IO.userError "missing hook")
    check ((e.getObjVal? "parent").toOption == some parent &&
      (e.getObjValAs? Nat "createdAt").toOption == some 1 &&
      (e.getObjValAs? Nat "attemptCount").toOption == some 1 && !(LlmHarness.field e "attemptId").isEmpty)
      "claim lost event identity or attempted twice"
  for role in ["fast","slow","do","code"] do
    check (!(← (s.folder / s!"llmharness-{role}.jsonl").pathExists)) "ignore/defer/direct pulse launched LLM"
  halt s
  let saved ← IO.FS.readFile (s.folder / "events.json")
  start s
  IO.sleep 1500
  check ((← IO.FS.readFile (s.folder / "events.json")) == saved) "restart lost deferred/failed/finished events or reclaimed them"
  IO.println "PASS pulse runtime: hook identity, reminder collection, ignore/defer/direct no-wake, exhausted retry and restart"
def checkPeriodicRetryAndUpdate (s : Service) : IO Unit := do
  halt s
  let sourcePath := s.folder / "brain.hs"
  let source ← IO.FS.readFile sourcePath
  let marker := "defaultBrain method p = "
  check (source.contains marker) "cannot instrument needUpdate policy"
  let active := source.replace marker (marker ++ "if method == \"needUpdate\" then Bool False else ")
  IO.FS.writeFile sourcePath active
  -- Hold the first candidate executable across contract-verification cleanup.
  -- The candidate only coordinates the OS fixture; assertions stay in Lean.
  let executableMarker := s.folder / "cleanup-executable"
  let lockedMarker := s.folder / "cleanup-locked"
  let executableLiteral := (toJson executableMarker.toString).compress
  let temporaryLiteral := (toJson (executableMarker.toString ++ ".tmp")).compress
  let lockedLiteral := (toJson lockedMarker.toString).compress
  let handshake := "  [m] <- getArgs\n  when (m == \"needUpdate\") $ do\n" ++
    "    seen <- doesFileExist " ++ executableLiteral ++ "\n    unless seen $ do\n" ++
    "      executable <- getExecutablePath\n      writeFile " ++ temporaryLiteral ++ " executable\n" ++
    "      renameFile " ++ temporaryLiteral ++ " " ++ executableLiteral ++ "\n" ++
    "      let awaitLock = do\n            locked <- doesFileExist " ++ lockedLiteral ++
    "\n            unless locked (threadDelay 10000 >> awaitLock)\n      awaitLock"
  check (active.contains "  [m] <- getArgs") "cannot instrument candidate cleanup fixture"
  IO.FS.writeFile (s.folder / "candidate.hs")
    ((if System.Platform.isWindows then active.replace "  [m] <- getArgs" handshake else active) ++ "\n-- reject revision\n")
  let oldReview ← readJsonFile (s.folder / "review.json")
  let cursor ← IO.ofExcept (oldReview.getObjValAs? Nat "cursor")
  IO.FS.writeFile (s.folder / "review.json") ((oldReview.setObjVal! "dueAt" (toJson (0 : Nat))).compress)
  IO.FS.writeFile (s.folder / "invalid-periodic") ""
  IO.FS.writeFile (s.folder / "periodic-request") ""
  let stats := s.folder / "brain_stat.jsonl"
  let originalStats ← IO.FS.readFile stats
  start s
  check (← TestEnv.waitFor 120000 ((s.folder / "invalid-seen").pathExists)) "invalid periodic output never exercised"
  IO.sleep 1500
  let pending ← readJsonFile (s.folder / "review.json")
  check ((pending.getObjValAs? Nat "cursor").toOption == some cursor &&
    (pending.getObjVal? "pending").toOption != some Json.null) "invalid judge advanced cursor or discarded pending packet"
  check ((← IO.FS.readFile stats) == originalStats) "invalid judgment entered history"
  halt s
  start s
  IO.sleep 1500
  let restarted ← readJsonFile (s.folder / "review.json")
  check ((restarted.getObjVal? "pending").toOption == (pending.getObjVal? "pending").toOption)
    "restart recaptured pending periodic packet"
  let cleanupLock ← IO.asTask (prio := .dedicated) do
    unless System.Platform.isWindows do
      IO.println "SKIP Windows executable-lock fixture on non-Windows host"
      return
    check (← TestEnv.waitFor 120000 executableMarker.pathExists) "candidate never announced compiled executable"
    let executable := System.FilePath.mk (← IO.FS.readFile executableMarker)
    let objectFile := (executable.parent.getD s.folder) / "Main.o"
    check (← objectFile.pathExists) "compiled object missing before cleanup fixture"
    withBlockedWrites executable do
      IO.FS.writeFile lockedMarker "locked"
      check (← TestEnv.waitFor 30000 (not <$> objectFile.pathExists)) "scratch cleanup never started under executable lock"
      IO.FS.writeFile (s.folder / "cleanup-started") "compiled object removed while executable handle held"
      IO.sleep 500
  IO.FS.writeFile (s.folder / "allow-valid") ""
  let finished ← TestEnv.waitFor 240000 do
    let history ← readLines stats
    let store ← readJsonFile (s.folder / "state.json")
    let calls ← IO.ofExcept (store.getObjValAs? (List Json) "calls")
    return history.any (fun e => LlmHarness.field e "kind" == "periodic" && LlmHarness.field e "decision" == "requestUpdate") &&
      calls.any (fun c => (LlmHarness.field c "call_id").startsWith "review-" && LlmHarness.field c "state" == "failed")
  check finished "grounded recommendation did not queue and review brain coding despite needUpdate false"
  discard (IO.ofExcept cleanupLock.get)
  let history ← readLines stats
  let candidates := history.filter (fun e => LlmHarness.field e "kind" == "candidate")
  let store ← readJsonFile (s.folder / "state.json")
  let calls ← IO.ofExcept (store.getObjValAs? (List Json) "calls")
  let reviewCalls := calls.filter (fun c => (LlmHarness.field c "call_id").startsWith "review-")
  let outcomes := reviewCalls.map fun c => Json.mkObj
    (["call_id","state","result","session"].map fun k => (k,LlmHarness.get c k))
  check (candidates.length == 3 && candidates.all (fun c => LlmHarness.field c "verdict" == "criticize"))
    s!"periodic candidate retry budget or rejected history differs: expected 3 criticize; actual count={candidates.length}, verdicts={candidates.map (fun c => LlmHarness.field c "verdict")}, calls={(toJson outcomes).compress}"
  check ((← IO.FS.readFile sourcePath) == active) "rejected periodic candidate activated"
  let coding ← readLines (s.folder / "llmharness-code.jsonl")
  check (coding.length == 3 && coding.all (fun c => (c.getObjValAs? Bool "resumed").toOption == some false))
    "periodic brain coding did not use three fresh sessions"
  let judging ← readLines (s.folder / "llmharness-judge.jsonl")
  check (judging.all (fun j => (j.getObjValAs? Bool "resumed").toOption == some false)) "judge reused a prior session"
  let review ← readJsonFile (s.folder / "review.json")
  let captured ← IO.ofExcept ((← IO.ofExcept (pending.getObjVal? "pending")).getObjVal? "packet")
  check ((review.getObjVal? "cursor").toOption == (captured.getObjVal? "throughCursor").toOption)
    "successful retry did not advance to captured boundary"
  IO.println "PASS periodic update: invalid output retained packet/cursor; restart retried; grounded recommendation bypassed needUpdate; three fresh rejected candidates preserved source"
/-<user>the maintained brain adds revises and deletes both mutable stores through full snapshots-/
def snapshotCheck (port : UInt16) (cmd : System.FilePath) (clearOnly := false) (invalidOnly := false) : IO UInt32 := do
  let fixture ← IO.ofExcept ((← LlmHarness.toml (LlmHarness.fixtureDir / "edge.toml")).getObjVal? "snapshot")
  let exe ← IO.FS.realPath cmd
  IO.FS.withTempDir fun folder => do
    LlmHarness.seed folder false
    let s : Service := ⟨exe.toString,#["serve",".",toString port],folder,port,← IO.mkRef none,← IO.mkRef 0,
      "snapshot",← IO.mkRef 0,← IO.mkRef ""⟩
    let ontology := folder / "ontology.json"
    let anticipatory := folder / "anticipatory.json"
    let readStores := do return (← readJsonFile ontology, ← readJsonFile anticipatory)
    let readEntries := do
      let (knowledge,future) ← readStores
      let entities ← IO.ofExcept (knowledge.getObjValAs? (List Json) "entities")
      let expectations ← IO.ofExcept (fromJson? future : Except String (List Json))
      return (entities,expectations)
    let assertRows := fun (wanted absent : List String) (entries : List Json) => do
      for id in wanted do check (entries.any (fun e => LlmHarness.field e "id" == id)) s!"snapshot lost included {id}"
      for id in absent do check (!entries.any (fun e => LlmHarness.field e "id" == id)) s!"snapshot retained omitted {id}"
    let failedCall := fun (id request : String) => do
      let reply ← send port {action := "request",method := "POST",path := "/v1/calls",key := id,body := (json% {text: $request}).compress}
      let body ← IO.ofExcept (Json.parse reply.body)
      check (reply.code ≥ 400 || LlmHarness.field body "state" == "failed") s!"{id}: invalid or failed-write snapshot silently succeeded: HTTP {reply.code} {reply.body}"
    try
      start s
      halt s
      let sourcePath := folder / "brain.hs"
      let source ← IO.FS.readFile sourcePath
      let base := source.replace "defaultBrain ::" "baseBrain ::" |>.replace "defaultBrain method p =" "baseBrain method p ="
      IO.FS.writeFile sourcePath (base ++ "\n" ++ LlmHarness.field fixture "policy")
      IO.FS.writeFile ontology (LlmHarness.field fixture "initial")
      IO.FS.writeFile anticipatory (LlmHarness.field fixture "anticipatory")
      let episode := LlmHarness.field fixture "episode" ++ "\n"
      let assessment := LlmHarness.field fixture "assessment" ++ "\n"
      IO.FS.writeFile (folder / "episodic.jsonl") episode
      IO.FS.writeFile (folder / "brain_stat.jsonl") assessment
      start s
      if invalidOnly then
        let before ← readStores
        for (id,request) in [("snapshot-bad","SNAPSHOT-BAD Return M-4"),("snapshot-missing","SNAPSHOT-MISSING Return M-9"),("snapshot-duplicate","SNAPSHOT-DUPLICATE Return M-10")] do
          failedCall id request
          check ((← readStores) == before) s!"{id}: rejected snapshot mutated previous data"
        withBlockedWrites anticipatory do
          failedCall "snapshot-write-fail" "SNAPSHOT-WRITEFAIL Return M-5"
          check ((← readStores) == before) "failed write changed previous snapshot"
        IO.println "PASS snapshot rejection: malformed arrays, missing groups, duplicate IDs and failed write preserve both stores"
        return 0
      if clearOnly then
        let (beforeKnowledge,beforeFuture) ← readStores
        check (beforeKnowledge.compress.contains "current-preference" && beforeFuture.compress.contains "unfinished-task")
          "missing current preference or outstanding task fixture"
        discard (callHTTP s "snapshot-clear-protected" "SNAPSHOT-CLEAR Return M-11")
        waitCall s "snapshot-clear-protected" "succeeded"
        let (knowledge,future) ← readStores
        for group in ["preferences","entities","associations","skills","sapps"] do
          check ((knowledge.getObjValAs? (List Json) group).toOption == some []) s!"retention guard prevented clearing {group}"
        check (future == toJson ([] : List Json)) "retention guard prevented clearing unfinished task"
        halt s
        start s
        check ((← readStores) == (knowledge,future)) "restart resurrected preference or commitment"
        check ((← IO.FS.readFile (folder / "episodic.jsonl")).startsWith episode &&
          (← IO.FS.readFile (folder / "brain_stat.jsonl")) == assessment) "clearing protected categories rewrote history"
        IO.println "PASS snapshot clear: current preferences and unfinished commitments can be removed; restart preserves deletion; histories remain append-only"
        return 0
      discard (callHTTP s "snapshot-add" "SNAPSHOT-ADD Return M-1")
      waitCall s "snapshot-add" "succeeded"
      let (entities,future) ← readEntries
      assertRows ["retain","change"] [] entities
      assertRows ["retain-future","change-future"] [] future
      discard (callHTTP s "snapshot-revise" "SNAPSHOT-REVISE Return M-2")
      waitCall s "snapshot-revise" "succeeded"
      let (entities,future) ← readEntries
      for (id,entries) in [("change",entities),("change-future",future)] do
        let some e := entries.find? (fun e => LlmHarness.field e "id" == id) | throw (IO.userError "revised entry missing")
        check ((e.getObjValAs? Nat "revision").toOption == some 2 && e.compress.contains "revised") "brain revision was not authoritative"
      discard (callHTTP s "snapshot-delete" "SNAPSHOT-DELETE Return M-3")
      waitCall s "snapshot-delete" "succeeded"
      let (entities,future) ← readEntries
      assertRows ["retain"] ["change"] entities
      assertRows ["retain-future"] ["change-future"] future
      let initial ← IO.ofExcept (Json.parse (LlmHarness.field fixture "initial"))
      let retained ← IO.ofExcept (initial.getObjValAs? (List Json) "entities")
      let retainedFuture ← IO.ofExcept (Json.parse (LlmHarness.field fixture "anticipatory"))
      check (entities == retained && toJson future == retainedFuture) "deletion altered included records or retained unselected records"
      let deleted ← readStores
      halt s
      start s
      check ((← readStores) == deleted) "restart resurrected deleted snapshot entries"
      halt s
      let stateBefore ← IO.FS.readFile (folder / "state.json")
      let ontologyBefore ← IO.FS.readFile ontology
      let futureBefore ← IO.FS.readFile anticipatory
      let historyBefore ← IO.FS.readFile (folder / "episodic.jsonl")
      let undo := Json.mkObj [("state.json",toJson stateBefore),("ontology.json",toJson ontologyBefore),("anticipatory.json",toJson futureBefore)]
      let journal := folder / ".pending.json"
      IO.FS.writeFile journal (json% {phase: "prepared",undo: $undo,episodeOffset: $(historyBefore.toUTF8.size)}).compress
      IO.FS.writeFile ontology "{}"
      IO.FS.writeFile anticipatory "[]"
      IO.FS.writeFile (folder / "state.json") "{\"calls\":[],\"sessions\":{}}"
      IO.FS.writeFile (folder / "episodic.jsonl") (historyBefore ++ episode)
      start s
      check ((← readStores) == deleted && (← IO.FS.readFile (folder / "state.json")) == stateBefore)
        "prepared recovery failed to restore previous stores and calls"
      check ((← IO.FS.readFile (folder / "episodic.jsonl")) == historyBefore && !(← journal.pathExists))
        "prepared recovery retained uncommitted episode suffix or recovery marker"
      halt s
      let obsolete := Json.mkObj [("state.json",toJson "{\"calls\":[],\"sessions\":{}}"),("ontology.json",toJson "{}"),("anticipatory.json",toJson "[]")]
      IO.FS.writeFile journal (json% {phase: "committed",undo: $obsolete,episodeOffset: 0}).compress
      start s
      check ((← readStores) == deleted && (← IO.FS.readFile (folder / "episodic.jsonl")) == historyBefore && !(← journal.pathExists))
        "committed recovery rolled back data or duplicated/truncated history"
      halt s
      start s
      check ((← IO.FS.readFile (folder / "episodic.jsonl")) == historyBefore) "repeated recovery duplicated committed history"
      failedCall "snapshot-bad" "SNAPSHOT-BAD Return M-4"
      check ((← readStores) == deleted) "malformed snapshot changed previous data"
      failedCall "snapshot-missing" "SNAPSHOT-MISSING Return M-9"
      check ((← readStores) == deleted) "missing required group cleared previous data"
      failedCall "snapshot-duplicate" "SNAPSHOT-DUPLICATE Return M-10"
      check ((← readStores) == deleted) "duplicate entry IDs changed previous data"
      withBlockedWrites anticipatory do
        failedCall "snapshot-write-fail" "SNAPSHOT-WRITEFAIL Return M-5"
        check ((← readStores) == deleted) "failed second-store write left partial snapshot"
      halt s
      start s
      check ((← readStores) == deleted) "restart committed a failed snapshot"
      let leftText := "SNAPSHOT-CONCURRENT Return M-6"
      let rightText := "SNAPSHOT-CONCURRENT Return M-7"
      let left ← IO.asTask (prio := .dedicated) (callHTTP s "snapshot-left" leftText)
      let right ← IO.asTask (prio := .dedicated) (callHTTP s "snapshot-right" rightText)
      discard (IO.ofExcept left.get)
      discard (IO.ofExcept right.get)
      waitCall s "snapshot-left" "succeeded"
      waitCall s "snapshot-right" "succeeded"
      let (entities,future) ← readEntries
      assertRows ["retain",leftText,rightText] ["change"] entities
      assertRows ["retain-future",leftText,rightText] ["change-future"] future
      let originalFuture ← IO.ofExcept (fromJson? retainedFuture : Except String (List Json))
      check (entities.length == retained.length + 2 && future.length == originalFuture.length + 2) "concurrent snapshots duplicated or retained omitted records"
      let beforeHistory ← IO.FS.readFile (folder / "episodic.jsonl")
      discard (callHTTP s "snapshot-clear" "SNAPSHOT-CLEAR Return M-8")
      waitCall s "snapshot-clear" "succeeded"
      let (knowledge,future) ← readStores
      for group in ["preferences","entities","associations","skills","sapps"] do
        check ((knowledge.getObjValAs? (List Json) group).toOption == some []) s!"complete clear retained {group}"
      check (future == toJson ([] : List Json)) "complete clear retained anticipatory entries"
      let cleared ← readStores
      halt s
      start s
      check ((← readStores) == cleared) "restart resurrected completely cleared memory"
      let history ← IO.FS.readFile (folder / "episodic.jsonl")
      check (history.startsWith episode && history.startsWith beforeHistory && history.length > beforeHistory.length)
        "mutable clearing rewrote or suppressed append-only episodes"
      check ((← IO.FS.readFile (folder / "brain_stat.jsonl")) == assessment) "mutable snapshots rewrote assessment history"
      IO.println "PASS snapshots: add/revise/delete/clear both stores; restart; malformed output and failed-write rollback; serialized concurrent updates; append-only histories"
      return 0
    finally halt s

def runtimeCheck (port : UInt16) (cmd : System.FilePath) : IO UInt32 := do
  let exe ← IO.FS.realPath cmd
  IO.FS.withTempDir fun folder => do
    LlmHarness.seed folder false
    let s : Service := ⟨exe.toString,#["serve",".",toString port],folder,port,← IO.mkRef none,← IO.mkRef 0,
      "runtime",← IO.mkRef 0,← IO.mkRef ""⟩
    try
      start s
      halt s
      IO.FS.writeFile (folder / "manifest.toml") "[roles]\njudge = \"MANIFEST-JUDGE-OWNER\"\n"
      let prompts ← IO.FS.readFile (folder / "prompts.toml")
      IO.FS.writeFile (folder / "prompts.toml") ("[roles]\njudge = \"FORBIDDEN-PROMPTS-JUDGE\"\n\n[protocol]" ++ (prompts.splitOn "\n[protocol]").getD 1 "")
      IO.FS.writeFile (folder / "review.json") "{\"dueAt\":0,\"cursor\":0,\"pending\":null}"
      start s
      checkPeriodic s
      checkPulse s
      checkPeriodicRetryAndUpdate s
      let source := folder / "brain.hs"
      check (← source.pathExists) "initialization did not persist brain.hs"
      let original ← IO.FS.readFile source
      check (!original.trimAscii.isEmpty) "initialization persisted empty brain"
      halt s
      start s
      check ((← IO.FS.readFile source) == original) "restart rewrote maintained brain"
      halt s
      IO.FS.removeFile source
      let rejected ← try start s; pure false catch _ => pure true
      check rejected "established agent accepted missing brain"
      check (!(← source.pathExists)) "established agent regenerated missing brain"
      halt s
      IO.FS.writeFile source "module Main where\nmain :: IO ()\nmain = putStrLn \"null\"\n"
      let rejected ← try start s; pure false catch _ => pure true
      check rejected "startup accepted brain without executable contract"
      IO.println "PASS runtime initialization: persisted required brain, preserved restart, rejected missing and invalid brain"
      return 0
    catch err =>
      halt s
      let mut evidence : List (String × Json) := [("error",toJson err.toString)]
      for name in ["state.json","review.json","brain_stat.jsonl","brain.hs","candidate.hs",
          "llmharness-code.jsonl","llmharness-judge.jsonl","judge.jsonl","cleanup-executable","cleanup-locked","cleanup-started"] do
        let path := folder / name
        if ← path.pathExists then
          evidence := evidence ++ [(name,toJson (← IO.FS.readFile path))]
      let artifact := System.FilePath.mk (folder.toString ++ ".failure.json")
      IO.FS.writeFile artifact (Json.mkObj evidence).compress
      IO.eprintln s!"runtime failure evidence: {artifact}"
      throw err
    finally halt s
def run (args : List String) : IO UInt32 := do
  if let ["--mock",role] := args then return ← LlmHarness.mock role none
  if let ["--mock",role,sid] := args then return ← LlmHarness.mock role (some sid)
  if let "--observe" :: role :: mode :: cmd :: rest := args then return ← LlmHarness.observe role mode cmd rest
  if let ["--snapshot-check",port,cmd] := args then
    let some n := port.toNat? | return 2
    if n == 0 || n > 65535 then return 2
    return ← snapshotCheck n.toUInt16 cmd
  if let ["--snapshot-clear-check",port,cmd] := args then
    let some n := port.toNat? | return 2
    if n == 0 || n > 65535 then return 2
    return ← snapshotCheck n.toUInt16 cmd true
  if let ["--snapshot-invalid-check",port,cmd] := args then
    let some n := port.toNat? | return 2
    if n == 0 || n > 65535 then return 2
    return ← snapshotCheck n.toUInt16 cmd false true
  if let ["--runtime-check",port,cmd] := args then
    let some n := port.toNat? | return 2
    if n == 0 || n > 65535 then return 2
    return ← runtimeCheck n.toUInt16 cmd
  if let ["--review-check",port,cmd] := args then
    let some n := port.toNat? | return 2
    if n == 0 || n > 65535 then return 2
    return ← focused n.toUInt16 cmd true
  if let ["--focused",port,cmd] := args then
    let some n := port.toNat? | return 2
    if n == 0 || n > 65535 then return 2
    return ← focused n.toUInt16 cmd
  if let ["--echo-child",p] := args then
    return ← TestEnv.runEcho (p.toNat?.getD 0).toUInt16 { path := "/alive", answersAlive := true }
  if let ["--transport-check",p] := args then
    let some n := p.toNat? | return 2
    if n == 0 || n > 65535 then return 2
    return ← transportCheck n.toUInt16
  let loaded ← fixtures
  IO.println s!"validated {loaded.length} fixtures in user, falls and edge"
  if args == ["--check"] then return ← offline
  let mode :: portText :: exe :: extra := args | do
    IO.eprintln "usage: --check | --suite PORT SERVICE [ARGS...] | --focused PORT SERVICE"
    return 2
  unless mode == "--suite" || mode == "--real-suite" do return 2
  let some n := portText.toNat? | return 2
  if n == 0 || n > 65535 then return 2
  if !(← System.FilePath.pathExists exe) then
    IO.eprintln s!"unavailable service launcher: {exe}"
    IO.println s!"total {loaded.length} passed 0 failed 0 skipped {loaded.length} unavailable 1"
    return 2
  let path ← IO.FS.realPath exe
  let mut failed := 0
  let mut skipped := 0
  for c in loaded do
    IO.println s!"RUN {c.caseId}"
    (← IO.getStdout).flush
    try
      runCase path.toString extra.toArray n.toUInt16 c (mode == "--real-suite")
      IO.println s!"PASS {c.caseId}"
      (← IO.getStdout).flush
    catch e =>
      if (toString e).contains "unavailable: non-loopback" then
        skipped := skipped + 1
        IO.println s!"SKIP {c.caseId}: {e}"
      else
        failed := failed + 1
        IO.eprintln s!"FAIL {c.caseId}: {e}"
  IO.println s!"total {loaded.length} passed {loaded.length - failed - skipped} failed {failed} skipped {skipped} unavailable {skipped}"
  return if failed + skipped == 0 then 0 else 1

end SapiTests

def main (args : List String) : IO UInt32 := do
  try SapiTests.run args catch e => IO.eprintln (toString e); return 1

