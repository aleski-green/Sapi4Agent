import «sapi4agent.contract»
import TestEnv
import «sapi4agent.codex»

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
  logHas : List String := []
  logLacks : List String := []
  disp : List String := []
  liveRoles : List String := []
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

def validateStep (s : Step) : Except String Unit := do
  match s.action with
  | "request" | "wait" | "race" =>
    requireThat (s.path == "/v1/calls" || s.path.startsWith "/v1/calls/") "bad fixture path"
    requireThat (["GET","POST"].contains s.method) "bad fixture method"
    if s.action == "wait" then
      requireThat (!s.states.isEmpty) "missing poll target"
    else requireThat (!s.statuses.isEmpty) "missing expected status"
    if s.action == "race" then requireThat (!s.key.isEmpty) "race needs a key"
  | "restart" | "localOnly" | "openApp" | "rememberHistory" | "checkHistory" => pure ()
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

def send (port : UInt16) (s : Step) : IO Reply := TestEnv.withTimeout 600000 do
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

def awaitState (s : Service) (step : Step) : IO Unit := TestEnv.withTimeout 600000 do
  repeat
    let reply ← send s.port step
    let read := {step with statuses := [200], states := [], has := [], lacks := [], logHas := [], logLacks := []}
    IO.ofExcept (verifyReply read reply)
    let j ← IO.ofExcept (Json.parse reply.body)
    let state ← IO.ofExcept (j.getObjValAs? String "state")
    if step.states.contains state then
      IO.ofExcept (verifyReply {step with statuses := [200]} reply)
      let generation ← s.generation.get
      for role in step.liveRoles do
        let link := s.folder / ".sapi-live" / toString generation / step.id / (role ++ ".thread")
        let thread := (← IO.FS.readFile link).trimAscii.toString
        let proof ← LiveCodex.proveTurn s.folder generation step.id role thread step.freshWorker
        IO.ofExcept (checkWords proof.packet step.packetHas [])
        if step.matchDraft then
          let actual ← IO.ofExcept (j.getObjValAs? String "result")
          unless !actual.trimAscii.isEmpty && proof.answer.contains actual.trimAscii.toString do
            throw (IO.userError "HTTP draft differs from the real worker output")
          IO.ofExcept (checkWords proof.answer step.has step.lacks)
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

def runCase (cmd : String) (args : Array String) (port : UInt16) (c : Case) : IO Unit :=
  IO.FS.withTempDir fun folder => do
    let profile ← IO.FS.readFile LiveCodex.configPath
    IO.FS.writeFile (folder / "connect.toml") profile
    let s : Service := ⟨cmd,args,folder,port,← IO.mkRef none,← IO.mkRef 0,c.caseId,← IO.mkRef 0,← IO.mkRef ""⟩
    try
      start s
      runSteps s c
    finally
      halt s

def config : Config := ⟨⟨"127.0.0.1",rfl⟩,⟨8170,by decide⟩,⟨60,rfl⟩,⟨3,rfl⟩,
  fun _ => ⟨"fixture","medium",.readOnly,#[],#[]⟩⟩

def pref : Entry Preference := ⟨"listing-address",⟨.sapi,"sapi-a"⟩,⟨1,by decide⟩,some "teach",
  ⟨"listing forms","property address"⟩⟩

def offline : IO UInt32 := do
  LSpec.lspecMain (do
    it "a missing rollout cannot pass a live turn check" do
      let actual := LiveCodex.inspect "" "id" "[sapi-live 2 second do]" "gpt-6.2-sol" "medium" true
      LSpec.expect (!actual.isOk) "accepted missing Codex evidence"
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

def run (args : List String) : IO UInt32 := do
  if let ["--echo-child",p] := args then
    return ← TestEnv.runEcho (p.toNat?.getD 0).toUInt16 { path := "/alive", answersAlive := true }
  if let ["--transport-check",p] := args then
    let some n := p.toNat? | return 2
    if n == 0 || n > 65535 then return 2
    return ← transportCheck n.toUInt16
  if args == ["--codex-check"] then return ← LiveCodex.probe
  LiveCodex.loadPins LiveCodex.configPath
  let loaded ← fixtures
  IO.println s!"validated {loaded.length} fixtures in user, falls and edge"
  if args == ["--check"] then return ← offline
  let "--live" :: portText :: exe :: extra := args | do
    IO.eprintln "usage: --check | --live PORT ABSOLUTE_FOREGROUND_LAUNCHER [ARGS...]"
    return 2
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
    try
      runCase path.toString extra.toArray n.toUInt16 c
      IO.println s!"PASS {c.caseId}"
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

