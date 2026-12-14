import TestEnv

namespace LiveCodex
open Lean

/- Pure code -/

def pins : List (String × String × String) := [
  ("fast","gpt-6.1-terra","medium"), ("slow","gpt-6.2-sol","high"),
  ("do","gpt-6.2-sol","medium"), ("code","gpt-6.2-astra","high"),
  ("judge","gpt-6.2-sol","xhigh")]

def configPath : System.FilePath :=
  "modules/microservices/localhost/sapi4agent/fixtures/sapi4agent/connect.toml"

def field (j : Json) (k : String) : String := (j.getObjValAs? String k).toOption.getD ""

def stamp (generation : Nat) (callId role : String) : String :=
  s!"[sapi-live {generation} {callId} {role}]"

structure Turn where
  id : String := ""
  contextOK : Bool := false
  metered : Bool := false
  packet : String := ""

structure Proof where
  cwd : String
  packet : String
  answer : String

def inspect (raw threadId marker model effort : String) (fresh : Bool) : Except String Proof := do
  let mut cwd := ""
  let mut turn : Turn := {}
  let mut count := 0
  for line in raw.splitOn "\n" do
    if line.trimAscii.isEmpty then continue
    let event ← Json.parse line
    let p ← event.getObjVal? "payload"
    let kind := field event "type"
    let sub := field p "type"
    if kind == "session_meta" then
      unless field p "source" == "exec" && field p "model_provider" == "openai" && field p "id" == threadId do
        throw "unexpected CLI session identity or provider"
      cwd := field p "cwd"
    if kind == "event_msg" && sub == "task_started" then
      count := count + 1
      turn := { id := field p "turn_id" }
    if kind == "turn_context" && field p "turn_id" == turn.id then
      turn := {turn with contextOK := field p "model" == model && field p "effort" == effort}
    if kind == "response_item" && sub == "message" && field p "role" == "user" then
      for part in (p.getObjValAs? (Array Json) "content").toOption.getD #[] do
        let t := field part "text"
        if (t.splitOn "\n").head?.map String.trimAscii == some marker.toSlice then
          turn := {turn with packet := t}
    if kind == "token_usage_record" && field p "turn_id" == turn.id && field p "model" == model then
      let usage ← p.getObjVal? "usage"
      turn := {turn with metered := ((usage.getObjValAs? Nat "output_tokens").toOption.getD 0) > 0}
    if kind == "event_msg" && sub == "task_complete" && field p "turn_id" == turn.id && !turn.packet.isEmpty then
      let answer := field p "last_agent_message"
      unless !cwd.isEmpty && !turn.id.isEmpty && turn.contextOK && turn.metered && !answer.trimAscii.isEmpty do
        throw "missing completed model turn, matching effort, usage or final response"
      if fresh && count != 1 then throw "fresh-session scenario resumed earlier worker history"
      return ⟨cwd,turn.packet,answer⟩
  throw "no matching completed Codex turn"

def uuidShape (id : String) : Bool :=
  (id.splitOn "-").map String.length == [8,4,4,4,12] &&
    (id.replace "-" "").toList.all (fun c => "0123456789abcdef".toList.contains c)

/- IO -/

def loadPins (path : System.FilePath) : IO Unit := do
  let input := Lean.Parser.mkInputContext (← IO.FS.readFile path) path.toString
  let .ok table ← (Lake.Toml.loadToml input).toBaseIO | throw (IO.userError "invalid connect.toml")
  let profiles ← IO.ofExcept <| (TestEnv.jsonOf (.table .missing table)).getObjVal? "profiles"
  for (role,model,effort) in pins do
    let p ← IO.ofExcept <| profiles.getObjVal? role
    unless field p "model" == model && field p "effort" == effort do
      throw (IO.userError s!"wrong model or effort for {role} in connect.toml")

def sessionRoot : IO System.FilePath := do
  if let some dir ← IO.getEnv "CODEX_HOME" then return (System.FilePath.mk dir) / "sessions"
  let home ← IO.getEnv "USERPROFILE"
  let some dir := home | do
    let some unix ← IO.getEnv "HOME" | throw (IO.userError "missing Codex home")
    return (System.FilePath.mk unix) / ".codex" / "sessions"
  return (System.FilePath.mk dir) / ".codex" / "sessions"

def proveTurn (folder : System.FilePath) (generation : Nat) (callId role threadId : String)
    (fresh : Bool) : IO Proof := do
  unless uuidShape threadId do throw (IO.userError "invalid CLI thread ID")
  let some (_,model,effort) := pins.find? (fun p => p.1 == role) | throw (IO.userError "unknown agency")
  let root ← sessionRoot
  let files ← root.walkDir
  let [file] := (files.filter (fun f => f.toString.endsWith ("-" ++ threadId ++ ".jsonl"))).toList
    | throw (IO.userError s!"missing or ambiguous CLI rollout for {role}/{callId}")
  let proof ← IO.ofExcept <| inspect (← IO.FS.readFile file) threadId (stamp generation callId role) model effort fresh
  unless (← IO.FS.realPath proof.cwd) == (← IO.FS.realPath folder) do
    throw (IO.userError "CLI turn belongs to another Sapi folder")
  return proof

def probe : IO UInt32 := do
  loadPins configPath
  IO.FS.withTempDir fun folder => do
    for (role,model,effort) in pins do
      let marker := stamp 1 "probe" role
      let task := if role == "do" then
        "Fill listing B-42. The saved listing rule uses the property address. Property: 24 Cedar Lane. Correspondence: 8 Office Road. Return only ID | Address. Do not call tools."
      else "Respond with precisely SAPI-PONG. Do not call tools."
      let prompt := marker ++ "\n" ++ task
      let output ← IO.Process.output {
        cmd := "codex", cwd := some folder,
        args := #["exec","--json","--skip-git-repo-check","--sandbox","read-only",
                  "-m",model,"-c",s!"model_reasoning_effort=\"{effort}\"",prompt] }
      unless output.exitCode == 0 do throw (IO.userError s!"codex exec failed for {role}: exit {output.exitCode}")
      let events := (output.stdout.splitOn "\n").filterMap (fun line => (Json.parse line).toOption)
      let some started := events.find? (fun e => field e "type" == "thread.started")
        | throw (IO.userError "codex exec did not return a thread ID")
      let proof ← proveTurn folder 1 "probe" role (field started "thread_id") true
      let expected := if role == "do" then "B-42 | 24 Cedar Lane" else "SAPI-PONG"
      unless proof.answer.trimAscii.toString == expected do throw (IO.userError s!"unexpected reply for {role}")
      IO.println s!"PASS real codex exec: {role} {model} {effort}"
    return 0

end LiveCodex

