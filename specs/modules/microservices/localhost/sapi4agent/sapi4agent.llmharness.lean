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
  if field (get task "candidate") "kind" != "brain" then return json% {verdict: "approve"}
  appendLine "judge.jsonl" task.compress
  let stale := request.contains "stale revision" && !(← System.FilePath.pathExists "outside-edit")
  if stale then
    appendLine "brain.hs" "-- external edit"
    IO.FS.writeFile "outside-edit" ""
  let verdict := if stale || request.contains "approve revision" then "approve" else "criticize"
  return json% {verdict: $verdict, rationale: "controlled review"}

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
    else if role == "code" then pure (← codeReply task (field ctx "request")).compress
    else do
      let (text,metadata) ← ordinary ctx
      pure (text ++ "\n---SAPI-METADATA---\n" ++ metadata.compress)
  record role sid saved.isSome payload reply task
  emit (json% {event: "reply", text: $reply})
  return 0

private def toml (path : System.FilePath) : IO Json := do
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
  if !allowExternal then
    let profile ← IO.FS.readFile (fixtureDir / "connect.toml")
    IO.FS.writeFile dest ((profile.replace "\"lean\"" (toJson lean.toString).compress).replace "\"runner\"" (toJson runner.toString).compress)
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