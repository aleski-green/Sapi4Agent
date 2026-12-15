import «agentServer.contract»
import TestEnv

open Lean

namespace agentServerVerification

/-
<?why>verify observable file logging and explorer contracts
<?what>executable composite localhost scenarios loaded from toml
<?how>launch supplied binaries in disposable folders and assert real responses
-/

/- Pure code -/

abbrev FixtureStep := Json
abbrev Requirement := String
abbrev Revision := agentServer.Revision
abbrev Cursor := agentServer.Cursor

structure Runner where
  root : System.FilePath
  input : System.FilePath
  port : UInt16
  first : IO.Ref Revision
  last : IO.Ref Revision
  savedLog : IO.Ref String

/-<proposition>fixture fields select explicit expected observations-/
def stringField (step : FixtureStep) (key : String) (fallback : String := "") : String :=
  (step.getObjValAs? String key).toOption.getD fallback

/-<proposition>fixture numeric values use declared defaults only-/
def natField (step : FixtureStep) (key : String) (fallback : Nat := 0) : Nat :=
  (step.getObjValAs? Nat key).toOption.getD fallback

/-<proposition>json observation paths select object fields or array positions-/
def selectValue (json : Json) (path : String) : Except String Json :=
  (path.splitOn "/" |>.filter (fun key => key != "")).foldlM (fun value key =>
    match value with
    | .arr values => match key.toNat? with
      | some index => (values[index]?).toExcept "missing array element"
      | none => .error "invalid array index"
    | _ => value.getObjVal? key) json

/- IO -/

/-<edge>all failed observations terminate the case with a concrete reason-/
def expect (condition : Bool) (message : String) : IO Unit := do
  unless condition do throw (IO.userError message)

/-<user>commands are real public cli actions with checked exit status-/
def command (exe : String) (args : Array String) (expected : Nat := 0) : IO String := do
  let result ← IO.Process.output { cmd := exe, args }
  expect (result.exitCode.toNat == expected) s!"command exit {result.exitCode}, expected {expected}: {result.stderr}"
  pure result.stdout

/-<user>localhost requests use the shared native http helpers-/
def request (runner : Runner) (step : FixtureStep) : IO (Nat × String) := do
  let first ← runner.first.get
  let last ← runner.last.get
  let path := (stringField step "path").replace "{first}" first |>.replace "{last}" last
  let conn ← TestEnv.Conn.open (TestEnv.loopbackAt runner.port)
  try
    let method := stringField step "method" "GET"
    let host := stringField step "host" "127.0.0.1"
    let origin := stringField step "origin"
    let headers := [("Connection", "close")] ++ if origin == "" then [] else [("Origin", origin)]
    conn.send (TestEnv.requestHead runner.port method path host headers)
    let some head ← conn.readHead | throw (IO.userError "missing response")
    let body ← conn.readWholeBody head true
    pure (TestEnv.statusOf head, TestEnv.textOf body)
  finally conn.close

/-<user>each fixture step performs its action and checks the declared observation-/
def runStep (runner : Runner) (step : FixtureStep) : IO Unit := do
  let name := stringField step "file"
  let path := runner.root / name
  let input := stringField step "input"
  match stringField step "action" with
  | "write" => IO.FS.writeFile path input
  | "writeLarge" => IO.FS.writeFile path (String.ofList (List.replicate (natField step "count") 'x'))
  | "http" =>
    let (status, body) ← request runner step
    expect (status == natField step "status" 200) s!"HTTP {status}: {body}"
    if stringField step "contains" != "" then
      expect ((body.splitOn (stringField step "contains")).length > 1) "missing expected response text"
    if stringField step "expected" != "" then
      let value ← IO.ofExcept (Json.parse body >>= fun json => selectValue json (stringField step "select"))
      let expected ← IO.ofExcept (Json.parse (stringField step "expected"))
      expect (value == expected) s!"unexpected JSON at {stringField step "select"}: {value.compress}"
  | "file" =>
    let actual ← IO.FS.readFile path
    let expected ← IO.ofExcept (Json.parse (stringField step "expected"))
    let value ← IO.ofExcept (Json.parse actual)
    expect (value == expected) "unexpected file value"
  | "missing" => expect (!(← path.pathExists)) s!"unexpected file {name}"
  | "lines" =>
    let text ← IO.FS.readFile (runner.root / "diffs.jsonl")
    let lines := text.splitOn "\n" |>.filter (fun line => line != "")
    let expected : Cursor := natField step "count"
    expect (lines.length == expected) s!"log count {lines.length}, expected {expected}"
  | "saveLog" => runner.savedLog.set (← IO.FS.readFile (runner.root / "diffs.jsonl"))
  | "sameLog" =>
    let current ← IO.FS.readFile (runner.root / "diffs.jsonl")
    expect (current == (← runner.savedLog.get)) "log changed unexpectedly"
  | "git" =>
    discard <| command "git" #["-C", runner.root.toString, "init", "--quiet"]
    IO.FS.writeFile (runner.root / "brain.hs") "module Brain where\nanswer :: Int\nanswer = 1\n"
    discard <| command "git" #["-C", runner.root.toString, "add", "brain.hs"]
    discard <| command "git" #["-C", runner.root.toString, "-c", "user.name=Fixture", "-c", "user.email=fixture@localhost", "commit", "--quiet", "-m", "first"]
    runner.first.set ((← command "git" #["-C", runner.root.toString, "rev-parse", "HEAD"]).trimAscii.toString)
    IO.FS.writeFile (runner.root / "brain.hs") "module Brain where\nanswer :: Int\nanswer = 2\n"
    discard <| command "git" #["-C", runner.root.toString, "add", "brain.hs"]
    discard <| command "git" #["-C", runner.root.toString, "-c", "user.name=Fixture", "-c", "user.email=fixture@localhost", "commit", "--quiet", "-m", "second"]
    runner.last.set ((← command "git" #["-C", runner.root.toString, "rev-parse", "HEAD"]).trimAscii.toString)
  | "symlink" => discard <| command "ln" #["-s", runner.input.toString, path.toString]
  | "remove" => IO.FS.removeFile path
  | action => throw (IO.userError s!"unknown fixture action {action}")

/-<user>each case owns a fresh folder server process and ordered fixture actions-/
def runCase (server : String) (port : UInt16) (testCase : TestEnv.LoadedCase Requirement FixtureStep) : IO Unit := do
  let stamp ← IO.monoNanosNow
  let root := System.FilePath.mk s!"/tmp/agent-server-{stamp}"
  let input := System.FilePath.mk s!"/tmp/agent-server-{stamp}.json"
  let html := System.FilePath.mk s!"/tmp/agent-server-{stamp}.html"
  IO.FS.createDirAll root
  IO.FS.writeFile input "fixture target"
  IO.FS.writeFile html "<!doctype html><title>fixture</title>"
  let runner : Runner := { root, input, port,
    first := ← IO.mkRef "", last := ← IO.mkRef "", savedLog := ← IO.mkRef "" }
  let child ← IO.Process.spawn { cmd := server,
    args := #[root.toString, html.toString, toString port, "1024", "2"],
    stdin := .null, stdout := .null, stderr := .null }
  try
    let ready ← TestEnv.waitFor 5000 (TestEnv.canConnect (TestEnv.loopbackAt port))
    expect ready "server startup unavailable"
    for step in testCase.fixture.steps do
      TestEnv.withTimeout 10000 (runStep runner step)
  finally
    try child.kill catch _ => pure ()
    discard <| child.wait
    IO.FS.removeDirAll root
    if ← input.pathExists then IO.FS.removeFile input
    IO.FS.removeFile html

/-<falls>unavailable prerequisites and failed cases are never counted as passed-/
def run (args : List String) : IO UInt32 := do
  let [server, fixtures, portText] := args
    | IO.eprintln "usage: agent-server-verify SERVER FIXTURES PORT"; return 2
  let some port := portText.toNat? | IO.eprintln "invalid port"; return 2
  if port == 0 || port >= 65536 then IO.eprintln "invalid port"; return 2
  let mut passed := 0
  let mut total := 0
  for file in ["user.toml", "falls.toml", "edge.toml"] do
    let (cases, _) ← TestEnv.loadCases (requirement := Requirement) (step := FixtureStep) (System.FilePath.mk fixtures / file)
    for testCase in cases do
      total := total + 1
      try
        runCase server port.toUInt16 testCase
        passed := passed + 1
        IO.println s!"PASS {testCase.caseId}"
      catch error => IO.eprintln s!"FAIL {testCase.caseId}: {error}"
  IO.println s!"passed {passed}/{total}; failed {total-passed}; skipped 0"
  pure (if total > 0 && passed == total then 0 else 1)

end agentServerVerification

def main (args : List String) : IO UInt32 := do
  try agentServerVerification.run args
  catch error => IO.eprintln s!"unavailable prerequisite or fixture: {error}"; pure 2
