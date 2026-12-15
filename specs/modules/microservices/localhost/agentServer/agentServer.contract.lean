import «agentServer.spec»

namespace agentServer

open sapi4agent.MutationLog (DiffHistory)

/-
<?why>give the explorer a stable file backed api
<?what>localhost HTTP with get requests and json responses
<?how>explicit route query status and recovery constraints
-/

/- Pure code -/

/-<contract>GET / -> 200 text/html from the configured HTML file-/
def HtmlRoute (request : Request) (query : Query) : Prop :=
  let matches : Prop := request.method = "GET" ∧ request.path = "/"
  matches → query = .html

/-<contract>GET /snapshot -> 200 {"files":{"state.json":{"status":"ok","value":{}}},"consistency":"per-file"} with all five names present and statuses ok missing invalid too-large-/
def SnapshotRoute (request : Request) (query : Query) : Prop :=
  let matches : Prop := request.method = "GET" ∧ request.path = "/snapshot"
  matches → query = .snapshot

/-<contract>GET /diffs?after=0 -> 200 {"entries":[],"next":0,"last":0,"hasMore":false}; absent after means zero and only decimal digits are accepted-/
def DiffsRoute (request : Request) (after : Cursor) (query : Query) : Prop :=
  let matches : Prop := request.method = "GET" ∧ request.path = "/diffs"
  let cursor : Prop := (request.parameters "after").bind String.toNat? = some after ∨ (request.parameters "after" = none ∧ after = 0)
  matches ∧ cursor → query = .diffs after

/-<contract>GET /brain -> 200 {"source":"module Brain where"}; missing -> 404; oversize or invalid UTF8 -> 413-/
def BrainRoute (request : Request) (query : Query) : Prop :=
  let matches : Prop := request.method = "GET" ∧ request.path = "/brain"
  matches → query = .brain

/-<contract>GET /revisions -> 200 {"revisions":[{"id":"full commit sha","subject":"message"}]}; only brain.hs newest first with pageSize limit; absent git or no commits -> empty-/
def RevisionLimit (config : Config) (entries : Revisions) : Prop :=
  entries.length ≤ config.pageSize.val

/-<contract>GET /diff?from=FULL_SHA&to=FULL_SHA -> 200 {"diff":"unified diff"}; both query parameters required; unknown commits -> 404-/
def RevisionShape (revision : Revision) : Prop :=
  let lengthValid : Prop := revision.length = 40 ∨ revision.length = 64
  let hexValid : Prop := revision.toList.all (fun char => char.isDigit || ('a' ≤ char && char ≤ 'f') || ('A' ≤ char && char ≤ 'F')) = true
  lengthValid ∧ hexValid

/-<contract>error -> {"error":"code"} with no filesystem paths or command stderr-/
def ErrorStatus (error : ReadError) (status : Nat) : Prop :=
  status = match error with
    | .badRequest => 400
    | .forbidden => 403
    | .notFound => 404
    | .methodNotAllowed => 405
    | .cursorAhead | .corruptLog => 409
    | .tooLarge => 413
    | .recovering | .unavailable => 503
    | .internal => 500

/-<contract>GET /diffs?after=9 with last=8 -> 409 cursor-ahead-/
def CursorBound (after last : Cursor) (reply : Except ReadError Reply) : Prop :=
  after > last → reply = .error .cursorAhead

/-<contract>complete newline terminated records are validated; incomplete final line is ignored; gaps or malformed complete lines -> 409 corrupt-log-/
def ValidHistory (history : DiffHistory) : Prop :=
  Contiguous history ∧ history.all sapi4agent.MutationLog.validRecord = true

/-<contract>POST /snapshot -> 405; unsupported path -> 404; foreign Host or Origin -> 403-/
def GetOnly (request : Request) (status : Nat) : Prop :=
  request.method ≠ "GET" → status = 405

/-<!security-check>git cannot execute external diff programs or interpret options from client revisions-/
def GitArguments (fromRevision toRevision : Revision) (arguments : List String) : Prop :=
  arguments = ["diff", "--no-ext-diff", "--no-textconv", fromRevision, toRevision, "--", "brain.hs"]

/-<contract>agentServer ROOT HTML PORT MAX_BYTES PAGE_SIZE -> loopback server; invalid config -> nonzero exit; git timeout is five seconds-/
def Startup (config : Config) : Prop :=
  config.gitTimeoutMs.val = 5000

/- IO -/

/- GET /pulse returns the latest completed observation or JSON null before the
first tick. Reject links (403) and invalid observations (503). -/
def PulseRoute (request : Request) (query : Query) : Prop :=
  request.method = "GET" ∧ request.path = "/pulse" → query = .pulse

end agentServer
