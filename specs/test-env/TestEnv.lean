import TestEnv.Echo
import Std.Internal.UV.Timer
import LSpec
import Lake.Toml
import Lean.Data.Json

open Lean Lake.Toml

namespace TestEnv

/- Pure code -/

def keyName (name : Lean.Name) : String := name.toString (escape := false)

partial def insertAt (json : Json) (path : List String) (value : Json) : Json :=
  match path with
  | [] => value
  | key :: rest => json.setObjVal! key (insertAt ((json.getObjVal? key).toOption.getD (Json.mkObj [])) rest value)

/-- toml as json · dotted keys become nested objects -/
partial def jsonOf : Value → Json
  | .string _ text => toJson text
  | .integer _ number => toJson number
  | .boolean _ flag => toJson flag
  | .array _ values => Json.arr (values.map jsonOf)
  | .table _ table => table.items.foldl (init := Json.mkObj []) fun json (name, value) =>
      insertAt json (name.components.map keyName) (jsonOf value)
  | _ => Json.null

inductive ScenarioKind where
  | user
  | falls
  | edge
deriving DecidableEq, FromJson

abbrev CaseId := String

structure CaseSpec (requirement : Type) where
  caseId : CaseId
  kind : ScenarioKind
  covers : List requirement

structure FixtureCase (requirement step : Type) where
  kind : ScenarioKind
  covers : List requirement
  steps : Array step
deriving FromJson

structure LoadedCase (requirement step : Type) where
  caseId : CaseId
  fixture : FixtureCase requirement step

def checkCase [BEq requirement] (named : List (CaseSpec requirement))
    (loaded : LoadedCase requirement step) : Except String Unit := do
  let some spec := named.find? (fun entry => entry.caseId == loaded.caseId)
    | throw s!"unknown case {loaded.caseId}"
  unless spec.kind == loaded.fixture.kind do throw "wrong case category"
  unless spec.covers.all loaded.fixture.covers.contains do throw "missing required coverage"

def coversAll [BEq requirement] (requirements : List requirement)
    (cases : List (LoadedCase requirement step)) : Bool :=
  requirements.all (fun requirement => cases.any (fun entry => entry.fixture.covers.contains requirement))

instance : FromJson UInt16 where
  fromJson? json := do
    let number : Nat ← fromJson? json
    if number < UInt16.size then pure number.toUInt16 else throw s!"port {number} out of range"

def optionalField {α : Type} [FromJson α] (json : Json) (key : String) : Except String (Option α) :=
  match json.getObjVal? key with
  | .ok value => some <$> fromJson? value
  | .error _ => pure none

/- IO -/

-- actions cooperate through TestEnv socket and wait helpers
-- join cancelled work before the caller cleans up or starts another case

def withTimeout (milliseconds : Nat) (action : IO α) : IO α := do
  let timer ← Std.Internal.UV.Timer.mk milliseconds.toUInt64 false
  let alarm ← timer.next
  let work ← IO.asTask (prio := .dedicated) action
  try
    let completed := work.map (sync := true) Sum.inl
    let expired := alarm.result?.map (sync := true) (fun _ => Sum.inr ())
    match ← IO.waitAny [completed, expired] with
    | .inl result => IO.ofExcept result
    | .inr () =>
      IO.cancel work
      discard <| IO.wait work
      throw (IO.userError s!"timed out after {milliseconds} ms")
  finally
    timer.stop
    alarm.resolve ()
    IO.cancel work
    discard <| IO.wait work

def loadCases [FromJson requirement] [FromJson step] (path : System.FilePath) :
    IO (List (LoadedCase requirement step) × Json) := do
  let input := Lean.Parser.mkInputContext (← IO.FS.readFile path) path.toString
  let table ← match ← (Lake.Toml.loadToml input).toBaseIO with
    | .ok table => pure table
    | .error log => throw (IO.userError s!"{path}: {← log.toList.mapM (fun message => message.toString)}")
  let some (_, .table _ cases) := table.items.find? (fun entry => keyName entry.1 == "cases")
    | throw (IO.userError s!"{path}: no cases")
  let loaded ← cases.items.toList.mapM fun (name, value) => do
    let caseId := keyName name
    match (fromJson? (jsonOf value) : Except String (FixtureCase requirement step)) with
    | .ok fixture => pure { caseId, fixture : LoadedCase requirement step }
    | .error reason => throw (IO.userError s!"{path} {caseId}: {reason}")
  pure (loaded, (jsonOf (.table .missing table)).getObjValD "environment")

def assertRequirement (name : String) (requirement : Prop) [Decidable requirement] : LSpec.AssertM Unit :=
  LSpec.expect (decide requirement) name

def assertResult (result : Except String Unit) : LSpec.AssertM Unit :=
  match result with
  | .ok () => pure ()
  | .error reason => LSpec.fail reason

end TestEnv
