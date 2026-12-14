import Std.Internal.UV.TCP
import Std.Internal.UV.UDP
import Std.Http
import Std.Http.Protocol.H1.Parser
import LeanWs.Frame
import LeanWs.Handshake

open Std.Internal.UV Std.Net

namespace TestEnv

/- Pure code -/

def loopbackAt (port : UInt16) : SocketAddress := .v4 ⟨IPv4Addr.ofParts 127 0 0 1, port⟩

def ascii (text : String) : ByteArray := text.toUTF8

def textOf (bytes : ByteArray) : String := (String.fromUTF8? bytes).getD ""

def trimText (text : String) : String :=
  ((text.toList.dropWhile Char.isWhitespace).reverse.dropWhile Char.isWhitespace).reverse |> String.ofList

/-- first index of `needle` in `haystack` at or after `start` -/
def findBytes (haystack needle : ByteArray) (start : Nat := 0) : Option Nat := Id.run do
  if needle.size = 0 then return some start
  let mut index := start
  while index + needle.size ≤ haystack.size do
    let mut same := true
    for offset in [0:needle.size] do
      if haystack.get! (index + offset) != needle.get! offset then
        same := false
        break
    if same then return some index
    index := index + 1
  return none

structure Conn where
  socket : TCP.Socket
  pending : IO.Ref ByteArray

def hexOf (value : Nat) : String := String.ofList (Nat.toDigits 16 value)

/-- request or status line plus headers with names in lower case · http names are case insensitive -/
abbrev HttpHeaders := List (String × String)

structure Head where
  startLine : String
  headers : HttpHeaders

def Head.header? (head : Head) (name : String) : Option String :=
  (head.headers.find? (·.1 == name.toLower)).map (·.2)

def Head.word (head : Head) (index : Nat) : String :=
  ((head.startLine.splitOn " ").toArray.getD index "")

-- standard-library parsers validate the complete head and preserve duplicate headers

def parseHead (bytes : ByteArray) : Except String Head := do
  let lines := (textOf bytes).splitOn "\r\n"
  let startLine := lines.headD ""
  let parser : Std.Internal.Parsec.ByteArray.Parser (List (String × String)) := do
    if startLine.startsWith "HTTP/" then
      discard <| Std.Http.Protocol.H1.parseStatusLine {}
    else
      discard <| Std.Http.Protocol.H1.parseRequestLine {}
    let mut headers := []
    repeat
      match ← Std.Http.Protocol.H1.parseSingleHeader {} with
      | none => break
      | some (name, value) => headers := (name.toLower, value) :: headers
    return headers.reverse
  let headers ← parser.run bytes
  return { startLine, headers }

def hexValue? (text : String) : Option Nat :=
  ((Std.Http.Protocol.H1.parseChunkSize {}).run text.toUTF8).toOption.map Prod.fst

def frameBytes (text : String) (mask : Option ByteArray) : ByteArray :=
  let maskKey := mask.map (fun bytes => bytes.foldl (fun value byte => value * 256 + byte.toUInt32) 0)
  (LeanWs.Frame.text text maskKey).encode

def base64 (bytes : ByteArray) : String := LeanWs.Base64.encode bytes

def websocketAccept (key : String) : String := LeanWs.Handshake.acceptKey key

def requestHead (port : UInt16) (method path host : String) (headers : HttpHeaders) : ByteArray :=
  let headerLines := String.join (headers.map (fun (name, value) => s!"{name}: {value}\r\n"))
  ascii s!"{method} {path} HTTP/1.1\r\nHost: {host}:{port}\r\n{headerLines}\r\n"

def statusOf (head : Head) : Nat := (head.word 1).toNat?.getD 0

/- IO -/

def checkCancellation : IO Unit := do
  if ← IO.checkCanceled then throw (IO.userError "test action cancelled")

def await {α : Type} (start : IO (IO.Promise (Except IO.Error α)))
    (onCancel : IO Unit := pure ()) : IO α := do
  checkCancellation
  let promise ← start
  repeat
    if ← IO.checkCanceled then
      onCancel
      throw (IO.userError "test action cancelled")
    if ← promise.isResolved then break
    IO.sleep 1
  match ← IO.wait promise.result! with
  | .ok value => pure value
  | .error failure => throw failure

def Conn.ofSocket (socket : TCP.Socket) : IO Conn := do
  socket.noDelay
  pure { socket, pending := ← IO.mkRef .empty }

def Conn.open (address : SocketAddress) : IO Conn := do
  let socket ← TCP.Socket.new
  await (socket.connect address)
  Conn.ofSocket socket

def Conn.send (conn : Conn) (bytes : ByteArray) : IO Unit :=
  await (conn.socket.send #[bytes])

def Conn.close (conn : Conn) : IO Unit := do
  try discard <| await conn.socket.shutdown catch _ => pure ()

/-- receive more bytes into the buffer · false at end of stream -/
def Conn.fill (conn : Conn) : IO Bool := do
  match ← (try await (conn.socket.recv? 65536) conn.socket.cancelRecv catch _ => pure none) with
  | some bytes =>
    if bytes.size = 0 then return false
    conn.pending.modify (· ++ bytes)
    return true
  | none => return false

def Conn.take (conn : Conn) (count : Nat) : IO ByteArray := do
  let buffer ← conn.pending.get
  conn.pending.set (buffer.extract count buffer.size)
  pure (buffer.extract 0 count)

/-- bytes up to and including the delimiter · none when the stream ends first -/
partial def Conn.readUntil (conn : Conn) (delimiter : ByteArray) : IO (Option ByteArray) := do
  match findBytes (← conn.pending.get) delimiter with
  | some index => some <$> conn.take (index + delimiter.size)
  | none => if ← conn.fill then conn.readUntil delimiter else pure none

partial def Conn.readExact (conn : Conn) (count : Nat) : IO (Option ByteArray) := do
  if (← conn.pending.get).size ≥ count then some <$> conn.take count
  else if ← conn.fill then conn.readExact count else pure none

partial def Conn.readToEnd (conn : Conn) : IO ByteArray := do
  if ← conn.fill then conn.readToEnd else conn.take (← conn.pending.get).size

def waitFor (milliseconds : Nat) (condition : IO Bool) : IO Bool := do
  let deadline := (← IO.monoMsNow) + milliseconds
  repeat
    checkCancellation
    if ← condition then return true
    if (← IO.monoMsNow) ≥ deadline then return false
    IO.sleep 20
  return false

def canConnect (address : SocketAddress) : IO Bool := do
  try
    let conn ← Conn.open address
    conn.close
    return true
  catch _ => return false

def randomBytes (count : Nat) : IO ByteArray := IO.getRandomBytes count.toUSize

/-- first non-loopback ipv4 of this machine · a udp connect sends nothing -/
def lanAddress? : IO (Option IPv4Addr) := do
  try
    let socket ← UDP.Socket.new
    socket.connect (.v4 ⟨IPv4Addr.ofParts 192 0 2 1, 9⟩)
    match ← socket.getSockName with
    | .v4 address =>
      let text := toString address.addr
      if text.startsWith "127." ∨ text == "0.0.0.0" then return none else return some address.addr
    | _ => return none
  catch _ => return none

def Conn.readHead (conn : Conn) : IO (Option Head) := do
  let some bytes ← conn.readUntil (ascii "\r\n\r\n") | return none
  match parseHead bytes with
  | .ok head => pure (some head)
  | .error message => throw (IO.userError message)

/-- pass `count` body bytes to `onData` as they arrive · false when the stream ends first -/
partial def Conn.relay (conn : Conn) (count : Nat) (onData : ByteArray → IO Unit) : IO Bool := do
  if count = 0 then return true
  if (← conn.pending.get).size = 0 then
    if !(← conn.fill) then return false
  let data ← conn.take (min count (← conn.pending.get).size)
  onData data
  conn.relay (count - data.size) onData

/-- read a message body · chunked · content-length · or until close when `toEnd` -/
partial def Conn.readBody (conn : Conn) (head : Head) (onData : ByteArray → IO Unit) (toEnd : Bool) : IO Bool := do
  if (head.header? "transfer-encoding").any (·.toLower.startsWith "chunked") then
    let some sizeLine ← conn.readUntil (ascii "\r\n") | return false
    let some size := hexValue? (textOf sizeLine) | return false
    if size = 0 then
      repeat
        let some line ← conn.readUntil (ascii "\r\n") | return false
        if line.size = 2 then return true
      return true
    unless ← conn.relay size onData do return false
    let some _ ← conn.readExact 2 | return false
    conn.readBody head onData toEnd
  else match (head.header? "content-length").bind (fun value => (trimText value).toNat?) with
    | some length => conn.relay length onData
    | none => do
      if toEnd then onData (← conn.readToEnd)
      return true

def Conn.readWholeBody (conn : Conn) (head : Head) (toEnd : Bool) : IO ByteArray := do
  let body ← IO.mkRef ByteArray.empty
  discard <| conn.readBody head (fun data => body.modify (· ++ data)) toEnd
  body.get

partial def Conn.readFrame (conn : Conn) : IO (Option (UInt8 × ByteArray)) := do
  let buffer ← conn.pending.get
  match LeanWs.Frame.parse buffer with
  | .error failure => throw (IO.userError (toString failure))
  | .ok (some (frame, rest)) =>
    conn.pending.set rest
    pure (some (frame.opcode.toUInt8, frame.payload))
  | .ok none =>
    if ← conn.fill then conn.readFrame else pure none

end TestEnv
