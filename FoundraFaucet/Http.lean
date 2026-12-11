import FoundraFaucet.Web
import Lean.Data.Json
import Std.Http

namespace FoundraFaucet.Http

open Lean
open Std Async
open Std.Http

structure Reply where
  code : Nat
  json : Json
  notice : Web.Notice

structure App where
  amount : String
  faucet : Option String
  claim : String → IO Reply
  status : String → IO Reply
  health : IO Reply
  token : Option Web.TokenView := none
  availability : Option (Option String → IO Reply) := none

private abbrev RequestIO := Request Body.Stream
private abbrev ResponseIO := ContextAsync (Response Body.Full)

private def bodyLimit : Nat := 512

private def statusCode (code : Nat) : Status :=
  if 200 ≤ code && code ≤ 599 then
    (Status.ofCode none code.toUInt16).getD .internalServerError
  else .internalServerError

private def respond (status : Status) (media content : String) (allow : Option String := none) :
    ResponseIO := do
  let headers := Response.withStatus status
    |>.header! "content-type" media
    |>.header! "cache-control" "no-store"
    |>.header! "referrer-policy" "no-referrer"
    |>.header! "x-content-type-options" "nosniff"
    |>.header! "content-security-policy"
      "default-src 'none'; style-src 'self'; form-action 'self'; script-src 'none'; base-uri 'none'; frame-ancestors 'none'"
  let headers := match allow with
    | some methods => headers.header! "allow" methods
    | none => headers
  headers.fromBytes content.toUTF8

private inductive Format where
  | browser
  | api

private def reply (app : App) (format : Format) (result : Reply) (recipient : String := "") :
    ResponseIO :=
  let status := statusCode result.code
  match format with
  | .browser => respond status "text/html; charset=utf-8"
      (Web.page app.amount app.faucet (some result.notice) recipient app.token app.availability.isSome)
  | .api => respond status "application/json" result.json.compress

private def errorReply (status : Status) (title detail : String) : Reply :=
  { code := status.toCode.toNat
    json := Json.mkObj [("error", .str detail)]
    notice := { title, detail, kind := "error" } }

private def runCallback (action : IO Reply) : ContextAsync Reply := do
  try
    action
  catch _ =>
    return errorReply .internalServerError "Service unavailable"
      "The faucet could not complete this request."

private def allowsSubmission (headers : Headers) : Bool :=
  match headers.getAll? (.mk "sec-fetch-site") with
  | none => true
  | some #[value] => value.value == "same-origin" || value.value == "none"
  | some _ => false

private def hasMediaType (headers : Headers) (expected : String) : Bool :=
  match headers.getAll? Header.Name.contentType with
  | some #[value] =>
    let media := ((value.value.splitOn ";").headD "").trimAscii.toString
    media.toLower == expected
  | _ => false

private partial def receiveBody (stream : Body.Stream) (bytes : ByteArray) :
    ContextAsync (Except Status ByteArray) := do
  match ← Body.Stream.NextChunk.nextChunk stream with
  | none =>
    if ← ContextAsync.isCancelled then return .error .badRequest
    return .ok bytes
  | some chunk =>
    if bytes.size + chunk.data.size > bodyLimit then return .error .payloadTooLarge
    receiveBody stream (bytes ++ chunk.data)

private def bodyText (request : RequestIO) : ContextAsync (Except Status String) := do
  -- A chunked stream can end without distinguishing a protocol failure from successful EOF.
  -- Require framing we can verify before running a callback that could submit a transfer.
  let headers := request.line.headers
  if (headers.get? Header.Name.transferEncoding).isSome then return .error .lengthRequired
  let some #[value] := headers.getAll? Header.Name.contentLength | return .error .lengthRequired
  let some length := value.value.toNat? | return .error .badRequest
  if length > bodyLimit then return .error .payloadTooLarge
  match ← receiveBody request.body ByteArray.empty with
  | .error status => return .error status
  | .ok bytes =>
    if bytes.size != length then return .error .badRequest
    let some value := String.fromUTF8? bytes | return .error .badRequest
    return .ok value

private def formRecipient (body : String) : Option String := do
  let [key, value] := body.splitOn "=" | none
  let key ← (URI.EncodedQueryParam.fromString? key).bind URI.EncodedQueryParam.decode
  if key != "recipient" then none else
    (URI.EncodedQueryParam.fromString? value).bind URI.EncodedQueryParam.decode

private def jsonRecipient (body : String) : Option String := do
  let json ← (Json.parse body).toOption
  let fields ← json.getObj?.toOption
  if fields.size != 1 then none else
    (json.getObjVal? "recipient" >>= Json.getStr?).toOption

private def claim (app : App) (format : Format) (request : RequestIO) : ResponseIO := do
  unless allowsSubmission request.line.headers do
    return ← reply app format (errorReply .forbidden "Submission blocked"
      "Submit the claim from this faucet or use the JSON endpoint directly.")
  let (media, parse) := match format with
    | .browser => ("application/x-www-form-urlencoded", formRecipient)
    | .api => ("application/json", jsonRecipient)
  unless hasMediaType request.line.headers media do
    return ← reply app format (errorReply .unsupportedMediaType "Unsupported content type"
      s!"Expected {media}.")
  match ← bodyText request with
  | .error status =>
    let detail := match status with
      | .payloadTooLarge => "The claim exceeds 512 bytes."
      | .lengthRequired => "Send the request with a single Content-Length header."
      | _ => "The claim body could not be read."
    reply app format (errorReply status "Invalid claim body" detail)
  | .ok buffer =>
    let some recipient := parse buffer | do
      reply app format (errorReply .badRequest "Invalid claim" "Provide one recipient wallet address.")
    reply app format (← runCallback (app.claim recipient)) recipient

private def status (app : App) (query : Option URI.Query) : ResponseIO := do
  let signature : Option String := do
    let query ← query
    let #[some encoded] := query.findAll "signature" | none
    let value ← encoded.decode
    if value.isEmpty then none else some value
  let some signature := signature | do
    reply app .api (errorReply .badRequest "Invalid signature" "Provide one transaction signature.")
  reply app .api (← runCallback (app.status signature))

private def methodError (allow : String) : ResponseIO :=
  let body := Json.mkObj [("error", .str "Method not allowed.")]
  respond .methodNotAllowed "application/json" body.compress (some allow)

private def availability (app : App) (format : Format) (query : Option URI.Query) : ResponseIO := do
  let some check := app.availability | do
    reply app format (errorReply .notFound "Page not found" "This route does not exist.")
  if let .browser := format then
    unless query.all (fun fields => fields.toArray.isEmpty) do
      return ← reply app format (errorReply .badRequest "Invalid availability link"
        "Open the availability page directly.")
    return ← reply app format (← runCallback (check none))
  let recipient : Option (Option String) := match query.map URI.Query.toArray with
    | none | some #[] => some none
    | some #[(key, some value)] => do
      if key.decode != some "recipient" then none else
        let decoded ← value.decode
        if decoded.isEmpty then none else some (some decoded)
    | _ => none
  let some recipient := recipient | do
    reply app .api (errorReply .badRequest "Invalid availability query" "Use at most one recipient address.")
  reply app .api (← runCallback (check recipient))

private def route (app : App) (request : RequestIO) : ResponseIO := do
  let .originForm path query := request.line.uri | do
    reply app .api (errorReply .badRequest "Invalid request target" "Use an origin-form request target.")
  let method := request.line.method
  match toString path with
  | "/" =>
    if method == .get then
      respond .ok "text/html; charset=utf-8"
        (Web.page app.amount app.faucet (token := app.token) (canCheckAvailability := app.availability.isSome))
    else methodError "GET"
  | "/style.css" =>
    if method == .get then respond .ok "text/css; charset=utf-8" Web.styles
    else methodError "GET"
  | "/claim" => if method == .post then claim app .browser request else methodError "POST"
  | "/api/claims" => if method == .post then claim app .api request else methodError "POST"
  | "/availability" => if method == .get then availability app .browser query else methodError "GET"
  | "/api/availability" => if method == .get then availability app .api query else methodError "GET"
  | "/api/status" => if method == .get then status app query else methodError "GET"
  | "/healthz" =>
    if method == .get then reply app .api (← runCallback app.health) else methodError "GET"
  | _ => reply app .api (errorReply .notFound "Page not found" "This route does not exist.")

private instance : Server.Handler App where
  ResponseBody := Body.Full
  onRequest := route

private def listenAddress (host : String) (port : UInt16) : IO Net.SocketAddress := do
  let host := if host == "localhost" then "127.0.0.1" else host
  if let some address := Net.IPv4Addr.ofString host then return .v4 ⟨address, port⟩
  if let some address := Net.IPv6Addr.ofString host then return .v6 ⟨address, port⟩
  throw (IO.userError "Faucet bind host must be an IP address or localhost.")

def serve (app : App) (host : String) (port : UInt16) : IO Unit := do
  let address ← listenAddress host port
  Async.block do
    let server ← Server.serve address app {
      maxConnections := 64
      maxHeaderBytes := 8192
      maxUriLength := 1024
      maxChunkSize := 4096
      maxBodySize := 4096
      serverName := none
    }
    server.waitShutdown

end FoundraFaucet.Http
