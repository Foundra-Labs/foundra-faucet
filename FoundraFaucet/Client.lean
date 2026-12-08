import FoundraFaucet.Wire
import Std.Net.Addr

namespace FoundraFaucet.Client

open Lean (Json ToJson toJson)

structure Endpoint where private mk ::
  origin : String

private def endpointError :=
  "Use a bare HTTPS origin or an HTTP loopback origin with an explicit port."

private def portNumber (port : String) : Except String Nat := do
  let some number := port.toNat? | throw endpointError
  if number > 0 && number ≤ 65535 then pure number else throw endpointError

private def validHost (host : String) : Bool :=
  let name := if host.endsWith "." then (host.dropEnd 1).toString else host
  !name.isEmpty && host.length ≤ 253 && (name.splitOn ".").all fun label =>
    !label.isEmpty && label.length ≤ 63 && !label.startsWith "-" && !label.endsWith "-" &&
      label.toList.all fun ch => ch.toNat < 128 && (ch.isAlpha || ch.isDigit || ch == '-')

private def hostAndPort (authority : String) : Except String (String × Option Nat) := do
  if authority.startsWith "[" then
    let [hostPart, suffix] := authority.splitOn "]" | throw endpointError
    let address := (hostPart.drop 1).toString
    unless (Std.Net.IPv6Addr.ofString address).isSome do throw endpointError
    let host := "[" ++ address ++ "]"
    if suffix.isEmpty then return (host, none)
    unless suffix.startsWith ":" do throw endpointError
    return (host, some (← portNumber (suffix.drop 1).toString))
  else
    match authority.splitOn ":" with
    | [host] =>
      if validHost host then pure (host, none) else throw endpointError
    | [host, port] =>
      if validHost host then pure (host, some (← portNumber port)) else throw endpointError
    | _ => throw endpointError

def parseEndpoint (value : String) : Except String Endpoint := do
  unless value.length ≤ 2048 && value.toList.all (fun ch =>
      ch.toNat ≥ 33 && ch.toNat ≤ 126 && !['@', '?', '#', '%', '\\', '"'].contains ch) do
    throw endpointError
  let value := value.toLower
  let tls := value.startsWith "https://"
  unless tls || value.startsWith "http://" do throw endpointError
  let rest := (value.drop (if tls then 8 else 7)).toString
  let authority := if rest.endsWith "/" then (rest.dropEnd 1).toString else rest
  let (host, port) ← hostAndPort authority
  unless tls || ((host == "localhost" || host == "127.0.0.1") && port.isSome) do
    throw endpointError
  let portSuffix := (port.map (fun number => ":" ++ toString number)).getD ""
  return ⟨(if tls then "https://" else "http://") ++ host ++ portSuffix⟩

inductive Status where
  | pending
  | submitted
  | finalized
  | failed
  deriving BEq, DecidableEq, Repr

def Status.wireName : Status → String
  | .pending => "pending"
  | .submitted => "submitted"
  | .finalized => "finalized"
  | .failed => "failed"

instance : ToString Status := ⟨Status.wireName⟩

inductive Asset where
  | sol (lamports : Nat)
  | splToken (mint : String) (decimals amountBaseUnits : Nat)
  deriving BEq, DecidableEq, Repr

structure Receipt where
  recipient : String
  signature : String
  status : Status
  asset : Asset
  claimedAt : Nat
  nextClaimAt : Nat
  deriving BEq, DecidableEq, Repr

def Receipt.explorerUrl (receipt : Receipt) : String :=
  s!"https://explorer.solana.com/tx/{receipt.signature}?cluster=devnet"

instance : ToJson Receipt where
  toJson receipt := Json.mkObj ([
    ("status", .str receipt.status.wireName),
    ("network", .str "devnet"),
    ("recipient", .str receipt.recipient),
    ("signature", .str receipt.signature),
    ("explorerUrl", .str receipt.explorerUrl),
    ("claimedAt", toJson receipt.claimedAt),
    ("nextClaimAt", toJson receipt.nextClaimAt)
  ] ++ match receipt.asset with
    | .sol lamports => [("asset", .str "sol"), ("lamports", toJson lamports)]
    | .splToken mint decimals amount =>
      [("asset", .str "spl-token"), ("mint", .str mint), ("decimals", toJson decimals),
        ("amountBaseUnits", .str (toString amount))])

structure Response where
  code : Nat
  body : Json

inductive Request where
  | claim (recipient : String)
  | status (signature : String)
  deriving BEq, DecidableEq, Repr

def Request.method : Request → String
  | .claim _ => "POST"
  | .status _ => "GET"

def Request.path : Request → String
  | .claim _ => "/api/claims"
  | .status signature => "/api/status?signature=" ++ signature

def Request.body : Request → Option Json
  | .claim recipient => some (Json.mkObj [("recipient", .str recipient)])
  | .status _ => none

abbrev Transport := Endpoint → Request → IO Response

private def quoted (text : String) : String := (Json.str text).compress

private def curlTransport : Transport := fun endpoint request => do
  let scheme := if endpoint.origin.startsWith "https://" then "=https" else "=http"
  let config := "url = " ++ quoted (endpoint.origin ++ request.path) ++ "\n" ++
    "request = " ++ quoted request.method ++ "\n" ++
    (match request.body with
      | some body => "data-binary = " ++ quoted body.compress ++ "\nheader = \"content-type: application/json\"\n"
      | none => "") ++
    (if scheme == "=http" then
      let loopback := (endpoint.origin.drop 7).toString
      let resolve := if loopback.startsWith "localhost:" then
        "resolve = " ++ quoted (loopback ++ ":127.0.0.1") ++ "\n" else ""
      "noproxy = \"*\"\n" ++ resolve
    else "")
  let result ← IO.Process.output {
    cmd := "/usr/bin/curl"
    args := #["-q", "--proto", scheme, "--globoff", "--no-location", "--silent", "--connect-timeout", "5",
      "--max-time", "15", "--max-filesize", "65536", "--write-out", "\n%{http_code}", "--config", "-"]
  } (some config)
  unless result.exitCode == 0 do throw (IO.userError "Faucet HTTP transport failed.")
  let trailer := (result.stdout.drop (result.stdout.length - 4)).toString
  let some code := (trailer.drop 1).toString.toNat? |
    throw (IO.userError "Faucet returned an invalid HTTP status.")
  unless trailer.startsWith "\n" && trailer.length == 4 && code ≥ 100 && code ≤ 599 do
    throw (IO.userError "Faucet returned an invalid HTTP status.")
  let body := (Json.parse (result.stdout.dropEnd 4).toString).toOption.getD .null
  return { code, body }

private def maxU64 := 18_446_744_073_709_551_615

private def require (check : Bool) (message : String) : IO Unit := do
  unless check do throw (IO.userError message)

private def field (body : Json) (key : String) : IO Json :=
  match body.getObjVal? key with
  | .ok value => pure value
  | .error _ => throw (IO.userError ("Faucet receipt is missing " ++ key ++ "."))

private def stringField (body : Json) (key : String) : IO String := do
  let .ok value := (← field body key).getStr? |
    throw (IO.userError ("Faucet receipt has invalid " ++ key ++ "."))
  return value

private def natField (body : Json) (key : String) : IO Nat := do
  let .ok value := (← field body key).getNat? |
    throw (IO.userError ("Faucet receipt has invalid " ++ key ++ "."))
  require (value ≤ maxU64) ("Faucet receipt has invalid " ++ key ++ ".")
  return value

private def failure (response : Response) : String :=
  let detail := match (response.body.getObjVal? "status" >>= Json.getStr?).toOption with
    | some "daily_limit" => "The faucet has reached its daily limit."
    | some "inactive" => "The faucet is offline."
    | some "treasury_low" => "The faucet treasury is below its reserve."
    | some "not_found" => "The faucet has no recent receipt for this signature."
    | some "invalid_recipient" => "The faucet declined the recipient address."
    | some "invalid_signature" => "The faucet declined the signature."
    | some "unavailable" => "The faucet is temporarily unavailable."
    | _ => "The faucet did not return a claim receipt."
  s!"Faucet HTTP {response.code}: {detail}"

private def parseAsset (body : Json) : IO Asset := do
  match ← stringField body "asset" with
  | "sol" =>
    require (!((["mint", "decimals", "amountBaseUnits"] : List String).any (fun key => (body.getObjVal? key).isOk)))
      "Faucet receipt contains conflicting asset fields."
    let lamports ← natField body "lamports"
    require (lamports > 0) "Faucet receipt has invalid lamports."
    return .sol lamports
  | "spl-token" =>
    require (!(body.getObjVal? "lamports").isOk) "Faucet receipt contains conflicting asset fields."
    let mint ← stringField body "mint"
    let decimals ← natField body "decimals"
    let rawAmount ← stringField body "amountBaseUnits"
    require ((Wire.decode58 32 mint).isSome && decimals ≤ 255 && rawAmount.length ≤ 20)
      "Faucet receipt contains an invalid token asset."
    let some amount := rawAmount.toNat? | throw (IO.userError "Faucet receipt has invalid amountBaseUnits.")
    require (amount > 0 && amount ≤ maxU64 && toString amount == rawAmount)
      "Faucet receipt has invalid amountBaseUnits."
    return .splToken mint decimals amount
  | _ => throw (IO.userError "Faucet receipt has an unsupported asset.")

private def parseReceipt (response : Response) : IO Receipt := do
  unless response.code == 200 || response.code == 202 || response.code == 422 do
    throw (IO.userError (failure response))
  let body := response.body
  require ((← stringField body "network") == "devnet") "Expected a Solana devnet faucet receipt."
  let status ← match response.code, ← stringField body "status" with
    | 200, "finalized" => pure Status.finalized
    | 202, "submitted" => pure Status.submitted
    | 202, "pending" => pure Status.pending
    | 422, "failed" => pure Status.failed
    | _, _ => throw (IO.userError "The faucet receipt status differs from its HTTP status.")
  let recipient ← stringField body "recipient"
  let signature ← stringField body "signature"
  require ((Wire.decode58 32 recipient).isSome && (Wire.decode58 64 signature).isSome)
    "Faucet receipt has an invalid recipient or signature."
  let asset ← parseAsset body
  let claimedAt ← natField body "claimedAt"
  let nextClaimAt ← natField body "nextClaimAt"
  require (nextClaimAt > claimedAt) "Faucet receipt has invalid claim timing."
  return { recipient, signature, status, asset, claimedAt, nextClaimAt }

def claimWith (transport : Transport) (endpoint : Endpoint) (recipient : String) : IO Receipt := do
  require ((Wire.decode58 32 recipient).isSome) "Enter a canonical Solana recipient address."
  let result ← parseReceipt (← transport endpoint (.claim recipient))
  require (result.recipient == recipient) "The faucet receipt is for a different recipient."
  return result

def statusWith (transport : Transport) (endpoint : Endpoint) (signature : String) : IO Receipt := do
  require ((Wire.decode58 64 signature).isSome) "Enter a canonical Solana transaction signature."
  let result ← parseReceipt (← transport endpoint (.status signature))
  require (result.signature == signature) "The faucet receipt is for a different signature."
  return result

def claim : Endpoint → String → IO Receipt := claimWith curlTransport
def status : Endpoint → String → IO Receipt := statusWith curlTransport

end FoundraFaucet.Client
