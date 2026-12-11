import FoundraFaucet.Client
import FoundraFaucet.Http
import FoundraFaucet.Solana
import FoundraFaucet.Store
import Std.Sync.Mutex
import Std.Sync.Semaphore

namespace FoundraFaucet

open Lean System

private def setting (name fallback : String) : IO String := do
  return (← IO.getEnv name).getD fallback

private def boundedSetting (name : String) (fallback minimum maximum : Nat) : IO Nat := do
  let raw ← setting name (toString fallback)
  let some number := raw.toNat? | throw (IO.userError s!"{name} must be an integer.")
  unless minimum ≤ number && number ≤ maximum do
    throw (IO.userError s!"{name} must be between {minimum} and {maximum}.")
  return number

private def reserveSetting : IO Nat :=
  boundedSetting "FOUNDRA_FAUCET_RESERVE_LAMPORTS" 250_000_000 0 1_000_000_000_000

private def loadLimits (mint : Option Solana.Mint) : IO Limits := do
  let (grant, dailyAmount) ← if mint.isSome then do
    let grant ← boundedSetting "FOUNDRA_FAUCET_TOKEN_GRANT" 10_000_000 1 1_000_000_000_000_000
    let daily ← boundedSetting "FOUNDRA_FAUCET_DAILY_TOKEN_UNITS" 1_000_000_000 grant 18_446_744_073_709_551_615
    pure (grant, daily)
  else do
    let grant ← boundedSetting "FOUNDRA_FAUCET_GRANT_LAMPORTS" 250_000_000 1_000_000 10_000_000_000
    let daily ← boundedSetting "FOUNDRA_FAUCET_DAILY_LAMPORTS" 10_000_000_000 grant 1_000_000_000_000
    pure (grant, daily)
  let dailyClaims ← boundedSetting "FOUNDRA_FAUCET_DAILY_CLAIMS" 100 1 500
  let reserve ← reserveSetting
  return { grant, dailyAmount, dailyClaims, reserve }

private def formatAmount (units decimals : Nat) : String :=
  let scale := 10 ^ decimals
  let whole := toString (units / scale)
  let fraction := units % scale
  if fraction == 0 then whole else
  let digits := toString (scale + fraction)
  let decimal := (digits.drop 1).toString
  whole ++ "." ++ String.ofList ((decimal.toList.reverse.dropWhile (· == '0')).reverse)

private def problem (code : Nat) (reason title detail : String) : Http.Reply :=
  { code
    json := Json.mkObj [("status", toJson reason), ("message", toJson detail)]
    notice := { title, detail, kind := "error" } }

private def unconfigured : Http.Reply :=
  problem 503 "inactive" "Faucet is offline" "The devnet treasury has not been configured."

private def unavailable : Http.Reply :=
  problem 503 "unavailable" "Faucet temporarily unavailable" "Wait a moment, then try again."

private def assetFields : Option Solana.Mint → List (String × Json)
  | none => [("asset", toJson "sol")]
  | some mint => [("asset", toJson "spl-token"), ("mint", toJson mint.address), ("decimals", toJson mint.decimals)]

private def availabilityNotice (state : String) : Web.Notice :=
  match state with
  | "available" => {
      title := "Claims are available"
      kind := "success"
      detail := "Enter a wallet address to request the current devnet grant." }
  | "daily_limit" => {
      title := "Daily faucet limit reached"
      kind := "error"
      detail := "Try again as earlier claims leave the 24-hour window." }
  | "treasury_low" => {
      title := "Treasury needs a top-up"
      kind := "error"
      detail := "The faucet has reached its devnet reserve." }
  | "busy" => { title := "Availability check is busy", kind := "pending", detail := "Try the check again shortly." }
  | "inactive" => unconfigured.notice
  | _ => unavailable.notice

private def availabilityReply (limits : Limits) (mint : Option Solana.Mint) (state : String)
    (code : Nat) : Http.Reply :=
  let grant := if mint.isSome then ("amountBaseUnits", toJson (toString limits.grant))
    else ("lamports", toJson limits.grant)
  { code
    json := Json.mkObj ([("status", toJson state), ("available", toJson (state == "available")),
      ("network", toJson "devnet"), grant] ++ assetFields mint)
    notice := availabilityNotice state }

private def health (wallet : Option String) (mint : Option Solana.Mint) : Http.Reply :=
  let state := if wallet.isSome then "ready" else "inactive"
  { code := if wallet.isSome then 200 else 503
    json := Json.mkObj ([("status", toJson state), ("network", toJson "devnet"), ("treasury", toJson wallet)] ++
      assetFields mint)
    notice := unconfigured.notice }

private def receipt (mint : Option Solana.Mint) (claim : Claim) (code : Nat) (state title detail kind : String) : Http.Reply :=
  let explorerUrl := s!"https://explorer.solana.com/tx/{claim.signature}?cluster=devnet"
  let amount := match claim.tokenUnits? with
    | none => ("lamports", toJson claim.lamports)
    | some units => ("amountBaseUnits", toJson (toString units))
  { code
    json := Json.mkObj ([
      ("status", toJson state), ("network", toJson "devnet"), ("recipient", toJson claim.recipient),
      amount, ("signature", toJson claim.signature),
      ("explorerUrl", toJson explorerUrl), ("claimedAt", toJson claim.claimedAt),
      ("nextClaimAt", toJson (claim.claimedAt + daySeconds))] ++ assetFields mint)
    notice := { title, detail, kind, signature := some claim.signature } }

private def submitted (mint : Option Solana.Mint) (claim : Claim) : Http.Reply :=
  receipt mint claim 202 "submitted" "Claim submitted" "Open the Solana receipt to watch for finalization." "pending"

private def pending (mint : Option Solana.Mint) (claim : Claim) : Http.Reply :=
  receipt mint claim 202 "pending" "Claim confirmation pending"
    "Check the Solana receipt or submit the same wallet again to recover this claim." "pending"

private def observed (mint : Option Solana.Mint) (claim : Claim) : Solana.Status → Http.Reply
  | .unknown => pending mint claim
  | .processing => submitted mint claim
  | .finalized => receipt mint claim 200 "finalized"
    (if mint.isSome then "Test tokens minted" else "Test SOL delivered") "Solana finalized this devnet claim." "success"
  | .failed => receipt mint claim 422 "failed" "Claim failed on devnet"
    "Solana finalized this transaction with an error. Check the receipt for details." "error"

private structure Service where
  client : Solana.Client
  wallet : Solana.Wallet
  mint : Option Solana.Mint
  limits : Limits
  state : FilePath
  gate : Std.Mutex Unit
  availabilityGate : Std.Semaphore

private def send (service : Service) (claim : Claim) : IO Http.Reply := do
  try
    Solana.broadcast service.client { signature := claim.signature, transaction := claim.transaction, fee := claim.fee }
    return submitted service.mint claim
  catch _ =>
    return pending service.mint claim

private def replay (service : Service) (now : Nat) (claim : Claim) : IO Http.Reply := do
  let status ← try some <$> Solana.status service.client claim.signature catch _ => pure none
  match status with
  | none => pure (pending service.mint claim)
  | some .unknown =>
    if claim.claimedAt ≤ now && now < claim.claimedAt + 90 then send service claim else pure (pending service.mint claim)
  | some known => pure (observed service.mint claim known)

private def issue (service : Service) (recipient : String) (ledger : Store.Ledger)
    (active : List Claim) : IO Http.Reply := do
  let transfer ← match service.mint with
    | none => Solana.prepare service.client service.wallet recipient service.limits.grant
    | some mint => Solana.prepareTokenGrant service.client service.wallet mint recipient service.limits.grant
  if let some existing := ledger.claims.find? (·.signature == transfer.signature) then
    return pending service.mint existing
  let balance ← Solana.balance service.client service.wallet.address
  let lamports := if service.mint.isSome then 0 else service.limits.grant
  if balance < requiredBalance service.limits lamports transfer.fee active then
    return problem 503 "treasury_low" "Treasury needs a top-up" "The faucet has reached its devnet reserve."
  let now ← Store.nowSeconds
  let claim : Claim := {
    recipient
    signature := transfer.signature
    transaction := transfer.transaction
    claimedAt := now
    lamports
    tokenUnits? := service.mint.map (fun _ => service.limits.grant)
    fee := transfer.fee }
  Store.save service.state { ledger with claims := claim :: retainedClaims now ledger.claims }
  send service claim

private def validRecipient (wallet recipient : String) : Bool :=
  Solana.validAddress recipient && recipient != wallet && recipient != "11111111111111111111111111111111"

private def claimFor (service : Service) (recipient : String) : IO Http.Reply := do
  unless validRecipient service.wallet.address recipient do
    return problem 400 "invalid_recipient" "Check wallet address" "Enter a valid Solana recipient address."
  let result ← service.gate.tryAtomically do
    let ledger ← Store.read service.state service.wallet.address (service.mint.map (·.address))
    let now ← Store.nowSeconds
    let active := activeClaims now ledger.claims
    match admit service.limits active recipient with
    | .exhausted =>
      pure (problem 429 "daily_limit" "Daily faucet limit reached" "Try again as earlier claims leave the 24-hour window.")
    | .replay claim =>
      Solana.checkDevnet service.client
      replay service now claim
    | .issue => issue service recipient ledger active
  return result.getD unavailable

private def availabilityDenial (limits : Limits) (active : List Claim) (recipient : Option String) : Option String :=
  match admission limits active recipient with
  | .issue => none
  | .replay _ => some "cooldown"
  | .exhausted => some "daily_limit"

private def checkAvailability (service : Service) (recipient : Option String) : IO Http.Reply := do
  let respond := availabilityReply service.limits service.mint
  let wallet := service.wallet.address
  unless recipient.all (validRecipient wallet) do return respond "invalid_recipient" 400
  let readActive := do
    let ledger ← Store.read service.state wallet (service.mint.map (·.address))
    return activeClaims (← Store.nowSeconds) ledger.claims
  try
    if let some reason := availabilityDenial service.limits (← readActive) recipient then
      return respond reason 200
    unless ← service.availabilityGate.tryAcquire do return respond "busy" 503
    try
      let fee ← Solana.quoteGrantFee service.client wallet service.mint service.limits.grant
      let balance ← Solana.availabilityBalance service.client wallet service.mint service.limits.grant
      -- Refresh the atomically replaced ledger after RPC so a claim saved while quoting counts.
      let active ← readActive
      if let some reason := availabilityDenial service.limits active recipient then
        return respond reason 200
      let lamports := if service.mint.isSome then 0 else service.limits.grant
      let state := if balance ≥ requiredBalance service.limits lamports fee active then "available" else "treasury_low"
      return respond state 200
    finally
      service.availabilityGate.release
  catch _ =>
    return respond "unavailable" 503

private def checkClaim (service : Service) (signature : String) : IO Http.Reply := do
  unless Solana.validSignature signature do
    return problem 400 "invalid_signature" "Check signature" "Enter a valid Solana transaction signature."
  let ledger ← Store.read service.state service.wallet.address (service.mint.map (·.address))
  let now ← Store.nowSeconds
  let some claim := (retainedClaims now ledger.claims).find? (·.signature == signature)
    | return problem 404 "not_found" "Claim unavailable" "This signature is outside the faucet’s recent records."
  Solana.checkDevnet service.client
  return observed service.mint claim (← Solana.status service.client signature)

private def rpcClient : IO Solana.Client := do
  return { url := ← setting "FOUNDRA_FAUCET_RPC_URL" "https://api.devnet.solana.com" }

private def stateDirectory : IO FilePath :=
  do Store.directory ⟨← setting "FOUNDRA_FAUCET_STATE_DIR" "var"⟩

private def start : IO Unit := do
  let host ← setting "FOUNDRA_FAUCET_HOST" "127.0.0.1"
  let port ← boundedSetting "FOUNDRA_FAUCET_PORT" 3000 1 65_535
  let mintAddress := (← IO.getEnv "FOUNDRA_FAUCET_MINT").filter (!·.isEmpty)
  let key := (← IO.getEnv "FOUNDRA_FAUCET_KEYPAIR").filter (!·.isEmpty)
  match key with
  | none =>
    if mintAddress.isSome then throw (IO.userError "A token faucet needs its treasury keypair.")
    let limits ← loadLimits none
    Http.serve {
      amount := formatAmount limits.grant 9
      faucet := none
      claim := fun _ => pure unconfigured
      availability := some (fun _ => pure (availabilityReply limits none "inactive" 503))
      status := fun _ => pure unconfigured
      health := pure (health none none) } host (UInt16.ofNat port)
  | some path =>
    let wallet ← Solana.loadWallet (← Store.keyPath ⟨path⟩)
    let dir ← stateDirectory
    let client ← rpcClient
    Solana.checkDevnet client
    let mint ← mintAddress.mapM (Solana.readMint client wallet)
    let limits ← loadLimits mint
    let amount := formatAmount limits.grant ((mint.map (·.decimals)).getD 9)
    Store.withLedger dir wallet.address mintAddress do
      let availabilityGate ← Std.Semaphore.new 2
      let service : Service := { wallet, client, mint, limits, state := dir, availabilityGate, gate := ← Std.Mutex.new () }
      Http.serve {
        amount
        faucet := some wallet.address
        token := mint.map (fun mint => { address := mint.address, decimals := mint.decimals })
        claim := claimFor service
        availability := some (checkAvailability service)
        status := checkClaim service
        health := pure (health (some wallet.address) mint) } host (UInt16.ofNat port)

private def configuredKeyPath (name : String) : IO FilePath := do
  let some path ← (·.filter (!·.isEmpty)) <$> IO.getEnv name
    | throw (IO.userError s!"Set {name} to the wallet path.")
  return ⟨path⟩

private def createKeypair (settingName : String) : IO Unit := do
  let path ← configuredKeyPath settingName
  let some name := path.fileName | throw (IO.userError "Provide a filename for the faucet keypair.")
  unless name != "." && name != ".." do
    throw (IO.userError "Provide a filename for the faucet keypair.")
  let dir ← Store.directory (path.parent.getD ⟨"."⟩)
  let destination := dir / name
  let address ← Solana.generateWallet destination
  Store.syncKeypair destination dir
  IO.println address

private def showTreasury : IO Unit := do
  let wallet ← Solana.loadWallet (← Store.keyPath (← configuredKeyPath "FOUNDRA_FAUCET_KEYPAIR"))
  IO.println wallet.address

private structure MintCreation where
  authority : String
  mint : String
  decimals : Nat
  signature : String
  transaction : String
  cost : Nat
  lastValidBlockHeight : Nat
  deriving ToJson, FromJson

private def mintReceipt (mint : String) (decimals : Nat) (state : String) (signature : Option String := none) : IO Unit :=
  let mintUrl := s!"https://explorer.solana.com/address/{mint}?cluster=devnet"
  let transactionUrl := signature.map (fun sig => s!"https://explorer.solana.com/tx/{sig}?cluster=devnet")
  IO.println (Json.mkObj [("status", toJson state), ("network", toJson "devnet"),
    ("mint", toJson mint), ("decimals", toJson decimals), ("mintExplorerUrl", toJson mintUrl),
    ("signature", toJson signature), ("explorerUrl", toJson transactionUrl)]).compress

private def submitMint (client : Solana.Client) (receipt : MintCreation) : IO Unit := do
  let state ← try
    Solana.broadcast client { signature := receipt.signature, transaction := receipt.transaction, fee := receipt.cost }
    pure "submitted"
  catch _ =>
    pure "pending"
  mintReceipt receipt.mint receipt.decimals state (some receipt.signature)

private def prepareMintCreation (client : Solana.Client) (authority mint : Solana.Wallet) (decimals : Nat)
    (dir : FilePath) : IO Unit := do
  let transfer ← Solana.prepareMint client authority mint decimals
  let some lastValidBlockHeight := transfer.lastValidBlockHeight?
    | throw (IO.userError "The mint creation transaction is missing its expiration height.")
  let reserve ← reserveSetting
  let balance ← Solana.balance client authority.address
  if balance < transfer.fee + reserve then
    throw (IO.userError "Fund the treasury on devnet before creating the mint. It must cover mint rent, fees, and the reserve.")
  let receipt : MintCreation := {
    authority := authority.address
    mint := mint.address
    decimals
    signature := transfer.signature
    transaction := transfer.transaction
    cost := transfer.fee
    lastValidBlockHeight }
  Store.saveJson dir "mint-creation.json" receipt
  submitMint client receipt

private def createMint : IO Unit := do
  let authority ← Solana.loadWallet (← Store.keyPath (← configuredKeyPath "FOUNDRA_FAUCET_KEYPAIR"))
  let mint ← Solana.loadWallet (← Store.keyPath (← configuredKeyPath "FOUNDRA_FAUCET_MINT_KEYPAIR"))
  unless authority.address != mint.address do
    throw (IO.userError "Use a separate mint keypair and treasury keypair.")
  let decimals ← boundedSetting "FOUNDRA_FAUCET_MINT_DECIMALS" 6 0 255
  let dir ← stateDirectory
  let client ← rpcClient
  Store.withLock dir do
    if ← (dir / "claims.json").pathExists then
      discard <| Store.read dir authority.address (some mint.address)
    Solana.checkDevnet client
    if let some current ← Solana.findMint client authority mint.address then
      unless current.decimals == decimals do
        throw (IO.userError "The existing mint uses different decimals.")
      mintReceipt mint.address decimals "ready"
    else if ← (dir / "mint-creation.json").pathExists then
      let previous : MintCreation ← Store.readJson (dir / "mint-creation.json")
      unless previous.authority == authority.address && previous.mint == mint.address && previous.decimals == decimals do
        throw (IO.userError "The saved mint creation belongs to a different treasury or mint configuration.")
      match ← Solana.status client previous.signature with
      | .failed => throw (IO.userError s!"Mint creation finalized with an error. Solana devnet signature {previous.signature}")
      | .finalized | .processing => mintReceipt mint.address decimals "confirming" (some previous.signature)
      | .unknown =>
        if (← Solana.blockHeight client) > previous.lastValidBlockHeight then
          prepareMintCreation client authority mint decimals dir
        else
          submitMint client previous
    else
      prepareMintCreation client authority mint decimals dir

private def clientEndpoint (origin : String) : IO Client.Endpoint :=
  match Client.parseEndpoint origin with
  | .ok endpoint => pure endpoint
  | .error reason => throw (IO.userError reason)

private def usage := "Foundra Faucet is a Lean 4 faucet for Solana devnet.\n\n\
  foundra-faucet serve\n\
  foundra-faucet claim <faucet-origin> <recipient-address>\n\
  foundra-faucet claim-status <faucet-origin> <transaction-signature>\n\
  foundra-faucet keygen|address|mint-keygen|mint-create\n\n\
Claims and status checks print a JSON receipt. Use an HTTPS faucet origin or a local loopback origin."

def run : List String → IO Unit
  | [] | ["serve"] => start
  | ["keygen"] => createKeypair "FOUNDRA_FAUCET_KEYPAIR"
  | ["address"] => showTreasury
  | ["mint-keygen"] => createKeypair "FOUNDRA_FAUCET_MINT_KEYPAIR"
  | ["mint-create"] => createMint
  | ["claim", origin, recipient] => do
    let receipt ← Client.claim (← clientEndpoint origin) recipient
    IO.println (toJson receipt).compress
  | ["claim-status", origin, signature] => do
    let receipt ← Client.status (← clientEndpoint origin) signature
    IO.println (toJson receipt).compress
  | ["--help"] => IO.println usage
  | _ => throw (IO.userError usage)

end FoundraFaucet

def main := FoundraFaucet.run
