import FoundraFaucet.Wire
import FoundraFaucet.TokenWire

namespace FoundraFaucet.Solana

open Lean (Json toJson)

def validAddress (value : String) : Bool := (Wire.decode58 32 value).isSome
def validSignature (value : String) : Bool := (Wire.decode58 64 value).isSome

structure Wallet where
  address : String
  private seed : ByteArray

structure Client where
  url : String

structure Mint where
  address : String
  decimals : Nat

structure SignedTransfer where
  signature : String
  transaction : String
  fee : Nat
  lastValidBlockHeight? : Option Nat := none

inductive Status where
  | unknown
  | processing
  | finalized
  | failed
  deriving BEq, DecidableEq, Repr

private def genesis := "EtWTRABZaYq6iMfeYKouRu166VU2xqa1wcaWoxPkrZBG"
private def systemProgram := "11111111111111111111111111111111"
private def u64Max := 18446744073709551615

private def require (condition : Bool) (message : String) : IO Unit := do
  unless condition do throw (IO.userError message)

private def need (value : Option α) (message : String) : IO α :=
  match value with
  | some result => pure result
  | none => throw (IO.userError message)

private def parseValue (value : Except String α) (message : String) : IO α :=
  match value with
  | .ok result => pure result
  | .error _ => throw (IO.userError message)

private def field (obj : Json) (name : String) : IO Json :=
  parseValue (obj.getObjVal? name) s!"Missing JSON field {name}."

private def number (value : Json) : IO Nat := do
  let n ← parseValue value.getNat? "RPC returned an invalid integer."
  require (n ≤ u64Max) "RPC integer exceeds the unsigned 64-bit range."
  return n

private def runOpenSSL (args : Array String) (key : ByteArray) (expected : Nat) : IO ByteArray := do
  let child ← do
    let child ← IO.Process.spawn {
      cmd := "/usr/bin/openssl", args, stdin := .piped, stdout := .piped, stderr := .null
      env := #[("OPENSSL_CONF", some "/dev/null"), ("OPENSSL_MODULES", none), ("OPENSSL_ENGINES", none)]
    }
    let (input, child) ← child.takeStdin
    input.write key
    input.flush
    pure child
  let output ← (IO.FS.Stream.ofHandle child.stdout).readBinToEnd
  require ((← child.wait) == 0 && output.size == expected) "OpenSSL could not read or use the faucet signing key."
  return output

private def seedDER (seed : ByteArray) : ByteArray :=
  ⟨#[0x30, 0x2e, 0x02, 0x01, 0x00, 0x30, 0x05, 0x06, 0x03, 0x2b, 0x65, 0x70, 0x04, 0x22, 0x04, 0x20]⟩ ++ seed

private def publicDER (publicKey : ByteArray) : ByteArray :=
  ⟨#[0x30, 0x2a, 0x30, 0x05, 0x06, 0x03, 0x2b, 0x65, 0x70, 0x03, 0x21, 0x00]⟩ ++ publicKey

private def derivePublicKey (seed : ByteArray) : IO ByteArray := do
  let derived ← runOpenSSL #["pkey", "-inform", "DER", "-in", "/dev/stdin", "-pubout", "-outform", "DER"]
    (seedDER seed) 44
  let publicKey := derived.extract 12 44
  require (derived.data == (publicDER publicKey).data) "OpenSSL returned an unexpected Ed25519 public key."
  return publicKey

def loadWallet (path : System.FilePath) : IO Wallet := do
  let data ← IO.FS.withFile path .read fun handle => handle.read 513
  require (data.size ≤ 512) "The faucet keypair file is too large."
  let text ← need (String.fromUTF8? data) "The faucet keypair must be UTF-8 JSON."
  let json ← parseValue (Json.parse text) "The faucet keypair is invalid."
  let values ← parseValue json.getArr? "The faucet keypair must be an array."
  require (values.size == 64) "The faucet keypair must contain 64 bytes."
  let bytes ← values.foldlM (fun acc value => do
    let byte ← parseValue value.getNat? "The faucet keypair contains an invalid byte."
    require (byte ≤ 255) "The faucet keypair contains an invalid byte."
    pure (acc.push (UInt8.ofNat byte))) ByteArray.empty
  let seed := bytes.extract 0 32
  let publicKey := bytes.extract 32 64
  require ((← derivePublicKey seed).data == publicKey.data) "The faucet keypair public key does not match its seed."
  return ⟨Wire.base58 publicKey, seed⟩

/-- Generate under the trusted wallet directory. The final hard link is exclusive. -/
def generateWallet (path : System.FilePath) : IO String := do
  let parent ← need path.parent "The faucet keypair path must have a parent directory."
  let staging ← IO.Process.output {
    cmd := "/usr/bin/mktemp", args := #["--", (parent / ".faucet-keypair.XXXXXXXXXX").toString]
  }
  require (staging.exitCode == 0 && staging.stdout.endsWith "\n") "Unable to create private wallet staging file."
  let temp : System.FilePath := (staging.stdout.dropEnd 1).toString
  try
    let seed ← IO.getRandomBytes 32
    let publicKey ← derivePublicKey seed
    let json := (toJson ((seed ++ publicKey).data.map UInt8.toNat)).compress
    IO.FS.writeFile temp (json ++ "\n")
    let result ← IO.Process.output {
      cmd := "/usr/bin/ln", args := #["--no-target-directory", "--", temp.toString, path.toString]
    }
    require (result.exitCode == 0) "Unable to create the faucet keypair without replacing an existing path."
    return Wire.base58 publicKey
  finally
    IO.FS.removeFile temp

private def sign (wallet : Wallet) (message : ByteArray) : IO ByteArray :=
  IO.FS.withTempDir fun directory => do
    let publicMessage := directory / "message"
    IO.FS.writeBinFile publicMessage message
    runOpenSSL #["pkeyutl", "-sign", "-rawin", "-keyform", "DER", "-inkey", "/dev/stdin",
      "-in", publicMessage.toString] (seedDER wallet.seed) 64

private def validUrl (url : String) : Bool :=
  let authority := (url.drop 8).toString.toList.takeWhile (fun ch => ch != '/' && ch != '?')
  url.startsWith "https://" && url.length ≤ 2048 && !authority.isEmpty &&
    !(authority.contains '@') &&
    url.toList.all (fun ch => ch.toNat ≥ 33 && ch.toNat ≤ 126 && ch != '#' && ch != '\\' && ch != '"')

private def quoted (value : String) : String := (Json.str value).compress

private def rpc (c : Client) (method : String) (params : Array Json := #[]) : IO Json := do
  require (validUrl c.url) "The Solana RPC endpoint must be an HTTPS URL."
  let body := (Json.mkObj [("jsonrpc", .str "2.0"), ("id", toJson (1 : Nat)), ("method", .str method),
    ("params", .arr params)]).compress
  let config := "url = " ++ quoted c.url ++ "\n" ++
    "data-binary = " ++ quoted body ++ "\nheader = \"content-type: application/json\"\n"
  let result ← IO.Process.output { cmd := "/usr/bin/curl", args :=
    #["-q", "--proto", "=https", "--globoff", "--no-location", "--silent", "--fail", "--connect-timeout", "5",
      "--max-time", "12", "--max-filesize", "65536", "--config", "-"] } (some config)
  require (result.exitCode == 0) s!"Solana RPC transport failed for {method}."
  let json ← parseValue (Json.parse result.stdout) "Solana RPC returned invalid JSON."
  let id ← number (← field json "id")
  let version ← field json "jsonrpc"
  require (id == 1 && version == .str "2.0" && (json.getObjVal? "error").isOk == false)
    s!"Solana RPC did not complete {method}."
  field json "result"

private def confirmed := Json.mkObj [("commitment", .str "confirmed")]
private def finalized := Json.mkObj [("commitment", .str "finalized")]

def checkDevnet (c : Client) : IO Unit := do
  require ((← rpc c "getGenesisHash") == .str genesis) "The Solana RPC endpoint is not devnet."

def balance (c : Client) (address : String) : IO Nat := do
  require (validAddress address) "Invalid Solana address."
  number (← field (← rpc c "getBalance" #[.str address, finalized]) "value")

private def checkContextSlot (result : Json) (floor : Nat) : IO Unit := do
  let context ← field result "context"
  let observedSlot ← number (← field context "slot")
  require (observedSlot ≥ floor) "The RPC snapshot is behind the requested finalized slot."

private def finalizedAt (slot : Nat) : List (String × Json) :=
  [("commitment", .str "finalized"), ("minContextSlot", toJson slot)]

def blockHeight (c : Client) : IO Nat := do
  checkDevnet c
  number (← rpc c "getBlockHeight" #[finalized])

private def recentBlockhash (c : Client) : IO (ByteArray × Nat) := do
  let latest ← field (← rpc c "getLatestBlockhash" #[confirmed]) "value"
  let hash ← parseValue (← field latest "blockhash").getStr? "Invalid Solana blockhash."
  let blockhash ← need (Wire.decode58 32 hash) "Invalid Solana blockhash."
  return (blockhash, ← number (← field latest "lastValidBlockHeight"))

private def quoteFee (c : Client) (message : ByteArray) : IO Nat := do
  number (← field (← rpc c "getFeeForMessage" #[.str (Wire.base64 message), confirmed]) "value")

private def solGrantMessage (c : Client) (authority recipient : String) (lamports : Nat) :
    IO (ByteArray × Nat) := do
  let payer ← need (Wire.decode58 32 authority) "Invalid faucet address."
  let destination ← need (Wire.decode58 32 recipient) "Invalid Solana recipient."
  require (recipient != authority && recipient != systemProgram) "Choose a distinct Solana recipient."
  require (lamports > 0 && lamports ≤ u64Max) "Invalid transfer amount."
  checkDevnet c
  let (blockhash, lastValidBlockHeight) ← recentBlockhash c
  return (Wire.transferMessage payer destination blockhash lamports, lastValidBlockHeight)

def prepare (c : Client) (wallet : Wallet) (recipient : String) (lamports : Nat) : IO SignedTransfer := do
  let (message, lastValidBlockHeight) ← solGrantMessage c wallet.address recipient lamports
  let fee ← quoteFee c message
  let signature ← sign wallet message
  return {
    signature := Wire.base58 signature
    transaction := Wire.base64 (Wire.transaction signature message)
    fee := fee
    lastValidBlockHeight? := some lastValidBlockHeight
  }

private def decodeMint (authorityKey : ByteArray) (address : String) (account : Json) :
    IO (Option (Mint × Nat)) := do
  if account == .null then return none
  let owner ← field account "owner"
  let executable ← field account "executable"
  require (owner == .str TokenWire.tokenProgram && executable == .bool false) "Expected a legacy SPL Token mint."
  let data ← parseValue (← field account "data").getArr? "Invalid SPL mint account data."
  require (data.size == 2 && data[1]! == .str "base64") "Invalid SPL mint account encoding."
  let encoded ← parseValue data[0]!.getStr? "Invalid SPL mint account data."
  require (encoded.length == 112) "Unexpected SPL mint account length."
  let bytes ← need (Wire.decode64 encoded) "Invalid SPL mint account encoding."
  require (bytes.size == TokenWire.mintSpace && bytes[45]! == 1) "Expected an initialized legacy SPL mint."
  require ((bytes.extract 0 4).data == #[1, 0, 0, 0] && (bytes.extract 4 36).data == authorityKey.data)
    "The SPL mint authority differs from the faucet wallet."
  require ((bytes.extract 46 50).data == #[0, 0, 0, 0]) "The SPL mint must have no freeze authority."
  let supply := (bytes.extract 36 44).data.foldr (fun byte rest => rest * 256 + byte.toNat) 0
  return some (⟨address, bytes[44]!.toNat⟩, supply)

def findMint (c : Client) (authority : Wallet) (address : String)
    (commitment : String := "finalized") : IO (Option Mint) := do
  require (validAddress address) "Invalid SPL mint address."
  require (commitment == "finalized" || commitment == "confirmed") "Invalid mint read commitment."
  let authorityKey ← need (Wire.decode58 32 authority.address) "Invalid SPL mint authority."
  checkDevnet c
  let options := Json.mkObj [("commitment", .str commitment), ("encoding", .str "base64")]
  let account ← field (← rpc c "getAccountInfo" #[.str address, options]) "value"
  return (← decodeMint authorityKey address account).map Prod.fst

def readMint (c : Client) (authority : Wallet) (address : String) : IO Mint := do
  need (← findMint c authority address) "The SPL mint is missing on devnet."

/-- Read a floor-checked finalized treasury balance and verify the configured mint can issue the grant. -/
def availabilityBalance (c : Client) (authority : String) (mint : Option Mint) (grant : Nat) : IO Nat := do
  let authorityKey ← need (Wire.decode58 32 authority) "Invalid faucet address."
  let slot ← number (← rpc c "getSlot" #[finalized])
  let floor := finalizedAt slot
  if let some configured := mint then
    let options := Json.mkObj (("encoding", .str "base64") :: floor)
    let snapshot ← rpc c "getAccountInfo" #[.str configured.address, options]
    checkContextSlot snapshot slot
    let account ← field snapshot "value"
    let (current, supply) ← need (← decodeMint authorityKey configured.address account) "The SPL mint is missing."
    require (current.decimals == configured.decimals && supply + grant ≤ u64Max)
      "The SPL mint cannot issue the configured grant."
  let snapshot ← rpc c "getBalance" #[.str authority, Json.mkObj floor]
  checkContextSlot snapshot slot
  number (← field snapshot "value")

private def rent (c : Client) (accountSize : Nat) : IO Nat := do
  number (← rpc c "getMinimumBalanceForRentExemption" #[toJson accountSize, finalized])

private def quoteDebit (c : Client) (message : ByteArray) (accountRent : Nat) : IO Nat := do
  let fee := (← quoteFee c message) + accountRent
  require (fee ≤ u64Max) "The signed transfer debit exceeds the unsigned 64-bit range."
  return fee

private def signTokenMessage (c : Client) (authority : Wallet) (second : Option Wallet)
    (message : ByteArray) (accountRent lastValidBlockHeight : Nat) : IO SignedTransfer := do
  let fee ← quoteDebit c message accountRent
  let firstSignature ← sign authority message
  let signatures ← match second with
    | some wallet => do
      let secondSignature ← sign wallet message
      pure #[firstSignature, secondSignature]
    | none => pure #[firstSignature]
  return {
    signature := Wire.base58 firstSignature
    transaction := Wire.base64 (TokenWire.transaction signatures message)
    fee := fee
    lastValidBlockHeight? := some lastValidBlockHeight
  }

def prepareMint (c : Client) (authority mintWallet : Wallet) (decimals : Nat) : IO SignedTransfer := do
  require (decimals ≤ 255) "SPL mint decimals must fit in one byte."
  require (authority.address != mintWallet.address) "Use a distinct wallet for the SPL mint address."
  let authorityKey ← need (Wire.decode58 32 authority.address) "Invalid SPL mint authority."
  let mintKey ← need (Wire.decode58 32 mintWallet.address) "Invalid SPL mint address."
  checkDevnet c
  let accountRent ← rent c TokenWire.mintSpace
  let (blockhash, lastValidBlockHeight) ← recentBlockhash c
  let message := TokenWire.createMintMessage authorityKey mintKey blockhash (UInt8.ofNat decimals) accountRent
  signTokenMessage c authority (some mintWallet) message accountRent lastValidBlockHeight

private def tokenGrantMessage (c : Client) (authority : String) (mint : Mint) (recipient : String)
    (amount : Nat) : IO (ByteArray × Nat × Nat) := do
  require (mint.decimals ≤ 255 && amount > 0 && amount ≤ u64Max) "Invalid SPL token amount or decimals."
  require (recipient != systemProgram) "Choose a wallet as the SPL token recipient."
  let authorityKey ← need (Wire.decode58 32 authority) "Invalid SPL mint authority."
  let mintKey ← need (Wire.decode58 32 mint.address) "Invalid SPL mint address."
  let recipientKey ← need (Wire.decode58 32 recipient) "Invalid SPL token recipient."
  checkDevnet c
  let ata ← TokenWire.deriveATA recipientKey mintKey
  let accountRent ← rent c 165
  let (blockhash, lastValidBlockHeight) ← recentBlockhash c
  let message := TokenWire.grantMessage authorityKey mintKey recipientKey ata blockhash
    amount (UInt8.ofNat mint.decimals)
  return (message, accountRent, lastValidBlockHeight)

def prepareTokenGrant (c : Client) (authority : Wallet) (mint : Mint) (recipient : String)
    (amount : Nat) : IO SignedTransfer := do
  let (message, accountRent, lastValidBlockHeight) ← tokenGrantMessage c authority.address mint recipient amount
  signTokenMessage c authority none message accountRent lastValidBlockHeight

/-- Quote the one-signer grant with a representative public recipient. No private key is needed. -/
def quoteGrantFee (c : Client) (authority : String) (mint : Option Mint) (amount : Nat) : IO Nat := do
  -- The recipient changes neither the signer count nor the conservatively charged token account rent.
  let placeholders := (#[1, 2, 3] : Array UInt8).map (fun byte => Wire.base58 ⟨Array.replicate 32 byte⟩)
  let recipient ← need (placeholders.find? (fun address => address != authority &&
    mint.all (·.address != address))) "Could not construct a representative grant."
  match mint with
  | none =>
    let (message, _) ← solGrantMessage c authority recipient amount
    quoteFee c message
  | some mint =>
    let (message, accountRent, _) ← tokenGrantMessage c authority mint recipient amount
    quoteDebit c message accountRent

private def supportedSolTransfer (message : ByteArray) : Bool :=
  if message.size == 150 then
    let amount := (List.range 8).foldl (fun value index =>
      value + message[142 + index]!.toNat * 256 ^ index) 0
    let expected := Wire.transferMessage (message.extract 4 36) (message.extract 36 68)
      (message.extract 100 132) amount
    amount > 0 && message.data == expected.data
  else false

def broadcast (c : Client) (tx : SignedTransfer) : IO Unit := do
  let signature ← need (Wire.decode58 64 tx.signature) "Invalid stored transaction signature."
  require (tx.transaction.length ≥ 288 && tx.transaction.length ≤ 1644) "Invalid stored transfer length."
  let bytes ← need (Wire.decode64 tx.transaction) "Invalid stored transfer encoding."
  let signerCount := bytes[0]!.toNat
  let messageOffset := 1 + 64 * signerCount
  require ((signerCount == 1 || signerCount == 2) && messageOffset < bytes.size &&
      bytes.size ≤ 1232 && (bytes.extract 1 65).data == signature.data)
    "Stored transfer does not contain its recorded signature."
  let message := bytes.extract messageOffset bytes.size
  require ((signerCount == 1 && supportedSolTransfer message) || TokenWire.supportedMessage signerCount message)
    "Unexpected stored Solana instruction layout."
  checkDevnet c
  let options := Json.mkObj [("encoding", .str "base64"), ("preflightCommitment", .str "confirmed"),
    ("skipPreflight", .bool false), ("maxRetries", toJson (0 : Nat))]
  let result ← rpc c "sendTransaction" #[.str tx.transaction, options]
  require (result == .str tx.signature) "Solana returned an unexpected transfer signature."

def status (c : Client) (signature : String) : IO Status := do
  require (validSignature signature) "Invalid Solana transaction signature."
  let values ← field (← rpc c "getSignatureStatuses" #[.arr #[.str signature],
    Json.mkObj [("searchTransactionHistory", .bool true)]]) "value"
  let values ← parseValue values.getArr? "Solana returned invalid signature statuses."
  require (values.size == 1) "Solana returned an unexpected number of signature statuses."
  let record := values[0]!
  if record == .null then return .unknown
  let confirmation ← field record "confirmationStatus"
  if confirmation == .str "finalized" then
    return if (← field record "err") == .null then .finalized else .failed
  require (confirmation == .str "processed" || confirmation == .str "confirmed")
    "Solana returned an unknown confirmation status."
  return .processing

end FoundraFaucet.Solana
