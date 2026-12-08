import FoundraFaucet.Policy
import Std.Time

namespace FoundraFaucet.Store

open Lean System

structure Ledger where
  format : String := "foundra-faucet/claims/v1"
  treasury : String
  mint? : Option String := none
  claims : List Claim := []
  deriving ToJson, FromJson

def nowSeconds : IO Nat := do
  let now ← Std.Time.Timestamp.now
  return now.toSecondsSinceUnixEpoch.val.toNat

private def checkedProcess (cmd : String) (args : Array String) (message : String) : IO String := do
  let output ← IO.Process.output { cmd, args }
  unless output.exitCode == 0 do
    throw (IO.userError message)
  return output.stdout.trimAscii.toString

private def requirePrivatePath (path : FilePath) (mode : String) : IO Unit := do
  let owner ← checkedProcess "id" #["-u"] "Could not identify the faucet user."
  let result ← checkedProcess "stat" #["-Lc", "%a %u", "--", path.toString] "Could not inspect faucet file permissions."
  unless result == s!"{mode} {owner}" do
    throw (IO.userError s!"Faucet path must be owned by the running user and use mode {mode}.")

def keyPath (path : FilePath) : IO FilePath := do
  let path ← IO.FS.realPath path
  let info ← path.metadata
  unless info.type == .file && info.byteSize ≤ 4096 do
    throw (IO.userError "The faucet keypair must be a regular Solana JSON keypair file.")
  requirePrivatePath path "600"
  return path

def directory (path : FilePath) : IO FilePath := do
  let path ← IO.FS.realPath path
  unless (← path.isDir) do
    throw (IO.userError "The faucet state path must be a private directory.")
  requirePrivatePath path "700"
  return path

def syncKeypair (path dir : FilePath) : IO Unit := do
  discard <| checkedProcess "sync" #["--", path.toString, dir.toString] "Could not flush the new faucet keypair."

def readJson [FromJson α] (path : FilePath) : IO α := do
  let info ← path.metadata
  unless info.type == .file && info.byteSize ≤ 10_000_000 do
    throw (IO.userError "The faucet state file has an unsupported type or size.")
  let contents ← IO.FS.readFile path
  let .ok value := (Json.parse contents >>= fromJson? : Except String α)
    | throw (IO.userError "The faucet ledger or state file could not be decoded.")
  return value

def read (dir : FilePath) (treasury : String) (mint : Option String) : IO Ledger := do
  let ledger : Ledger ← readJson (dir / "claims.json")
  unless ledger.format == "foundra-faucet/claims/v1" && ledger.treasury == treasury && ledger.mint? == mint do
    throw (IO.userError "The faucet ledger does not match this treasury, asset, or format.")
  return ledger

def saveJson [ToJson α] (dir : FilePath) (name : String) (value : α) : IO Unit := do
  let staging := dir / (name ++ ".next")
  IO.FS.writeFile staging ((toJson value).compress ++ "\n")
  discard <| checkedProcess "sync" #["--", staging.toString] "Could not flush the faucet ledger."
  IO.FS.rename staging (dir / name)
  discard <| checkedProcess "sync" #["--", dir.toString] "Could not flush the faucet state directory."

def save (dir : FilePath) (ledger : Ledger) : IO Unit := saveJson dir "claims.json" ledger

def withLock (dir : FilePath) (run : IO α) : IO α := do
  let lock ← IO.FS.Handle.mk (dir / "claims.lock") .append
  unless ← lock.tryLock do
    throw (IO.userError "Another faucet process is using this ledger.")
  try
    run
  finally
    lock.unlock

def withLedger (dir : FilePath) (treasury : String) (mint : Option String) (run : IO α) : IO α :=
  withLock dir do
    if !(← (dir / "claims.json").pathExists) then
      save dir { treasury, mint? := mint }
    discard <| read dir treasury mint
    run

end FoundraFaucet.Store
