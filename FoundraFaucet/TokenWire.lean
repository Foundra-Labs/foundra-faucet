import FoundraFaucet.Wire

namespace FoundraFaucet.TokenWire

def tokenProgram : String := "TokenkegQfeZyiNwAJbNbGKPFXCWuBvf9Ss623VQ5DA"
def associatedTokenProgram : String := "ATokenGPvbdGVxr1b2hvZbsiqW5xWH25efTNsLJA8knL"
def mintSpace : Nat := 82

private def tokenId := (Wire.decode58 32 tokenProgram).get!
private def associatedTokenId := (Wire.decode58 32 associatedTokenProgram).get!
private def systemId : ByteArray := ⟨Array.replicate 32 0⟩

private def littleEndian (bytes : ByteArray) : Nat :=
  bytes.data.foldr (fun b n => n * 256 + b.toNat) 0

private def fieldPrime : Nat := 2 ^ 255 - 19
private def curveD : Nat := 37095705934669439343138083508754565189542113879843219016388785533085940283555

private def fieldPow (value exponent : Nat) : Nat := Id.run do
  let mut result := 1
  let mut base := value
  let mut remaining := exponent
  while remaining > 0 do
    if remaining % 2 == 1 then result := (result * base) % fieldPrime
    base := (base * base) % fieldPrime
    remaining := remaining / 2
  return result

/-- Whether Solana's curve25519-dalek decompressor accepts the compressed Edwards-Y bytes. -/
def isEdwardsPoint (compressed : ByteArray) : Bool := Id.run do
  if compressed.size != 32 then return false
  -- Dalek masks the sign bit and uses the remaining bits as a field element, including
  -- noncanonical field encodings. The sign of x does not change whether a root exists.
  let y := (littleEndian compressed % (2 ^ 255)) % fieldPrime
  let ySquared := (y * y) % fieldPrime
  let u := (ySquared + fieldPrime - 1) % fieldPrime
  let v := (curveD * ySquared + 1) % fieldPrime
  if v == 0 then return false
  -- x² = u/v has a root exactly when u*v is zero or a quadratic residue.
  let radicand := (u * v) % fieldPrime
  return radicand == 0 || fieldPow radicand ((fieldPrime - 1) / 2) == 1

private def sha256 (input : ByteArray) : IO ByteArray := do
  let child ← do
    let child ← IO.Process.spawn {
      cmd := "/usr/bin/openssl", args := #["dgst", "-sha256", "-binary"]
      stdin := .piped, stdout := .piped, stderr := .null
      env := #[("OPENSSL_CONF", some "/dev/null"), ("OPENSSL_MODULES", none), ("OPENSSL_ENGINES", none)]
    }
    let (handle, child) ← child.takeStdin
    handle.write input
    handle.flush
    pure child
  let digest ← (IO.FS.Stream.ofHandle child.stdout).readBinToEnd
  if (← child.wait) != 0 || digest.size != 32 then
    throw (IO.userError "Could not derive the SPL associated token address.")
  return digest

/-- Derive the legacy SPL ATA from `[recipient, TOKEN_PROGRAM, mint]`, searching bumps 255 to 1. -/
def deriveATAWithBump (recipient mint : ByteArray) : IO (ByteArray × UInt8) := do
  if recipient.size != 32 || mint.size != 32 then
    throw (IO.userError "SPL address derivation requires 32-byte public keys.")
  let seeds := recipient ++ tokenId ++ mint
  let marker := associatedTokenId ++ "ProgramDerivedAddress".toUTF8
  let mut remaining : Nat := 255
  while remaining > 0 do
    let bump := remaining.toUInt8
    let candidate ← sha256 (seeds ++ ⟨#[bump]⟩ ++ marker)
    if !isEdwardsPoint candidate then return (candidate, bump)
    remaining := remaining - 1
  throw (IO.userError "No valid SPL associated token address bump exists.")

def deriveATA (recipient mint : ByteArray) : IO ByteArray := do
  return (← deriveATAWithBump recipient mint).1

private structure AccountMeta where
  key : ByteArray
  signer : Bool := false
  writable : Bool := false

private structure Instruction where
  program : ByteArray
  accounts : Array AccountMeta
  data : ByteArray

private def shortVec (value : Nat) : ByteArray := Id.run do
  let mut remaining := value
  let mut bytes := ByteArray.empty
  while remaining >= 128 do
    bytes := bytes.push (128 + remaining % 128).toUInt8
    remaining := remaining / 128
  return bytes.push remaining.toUInt8

private def insertAccount (accounts : Array AccountMeta) (entry : AccountMeta) : Array AccountMeta :=
  match accounts.findIdx? (fun account => account.key.data == entry.key.data) with
  | none => accounts.push entry
  | some i => accounts.modify i fun existing =>
      { existing with signer := existing.signer || entry.signer
                      writable := existing.writable || entry.writable }

private def compile (payer blockhash : ByteArray) (instructions : Array Instruction) : ByteArray := Id.run do
  let mut entries : Array AccountMeta := #[{ key := payer, signer := true, writable := true }]
  for instruction in instructions do
    entries := instruction.accounts.foldl insertAccount (insertAccount entries { key := instruction.program })
  let writableSigners := entries.filter fun a => a.signer && a.writable
  let readonlySigners := entries.filter fun a => a.signer && !a.writable
  let writableUnsigned := entries.filter fun a => !a.signer && a.writable
  let readonlyUnsigned := entries.filter fun a => !a.signer && !a.writable
  let ordered := writableSigners ++ readonlySigners ++ writableUnsigned ++ readonlyUnsigned
  let index := fun key : ByteArray => (ordered.findIdx? (·.key.data == key.data)).get!.toUInt8
  let header : ByteArray := ⟨#[(writableSigners.size + readonlySigners.size).toUInt8,
    readonlySigners.size.toUInt8, readonlyUnsigned.size.toUInt8]⟩
  let keys := ordered.foldl (fun bytes account => bytes ++ account.key) ByteArray.empty
  let mut message := header ++ shortVec ordered.size ++ keys ++ blockhash ++ shortVec instructions.size
  for instruction in instructions do
    let accountIndices : ByteArray := ⟨instruction.accounts.map (fun account => index account.key)⟩
    message := message.push (index instruction.program) ++ shortVec accountIndices.size ++ accountIndices ++
      shortVec instruction.data.size ++ instruction.data
  return message

/-- Create the 82-byte mint account with the supplied rent, then initialize it without freeze authority. -/
def createMintMessage (authority mint blockhash : ByteArray) (decimals : UInt8) (rent : Nat) : ByteArray :=
  compile authority blockhash #[
    { program := systemId
      accounts := #[{ key := authority, signer := true, writable := true },
                    { key := mint, signer := true, writable := true }]
      data := ⟨#[0, 0, 0, 0]⟩ ++ Wire.littleEndian64 rent ++ Wire.littleEndian64 mintSpace ++ tokenId },
    { program := tokenId
      accounts := #[{ key := mint, writable := true }]
      data := ⟨#[20, decimals]⟩ ++ authority ++ ⟨#[0]⟩ }]

/-- Create the recipient's ATA idempotently and mint the fixed grant, checking the mint decimals. -/
def grantMessage (authority mint recipient ata blockhash : ByteArray) (amount : Nat) (decimals : UInt8) : ByteArray :=
  compile authority blockhash #[
    { program := associatedTokenId
      accounts := #[{ key := authority, signer := true, writable := true }, { key := ata, writable := true },
                    { key := recipient }, { key := mint }, { key := systemId }, { key := tokenId }]
      data := ⟨#[1]⟩ },
    { program := tokenId
      accounts := #[{ key := mint, writable := true }, { key := ata, writable := true },
                    { key := authority, signer := true }]
      data := ⟨#[14]⟩ ++ (Wire.littleEndian64 amount).push decimals }]

-- The two supported messages use single-byte shortvec fields. Read only the candidate arguments
-- at their fixed instruction offsets, then reconstruct and compare the entire canonical message.
private def validateCreateMessage (message : ByteArray) : Bool := Id.run do
  if message.size != 261 then return false
  let authority := message.extract 4 36
  let mint := message.extract 36 68
  let blockhash := message.extract 132 164
  let rent := littleEndian (message.extract 174 182)
  let decimals := message[227]!
  return rent > 0 && (createMintMessage authority mint blockhash decimals rent).data == message.data

private def validateGrantMessage (message : ByteArray) : Bool := Id.run do
  let accountCount := (message.data[3]?.getD 0).toNat
  if accountCount < 6 || accountCount > 7 then return false
  let blockhashOffset := 4 + accountCount * 32
  let firstInstruction := blockhashOffset + 32
  if message.size != firstInstruction + 27 then return false
  let account := fun indexOffset => do
    let index := message[indexOffset]!.toNat
    if index < accountCount then
      let offset := 4 + index * 32
      some (message.extract offset (offset + 32))
    else none
  let authority := message.extract 4 36
  let some ata := account (firstInstruction + 4) | return false
  let some recipient := account (firstInstruction + 5) | return false
  let some mint := account (firstInstruction + 6) | return false
  let blockhash := message.extract blockhashOffset firstInstruction
  let amount := littleEndian (message.extract (firstInstruction + 18) (firstInstruction + 26))
  let decimals := message[firstInstruction + 26]!
  return amount > 0 && (grantMessage authority mint recipient ata blockhash amount decimals).data == message.data

/-- Check the full byte representation of a supported mint creation or token grant. -/
def supportedMessage (signerCount : Nat) (message : ByteArray) : Bool :=
  match signerCount with
  | 1 => validateGrantMessage message
  | 2 => validateCreateMessage message
  | _ => false

def transaction (signatures : Array ByteArray) (message : ByteArray) : ByteArray :=
  signatures.foldl (· ++ ·) (shortVec signatures.size) ++ message

end FoundraFaucet.TokenWire
