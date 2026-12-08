import Lean

namespace FoundraFaucet.Wire

private def base58Digits := "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz".toList.toArray

private def digits58 : Nat → Nat → List Char → List Char
  | 0, _, result => result
  | fuel + 1, value, result =>
    if value == 0 then result
    else digits58 fuel (value / 58) (base58Digits[value % 58]! :: result)

def base58 (bytes : ByteArray) : String := Id.run do
  let value := bytes.data.foldl (fun n byte => n * 256 + byte.toNat) 0
  let zeros := (bytes.data.toList.takeWhile (· == 0)).length
  return String.ofList (List.replicate zeros '1' ++ digits58 (bytes.size * 2) value [])

def decode58 (width : Nat) (encoded : String) : Option ByteArray := do
  if encoded.isEmpty || encoded.length > 2 * width then none else
    let value ← encoded.toList.foldlM (fun n digit => do
      let index ← base58Digits.findIdx? (· == digit)
      pure (n * 58 + index)) 0
    if value >= 256 ^ width then none else
      let bytes := (List.range width).foldl (fun acc i =>
        acc.push (UInt8.ofNat (value / 256 ^ (width - i - 1) % 256))) ByteArray.empty
      if base58 bytes == encoded then some bytes else none

private def base64Digits := "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/".toList.toArray

def base64 (bytes : ByteArray) : String := Id.run do
  let mut digits : Array Char := #[]
  for group in [: (bytes.size + 2) / 3] do
    let i := group * 3
    let a := bytes[i]!.toNat
    let b := (bytes.data[i + 1]?.getD 0).toNat
    let c := (bytes.data[i + 2]?.getD 0).toNat
    digits := digits.push base64Digits[a / 4]!
    digits := digits.push base64Digits[(a % 4 * 16 + b / 16)]!
    digits := digits.push (if i + 1 < bytes.size then base64Digits[(b % 16 * 4 + c / 64)]! else '=')
    digits := digits.push (if i + 2 < bytes.size then base64Digits[c % 64]! else '=')
  return String.ofList digits.toList

def decode64 (encoded : String) : Option ByteArray := do
  let digits := encoded.toList.toArray
  if digits.size % 4 != 0 then return ← none
  let mut bytes := ByteArray.empty
  for group in [: digits.size / 4] do
    let i := group * 4
    let a ← base64Digits.findIdx? (· == digits[i]!)
    let b ← base64Digits.findIdx? (· == digits[i + 1]!)
    bytes := bytes.push (UInt8.ofNat (a * 4 + b / 16))
    if digits[i + 2]! != '=' then
      let c ← base64Digits.findIdx? (· == digits[i + 2]!)
      bytes := bytes.push (UInt8.ofNat (b % 16 * 16 + c / 4))
      if digits[i + 3]! != '=' then
        let d ← base64Digits.findIdx? (· == digits[i + 3]!)
        bytes := bytes.push (UInt8.ofNat (c % 4 * 64 + d))
  if base64 bytes == encoded then some bytes else none

def littleEndian64 (value : Nat) : ByteArray :=
  (List.range 8).foldl (fun acc i => acc.push (UInt8.ofNat (value / 256 ^ i))) ByteArray.empty

/-- Legacy message with one signer and one SystemProgram transfer instruction. -/
def transferMessage (payer recipient blockhash : ByteArray) (lamports : Nat) : ByteArray :=
  ⟨#[1, 0, 1, 3]⟩ ++ payer ++ recipient ++ ⟨Array.replicate 32 0⟩ ++ blockhash ++
  ⟨#[1, 2, 2, 0, 1, 12, 2, 0, 0, 0]⟩ ++ littleEndian64 lamports

def transaction (signature message : ByteArray) : ByteArray :=
  ⟨#[1]⟩ ++ signature ++ message

end FoundraFaucet.Wire
