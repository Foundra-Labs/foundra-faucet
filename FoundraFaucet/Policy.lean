import Lean

namespace FoundraFaucet

open Lean

structure Claim where
  recipient : String
  signature : String
  transaction : String
  claimedAt : Nat
  lamports : Nat
  tokenUnits? : Option Nat := none
  fee : Nat
  deriving Repr, Inhabited, ToJson, FromJson

structure Limits where
  grant : Nat := 250_000_000
  dailyAmount : Nat := 10_000_000_000
  dailyClaims : Nat := 100
  reserve : Nat := 250_000_000
  deriving Repr

inductive Admission where
  | issue
  | replay (claim : Claim)
  | exhausted
  deriving Repr

def daySeconds : Nat := 86_400

def activeClaims (now : Nat) (claims : List Claim) : List Claim :=
  claims.filter (fun claim => now < claim.claimedAt + daySeconds)

def retainedClaims (now : Nat) (claims : List Claim) : List Claim :=
  claims.filter (fun claim => now < claim.claimedAt + 7 * daySeconds)

def claimedAmount (claims : List Claim) : Nat :=
  (claims.map (fun claim => claim.tokenUnits?.getD claim.lamports)).sum

def requiredBalance (limits : Limits) (claimLamports fee : Nat) (claims : List Claim) : Nat :=
  limits.reserve + claimLamports + fee + (claims.map (fun claim => claim.lamports + claim.fee)).sum

def admission (limits : Limits) (active : List Claim) (recipient : Option String) : Admission :=
  match recipient.bind (fun address => active.find? (·.recipient == address)) with
  | some claim => .replay claim
  | none =>
    if claimedAmount active + limits.grant ≤ limits.dailyAmount ∧ active.length < limits.dailyClaims then
      .issue
    else
      .exhausted

def admit (limits : Limits) (active : List Claim) (recipient : String) : Admission :=
  admission limits active (some recipient)

theorem issue_within_daily_limits (limits : Limits) (active : List Claim) (recipient : String)
    (issued : admit limits active recipient = .issue) :
    claimedAmount active + limits.grant ≤ limits.dailyAmount ∧ active.length < limits.dailyClaims := by
  unfold admit admission at issued
  split at issued
  · contradiction
  · split at issued
    · assumption
    · contradiction

theorem repeat_cannot_issue (limits : Limits) (active : List Claim) (recipient : String) (claim : Claim)
    (existing : active.find? (·.recipient == recipient) = some claim) :
    admit limits active recipient = .replay claim := by
  simp [admit, admission, existing]

end FoundraFaucet
