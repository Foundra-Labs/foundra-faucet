import FoundraFaucet.Client

open FoundraFaucet.Client

def main : List String → IO Unit
  | [origin, recipient] => do
    let .ok endpoint := parseEndpoint origin
      | throw (IO.userError "Provide an HTTPS faucet origin or a local loopback origin.")
    let receipt ← claim endpoint recipient
    IO.println (Lean.toJson receipt).pretty
  | _ => throw (IO.userError "Usage: lake env lean --run examples/DevnetClaim.lean <faucet-origin> <recipient-address>")
