# Foundra Faucet

Foundra Faucet is a Lean 4 devnet faucet for Solana. Builders can claim test SOL from Lean, the CLI, a browser form, or the JSON API. Operators can also create a devnet SPL mint and run the faucet in token mode. Each submitted claim has a Solana Explorer link and a machine-readable confirmation status.

The service, client, page rendering, claim policy, Solana transaction encoding, and associated token account derivation are written in Lean 4. The executable uses Lean's HTTP server, OpenSSL for Ed25519 and SHA-256, curl for HTTP requests, and GNU coreutils for file permissions and durable writes. The browser runs without JavaScript. SOL claims use the standard System Program transfer. Token claims use the standard SPL Token and Associated Token Account programs.

## Lean 4 quickstart

For a browser claim, enter your public Solana address in the hosted faucet. The page shows the current grant. Claims depend on the treasury balance and the daily limits. [Open Foundra Faucet](https://faucet.foundralabs.com/)

For Lean and CLI claims, use Linux with Elan, OpenSSL 3, curl, and GNU coreutils. The repository pins Lean 4.36.0. The quickstart uses release `v0.2.0`.

```sh
git clone --branch v0.2.0 --depth 1 https://github.com/Foundra-Labs/foundra-faucet.git
cd foundra-faucet
lake build
```

**Preview with zero funds.** Run `lake exe foundra-faucet` in a shell without treasury configuration and open `http://127.0.0.1:3000/`. The local page is available and claims return HTTP 503 until an operator configures a treasury. The [offline verification suite](#verify-offline) uses a local RPC fixture and ephemeral keys.

**Submit a devnet claim.** Use the hosted faucet or replace `FAUCET_URL` with your own configured faucet origin. Supply only your public Solana address.

```sh
FAUCET_URL='https://faucet.foundralabs.com'
RECIPIENT='REPLACE_WITH_YOUR_PUBLIC_SOLANA_ADDRESS'
lake env lean --run examples/DevnetClaim.lean "$FAUCET_URL" "$RECIPIENT"
```

The CLI offers the same claim and a separate status lookup. Submit through the example or the CLI. Use the returned signature to check the existing claim.

```sh
lake exe foundra-faucet claim "$FAUCET_URL" "$RECIPIENT"
SIGNATURE='REPLACE_WITH_TRANSACTION_SIGNATURE'
lake exe foundra-faucet claim-status "$FAUCET_URL" "$SIGNATURE"
```

The returned JSON includes a `status` and a devnet Explorer link. If the receipt is `submitted` or `pending`, check its signature again until it reports `finalized` or `failed`. `finalized` confirms delivery. Open the Explorer link to inspect the transaction.

## Use the client from a Lean project

Set `lean-toolchain` to `leanprover/lean4:v4.36.0`. Add the pinned dependency to `lakefile.toml`, then run `lake update`.

```toml
[[require]]
name = "FoundraFaucet"
git = "https://github.com/Foundra-Labs/foundra-faucet.git"
rev = "v0.2.0"
```

```lean
import FoundraFaucet.Client

open FoundraFaucet.Client

def requestDevnetFunds (baseUrl recipient : String) : IO Receipt := do
  let endpoint ← match parseEndpoint baseUrl with
    | .ok endpoint => pure endpoint
    | .error reason => throw (IO.userError reason)
  claim endpoint recipient
```

`claim` returns a typed `Receipt` with a `Status`, an `Asset`, and a signature. Use `status endpoint receipt.signature` to get its latest status. Both functions use curl by default. Supply a fixture `Transport` to `claimWith` and `statusWith` to exercise your Lean code offline.

## Enable devnet claims

1. Run the service as a dedicated Linux user. Create a private directory for the wallet and ledger.

   ```sh
   install -d -m 700 var
   export FOUNDRA_FAUCET_STATE_DIR="$PWD/var"
   export FOUNDRA_FAUCET_KEYPAIR="$PWD/var/treasury-keypair.json"
   .lake/build/bin/foundra-faucet keygen
   ```

2. Send devnet test SOL to the public address printed by `keygen`. The initial treasury balance must cover the grant, fee, and reserve. Keep the wallet file private with mode `0600`. A dedicated, existing Solana JSON keypair also works. Run `.lake/build/bin/foundra-faucet address` to read its public address. Keep the ledger with the same treasury and use a separate state directory for a new treasury.
3. Start the service. If using a private HTTPS devnet endpoint, set `FOUNDRA_FAUCET_RPC_URL` through your service's secret store. By default the app listens on loopback. Put an HTTPS reverse proxy in front of it for public access and configure request rate limits at the edge.

   ```sh
   .lake/build/bin/foundra-faucet
   ```

The treasury funds native SOL claims, so claimants need only a recipient address. The operator replenishes the treasury as needed. Use a treasury dedicated to the faucet so out-of-band debits cannot compete with claims.

## Create and dispense an SPL test token

Run token mode as a separate faucet instance with its own dedicated treasury and private state directory if you also operate a SOL faucet. The treasury needs a small devnet SOL balance for mint rent, transaction fees, and new recipients’ associated token accounts.

```sh
install -d -m 700 token-var
export FOUNDRA_FAUCET_STATE_DIR="$PWD/token-var"
export FOUNDRA_FAUCET_KEYPAIR="$PWD/token-var/treasury-keypair.json"
export FOUNDRA_FAUCET_MINT_KEYPAIR="$PWD/token-var/mint-keypair.json"
.lake/build/bin/foundra-faucet keygen
.lake/build/bin/foundra-faucet mint-keygen
```

Fund the treasury address printed by `keygen` with devnet SOL. Then run `.lake/build/bin/foundra-faucet mint-create`. The command prints the mint address and submitted transaction signature. Run the same command again to confirm that the mint finalized and the result reports `ready`. The service persists the signed creation transaction before broadcast and uses the same mint address throughout recovery.

```sh
export FOUNDRA_FAUCET_MINT=REPLACE_WITH_FINALIZED_MINT_ADDRESS
export FOUNDRA_FAUCET_PORT=3001
.lake/build/bin/foundra-faucet
```

Token mode verifies the configured mint’s legacy SPL program owner, decimals, mint authority, and absence of freeze authority. It creates the recipient’s associated token account when needed and mints the fixed grant directly into it. The new token is identified by its mint address. The faucet treasury is the mint authority, and the mint keypair is needed only during initialization. Solana controls native SOL issuance.

| Environment variable | Default | Purpose |
| --- | --- | --- |
| `FOUNDRA_FAUCET_KEYPAIR` | Unset | Path to the owner-only Solana JSON keypair |
| `FOUNDRA_FAUCET_STATE_DIR` | `var` | Existing directory owned by the running user with mode `0700` |
| `FOUNDRA_FAUCET_RPC_URL` | `https://api.devnet.solana.com` | HTTPS RPC checked against the devnet genesis hash |
| `FOUNDRA_FAUCET_HOST` | `127.0.0.1` | HTTP listen address |
| `FOUNDRA_FAUCET_PORT` | `3000` | HTTP listen port |
| `FOUNDRA_FAUCET_GRANT_LAMPORTS` | `250000000` | Fixed grant of 0.25 test SOL per recipient per 24 hours |
| `FOUNDRA_FAUCET_DAILY_LAMPORTS` | `10000000000` | Grant budget over a rolling 24-hour window |
| `FOUNDRA_FAUCET_DAILY_CLAIMS` | `100` | Maximum claims over the same window |
| `FOUNDRA_FAUCET_RESERVE_LAMPORTS` | `250000000` | Minimum retained balance when issuing a grant |
| `FOUNDRA_FAUCET_MINT` | Unset | Finalized mint address that enables token claim mode |
| `FOUNDRA_FAUCET_MINT_KEYPAIR` | Unset | Private mint keypair path for `mint-keygen` and `mint-create` |
| `FOUNDRA_FAUCET_MINT_DECIMALS` | `6` | Decimals used by `mint-create` |
| `FOUNDRA_FAUCET_TOKEN_GRANT` | `10000000` | Token grant in base units, equivalent to 10 tokens with six decimals |
| `FOUNDRA_FAUCET_DAILY_TOKEN_UNITS` | `1000000000` | Rolling 24-hour token grant budget in base units |

The balance check includes the new SOL grant or maximum token account rent, the fee, and a conservative reservation for earlier claims in the rolling window. The ledger serializes issuance and saves each signed transaction before sending it to Solana. Run one instance per treasury and keep the ledger on a local filesystem that supports file locking and atomic rename. Preserve `claims.json` and `mint-creation.json` through restarts and back up the state directory privately. The public server's rolling caps govern its claims. The holder of the mint authority can independently submit token mint transactions.

## API

### Claim availability

Select **Check availability** next to the grant on the faucet page to see its current availability before you enter a wallet address.

`GET /api/availability` reports the configured grant and whether the faucet can currently issue a new one. Supply `recipient` only to check that wallet’s rolling cooldown. Its address is used locally for that check. The response contains the devnet asset and exact grant amount in `lamports` for SOL or `amountBaseUnits` for SPL tokens, with `mint` and `decimals` for SPL tokens.

```sh
curl -sS "$FAUCET_URL/api/availability"
curl -sS --get "$FAUCET_URL/api/availability" --data-urlencode "recipient=$RECIPIENT"
```

HTTP 200 reports `available`, `cooldown`, `daily_limit`, or `treasury_low` in `status`. The `available` boolean is true only when the rolling policy, account rent and fee quote, reserve, and active claim liabilities allow a new grant. HTTP 400 indicates an invalid query or recipient. HTTP 503 reports `inactive` for an unconfigured treasury, `unavailable` when a ledger or live RPC check fails, or `busy` when both availability RPC slots are in use. Each check that reaches the treasury reads the finalized balance and rejects responses behind the RPC’s reported finalized slot. SPL checks also verify the current mint authority, decimals and supply capacity at finalized commitment. Responses use `Cache-Control: no-store`.

Availability is a point-in-time read. A later `POST /api/claims` applies the policy again against current state. To recover a claim during `cooldown`, submit the original recipient through the claim endpoint or check its receipt by signature.

### Claims and status

`POST /api/claims` accepts `application/json` with a `recipient` string and a `Content-Length` header. `GET /api/status?signature=…` checks the claim record and finalized Solana status. `GET /healthz` reports whether the service started with a verified devnet treasury.

```sh
curl -fsS "$FAUCET_URL/api/claims" \
  -H 'Content-Type: application/json' \
  --data '{"recipient":"REPLACE_WITH_A_DEVNET_WALLET_ADDRESS"}'

curl -fsS "$FAUCET_URL/api/status?signature=$SIGNATURE"
```

A claim returns the signature, recipient, asset, Explorer URL, and next eligible claim time. SOL receipts include `lamports`. Token receipts include `mint`, `decimals`, and `amountBaseUnits` as a decimal string. HTTP 202 means submission or confirmation is pending. HTTP 200 with `status: finalized` confirms delivery. HTTP 422 reports a finalized transaction error. HTTP 429 means the daily allocation is currently full. HTTP 503 can mean the treasury is unavailable, below reserve, or serving another claim. Repeat an uncertain request with the same recipient to recover its receipt. During the first 90 seconds the faucet can resubmit the exact stored transaction if the RPC has no status for it. Status lookup is available for seven days.

## Verify offline

```sh
lake build
python3 -B tests/test_e2e.py
```

The integration suite runs locally without a funded treasury or live RPC. The isolated HTTPS fixture and ephemeral keys let it independently check the System Program transfer, SPL mint initialization, recipient token account derivation, grant instructions, Ed25519 signatures, retention across restarts, wrong-network rejection, reserve and daily limits, and recovery after an interrupted RPC response. Lean checks the admission proofs in `FoundraFaucet/Policy.lean` during the build.

## License

Foundra Labs releases Foundra Faucet under the [MIT License](LICENSE).

This is an original implementation of the self-hosted devnet treasury workflow used by the reference faucet. [Reference project](https://github.com/ferric-sol/devnetfaucet)
