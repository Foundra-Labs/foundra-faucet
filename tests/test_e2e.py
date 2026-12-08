"""Exercise the compiled Lean faucet against a local, authenticated HTTPS RPC.

Run after `lake build` with `python3 tests/test_e2e.py`. All keys are generated
inside a temporary directory. The mocked RPC never sends a transaction.
"""

import base64
from concurrent.futures import ThreadPoolExecutor
from contextlib import contextmanager
from hashlib import sha256
from http.client import HTTPConnection
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import os
from pathlib import Path
import socket
import ssl
import subprocess
import tempfile
import threading
import time
import unittest


BINARY = Path(__file__).resolve().parents[1] / ".lake/build/bin/foundra-faucet"
DEVNET = "EtWTRABZaYq6iMfeYKouRu166VU2xqa1wcaWoxPkrZBG"
MAINNET = "5eykt4UsFv8P8NJdTREpY1vzqKqZKvdpKuc147dw2d"
BASE58 = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz"
GRANT = 250_000_000
TOKEN_GRANT = 10_000_000
TOKEN_DECIMALS = 6
MINT_RENT = 1_461_600
TOKEN_RENT = 2_039_280
RECIPIENT = bytes([3]) * 32
OTHER_RECIPIENT = bytes([4]) * 32
BLOCKHASH = bytes([9]) * 32


def base58(data):
    """Test-side encoding, independent of the faucet's Base58 implementation."""
    leading_zeros = len(data) - len(data.lstrip(b"\0"))
    value = int.from_bytes(data, "big")
    digits = []
    while value:
        value, digit = divmod(value, 58)
        digits.append(BASE58[digit])
    return "1" * leading_zeros + "".join(reversed(digits))


def decode58(text):
    value = 0
    for character in text:
        value = value * 58 + BASE58.index(character)
    leading_ones = len(text) - len(text.lstrip("1"))
    return bytes(leading_ones) + value.to_bytes((value.bit_length() + 7) // 8, "big")


SYSTEM_PROGRAM = bytes(32)
TOKEN_PROGRAM = decode58("TokenkegQfeZyiNwAJbNbGKPFXCWuBvf9Ss623VQ5DA")
ATA_PROGRAM = decode58("ATokenGPvbdGVxr1b2hvZbsiqW5xWH25efTNsLJA8knL")


def ed25519_curve_point(encoded):
    prime = 2**255 - 19
    y = (int.from_bytes(encoded, "little") & (2**255 - 1)) % prime
    d = -121665 * pow(121666, -1, prime) % prime
    x_squared = (y*y - 1) * pow((d*y*y + 1) % prime, -1, prime) % prime
    return pow(x_squared, (prime - 1) // 2, prime) in (0, 1)


def associated_token_address(owner, mint):
    """Derive the associated token account independently of the Lean client."""
    for bump in range(255, -1, -1):
        candidate = sha256(owner + TOKEN_PROGRAM + mint + bytes([bump]) +
                           ATA_PROGRAM + b"ProgramDerivedAddress").digest()
        if not ed25519_curve_point(candidate):
            return candidate
    raise AssertionError("Unable to derive a fixture token account")


def parse_legacy_message(message):
    """Decode the bounded compact lengths used by the two fixture instructions."""
    signers, readonly_signers, readonly_unsigned, key_count = message[:4]
    key_end = 4 + key_count * 32
    keys = [message[start:start + 32] for start in range(4, key_end, 32)]
    assert message[key_end:key_end + 32] == BLOCKHASH
    cursor = key_end + 32
    assert message[cursor] == 2, "Expected exactly two token instructions"
    cursor += 1
    instructions = []
    for _ in range(2):
        program, account_count = message[cursor:cursor + 2]
        cursor += 2
        accounts = [keys[index] for index in message[cursor:cursor + account_count]]
        cursor += account_count
        data_size = message[cursor]
        cursor += 1
        assert data_size < 128
        instructions.append((keys[program], accounts, message[cursor:cursor + data_size]))
        cursor += data_size
    assert cursor == len(message), "Unexpected trailing transaction message bytes"
    return (signers, readonly_signers, readonly_unsigned), keys, instructions


def openssl(*args):
    return subprocess.run(["openssl", *map(str, args)], check=True, capture_output=True).stdout


def tls_fixture(directory):
    cert = directory / "rpc-cert.pem"
    tls_key = directory / "rpc-key.pem"
    openssl("req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1", "-sha256",
            "-subj", "/CN=Foundra Faucet Offline RPC", "-addext", "subjectAltName=IP:127.0.0.1",
            "-keyout", tls_key, "-out", cert)

    return cert, tls_key


def keypair_fixture(directory, name):
    payer_pem = directory / f"{name}.pem"
    payer_public = directory / f"{name}-public.pem"
    payer_json = directory / f"{name}.json"
    openssl("genpkey", "-algorithm", "Ed25519", "-out", payer_pem)
    openssl("pkey", "-in", payer_pem, "-pubout", "-out", payer_public)
    seed = openssl("pkey", "-in", payer_pem, "-outform", "DER")[-32:]
    wallet = openssl("pkey", "-pubin", "-in", payer_public, "-outform", "DER")[-32:]
    payer_json.write_text(json.dumps(list(seed + wallet)))
    payer_json.chmod(0o600)
    return payer_json, payer_public, wallet


class Rpc:
    def __init__(self, directory, cert, tls_key, payer_public, wallet):
        self.directory = directory
        self.payer_public = payer_public
        self.wallet = wallet
        self.genesis = DEVNET
        self.balance = 5_000_000_000
        self.finalized_slot = 12
        self.balance_slot = 12
        self.balance_options = []
        self.hold_availability_slots = False
        self.slot_requests_started = threading.Semaphore(0)
        self.release_slot_responses = threading.Event()
        self.calls = []
        self.quoted_recipients = []
        self.failures = []
        self.transfers = []
        self.mint_creations = []
        self.mint = None
        self.mint_public = None
        self.mint_exists = False
        self.mint_authority = wallet
        self.mint_decimals = TOKEN_DECIMALS
        self.mint_supply = 0
        self.mint_slot = 12
        self.mint_options = []
        self.freeze_authority = None
        self.finalized = set()
        self.lose_send_response = False
        self.lock = threading.Lock()

        rpc = self

        class Handler(BaseHTTPRequestHandler):
            def log_message(self, *_args):
                pass

            def do_POST(self):
                try:
                    body = self.rfile.read(int(self.headers["Content-Length"]))
                    request = json.loads(body)
                    result = rpc.handle(request)
                    if rpc.hold_availability_slots and request["method"] == "getSlot":
                        rpc.slot_requests_started.release()
                        assert rpc.release_slot_responses.wait(timeout=8), "Timed out holding the availability RPC"
                    if result is None:
                        self.close_connection = True
                        return
                    content = {"jsonrpc": "2.0", "id": 1, "result": result}
                except Exception as error:
                    with rpc.lock:
                        rpc.failures.append(str(error))
                    content = {"jsonrpc": "2.0", "id": 1,
                               "error": {"code": -32603, "message": "Unexpected mock RPC request"}}
                body = json.dumps(content).encode()
                self.send_response(200)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Length", str(len(body)))
                self.end_headers()
                self.wfile.write(body)

        self.server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        context.load_cert_chain(cert, tls_key)
        self.server.socket = context.wrap_socket(self.server.socket, server_side=True)
        self.url = f"https://127.0.0.1:{self.server.server_port}/"
        self.thread = threading.Thread(target=self.server.serve_forever, daemon=True)
        self.thread.start()

    def close(self):
        self.server.shutdown()
        self.server.server_close()
        self.thread.join(timeout=5)

    def handle(self, request):
        method = request["method"]
        params = request["params"]
        assert request["jsonrpc"] == "2.0" and request["id"] == 1
        with self.lock:
            self.calls.append(method)
            if method == "getGenesisHash":
                return self.genesis
            if method == "getBalance":
                assert params[0] == base58(self.wallet)
                assert params[1]["commitment"] == "finalized"
                if "minContextSlot" in params[1]:
                    assert params[1]["minContextSlot"] == self.finalized_slot
                self.balance_options.append(params[1])
                return {"context": {"slot": self.balance_slot}, "value": self.balance}
            if method == "getSlot":
                assert params == [{"commitment": "finalized"}]
                return self.finalized_slot
            if method == "getLatestBlockhash":
                return {"context": {"slot": 12}, "value": {
                    "blockhash": base58(BLOCKHASH), "lastValidBlockHeight": 1000}}
            if method == "getBlockHeight":
                return 13
            if method == "getFeeForMessage":
                message = base64.b64decode(params[0], validate=True)
                _, recipient = self.check_message(message, quote=True)
                self.quoted_recipients.append(recipient)
                return {"context": {"slot": 12}, "value": 5_000 * message[0]}
            if method == "getMinimumBalanceForRentExemption":
                assert self.mint is not None
                return {82: MINT_RENT, 165: TOKEN_RENT}[params[0]]
            if method == "getAccountInfo":
                assert self.mint is not None
                return self.account_info(params)
            if method == "sendTransaction":
                assert params[1]["encoding"] == "base64"
                wire = base64.b64decode(params[0], validate=True)
                signer_count = wire[0]
                message = wire[1 + signer_count*64:]
                assert signer_count == message[0], "Signed wire count differs from message signer count"
                mode, recipient = self.check_message(message)
                keys = [self.payer_public, self.mint_public] if mode == "mint-create" else [self.payer_public]
                assert signer_count == len(keys)
                for index, key in enumerate(keys):
                    self.verify_signature(wire[1 + index*64:1 + (index + 1)*64], message, key)
                signature = wire[1:65]
                signature_text = base58(signature)
                if mode == "mint-create":
                    saved = json.loads((self.directory / "state/mint-creation.json").read_text())
                    assert saved["signature"] == signature_text and saved["transaction"] == params[0], (
                        "Mint creation reached RPC before its wire bytes were saved")
                    self.mint_creations.append(signature_text)
                    self.finalized.add(signature_text)
                    self.mint_exists = True
                    return signature_text
                ledger = json.loads((self.directory / "state/claims.json").read_text())
                assert any(claim["signature"] == signature_text and claim["transaction"] == params[0]
                           for claim in ledger["claims"]), "Transfer reached RPC before its wire bytes were saved"
                self.transfers.append((recipient, signature_text))
                if self.lose_send_response:
                    self.lose_send_response = False
                    return None
                return signature_text
            if method == "getSignatureStatuses":
                submitted = {signature for _, signature in self.transfers} | set(self.mint_creations)
                return {"context": {"slot": 13}, "value": [
                    {"slot": 13, "confirmations": None if signature in self.finalized else 0, "err": None,
                     "confirmationStatus": "finalized" if signature in self.finalized else "processed"}
                    if signature in submitted else None for signature in params[0]]}
            raise AssertionError(f"Unexpected RPC method {method!r}")

    def verify_signature(self, signature, message, key):
        signature_path = self.directory / "mock-signature.bin"
        message_path = self.directory / "mock-message.bin"
        signature_path.write_bytes(signature)
        message_path.write_bytes(message)
        openssl("pkeyutl", "-verify", "-pubin", "-inkey", key,
                "-rawin", "-in", message_path, "-sigfile", signature_path)

    def account_info(self, params):
        address, options = params
        assert options["commitment"] in ("confirmed", "finalized") and options["encoding"] == "base64"
        if address == base58(self.mint):
            self.mint_options.append(options)
            freeze = (1).to_bytes(4, "little") + self.freeze_authority if self.freeze_authority else bytes(36)
            mint_data = ((1).to_bytes(4, "little") + self.mint_authority + self.mint_supply.to_bytes(8, "little")
                         + bytes([self.mint_decimals, 1]) + freeze)
            value = {"data": [base64.b64encode(mint_data).decode("ascii"), "base64"], "executable": False,
                     "lamports": MINT_RENT, "owner": base58(TOKEN_PROGRAM), "rentEpoch": 0, "space": 82}
            return {"context": {"slot": self.mint_slot}, "value": value if self.mint_exists else None}
        expected = {base58(associated_token_address(owner, self.mint)) for owner in (RECIPIENT, OTHER_RECIPIENT)}
        assert address in expected, "Unexpected token account lookup"
        return {"context": {"slot": 12}, "value": None}

    def check_message(self, message, *, quote=False):
        """Validate the canonical instructions and every account's signer and write scope."""
        recipients = (RECIPIENT, OTHER_RECIPIENT)
        if quote:
            recipients += tuple(bytes([value]) * 32 for value in (1, 2, 3))
        if self.mint is not None:
            return self.check_token_message(message, recipients)
        recipient = message[36:68]
        assert recipient in recipients, "Unexpected transfer recipient"
        header = bytes([1, 0, 1, 3])  # One signer, one read-only unsigned key, three keys.
        instruction = bytes([1, 2, 2, 0, 1, 12])  # One instruction, System Program, payer and recipient.
        instruction_data = (2).to_bytes(4, "little") + GRANT.to_bytes(8, "little")
        expected = header + self.wallet + recipient + bytes(32) + BLOCKHASH + instruction + instruction_data
        assert message == expected, "Unexpected Solana transfer message or grant amount"
        return "sol", base58(recipient)

    def check_token_message(self, message, recipients):
        header, keys, instructions = parse_legacy_message(message)
        assert keys[0] == self.wallet
        if header[0] == 2:
            assert header == (2, 0, 2) and len(keys) == 4 and keys[1] == self.mint
            assert set(keys[2:]) == {SYSTEM_PROGRAM, TOKEN_PROGRAM}
            create = bytes(4) + MINT_RENT.to_bytes(8, "little") + (82).to_bytes(8, "little") + TOKEN_PROGRAM
            init = bytes([20, TOKEN_DECIMALS]) + self.wallet + bytes(1)
            assert instructions == [(SYSTEM_PROGRAM, [self.wallet, self.mint], create),
                                    (TOKEN_PROGRAM, [self.mint], init)], "Unexpected mint creation instructions"
            return "mint-create", None
        assert header == (1, 0, 4) and len(keys) == 7
        program, accounts, create = instructions[0]
        payer, ata, recipient, mint, system, token = accounts
        assert recipient in recipients
        assert {keys[1], keys[2]} == {ata, self.mint}
        assert set(keys[3:]) == {recipient, SYSTEM_PROGRAM, TOKEN_PROGRAM, ATA_PROGRAM}
        assert ata == associated_token_address(recipient, self.mint), "Recipient associated token address did not match"
        assert (program, payer, mint, system, token, create) == (
            ATA_PROGRAM, self.wallet, self.mint, SYSTEM_PROGRAM, TOKEN_PROGRAM, b"\x01")
        data = bytes([14]) + TOKEN_GRANT.to_bytes(8, "little") + bytes([TOKEN_DECIMALS])
        assert instructions[1] == (TOKEN_PROGRAM, [self.mint, ata, self.wallet], data), "Unexpected MintToChecked"
        return "spl-token", base58(recipient)


def http(port, method, path, data=None):
    connection = HTTPConnection("127.0.0.1", port, timeout=10)
    try:
        body = data if isinstance(data, bytes) else json.dumps(data) if data is not None else None
        headers = {"Content-Type": "application/json"} if body is not None else {}
        connection.request(method, path, body=body, headers=headers)
        response = connection.getresponse()
        raw = response.read()
        return response.status, json.loads(raw) if raw and "json" in response.headers.get("Content-Type", "") else raw
    finally:
        connection.close()


def available_port():
    with socket.socket() as probe:
        probe.bind(("127.0.0.1", 0))
        return probe.getsockname()[1]


class TestFaucet(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="foundra-faucet-offline.")
        self.addCleanup(tmp.cleanup)
        self.directory = Path(tmp.name)
        cert, tls_key = tls_fixture(self.directory)
        self.keypair, public, wallet = keypair_fixture(self.directory, "treasury")
        self.cert = cert
        self.rpc = Rpc(self.directory, cert, tls_key, public, wallet)
        self.addCleanup(self.rpc.close)
        self.addCleanup(lambda: self.assertEqual(self.rpc.failures, []))
        self.state = self.directory / "state"
        self.state.mkdir(mode=0o700)

    def register_mint(self, exists=True):
        self.mint_keypair, self.rpc.mint_public, self.rpc.mint = keypair_fixture(self.directory, "mint")
        self.rpc.mint_exists = exists
        return base58(self.rpc.mint)

    def spawn(self, port, *, keypair=True, daily=GRANT * 2, mint=None, daily_tokens=TOKEN_GRANT * 2, command=()):
        env = {name: value for name, value in os.environ.items() if not name.startswith("FOUNDRA_FAUCET_")}
        env.update(FOUNDRA_FAUCET_PORT=str(port), FOUNDRA_FAUCET_HOST="127.0.0.1",
                   FOUNDRA_FAUCET_RPC_URL=self.rpc.url, FOUNDRA_FAUCET_STATE_DIR=str(self.state),
                   FOUNDRA_FAUCET_GRANT_LAMPORTS=str(GRANT), FOUNDRA_FAUCET_DAILY_LAMPORTS=str(daily),
                   FOUNDRA_FAUCET_RESERVE_LAMPORTS="1000000000", CURL_CA_BUNDLE=str(self.cert),
                   NO_PROXY="127.0.0.1,localhost", no_proxy="127.0.0.1,localhost")
        if keypair:
            env["FOUNDRA_FAUCET_KEYPAIR"] = str(self.keypair)
        if mint:
            env.update(FOUNDRA_FAUCET_MINT=mint, FOUNDRA_FAUCET_TOKEN_GRANT=str(TOKEN_GRANT),
                       FOUNDRA_FAUCET_DAILY_TOKEN_UNITS=str(daily_tokens))
        if command == ("mint-create",):
            env.update(FOUNDRA_FAUCET_MINT_KEYPAIR=str(self.mint_keypair),
                       FOUNDRA_FAUCET_MINT_DECIMALS=str(TOKEN_DECIMALS))
        return subprocess.Popen([BINARY, *command], env=env, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)

    @contextmanager
    def faucet(self, **config):
        port = available_port()
        health_status = 200 if config.get("keypair", True) else 503
        with self.spawn(port, **config) as process:
            try:
                deadline = time.monotonic() + 10
                while time.monotonic() < deadline:
                    if process.poll() is not None:
                        self.fail(f"Faucet did not start: {process.communicate()[0].decode(errors='replace')}")
                    try:
                        if http(port, "GET", "/healthz")[0] == health_status:
                            break
                    except OSError:
                        pass
                    time.sleep(0.025)
                else:
                    self.fail("Faucet did not become ready")
                yield port
            finally:
                if process.poll() is None:
                    process.terminate()
                try:
                    process.communicate(timeout=5)
                except subprocess.TimeoutExpired:
                    process.kill()
                    process.communicate()

    def claim(self, port, recipient=RECIPIENT):
        return http(port, "POST", "/api/claims", {"recipient": base58(recipient)})

    def availability(self, port, recipient=None):
        path = "/api/availability"
        if recipient is not None:
            path += f"?recipient={base58(recipient)}"
        return http(port, "GET", path)

    def test_preview_refuses_claim_without_wallet(self):
        with self.faucet(keypair=False) as port:
            self.assertEqual(http(port, "GET", "/healthz")[1]["status"], "inactive")
            self.assertEqual(self.claim(port)[0], 503)
            status, availability = self.availability(port)
            self.assertEqual(status, 503)
            self.assertEqual((availability["available"], availability["status"]), (False, "inactive"))
        self.assertEqual(self.rpc.calls, [])

    def test_availability_reads_effective_grant_without_reserving_or_sending(self):
        self.rpc.balance = 1_000_000_000 + GRANT + 5_000
        with self.faucet() as port:
            ledger = self.state / "claims.json"
            original = ledger.read_bytes()
            before = len(self.rpc.calls)
            expected = (200, {"available": True, "status": "available", "network": "devnet",
                              "asset": "sol", "lamports": GRANT})
            self.assertEqual(self.availability(port), expected)
            self.assertEqual(self.availability(port), expected)
            self.assertEqual(self.availability(port, RECIPIENT), expected)
            self.assertEqual(ledger.read_bytes(), original)
            self.assertEqual(self.rpc.calls[before:], ["getGenesisHash", "getLatestBlockhash", "getFeeForMessage",
                                                     "getSlot", "getBalance"] * 3)
            self.assertEqual(self.rpc.balance_options, [{"commitment": "finalized", "minContextSlot": 12}] * 3)
            self.assertEqual(self.rpc.quoted_recipients, [base58(bytes([1]) * 32)] * 3)
            before = len(self.rpc.calls)
            self.assertEqual(http(port, "POST", "/api/availability", {})[0], 405)
            for query in ("recipient", "recipient=", "recipient=not-a-wallet", "recipient=a&recipient=b", "wallet=x"):
                self.assertEqual(http(port, "GET", f"/api/availability?{query}")[0], 400)
            self.assertEqual(len(self.rpc.calls), before)
            self.assertEqual(http(port, "GET", "/healthz")[1]["status"], "ready")
        self.assertEqual(self.rpc.transfers, [])

    def test_browser_checks_global_availability_without_wallet_or_scripts(self):
        with self.faucet() as port:
            before = len(self.rpc.calls)
            status, home = http(port, "GET", "/")
            self.assertEqual(status, 200)
            self.assertIn(b"href='/availability#claim'>Check availability</a>", home)
            self.assertEqual(len(self.rpc.calls), before)
            recipient = base58(RECIPIENT)
            status, invalid = http(port, "GET", f"/availability?recipient={recipient}")
            self.assertEqual(status, 400)
            self.assertNotIn(recipient.encode(), invalid)
            self.assertEqual(len(self.rpc.calls), before)
            status, result = http(port, "GET", "/availability")
            self.assertEqual(status, 200)
            self.assertIn(b"<strong>Claims are available</strong>", result)
            self.assertIn(b"<strong>0.25 test SOL</strong>", result)
            self.assertIn(b"action='/claim' method='post'", result)
            self.assertIn(b"name='recipient' type='text' value=''", result)
            self.assertNotIn(b"<script", result)
            self.rpc.balance = 0
            status, result = http(port, "GET", "/availability")
            self.assertEqual(status, 200)
            self.assertIn(b"<strong>Treasury needs a top-up</strong>", result)
            self.assertEqual(json.loads((self.state / "claims.json").read_text())["claims"], [])
        self.assertEqual(self.rpc.transfers, [])

    def test_availability_counts_pending_liability_and_reports_cooldown(self):
        self.rpc.lose_send_response = True
        with self.faucet() as port:
            self.rpc.balance = 1_000_000_000 + GRANT + 4_999
            status, result = self.availability(port)
            self.assertEqual((status, result["available"], result["status"]), (200, False, "treasury_low"))
            self.rpc.balance += 1
            status, pending = self.claim(port)
            self.assertEqual((status, pending["status"]), (202, "pending"))
            ledger = self.state / "claims.json"
            original = ledger.read_bytes()
            before = len(self.rpc.calls)
            status, result = self.availability(port, RECIPIENT)
            self.assertEqual((status, result["available"], result["status"]), (200, False, "cooldown"))
            self.assertEqual(set(result), {"available", "status", "network", "asset", "lamports"})
            self.assertEqual(len(self.rpc.calls), before)
            self.rpc.balance += GRANT + 4_999
            status, result = self.availability(port, OTHER_RECIPIENT)
            self.assertEqual((status, result["available"], result["status"]), (200, False, "treasury_low"))
            self.rpc.balance += 1
            self.assertTrue(self.availability(port, OTHER_RECIPIENT)[1]["available"])
            self.assertEqual(ledger.read_bytes(), original)
            self.assertNotIn("getSignatureStatuses", self.rpc.calls[before:])
            self.assertNotIn("sendTransaction", self.rpc.calls[before:])
        self.assertEqual(self.rpc.transfers, [(base58(RECIPIENT), pending["signature"])])

    def test_availability_reports_daily_capacity_independently_of_health(self):
        with self.faucet(daily=GRANT) as port:
            self.assertEqual(self.claim(port)[0], 202)
            before = len(self.rpc.calls)
            status, result = self.availability(port)
            self.assertEqual((status, result["available"], result["status"]), (200, False, "daily_limit"))
            self.assertEqual(self.availability(port, OTHER_RECIPIENT)[1]["status"], "daily_limit")
            self.assertEqual(self.availability(port, RECIPIENT)[1]["status"], "cooldown")
            self.assertEqual(http(port, "GET", "/healthz")[1]["status"], "ready")
            self.assertEqual(len(self.rpc.calls), before)

    def test_availability_bounds_rpc_fanout_without_blocking_claims(self):
        self.rpc.hold_availability_slots = True
        with self.faucet() as port, ThreadPoolExecutor(max_workers=2) as requests:
            queued = [requests.submit(self.availability, port) for _ in range(2)]
            try:
                for _ in queued:
                    self.assertTrue(self.rpc.slot_requests_started.acquire(timeout=5))
                before = len(self.rpc.calls)
                status, result = self.availability(port)
                self.assertEqual((status, result["available"], result["status"]), (503, False, "busy"))
                self.assertEqual(len(self.rpc.calls), before)
                self.assertEqual(self.claim(port)[0], 202)
            finally:
                self.rpc.release_slot_responses.set()
            for pending in queued:
                status, result = pending.result(timeout=10)
                self.assertEqual((status, result["available"]), (200, True))
            self.assertTrue(self.availability(port)[1]["available"])
        self.assertEqual(len(self.rpc.transfers), 1)

    def test_availability_fails_closed_on_stale_or_invalid_rpc(self):
        with self.faucet() as port:
            self.assertTrue(self.availability(port)[1]["available"])
            expected = (503, {"available": False, "status": "unavailable", "network": "devnet",
                              "asset": "sol", "lamports": GRANT})
            self.rpc.balance_slot = self.rpc.finalized_slot - 1
            self.assertEqual(self.availability(port), expected)
            self.rpc.balance_slot = self.rpc.finalized_slot
            self.rpc.balance = None
            self.assertEqual(self.availability(port), expected)
            self.rpc.balance = 5_000_000_000
            self.rpc.genesis = MAINNET
            self.assertEqual(self.availability(port), expected)
            self.assertEqual(http(port, "GET", "/healthz")[0], 200)
        self.assertEqual(self.rpc.transfers, [])

    def test_token_availability_counts_ata_rent_and_exact_grant(self):
        mint = self.register_mint()
        self.rpc.balance = 1_000_000_000 + TOKEN_RENT + 4_999
        with self.faucet(mint=mint) as port:
            status, result = self.availability(port)
            self.assertEqual((status, result["available"], result["status"]), (200, False, "treasury_low"))
            self.assertEqual((result["asset"], result["mint"], result["decimals"], result["amountBaseUnits"]),
                             ("spl-token", mint, TOKEN_DECIMALS, str(TOKEN_GRANT)))
            self.rpc.balance += 1
            self.assertTrue(self.availability(port, RECIPIENT)[1]["available"])
            self.assertEqual(json.loads((self.state / "claims.json").read_text())["claims"], [])
        self.assertEqual(self.rpc.transfers, [])
        self.assertIn("getMinimumBalanceForRentExemption", self.rpc.calls)

    def test_token_availability_revalidates_finalized_mint_authority_and_supply(self):
        mint = self.register_mint()
        self.rpc.mint_supply = (1 << 64) - 1 - TOKEN_GRANT
        with self.faucet(mint=mint) as port:
            self.assertTrue(self.availability(port)[1]["available"])
            self.assertEqual(self.rpc.mint_options[-1], {
                "encoding": "base64", "commitment": "finalized", "minContextSlot": self.rpc.finalized_slot})
            for field, value in (("mint_slot", self.rpc.finalized_slot - 1), ("mint_exists", False),
                                 ("mint_authority", OTHER_RECIPIENT), ("freeze_authority", OTHER_RECIPIENT),
                                 ("mint_decimals", TOKEN_DECIMALS + 1), ("mint_supply", self.rpc.mint_supply + 1)):
                with self.subTest(field=field):
                    original = getattr(self.rpc, field)
                    try:
                        setattr(self.rpc, field, value)
                        status, result = self.availability(port)
                        self.assertEqual((status, result["available"], result["status"]), (503, False, "unavailable"))
                    finally:
                        setattr(self.rpc, field, original)
            self.assertTrue(self.availability(port)[1]["available"])
            self.assertEqual(json.loads((self.state / "claims.json").read_text())["claims"], [])
        self.assertEqual(self.rpc.transfers, [])

    def test_lean_client_claim_and_finalized_status(self):
        recipient = base58(RECIPIENT)
        with self.faucet() as port:
            origin = f"http://127.0.0.1:{port}"
            claimed = subprocess.run([BINARY, "claim", origin, recipient], capture_output=True, text=True, timeout=10, check=True)
            receipt = json.loads(claimed.stdout)
            self.assertEqual((receipt["status"], receipt["recipient"], receipt["lamports"]), ("submitted", recipient, GRANT))
            self.assertEqual(receipt["network"], "devnet")
            signature = receipt["signature"]
            self.assertEqual(self.rpc.transfers, [(recipient, signature)])
            self.rpc.finalized.add(signature)
            endpoint = subprocess.run([BINARY, "claim-status", origin, signature], capture_output=True, text=True, timeout=10, check=True)
            final = json.loads(endpoint.stdout)
            self.assertEqual((final["status"], final["signature"], final["explorerUrl"]),
                             ("finalized", signature, f"https://explorer.solana.com/tx/{signature}?cluster=devnet"))
            self.assertEqual(self.rpc.transfers, [(recipient, signature)])

    def test_lean_client_rejects_non_loopback_http_and_inactive_faucet(self):
        recipient = base58(RECIPIENT)
        unsafe = subprocess.run([BINARY, "claim", "http://example.com", recipient], capture_output=True, text=True, timeout=10)
        self.assertNotEqual(unsafe.returncode, 0)
        with self.faucet(keypair=False) as port:
            origin = f"http://127.0.0.1:{port}"
            inactive = subprocess.run([BINARY, "claim", origin, recipient], capture_output=True, text=True, timeout=10)
            self.assertNotEqual(inactive.returncode, 0)
            self.assertIn("503", inactive.stderr)
        self.assertEqual(self.rpc.calls, [])

    def test_non_devnet_startup_is_rejected_without_sending(self):
        self.rpc.genesis = MAINNET
        self.assert_startup_fails("not devnet")
        self.assertEqual(self.rpc.calls, ["getGenesisHash"])

    def test_keygen_is_private_and_refuses_overwrite(self):
        path = self.state / "generated-keypair.json"
        env = dict(os.environ, FOUNDRA_FAUCET_KEYPAIR=str(path))
        keygen = subprocess.run([BINARY, "keygen"], env=env, capture_output=True, text=True, check=True, timeout=10)
        address = subprocess.run([BINARY, "address"], env=env, capture_output=True, text=True, check=True, timeout=10)
        self.assertEqual(keygen.stdout, address.stdout)
        self.assertEqual(path.stat().st_mode & 0o777, 0o600)
        original = path.read_bytes()
        self.assertEqual(len(json.loads(original)), 64)
        duplicate = subprocess.run([BINARY, "keygen"], env=env, capture_output=True, text=True, timeout=10)
        self.assertNotEqual(duplicate.returncode, 0)
        self.assertEqual(duplicate.stdout, "")
        self.assertEqual(path.read_bytes(), original)
        self.assertEqual(list(self.state.iterdir()), [path])
        self.assertEqual(self.rpc.calls, [])

    def assert_startup_fails(self, reason, **config):
        before = len(self.rpc.transfers), len(self.rpc.mint_creations)
        with self.spawn(available_port(), **config) as process:
            try:
                log = process.communicate(timeout=10)[0].decode(errors="replace")
            finally:
                if process.poll() is None:
                    process.kill()
                    process.communicate()
        self.assertNotEqual(process.returncode, 0, log)
        self.assertIn(reason, log.lower())
        self.assertEqual((len(self.rpc.transfers), len(self.rpc.mint_creations)), before)

    def test_signed_claim_replay_limit_and_restart(self):
        recipient = base58(RECIPIENT)
        with self.faucet(daily=GRANT) as port:
            for invalid in [b"{", {}, {"recipient": "not-a-wallet"}, {"recipient": "1" * 31}]:
                self.assertEqual(http(port, "POST", "/api/claims", invalid)[0], 400)
            self.assertEqual(http(port, "POST", "/api/claims", b" " * 513)[0], 413)
            self.assertEqual(self.rpc.transfers, [])
            with ThreadPoolExecutor(max_workers=2) as requests:
                results = list(requests.map(self.claim, [port, port]))
            self.assertTrue(all(result[0] in (200, 202, 503) for result in results), results)
            submitted = [result[1] for result in results if result[0] == 202]
            self.assertTrue(submitted, results)
            receipt = submitted[0]
            self.assertEqual(receipt["recipient"], recipient)
            self.assertEqual(receipt["lamports"], GRANT)
            self.assertEqual(receipt["status"], "submitted")
            signature = receipt["signature"]
            self.assertEqual({result[1]["signature"] for result in results if result[0] in (200, 202)}, {signature})
            self.assertEqual(self.claim(port)[1]["signature"], signature)
            self.assertTrue(receipt["explorerUrl"].endswith(f"/tx/{signature}?cluster=devnet"))
            self.assertEqual(self.rpc.transfers, [(recipient, signature)])
            self.rpc.finalized.add(signature)
            status, final = http(port, "GET", f"/api/status?signature={signature}")
            self.assertEqual(status, 200, final)
            self.assertEqual(final["status"], "finalized")
            self.assertEqual(self.claim(port, OTHER_RECIPIENT)[0], 429)

        self.assertTrue((self.state / "claims.json").is_file())
        with self.faucet(daily=GRANT) as port:
            replay_status, replay = self.claim(port)
            self.assertIn(replay_status, (200, 202), replay)
            self.assertEqual(replay["signature"], signature)
            self.assertEqual(self.claim(port, OTHER_RECIPIENT)[0], 429)
        self.assertEqual(self.rpc.transfers, [(recipient, signature)])

    def test_running_faucet_rechecks_devnet_before_transfer(self):
        with self.faucet() as port:
            self.rpc.genesis = MAINNET
            self.assertGreaterEqual(self.claim(port)[0], 400)
        self.assertEqual(self.rpc.transfers, [])
        self.assertGreaterEqual(self.rpc.calls.count("getGenesisHash"), 2)

    def test_claim_recovers_a_lost_broadcast_response_after_restart(self):
        self.rpc.lose_send_response = True
        with self.faucet() as port:
            status, pending = self.claim(port)
            self.assertEqual(status, 202, pending)
            self.assertEqual(pending["status"], "pending")
            signature = pending["signature"]
            self.assertEqual(self.rpc.transfers, [(base58(RECIPIENT), signature)])
        self.rpc.finalized.add(signature)
        with self.faucet() as port:
            status, receipt = self.claim(port)
            self.assertEqual(status, 200, receipt)
            self.assertEqual((receipt["status"], receipt["signature"]), ("finalized", signature))
        self.assertEqual(self.rpc.transfers, [(base58(RECIPIENT), signature)])

    def test_corrupt_ledger_refuses_restart(self):
        with self.faucet():
            self.assertTrue((self.state / "claims.json").is_file())
        contents = b"{damaged ledger"
        (self.state / "claims.json").write_bytes(contents)
        self.assert_startup_fails("ledger")
        self.assertEqual((self.state / "claims.json").read_bytes(), contents)

    def test_second_process_cannot_open_active_ledger(self):
        with self.faucet() as port:
            self.assert_startup_fails("another faucet process")
            self.assertEqual(http(port, "GET", "/healthz")[0], 200)

    def test_treasury_reserve_refuses_claim_before_broadcast(self):
        self.rpc.balance = 1_000_000_000 + GRANT + 4_999
        with self.faucet() as port:
            status, problem = self.claim(port)
            self.assertEqual(status, 503, problem)
            self.assertEqual(problem["status"], "treasury_low")
        self.assertEqual(self.rpc.transfers, [])
        self.assertEqual(json.loads((self.state / "claims.json").read_text())["claims"], [])

    def test_spl_grant_uses_fixed_mint_and_ata_and_replays_after_restart(self):
        mint = self.register_mint()
        recipient = base58(RECIPIENT)
        config = dict(mint=mint, daily_tokens=TOKEN_GRANT)
        with self.faucet(**config) as port:
            health = http(port, "GET", "/healthz")[1]
            self.assertEqual((health["asset"], health["mint"], health["decimals"]), ("spl-token", mint, TOKEN_DECIMALS))
            override = {"recipient": recipient, "mint": base58(OTHER_RECIPIENT)}
            self.assertEqual(http(port, "POST", "/api/claims", override)[0], 400)
            status, claim = self.claim(port)
            self.assertEqual(status, 202, claim)
            self.assertEqual((claim["status"], claim["asset"], claim["mint"], claim["decimals"], claim["amountBaseUnits"]),
                             ("submitted", "spl-token", mint, TOKEN_DECIMALS, str(TOKEN_GRANT)))
            self.assertEqual(claim["recipient"], recipient)
            signature = claim["signature"]
            self.assertEqual(self.claim(port)[1]["signature"], signature)
            self.assertEqual(self.claim(port, OTHER_RECIPIENT)[0], 429)
            self.rpc.finalized.add(signature)
            final_status, final = http(port, "GET", f"/api/status?signature={signature}")
            self.assertEqual(final_status, 200, final)
            self.assertEqual((final["status"], final["asset"], final["amountBaseUnits"]),
                             ("finalized", "spl-token", str(TOKEN_GRANT)))
        with self.faucet(**config) as port:
            status, replay = self.claim(port)
            self.assertEqual(status, 200, replay)
            self.assertEqual(replay, final)
            self.assertEqual(self.claim(port, OTHER_RECIPIENT)[0], 429)
        self.assertEqual(self.rpc.transfers, [(recipient, signature)])
        self.assertIn("getMinimumBalanceForRentExemption", self.rpc.calls)
        self.assertEqual(self.rpc.mint_creations, [])
        self.assert_startup_fails("ledger")

    def test_spl_mint_requires_treasury_authority_and_devnet(self):
        mint = self.register_mint()
        self.rpc.mint_authority = OTHER_RECIPIENT
        self.assert_startup_fails("authority", mint=mint)
        self.assertIn("getAccountInfo", self.rpc.calls)
        self.rpc.mint_authority = self.rpc.wallet
        self.rpc.freeze_authority = self.rpc.wallet
        self.assert_startup_fails("freeze authority", mint=mint)
        self.rpc.freeze_authority = None
        self.rpc.genesis = MAINNET
        before = len(self.rpc.calls)
        self.assert_startup_fails("not devnet", mint=mint)
        self.assertEqual(self.rpc.calls[before:], ["getGenesisHash"])

    def test_spl_grant_reserve_includes_associated_token_account_rent(self):
        mint = self.register_mint()
        self.rpc.balance = 1_000_000_000 + TOKEN_RENT + 4_999
        with self.faucet(mint=mint) as port:
            status, problem = self.claim(port)
            self.assertEqual(status, 503, problem)
            self.assertEqual(problem["status"], "treasury_low")
        self.assertIn("getMinimumBalanceForRentExemption", self.rpc.calls)
        self.assertEqual(self.rpc.transfers, [])
        self.assertEqual(json.loads((self.state / "claims.json").read_text())["claims"], [])

    def test_mint_create_signs_with_separate_treasury_and_mint_keypairs(self):
        mint = self.register_mint(exists=False)
        receipt = self.create_mint()
        self.assertEqual((receipt["status"], receipt["mint"], receipt["decimals"]), ("submitted", mint, TOKEN_DECIMALS))
        self.assertEqual(self.rpc.mint_creations, [receipt["signature"]])
        self.assertIn("getMinimumBalanceForRentExemption", self.rpc.calls)
        ready = self.create_mint()
        self.assertEqual((ready["status"], ready["mint"], ready["decimals"]), ("ready", mint, TOKEN_DECIMALS))
        self.assertEqual(self.rpc.mint_creations, [receipt["signature"]])
        self.assertEqual(self.rpc.transfers, [])

    def create_mint(self):
        with self.spawn(available_port(), command=("mint-create",)) as process:
            try:
                output = process.communicate(timeout=15)[0].decode(errors="replace")
            finally:
                if process.poll() is None:
                    process.kill()
                    process.communicate()
        self.assertEqual(process.returncode, 0, output)
        return json.loads(output)


if __name__ == "__main__":
    unittest.main(verbosity=2)
