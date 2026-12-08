namespace FoundraFaucet.Web

structure Notice where
  title : String
  detail : String
  kind : String
  signature : Option String := none

structure TokenView where
  address : String
  decimals : Nat

private def escape (value : String) : String :=
  String.join (value.toList.map fun character => match character with
    | '&' => "&amp;"
    | '<' => "&lt;"
    | '>' => "&gt;"
    | '"' => "&quot;"
    | '\'' => "&#39;"
    | other => String.singleton other)

private def base58 (value : String) (minimum maximum : Nat) : Bool :=
  minimum ≤ value.length && value.length ≤ maximum && value.toList.all fun character =>
    "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz".contains character

private def explorerUrl (resource value : String) : String :=
  s!"https://explorer.solana.com/{resource}/{value}?cluster=devnet"

private def receiptLinks (signature : Option String) (pending : Bool) : String :=
  match signature.filter (base58 · 64 88) with
  | none => ""
  | some value =>
    let status := if pending then
      s!"<a href='/api/status?signature={value}'>Read status (JSON)</a>" else ""
    s!"<div class='receipt-links'><a href='{explorerUrl "tx" value}'>View transaction on Solana Explorer</a>{status}</div>"

private def noticePanel (notice : Option Notice) : String :=
  match notice with
  | none => ""
  | some entry =>
    let kind := match entry.kind with
      | "success" => "success"
      | "pending" => "pending"
      | _ => "error"
    let role := if kind == "error" then "alert" else "status"
    s!"<div class='notice {kind}' role='{role}'><strong>{escape entry.title}</strong>
<p>{escape entry.detail}</p>{receiptLinks entry.signature (kind == "pending")}</div>"

private def addressLink (address label : String) : String :=
  s!"<a class='treasury-address' href='{explorerUrl "address" address}' aria-label='{escape label}'>
<code>{escape address}</code><span class='external-arrow' aria-hidden='true'></span></a>"

private def treasuryPanel (faucet : Option String) (tokenMode : Bool) : String :=
  match faucet.filter (base58 · 32 44) with
  | none => if tokenMode then "<p>The devnet SOL reserve is unavailable.</p>" else
      "<p>A devnet treasury is required to dispense test SOL.</p>"
  | some address => addressLink address (if tokenMode then "Open the devnet reserve on Solana Explorer" else
      "Open the faucet treasury on Solana Explorer")

private def validMint (token : TokenView) : Bool :=
  base58 token.address 32 44 && token.decimals ≤ 255

private def mintPanel (token : TokenView) : String :=
  let details := if validMint token then
    s!"<p>SPL token · Decimals {token.decimals}</p>{addressLink token.address "Open the SPL token mint on Solana Explorer"}"
  else "<p>The SPL token mint is unavailable.</p>"
  s!"<section id='mint' aria-labelledby='mint-title'><h2 id='mint-title'>Token mint</h2>{details}</section>"

def styles : String := r#"
:root {
  color-scheme: dark;
  font: 16px/1.55 system-ui, sans-serif;
  --body: #0e0e17;
  --panel: #191927;
  --line: #333349;
  --ink: #f8f7ff;
  --muted: #b9b8d0;
  --accent: #cbbdff;
  --bright: #d0c3ff;
  --dark-ink: #1d123a;
  --mono: ui-monospace, SFMono-Regular, Consolas, monospace;
}
*, *::before, *::after { box-sizing: border-box; }
html { background: var(--body); }
body { margin: 0; color: var(--ink); }
a { color: var(--accent); text-underline-offset: .23em; }
a:hover { color: #e3daff; }
:focus-visible { outline: 2px solid #aebdff; outline-offset: 4px; }
input, button { font: inherit; }
code { font-family: var(--mono); overflow-wrap: anywhere; }
.wrap { width: min(1120px, calc(100% - 48px)); margin-inline: auto; }
.skip {
  position: fixed; left: 16px; top: 12px; z-index: 2;
  padding: 8px 12px; border-radius: 6px;
  background: var(--bright); color: var(--dark-ink);
  transform: translateY(-150%);
}
.skip:focus { transform: none; color: var(--dark-ink); }
.site-header { border-bottom: 1px solid #29283a; }
.header-inner {
  min-height: 68px;
  display: flex; align-items: center; justify-content: space-between;
  gap: 18px; padding-block: 10px;
}
.brand {
  display: inline-flex; align-items: center; gap: 11px; min-height: 44px;
  color: var(--ink); text-decoration: none; font-weight: 700; letter-spacing: -.02em;
}
.brand-icon {
  display: grid; place-items: center; width: 33px; height: 33px;
  border: 1px solid #585380; border-radius: 10px; background: #211e36;
}
.brand-icon::before {
  content: ''; display: block; width: 14px; height: 14px;
  border-radius: 85% 55% 80% 18%; transform: rotate(-45deg);
  background: linear-gradient(135deg, #e4d2ff, #9ea9ff 67%, #6a62c5);
}
.site-header nav { display: flex; align-items: center; gap: clamp(12px, 3vw, 28px); }
.site-header nav a { display: inline-grid; place-items: center; min-width: 24px; min-height: 44px; font-size: .9rem; }
.network {
  color: #e0d8ff; display: inline-flex; align-items: center; gap: 7px;
  background: #25223a; border: 1px solid #433d5d; border-radius: 100px;
  padding: 4px 10px; font-size: .78rem; font-weight: 650; white-space: nowrap;
}
.network::before { content: ''; width: 7px; height: 7px; border-radius: 50%; background: #a9b4ff; }
main { padding-block: clamp(28px, 5.8vw, 68px) 44px; }
.hero {
  position: relative; isolation: isolate; overflow: hidden;
  display: grid; grid-template-columns: minmax(0, 1fr) minmax(0, .95fr);
  align-items: center; gap: clamp(24px, 5vw, 76px);
  padding: clamp(22px, 5vw, 60px); border: 1px solid #3b3558; border-radius: 24px;
  background: radial-gradient(ellipse at 5% 78%, #30285c 0%, transparent 61%), #19172b;
}
.hero::before {
  content: ''; position: absolute; inset: 0; z-index: -1;
  background-image: linear-gradient(#a8a0e714 1px, transparent 1px), linear-gradient(90deg, #a8a0e714 1px, transparent 1px);
  background-size: 32px 32px;
  mask-image: linear-gradient(135deg, transparent 12%, black 64%);
}
.intro { position: relative; min-width: 0; align-self: start; padding-top: 5px; }
.implementation { display: inline-block; margin-bottom: 12px; color: #ccc3ee; font-size: .84rem; font-weight: 700; }
h1, h2, p { margin: 0; }
h1 {
  color: #fbf9ff; max-width: 10ch;
  font-size: clamp(2.45rem, 6vw, 5rem); font-weight: 720;
  line-height: .97; letter-spacing: -.066em;
}
.token-mode h1 { max-width: 16ch; font-size: clamp(2.35rem, 5.15vw, 4.45rem); }
.intro p { color: #dedbf4; max-width: 36ch; margin-top: 18px; font-size: clamp(.97rem, 1.2vw, 1.1rem); }
.water-mark {
  position: relative; width: clamp(150px, 26vw, 300px); height: clamp(106px, 21vw, 237px);
  margin: clamp(4px, 1vw, 12px) auto -12px;
}
.water-mark::before, .water-mark::after, .water-mark span { content: ''; position: absolute; }
.water-mark::before, .water-mark::after {
  inset: auto 5% 8%; height: 31%; border-radius: 50%; border: 1px solid #aea3f365;
  box-shadow: 0 0 20px #867ffc26, inset 0 0 24px #867ffc2b;
}
.water-mark::after { inset: auto 17% 13%; height: 21%; border-color: #aea3f383; }
.water-mark span {
  width: 40%; aspect-ratio: 1; left: 30%; top: 13%; z-index: 1;
  border: 1px solid #e2dfff; border-radius: 78% 43% 76% 18%; transform: rotate(-45deg);
  background: radial-gradient(ellipse at 69% 23%, #fff 0%, #d0c8ff 17%, #aba3fc 44%, #627bdf 64%, #2c2267 100%);
  box-shadow: 0 11px 40px #786afbb0, inset 0 0 18px #fff5;
}
.claim {
  min-width: 0; border: 1px solid #464263; border-radius: 17px;
  background: #181829; padding: clamp(17px, 3vw, 30px);
  box-shadow: 0 18px 36px #07061539;
}
h2 { font-size: 1.22rem; font-weight: 700; line-height: 1.15; letter-spacing: -.025em; }
.quantity {
  color: #e1d8ff; margin: 7px 0 18px;
  font-size: 1.03rem; overflow-wrap: anywhere;
}
.quantity strong { color: #fff; font-weight: 720; }
.claim-form { display: grid; gap: 9px; }
.claim-form label { font-weight: 650; font-size: .91rem; }
.claim-form input {
  width: 100%; min-width: 0; min-height: 49px; padding: 0 12px;
  border: 1px solid #555473; border-radius: 8px;
  background: #11111e; color: var(--ink); font-family: var(--mono);
}
.claim-form input::placeholder { color: #9291b0; font-family: system-ui, sans-serif; }
.hint { font-size: .82rem; color: var(--muted); }
button {
  width: 100%; min-height: 50px; padding: 10px 15px; margin-top: 6px;
  border: 1px solid transparent; border-radius: 8px;
  background: #c7b8ff; color: var(--dark-ink); font-weight: 740; cursor: pointer;
}
button:hover:not(:disabled) { background: #ded5ff; }
button:disabled { background: #38374c; color: #dad8f0; cursor: default; }
.notice {
  margin: 0 0 18px; padding: 12px 13px; border: 1px solid #52516c;
  border-radius: 8px; background: #211f36; color: var(--ink); overflow-wrap: anywhere;
}
.notice strong { color: #e2dcff; font-size: .96rem; }
.notice p { margin-top: 4px; color: #e0dcf2; font-size: .88rem; }
.notice.success { border-color: #527e78; background: #192d30; }
.notice.success strong { color: #b9f4e4; }
.notice.error { border-color: #875b78; background: #301d2d; }
.notice.error strong { color: #ffd2e5; }
.receipt-links { display: flex; gap: 7px 16px; flex-wrap: wrap; margin-top: 8px; font-size: .85rem; }
.availability-link { display: inline-block; margin-bottom: 14px; font-size: .86rem; }
.support { display: grid; grid-template-columns: minmax(0, .95fr) minmax(0, 1fr); gap: 14px; margin-top: 16px; }
.support.has-mint { grid-template-columns: repeat(3, minmax(0, 1fr)); }
.support section {
  min-width: 0; padding: clamp(17px, 3vw, 25px);
  background: var(--panel); border: 1px solid var(--line); border-radius: 13px;
}
.support p { margin-top: 8px; color: var(--muted); font-size: .91rem; }
.treasury-address {
  display: flex; align-items: center; justify-content: space-between; gap: 12px;
  margin-top: 11px; padding: 10px 12px;
  text-decoration: none; background: #11111e; border: 1px solid #37374e; border-radius: 7px;
}
.treasury-address:hover { border-color: #706b90; text-decoration: underline; }
.treasury-address code { min-width: 0; font-size: .78rem; }
.external-arrow { position: relative; flex: 0 0 11px; height: 11px; }
.external-arrow::before, .external-arrow::after { content: ''; position: absolute; }
.external-arrow::before { top: 0; right: 0; width: 7px; height: 7px; border-top: 1px solid; border-right: 1px solid; }
.external-arrow::after { left: 1px; bottom: 0; width: 13px; height: 1px; transform: rotate(-45deg); transform-origin: left; background: currentColor; }
.api-routes { display: grid; gap: 10px; list-style: none; margin: 12px 0 0; padding: 0; }
.api-routes li { display: grid; grid-template-columns: 40px minmax(0, 1fr); gap: 10px; font-size: .86rem; }
.api-routes li > span { align-self: start; border-radius: 4px; background: #302d47; color: #e0d8ff; text-align: center; font: 650 .68rem/1.7 var(--mono); }
.api-routes samp { display: block; margin-top: 3px; color: var(--muted); font: .76rem/1.5 var(--mono); overflow-wrap: anywhere; }
footer { border-top: 1px solid #29283a; }
.footer-inner { min-height: 63px; padding-block: 14px; display: flex; align-items: center; justify-content: space-between; flex-wrap: wrap; gap: 6px 18px; color: var(--muted); font-size: .83rem; }
@media (max-width: 800px) {
  .wrap { width: min(620px, calc(100% - 32px)); }
  .hero { grid-template-columns: minmax(0, 1fr); gap: 21px; }
  .intro p { max-width: 31ch; }
  .water-mark { position: absolute; right: 0; bottom: -5px; width: 128px; height: 91px; margin: 0; }
  .support, .support.has-mint { grid-template-columns: minmax(0, 1fr); }
}
@media (max-width: 560px) {
  .water-mark { display: none; }
  .hero { border-radius: 16px; }
  .claim { border-radius: 11px; }
  h1 { max-width: 15ch; }
  .intro p { margin-top: 13px; }
}
@media (max-width: 350px) {
  .wrap { width: calc(100% - 24px); }
  .hero { padding: 16px; }
  .site-header nav { gap: 9px; }
  .brand { gap: 6px; }
}
"#

def page (amount : String) (faucet : Option String) (notice : Option Notice := none)
    (recipient : String := "") (token : Option TokenView := none) (canCheckAvailability := false) : String :=
  let tokenMode := token.isSome
  let configured := faucet.any (base58 · 32 44) && token.all validMint
  let heading := if tokenMode then "Solana devnet token faucet" else "Solana devnet faucet"
  let intro := if tokenMode then
    "Mint self-issued SPL test tokens to a wallet on Solana devnet. Test tokens have no monetary value." else
    "Send test SOL to a wallet for development on Solana devnet. Test SOL has no monetary value."
  let unit := if tokenMode then "test tokens" else "test SOL"
  let reserveTitle := if tokenMode then "Devnet SOL reserve" else "Faucet treasury"
  let reserveDetail := if tokenMode then "The devnet SOL reserve pays rent for new token accounts and covers transaction fees." else
    "Inspect the devnet account that sends each transfer."
  let addressPattern := "[1-9A-HJ-NP-Za-km-z]{32,44}"
  let action := if tokenMode then "Mint test tokens" else "Request test SOL"
  let button := if configured then s!"<button type='submit'>{action}</button>" else
    "<button type='submit' disabled>Faucet unavailable</button>"
  let availabilityLink := if canCheckAvailability then
    "<a class='availability-link' href='/availability#claim'>Check availability</a>" else ""
  s!"<!doctype html>
<html lang='en'><head><meta charset='utf-8'><meta name='viewport' content='width=device-width, initial-scale=1'>
<meta name='color-scheme' content='dark'><meta name='description' content='Request {unit} for Solana devnet development.'>
<title>Foundra Faucet · Lean 4 on Solana devnet</title><link rel='stylesheet' href='/style.css'></head>
<body><a class='skip' href='#claim'>Skip to claim form</a>
<header class='site-header'><div class='wrap header-inner'>
<a class='brand' href='/'><span class='brand-icon' aria-hidden='true'></span>Foundra Faucet</a>
<nav aria-label='Faucet'><span class='network'>Devnet</span><a href='#api'>API</a></nav>
</div></header>
<main class='wrap'><div class='hero{if tokenMode then " token-mode" else ""}'>
<section class='intro' aria-labelledby='page-title'>
<span class='implementation'>Built in Lean 4</span>
<h1 id='page-title'>{heading}</h1>
<p>{intro}</p>
<div class='water-mark' aria-hidden='true'><span></span></div>
</section>
<section class='claim' id='claim' aria-labelledby='claim-title'>
<h2 id='claim-title'>Fund a wallet</h2>
<p class='quantity'><strong>{escape amount} {unit}</strong> per successful claim</p>
{availabilityLink}
{noticePanel notice}
<form class='claim-form' action='/claim' method='post'>
<label for='recipient'>Wallet address</label>
<input id='recipient' name='recipient' type='text' value='{escape recipient}' placeholder='Paste a Solana address'
       minlength='32' maxlength='44' pattern='{addressPattern}' required
       autocomplete='off' autocapitalize='off' spellcheck='false' aria-describedby='recipient-hint'>
<p class='hint' id='recipient-hint'>Find your public address under Receive in your wallet.</p>
{button}</form></section></div>
<div class='support{if tokenMode then " has-mint" else ""}'>
{(token.map mintPanel).getD ""}
<section aria-labelledby='treasury-title'><h2 id='treasury-title'>{reserveTitle}</h2>
<p>{reserveDetail}</p>{treasuryPanel faucet tokenMode}</section>
<section id='api' aria-labelledby='api-title'><h2 id='api-title'>Faucet API</h2>
<p>Send a JSON claim request or check a transaction signature.</p>
<ul class='api-routes'>
<li><span>POST</span><div><code>/api/claims</code><samp>{escape "{\"recipient\":\"your-devnet-wallet-address\"}"}</samp></div></li>
<li><span>GET</span><div><code>/api/status?signature=…</code></div></li>
<li><span>GET</span><div><a href='/healthz'><code>/healthz</code></a></div></li>
</ul></section></div></main>
<footer><div class='wrap footer-inner'><a href='https://foundralabs.com'>Foundra Labs</a><span>Solana devnet · {if tokenMode then "Test tokens" else "Test SOL"}</span></div></footer>
</body></html>"

end FoundraFaucet.Web
