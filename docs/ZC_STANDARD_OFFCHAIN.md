# ZC Standard off-chain rules

The contracts fix what must be true for a box to move. Everything else is decided off-chain: what a
client writes into the boxes it creates, how a batcher finds and serves work, and how a wallet or UI
shows bonds and shares. This document is that off-chain part of the ZC Standard, versioned as profile
`zcs1`. [SigmaBonds.MD](../SigmaBonds.MD) describes the contracts.

Status: **draft**. The CLI follows all of it, specced offline in `StandardOffchainSpec`. The rules for unpaid
loans are those of 30 December 2026. **Nothing has run on mainnet with the contracts of that day:** all three
live tests are to be run again. A paid refresh needs a two-year-old
box, so it is verified offline only. See "Open items" at the end.

Four principles:

- **Off-chain rules serve user experience and batching.** They decide how boxes are written, found,
  grouped and displayed. They never decide a price or a risk. Yield, collateral floor, liquidation
  ratio, principal, repayment, an ask's price, a yield's two points, an offer's curve and the prices of a lot are always the
  user's own input. No client should default them.
- **Required rules** are the ones a batcher cannot work without. A batcher following this profile
  skips boxes that break one. The owner can still act on such a box with their own client.
- **Recommended rules** keep the market uniform. Clients always write them; readers flag boxes that
  break one, but batchers still serve those boxes.
- **Defaults** are what a client writes when the user chooses nothing else: the maturity grid and the
  values under "Defaults". The user can always choose otherwise, and a departure from a default is
  not flagged.

## What the contracts leave off-chain

| Area | Fixed on-chain | Left off-chain |
|---|---|---|
| Deployment | Each tree pins the hashes of the trees it reads | Whether each market's constants agree (an order's repayment token and its bond's, an offer's five constants, and the unit rule's pool, bond and rules). Pinned in [ZC_STANDARD_REFERENCE.md](./ZC_STANDARD_REFERENCE.md). |
| Expressions | Their hashes only (bond R8, fixed order R8, priced order R8, offer R6, priced ask R6) | The expression bytes a spender supplies; whether a bond's liquidation rule is one the reader knows |
| Verification | Origin and state checks inside the lend offer | Every other reader (wallet, UI, a direct purchase) runs the recipe in SigmaBonds.MD itself, and trusts an order or mint request only if it was spent under 1,051,200 blocks after its creation height |
| Consent | A cancel, extinguish, recollateralization or repayment from collateral spends another box at the owner's script, under 1,051,200 blocks old | Picking a box young enough to still be so when the transaction lands, and telling an owner who has none to send themselves one |
| Scripts behind hashes | Borrower, owner and seller as blake2b256 of their scripts | Finding the script to pay: **script disclosure** below |
| Token metadata | A bond unit's EIP-4 R4 and R5 exist and R6 is "0"; a share's R4 to R6 copy its request's R9 | Every name and description: **token metadata** below |
| Share count | 1 ≤ N ≤ 1,000,000,000 | N and decimals: **share count** below |
| Fees | 0.002 ERG floors on batching fees (asks have none) | Amounts above the floors; the miner fee |
| Heights | Expiries, maturity at least one block away, start within 8 blocks, oracle age at most 100,000 | Expiry lengths, the maturity grid, oracle-age defaults |
| Matching | Each offer requires its own tagged delivery and continuation, across updated deployments | Which order or ask each offer takes, matching order and transaction packing |
| Display | Nothing | Units, rates, dates, prices of shares |

## Expression-priced orders and asks

[ZC_STANDARD_PRICING.md](./ZC_STANDARD_PRICING.md) specifies fixed and two-point simple block-yield
pricing, the lend offer's yield curve, principal-only resolution, register layouts, exact comparisons,
on-close behavior, fees and CLI examples. NAV pricing and price margins were removed on 2026-11-16.
`Order` and `SaleOrder` retain fixed terms. `PricedOrder` is a separate accepted issuer; `PricedAsk`
is the generic expression shell formerly named `NavAsk`. A reader authenticates either accepted
issuing tree, including when verifying a bond's secondary sale or fractional shares.

Clients resolve priced principal before checking bids, ranking matches, building metadata or paying
the borrower. They never use its stored principal floor as its fill price. A two-point yield can move
a price either way, so a quote takes the most it asks at any height from now to three blocks ahead;
the bond records the actual amount paid. Unknown policies never fall back to another formula: direct
fills/buys refuse them, and matching skips them. Cancel and expiry refunds remain available without policy witnesses.
Pricing and collateral-guard commitments are independent. No rate or pricing mode is chosen for the
user. Block yields use 262800 blocks as a scale, with no compounding or calendar-time guarantee.

## Script disclosure (required)

The contracts name the scripts they pay by hash only, but a batcher must build an output under the
script itself: an expiry refund, a fill's delivery, a payout, a share mint. The Ergo indexed node
cannot look a script up by its hash, so every box must lead to its scripts in one lookup.

**Named scripts:**

| Box | Register | Script |
|---|---|---|
| Order, PricedOrder | R6 | Borrower |
| Bond | R5 | Borrower (copied from the order) |
| Bond vault on sale | R8, its first 32 bytes | Borrower. The bond's fill paid them too, so a vault that does not disclose is still found |
| Lend offer | R4 | Owner |
| Sale order, PricedAsk | R4 | Seller |
| Lot auction | R4 | Seller |
| Fractional or Dutch mint request | R7 | Owner |
| Wrap mint request | R4 | Owner |

**Writers.** A transaction that creates any of these boxes, including a continuation or a request a
fill delivers into, puts **context variable 64** on the extension of `INPUTS(0)`: a `Coll[Coll[Byte]]`
holding the ErgoTree bytes of each named script that no input or output of the transaction already has
as its script. When every named script is already there, as it is when a wallet posts from its own
address, variable 64 is left out.

- The bytes are the whole ErgoTree, the `propositionBytes` the hash is taken of, not a serialized
  `SigmaProp`. Owners that are contracts work the same way.
- A P2PK ErgoTree is 36 bytes, so a disclosure adds about 40 bytes to the transaction and nothing to
  any box. It does not ride along in continuations or count towards box minimums.
- Context extensions are part of the bytes a transaction's signatures cover, so a disclosure cannot be
  changed after signing.
- Each transaction discloses for the boxes it creates, so a batcher always holds what the next
  transaction needs. For example, a lend offer fill that delivers into a mint request names the
  owner in the request's R7 and in the continuation's R4, and pays no output to the owner. The batcher
  read the owner's script from the offer's creating transaction and discloses it again in the fill.

**Readers** resolve a hash in this order:

1. A local cache of hash to ErgoTree. A hash never changes meaning, so entries never expire.
2. The box's creating transaction, from the `transactionId` in the box's JSON:
   `/blockchain/transaction/byId/{txId}` on the indexed node, or
   `/transactions/unconfirmed/byTransactionId/{txId}` for one still in the mempool. Match the hash
   against variable 64 in `INPUTS(0)`'s `spendingProof.extension`, then against every input's and
   output's `ergoTree`. Writers always use `INPUTS(0)`; a reader may accept variable 64 on any input,
   as the CLI does.
3. Nothing else. A box whose script is not found this way breaks the rule, and batchers skip it.

**Reserved variables.** Context variables 64 to 127 are reserved for off-chain data. No standard
contract or expression reads them, and new ones must not.

This replaced the borrower-tree hint the CLI used to write in an order's R8, and its walk back through
up to 64 earlier transactions. The walk's cost grew with every partial fill. A lend offer that
delivers shares never pays an output to its owner, so its owner's script was found only by walking
back to where the offer was posted.

## Token metadata (recommended)

Five kinds of token are issued: **bond units** (3 per fill), **shares** (2N+1 per mint), **wrap
receipts** (3 per wrap mint), and a series' **units** and **slot token**. Offers, asks and lots issue nothing. An offer carries the metadata of
shares it will have minted, and an ask only sells an existing token. One template covers every path.
Fields the writer cannot know yet are omitted by rule, so any two clients write the same bytes for
the same token.

### Where metadata is written

| Box | Registers | Written by | Form |
|---|---|---|---|
| A fill's `OUTPUTS(0)`, the unit going to a wallet | R4, R5 bond metadata; R6 "0"; optional R7 offer input id, R8-R9 empty | Whoever builds the fill: the lender's client, or a batcher matching an offer | Bond |
| A fill's `OUTPUTS(0)`, the unit going into a mint request | R4, R5 bond metadata; R6 "0"; R7 to R9 the request's data | The same | Bond |
| Lend offer that delivers shares | R8 share metadata | The lender | Shares, without the bond |
| Mint request from `fractionalize` | R9 share metadata; R4 to R6 a copy of it (registers are dense) | The owner | Shares, with the bond |
| Mint request an offer delivers a bought unit into | R9 = the offer's R8; R4 to R6 a copy of it | The batcher | Shares, without the bond |
| Series mint request, the slot token's issuing box | R4 to R6 slot token metadata; R9 series unit metadata | The series' creator | Series slot, series unit |
| A series mint's `OUTPUTS(0)`, the unit's issuing box | R4 to R6 = the request's R9 (the mint enforces this) | The batcher | As the request |
| A mint's `OUTPUTS(0)`, the share issuing box | R4 to R6 = the request's R9 (the mint enforces this); R7 to R9 empty | The batcher | As the request |

An offer's metadata is fixed when it is posted, before it knows which bond it will buy, and every
delivery copies it exactly. So shares minted through an offer never name their bond. Their identity
comes from the chain (see "Displaying a token").

### Names

Every token of one kind has the same plain name, with no number or hex in it. The terms go in the description. **A series'
units are the one exception:** they are fungible and meet in DEX pools, so their name ends in the series' code.

Plain, Selective and Dutch shares share a name on purpose: a holder sees shares of a bond, and the
auction is a detail of how a liquidation pays out. The description's `type` and `auction` fields tell
them apart.

| Token | Name |
|---|---|
| Bond unit | `ZC Bond Unit` |
| Shares of a bond, plain, Selective or Dutch, however they were made | `ZC Bond Shares` |
| Units of a series pool | `ZC Pool Series #<CODE>`, such as `ZC Pool Series #3FA2C1` |
| A series' slot token, which marks its loans | `ZC Pooled Bond Series Slot` |
| Wrap receipt | `SigmaFi Wrap Receipt` |

- **`CODE`** is the first 6 hexadecimal characters of the series' **slot token** id, in capitals. The slot token is the mint
  request's `tokens(0)` and the pool's `tokens(1)`, and its id is that of the first input of the transaction that posts the
  request. It cannot be the unit's own id, which is the hash of the request that holds the name. Call it the pool code, and
  say that it is not the start of the token id a wallet shows. A reader that knows the slot token checks the code against it.
- **Show the terms beside the name.** Two tokens of one kind look the same in a wallet list. The description and the token
  id tell them apart.
- **A name proves nothing.** Anyone can mint a "ZC Bond Unit". Check where a token came from (see "Displaying a token").

**Older names.** Most were written until 27 December 2026. Tokens keep the name they were made with. A reader accepts these as well as the new
ones, with the same descriptions, and flags any other name. New tokens never get them. `id6` is the first 6 lowercase
hexadecimal characters of the bond's asset id, or of the wrapped token's id for a receipt.

| Token | Old name |
|---|---|
| Bond unit | `ZCS-Bond-Unit-<id6>` |
| Shares, bond known; through an offer | `ZCS-Bond-Shares-<id6>`; `ZCS-Bond-Shares` |
| Series unit; slot token | `ZCS-Series-<market>-<maturity>`; `ZCS-Series-Slot-<market>-<maturity>` |
| Series unit, from 27 to 29 December 2026 | `ZC Pooled Bond Series` |
| Series unit, on 29 and 30 December 2026 | `ZC Pool Series: <CODE>`, with the same code. The colon broke how some sites show it |
| Wrap receipt | `ZCS-Wrap-<id6>` |

### Descriptions

Each description is one compact JSON object: no whitespace, keys in the fixed order below, keys that do
not apply left out. Wallets can show it as it is or parse it. Machines read the chain, not the
description.

| Key | Value | In |
|---|---|---|
| `zcs` | `1`, the profile's version | every description |
| `type` | `"bond unit"`, `"shares"` (plain fractional), `"selective shares"` or `"auction shares"` (Dutch) | every description |
| `shares` | `100`, the whole share supply in display units, so each share is 1% of the bond | shares |
| `bond` | id6 of the bond asset | shares whose bond the writer knows |
| `market` | The market's name, the unit of every amount: `"ERG"`, `"SigUSD"`, `"RSN"`, `"LIT"`, `"CYPX"`, `"SigRSV"`, `"rsBTC"`, `"rsFIRO"`, `"rsADA"`, `"HNS"`, `"MEOW"` or `"QUACKS"`, in that case | every description |
| `via` | `"lend offer"` | shares whose bond the writer does not know |
| `principal`, `repayment` | amounts in the market's unit | bond units, shares whose bond is known |
| `start`, `maturity` | heights | the same |
| `rule` | `"maturity"`; `"oracle"`; or `"other"` | the same |
| `ratio` | the oracle rule's ratio in percent (borrower value 7): the collateral is sold below it, or from maturity if unpaid | with `"rule":"oracle"` |
| `ruleHash` | the first 8 lowercase hexadecimal characters of the rule's hash | with `"rule":"other"` |
| `auction` | `{"from":opening,"to":floor,"blocks":length,"expiry":expiry}`, and for Selective shares `"threshold":units` last: what the loan's own sale leaves is auctioned for `from`% of the repayment, halving every `length` blocks down to `to`%, until `expiry` blocks after it opens; Selective shares auction only when some collateral item holds fewer than `threshold` raw units, and are otherwise paid in kind | selective and auction shares |
| `note` | `"Verify on chain."` | every description |

| Token | Description |
|---|---|
| Bond unit, oracle rule (169 bytes) | `{"zcs":1,"type":"bond unit","market":"SigUSD","principal":100,"repayment":105.5,"start":1712000,"maturity":1749600,"rule":"oracle","ratio":150,"note":"Verify on chain."}` |
| Bond unit, maturity rule | `{"zcs":1,"type":"bond unit","market":"ERG","principal":0.1,"repayment":0.11,"start":1915530,"maturity":1922400,"rule":"maturity","note":"Verify on chain."}` |
| Shares, bond known | `{"zcs":1,"type":"shares","shares":100,"bond":"3fa2c1","market":"SigUSD","principal":100,"repayment":105.5,"start":1712000,"maturity":1749600,"rule":"oracle","ratio":150,"note":"Verify on chain."}` |
| Auction shares, bond known | `{"zcs":1,"type":"auction shares","shares":100,"bond":"3fa2c1","market":"SigUSD","principal":100,"repayment":105.5,"start":1712000,"maturity":1749600,"rule":"oracle","ratio":150,"auction":{"from":110,"to":80,"blocks":60,"expiry":180},"note":"Verify on chain."}` |
| Selective shares, bond known (277 bytes, the longest) | `{"zcs":1,"type":"selective shares","shares":100,"bond":"3fa2c1","market":"SigUSD","principal":100,"repayment":105.5,"start":1712000,"maturity":1749600,"rule":"oracle","ratio":150,"auction":{"from":110,"to":80,"blocks":60,"expiry":180,"threshold":100},"note":"Verify on chain."}` |
| Series unit (`lendFrom` only when lending waits) | `{"zcs":1,"type":"series unit","market":"ERG","maturity":1944900,"cutoff":1944865,"lendFrom":1944840,"note":"Verify on chain."}` |
| Series slot token | `{"zcs":1,"type":"series slot","market":"ERG","maturity":1944900,"note":"Verify on chain."}` |
| Unit of a series that renews: its cycle in blocks, and no dates | `{"zcs":1,"type":"series unit","market":"ERG","renews":21600,"note":"Verify on chain."}` |
| Slot token of a series that renews | `{"zcs":1,"type":"series slot","market":"ERG","renews":21600,"note":"Verify on chain."}` |
| Shares, bond unknown | `{"zcs":1,"type":"shares","shares":100,"market":"SigUSD","via":"lend offer","note":"Verify on chain."}` |
| Selective shares, bond unknown | `{"zcs":1,"type":"selective shares","shares":100,"market":"ERG","via":"lend offer","auction":{"from":110,"to":80,"blocks":60,"expiry":180,"threshold":100},"note":"Verify on chain."}` |

A share's bond terms are the same fields as its bond unit's, so a holder reads the whole bond from the
share token. An offer's metadata is fixed before it buys anything, so shares it delivers name only the
market and any auction.

**Formatting**, so that every client writes the same bytes: ASCII only, encoded as EIP-4 `Coll[Byte]`.
Amounts are JSON numbers in the market's unit (its decimals are under "Display"), with trailing zeros and
a trailing point removed, no exponent and no thousands separators. Percentages are basis points over
100, formatted the same way (`90`, `90.5`). Heights and block counts are plain integers. Strings are
written without escapes, since every one is ASCII without quotes or backslashes.

Decimals (R6) are `0` for a bond unit, which the order enforces, and `6` for shares (see "Share
count"). A series unit has `9` in ERG and `8` in SigUSD, and a slot token `0`.

Descriptions are kept short. The bond's registers already hold every term, and a fill is built by
batchers, whose block space is limited by size before cost (see "Cost and size" in SigmaBonds.MD). A
bond unit's description is about 150 to 170 bytes. Shares that name their bond have the longest
descriptions, but the owner writes those with `fractionalize`, not a batcher in a fill. Shares an offer
delivers, which a batcher's fill does write, carry the short form.

### Checking metadata

Every field above comes from chain data. A bond unit's issuing box and its first bond box are
outputs of the same fill transaction, so one lookup gives a reader everything it needs to rebuild the
expected bytes.

- A bond unit whose R4 or R5 differs from the template is flagged. This catches a batcher that gave a
  bond a misleading name while matching an offer.
- Shares must match the template with or without the bond, computed from their own bond and mint
  terms.
- A bond issuing box may carry the matching offer's input id in R7; its EIP-4 data stays in R4-R6.
  Other extra registers on that box, or any R7-R9 on a share issuing box, are ignored and flagged.
  Whoever builds a fill or mint can set extra registers, and a wallet might display them.

Metadata is display only. A mismatch never changes what verification says about a token.

### Displaying a token

Clients show a SigmaFi token from the chain and use EIP-4 only when they cannot resolve it:

- Bond asset X: the box holding 2 units of X is its state box (live bond or vault), and the box whose id
  is X is the order that minted it.
- Share token Y: the box whose id is Y is the spent mint request. Its R8 gives N and any auction terms,
  and its unit, or the vault's R4, names the bond asset X.

## Share count (recommended)

**100 shares with 6 decimals, so N = 100,000,000 raw shares**, for every share token, on every path:
`fractionalize`, an offer's delivery and a Dutch mint. A wallet then shows `100.000000` as the whole
bond, and `1.000000` (1.0 shares) as 1% of the vault's value.

- Share prices are quoted as a **percentage of face**: a price p for u raw shares of a bond repaying R
  is `p × N / (u × R)`. That figure compares across bonds of any size.
- Rounding: a claim of u raw shares takes `floor(balance × u / N)` of each asset. Clients sell and
  claim in lots of at least `ceil(N / R)` raw shares, so the repayment asset never rounds to zero, and
  they warn when an in-kind claim would round a collateral token to zero. On a bond repaying 105.5
  SigUSD that lot is 9,479 raw shares (0.009479 shares, one cent).
- It fits every bond the contracts allow: N is under their 1,000,000,000 cap, and every contract
  product involving N (claims, Dutch pricing, the offer's yield test, yield pricing) is computed in
  `BigInt`, so a large N cannot overflow. With R in raw units, one raw share is worth
  `R / 100,000,000`: 10 nanoERG on a 1 ERG bond, or one cent on a 1,000,000 SigUSD bond.

**Considered: par shares**, where `1` share is one unit of the repayment asset at maturity. They quote
more naturally, but N then depends on R, which a lend offer does not know when it is posted, and an
ERG bond above 1 ERG would need N scaled to stay under 1,000,000,000.

**Why not in the contracts.** Enforcing N = 100,000,000 and decimals `6` in both mints would make
nonstandard shares impossible, at these costs:

- It protects no value. The vaults pay pro rata for any N, and the offer's yield test (`R × u` against
  `P × N`) is exact for any N.
- Both mint trees change, so the lend offer's two mint-hash constants change, and so does its tree. The
  pins, the reference and the specs are then regenerated. Before deployment that is only work, but it
  is a change to edge contracts for a display rule.
- It closes off other share designs, such as a small group splitting a bond 10 ways or par shares.

Readers already learn N from the chain (the request's R8, the vault's R5), so a nonstandard N costs
nobody anything but uniformity. The off-chain rule keeps that uniformity: clients always write
100,000,000, and readers flag anything else.

## Maturity grid (default)

The grid is a client default, not a conformance rule. Every maturity the contracts allow is a
standard maturity, and batchers, lend offers and readers treat an off-grid bond exactly like one on
the grid.

**What a client does.** A fixed maturity snaps to a grid of **21,600 blocks**, about 30 days of
2-minute blocks, so the maturity height is a multiple of 21,600.

- A client asked for a maturity at least one grid step (21,600 blocks) away, as a height or a
  duration, rounds it to the nearest grid height; a tie goes to the later height. The term then
  stays at least 10,800 blocks. A nearer maturity keeps its exact height: 10 days asked 10 blocks
  before a grid line would otherwise become a 20-minute loan.
- Example: at height 1,700,000, "about 60 days" is height 1,743,200. The nearest grid heights are
  1,728,000 (80 × 21,600, about 39 days) and 1,749,600 (81 × 21,600, about 69 days). The order
  matures at 1,749,600.
- The grid rounds the maturity the user asked for; it never supplies one. Rounding can move it by
  up to 10,800 blocks (15 days), which changes the rate at a fixed repayment, so the client shows the
  snapped height before signing, and the user can always keep an exact height.
- An order meant for a particular lend offer takes a grid height inside that offer's maturity window,
  or keeps its exact height. Snapping out of the window would lose the fill. A window at least 21,600
  blocks wide always contains a grid height.
- On-close orders mature at their start plus a duration, which is unknown until the fill, so they stay
  off the grid.

**What nobody does.** No batcher, lend offer or reader refuses an off-grid maturity, ranks it lower or
flags it. The standard lend offer checks only the blocks left to maturity against its window, and the
matching order under "Batching" ranks by yield alone.

**Why a grid at all.** Not for pricing. The lend offer's yield test reads the blocks left to maturity,
and the yield pricing expressions read each bond's own maturity, so both price any maturity with
no setup. Comparing quotes across maturities needs no grid either: a UI shows each ask's yield to
maturity, the figure the matching order already ranks by. A lend offer's curve is keyed by blocks left
to maturity, not by height, so it needs no grid either.

What the grid gives is identical maturities. Bonds can only be pooled into one fungible token when
they mature at the same height. [Series pools](ZC_SERIES_POOLS.md) group bonds of one market, one maturity
height and one collateral policy that way. The CLI puts new series on the grid unless told otherwise.
Because `ZC_Standard_Bond`'s Extinguish path can burn all 3 bond units with a borrower co-spend,
any future series pool or pullable vault holding `(asset, 1)` must explicitly pin `CONST_VAULT_HASH`
on its pull/sweep path rather than treating a 3-unit burn alone as proof of settlement.
The default puts most new bonds on series heights, so they can join a series later. An off-grid bond
trades on its own, as every bond does today, and stays outside series.

## Cover at the fill

Without a guard, no contract stops a fill from starting a bond that can be liquidated at once. The
order checks nothing about the collateral's value. The lend offer's policy refuses a bond under its own
oracle ratio, but a wallet can still fill one. A liquidation then costs the borrower the loan and a 10%
charge, and the bond's 60-block recollateralize wait counts from its start, so the borrower
cannot top up in time. An order left open while the price moves is a free option for lenders: the
longer it rests and the nearer its cover sits to its ratio, the more it is worth. An ask on a bond
near its line is the same option for buyers. On a fixed-maturity order the same happens with time:
a fill just before maturity leaves blocks, not days, to repay.

**On-chain: the guards (default for oracle orders).** The fill guard and the sale guard, described
in [SigmaBonds.MD](../SigmaBonds.MD) under "Fill and sale guards", let the owner of a resting order
or ask set a collateral ratio under which the contract refuses to trade it. They bind everyone, a
lender who wants to snipe included. A client gives every oracle order the fill guard, at the
order's own liquidation ratio unless the borrower asks for more, so no fill can start a bond
already liquidatable. A ratio above the rule's buys room after the fill; choosing it is the
borrower's call. The sale guard is the seller's choice and has no default.

**Off-chain: for unguarded boxes, and for the user's sake.** A client or batcher following this
profile:

- **Never fills an order, by hand or from a lend offer, whose bond would start under its own oracle
  ratio** at the confirmed oracle price. Nor does it buy, from any ask, a claim on a bond under its
  own ratio: it liquidates that bond instead, which puts the collateral on sale for the bond's holder, often
  the seller.
- **Never posts an unguarded oracle order already under its own ratio**, and tells the borrower the
  ERG price at which a fill would start a bond liquidatable at once, or for a guarded order, the
  price at which the guard stops fills. It warns when a guarded order cannot be filled now.
- **Never fills an order, or buys a claim on a bond, whose liquidation rule it does not know.** An order takes any rule, so
  a genuine bond may name one that leaves its holder with nothing. A listing says the rule is unknown.
- **Counts the oracle rule as protection only when it can fire**: a ratio above 0 and an oracle age of 1 to 100,000 blocks.
  With any other value the contract never liquidates before maturity, so the client does not fill the order, shows no
  ratio, and liquidates such a bond from maturity only.
- **Refuses a borrower script longer than the bond's own** (1,545 bytes in ERG, 1,577 in a token market), before posting an
  order and before filling one. The order's contract refuses the fill, so posting such an order only locks the collateral
  until the borrower cancels or it expires.
- **Lists each collateral token once, and does not fill an order or buy a claim on a bond that repeats one.** The contracts
  allow it outside a lend offer or series, but common wallet software cannot sign for such a box.
- **Refuses a liquidation ratio over 500%** when it posts an order. An early sale starts at 1.2 times the ratio and never
  above 600%, so a higher ratio would sell the collateral for less than it is worth.
- **Checks a guard before building**, so a fill or sale the guard would refuse is never sent.
- **Gives a fixed-maturity order an expiry within half its term** by default (and at most a week),
  so a fill leaves the borrower at least half the term. It warns when a chosen expiry leaves less.

The user can override the off-chain refusals for their own transaction; the CLI's flag is
`--allow-liquidatable`. Nothing overrides a guard.

## Collateral that may not sell (required)

An unpaid loan's collateral is sold until 110% of the repayment is raised. Batchers buy it, in one transaction or in parts, with
what DEX pools pay them for it. If too little is raised, the lender gets that and all the collateral that is left, and the borrower
loses any excess. So in every market, ERG and SigUSD included, a client tells the borrower before they post an order, and the
lender before they fill one or buy a bond unit or its shares:

> This collateral may not sell at auction

If the pools cannot be read, it says instead:

> Could not check whether this collateral would sell at auction

Every client uses these exact words, adds nothing to them, and shows them before anything is signed or sent. Neither ever blocks
an action.

**No check and no warning** when the collateral already holds the debt in the loan's own currency, or holds nothing but that
currency: it then needs no buyer.

**Changed on 30 December 2026** with the new rules: 110% instead of 105%, the loan's own currency in the collateral counts, the fee
reserve does not, and a sale in parts counts too.

**Amounts**

- **Missing:** the repayment and 10%, rounded up, less the loan's own currency in the collateral. That counts as raised.
- **ERG on hand,** for a token loan: the collateral's ERG less 0.002 for the outputs. For an ERG loan nothing, since its ERG is
  already counted. The fee reserve is not part of it: it pays whoever starts the sale.
- **Margin:** 0.011 ERG has to be left for the buyer of one transaction, and 0.055 for a sale in parts.

**It sells when one of the two ways below raises what is missing.** Try each collateral token alone, and for a token loan also the ERG
alone. Other tokens count for nothing.

**At once.** One transaction sells all of it, and any one of these leaves the margin:

1. **ERG loan:** the token to ERG in one or two swaps.
2. **Token loan, through ERG:** the token to ERG in one or two swaps, or only the ERG on hand, then ERG to what is missing in the
   loan's token in one or two swaps.
3. **Token loan, directly:** one pool of the two tokens sells what is missing for no more than the collateral token held. The margin
   is the ERG on hand, and what the rest of the token brings in one or two swaps beside that pool.

**In parts.** Divide the token, and the ERG on hand less 0.055, into 20 equal parts, rounded down. One after another, each goes through
the route of the three above that pays most for it, at the pools as the parts before it left them. Each part is a transaction of its own, so
different parts may use pools that cannot share one. The sum of what they pay is what is missing, or for an ERG loan 0.055 ERG
more. A token of under 20 raw units is not tried this way. In a pool, count what is paid in less its side fee, and what is paid out.

Selling everything at the lowest price is the test, although buyers may come earlier at a higher one: whatever raises
the debt from a part of the lot also raises it from all of it.

**A route** takes at most 4 swaps, uses no pool twice, and has at most one pool that can only stand first. Compute each swap in
exact integers with the pool's own fee, not from spot prices.

| Pools | Where they can stand in a transaction |
|---|---|
| ErgoDEX, ERG/token and token/token | First only |
| LithosDex V1, ERG:LIT and token/token | First only |
| SigmaUSD bank | First only. It may be left out |
| MewFinance, ERG/token and token/token | Anywhere |
| LithosDex V2 | Anywhere |

Before trusting a box as a pool, check its script, that its NFT is a single unit, and its token layout and fee. A LithosDex V1 pool
is known by its NFT instead; the four are in
[StandardAuctionCheck.scala](../src/main/scala/org/lithosprotocol/sigmafi/standard/StandardAuctionCheck.scala), as of
29 December 2026. Its pending fees are not part of its reserves.

The CLI leaves out LithosDex V2 pools, which take too much to authenticate for a warning, and the SigmaUSD bank. So it can warn
where the Lithos Client does not.

## Markets without a price oracle (required)

Only ERG and SigUSD have a price that contracts and clients can read. RSN, LIT, CYPX, SigRSV, rsBTC, rsFIRO, rsADA, HNS,
MEOW and QUACKS do not. Their token ids are compiled into their trees in
[the pins](../src/main/resources/zc-standard/contracts.tsv); identify a market by its tree, never by a token's name.

**Record for each market whether it has an oracle, and check that.** "Not ERG" does not mean SigUSD. A client that takes
it to would value the loan at the wrong price and could call a sound bond liquidatable.

| Has | Does not have |
|---|---|
| `Order` with a fixed maturity or a set duration, `Bond` | `PricedOrder`: no yield, curve or maturity window |
| `AuctionLiquidation`, from maturity | The oracle rule, fill guards and sale guards |
| `SaleOrder` paid in the token; a claim may also sell for ERG or SigUSD | `PricedAsk`, lot auctions, lend offers and series |
| Selective and Dutch shares, whose vaults auction for the loan's own token | A vault that pays in ERG or SigUSD |
| Wraps, refresh, refunds | |

A client:

1. **Writes only `AuctionLiquidation`** into an order, and no guard (R8 absent). It refuses the rest by name, before building.
2. **Does not fill an order that names the oracle rule or a guard** in one of these markets. The contracts allow the oracle
   rule, but it never reads a price there, so its ratio promises a protection that does not exist.
3. **Shows no collateral ratio, cover or crossing price**, and does not say that a loan is safe or liquidatable before
   maturity. It shows what the collateral is. It cannot tell whether a fee reserve takes much of the 10% charge, and says so.
4. **Serves these boxes like any other when no price is needed**: maturity liquidations, auctions, expiry refunds,
   refreshes, share mints, pulls and vault auctions. A bond on the oracle rule is served from maturity too.
5. **Shows a price as a share of face, or as a yield, only when the ask is paid in the currency the bond repays.**

It tells the borrower, before they post:

- They must hold the same token again before maturity. It may be costly or impossible to find.
- If they do not repay, they get back only what the sale of their collateral leaves, and nothing if no buyer comes.
- If the collateral is worth over 150% of the repayment, they should raise the start price of its sale (below, "Where a sale starts").
  No client estimates that worth for them.
- A use that locks the borrowed token, such as a permit, must release it before maturity.

It tells the lender, before they fill or buy:

- A fall in the collateral's price never triggers a liquidation. The collateral agreed at the start is the protection.
- If nobody buys the collateral after a default, they get it instead of the token. Shares can auction it
  again at a lower price, but their holders wait for that too, and still get the collateral if nobody buys.

It tells a bond's owner, before they split it into Selective or Dutch shares:

> Auctions on token loans may not clear effectively

- Every client uses these exact words for both vaults, adds nothing to them, and shows them before anything is sent.
- It is only a warning. Both vaults stay allowed, and Selective stays the default.
- Plain shares do not get it, nor does any bond in ERG or SigUSD.

The reason: the loan's own sale already offers the collateral down to 110% of the repayment. A Dutch vault then auctions
it again, and a Selective vault does so when an item holds under 100 raw units. Either may sell it for less than it is worth.

## Batching

A batcher following this profile:

- **Packs independent work into one transaction** where the contracts allow it. Each input reads its
  own context variables, so expiry refunds of orders, offers and asks and liquidations share one
  transaction, one miner fee and one change box (the CLI's `pack`, at most 20 boxes; specced). Pulls
  probably can too, but are not packed yet. Share mints and new-order fills cannot: each mints the id
  of `INPUTS(0)`, and a transaction mints only one token. Independent existing-bond/share matches can
  share a transaction: each offer's delivery and continuation, and each ask continuation, carry its
  own input id. Updated deployments can coexist in those batches. Wallet funding and unrelated spends
  are allowed. The CLI currently executes match commands individually, chaining continuations.
- **Counts fees per transaction.** Work is worth running when the fees it collects exceed the miner
  fee. Then a 0.002 ERG fee is worth collecting as part of a packed transaction even though it barely
  covers a transaction of its own. A pack that fails is retried piece by piece, for the pieces that
  pay their own miner fee.
- **Chains through continuations.** An offer that can take three orders needs three transactions,
  each spending the last one's continuation. The batcher runs in rounds, scanning again after each,
  and reads the mempool: unspent listings with `includeUnconfirmed=true&excludeMempoolSpent=true`,
  a box by id from `/utxo/withPool/byId/{boxId}`, and wallet boxes with `minConfirmations=-1`. So
  all three can land in one block. It never builds on a box it has already spent. It pays fees from
  confirmed wallet boxes first: a transaction paying with unconfirmed change fails with whatever made
  that change. (Seen live: one dropped transaction took 14 unrelated ones with it.)
- **Reads the oracle from the chain, never the mempool.** Oracles race to refresh the USD pool, and the
  losing refresh's box never exists, so a data input read from the mempool can vanish, and with it the
  transaction and everything chained on it (seen live). While a refresh in the mempool spends the
  confirmed pool box, anything reading it waits for the next block: it would fail once the refresh
  confirms.
- **Checks heights where the signer runs scripts.** The node wallet signs at the current height h and a
  transaction lands at h + 1 or later. A path open only before height X needs h + 1 < X; a path open
  from X on (an expiry refund, a maturity liquidation, a sale's price reaching 110%, the end of a wait) needs h ≥ X. Planning the
  latter for h + 1 makes the signer refuse at X − 1 (seen live, on every kind of refund).
- **Uses a fixed matching order.** Offers are taken by maximum remaining batcher reward, highest first. Each takes the order
  or ask that gives it the highest yield, `(R / P − 1) × 262800 / D`. Ties go to the lower box id. No
  contract enforces this, but every batcher following the profile behaves the same way.
- **Prices ahead.** A transaction lands at the next height or later. A purchase from a yield ask or a
  priced order's fill pays the most its price asks from now to 3 blocks ahead, since a two-point yield can move it either way. A loan's sale, a Dutch lot or a lot auction is bought at the
  current height's price, because that price only falls.
- **Skips** boxes that break script disclosure and boxes that name an expression missing from the
  reference (it cannot supply the bytes). That includes an offer's collateral policy and the mint it delivers into. An offer whose unit
  rule it does not know is still matched with orders, bonds and shares, only not with units.
- **Matches units of a series like any other source.** Units rank by the same yield, with what the unit rule proves as the repayment. The
  batcher counts every loan the offer would accept and shows all the others, and plans on one state of the pool, slots and bonds. If one of
  them is spent first, it plans again. It passes over a series whose own terms the unit rule refuses. Units have no metadata check: the series id is the mint request's id, and that request proves them.
- **Expects malformed boxes.** Anyone can post an offer or an order with any register values. One that cannot be read is
  passed over and never ends the scan. An offer takes a source only once the match has been built, so an offer nobody
  can serve does not keep the source from one somebody can.
- **Tells an offer's owner to redeem.** Units an offer bought do not turn into money by themselves. A client reminds their holder when the pool
  pays out, and that a series that renews keeps the units of whoever does nothing.
- **Picks a window order's maturity by one rule.** When an offer fills a window order, the candidates are
  the ends of the heights both accept, both curves' breakpoints and the grid heights between: between
  them both raw curves are piecewise linear (on ERG offers the fixed batcher fee makes net implied yield
  mildly concave, so this candidate set is a deterministic heuristic). Of the ones the offer accepts,
  a grid height first, then the widest gap between the yield the offer earns and the one it requires,
  then the shorter. The match command names the maturity (`match-offer ... --maturity <height>`).
- **Refreshes old boxes.** Bonds, bond vaults, share vaults and wrap vaults more than 525,600 blocks old
  pay up to 0.01 ERG to whoever refreshes them; bonds and vaults pack with refunds and liquidations, a
  wrap vault goes alone. A bond due for liquidation is liquidated instead, and none is refreshed in the
  720 blocks before its maturity. A box at its floor pays nothing; a client may still refresh it.

## Window maturity, refresh and wraps

- **Window orders.** A wallet lender picks any maturity in the window; the client's default is the
  earliest grid height in it, else its shortest maturity. Batchers use the rule above.
- **Refresh.** A bond's successor is stamped 60 blocks back (the contract allows 60 to 999), so the
  borrower may recollateralize at once, and the refresh discloses the borrower's script. A vault's is
  stamped at the current height, keeps only its protocol-defined registers (stripping any unknown
  trailing registers), and retains at least its consensus `360 nanoERG/byte` minimum. No output may be
  stamped below any input's creation height (EIP-39),
  so every input of a bond refresh, the wallet's fee box included, must be at least 60 blocks old. A
  bond above its floor pays its own miner fee from the bounty and needs no other input; a refresher
  keeps an aged box for the rest, and packs bond refreshes only with each other. A reader who cannot find a bond's borrower through the box's creating
  transaction looks in the fill that minted the bond asset, which paid the principal to it: a refresh
  is open to anyone, zcs1 client or not, and must never hide a borrower.
- **Consensus sizing & collateral token cap.** Clients compute dynamic box minimums (`max(0.001 ERG,
  boxBytes * 360)`) for large continuations/vaults, reject `LendOffer` creations whose post-fill
  continuation (with the 32-byte `R6` suffix) would exceed Ergo's 4,096-byte box limit, and cap
  standard bonds at 30 distinct collateral tokens (enforced on chain by both order contracts and the collateral policy) so liquidated proceeds always fit inside
  `DutchAuctionVault` (~2.4 KB ErgoTree) on `PULL`. The borrower of a token loan may later add its currency as one more
  collateral token. That still fits the vault, but the collateral policy refuses a 31st token, so no lend offer would buy the
  bond. Clients therefore write orders for token loans with at most 29 tokens unless the currency is one of them, and never
  add a 31st.
- **Wraps.** A capability token (one whose presence among inputs grants authority elsewhere, such as a
  LithosDex position's owner NFT) never goes raw into an order, bond, ask or lot: its receipt does.
  Receipts are named `SigmaFi Wrap Receipt` with decimals 0 and a description
  `{"zcs":1,"type":"wrap receipt","token":"<id>","amount":<n>,"note":"Verify on chain."}`. A new wrap
  funds its vault with a refresh reserve, 0.03 ERG by default (three refreshes, about six years);
  `WrapMint` pins `vault.value >= SELF.value - mintFee - 1,000,000` so a minter cannot divert that
  reserve into the receipt output.
  Readers verify a receipt as a share: the request box it is named after was spent under `WrapMint`.

## Expressions

[ZC_STANDARD_REFERENCE.md](./ZC_STANDARD_REFERENCE.md) lists the bytes and hash of every liquidation
rule, collateral policy and pricing expression, per market. It is regenerated from the pinned trees by
`ZcStandardReference --write`. A spender needs the bytes. The two liquidation rules
are the same in every market, since they read the loan's currency from the bond.

## Liquidating

What a rule allows depends on the height and, before maturity, on the oracle ([SigmaBonds.MD](../SigmaBonds.MD),
"Liquidation rules"). A liquidation is a job for a fee: whoever sends it keeps the bond's fee reserve. It does one of three things:

| The collateral | The liquidation |
|---|---|
| Holds 110% of the repayment in the loan's currency | Divides it: 110% to a plain vault, the rest to the borrower at the index in variable 2, tagged R4 = bond id |
| Holds less than that and nothing else (0.001 ERG may sit beside a token) | Sends all of it to a plain vault |
| Anything else | Moves all of it into a vault that **sells** it |

A client or batcher:

- **Works out the vault from the bond itself**, at the index in variable 1, and stamps it with the current height.
- **Raises an output under its box minimum** out of the fee reserve it keeps.
- **Discloses the borrower's script** when it starts a sale, since the vault names it.

### Three states of a vault

A liquidated vault no longer means "ready to collect". Read R5 first and R6 only when R5 is 1, since a repayment may carry anything there.

| State | How to tell | The unit's holder |
|---|---|---|
| Plain | Repaid, or R6 absent | Collects now |
| On sale | R6 is the hash of `VaultSale` | Waits until 110% is raised, or the price is down to it |
| Down to 110% | The same, from that height on | Collects what is raised and all that is left, or leaves it on sale |

- **Collecting from a vault on sale** takes the sale rule's bytes in the vault's own variable 8, for a claim, a share vault's pull and a
  series position's pull alike.
- **An unknown rule in R6,** or terms that make no sense, leave only the last resort: from 21,601 blocks after the vault was made, without the
  rule. Never offer such collateral for sale.
- **Loans of Lithos Clients up to 1.1.1** settle in the vault from before December 2026. It is always plain. Read and claim both.

### Buying

- **It is a trade, not a job.** It takes the buyer's own money, so `batch` leaves it out. The price only falls, so a purchase worked out now
  stays valid while the vault does not move, for 15 blocks at most.
- **Every purchase moves the vault.** Name a sale by its bond asset or share token, which stay the same, and follow the vault from there.
- **By default buy what ends the sale:** pay exactly what is missing to 110% and take that share. A borrower buys everything back the same way.
- **Say what a part does not include.** What cannot be divided stays, and an NFT comes only with everything left.
- **Check your prices** against `src/main/resources/zc-standard/sale-prices.tsv`, to one raw unit.

### Where a sale starts

One buyer may take everything at the start price, so a borrower loses what their collateral is worth above it.

- **At maturity** a client writes a start price of twice the collateral's worth at the oracle's price, between 300% and 600% of the repayment. It leaves the
  value out when that is 300%.
- **Without an oracle,** or when it cannot be read, it leaves the 300% and warns: if your collateral is worth over 150% of the repayment, raise it.
- **It warns when the collateral is worth more than the start price,** also when the borrower chose it.

### What is left after a sale

- **Share vaults and series** pull a vault once it is down to 110% and sell the rest themselves, in parts, from 110% to 80%. Each stores what is left of
  the lot in billionths. Never derive it from the cash.
- **A lot nobody bought in a series** is free once its auction and fallback are over, and holds up the series until someone takes it. A batcher
  does that, since the sweep it opens pays.

## SigUSD

Every contract counts SigUSD as $1. It is often worth more, and could be worth less. A client:

- **Says how far it is from $1** when that is over 5%, to anyone who borrows it, lends it, or takes it as collateral. The price is that of the ERG/SigUSD pool with
  the most in it, against the oracle.
- **Suggests at least 150%** as the ratio of a loan and the collateral floor of a series in SigUSD, and warns under it.
- **Warns about ERG loans on SigUSD** when the SigmaUSD bank holds under 120% of what its SigUSD claims, and posts none under 100%.
- **Warns about a series that lends more SigUSD than its market can bring in.** A series is only ever paid in SigUSD, and in a large default much of what is for sale is the
  borrower's own. The limit is the repayments it is owed over **30% of the SigUSD in that pool, or 45% when its collateral floor is 150% or more.** Warn whoever lends from it or
  deposits. It is a warning, never a refusal (Kirat, 30 December 2026).

## Defaults

These values coordinate clients and batchers. In particular, an order and an offer can meet only
when the order's oracle age is at least the offer's. The values are the CLI's current defaults.

| Value | Default | Floor in the contracts |
|---|---|---|
| Miner fee | 0.001 ERG | — |
| Order expiry | 5,040 blocks (about 7 days), or half a fixed maturity's term if that is less | — |
| Order expiry fee | 0.005 ERG | 0.002 ERG |
| Oracle age written into an order's rule | 60 blocks | 1 to 100,000 |
| Oracle age on an offer | 30 blocks | at most the bond's |
| Offer maturity window | 1 to 262,800 blocks | — |
| Offer and ask expiry | 5,040 blocks | — |
| ERG offer batcher fee; token offer expiry refund fee | 0.005 ERG | 0.002 ERG |
| Token offer minimum fill, percentage of original capital | 1% | 1% |
| Token offer batcher reward budget | 0.2 ERG at a 1% minimum fill | Calculated reward per fill must reach 0.002 ERG |
| Liquidation fee reserve | 0.05 ERG; the CLI takes 0.005 or more | 0; a lend offer's or series' policy takes at most 5% of the repayment |
| Start price of a sale at maturity | Twice what the collateral is worth, between the limits; 300% without an oracle | 300% to 600% of the repayment |
| Share mint fee, pull fee | 0.005 ERG each | 0.002 ERG |
| Ask refund / closing fee | 0.002 ERG (0.003 ERG box ERG is not returned separately on full fill) | none |
| ERG carried by a SigUSD offer for fees | 0.5 ERG | — |
| Ask minimum fill, offer minimum price | 1 raw unit | — |
| Fill guard on an oracle order | on, at the order's own liquidation ratio | at least that ratio |
| Sale guard | off; its oracle age 30 blocks when set | 1 to 100,000 blocks |
| Share count, decimals | 100,000,000 (100 shares), 6 | 1 to 1,000,000,000 |
| Share vault | Selective (in-kind threshold 100); `--vault dutch` always auctions | threshold at least 100 |
| Share vault's auction: opening, floor | 110% and 80% of the repayment | floor at most the opening, up to 10,000% |
| Share vault's auction: blocks to halve, expiry | 60 and 180 blocks | 1 to 1,000,000; expiry from the first to 1,000,000 |
| Series' own auction: opening, floor, blocks to halve, floor held until, fallback | 110%, 80%, 60, 90 and 90 | expiry and fallback at most 180 together |
| Offer: units of series pools | on: names `ZC_Series_UnitClaim`; `--no-pooled-units` writes zeros | — |
| Offer: most auction expiry it buys | 0: buys no shares | — |
| Yield end point | the order's or ask's expiry | after the start |
| Lot auction fall, hold | 720 and 2,160 blocks | the fall at least 1 block |
| Lot refund fee | 0.002 ERG | none |
| Window order's maturity on a wallet fill | the earliest grid height in the window, else its shortest | in the window |
| Wrap mint fee; wrap vault refresh reserve | 0.005 ERG; 0.03 ERG | 0.002 ERG; none |
| Refresh age, bounty, stamp | 525,600 blocks; 0.01 ERG; a bond 60 blocks back, a vault now | the same; bond 60 to 999 back, others up to 999 |

Token offers also enforce a proportional total ERG budget covering rewards, box funding and reserves.
The original capital and both budgets survive every continuation. A 1% minimum therefore permits at
most 100 fills, while splitting cannot increase total batcher reward. Fixed box/reserve costs may require
a larger fill. See `contracts/bonds/P2P/ZC_Standard_LendOffer.ergo` and `SigmaBonds.MD` for the exact formulas and CLI options.

No defaults, ever: principal, repayment, collateral, maturity, liquidation ratio, yield, collateral
floor, a yield curve, an ask's price, and the opening and floor of a lot. The auction of a share vault or series has
defaults since 30 December 2026: the loan's own sale already offered its collateral down to 110%, so there is one sensible place to start.

## Display

- Amounts in the market's unit. Decimals: ERG and LIT 9; rsBTC and rsFIRO 8; rsADA, HNS and QUACKS 6; CYPX 4; RSN 3;
  SigUSD and MEOW 2; SigRSV 0.
- Yields as simple return normalized over 262,800 blocks, never an exact calendar rate or compounded
  APY. Display the block normalization wherever a yield is shown; fee treatment is described in the pricing guide.
- Heights with an approximate date at 2 minutes per block.
- Share prices as a percentage of face (see "Share count").
- Flags for anything a reader could not verify: an unverified origin, an unknown expression,
  nonstandard metadata, a share count other than 100,000,000.

## Open items

1. Done: a live indexed node (6.1.7) returns each input's `spendingProof.extension` from
   `/blockchain/transaction/byId`. Checked on 30 December 2026 on a pool transaction,
   `d42e561338f7cab7240a80a219782bb5900082cfe1f7a7f3a1c822937384f215`.
2. Confirm that browser wallets (EIP-12) keep context extensions on the user's own inputs when they
   sign, so a dApp can write variable 64. The node wallet's `/wallet/transaction/sign` takes them.
3. Confirm the mempool lookups on a live node. The parameter names come from the node's source
   (`BlockchainApiRoute`, `UtxoApiRoute`, `WalletApiRoute`). A live node (6.1.7) accepts the unspent
   lookups' `includeUnconfirmed` and `excludeMempoolSpent`. On 2026-11-12 the first `sbt livetest` run
   chained 38 transactions through them, with no chained step failing to build: the lookups find
   unconfirmed boxes and leave out mempool spends (the oracle pool box spent by a pending refresh was
   left out), the wallet lists unconfirmed change, and `/transactions/check` accepts chains. Whether the
   wallet's `minConfirmations=-1` also leaves out boxes spent in the mempool is still unknown, since the
   CLI remembers what its own session spent.
4. Specs for packing pulls, and for several refunds or liquidations of one owner in a single
   transaction, in the contract harness.
5. Check how wallets show the supply of a bond unit (3, issued across two outputs) and of shares (2N+1).
6. Recognize capability tokens without being told: a client that knows LithosDex's provision guard hashes
   and provision tokens can refuse a raw owner NFT in any order, ask or lot, and offer to wrap it. The
   CLI does not yet; LithosDex's guard reads context variable 64, which this profile reserves for script
   disclosure on `INPUTS(0)`, so keep provision boxes off `INPUTS(0)` in ZC transactions.
7. Contract borrowers: because `ZC_Standard_Bond`'s Extinguish path releases a live bond with
   unconstrained outputs on `borrowerAuth` + a 3-unit burn, any smart-contract borrower (e.g. a DAO
   treasury or refinance router) must isolate batcher-spendable intent boxes from `borrowerHash` or
   pin `INPUTS` on every permissionless spend path.

## CLI status

| Rule | The CLI |
|---|---|
| Script disclosure | Every transaction it builds discloses, in variable 64 of `INPUTS(0)`, each script its outputs name that no input or output carries; a summary line says so. It resolves a script in one lookup, keeps what it found for the session, and refuses or passes over a box that does not disclose. Orders no longer carry the R8 hint. |
| Bond metadata | The zcs1 template on every fill, by a wallet or a matched offer. `bonds` prints `metadata: zcs1` or what departs from it. |
| Share metadata | The zcs1 template: with the bond for `fractionalize`, without it for an offer's delivery. `--share-name`, `--share-description` and `--decimals` override it and are flagged NONSTANDARD. `shares` and `offers` check every request, vault and offer. |
| Share count | 100,000,000 (100 shares) by default (`--shares` overrides, flagged). `create-offer --deliver-shares` is a flag. `asks` quotes a percentage of face; a share ask's `--min-fill` defaults to the least lot; a partial claim warns when an asset rounds to nothing. |
| Maturity grid | `create-order --maturity` and `--term` at least 21,600 blocks out snap to the grid, and the summary says when the height moved; nearer ones and `--exact-maturity` keep the height. `create-order` does not look at open offers, so aiming at an offer's window takes `--exact-maturity` or a grid height chosen by hand. `match-offer`, `batch` and the listings ignore the grid. |
| Cover at the fill | `create-order` gives an oracle order the fill guard at its `--ratio`, or at `--fill-ratio`; `--no-fill-guard` leaves it out. It notes the cover now and the ERG price at which the guard stops fills, and warns when it would refuse one now; an unguarded order already under its own ratio is refused. `fill-order`, `match-offer` and `batch` supply the guard and the oracle and check the guard first. `sell --min-cover <percent> [--oracle-age <blocks>]` adds the sale guard at a yield or a fixed price; `buy`, `match-offer` and `batch` check it. `fill-order` and `buy` refuse a bond under its own ratio, and `buy` names the `liquidate` command instead; `--allow-liquidatable` overrides those and the unguarded create-order refusal, never a guard. A fixed-maturity order's default expiry is half its term at most, and a later `--expires-in` warns. Without a readable oracle, unguarded boxes are not checked and a note says so. |
| Liquidation | `liquidate` starts a sale, or settles a bond that needs none; `pack` and `batch` include it. `sales` lists everything on sale, loans, share vaults and series alike. `buy-lot <bond asset, share token or vault>` buys what ends a loan's sale, or all a share vault has left; `--percent`, `--pay` and `--all` say otherwise, and it follows a vault that moved. `claims` and `claim` tell the three states apart. `create-order --auction-opening` sets the start price. `fill-order` warns of a fee reserve worth over 5% of the repayment. |
| SigUSD | All of "SigUSD" above, in `create-order`, `fill-order`, `buy`, `create-series`, `lend-series`, `deposit-series` and `series <id>`. A pool, bank or oracle that cannot be read is not mentioned, except for a series' depth. |
| A borrower's reminders | `bonds` tells a borrower when their loan is due within 2,160 blocks or past due, and when its collateral is within 10 points of its ratio. |
| Collateral that may not sell | `create-order`, `fill-order` and `buy` print either text as a `WARNING:` note before signing, dry runs included. Pools are read confirmed, from the node's index, and the three deepest of each pair and place are tried. A node that lists no pool at all counts as a failed read. LithosDex V2 pools and the SigmaUSD bank are left out. |
| Shares | `fractionalize` and `create-offer --deliver-shares` make only Selective (default) or Dutch (`--vault dutch`) requests, with `--auction-opening` and `--auction-floor`. Without them they take the defaults above. Plain fractional vaults on the current contracts stay listable, pullable and claimable. `match-offer` buys shares only from the Dutch-pair mint, within the offer's floor and expiry bounds, and the batch scan pairs an offer with a share ask only under the same terms, so an offer that buys no shares never claims one. |
| Lots | `sell-lot`, `lots`, `take-lot`, `cancel-lot`, `refund-lot`; `pack` and `batch` include expired lots. |
| Window orders | `create-order --window <min>:<max> [--yield <cap>] [--curve ...]`; `fill-order --maturity`, defaulting to the earliest grid height; `match-offer --maturity`, defaulting to the zcs1 rule, which `batch` uses and names in each match command. `orders` shows the window and curve. |
| Dutch excess auctions | `pull` opens state 4 when the floor is held; `buy-lot` pays its falling price, takes only the items under the threshold, all together, and leaves the rest for claims; `claim-shares` waits for its expiry; `shares` shows it. |
| Refresh | `refresh <box id ...>` (bonds, bond vaults and share vaults pack; a wrap vault alone); `pack` refreshes old bonds that are not due and old vaults; `batch` lists every refresh that pays. Bonds are stamped 60 back and disclose their borrower; a borrower is also found through the fill. A transaction with a bond refresh spends only boxes made by its stamp (EIP-39): wallet boxes are picked by age, `pack` refuses younger boxes beside it, and `batch --run` packs bond refreshes apart. |
| Share verification | `asks`, `buy`, `sell`, `match-offer` and the batch scan treat a token as shares of a bond only when the box whose id it is was spent as a standard share mint request holding that bond's unit, with the vault's share count, and the bond asset is genuine. `buy` and `match-offer` refuse a token whose share vault fails that; `asks` and `shares` flag it. |
| Wraps | `wrap`, `mint-wrap` (the request as the only input), `cancel-wrap`, `unwrap`, `wraps` (with receipt verification and refresh height); `batch` lists mints. Raw capability tokens are not yet recognized and refused. |
| Extinguish | `extinguish <bond box id>` burns the live bond's 2-unit reserve with the circulating unit the borrower holds (at any height), unlocking collateral and the fee reserve directly without passing repayment through `BondVault`. |
| Batching | `pack` for refunds, liquidations and refreshes; `batch --run` packs, ranks offers and their sources, and runs up to 5 rounds with mempool lookups. `--mempool` turns those lookups on for any command. |
| Defaults | As in the table above |
