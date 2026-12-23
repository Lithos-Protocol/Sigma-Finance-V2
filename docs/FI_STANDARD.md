# SigmaBonds: the FI Standard

The FI Standard is a contract set for P2P fixed-interest bonds on Ergo, built beside the ZC Standard
([SigmaBonds.MD](../SigmaBonds.MD)). It keeps the ZC bond's shape: a borrower's order holds the
collateral, a fill mints 3 units of a bond asset and creates the bond, and a repayment or a
liquidation settles into `ZC_Standard_BondVault`, which the holder of the circulating unit claims. To
that it adds a coupon schedule and an optional collateral-ratio covenant in the bond's registers. The
borrower pays coupons into one coupon pot per bond, a box found by its own NFT, from which the unit
holder claims; what is left in it goes into the settlement. A coupon missed past its grace, or a
recorded covenant breach left uncured past its deadline, makes the bond liquidatable, as maturity
does. Around the core sit an order that names a yield instead of a principal, a lend offer that buys
whole units on a yield curve, a pricing expression that sells a unit at a clean price plus interest, a
collateral policy, a fill guard, and fractional shares whose vault takes in coupons and the settlement.

Status: the current contracts are **not deployed** and have not been run on a node. Their evidence is the
offline suite, which passes on this code: 1,648 tests, ZC and FI together. An earlier version of the set ran
on mainnet; its ledger is [FI_STANDARD_RUNS.md](./FI_STANDARD_RUNS.md). There is no CLI or client command
for FI in this repo; the transactions are built in the test tree. The compiled trees, addresses and hashes are in
[FI_STANDARD_REFERENCE.md](./FI_STANDARD_REFERENCE.md), generated from the trees pinned in
`src/main/resources/fi-standard/contracts.tsv`.

Each contract's header comment is its authoritative schema: registers, context variables and every
condition. This document explains how the pieces fit together. The boxes of each transaction are in
[FI_STANDARD_TRANSACTIONS.md](./FI_STANDARD_TRANSACTIONS.md), the price formulas in
[FI_STANDARD_PRICING.md](./FI_STANDARD_PRICING.md), and the timing rules and the checks before posting in
[FI_STANDARD_OFFCHAIN.md](./FI_STANDARD_OFFCHAIN.md).

## Layout

All paths are under `contracts/bonds/fi/`. Names drop the `FI_Standard_` prefix.

| Folder | Contract | Role |
|---|---|---|
| `core/` | `Bond` | The live bond: holds the collateral and the coupon and covenant state; pays coupons, records and cures breaches, repays or liquidates into `ZC_Standard_BondVault` |
| `core/` | `CouponVault` | The coupon pot: one box per bond, found by its NFT, holding paid coupons for the unit holder |
| `P2P/` | `Order` | The borrower's request at a fixed principal; the fill mints the bond asset and creates the bond |
| `P2P/` | `PricedOrder` | The same request with a yield: the lender pays at least the principal that yield gives at the fill |
| `P2P/` | `LendOffer` | A lender's yield-curve bid: fills either order and buys units from any ask that follows the ask convention |
| `lender-scripts/` | `FractionalMint`, `FractionalVault` | Turn one unit into N fungible shares; the vault takes in coupons and the settlement |
| `liquidations/` | `Liquidation` | The liquidation expression every FI bond carries: pays the vault everything but the lender's fee reserve |
| `policies/` | `YieldOrder_Pricing` | The priced order's pricing expression: the least principal, from a yield |
| `policies/` | `AccruedAsk_Pricing` | A pricing expression for `ZC_Standard_PricedAsk`: clean price, accrued interest and uncollected coupons |
| `policies/` | `ERG_SigUSD_Covenant` | The covenant expression: is the bond's collateral below its ratio at one oracle price |
| `policies/` | `ERG_SigUSD_FillGuard` | A fill guard: a covenant bond must start at or above its ratio |
| `policies/` | `ERG_SigUSD_CollateralPolicy` | The lend offer's collateral rule |

Three ZC contracts are used unchanged: `contracts/bonds/core/ZC_Standard_BondVault.ergo` for every
settlement, and `contracts/bonds/P2P/ZC_Standard_SaleOrder.ergo` and
`contracts/bonds/P2P/ZC_Standard_PricedAsk.ergo` to sell units. Expressions in `liquidations/` and
`policies/` are not box scripts: a host commits to an expression's hash and a spender supplies the
bytes in a context variable, run with `executeFromVar`.

## Design principles

FI keeps the ZC Standard's principles. What each means here:

**Core and edge.** The FI bond and the coupon pot are the core: the bond compiles in the pot's script
hash, the covenant's hash and `ZC_Standard_BondVault`'s hash, so changing any of them is a new bond
tree. Orders, offers and share mints hold funds only while open. The FI orders pin their liquidation
expression, so the rule set is fixed per generation (see "Core and edge in FI").

**The 3-unit rule.** A fill mints exactly 3 units: 2 locked in the bond and 1 circulating. The 2 locked
units are burned only by the claim on `ZC_Standard_BondVault`: every bond path keeps `(asset, 2)` at
`tokens(0)` or moves it into the settlement. So the box holding 2 units is the bond's state box: the live
bond, then the bond vault.

**One asset per loan.** The orders require the principal and repayment in one asset, as ZC does, and the
bond takes its coupons in that asset: nanoERG for an ERG bond, the repayment token for a token bond. The
lend offer and the priced ask trade units in that asset too.

**Constants for markets, registers for terms.** The bond, orders, offer, share mint and share vault
are compiled once per repayment asset; ERG and token trees of each share a template, using the
`SELF.id.slice(0, 0)` comparison ZC uses. The coupon schedule and covenant terms are registers. The
pot, the liquidation expression, the covenant and the fill guard serve both markets with one tree each.

**Nobody is assumed online.** Every step the protocol waits on a third party for carries pay committed
up front or taken from what the box holds (see "Keeper and batcher pay"), and every box that waits on
someone has an exit a third party can run (see "Exits").

**Boxes are found by a token only one box can hold.** The pot is found by its NFT, supply 1; the bond
and its settlement by 2 of the asset's 3 units together with the script. No contract trusts a box for
its position among the inputs or for a token other boxes also hold.

FI adds:

- **A coupon schedule.** Bond R6(7..11): coupon, count, offset of the first due height, period,
  grace. Bond R9(3..6): coupons paid, last breached checkpoint, cure deadline, recollateralize clock.
- **A coupon pot.** The first coupon payment mints the pot's NFT and records its id in bond R4. The pot
  counts the coupons claimed, so with the bond's count a contract knows what is uncollected.
- **Interest between coupons.** A repayment owes the interest accrued since the last paid coupon's due
  height, and the priced ask charges the same amount to a buyer.
- **A covenant.** An optional minimum collateral ratio, tested only between a coupon's due height and the
  end of its grace, by whoever records a breach for a bounty, with a cure window.
- **Two more ways to default.** A coupon unpaid past its grace, or a breach uncured at its deadline,
  makes the bond liquidatable. A default is final.
- **Quiet zones and claim windows** before a coupon's miss height and before a cure deadline, where a
  third party's re-creation of the bond, or a claim on the pot, could void the borrower's transaction.

## Core and edge in FI

What each tree pins (its CONSTANTS block):

| Contract | Pins | Constant |
|---|---|---|
| `Bond` | `ZC_Standard_BondVault`, `CouponVault` and `ERG_SigUSD_Covenant` hashes | `CONST_VAULT_HASH`, `CONST_COUPON_VAULT_HASH`, `CONST_COVENANT_HASH` |
| `Bond` | repayment token (empty for ERG); record bounty, 500,000,000 nanoERG in the standard markets | `CONST_REPAYMENT_TOKEN`, `CONST_RECORD_BOUNTY` |
| `CouponVault` | `ZC_Standard_BondVault` script hash | `CONST_VAULT_HASH` |
| `Order` | the FI bond tree of its market; the `Liquidation` hash; the repayment token | `CONST_BOND_HASH`, `CONST_LIQUIDATION_HASH`, `CONST_REPAYMENT_TOKEN` |
| `PricedOrder` | as `Order`, and the `YieldOrder_Pricing` hash of its market | the same, and `CONST_PRICING_HASH` |
| `LendOffer` | both FI order trees, the FI bond tree and the FI share mint tree of its market; the repayment token | `CONST_ORDER_HASH`, `CONST_PRICED_ORDER_HASH`, `CONST_BOND_HASH`, `CONST_MINT_HASH`, `CONST_REPAYMENT_TOKEN` |
| `FractionalMint` | the FI share vault tree of its market | `CONST_FRACTIONAL_VAULT_HASH` |
| `FractionalVault` | `ZC_Standard_BondVault`, `CouponVault` and FI bond hashes; the repayment token | `CONST_VAULT_HASH`, `CONST_COUPON_VAULT_HASH`, `CONST_BOND_HASH`, `CONST_REPAYMENT_TOKEN` |
| `AccruedAsk_Pricing` | the FI bond and `CouponVault` hashes; the repayment token | `CONST_BOND_HASH`, `CONST_COUPON_VAULT_HASH`, `CONST_REPAYMENT_TOKEN` |
| `YieldOrder_Pricing` | the repayment token | `CONST_REPAYMENT_TOKEN` |
| `ERG_SigUSD_CollateralPolicy` | the `Liquidation` hash; the offer's repayment token | `CONST_LIQUIDATION_HASH`, `CONST_REPAYMENT_TOKEN` |
| `Liquidation`, `ERG_SigUSD_Covenant`, `ERG_SigUSD_FillGuard` | nothing (the covenant, guard and policy carry the oracle pool NFT and SigUSD ids as literals) | none |

Consequences:

- A new covenant expression, coupon pot or bond vault is a new bond tree, hence new orders and a new
  offer. A new liquidation rule leaves the bond tree as it is but is a new pair of orders and a new
  policy, hence a new offer. Either way it is a new generation of bonds: an existing offer neither
  fills the new orders nor authenticates the new bonds' origin.
- A new pricing rule for borrowers is a new priced order and a new offer. A new pricing rule for
  sellers is only a new expression a `ZC_Standard_PricedAsk` names: the offer pins no ask script.
- The share mint and vault are edge to the bond (the bond does not know them), but the offer pins the
  mint's hash, so that it never delivers a unit into it.

## The bond's life

### Order

The borrower funds an `Order` box with the collateral (nanoERG and any tokens) plus an expiry fee.

| Register | Contents |
|---|---|
| R4 `Coll[Long]` | Borrower terms, 15 to 64 values to fill (7 to 64 to refund): 0 repayment (raw units of the repayment asset), 1 principal nanoERG, 2 repayment floor in nanoERG, 3 maturity height (mode 0) or duration (mode 1), 4 order expiry height, 5 expiry fee (at least 100,000,000 nanoERG), 6 maturity mode; 7 coupon (raw units of the repayment asset), 8 coupon count, 9 blocks from the start to the first due height, 10 period, 11 grace, 12 covenant ratio in bps (0 = none), 13 cure window in blocks, 14 maximum oracle age in blocks; 15 optional call protection, in blocks from the start; 16 and up a payload no FI contract reads |
| R5 `Coll[(Coll[Byte], Long)]` | Principal tokens: empty for ERG, or exactly one entry of the repayment token |
| R6 `Coll[Byte]` | blake2b256 of the borrower's script |
| R7 `Coll[Byte]` | blake2b256 of the liquidation expression; a fill requires it to equal `CONST_LIQUIDATION_HASH` |
| R8 `Coll[Byte]`, optional | blake2b256 of a fill guard expression; not copied to the bond |

**One asset.** An ERG order has no principal tokens, a principal above 0 and a floor no higher than the
repayment. A token order has exactly one principal token, the repayment token, with a positive amount, and
at most 1,000,000 nanoERG in R4(1) and R4(2). In both, R4(2) is above 0, and the principal is at most the
repayment R4(0): the borrower may repay in the block of the fill, so a lender who paid more would lose the
difference at once.

**Value.** The order holds at least the expiry fee R4(5) plus 1,000,000 nanoERG, for a fill and for an
expiry refund.

**Fill.** The order is `INPUTS(0)`, so the asset id is the order's box id. Exactly 3 units are minted.
The only context variable is var 1, the fill guard's bytes, when R8 names one; it runs with the order
as `SELF`.

| Output | Contents |
|---|---|
| `OUTPUTS(0)` | The circulating unit at `tokens(0)`, at any script the lender chooses, created at `HEIGHT - 999` or later; R4 and R5 its EIP-4 name and description, R6 the UTF-8 "0" |
| `OUTPUTS(1)` | The bond: `(asset, 2)` then the order's tokens; R4 = order id, R5 = R6 of the order, R6 = R4, R7 = R5, R8 = R7; R9 = (fee reserve of at least 100,000,000 nanoERG, start, maturity, 0, -1, 0, start). Value at least the collateral nanoERG plus the reserve, and at least 1,000,000 nanoERG above the reserve; at most 4,040 bytes without its box reference |
| `OUTPUTS(2)` | The principal plus the expiry fee, to the borrower's script, R4 = order id, no R5, created at `HEIGHT - 999` or later |

**Start and maturity.** The start S (bond R9(1)) lies in `[HEIGHT - 8, HEIGHT]` and equals the bond
box's creation height. Mode 0: maturity M = R4(3), at least `HEIGHT + 30`. Mode 1: M = S + R4(3),
with R4(3) at least 30. Either way M is at most S + 788,400 blocks. A call protection R4(15) is 0 or
ends at least 720 blocks before M.

**Schedule rules at the fill.** Coupon k (from 0) falls due at `S + R4(9) + k × R4(10)`. The period
R4(10) is 1..1,000,000,000 blocks, the first offset R4(9) at most one period, and the grace R4(11) at
most 1,000,000,000, whatever the count, so the bond reads them unclamped. With coupons (R4(8) > 0) the
coupon is above 0 and:

- the first due height is at or after the fill's `HEIGHT`;
- the grace is at least 30 blocks, or the period if that is shorter, and at most the period;
- the first coupon is missed (due plus grace) no earlier than `HEIGHT + 30`;
- the last coupon is missed at M - 1 or earlier.

Together these leave no block to fill in when the period is under 15.

With a covenant (R4(12) > 0) the fill also needs at least one coupon, a grace of at least 240 blocks, a
cure window of 30..1,000,000,000 blocks, an oracle age of 60..100,000 blocks, the first checkpoint's
window closing before M - 720 (`S + R4(9) + R4(11) + 720 < M`), and a fill guard in R8. The order
checks that R8 names some guard and runs it; it does not pin which. Without R8 only an order with no
covenant fills, and nothing about collateral value is checked.

**Cancel and expire.** The borrower cancels at any height by co-spending a box under their script
created fewer than 1,051,200 blocks before `HEIGHT`. From R4(4) on, anyone may refund the order and
keep the expiry fee. In both, var 0 names the refund: at the borrower's script, exactly the order's
tokens, R4 = order id, no R5, created at `HEIGHT - 999` or later. A cancel returns the whole value and
reads no term, so an order with malformed terms still cancels; an expiry refund returns the value less
the fee.

### Priced order

`PricedOrder` is the order for a borrower who names a yield. Everything above holds but for these
registers and the principal:

| Register | Contents |
|---|---|
| R4(1), or the amount in R5 | The **least** principal, nanoERG or raw token units |
| R8 `Coll[Coll[Byte]]`, exactly 2 | 0 the pricing expression's hash, which must equal `CONST_PRICING_HASH`; 1 a fill guard's hash, or empty for none |
| R9 `Coll[Long]` | The yield line, exactly 4 values: start height, start yield, end height, end yield. Yields in bps per 262,800 blocks |

The filler supplies the pricing expression in var 2, and the guard in var 1 when R8(1) names one. The
expression sets the least principal at the fill's height; the filler may pay more, up to the repayment.
The bond records what was paid, in R6(1) for an ERG bond and in R7 for a token bond, so a bond reads
the same whichever order made it. The formula and its limits are in
[FI_STANDARD_PRICING.md](./FI_STANDARD_PRICING.md).

### Bond

| Register | Contents |
|---|---|
| R4 | Until the first coupon is paid, the originating order's id, which is also the asset id. From then on the pot NFT's id |
| R5 | Borrower script hash |
| R6 `Coll[Long]` | Borrower terms, copied from order R4 (R6(1) the principal paid) |
| R7 | Principal tokens |
| R8 | Liquidation expression hash (always `CONST_LIQUIDATION_HASH` of the issuing order) |
| R9 `Coll[Long]`, exactly 7 | 0 lender fee reserve; 1 start; 2 maturity; 3 coupons paid; 4 last breached checkpoint (-1 none); 5 cure deadline (0 none); 6 recollateralize clock |

R5 to R8 and R9(0..2) never change, and R4 changes once. The asset id is always `tokens(0)`. Value minus
R9(0) is the collateral nanoERG, and every path needs R9(0) between 0 and the value less 1,000,000 nanoERG.

**Schedule.** Before any arithmetic R6(9) and R6(11) are clamped to 0..1,000,000,000 and R6(10) to
1..1,000,000,000. Then `due(k) = R9(1) + R6(9) + k × R6(10)`; due(k) is also checkpoint k; coupon k is
missed from `due(k) + R6(11)`. The number missed at `HEIGHT` is 0 before `due(0) + grace`, else
`min(R6(8), (HEIGHT - due(0) - grace) / period + 1)`.

**`liquidatable`** holds when `HEIGHT ≥ maturity`, or fewer coupons are paid than missed, or a breach
is open (`R9(5) > 0`) and `HEIGHT ≥ R9(5)`. A low ratio alone never liquidates. Pay, Record breach,
Cure, Recollateralize and Repayment are refused while liquidatable; only Refresh and Liquidation
remain.

**Paths.** Context variables 9, 4, 6, 7 and 3 each select one re-creating path and name its
successor output; at most one may be set, and none beside var 0. With none set the box settles:
var 0 present is a liquidation, absent a repayment. Every successor keeps the script, R4 to R8 and
R9(0..2), but for R4 at the first Pay, and changes only its own path's R9 fields.

1. **Pay** (var 4 successor; borrower co-spend). Pays coupon R9(3); the successor has R9(3) + 1, the
   same tokens and no less value. Open from one period before the coupon's due height until it is
   missed. The pot output must hold at least the coupon plus what the pot held before, in the repayment
   asset. The **first** Pay mints the pot's NFT, so the bond is `INPUTS(0)`, the NFT's id is the spent
   bond box's id and the successor's R4 becomes that id; the bond checks the new pot whole. A **later**
   Pay spends the pot and re-creates it with the coupon added. Paying while a breach is open is allowed
   and leaves it open.
2. **Record breach** (var 6 successor, var 8 covenant bytes; anyone). Records checkpoint k = successor
   R9(4). Needs no breach open, k above R9(4), `0 ≤ k < R6(8)`, `HEIGHT` in `[due(k), due(k) + grace]`,
   `HEIGHT < maturity - 720`, `HEIGHT` outside the coupon quiet zone, and the covenant finding this box
   below its ratio. The successor's deadline R9(5) is in `[HEIGHT + R6(13), HEIGHT + R6(13) + 15]`. Tokens
   stay exactly; the value may fall by up to `CONST_RECORD_BOUNTY` but never below R9(0) + 1,000,000
   nanoERG, and the caller keeps the difference. Recorded checkpoints only rise, so at most `R6(8)` bounties
   are taken over the bond's life.
3. **Cure** (var 7 successor, var 8 covenant bytes; borrower co-spend). A breach is open, its
   deadline is not reached, and `HEIGHT > R9(5) - R6(13)`, so never in the block that recorded it. The
   successor adds collateral by the Recollateralize rule below, sets R9(5) to 0 and keeps R9(4), and
   the covenant must find the successor not below its ratio. Because the covenant measures the
   successor, a cure also makes up the bounty taken.
4. **Recollateralize** (var 3 successor; borrower co-spend). As ZC: the same tokens, none lower, the
   value no lower, and more of something; a token bond holding none of its repayment token may take
   it on, appended last. It waits 60 blocks from the clock R9(6), and the successor sets R9(6) within
   `[HEIGHT - 15, HEIGHT]`. It never closes a breach. The successor of a Cure or a Recollateralize is at
   most 4,053 bytes without its box reference; builders stop at 4,040, which leaves room for a cure.
5. **Refresh** (var 9 successor; anyone). The box was created more than 525,600 blocks ago, `HEIGHT` is not
   in `[maturity - 720, maturity)`, and the successor is stamped 60 to 999 blocks before `HEIGHT` with R9
   unchanged and the same tokens. Before maturity the successor keeps every nanoERG; from maturity on the
   caller may keep up to 10,000,000 nanoERG, never taking the value under R9(0) + 1,000,000 nanoERG. Open
   while liquidatable; otherwise shut in both quiet zones. No output may be stamped below any input's
   creation height, so every input of a Refresh is at least 60 blocks old.
6. **Repayment** (var 1 settlement, var 2 collateral return; anyone). Needs a bond that is not liquidatable
   and is past its call protection (see "What a repayment owes"). The settlement goes to
   `ZC_Standard_BondVault`: `(asset, 2)` first, R4 = bond box id, R5 = `0`, no R6, created at `HEIGHT - 15`
   or later, holding what is owed, R9(0) in nanoERG and the pot's whole content on top. On a SigUSD bond it
   also holds at least R6(2) nanoERG on top of those. The return box is at the borrower script, R4 = bond
   id, no R5, created at `HEIGHT - 999` or later, with every collateral token other than the repayment token
   exactly and in order, and the nanoERG less R9(0). With a borrower co-spend the return may hold less of
   the repayment asset, by up to what is owed, so the borrower **repays from collateral**; anyone else
   repays without keeping anything back.
7. **Liquidation** (var 0 expression bytes, var 1 settlement; anyone). Needs `liquidatable`, var 0
   hashing to R8, and a settlement as above with R5 = `1`. The expression then runs with the bond as
   `SELF` and decides the payout; it can narrow eligibility but not widen it.

**The pot at settlement.** Once a coupon is paid, a settlement before `R9(1) + 1,000,000` must spend the
pot too, and its content goes to the lender on top of the debt: a coupon already paid never counts
toward the repayment. From that height on the pot may be left out, so that a pot lost to storage rent
cannot lock the bond.

**What a repayment owes.** The repayment R6(0) plus accrued interest, in the repayment asset:

```
accrued = ceil(coupon × elapsed / span)
```

`elapsed` counts blocks from the last paid coupon's due height and `span` is the period; before the
first due height, with no coupon paid, `elapsed` counts from the start and `span` is R6(9). Nothing
accrues past the last coupon's due height, or on a coupon paid early until its due height. With coupons
of 20 raw SigUSD every 240 blocks a loan repaid 100 blocks after its start owes 9 raw SigUSD of
interest; with coupons of 100,000,000 nanoERG, 41,666,667 nanoERG (`FiStandardPricingSpec.scala` ·
"accrued interest: a repayment owes the running coupon's part, rounded up, to one raw unit"). The amount
grows with `HEIGHT`, so a repayment is built for a few blocks ahead.

**Call protection.** While `HEIGHT < R9(1) + R6(15)` a repayment is refused, unless a breach is open.
Then it owes R6(0) plus every unpaid coupon in full: a way out for a borrower who cannot cure. No other
path reads the protection.

The borrower co-spend is another input whose script hashes to R5, young enough by "Age of an authorizing
box" below.

**Quiet zones.** Both apply only while the bond is not liquidatable. Pay, Cure, Recollateralize and
Repayment stay open in both.

| Zone | When | Shut |
|---|---|---|
| Coupon | While a coupon is unpaid, `HEIGHT` in `[m - Q, m)`, where m is the next unpaid coupon's miss height and `Q = max(2, min(720, grace / 2))` blocks | Record breach, Refresh |
| Cure deadline | While a breach is open, `HEIGHT` in `[d - C, d)`, where d = R9(5) and `C = min(720, R6(13) / 2)` blocks | Refresh (Record breach is already shut while a breach is open) |

They stop a third party's Refresh or Record breach from voiding the borrower's transaction in the last
blocks before a default. The pot has the matching claim windows. A grace no longer than the period keeps the
coupon zone of a covenant bond off every checkpoint's own due height.

### Coupon pot

The first Pay creates the bond's one pot, at the `CouponVault` script.

| Part | Contents |
|---|---|
| Value | 1,000,000 nanoERG that every claim leaves in place, plus, for an ERG bond, the uncollected coupons |
| `tokens(0)` | The pot's NFT, supply 1; its id is in bond R4 |
| `tokens(1)` | Token bond only: the uncollected coupons, absent when there are none |
| R4 `Coll[Byte]` | The bond asset id |
| R5 `Long` | Coupons claimed so far, as a count |
| R6 `Coll[Byte]` | The coupon token's id, empty for an ERG bond |

The pot takes no context variable: the boxes of the transaction select the path. Its bond is the box
outside `ZC_Standard_BondVault` whose `tokens(0)` is exactly 2 units of R4 and whose own R4 is this NFT.
Every successor keeps the script, the NFT, R4 and R6, has no R7, and is stamped at `HEIGHT - 15` or
later.

- **Carry** (the bond is an input and is re-created). One successor with the same R5 and no less
  nanoERG or coupon token. A later Pay uses it; every other re-creating path may leave the pot out.
- **Sweep** (the bond is an input and settles). The NFT is burned and the settlement holds the pot's
  whole nanoERG and coupon tokens.
- **Claim** (otherwise; the unit holder, with the live bond as a data input). All or nothing: the
  successor holds the NFT and 1,000,000 nanoERG alone, its R5 becomes the bond's R9(3), and the rest is
  the payout. One unit of the asset goes in and one comes out; the box holding it is the unit's home.

A home at a single public key (the 36-byte `0008cd` and key) signs, and the outputs are free. A home at
any other script is served by anyone: an output at that script must hold the unit, the same
`Coll[Byte]` R4, and the home's nanoERG and coupon tokens plus the whole payout. Whoever sends that
transaction pays the miner fee and keeps nothing of the payout. One output is never the payout of two
pots.

**When a claim is open.** The bond has paid more coupons than R5 counts, and the pot was stamped at least 16
blocks before `HEIGHT`, so no coupon is collected in the block that paid it. While the bond is not
liquidatable a claim is also refused in the last blocks before a coupon's miss, before a cure deadline and
before maturity, where it could void the borrower's transaction just before a default. The heights are in
[FI_STANDARD_OFFCHAIN.md](./FI_STANDARD_OFFCHAIN.md) under "Timing". With a very short period a claim may
never open between two Pays, and the coupons then come with the settlement.

No path pays the borrower: a coupon once paid never returns.

### Liquidation and covenant expressions

| Expression | Run by | Decides |
|---|---|---|
| `Liquidation` | The bond's Liquidation path, var 0 | Nothing about eligibility. The settlement carries exactly the bond's tokens, with the pot's coupon tokens added to the bond's own entry of that token or appended last, and at least the bond's value less R9(0) plus the pot's nanoERG. The reserve goes wherever the liquidation's sender puts it |
| `ERG_SigUSD_Covenant` | Record breach and Cure, var 8 | With one fresh oracle pool box as a data input: Record breach passes if the bond itself is below its ratio, Cure if the successor is not |
| `ERG_SigUSD_FillGuard` | A fill, var 1, when the order names it | A covenant bond starts at or above its ratio and its first checkpoint is at least 120 blocks away; a ratio of 0 passes with no oracle |
| `YieldOrder_Pricing` | A priced order's fill, var 2 | The least principal; see [FI_STANDARD_PRICING.md](./FI_STANDARD_PRICING.md) |
| `ERG_SigUSD_CollateralPolicy` | Every lend offer fill, offer var 1 | See "The exchange" |
| `AccruedAsk_Pricing` | A `ZC_Standard_PricedAsk` fill, var 2 | See "The exchange" |

The covenant's rule: with price P nanoERG per USD from the oracle pool box (R4, above 0; R5 epoch at
least 0; created at or before `HEIGHT` and at most R6(14) blocks before it), SigUSD at 100 raw units per
USD and other collateral tokens at zero, collateral `C = 100 × (value - R9(0)) + P × SigUSD held` and
debt `L = 100 × R6(0)` for an ERG bond or `P × R6(0)` for a SigUSD bond. "Below" is
`C × 10000 < L × R6(12)`, in BigInt. The debt measured is the repayment alone, without interest. The
repayment asset is read from bond R7: empty is ERG, one SigUSD entry is SigUSD, anything else fails. Any
failure (no fresh box, two oracle pool boxes, R6(12) ≤ 0, R6(14) outside 1..100,000) fails both paths,
even for a bond whose cover does not depend on price. An ERG bond holding no SigUSD has a cover that
does not move with the price, so once it starts at or above its ratio it is never recordable.

## Transactions

The boxes, data inputs and context variables of every transaction, with the builder of each, are in
[FI_STANDARD_TRANSACTIONS.md](./FI_STANDARD_TRANSACTIONS.md); how long a signed one stays good is in
[FI_STANDARD_OFFCHAIN.md](./FI_STANDARD_OFFCHAIN.md). This section shows how they connect, and why some open
when they do.

```mermaid
%% boxes and the transactions between them · FiStandardSpecBase.scala · payTx, potClaimTx, fiRepayTx, fiLiquidateTx, burnUnitsTx
%% FiStandardMarketSpecBase.scala · fiFillTx, offerFillTx, buyTx · FiStandardPricingSpecBase.scala · buy
%% FiStandardSharesSpecBase.scala · mintTx, absorbTx, pullTx
flowchart LR
  O["order or priced order"]
  F["lend offer"]
  B["FI bond<br/>asset × 2"]
  P["coupon pot<br/>NFT × 1"]
  U["unit box<br/>asset × 1"]
  V["ZC bond vault<br/>asset × 2 + settlement"]
  K["ask<br/>asset × 1"]
  S["share vault<br/>asset × 1"]
  O -- "fill" --> B
  O -- "fill" --> U
  F -- "pays a fill or a purchase" --> U
  B -- "first Pay creates" --> P
  B -- "repayment, liquidation" --> V
  P -- "swept into" --> V
  P -- "claim" --> U
  P -- "absorb" --> S
  U -- "list" --> K
  K -- "purchase" --> U
  U -- "share mint" --> S
  V -- "pull" --> S
  B -. "data input: claim, absorb" .-> P
  B -. "data input: purchase by an offer or from a priced ask" .-> K
  P -. "data input: priced ask" .-> K
```

| Transaction | Sender | What governs it, and why |
|---|---|---|
| Fill | A lender, or a batcher with a lend offer | One order per transaction, because the asset id is the first input's id. The start may lie 8 blocks back, so that a signed fill stays valid for a few blocks |
| Record breach | Anyone, for the bounty | Only at a coupon date and its grace, so both sides know when the covenant is tested; each checkpoint once |
| Cure | The borrower | Never in the block of the record, because a transaction can be shown the oracle box that block already spent |
| Recollateralize | The borrower | 60 blocks after the clock R9(6), so the borrower cannot keep moving the bond away from a pending liquidation |
| Repayment | Anyone; the borrower may pay from collateral | Only before a default and after the call protection, or out of an open breach at the price of every unpaid coupon |
| Liquidation | Anyone, for the fee reserve | Only once the bond is liquidatable; no oracle is read |
| Purchase from a priced ask | Anyone | The bond shown must be sound, because the clean price was set before any breach |
| Purchase by a lend offer | A batcher, for the offer's fee | The offer proves the unit's origin and reads the live bond; it never buys from its own owner |
| Share mint | Anyone, for the mint fee | The request is the first input, so the share id is its box id |
| Cancel | The owner, at any height | An order, priced order, lend offer or share mint request goes back whole to the owner's script in an output tagged with its id |

A Record breach, Cure, Recollateralize or Refresh may leave the pot out; if it spends the pot, the pot
is carried whole. A share vault pulls a refreshed settlement at once, whatever height the refresh
stamped (`FiStandardShareVaultSpec.scala` · "pull: a settlement refreshed after two years is pulled at
once, whatever height the refresh stamped"). Refunding an expired ask leaves the coupons in the pot for the
unit (`FiStandardPotSpec.scala` · "claim: anyone refunding an expired sale order takes no coupon; back in
the seller's key box the unit collects").

**Age of an authorizing box.** These boxes must have been created fewer than 1,051,200 blocks before the
`HEIGHT` of the transaction that uses them, which is the storage-rent age:

- the borrower's input in a Pay, Cure, Recollateralize or repayment from collateral;
- the owner's input that cancels an order, a priced order, a lend offer or a share mint request;
- the box holding the unit in a claim or an absorb.

When a lend offer fills an order or buys a unit, the order behind the bond must be younger than that at the
bond's maturity.

## Verifying an FI bond asset

A token X is a genuine FI bond if:

1. **Origin.** The box whose id is X was spent as an `FI_Standard_Order` or `FI_Standard_PricedOrder` of
   a known market, fewer than 1,051,200 blocks after it was created. Off-chain, fetch the box by id and
   compare its script. On-chain, a contract takes the serialized box as a context variable and checks
   `blake2b256(bytes) == X`, that the deserialized box carries an order script, and its age, as the lend
   offer does. That order minted X under its rules: supply 3, with 2 locked in the bond.
2. **State.** The box holding 2 units of X is the state box: under the FI bond script it is live and
   its registers are the terms and coupon state; under `ZC_Standard_BondVault` it has settled.

A hand-made box under the bond script proves nothing by itself: always check the origin. What another
contract can decide from data inputs:

| State | Box a reader needs | Decidable on-chain? |
|---|---|---|
| Genuine FI bond | the order box's bytes (context var) + the 2-unit state box | Yes |
| Coupons paid, breach open, cure deadline | the 2-unit box under the bond script (R6, R9) | Yes |
| Coupon due / in grace / missed / liquidatable | same box, plus `HEIGHT` | Yes, by repeating the bond's schedule arithmetic and clamps exactly. The bond also refuses every path when R9(0) is outside 0 to value - 1,000,000 nanoERG, so a reader tests that range as well |
| Interest accrued at a height | same box, plus `HEIGHT` | Yes, by the formula under "What a repayment owes"; `AccruedAsk_Pricing` does it |
| Coupons paid but not yet collected | the bond and the pot: the box at the pot script whose `tokens(0)` is the NFT that bond R4 names, once R9(3) ≥ 1 | Yes: coupon × (bond R9(3) - pot R5). The pot's balance may hold more, if someone added to it |
| Settled: repaid or liquidated | the 2-unit box under the vault script (R5) | Yes |
| Terms and coupon count after settlement | the vault (R4 = settled bond box id) + that bond box's bytes | Yes |
| Share vault: holding or pulled, outstanding shares | the mint request's bytes (context variable) + the box holding N+1 shares | Yes |

`FiVerifiabilitySpec.scala` has readers for these states, except interest accrued, which
`AccruedAsk_Pricing` reads, and "due" and "in grace", which follow from the same arithmetic. A data input
may have been spent earlier in the same block, so a contract that reads the bond this way may see its state
from before that block's Pay, breach or settlement.

Shares are one link further out. A share token Y is genuine if the box whose id is Y, the mint
request, was spent under `FI_Standard_FractionalMint` (exact script and constant) fewer than
1,051,200 blocks after its creation height. The share count N is that authenticated request's R8(0),
not the vault box's own R5(0): a box at the vault script holding 1 share can carry any R5. Then the box
holding N+1 units of Y is the share vault, and its R4 names X, verified as above. Match X's repayment
asset to the vault's: the vault takes in coupons only in its own repayment asset. The mint does not
check that X is a genuine bond.

## Fractional shares

`FI_Standard_FractionalMint` is a request holding one unit. R7 is the owner's 32-byte script hash
(optionally followed by 32 bytes no path reads), R8 `(N, pull fee, mint fee)` with
1 ≤ N ≤ 1,000,000,000, a pull fee of at least 100,000,000 nanoERG and a mint fee of at least 2,000,000
nanoERG, and R9 the share token's EIP-4 name, description and decimals. Any batcher runs the mint. It
mints 2N+1 shares: N to the owner, and N+1 with the unit into `FI_Standard_FractionalVault` (R4 = X,
R5 = `(N, N, pull fee)`, no R6, value exactly 1,000,000 nanoERG plus the pull fee).

`FI_Standard_FractionalVault` holds the unit for the shares. Its state is read from its tokens: it is
holding while it holds X. The shares burned in the transaction select the path; var 9 selects Refresh.

- **Absorb** (no shares burned, holding; anyone). The vault is the unit's contract home, so an absorb is
  a claim on the pot: the pot's script decides when it is open and that everything uncollected reaches
  the successor. The vault checks that the bond shown and the pot are the genuine ones, and that the
  successor holds the reserve, the unit and one coupon entry (ERG coupons go into the value).
- **Pull** (no shares burned, holding, with the settlement as the one other input holding X; anyone).
  The settlement is the box at `ZC_Standard_BondVault` whose `tokens(0)` is `(X, 2)`, and every unit is
  burned. The successor holds the reserve, the repayment token summed over both boxes, then the
  settlement's other tokens in order, with R6 = the settlement's R5. The puller keeps up to the pull
  fee R5(2).
- **Partial claim** (0 < burned < outstanding, after the pull). Pays `floor(balance × burned /
  outstanding)` of the nanoERG and of each token to a payout tagged R4 = vault id; the rest continues
  with outstanding reduced and R6 kept.
- **Final claim** (every outstanding share and the reserve burned). The payout, tagged R4 = vault id,
  takes everything. Before the pull it takes the unit and every coupon absorbed.
- **Refresh** (var 9, no shares burned, the box more than 525,600 blocks old). Same script, tokens and
  registers, freshly stamped, keeping up to 10,000,000 nanoERG, never under 1,000,000 nanoERG plus the
  pull fee while holding (1,000,000 nanoERG after the pull).

**How coupons reach share holders.** Nobody has to absorb: coupons left in the pot come with the
settlement, whole, and are claimed pro rata after the pull. An absorb matters to a final claim before
the pull, and to a bond still unsettled 1,000,000 blocks after its start, from when it may settle
without its pot. A holder who sells shares before the pull sells their part of the coupons.

## The exchange

A unit is sold in three ways. The offer and the priced ask trade in the bond's repayment asset. A sale order
is paid in the asset it was compiled for; use the bond's.

| Market | Price | Coupons in the pot |
|---|---|---|
| `ZC_Standard_SaleOrder` | Fixed by the seller | Go with the unit, whatever the price says |
| `ZC_Standard_PricedAsk` with `AccruedAsk_Pricing` | Clean price + accrued interest + uncollected coupons | Go with the unit, and the buyer pays for them |
| The lend offer, buying from either | Whatever the seller's payout holds, within the offer's yield and cap | Go with the unit; the offer leaves them out of its yield test |

All three pay the seller through a payout tagged R4 = ask id with R5 = the units it pays for: the ask
convention. The pricing rules, their rounding and worked examples are in
[FI_STANDARD_PRICING.md](./FI_STANDARD_PRICING.md).

### Selling at a clean price

The seller lists one unit in a `ZC_Standard_PricedAsk`: R5 is (clean price, 1, 1, expiry height, the
bond's maturity), R6 the hash of `AccruedAsk_Pricing` and R7 empty. The expression refuses a bond that is
liquidatable or has a breach open, a maturity other than the one listed, and `HEIGHT` at or past
maturity. While the pot holds uncollected coupons the ask must be stamped below the pot, so a seller
cannot claim, list, and have a buyer shown the pot from before the claim. A refused ask is not stuck: the
seller cancels it at any height, and anyone refunds it from its expiry.

### FI lend offer

`FI_Standard_LendOffer` holds a lender's capital (an ERG offer's value; a token offer's
`tokens(0)` of the repayment token, with the value paying the new bond's reserve and box minimums).

| Register | Contents |
|---|---|
| R4 `Coll[Byte]` | Owner script hash: may cancel, receives the unit |
| R5 `Coll[Long]` | 11 values for ERG or 15 for a token offer, then 0 to 20 curve points `(yield bps, blocks left)` with blocks left strictly increasing. 0 minimum yield (bps per 262,800 blocks); 1 and 2 minimum and maximum blocks left; 3 nanoERG: an ERG offer's batcher fee per fill and either offer's expiry refund fee, at least 100,000,000 nanoERG to fill; 4 lender fee reserve for a new bond, nanoERG, exact; 5 collateral floor (bps) and 8 maximum oracle age, read by the policy; 6 expiry height; 7 minimum price of one fill, raw units of the repayment asset; 9 discount: how far below the repayment the offer's cost must stay, in bps; 10 least call protection still to run, in blocks, 0 for none. Token offers: 11 original capital, 12 total nanoERG spending budget, 13 minimum fill in bps of original capital (100..10,000), 14 batcher reward budget, raw token units |
| R6 `Coll[Byte]` | Policy hash (32 bytes), optionally followed by the predecessor offer's id; every continuation sets that suffix to the spent offer's id |
| R7 `Coll[Long]`, exactly 5 | Bounds on the bond's schedule: 0 minimum coupon, raw units of the repayment asset; 1 minimum coupon count, at least 1; 2 maximum gap in blocks between covenant tests; 3 maximum grace; 4 maximum cure window |

**Schedule bounds.** The bond's coupon R6(7) ≥ R7(0), count R6(8) ≥ R7(1) ≥ 1, grace R6(11)
≤ R7(3), cure window R6(13) ≤ R7(4), first offset R6(9) ≤ period R6(10) ≤ R7(2), and maturity less the
last recordable checkpoint is at most R7(2). The last recordable checkpoint is the last one whose window
closes by maturity - 721; with none, the gap runs from the start. An existing bond is judged on its whole
coupon count. No coupon may be paid ahead: `HEIGHT` is at or past the last paid coupon's due height. With
R5(10) above 0, the bond's call protection must run at least R5(10) blocks more.

**What it pays.** The cost is the price plus the batcher fee, in the repayment asset. It must leave the
required yield on the repayment and the unpaid coupons, and stay at or below the repayment less the discount
R5(9), so the principal of a new loan is at most its repayment. The price must also be at least R5(7) and
above 0. The formula is in [FI_STANDARD_PRICING.md](./FI_STANDARD_PRICING.md).

**The batcher fee.** An ERG offer pays R5(3) nanoERG. A token offer pays `floor(R5(14) × price / R5(11))`
raw units of the repayment token, at least 1 raw unit, out of its capital; the batcher brings the nanoERG
for the miner fee.

**A new bond.** `INPUTS(0)` is either FI order of this market, younger than 1,051,200 blocks at the bond's
maturity, so the unit can still be sold to an offer until it matures. The bond's reserve R9(0) is exactly
R5(4).

**An existing bond.** (1) Origin: var 4 hashes to X and deserializes to a box under either order hash,
younger than 1,051,200 blocks at the bond's maturity. (2) State: the data input at var 3 holds `(X, 2)`
under `CONST_BOND_HASH`, and its principal is this offer's asset. (3) Not liquidatable, by the bond's own
arithmetic; an open breach before its deadline is allowed here, and the policy then decides on cover. The
ask must follow the convention: the payout at the script R4 of the ask names, R4 = ask id, R5 = 1,
neither the continuation nor the delivery. The ask's seller may not be the offer's own owner.

**Delivery.** A box at the owner script holding only `(X, 1)`, at least 1,000,000 nanoERG,
R7 = the offer's id, created at `HEIGHT - 999` or later; the owner hash may not be `CONST_MINT_HASH`.
On a new-bond fill it is the order's `OUTPUTS(0)`, whose R4 to R6 are the EIP-4 fields. On a purchase its
R4 is an empty `Coll[Byte]`, so no other contract can take it for its own payment to the owner.

**What may leave the box.** The price, the batcher fee, 1,000,000 nanoERG of delivery funding, a new
bond's fee reserve, and on a token offer at most 1,000,000 nanoERG beside the token payment. The
continuation keeps the rest, copies R4, R5 and R7, sets the R6 suffix, has no R8 and is created at
`HEIGHT - 999` or later. A token offer's nanoERG outflow is at most `R5(12) × price / R5(11)` per fill,
and its continuation keeps 1,000,000 nanoERG plus R5(3).

Because delivery and continuation are tagged with the offer's own input id, independent offers may
fill in one transaction; a new-bond fill still runs one per transaction because the mint uses
`INPUTS(0)`. Best execution is not enforced: a batcher chooses which ask it meets and, on a priced order,
the principal between the order's least and the offer's most.

### Collateral policy

`ERG_SigUSD_CollateralPolicy` runs with the offer as `SELF`. It reads the bond at `OUTPUTS(1)` (new)
or the data input at var 3 (existing), and exactly one oracle pool box no more than R5(8) blocks old.
With C and L measured as the covenant measures them, it requires:

1. the bond's R8 equals `CONST_LIQUIDATION_HASH`;
2. a covenant ratio R6(12) at or above the floor R5(5) (so it buys only covenant bonds), and an oracle
   age R6(14) of at least R5(8) blocks and at most the smaller of 100,000 and 10 × R5(8), so that a
   breach is not cured on a price far older than the lender accepts;
3. `C × 10000 ≥ L × floor + 1,000,000 × (F + A)`: the floor plus F + A nanoERG, where F is R9(0) on a new
   bond and 0 on an existing one, and A, one record bounty, is the smaller of 500,000,000 nanoERG and the
   value less R9(0) and 1,000,000 nanoERG (at least 0) when the cover moves with the price (SigUSD repayment
   or SigUSD collateral) and 0 otherwise;
4. `C × 10000 ≥ L × R6(12)`, so the bond is not recordable on this oracle box;
5. an ERG offer holds no token; a SigUSD offer holds one, SigUSD.

An offer naming this policy inherits the orders' covenant minimums; the least terms that can fill are in
[FI_STANDARD_OFFCHAIN.md](./FI_STANDARD_OFFCHAIN.md) under "Lend offer".

### Fill guard

`ERG_SigUSD_FillGuard` reads the new bond at `OUTPUTS(1)`: a ratio of 0 passes with no oracle;
otherwise one oracle pool box no more than R6(14) blocks old and `C × 10000 ≥ L × R6(12)`, the
negation of the covenant's test. The first checkpoint must be at least 120 blocks after `HEIGHT`, which
gives the borrower time to add collateral after a fill whose moment the filler chose. Since the start may
lie 8 blocks before the fill, an order writes a first offset of 128 or more, and such a loan runs at
least 1,089 blocks (128 + 240 + 721). There is no margin over the ratio, so a bond filled at exactly its
ratio can be recorded at its first checkpoint if the cover has fallen by then. The orders require some
guard for a covenant but do not pin this one.

## Keeper and batcher pay

| Action | Pays | Funded by |
|---|---|---|
| Record breach | Up to `CONST_RECORD_BOUNTY` (0.5 ERG in the standard markets) of the bond's nanoERG, never taking it under R9(0) + 1,000,000 nanoERG | The borrower's collateral nanoERG |
| Liquidation | R9(0), the lender fee reserve, at least 0.1 ERG | The lender, at the fill |
| Bond Refresh | Nothing before maturity; up to 0.01 ERG from maturity on, never under R9(0) + 1,000,000 nanoERG | The bond's collateral nanoERG |
| Share vault Refresh | Up to 0.01 ERG, never under 1,000,000 nanoERG plus the pull fee while holding | The vault's value |
| Bond vault Refresh | Up to 0.01 ERG, never under 1,000,000 nanoERG | The settlement |
| Pull | The pull fee R5(2), at least 0.1 ERG through the mint | The mint request's owner, at the mint |
| Absorb, or a claim for another contract home | Nothing: the coupons reach the home whole, and the sender pays the miner fee | |
| Order expiry refund | The expiry fee R4(5), at least 0.1 ERG | The borrower |
| Offer expiry refund | R5(3) nanoERG, at least 0.1 ERG on an offer that can fill | The lender |
| Ask expiry refund | The nanoERG funded above 0.001 ERG | The seller |
| Share mint | The mint fee R8(2), at least 0.002 ERG | The request's owner |
| Offer fill of a new bond, offer purchase | ERG offer: R5(3), at least 0.1 ERG. SigUSD offer: `floor(R5(14) × price / R5(11))` raw SigUSD, at least 1 raw SigUSD; the batcher pays the miner fee in nanoERG | The lender |

## Exits

Every box that waits on someone has a way out.

| Box | Owner | Anyone |
|---|---|---|
| Order, priced order | Borrower cancels, any time | From R4(4): refund to the borrower for the expiry fee |
| Lend offer | Owner cancels, any time | From R5(6): refund to the owner for R5(3) nanoERG |
| Sale order, priced ask | Seller cancels, any time | From its expiry: refund to the seller for the nanoERG above 0.001 ERG |
| Share mint request | Owner cancels, any time | The mint, for the mint fee, any time |
| Bond | Borrower pays, cures, recollateralizes, repays | Record breach; Liquidation once liquidatable; repayment without keeping anything back; Refresh after 525,600 blocks |
| Coupon pot | Unit holder claims | Swept into the settlement; claimed for a unit at a contract home |
| Bond vault | Unit holder claims, burning 3 units | Pull into a share vault holding the unit; Refresh after 525,600 blocks |
| Share vault | Holders claim | Absorb, pull, Refresh after 525,600 blocks |

While an owner's input is present no fill of their offer is possible. Nothing sweeps a lost unit or lost
shares: what they claim stays stranded rather than going to someone else.

## Cost and size

Measured by the offline suite on this code with appkit's signing estimate; compare the limits in
[SigmaBonds.MD](../SigmaBonds.MD) under "Cost and size". The lifecycle rows are the flows of
`FiLive.scala` signed offline on SigUSD bonds with ERG collateral.

| Transaction | Cost | Bytes |
|---|---|---|
| Repayment with the pot swept, heaviest seen (SigUSD / ERG) | 32,011 / 31,781 | |
| Offer fills a new bond (SigUSD / ERG) | 29,592 / 26,570 | 6,539 / 6,370 |
| Liquidation with the pot swept, heaviest seen (SigUSD / ERG) | 29,506 / 29,355 | |
| Two share vaults absorb in one transaction (SigUSD / ERG) | 29,116 / 28,076 | |
| Repayment with the pot swept (lifecycle) | 26,969 | 980 |
| Pay a later coupon (SigUSD / ERG) | 25,712 / 25,132 | 4,847 (lifecycle) |
| Offer buys a unit from a sale order (lifecycle) | 25,407 | 5,757 |
| Cure (lifecycle) | 24,587 | 3,729 |
| Pay the first coupon (SigUSD / ERG) | 22,856 / 22,442 | 4,813 (lifecycle) |
| Repayment before any coupon (SigUSD / ERG) | 22,512 / 22,125 | |
| Priced order filled by a wallet (SigUSD / ERG) | 22,497 / 21,897 | 3,835 / 3,713 |
| Liquidation with the pot swept (lifecycle) | 22,446 | 1,097 |
| Guarded fill (`ERG_SigUSD_FillGuard`) | 22,096 | 3,973 |
| Order filled by a wallet (SigUSD / ERG) | 20,768 / 20,276 | 3,458 / 3,368 |
| Absorb (SigUSD / ERG) | up to 20,457 / 19,763 | 3,840 (lifecycle) |
| Record breach (lifecycle) | 19,752 | 3,592 |
| Partial or final share claim after a pull, worst seen (SigUSD / ERG) | 19,285 / 18,704 | |
| Claim at a contract home (SigUSD / ERG) | 19,162 / 18,680 | |
| Claim at a key home (SigUSD / ERG) | 16,919 / 16,473 | |
| Pull (SigUSD / ERG) | up to 16,697 / 16,085 | 2,098 (lifecycle) |
| Claim the settlement, 3 units burned (lifecycle) | 15,414 | 322 |
| Share mint (lifecycle) | 13,531 | 2,142 |

Tree sizes, in bytes, ERG / SigUSD: bond 2,629 / 2,661; order 1,877 / 1,909; priced order 2,193 / 2,225;
lend offer 2,866 / 2,898; share vault 1,707 / 1,739; collateral policy 657 / 662; `AccruedAsk_Pricing` 591 /
623; `YieldOrder_Pricing` 341 / 373; share mint 796 / 796. One tree for both markets: coupon pot 1,475; fill
guard 487; covenant 413; liquidation 375.

Box sizes, in bytes, ERG / SigUSD: a realistic bond 2,908 / 2,964; an order 2,105 / 2,161; a priced
order 2,475 / 2,531; a lend offer 3,015 / 3,088 and its continuation 3,047 / 3,120; a pot 1,588 / 1,652.
A share vault takes 1,892 to 1,938 on the SigUSD market. A node accepts a box of at most 4,096 bytes, so
an order fills only into a bond of at most 4,040 bytes without its box reference. With 64 of the widest
Longs in R6 that is 17 (ERG) / 16 (SigUSD) collateral tokens; with realistic terms, at most 27 token ids
beside SigUSD.

## Differences from the ZC Standard

Each row: what FI does, and why a coupon bond needs it.

| Area | FI Standard | Why |
|---|---|---|
| Interest | Coupons on a schedule plus the repayment; a repayment also owes the interest accrued since the last coupon | Interest between two due heights belongs to the lender when the borrower repays early |
| Bond registers | R6 of 15 to 64 Longs, R9 of 7; R4 becomes the pot's NFT id at the first Pay | The schedule, the covenant terms and their running state live in the bond, and a reader finds the pot from it |
| Default | Maturity, a missed coupon, or a breach past its deadline, decided by the bond | A missed coupon is a default of its own; a covenant gives the borrower a cure window before one |
| Liquidation expression | Pinned: the orders fill only with `CONST_LIQUIDATION_HASH` | It adds the pot's content to the settlement, and the bond itself decides eligibility |
| Settling | Every bond settles through `ZC_Standard_BondVault`; there is no Extinguish path | The pot is swept into the settlement box, so there must be one |
| Settlement box | Also holds the pot's content | One claim pays the lender the repayment, the interest and the coupons left |
| Priced orders | One pricing expression, pinned; fixed or on-close maturity | Its yield counts the coupons, so everyone who reads the order knows which rule sets the principal |
| Lend offer | Buys whole units of new and existing bonds; its yield counts the unpaid coupons; its cost stays at or below the repayment; R7 bounds the coupon schedule | A batcher picks the bond, so the offer states which schedules it accepts |
| Token offer's batcher fee | In the repayment token, out of the capital, inside the yield test | The fee is paid in the asset the yield is measured in, so the yield test counts it |
| Shares | Plain fractional shares whose vault also absorbs coupons | Coupons belong to the unit, and the vault is the unit's home |
| Recollateralize clock | R9(6), which only Recollateralize moves | A Pay or a Record breach also re-creates the bond, and must not restart the borrower's wait |
| Bond Refresh | No bounty before maturity; shut in the quiet zones unless liquidatable | A bounty would lower the cover the covenant measures, and a refresh could void a last Pay or Cure |
| Fees | At least 0.1 ERG for the expiry fee, the fee reserve, an ERG offer's batcher fee and the pull fee; 0.002 ERG for the share mint | A coupon bond has more dates at which someone must act |

## Tradeoffs

Each entry: what the contracts do, what it buys, and what it costs.

**1. One pot per bond, found by an NFT.** Every coupon goes into one box a contract can find and
verify, so the uncollected coupons can be priced, a settlement can sweep them, and nobody has to search
for them. The cost is that a later Pay and a repayment spend a box the unit holder can also spend: a claim
in an earlier block voids them, and the borrower builds again. The claim windows shut that out where it
could end in a default; in return the holder cannot claim in the last blocks of a grace, before a cure
deadline, or in the 720 blocks before maturity.

**2. A claim waits 16 blocks after the pot moves.** A data input may show a bond spent in the same block, so
without the wait a coupon could be collected before every reader counts it as paid. The cost is that every
spend of the pot starts the wait again for all that is in it.

**3. A paid coupon follows the unit.** Whoever holds the unit when the pot is claimed takes what is in it.
The cost is that a seller has to claim before listing, and never into the listing.

**4. Interest accrues by the block.** An early repayment pays the running coupon's part, so a lender
does not lose interest to a repayment sent just before a due height. The cost is an amount that changes
every block: a repayment is built a few blocks ahead and may pay a little more than it owes.

**5. No price above the repayment.** Orders refuse a principal, and offers a cost, above R6(0), because
the borrower may repay at once. The cost is that a bond whose coupons are above the market's yield sells
to an offer for no more than its repayment. A borrower who wants more principal raises the repayment. A
call protection keeps the coupons coming for its length but does not lift the cap.

**6. A default is final.** From the block the bond is liquidatable it stays so, and no borrower move can
undo a valid liquidation. The cost falls on the borrower, who must act inside the grace or the cure window.

**7. The covenant is tested only at checkpoints, by whoever records the breach.** Between checkpoints
the collateral may fall anywhere without consequence, and a breach nobody records never happens. The
offer's R7(2) bounds the gap between tests, not the fall within one. With no fresh oracle box during a
cure window the breach cannot be cured, even for a bond whose cover does not depend on the price;
repayment stays open until the deadline, and a breach lifts the call protection. In return the covenant's
timing is predictable to both sides and needs no keeper watching the price continuously.

**8. Pinned rules, against per-loan expressions.** Every FI bond carries `FI_Standard_Liquidation` and
the one covenant compiled into its tree, and every priced order the one pricing expression. A lender, an
offer and a reader know the rules from the scripts alone. The cost is that a new rule is a new generation
of orders and offers (see "Core and edge in FI"), and that there is no price-triggered liquidation.

**9. Nobody is paid to absorb.** The coupons reach the share vault whole, and an unabsorbed pot reaches it
with the settlement anyway. The cost is that a holder who wants them in the vault earlier, for a final
claim before the pull, pays a miner fee for it.

**10. The life cap and storage rent.** A loan runs at most 788,400 blocks, so a box stamped near its start
(the bond, a unit box held since the fill, a share vault never absorbed, a return box built early by a third
party) reaches the rent age of 1,051,200 blocks no sooner than about 262,800 blocks after maturity. A 2-unit
or 1-unit box taken whole then frees the claim it holds. Refreshes keep boxes ahead of that only if someone
sends them, and a bond pays no refresh bounty before maturity. Liquidate a bond soon after its maturity.

## Limits and assumptions

- The deployer compiles each contract's constants consistently; no script can check another's
  constants (see the off-chain document's "Deploying a market").
- The liquidation, covenant, pricing, fill guard and policy expressions are commitments, not proofs; the
  parties inspect them.
- A borrower or owner script must be one only its owner can spend in every instance: P2PK, multisig, or a
  contract whose keys are compiled in. For a share mint request, use a key or a multisig only.
  `FractionalMint` and `FractionalVault` must never be named as one.
- The covenant, fill guard and policy value collateral at one USD oracle pool box with no second
  source or price band, trust its NFT, and value SigUSD at $1; other collateral tokens count as zero.
- An oracle pool box left unrefreshed for 1,051,200 blocks could be re-created under storage rent
  with a fresh creation height and its old price, which the expressions read as fresh.
- No collateral is asked for accrued interest or unpaid coupons: every cover test measures R6(0) alone.
- One recorded breach takes up to 0.5 ERG from the collateral. The lender's guard is the minimum fill R5(7);
  see "Minimum price" in [FI_STANDARD_OFFCHAIN.md](./FI_STANDARD_OFFCHAIN.md).
- A bond's 0.01 ERG refresh bounty from maturity on is outside the policy's allowance.
- A unit sent to the pot script can never leave. A contract home needs a `Coll[Byte]` R4 and room for the
  coupons, or it cannot claim; its coupons then come with the settlement.
- A pot left out of a settlement, possible from 1,000,000 blocks after the start, cannot be spent again,
  except by a claim in the block of that settlement.
- Outputs of a claim from a key home are free, so wallets keep the unit's box out of automatic coin
  selection.
- The filler writes the name and description of the bond asset, and they are permanent.
- The proceeds are assumed not to contain the share vault's own share token, and a pull's successor must
  fit the node's box size limit.
- A purchase is judged at the payout's whole value, so an ERG price below the minimum box value is
  judged at that minimum.
- A fill always leaves an offer continuation; dust in it comes back by cancel or at expiry.
- Orders and offers have no refresh: left 1,051,200 blocks they can be spent under storage rent and taken
  whole if their value does not cover the fee, so their expiry should be well before that.
- A refresh relies on someone sending it within the two years before rent is due.
- Lenders and borrowers evaluate collateral and their own risk before agreeing to a loan.
