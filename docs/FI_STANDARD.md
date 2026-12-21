# SigmaBonds: the FI Standard

The FI Standard is a contract set for P2P fixed-interest bonds on Ergo, built beside the ZC Standard
([SigmaBonds.MD](../SigmaBonds.MD)). It keeps the ZC bond's shape: a borrower's order holds the
collateral, a fill mints 3 units of a bond asset and creates the bond, and a repayment or a
liquidation settles into `ZC_Standard_BondVault`, which the holder of the circulating unit claims. To
that it adds a coupon schedule and an optional collateral-ratio covenant in the bond's registers. The
borrower pays each coupon into a separate coupon pool box that the unit holder collects; a coupon
missed past its grace, or a recorded covenant breach left uncured past its deadline, makes the bond
liquidatable, as maturity does. Around the core sit a lend offer that buys whole units on a yield
curve within bounds on the coupon schedule, a collateral policy, a fill guard, and fractional shares
whose vault takes in coupons as well as the settlement; a unit is sold on the ZC sale order.

Status: the set is **not deployed** as a standard. The offline suite on this code passes (886 tests,
ZC and FI together). [FI_STANDARD_TRANSACTIONS.md](./FI_STANDARD_TRANSACTIONS.md) records four
lifecycle runs on mainnet, 35 transactions: posting and filling orders (directly and from a lend
offer), paying a coupon into a new pool and topping up that pool, collecting with a key-held unit,
recording a breach, curing it, repaying early, liquidating on a missed coupon, burning the 3 units
for the settlement, a lend offer buying a unit from a ZC sale order, an offer cancel, and a share
mint, absorb, pull and partial and final claims. In those runs the fill guard and collateral policy
slots held an expression that always passes, so `FI_Standard_ERG_SigUSD_FillGuard` and
`FI_Standard_ERG_SigUSD_CollateralPolicy` have not run on mainnet; nor have Recollateralize, any
refresh, any expiry refund or order cancel, repayment from collateral, a collect at a contract home
other than the share vault, or a pull or claim that carries pools. There is no CLI or client command
for FI in this repo; the lifecycle runner (`FiLive.scala`) writes the script-disclosure variable 64
(see [FI_STANDARD_OFFCHAIN.md](./FI_STANDARD_OFFCHAIN.md)). The compiled trees, addresses and hashes are in
[FI_STANDARD_REFERENCE.md](./FI_STANDARD_REFERENCE.md), generated from the trees pinned in
`src/main/resources/fi-standard/contracts.tsv`.

Each contract's header comment is its authoritative schema: registers, context variables and every
condition. This document explains how the pieces fit together; the off-chain rules are in
[FI_STANDARD_OFFCHAIN.md](./FI_STANDARD_OFFCHAIN.md).

## Layout

All paths are under `contracts/bonds/fi/`. Names drop the `FI_Standard_` prefix.

| Folder | Contract | Role |
|---|---|---|
| `core/` | `Bond` | The live bond: holds the collateral and the coupon and covenant state; pays coupons, records and cures breaches, repays or liquidates into `ZC_Standard_BondVault` |
| `core/` | `CouponVault` | A coupon pool: holds paid coupons of one bond asset for the unit holder |
| `P2P/` | `Order` | The borrower's request; the fill mints the bond asset and creates the bond |
| `P2P/` | `LendOffer` | A lender's yield-curve bid: fills orders and buys units from any ask that follows the ask convention |
| `lender-scripts/` | `FractionalMint`, `FractionalVault` | Turn one unit into N fungible shares; the vault takes in coupon pools and the settlement |
| `liquidations/` | `Liquidation` | The liquidation expression every FI bond carries: pays the vault everything but the lender's fee reserve |
| `policies/` | `ERG_SigUSD_Covenant` | The covenant expression: is the bond's collateral below its ratio at one oracle price |
| `policies/` | `ERG_SigUSD_FillGuard` | A fill guard: a covenant bond must start at or above its ratio |
| `policies/` | `ERG_SigUSD_CollateralPolicy` | The lend offer's collateral rule |

Settlement uses `contracts/bonds/core/ZC_Standard_BondVault.ergo` unchanged, and units are sold on
`contracts/bonds/P2P/ZC_Standard_SaleOrder.ergo`. Expressions in `liquidations/` and `policies/` are
not box scripts: a host commits to an expression's hash and a spender supplies the bytes in a
context variable, run with `executeFromVar`.

## Design principles

FI keeps the ZC Standard's principles. What each means here:

**Core and edge.** The FI bond and the coupon pool are the core: the bond compiles in the pool's
script hash, the covenant's hash and `ZC_Standard_BondVault`'s hash, so changing any of them is a new
bond tree. Orders, offers and share mints hold funds only while open. Unlike ZC, the FI order pins
its liquidation expression, so the rule set is fixed per generation (see "Core and edge in FI").

**The 3-unit rule.** A fill mints exactly 3 units: 2 locked in the bond and 1 circulating. FI has no
path that burns units outside the vault's claim: every bond path keeps `(asset, 2)` at `tokens(0)` or
moves it into the settlement. So the box holding 2 units is the bond's state box: the live bond, then
the bond vault. The coupon pool keys on the same rule: a spend with 1 or 3 units in its inputs can
collect, a spend with 2 can only carry pools forward.

**One asset per loan.** The order requires the principal and repayment in one asset, as ZC does, and
the bond takes its coupons in that asset: nanoERG for an ERG bond, the repayment token for a token
bond.

**Constants for markets, registers for terms.** The bond, order, offer, share mint and share vault
are compiled once per repayment asset; ERG and token trees of each share a template, using the
`SELF.id.slice(0, 0)` comparison ZC uses. The coupon schedule and covenant terms are registers. The
pool, the liquidation expression, the covenant and the fill guard have no constants: one of each
serves both markets, and every pool of every bond sits at one address, told apart by R4.

**Nobody is assumed online.** Every step a third party can run carries pay committed up front or
taken from what the box holds: the order's expiry fee, the lender's fee reserve, the offer's batcher
fee and the share vault's pull fee, each at least 0.1 ERG; the share mint fee, at least 0.002 ERG;
the record bounty, up to 0.5 ERG of the bond's collateral nanoERG; a 0.5% cut on pools taken in at a
contract home; up to 0.01 ERG on refreshes (see "Keeper and batcher pay"). Every box that waits on
someone has an exit a third party can run (see "Exits").

FI adds:

- **A coupon schedule.** Bond R6(7..11): coupon, count, offset of the first due height, period,
  grace. Bond R9(3..6): coupons paid, last breached checkpoint, cure deadline, recollateralize clock.
  The bond box is the bond's whole state.
- **Coupon pools.** Coupons leave the bond as separate boxes, so collecting never spends the bond.
- **A covenant.** An optional minimum collateral ratio, tested only at coupon due heights by whoever
  records a breach for a bounty, with a cure window.
- **Two more ways to default.** A coupon unpaid past its grace, or a breach uncured at its deadline,
  makes the bond liquidatable. A default is final.
- **Quiet zones** before a coupon's miss height and before a cure deadline, where third-party
  re-creations of the bond are shut.

Throughout, an FI contract that takes authority from another box checks that box's age against
storage rent: a co-spend that authorizes the borrower or an owner, a unit's home at a collect, and
the order a lend offer fills or authenticates must be younger than 1,051,200 blocks, since an older
box can be spent under storage rent without its script running.

## Core and edge in FI

What each tree pins (its CONSTANTS block):

| Contract | Pins | Constant |
|---|---|---|
| `Bond` | `ZC_Standard_BondVault` script hash | `CONST_VAULT_HASH` |
| `Bond` | `CouponVault` script hash | `CONST_COUPON_VAULT_HASH` |
| `Bond` | `ERG_SigUSD_Covenant` expression hash | `CONST_COVENANT_HASH` |
| `Bond` | repayment token (empty for ERG); record bounty, 500,000,000 nanoERG in the standard markets | `CONST_REPAYMENT_TOKEN`, `CONST_RECORD_BOUNTY` |
| `CouponVault` | nothing | none |
| `Order` | the FI bond tree of its market; the `Liquidation` expression hash; the repayment token | `CONST_BOND_HASH`, `CONST_LIQUIDATION_HASH`, `CONST_REPAYMENT_TOKEN` |
| `LendOffer` | the FI order tree, the FI bond tree, the FI share mint tree of its market; the repayment token | `CONST_ORDER_HASH`, `CONST_BOND_HASH`, `CONST_MINT_HASH`, `CONST_REPAYMENT_TOKEN` |
| `FractionalMint` | the FI share vault tree of its market | `CONST_FRACTIONAL_VAULT_HASH` |
| `FractionalVault` | `CouponVault` script hash; the repayment token | `CONST_COUPON_VAULT_HASH`, `CONST_REPAYMENT_TOKEN` |
| `ERG_SigUSD_CollateralPolicy` | the `Liquidation` expression hash; the offer's repayment token | `CONST_LIQUIDATION_HASH`, `CONST_REPAYMENT_TOKEN` |
| `Liquidation`, `ERG_SigUSD_Covenant`, `ERG_SigUSD_FillGuard` | nothing (the covenant, guard and policy carry the oracle pool NFT and SigUSD ids as literals) | none |

Consequences:

- A new covenant expression, a new coupon pool or a new bond vault is a new bond tree, hence a new
  order (`CONST_BOND_HASH`) and a new offer (`CONST_ORDER_HASH`, `CONST_BOND_HASH`). A new liquidation
  rule leaves the bond tree as it is but is a new order and a new policy, hence a new offer. Either
  way it is a new generation of bonds rather than a new expression a resting box can name: an
  existing offer neither fills the new orders nor authenticates the new bonds' origin.
- The share mint and vault are edge to the bond (the bond does not know them), but the offer pins the
  mint's hash, so a new mint is a new offer tree.
- `FractionalVault` does not pin `ZC_Standard_BondVault`'s hash (see "Fractional shares").
- The pool names nothing and no contract authenticates a pool: the bond checks the pool it creates,
  and every later reader sees only a box at the pool script with an R4 (see "Tradeoffs").

## The bond's life

### Order

The borrower funds an `Order` box with the collateral (nanoERG and any tokens) plus an expiry fee.

| Register | Contents |
|---|---|
| R4 `Coll[Long]` | Borrower terms, 15 to 64 values to fill (7 to 64 to refund): 0 repayment (raw units of the repayment asset), 1 principal nanoERG, 2 repayment ERG floor, 3 maturity height (mode 0) or duration (mode 1), 4 order expiry height, 5 expiry fee (at least 0.1 ERG), 6 maturity mode; 7 coupon (raw units of the repayment asset), 8 coupon count, 9 blocks from the start to the first due height, 10 period, 11 grace, 12 covenant ratio in bps (0 = none), 13 cure window in blocks, 14 maximum oracle age in blocks; 15 and up a payload no FI contract reads |
| R5 `Coll[(Coll[Byte], Long)]` | Principal tokens: empty for ERG, or exactly one entry of the repayment token |
| R6 `Coll[Byte]` | blake2b256 of the borrower's script |
| R7 `Coll[Byte]` | blake2b256 of the liquidation expression; a fill requires it to equal `CONST_LIQUIDATION_HASH` |
| R8 `Coll[Byte]`, optional | blake2b256 of a fill guard expression; not copied to the bond |

**One asset.** An ERG order has no principal tokens, a principal above 0 and a floor no higher than
the repayment. A token order has exactly one principal token, the repayment token, with a positive
amount, and at most 1,000,000 nanoERG in R4(1) and R4(2).

**Fill.** The order is `INPUTS(0)`, so the asset id is the order's box id. Exactly 3 units are minted.
The only context variable is var 1, the fill guard's bytes, when R8 names one; it runs with the order
as `SELF`.

| Output | Contents |
|---|---|
| `OUTPUTS(0)` | The circulating unit at `tokens(0)`, at any script the lender chooses, created at `HEIGHT - 999` or later; R4 and R5 its EIP-4 name and description, R6 the UTF-8 "0" |
| `OUTPUTS(1)` | The bond: `(asset, 2)` then the order's tokens; R4 = order id, R5 = R6 of the order, R6 = R4, R7 = R5, R8 = R7; R9 = (fee reserve of at least 0.1 ERG, start, maturity, 0, -1, 0, start). Value at least the collateral nanoERG plus the reserve, and at least 1,000,000 nanoERG above the reserve |
| `OUTPUTS(2)` | The principal plus the expiry fee, to the borrower's script, R4 = order id, no R5, created at `HEIGHT - 999` or later |

**Start and maturity.** The start S (bond R9(1)) lies in `[HEIGHT - 8, HEIGHT]` and equals the bond
box's creation height. Mode 0: maturity M = R4(3), at least `HEIGHT + 30`. Mode 1: M = S + R4(3),
with R4(3) at least 30. Either way M is at most S + 788,400 blocks.

**Schedule rules at the fill.** Coupon k (from 0) falls due at `S + R4(9) + k × R4(10)`. R4(9) and
R4(11) must lie in 0..1,000,000,000 and R4(10) in 1..1,000,000,000 whatever the count, so the bond
reads them unclamped. With coupons (R4(8) > 0) the coupon is above 0 and:

- the first due height is at or after the fill's `HEIGHT`;
- the grace is at most the period;
- the first coupon is missed (due plus grace) no earlier than `HEIGHT + 30`;
- the last coupon is missed at M - 1 or earlier.

With a covenant (R4(12) > 0) the fill also needs at least one coupon, a grace of at least 30, a cure
window of 30..1,000,000,000 blocks, an oracle age of 1..100,000 blocks, the first checkpoint's
window closing before M - 720 (`S + R4(9) + R4(11) + 720 < M`), and a fill guard in R8. The order
checks that R8 names some guard and runs it; it does not pin which. Without R8 only an order with no
covenant fills, and nothing about collateral value is checked. With no coupons the covenant must be 0.

**Cancel and expire.** The borrower cancels at any height by co-spending a box under their script
created fewer than 1,051,200 blocks before `HEIGHT`. From R4(4) on, anyone may refund the order to
the borrower's script (var 0 names the output): every token, at least the value less the expiry fee,
R4 = order id, no R5, created at `HEIGHT - 999` or later. The refunder keeps the expiry fee.

### Bond

| Register | Contents |
|---|---|
| R4 | Originating order id, which is also the asset id |
| R5 | Borrower script hash |
| R6 `Coll[Long]` | Borrower terms, copied exactly from order R4 |
| R7 | Principal tokens |
| R8 | Liquidation expression hash (always `CONST_LIQUIDATION_HASH` of the issuing order) |
| R9 `Coll[Long]`, exactly 7 | 0 lender fee reserve; 1 start; 2 maturity; 3 coupons paid; 4 last breached checkpoint (-1 none); 5 cure deadline (0 none); 6 recollateralize clock |

R4 to R8 and R9(0..2) never change. Value minus R9(0) is the collateral nanoERG, and every path needs
`0 ≤ R9(0) ≤ value - 1,000,000`.

**Schedule.** Before any arithmetic R6(9) and R6(11) are clamped to 0..1,000,000,000 and R6(10) to
1..1,000,000,000 (a period of 0 reads as 1). Then `due(k) = R9(1) + R6(9) + k × R6(10)`; due(k) is
also checkpoint k; coupon k is missed from `due(k) + R6(11)`. The number missed at `HEIGHT` is 0
before `due(0) + grace`, else `min(R6(8), (HEIGHT - due(0) - grace) / period + 1)`.

**`liquidatable`** holds when `HEIGHT ≥ maturity`, or fewer coupons are paid than missed, or a breach
is open (`R9(5) > 0`) and `HEIGHT ≥ R9(5)`. A low ratio alone never liquidates. Pay, Record breach,
Cure, Recollateralize and Repayment are refused while liquidatable; only Refresh and Liquidation
remain.

**Paths.** Context variables 9, 4, 6, 7 and 3 each select one re-creating path and name its
successor output; at most one may be set, and none beside var 0. With none set the box settles:
var 0 present is a liquidation, absent a repayment. Every successor keeps the script, R4 to R8 and
R9(0..2), and changes only its own path's R9 fields.

1. **Pay** (var 4 successor, var 5 pool; borrower co-spend). Pays coupon R9(3); the successor has
   R9(3) + 1, the same tokens and no less value. Open from one period before the coupon's due height
   (`HEIGHT ≥ due(R9(3)) - period`) until it is missed, and refused once every coupon is paid. Output
   var 5 is the bond's pool: at the pool script, R4 = asset, no R5, created at `HEIGHT - 999` or later,
   at most one token entry and no token but the repayment token, and the only output at that script
   with that R4. It holds at least the coupon plus everything the pools of this asset spent in the
   transaction hold, in the repayment asset. So a Pay creates a pool, or spends pools and merges them
   into one. Paying while a breach is open is allowed and leaves it open.
2. **Record breach** (var 6 successor, var 8 covenant bytes; anyone). Records checkpoint k =
   successor R9(4). Needs no breach open, R6(13) ≥ 1, k above R9(4), `0 ≤ k < R6(8)`, `HEIGHT` in
   `[due(k), due(k) + grace]`, `HEIGHT < maturity - 720`, `HEIGHT` outside the coupon quiet zone, and
   the covenant finding this box below its ratio. The successor's deadline R9(5) is in
   `[HEIGHT + R6(13), HEIGHT + R6(13) + 15]`. Tokens stay exactly; the value may fall by up to
   `CONST_RECORD_BOUNTY` but never below `R9(0) + 1,000,000`, and the caller keeps the difference.
   Recorded checkpoints only rise, so each is recorded at most once, and at most `R6(8)` bounties
   are taken over the bond's life.
3. **Cure** (var 7 successor, var 8 covenant bytes; borrower co-spend). A breach is open and its
   deadline not reached. The successor adds collateral by the Recollateralize rule below, sets
   R9(5) to 0 and keeps R9(4), and the covenant must find the successor not below its ratio. No wait
   applies. Because the covenant measures the successor, a cure also makes up the bounty taken.
4. **Recollateralize** (var 3 successor; borrower co-spend). As ZC: the same tokens, none lower, the
   value no lower, and more of something; a token bond holding none of its repayment token may take
   it on, appended last. The wait counts from the clock R9(6): `HEIGHT ≥ R9(6) + 60`, and the
   successor sets R9(6) within `[HEIGHT - 15, HEIGHT]`. It never closes a breach.
5. **Refresh** (var 9 successor; anyone). The box was created more than 525,600 blocks ago, `HEIGHT`
   is not in `[maturity - 720, maturity)`, and the successor is stamped 60 to 999 blocks before
   `HEIGHT` with R9 unchanged and the same tokens. Before maturity the successor keeps every nanoERG;
   from maturity on the caller may keep up to 0.01 ERG, never taking the value under
   `R9(0) + 1,000,000`. Open while liquidatable; otherwise shut in both quiet zones. No output may be
   stamped below any input's creation height, so every input of a Refresh is at least 60 blocks old.
6. **Repayment** (var 1 settlement, var 2 collateral return; anyone). Refused while liquidatable, so
   it needs `HEIGHT < maturity`, no coupon missed and no breach past its deadline. The settlement goes
   to `ZC_Standard_BondVault`: `(asset, 2)` first, R4 = bond box id, R5 = `0`, no R6, created at
   `HEIGHT - 15` or later, holding the repayment R6(0) (nanoERG, or the repayment token beside the
   ERG floor R6(2)) plus R9(0) in nanoERG. The return box is at the borrower script, R4 = bond id,
   no R5, created at `HEIGHT - 999` or later, with every collateral token other than the repayment
   token exactly and in order, and the nanoERG less R9(0). With a borrower co-spend the return may
   hold up to R6(0) less of the repayment asset, so the borrower **repays from collateral**; anyone
   else repays without keeping anything back. Coupons not yet missed are not owed: repayment ends the
   schedule.
7. **Liquidation** (var 0 expression bytes, var 1 settlement; anyone). Needs `liquidatable`, var 0
   hashing to R8, and a settlement at `ZC_Standard_BondVault` with `(asset, 2)` first, R4 = bond id,
   R5 = `1`, no R6, created at `HEIGHT - 15` or later. The expression then runs with the bond as
   `SELF` and decides the payout (see below); it can narrow eligibility but not widen it.

The borrower co-spend is another input whose script hashes to R5, created fewer than 1,051,200
blocks before `HEIGHT`.

**Quiet zones.** Both apply only while the bond is not liquidatable.

| Zone | When | Shut | Still open |
|---|---|---|---|
| Coupon | While a coupon is unpaid, `HEIGHT` in `[m - Q, m)`, where m is the next unpaid coupon's miss height and `Q = max(2, min(720, grace / 2))` blocks | Record breach, Refresh, and a Pay that spends existing pools | A Pay that creates a new pool, Cure, Recollateralize, Repayment |
| Cure deadline | While a breach is open, `HEIGHT` in `[d - C, d)`, where d = R9(5) and `C = min(720, R6(13) / 2)` blocks | Refresh | Cure, Repayment, Pay, Recollateralize (Record is already shut while a breach is open) |

The coupon zone stops a Refresh, a Record breach, or a unit holder's collect of a pool a pending Pay
spends from voiding the borrower's Pay in the last blocks before a miss. The deadline zone stops a
Refresh from voiding a pending Cure or Repayment. The order's rule that the grace is at most the
period keeps the coupon zone off every due height when the grace is at least 3 blocks (every
covenant bond has 30 or more), so each checkpoint can be recorded at its own due height.

### Coupon pool

A pool is a box at the `CouponVault` script with R4 = the bond asset X and no other register. An ERG
pool holds its coupons as its value and no token; a token pool holds one token, the repayment token,
beside a box minimum the payer funded. A Pay creates exactly one pool output and may merge the pools
it spends, so the bond creates at most one pool per coupon paid, R6(8) in all, and several can be
open at once. Anyone can also make a box at the pool script naming X; nothing tells it from a paid
one. The pool's cut is 1/200 (0.5%), rounded down, of what all inputs at the pool script hold
together, of their nanoERG and of each token id in the pool, reckoned on the pools alone; it is 0
for an amount under 200 (nanoERG, or raw units of a token).

- **Collect with a key home.** The inputs hold 1 or 3 units of X, the outputs the same number or
  none (3 burned at the vault's claim); exactly one input holds exactly 1 unit, the unit's home,
  created fewer than 1,051,200 blocks before `HEIGHT`. When the home is a P2PK box in the canonical
  36-byte form (`0008cd` and a 33-byte key), its signature is the authority and the outputs are free:
  the holder takes the pools whole. A multisig or any other encoding counts as a contract home.
- **Collect with a contract home.** One output at the home's script holds the unit and carries every
  input at the home's script, every input holding X and every input at the pool script, short by at
  most the cut. At a 3-unit burn that output holds no X but must have the home's `tokens(0)` as its
  own `tokens(0)`, and may also be short by the smaller of the home's R5(2) and its own value (the
  pull fee of the share vaults). Whoever sends the transaction keeps the cut. A home whose successor
  cannot take the coupon (a token coupon where it takes no new token, an ERG coupon where it takes no
  extra nanoERG) cannot collect. At a 3-unit burn a home whose R5 is not a `Coll[Long]` of 3 or more
  values, or whose `tokens(0)` is X itself, cannot collect.
- **Top-up.** A spend of the 2-unit box without the unit (a Pay, a Record breach, a Refresh, a
  repayment, a liquidation, a bond vault refresh) may include pools of X only by carrying them all,
  with no cut, into one output at the pool script with R4 = X, no R5, created at `HEIGHT - 999` or
  later, and no token id that any one of the pools lacks (so an ERG pool and a token pool of X cannot be carried
  together). Nothing a pool held can leave.
- **Refresh** (var 9; anyone, once the box is more than 525,600 blocks old). The successor has the
  same script, tokens and R4, no R5, a creation height within 1,000 blocks up to `HEIGHT`, and at
  least the value less 0.01 ERG, never under 1,000,000 nanoERG (a box at or under that is renewed
  for nothing). It must be the only input at the pool script.

No other path takes a pool. The borrower has no claim on a paid coupon.

### Liquidation and covenant expressions

| Expression | Run by | Decides |
|---|---|---|
| `Liquidation` | The bond's Liquidation path, var 0 | Nothing about eligibility. The settlement output (var 1) carries exactly the bond's tokens and at least its value less R9(0), so the reserve goes wherever the liquidation's sender puts it |
| `ERG_SigUSD_Covenant` | Record breach and Cure, var 8 | With one fresh oracle pool box as a data input: Record breach passes if the bond itself is below its ratio, Cure if the successor is not |
| `ERG_SigUSD_FillGuard` | A fill, order var 1, when R8 names it | A covenant bond (`OUTPUTS(1)`) starts at or above its ratio; a ratio of 0 passes with no oracle |
| `ERG_SigUSD_CollateralPolicy` | Every lend offer fill, offer var 1 | See "The exchange" |

The covenant's rule: with price P nanoERG per USD from the pool box (R4, above 0; R5 epoch at least
0; created at or before `HEIGHT` and at most R6(14) blocks before it), SigUSD at 100 raw units per
USD and other collateral tokens at zero, collateral `C = 100 × (value - R9(0)) + P × SigUSD held` and
debt `L = 100 × R6(0)` for an ERG bond or `P × R6(0)` for a SigUSD bond. "Below" is
`C × 10000 < L × R6(12)`, in BigInt. The repayment asset is read from bond R7: empty is ERG, one
SigUSD entry is SigUSD, anything else fails. Any failure (no fresh box, two pool boxes, R6(12) ≤ 0,
R6(14) outside 1..100,000) fails both paths, even for a bond whose cover does not depend on price.
An ERG bond holding no SigUSD has a cover that does not move with the price, so once it starts at or
above its ratio it is never recordable. The fill guard measures the same way and passes on
`C × 10000 ≥ L × R6(12)`, the covenant's negation, with no margin.

## Transactions

Miner fee boxes and change are implicit in every diagram; change is drawn only where it carries a
keeper's pay. Data inputs are cylinders on a dashed edge labelled "data input", never spent. Builder
anchors are under `src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/`.

### Post an order

The borrower pays the collateral and the expiry fee from their wallet into an `Order` box. Posting a
lend offer, a share mint request or a sale order has the same shape: a wallet payment that creates
the box.

```mermaid
%% post order · FiLive.scala · postOrder · FiStandardMarketSpecBase.scala · orderBox
flowchart LR
  subgraph IN["INPUTS · spent"]
    W["borrower wallet<br/>collateral + expiry fee"]
  end
  TX{{"post order"}}
  subgraph OUT["OUTPUTS · created"]
    O["FI order<br/>R4 terms · R5 principal tokens<br/>R6 borrower hash · R7 liquidation hash<br/>R8 guard hash (optional)"]
  end
  W --> TX
  TX --> O
```

### Fill by wallet

A lender spends the order with their own box, minting the 3 units. The lender should see the unit in
their wallet; the borrower receives the principal tagged with the order id. With a guard the order's
var 1 carries the guard bytes and the guard reads the oracle pool box.

```mermaid
%% fill by wallet · FiStandardMarketSpecBase.scala · fiFillTx, fillOf · FiLive.scala · fillDirect
flowchart LR
  subgraph IN["INPUTS · spent"]
    O["FI order · INPUTS(0)<br/>var 1 = guard bytes when R8 set"]
    L["lender box<br/>principal + fee reserve"]
  end
  TX{{"fill — mints 3 × asset"}}
  subgraph OUT["OUTPUTS · created"]
    U["0 · unit (asset × 1)<br/>R4 R5 EIP-4 · R6 &quot;0&quot;"]
    B["1 · FI bond<br/>asset × 2 + collateral<br/>R9 = (fee, S, M, 0, -1, 0, S)"]
    P["2 · principal + expiry fee<br/>to borrower · R4 = order id"]
  end
  OR[("oracle pool box")]
  O --> TX
  L --> TX
  TX --> U
  TX --> B
  TX --> P
  OR -. "data input — guarded fill" .-> TX
```

### Fill by lend offer

A batcher spends the order and a lend offer. The offer pays the principal and the new bond's fee
reserve, delivers the unit to its owner tagged with the offer's input id, and continues with the
rest; the batcher keeps the batcher fee. The policy and any guard read the oracle pool box.

```mermaid
%% fill by offer · FiStandardMarketSpecBase.scala · offerFillTx · FiLive.scala · fillFromOffer
flowchart LR
  subgraph IN["INPUTS · spent"]
    O["FI order · INPUTS(0)<br/>var 1 = guard bytes when R8 set"]
    F["FI lend offer<br/>var 0 = 3 · var 1 = policy bytes"]
  end
  TX{{"offer fill — mints 3 × asset"}}
  subgraph OUT["OUTPUTS · created"]
    U["0 · delivery to owner<br/>asset × 1 · R7 = offer id"]
    B["1 · FI bond<br/>R9(0) = offer R5(4)"]
    P["2 · principal to borrower"]
    C["3 · offer′<br/>R6 = policy hash ++ offer id"]
    K["change → batcher<br/>batcher fee"]
  end
  OR[("oracle pool box")]
  O --> TX
  F --> TX
  TX --> U
  TX --> B
  TX --> P
  TX --> C
  TX --> K
  OR -. "data input" .-> TX
```

### Pay a coupon into a new pool

The borrower spends the bond with a box under their script holding the coupon, and creates a pool
naming the asset. The bond's successor counts one more coupon paid. This is the Pay that stays open
in the coupon quiet zone.

```mermaid
%% pay, new pool · FiStandardSpecBase.scala · payTx · FiLive.scala · pay (pools empty)
flowchart LR
  subgraph IN["INPUTS · spent"]
    B["FI bond<br/>var 4 = 0 · var 5 = 1"]
    W["borrower box<br/>co-spend · the coupon"]
  end
  TX{{"Pay"}}
  subgraph OUT["OUTPUTS · created"]
    B2["0 · FI bond′<br/>R9(3) + 1"]
    P["1 · coupon pool<br/>R4 = asset · coupon"]
  end
  B --> TX
  W --> TX
  TX --> B2
  TX --> P
```

### Pay a coupon, topping up existing pools

The same Pay spends one or more open pools of the asset and merges them with the new coupon into one
pool. It is refused in the coupon quiet zone, and a unit holder's collect of any pool it spends voids
it.

```mermaid
%% pay, topping up · FiStandardSpecBase.scala · payTx (extraIns), toppedPool · FiLive.scala · pay
flowchart LR
  subgraph IN["INPUTS · spent"]
    B["FI bond<br/>var 4 = 0 · var 5 = 1"]
    P0["coupon pool(s)<br/>R4 = asset"]
    W["borrower box<br/>co-spend · the coupon"]
  end
  TX{{"Pay + top-up"}}
  subgraph OUT["OUTPUTS · created"]
    B2["0 · FI bond′<br/>R9(3) + 1"]
    P1["1 · coupon pool′<br/>pools + coupon"]
  end
  B --> TX
  P0 --> TX
  W --> TX
  TX --> B2
  TX --> P1
```

### Collect

The unit holder spends the pools with the box holding the unit and keeps the unit. With a key home
the outputs are free, so the holder sees the unit and the coupons back in their wallet.

```mermaid
%% collect, key home · FiStandardSpecBase.scala · collectTx · FiLive.scala · collect
flowchart LR
  subgraph IN["INPUTS · spent"]
    P0["coupon pool(s)<br/>R4 = asset"]
    U["unit box · P2PK home<br/>asset × 1"]
  end
  TX{{"collect"}}
  subgraph OUT["OUTPUTS · created"]
    U2["unit box′ to holder<br/>asset × 1"]
    C["coupons to holder"]
  end
  P0 --> TX
  U --> TX
  TX --> U2
  TX --> C
```

### Record breach

A keeper spends the bond at a checkpoint when the covenant finds it below its ratio at a fresh oracle
price. The successor carries the checkpoint and a cure deadline, and the keeper keeps up to 0.5 ERG of
the collateral nanoERG as change.

```mermaid
%% record breach · FiStandardSpecBase.scala · recordTx · FiLive.scala · cycleRun
flowchart LR
  subgraph IN["INPUTS · spent"]
    B["FI bond<br/>var 6 = 0 · var 8 = covenant bytes"]
    W["keeper box<br/>miner fee"]
  end
  TX{{"Record breach"}}
  subgraph OUT["OUTPUTS · created"]
    B2["0 · FI bond′<br/>R9(4) = k · R9(5) = deadline<br/>value − bounty"]
    K["change → keeper<br/>bounty, up to 0.5 ERG"]
  end
  OR[("oracle pool box<br/>≤ R6(14) blocks old")]
  B --> TX
  W --> TX
  TX --> B2
  TX --> K
  OR -. "data input" .-> TX
```

### Cure

Before the deadline the borrower adds collateral until the covenant finds the successor not below its
ratio at a fresh oracle price. The successor's deadline is 0 again.

```mermaid
%% cure · FiStandardSpecBase.scala · cureTx · FiLive.scala · cycleRun
flowchart LR
  subgraph IN["INPUTS · spent"]
    B["FI bond<br/>var 7 = 0 · var 8 = covenant bytes"]
    W["borrower box<br/>co-spend · added collateral"]
  end
  TX{{"Cure"}}
  subgraph OUT["OUTPUTS · created"]
    B2["0 · FI bond′<br/>R9(5) = 0 · collateral ↑"]
  end
  OR[("oracle pool box")]
  B --> TX
  W --> TX
  TX --> B2
  OR -. "data input" .-> TX
```

### Recollateralize

The borrower adds collateral at least 60 blocks after the clock R9(6), and the successor restarts the
clock. It does not close a breach.

```mermaid
%% recollateralize · FiStandardSpecBase.scala · recollatTx
flowchart LR
  subgraph IN["INPUTS · spent"]
    B["FI bond<br/>var 3 = 0"]
    W["borrower box<br/>co-spend · added collateral"]
  end
  TX{{"Recollateralize"}}
  subgraph OUT["OUTPUTS · created"]
    B2["0 · FI bond′<br/>R9(6) = clock · collateral ↑"]
  end
  B --> TX
  W --> TX
  TX --> B2
```

### Repay

Anyone pays the repayment and the fee reserve into the bond vault, and the collateral returns to the
borrower tagged with the bond id. When the payer is the borrower's own co-spend, the return may keep
back up to the repayment amount of the repayment asset (repaying from collateral); the shape is the
same.

```mermaid
%% repay · FiStandardSpecBase.scala · fiRepayTx · FiLive.scala · repay
flowchart LR
  subgraph IN["INPUTS · spent"]
    B["FI bond<br/>var 1 = 0 · var 2 = 1"]
    W["payer box<br/>the repayment"]
  end
  TX{{"Repayment"}}
  subgraph OUT["OUTPUTS · created"]
    V["0 · ZC bond vault<br/>asset × 2 · R6(0) + R9(0)<br/>R4 = bond id · R5 = 0"]
    R["1 · collateral return<br/>to borrower · R4 = bond id"]
  end
  B --> TX
  W --> TX
  TX --> V
  TX --> R
```

### Liquidate

Once the bond is liquidatable, anyone spends it with the liquidation expression. Everything but the
fee reserve goes to the bond vault; the reserve pays the miner fee and the rest is the liquidator's
change.

```mermaid
%% liquidate · FiStandardSpecBase.scala · fiLiquidateTx · FiLive.scala · liquidateRun
flowchart LR
  subgraph IN["INPUTS · spent"]
    B["FI bond<br/>var 0 = liquidation bytes · var 1 = 0"]
  end
  TX{{"Liquidation"}}
  subgraph OUT["OUTPUTS · created"]
    V["0 · ZC bond vault<br/>all tokens · value − R9(0)<br/>R4 = bond id · R5 = 1"]
    K["change → liquidator<br/>R9(0) less miner fee"]
  end
  B --> TX
  TX --> V
  TX --> K
```

### Claim the settlement

The unit holder spends the bond vault with the unit and burns all 3 units, taking the settlement and
any pools included. Pools left out of this transaction have no collector afterwards.

```mermaid
%% claim · FiLive.scala · claim · FiStandardBondSpec.scala · "repay ($kind): as ZC, before maturity" (vault + pool + unit)
flowchart LR
  subgraph IN["INPUTS · spent"]
    V["ZC bond vault<br/>asset × 2 + settlement"]
    U["unit box · asset × 1"]
    P0["coupon pool(s), optional"]
  end
  TX{{"claim"}}
  subgraph OUT["OUTPUTS · created"]
    H["holder<br/>settlement + coupons"]
  end
  V --> TX
  U --> TX
  P0 --> TX
  TX --> H
  TX -. "burn" .-> X(["asset × 3"])
```

### List a unit on a sale order

The holder sends the unit into a `ZC_Standard_SaleOrder` naming their script in R4 and the price in
R5. While it sits there no one can collect the bond's pools without spending the sale order.

```mermaid
%% list unit · FiLive.scala · saleRun · FiStandardMarketSpecBase.scala · saleBox
flowchart LR
  subgraph IN["INPUTS · spent"]
    U["unit box · asset × 1"]
  end
  TX{{"list"}}
  subgraph OUT["OUTPUTS · created"]
    S["ZC sale order<br/>asset × 1 · R4 seller hash<br/>R5 (num, den, min fill, expiry)"]
  end
  U --> TX
  TX --> S
```

### Sell a unit to a lend offer

A batcher spends the sale order and a lend offer. The seller is paid through a payout tagged with the
ask's id stating 1 unit, the owner receives the unit, and the offer checks the origin from the order
bytes in var 4 and the live bond, read as a data input.

```mermaid
%% purchase · FiStandardMarketSpecBase.scala · buyTx · FiLive.scala · saleRun
flowchart LR
  subgraph IN["INPUTS · spent"]
    S["ZC sale order<br/>var 0 = 0"]
    F["FI lend offer<br/>vars 0=2 · 1 policy · 2=0 · 3=0<br/>4 origin bytes · 5=1 · 7=0"]
  end
  TX{{"offer purchase"}}
  subgraph OUT["OUTPUTS · created"]
    P["0 · payout to seller<br/>R4 = ask id · R5 = 1"]
    U["1 · delivery to owner<br/>asset × 1 · R7 = offer id"]
    C["2 · offer′"]
    K["change → batcher<br/>batcher fee"]
  end
  B[("FI bond · state box")]
  OR[("oracle pool box")]
  S --> TX
  F --> TX
  TX --> P
  TX --> U
  TX --> C
  TX --> K
  B -. "data input" .-> TX
  OR -. "data input" .-> TX
```

### Request a share mint

The holder sends the unit into an `FI_Standard_FractionalMint` request that commits the owner, the
share count, the fees and the share metadata.

```mermaid
%% mint request · FiLive.scala · sharesRun · FiStandardSharesSpecBase.scala · requestBox
flowchart LR
  subgraph IN["INPUTS · spent"]
    U["unit box · asset × 1"]
  end
  TX{{"request mint"}}
  subgraph OUT["OUTPUTS · created"]
    R["FI mint request<br/>asset × 1 · R7 owner hash<br/>R8 (N, pull fee, mint fee) · R9 EIP-4"]
  end
  U --> TX
  TX --> R
```

### Mint shares

Any batcher spends the request alone and mints 2N+1 shares: N to the owner, N+1 locked with the unit
in a new share vault. The batcher keeps the mint fee.

```mermaid
%% mint · FiStandardSharesSpecBase.scala · mintTx · FiLive.scala · sharesRun
flowchart LR
  subgraph IN["INPUTS · spent"]
    R["FI mint request · INPUTS(0)"]
  end
  TX{{"mint — 2N+1 shares"}}
  subgraph OUT["OUTPUTS · created"]
    S["0 · N shares to owner<br/>R4–R6 = request R9"]
    V["1 · FI share vault<br/>shares × (N+1) · asset × 1<br/>R4 asset · R5 (N, N, pull fee)"]
    K["change → batcher<br/>mint fee"]
  end
  R --> TX
  TX --> S
  TX --> V
  TX --> K
```

### Absorb

While the share vault holds the unit, anyone spends it with every pool of the bond. The vault's
successor takes the pools in less the 0.5% cut, which the caller keeps.

```mermaid
%% absorb · FiStandardSharesSpecBase.scala · absorbTx · FiLive.scala · sharesRun
flowchart LR
  subgraph IN["INPUTS · spent"]
    V["FI share vault · holding<br/>var 0 = 0"]
    P0["coupon pool(s)<br/>R4 = asset"]
    W["caller box<br/>miner fee"]
  end
  TX{{"absorb"}}
  subgraph OUT["OUTPUTS · created"]
    V2["0 · share vault′<br/>+ coupons − cut"]
    K["change → caller<br/>0.5% cut"]
  end
  V --> TX
  P0 --> TX
  W --> TX
  TX --> V2
  TX --> K
```

### Pull

From 720 blocks after the bond vault's creation height, anyone spends the share vault with the bond
vault, and with any pools still open, burning all 3 units. The successor holds the settlement and the
coupons; the puller keeps the pull fee and the cut.

```mermaid
%% pull · FiStandardSharesSpecBase.scala · pullTx · FiLive.scala · sharesRun
flowchart LR
  subgraph IN["INPUTS · spent"]
    V["FI share vault · holding<br/>var 0 = 0"]
    BV["ZC bond vault<br/>asset × 2 · R5 path"]
    P0["coupon pool(s), optional"]
    W["caller box, with pools"]
  end
  TX{{"pull"}}
  subgraph OUT["OUTPUTS · created"]
    V2["0 · share vault′<br/>settlement + coupons · R6 = path"]
    K["change → puller<br/>pull fee + cut"]
  end
  V --> TX
  BV --> TX
  P0 --> TX
  W --> TX
  TX --> V2
  TX --> K
  TX -. "burn" .-> X(["asset × 3"])
```

### Partial claim

After the pull a share holder burns u shares and takes `floor(balance × u / outstanding)` of the
nanoERG and of each token; the vault continues with outstanding reduced.

```mermaid
%% partial claim · FiStandardSharesSpecBase.scala · partialTx · FiLive.scala · sharesRun
flowchart LR
  subgraph IN["INPUTS · spent"]
    V["FI share vault · pulled<br/>var 0 = 1 · var 1 = 0"]
    S["holder's shares × u"]
    W["holder box"]
  end
  TX{{"partial claim"}}
  subgraph OUT["OUTPUTS · created"]
    P["0 · payout · R4 = vault id"]
    V2["1 · share vault′<br/>R5(1) − u"]
  end
  V --> TX
  S --> TX
  W --> TX
  TX --> P
  TX --> V2
  TX -. "burn" .-> X(["shares × u"])
```

### Final claim

Whoever holds every outstanding share burns them with the vault's N+1 reserve and takes everything.
Before the pull this returns the unit and every coupon absorbed.

```mermaid
%% final claim · FiStandardSharesSpecBase.scala · finalTx · FiLive.scala · sharesRun
flowchart LR
  subgraph IN["INPUTS · spent"]
    V["FI share vault<br/>var 1 = 0"]
    S["all outstanding shares"]
    W["holder box"]
  end
  TX{{"final claim"}}
  subgraph OUT["OUTPUTS · created"]
    P["0 · payout · R4 = vault id<br/>everything"]
  end
  V --> TX
  S --> TX
  W --> TX
  TX --> P
  TX -. "burn" .-> X(["outstanding + N + 1 shares"])
```

### Refreshes, refunds and cancels

Each of these spends one box and re-creates or returns it, so they are listed, not drawn. A borrower
or owner co-spend is a box under their script created fewer than 1,051,200 blocks before `HEIGHT`.
The paid ones are also rows of the batcher table in
[FI_STANDARD_OFFCHAIN.md](./FI_STANDARD_OFFCHAIN.md).

| Transaction | Who and when | Spends | Creates | Sender keeps | Builder |
|---|---|---|---|---|---|
| Refresh a bond | Anyone, once the bond is more than 525,600 blocks old | Bond (var 9); a fee box at least 60 blocks old | The bond stamped 60 to 999 blocks back, R9 kept | Nothing before maturity; up to 0.01 ERG from maturity on | `FiStandardSpecBase.scala` · `refreshTx`, `refreshFee` |
| Refresh a pool | Anyone, once the pool is more than 525,600 blocks old; it must be the only pool input | Pool (var 9) | The pool with the same tokens and R4, freshly stamped | Up to 0.01 ERG | `FiStandardSpecBase.scala` · `renewTx`; `FiStandardPoolSpec.scala` · `refreshPoolTx` |
| Refresh a share vault | Anyone, once the vault is more than 525,600 blocks old | Share vault (var 9) | The vault with the same tokens and registers | Up to 0.01 ERG, never taking it under 1,000,000 nanoERG plus the pull fee while it holds the unit | `FiStandardSharesSpec.scala` · `refreshTxOf` |
| Refresh a bond vault | Anyone; `ZC_Standard_BondVault`'s own refresh, unchanged | Bond vault (var 9) | The vault with the same tokens, R4 and R5, stamped where the refresher chooses within 999 blocks, so a share vault pull may then wait again, 0 to 720 blocks | Up to 0.01 ERG | `FiReview3Spec.scala` · "the bond vault's refresh may stamp HEIGHT - 999" |
| Refund an expired order | Anyone, from the order's expiry R4(4) | Order (var 0) | A refund to the borrower: all tokens, R4 = order id | The expiry fee | `FiStandardOrderSpec.scala` · "as ZC: expiry" |
| Cancel an order | The borrower, at any height | Order; a borrower co-spend | Collateral and fee back to the borrower | | `FiStandardOrderSpec.scala` · "as ZC: only a borrower co-spend cancels" |
| Refund an expired offer | Anyone, from the offer's expiry R5(6) | Lend offer (var 0) | A refund to the owner: all tokens, R4 = offer id | R5(3) | `FiStandardLendOfferSpec.scala` · "refund and cancel: as ZC" |
| Cancel an offer | The owner, at any height | Lend offer; an owner co-spend | What is left of the capital, to the owner | | `FiLive.scala` · `cancelOffer` |
| Refund an expired sale order | Anyone; `ZC_Standard_SaleOrder`'s own refund, unchanged | Sale order (var 0) | The unit to the seller, R4 = ask id. No pool can ride along: the unit's home is the sale order and no output at its script holds the unit | The nanoERG funded above 0.001 ERG | `FiStandardBondSpec.scala` · "anyone refunding an expired sale order" |
| Cancel a share mint request | The owner, at any height | Mint request; an owner co-spend | The unit and its funding, to the owner | | `FiStandardSharesSpec.scala` · "mint cancel" |

## Verifying an FI bond asset

A token X is a genuine FI bond if:

1. **Origin.** The box whose id is X was spent as an `FI_Standard_Order` of a known market, and was
   created fewer than 1,051,200 blocks before the height at which it is read: an older box can be
   spent under storage rent without its script running. Off-chain, fetch the box by id and compare its
   script. On-chain, a contract takes the serialized box as a context variable and checks
   `blake2b256(bytes) == X`, that the deserialized box carries the order script, and its age against
   `HEIGHT`, as the lend offer does. That order minted X under its rules: supply 3, with 2 locked in
   the bond.
2. **State.** The box holding 2 units of X is the state box: under the FI bond script it is live and
   its registers are the terms and coupon state; under `ZC_Standard_BondVault` it has settled.

A hand-made box under the bond script proves nothing by itself: always check the origin. What another
contract can decide from a data input:

| State | Box a reader needs | Decidable on-chain? |
|---|---|---|
| Genuine FI bond | the order box's bytes (context var) + the 2-unit state box | Yes |
| Coupons paid, breach open, cure deadline | the 2-unit box under the bond script (R6, R9) | Yes |
| Coupon due / in grace / missed / liquidatable | same box, plus `HEIGHT` | Yes, by repeating the bond's schedule arithmetic and clamps exactly. The bond also refuses every path when its reserve R9(0) is outside 0 to value - 1,000,000 nanoERG, so a reader tests that range as well |
| Settled: repaid or liquidated | the 2-unit box under the vault script (R5) | Yes |
| Terms and coupon count after settlement | the vault (R4 = settled bond box id) + that bond box's bytes | Yes |
| Coupons paid but not yet collected | coupon pool boxes | No: a pool carries no token, a bond can have several at once, a box made by hand at the pool script naming the asset is indistinguishable from a paid one, and a reader shown one pool cannot know it has seen them all |
| A pool left out of a 3-unit burn | none | No: it has no collector and nothing on chain marks it |
| Share vault: holding or pulled, outstanding shares | the mint request's bytes (context variable) + the box holding N+1 shares | Yes, except coupons still in pools |

Shares are one link further out. A share token Y is genuine if the box whose id is Y, the mint
request, was spent under `FI_Standard_FractionalMint` (exact script and constant) fewer than
1,051,200 blocks after its creation height, and was created fewer than 1,051,200 blocks before the
height at which it is read. The share count N is that authenticated request's R8(0), not the vault
box's own R5(0): a box at the vault script holding 1 share can carry any R5. Then the box holding
N+1 units of Y is the share vault, and its R4 names X, verified as above. Match X's repayment asset to the vault's: the vault takes in coupons only in its own
repayment asset. The mint does not check that X is a genuine bond.

## Fractional shares

`FI_Standard_FractionalMint` is a request holding one unit. R7 is the owner's 32-byte script hash
(optionally followed by 32 bytes no path reads), R8 `(N, pull fee, mint fee)` with
1 ≤ N ≤ 1,000,000,000, a pull fee of at least 0.1 ERG and a mint fee of at least 0.002 ERG, and R9
the share token's EIP-4 name, description and decimals. Any batcher runs the mint with the request as
`INPUTS(0)`, so the share id is its box id. It mints 2N+1 shares: N to the owner at `OUTPUTS(0)`
(R4 to R6 = R9's items, at least 1,000,000 nanoERG), and N+1 with the unit into
`FI_Standard_FractionalVault` at `OUTPUTS(1)` (R4 = X, R5 = `(N, N, pull fee)`, no R6, value exactly
1,000,000 nanoERG plus the pull fee). Both are created at `HEIGHT - 1000` or later; every spare
nanoERG goes to the share output. The owner cancels with a co-spend younger than 1,051,200 blocks.
The lend offer never delivers into a request and refuses an owner equal to the mint.

`FI_Standard_FractionalVault` holds the unit for the shares. Its state is read from its tokens: it is
holding while it holds X. The shares burned in the transaction select the path; var 9 selects Refresh.

- **Absorb** (no shares burned, holding, no other input holds X, at least one pool; anyone). Every
  input at the pool script must name X. The successor keeps the reserve and the unit, adds the
  coupons as one `(repayment token, amount)` entry (ERG coupons go into the value), and may be short
  by the cut: 1/200, rounded down, of the pools' summed nanoERG and repayment token. The caller keeps
  the cut and pays the miner fee. A pool holding any other token cannot be absorbed.
- **Pull** (no shares burned, holding, one other input holds X; anyone). That input must hold X at
  `tokens(0)`, carry a `Byte` R5, have been created at least 720 blocks before `HEIGHT`, and every
  unit must burn. The successor holds the reserve, the coupon entry merged with the settlement's
  repayment token, then the settlement's other tokens in order, with R6 = the settlement's R5. The
  puller keeps up to the pull fee R5(2) out of the combined value, plus the cut on any pools taken in.
  The bond stamps its settlement within 15 blocks of `HEIGHT`, so every pool has about 720 blocks to
  be absorbed first. A bond vault refresh re-creates the vault with a creation height the refresher
  chooses within 999 blocks of the refresh, so after a refresh a pull may have to wait again, for
  anything from 0 to 720 blocks.
- **Partial claim** (0 < burned < outstanding, after the pull). Pays `floor(balance × burned /
  outstanding)` of the nanoERG and of each token to a payout tagged R4 = vault id; the rest continues
  with outstanding reduced and R6 kept.
- **Final claim** (every outstanding share and the reserve burned). The payout, tagged R4 = vault id,
  takes everything. Before the pull it takes the unit and every coupon absorbed.
- **Refresh** (var 9, no shares burned, the box more than 525,600 blocks old). Same script, tokens and
  registers, stamped within 1,000 blocks up to `HEIGHT`, keeping up to 0.01 ERG, never under
  1,000,000 nanoERG plus the pull fee while holding (1,000,000 nanoERG after the pull).

**How coupons reach share holders.** Pools paid while the vault holds the unit are collected only
through it: by an absorb (anyone, any time before the pull) or by the pull itself. After the pull the
coupons sit in the vault with the settlement and are claimed pro rata; before it a final claim takes
them with the unit. A holder who sells shares before the pull sells their part of the coupons. Share
holders pay the 0.5% cut out of the coupons. A pool neither absorbed nor taken into the pull has no
collector once the pull burns the unit. A vault 1,051,200 or more blocks old must be refreshed before
an absorb or a pull that carries pools, since pools accept no home that old.

## The exchange

A unit is sold on `ZC_Standard_SaleOrder`: a fixed price per raw unit, paid to the seller
through a payout tagged R4 = ask id with R5 = the units it pays for. The FI lend offer is the bid that
buys from it, or from any ask that keeps that convention.

### FI lend offer

`FI_Standard_LendOffer` holds a lender's capital (an ERG offer's value; a token offer's
`tokens(0)` of the repayment token, with the value paying fees and box minimums).

| Register | Contents |
|---|---|
| R4 `Coll[Byte]` | Owner script hash: may cancel, receives the unit |
| R5 `Coll[Long]` | At ZC's indices, 11 values for ERG or 15 for a token offer, then 0 to 20 curve points `(yield bps, blocks left)` with blocks left strictly increasing. 0 minimum yield (bps per 262,800 blocks); 1 and 2 minimum and maximum blocks left; 3 nanoERG: an ERG offer's batcher fee per fill, and either offer's expiry refund fee (a token offer fills only with it at least 0.1 ERG, and its continuation keeps 1,000,000 nanoERG plus it); 4 lender fee reserve for a new bond, exact; 5 collateral floor (bps) and 8 maximum oracle age, read by the policy; 6 expiry height; 7 minimum price of one fill, raw units of the repayment asset; 9 and 10 not read. Token offers: 11 original capital, 12 total ERG spending budget, 13 minimum fill in bps of original capital (100..10,000), 14 batcher reward budget |
| R6 `Coll[Byte]` | Policy hash (32 bytes), optionally followed by the predecessor offer's id; every continuation sets that suffix to the spent offer's id |
| R7 `Coll[Long]`, exactly 5 | Bounds on the bond's schedule: 0 minimum coupon, raw units of the repayment asset; 1 minimum coupon count, at least 1; 2 maximum gap in blocks between covenant tests; 3 maximum grace; 4 maximum cure window |

**Schedule bounds (R7).** The bond's coupon R6(7) ≥ R7(0), count R6(8) ≥ R7(1) ≥ 1, grace R6(11)
≤ R7(3), cure window R6(13) ≤ R7(4), and each of the start-to-first-due offset R6(9), the period
R6(10), and maturity less the last recordable checkpoint is at most R7(2). The last recordable
checkpoint is the last one whose window closes by maturity - 721 (`due + grace ≤ maturity - 721`);
with none, the gap runs from the start. The bounds read the schedule as written: an existing bond is
judged on its whole coupon count.

**The yield curve.** For D blocks left, the required yield is the curve's yield at D: on the straight
line between the two points around D, the first point's yield below the first point, the last's above
the last, R5(0) with no points, and never below R5(0). On a segment from `(y1, D1)` to `(y2, D2)` it
is `Y / L` with `L = D2 - D1` and `Y = y1 × L + (y2 - y1) × (D - D1)`; flat ends and an empty curve
have `L = 1`. A curve out of order is refused.

**The yield test**, exact, in BigInt:

```
R × 10000 × 262800 × L ≥ P × (10000 × 262800 × L + Y × D)
```

R is the bond's R6(0), the repayment; **coupons are not counted**. D is maturity R9(2) less `HEIGHT`
and must be above 0, between R5(1) and R5(2). P is the new bond's principal (R6(1) nanoERG, or the
R7 principal token amount) or what the seller's payout holds, plus, on an ERG offer, the batcher fee.
The price must also be at least R5(7) and above 0.

**What it checks on an existing bond.** (1) Origin: var 4 hashes to X, deserializes to a box under
`CONST_ORDER_HASH`, created fewer than 1,051,200 blocks before `HEIGHT`. (2) State: the data input at
var 3 holds `(X, 2)` under `CONST_BOND_HASH`, and its principal is this offer's asset. (3) Not
liquidatable: R9(3) is at least the coupons missed at `HEIGHT` (by the bond's arithmetic on its
unclamped terms, which the order keeps in range), and any open breach is before its deadline;
maturity is excluded by D > 0. The ask must follow the convention: the payout at the script R4 of the
ask names, R4 = ask id, R5 = 1, neither the continuation nor the delivery. No reserve leaves on this
path.

**Delivery.** A box at the owner script holding only `(X, 1)`, at least 1,000,000 nanoERG,
R7 = the offer's id, created at `HEIGHT - 999` or later; the owner hash may not be `CONST_MINT_HASH`.
On a new-bond fill it is the order's `OUTPUTS(0)`, which the order requires to carry EIP-4 R4 to R6.

**What may leave the box.** The price, the batcher fee, 1,000,000 nanoERG of delivery funding, a new
bond's fee reserve (exactly R5(4)), and on a token offer at most 1,000,000 nanoERG beside the token
payment (the principal box's R4(1) on a new bond). The continuation keeps the rest, copies R4, R5 and
R7, sets the R6 suffix, has no R8 and is created at `HEIGHT - 999` or later. A token offer's fee per
fill is `floor(R5(14) × price / R5(11))`, which must reach 0.1 ERG; its total ERG outflow is at most
`floor(R5(12) × price / R5(11))`, and the continuation keeps 1,000,000 nanoERG plus R5(3). An ERG
offer's fee is R5(3), at least 0.1 ERG. An offer below the floor never fills.

Because delivery and continuation are tagged with the offer's own input id, independent offers may
fill in one transaction; a new-bond fill still runs one per transaction because the mint uses
`INPUTS(0)`. Best execution is not enforced: a batcher chooses which ask it meets.

### Collateral policy

`ERG_SigUSD_CollateralPolicy` runs with the offer as `SELF`. It reads the bond at `OUTPUTS(1)` (new)
or the data input at var 3 (existing), and exactly one oracle pool box no more than R5(8) blocks old.
With C and L measured as the covenant measures them, it requires:

1. the bond's R8 equals `CONST_LIQUIDATION_HASH`;
2. a covenant ratio R6(12) at or above the floor R5(5) (so it buys only covenant bonds), and an oracle
   age R6(14) between R5(8) and 100,000 blocks;
3. `C × 10000 ≥ L × floor + 1,000,000 × (F + A)`: the floor plus F + A nanoERG, where F is R9(0) on
   a new bond and 0 on an existing one, and A, one record bounty, is
   `min(500,000,000, value - R9(0) - 1,000,000)` (at least 0) nanoERG when the cover moves with the
   price (SigUSD repayment or SigUSD collateral) and 0 otherwise;
4. `C × 10000 ≥ L × R6(12)`, so the bond is not recordable on this oracle box;
5. an ERG offer holds no token; a SigUSD offer holds one, SigUSD.

### Fill guard

`ERG_SigUSD_FillGuard` reads the new bond at `OUTPUTS(1)`: a ratio of 0 passes with no oracle;
otherwise one oracle pool box no more than R6(14) blocks old and `C × 10000 ≥ L × R6(12)`, the
negation of the covenant's test. There is no margin, so a bond filled at exactly its ratio can be
recorded at the next, lower oracle price, as early as the fill block when its first checkpoint is the
start. The order requires some guard for a covenant order but does not pin this one.

## Keeper and batcher pay

| Action | Pays | Funded by |
|---|---|---|
| Record breach | Up to `CONST_RECORD_BOUNTY` (0.5 ERG in the standard markets) of the bond's nanoERG, never taking it under `R9(0) + 1,000,000` | The borrower's collateral nanoERG |
| Liquidation | R9(0), the lender fee reserve, at least 0.1 ERG | The lender, at the fill |
| Bond Refresh | Nothing before maturity; up to 0.01 ERG from maturity on, never under `R9(0) + 1,000,000` | The bond's collateral nanoERG |
| Pool Refresh | Up to 0.01 ERG, never under 1,000,000 nanoERG | The pool's nanoERG (an ERG pool's coupons; a token pool's box funding) |
| Share vault Refresh | Up to 0.01 ERG, never under 1,000,000 nanoERG plus the pull fee while holding | The vault's value |
| Bond vault Refresh | Up to 0.01 ERG, never under 1,000,000 nanoERG | The settlement |
| Absorb | 1/200 (0.5%), rounded down, of the pools' nanoERG and repayment token | Share holders, out of the coupons |
| Pull | The pull fee R5(2), at least 0.1 ERG through the mint, plus the cut on pools taken in | The mint request's owner, at the mint; the coupons |
| Collect at a contract home | The cut on the pools | The unit holder, out of the coupons |
| Order expiry refund | The expiry fee R4(5), at least 0.1 ERG | The borrower |
| Offer expiry refund | R5(3) nanoERG | The lender |
| Sale order expiry refund | The nanoERG funded above 0.001 ERG | The seller |
| Share mint | The mint fee R8(2), at least 0.002 ERG | The request's owner |
| Offer fill of a new bond, offer purchase | ERG offer: R5(3), at least 0.1 ERG. Token offer: `floor(R5(14) × price / R5(11))`, at least 0.1 ERG | The lender |

## Exits

Every box that waits on someone has a way out.

| Box | Owner | Anyone |
|---|---|---|
| Order | Borrower cancels, any time | From R4(4): refund to the borrower for the expiry fee |
| Lend offer | Owner cancels, any time | From R5(6): refund to the owner for R5(3) |
| Sale order | Seller cancels | From its expiry: refund to the seller for the nanoERG above 0.001 ERG |
| Share mint request | Owner cancels | The mint, for the mint fee, any time |
| Bond | Borrower pays, cures, recollateralizes, repays | Record breach; Liquidation once liquidatable; repayment without keeping anything back; Refresh after 525,600 blocks |
| Coupon pool | Unit holder collects | Carried forward by any 2-unit spend; absorbed or pulled into a share vault holding the unit; Refresh after 525,600 blocks |
| Bond vault | Unit holder claims, burning 3 units | Pull into a share vault holding the unit; Refresh after 525,600 blocks |
| Share vault | Holders claim | Absorb, pull, Refresh after 525,600 blocks |

Refunds and returns are tagged with the box's id. Nothing sweeps a lost unit, lost shares, or a pool
left out of a 3-unit burn: they stay stranded rather than going to someone else.

## Cost and size

Measured by the offline suite on this code with appkit's signing estimate; compare the limits in
[SigmaBonds.MD](../SigmaBonds.MD) under "Cost and size". The lifecycle rows are the four mainnet runs
signed offline on a SigUSD bond (repayment token SigUSD, ERG collateral).

| Transaction | Cost | Bytes |
|---|---|---|
| Absorb of 10 hand-made nanoERG pools (SigUSD vault) | 45,739 | |
| Pay merging 2 pools (SigUSD / ERG bond) | 27,365 / 26,462 | |
| Offer fills a new bond (SigUSD / ERG) | 26,107 / 25,211 | 5,735 / 5,599 |
| Offer fills a new bond, lifecycle run | 25,481 | 5,683 |
| Pull with 2 pools (SigUSD / ERG) | 24,856 / 23,419 | |
| Collect at a contract home (an always-true box holding the unit), 2 / 3 pools | 20,948 / 24,129 | |
| Fill by wallet (lifecycle runs) | 22,236 to 24,739 | up to 3,223 |
| Cure (lifecycle) | 23,775 | 3,361 |
| Pay topping up one pool (lifecycle) | 23,623 | 3,890 |
| Repayment (lifecycle) | 20,680 to 23,183 | up to 946 |
| Offer buys a unit from a sale order (lifecycle) | 21,938 | 5,066 |
| Guarded fill (`ERG_SigUSD_FillGuard`) | 21,586 | 3,584 |
| Pull with 1 pool (SigUSD / ERG) | 21,595 / 20,723 | |
| Pay into a new pool (lifecycle) | 20,980 | 3,856 |
| Collect, key home, 3 pools (SigUSD) / 2 pools (SigUSD / ERG) | 20,699 / 18,171 / 17,571 | |
| Order filled by a wallet (spec; SigUSD / ERG) | 20,322 / 19,829 | 3,091 / 3,001 |
| Absorb, 1 pool (SigUSD / ERG) | 19,097 to 19,254 / 18,450 | |
| Partial / final claim after a pull (worst seen) | 19,285 / 18,494 | |
| Record breach (lifecycle) | 18,977 | 3,224 |
| Collect, key home, 1 pool (lifecycle) | 18,278 | 535 |
| Liquidation (lifecycle) | 17,857 | 740 |
| Pull with no pool input, vault already holding coupons (SigUSD / ERG, worst seen) | 16,773 / 16,161 | 1,957 (lifecycle) |
| Claim the settlement, 3 units burned (lifecycle) | 14,994 to 15,414 | up to 322 |
| Share mint (lifecycle) | 13,528 | 2,001 |

Tree sizes, in bytes: FI bond 2,263 (ERG) / 2,295 (SigUSD), against ZC's 1,529 / 1,561; FI order
1,678 / 1,710 (ZC 1,149 / 1,181); FI lend offer 2,463 / 2,495 (ZC 2,305 / 2,337); FI share vault
1,566 (ERG) / 1,598 (SigUSD) (ZC 1,233); FI mint 693 (ZC 627); coupon pool 953; covenant 413;
liquidation 87; fill guard 465; collateral policy 644 (ERG) / 649 (SigUSD).

Box sizes, in bytes: a realistic bond 2,541 (ERG) / 2,597 (SigUSD); an order 1,905 / 1,961; a lend
offer 2,611 / 2,688 and its continuation 2,643 / 2,720; a fresh share vault 1,751, the widest
holding vault 1,797, a pulled vault (repaid SigUSD bond, coupons merged) 1,754. With R6 at 64 Longs
of the widest values a bond box fits 24 collateral tokens (4,066 bytes; 25 tokens make 4,107, over
the box size limit the suite checks). With realistic terms a bond box holds at most 36 collateral token ids beside SigUSD, and a
pull fits a settlement of up to 57.

Compiled hashes and pinned trees are in [FI_STANDARD_REFERENCE.md](./FI_STANDARD_REFERENCE.md),
generated from the registry.

## Differences from the ZC Standard

| Area | ZC Standard | FI Standard |
|---|---|---|
| Interest | Zero coupon: the repayment only | Coupons on a schedule, plus the repayment |
| Bond R9 | 3 Longs | 7 Longs; R6 15 to 64 Longs |
| Default | Liquidation rule decides (maturity, or an oracle ratio) | Maturity, a missed coupon, or a breach past its deadline; a low ratio alone never liquidates |
| Liquidation expression | Any the order names | Pinned: the order fills only with `CONST_LIQUIDATION_HASH` |
| Extinguish | Borrower and unit holder burn all 3 units | No such path |
| Priced orders | `PricedOrder` and pricing expressions | None; the offer has no priced-order hash |
| Shares | Plain, Selective and Dutch | Plain fractional only, with coupons; no auction pair |
| What a lend offer buys | New bonds, units, Selective or Dutch shares | New bonds and whole units only, never shares |
| Yield test | On the repayment | On the repayment only; coupons are not counted |
| Offer bounds | Maturity window | Maturity window plus R7 bounds on the coupon schedule |
| Secondary delivery | Must carry an empty R4 | Not required to carry an empty R4 |
| Share vault's pull | Pins `CONST_VAULT_HASH` | Recognises the bond vault as the one other input holding X at `tokens(0)`, with every unit burned and a `Byte` R5; pins no vault hash; waits 720 blocks from the settlement's creation height |
| Recollateralize clock | The box's creation height | R9(6), which only Recollateralize moves |
| Bond Refresh bounty | Up to 0.01 ERG | Nothing before maturity; up to 0.01 ERG from maturity on; shut in the quiet zones unless liquidatable |
| Settlement stamp | Not checked | At `HEIGHT - 15` or later, with no R6 |
| Life | No cap | At most 788,400 blocks from the start |
| Fee floors | 0.002 ERG; fee reserve 0 | 0.1 ERG for the expiry fee, the fee reserve, the offer's batcher fee and the pull fee; mint fee 0.002 ERG |

## Tradeoffs

Each entry: what the contracts do, what it buys, and what it costs.

**1. Coupons live in separate pool boxes.** A Pay moves the coupon out of the bond into a box at the
pool script naming the asset, and the unit holder collects from that box. Collecting never spends
the bond, so a holder taking coupons never voids a pending repayment, cure or liquidation, and the
bond carries no running coupon balance. The cost is that pools are neither authenticated nor
enumerable on-chain (see the table under "Verifying an FI bond asset"). Finding every pool is an
off-chain job, and the batcher who burns or pulls has only the cut as its incentive to include them
all.

**2. A paid coupon follows the unit, unpriced.** Neither the offer's yield test nor a sale order's
fixed price sees pools; whoever holds the unit when a pool is collected takes it. While the unit
sits in a sale order, the sale order is the unit's home: a collect must leave an output at the
sale-order script holding the unit and the coupons, which an expiry refund does not do. A buyer can
do it in the purchase itself by re-listing the unit to themselves, and the seller can by cancelling.
A lend offer's purchase delivers the unit to its owner's script, so it cannot carry pools; the owner
collects afterwards. So a seller should collect before listing.

**3. The yield test ignores coupons.** The offer's test (see "The exchange") counts the repayment
alone. A bond whose interest is paid only as coupons (principal equal to repayment) passes only at a
required yield of 0, and only on a token offer, since an ERG offer adds its batcher fee to the
price. Any offer that demands a positive yield buys an FI bond only below its repayment: FI bonds
meant for offers are issued at a discount, and the coupons are on top of the yield the offer
measures. In exchange the test is the ZC test, exact and cheap, with no coupon-schedule arithmetic
in the offer.

**4. Quiet zones and optional top-up, against one pool that every Pay updates.** A Pay may always
create a fresh pool, and may merge existing pools only outside the coupon quiet zone, so in the last
blocks before a miss no Refresh, Record breach or collect can void the borrower's Pay. A single pool
that every Pay had to spend would let the unit holder void each pending Pay by collecting. The cost
is several pools per bond: collect cost grows with the square of the pools in one transaction (each
pool's script reads every input), and every burn or pull must find them all.

**5. A default is final.** From the block the bond is liquidatable, Pay, Cure, Recollateralize and
Repayment are refused; only Liquidation and Refresh remain. A coupon one block late cannot be paid,
and a breach that reaches its deadline cannot be cured or repaid around. This keeps any borrower move
from undoing a valid liquidation, and gives the liquidator a fixed block from which the bond stays
liquidatable. The cost falls on the borrower, who must act inside the grace or the cure window.

**6. A paid coupon never returns to the borrower.** No path lets the borrower or anyone but the unit
holder take a pool. A pool whose collector is gone (left out of a 3-unit burn or of a pull) stays at
the pool script, spendable only by a refresh that re-creates it unchanged.

**7. The covenant is tested only at checkpoints, by whoever records the breach.** Record breach is
open only in `[due(k), due(k) + grace]` below `maturity - 720`, outside the quiet zone, with no
breach open, and only if someone sends it; the recorder is paid up to 0.5 ERG from the borrower's
collateral. Between checkpoints the collateral may fall anywhere without consequence, and a breach
nobody records never happens. The offer's R7(2) bounds the gap between tests, not the fall within
one. With no fresh oracle box during a cure window the breach cannot be cured, even for a bond whose
cover does not depend on the price. The schedule makes the covenant's timing predictable to both
sides and needs no keeper watching the price continuously; the bounty is the reason anyone records.

**8. Pinned liquidation and compiled-in covenant, against per-loan expressions.** Every FI bond
carries `FI_Standard_Liquidation` and the one covenant compiled into its tree. A lender, an offer and
a reader know the rules from the bond's script alone, and the bond decides eligibility itself. The
cost is that a new liquidation rule or covenant is a new generation of orders, bonds and offers (see
"Core and edge in FI"), not a new expression a resting order names; there is no price-triggered
liquidation.

**9. The life cap and storage rent.** A bond lives at most 788,400 blocks, so a box stamped near the
start (the bond, a unit box held since the fill, a share vault never absorbed, the earliest pools, a
return box built early by a third party) reaches the rent age of 1,051,200 blocks about 262,800
blocks after a full-life maturity. A box taken whole frees what it holds: a 2-unit box frees the
pools, a 1-unit box the settlement and the pools. Refreshes keep boxes ahead of that only if someone
sends them, and a bond pays no refresh bounty before maturity.

## Limits and assumptions

- The deployer compiles each contract's constants consistently; no script can check another's
  constants (see the off-chain document's checklist).
- The liquidation, covenant, fill guard and policy expressions are commitments, not proofs; the
  parties inspect them.
- The covenant, fill guard and policy value collateral at one USD oracle pool box with no second
  source or price band, trust its NFT, and value SigUSD at $1; other collateral tokens count as zero.
- An oracle pool box left unrefreshed for 1,051,200 blocks could be re-created under storage rent
  with a fresh creation height and its old price, which the expressions read as fresh.
- A bond's 0.01 ERG refresh bounty from maturity on is outside the policy's allowance.
- A unit sent to the pool script naming its own asset can never leave, and the bond's settlement can
  never be claimed.
- A contract home whose successor cannot take the coupon cannot collect it; after a 3-unit burn such
  a pool has no collector.
- At a 3-unit burn the payout is recognised only by the home's `tokens(0)`, and the home's R5(2) is
  trusted.
- The share vault cannot tell a genuine pool from a hand-made one; a hand-made pool adds only
  nanoERG and the repayment token, and any absorb voids a claim or pull built on the vault.
- The proceeds are assumed not to contain the vault's own share token.
- A lend offer never buys a bond whose origin order is 1,051,200 or more blocks old, a settled bond,
  or shares.
- A purchase is judged at the payout's whole value, so one priced below the minimum box value is
  judged at that minimum.
- A fill always leaves an offer continuation; dust in it comes back by cancel or at expiry.
- A lend offer has no refresh: left 1,051,200 blocks it can be spent under storage rent and taken
  whole if its value does not cover the fee, so its expiry should be well before that.
- A refresh relies on someone sending it within the two years before rent is due.
- A pull's successor must fit the node's box size limit.
- Lenders and borrowers evaluate collateral and their own risk before agreeing to a loan.
