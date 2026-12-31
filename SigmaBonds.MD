# SigmaBonds: the ZC Standard

The ZC Standard is SigmaFi V2's contract set for P2P zero-coupon bonds on Ergo. A borrower posts an
order with collateral; a lender fills it and receives a tradeable bond asset; the bond is repaid or
liquidated into a vault, and whoever holds the asset claims the vault. Around that core sit
fractional shares with a Selective or Dutch auction for liquidated collateral, asks for selling bonds
and shares at a fixed price or a moving yield, a lot auction for selling collateral paid in kind,
a lend offer that buys on a yield curve, window orders whose lender picks the maturity, custody wraps
for capability tokens, and a paid refresh that keeps long-held boxes ahead of storage rent.

Status: the set is **not released**. Outside reviews are done, and its pins are frozen once the live tests have passed on them. Test loans have run on mainnet
(see "Limits and assumptions"). Every contract has offline specs (see [TESTING.md](./TESTING.md)),
and its compiled trees are pinned in [docs/ZC_STANDARD_REFERENCE.md](./docs/ZC_STANDARD_REFERENCE.md).
The CLI builds every contract from those pinned trees: the bond lifecycle (orders, fills, repayment
also from collateral, recollateralization, liquidation, expiry refunds, claims), fractional and Dutch
auction shares, both asks and the lend offer, window orders, wraps, refreshes, and a `batch` scan that
lists, and with `--run` performs, every mint, pull, refund, liquidation, refresh and offer match that
pays its runner. It follows the off-chain rules below. The CLI's `--old` commands still serve the
first-generation contracts in `contracts/old/`, described in [docs/SIGMABONDS_OLD.md](./docs/SIGMABONDS_OLD.md).

Each contract's header comment is its authoritative schema: registers, context variables and every
condition. This document explains how the pieces fit together.

## Layout

All paths are under `contracts/bonds/`. Names drop the `ZC_Standard_` prefix.

| Folder | Contract | Role |
|---|---|---|
| `core/` | `Bond` | The live bond: holds the collateral, repays or liquidates into the vault |
| `core/` | `BondVault` | Holds a settlement; the asset holder claims it |
| `P2P/` | `Order`, `PricedOrder` | A borrower's request for a loan; the fill mints the bond asset |
| `P2P/` | `SaleOrder` | A fixed-price ask for any token |
| `P2P/` | `PricedAsk` | An ask priced by an expression the seller picks |
| `P2P/` | `LendOffer` | A lender's yield-curve bid: fills orders and buys from asks |
| `P2P/` | `LotAuction` | A Dutch-priced ask for a whole basket of tokens and ERG |
| `lender-scripts/` | `FractionalMint`, `FractionalVault` | Turn one bond unit into N fungible shares, paid in kind |
| `lender-scripts/` | `DutchAuctionMint`, `DutchAuctionVault` | The same, with a Selective or Dutch auction of liquidated collateral; the only shares lend offers buy |
| `wrappers/` | `WrapMint`, `WrapVault` | Custody for a capability token (a LithosDex position's owner NFT): released only by burning its receipt |
| `liquidations/` | `AuctionLiquidation` | Liquidation rule: from maturity, put the collateral on sale, for the lender up to the debt and for the borrower beyond it |
| `liquidations/` | `ERG_SigUSD_Liquidation` | Liquidation rule: the same sale, from maturity or earlier below an oracle collateral ratio. The oracle decides only when |
| `liquidations/` | `VaultSale` | The sale both rules start: the lender's vault sells the collateral in parts, at a falling price, until 110% of the repayment is raised |
| `policies/` | `ERG_SigUSD_CollateralPolicy` | The lend offer's risk rule |
| `series/` | `ZC_Series_UnitClaim` | The lend offer's rule for units of a series pool ([the pools' guide](docs/ZC_SERIES_POOLS.md)) |
| `policies/` | `YieldAsk_Pricing` | A priced ask's two-point simple block-yield rule |
| `policies/` | `YieldOrder_Pricing` | A priced order's two-point principal rule |
| `policies/` | `CurveOrder_Pricing` | A window order's principal rule: the borrower's yield curve at the maturity the lender picks |
| `policies/` | `ERG_SigUSD_GuardedYield_Pricing` | Yield pricing with a sale collateral guard |
| `policies/` | `ERG_SigUSD_FillGuard` | The borrower's guard: an order fills only at a minimum collateral ratio |

Expressions in `liquidations/` and `policies/` are not box scripts. A host box (the bond, the
offer, the ask) commits to an expression's hash in a register, and a spender supplies the
serialized expression as a context variable, which the host runs with `executeFromVar`. New rules
are new expressions; the host contracts do not change.

## Design principles

**Core and edge.** The bond and its vault are the core: every contract that verifies a bond pins
their script hashes, so changing them starts a new generation of bonds that existing contracts
cannot read. Everything else is edge. Orders, offers, asks and mints hold funds only while open, and
they meet through conventions rather than each other's script hashes, so new ones can be added
without migrating anything.

**The 3-unit rule.** A fill mints exactly 3 units of the bond asset: 2 locked in the bond and 1
circulating. The 2 units never split. They move from the bond to the vault at settlement and are
burned when the holder claims the vault—or directly on the bond's **extinguish** path, when the
borrower and the circulating unit's holder burn all 3 units together. The holder of the circulating
unit can never assemble 2. So for a genuine asset X, *the box holding 2 units of X is the bond's
state box*: the live bond before settlement, the vault after. That is one lookup by token id
off-chain and one data-input check on-chain, with no ancestry walk. Because a live bond can also
burn all 3 units on extinguish, **burning all 3 units no longer proves `BondVault` was spent**: any
contract holding `(X, 1)` with a permissionless pull or sweep path (such as `FractionalVault`,
`DutchAuctionVault`, or the loan slot of a [series pool](./docs/ZC_SERIES_POOLS.md)) must explicitly pin `CONST_VAULT_HASH`.

**One asset per loan.** A standard loan is lent and repaid in the same single asset, the bond's
repayment asset. Every bond therefore has its principal P and repayment R in one unit, so simple
yield to maturity is defined for every bond, and readers need no asset filter.

**Constants for markets, registers for terms.** The SigmaFi API is the Ergo indexed node, which
looks boxes up by ErgoTree, template hash and token id but not by register. The repayment asset is
compiled in as a constant, so each market (ERG, SigUSD, RSN, ...) has one address, and every market of
a contract shares one template hash. Per-loan terms are registers, so all orders of a market share
that one address and other contracts can read the terms. Comparisons against the asset constant
use a runtime value (`CONST == SELF.id.slice(0, 0)`), because a constant-only test is folded at
compile time and would split the template.

**Nobody is assumed online.** After posting, a user is never needed again. Every step a third
party can run (a mint, a pull, a liquidation, a refund) carries a fee the user committed up front,
with a 0.002 ERG minimum where the contract sets one. Every box that waits on a user also has an
exit a batcher can run without the user's signature (see "Exits").

**Consent is a young co-spend.** Contracts name a borrower, owner or seller by the hash of their script, and take
another input at that script as their consent: to cancel, extinguish, recollateralize or repay from collateral. The
input must be under 1,051,200 blocks old, about four years. From that age the node may let anyone spend a box for
storage rent without running its script, so its presence would prove nothing. Two things follow. An owner whose boxes
are all older sends themselves a new one first. And a script that strangers can spend from gives those strangers the
owner's rights, so a contract that acts as an owner must control who can spend its boxes.

**One output settles one debt.** Several boxes can be spent in one transaction, and every script sees the same outputs.
So each payout, refund, collateral return and settlement carries the id of the box it settles, and so does each
continuation of an ask or an offer. Without the tag, one payment could satisfy two boxes that are owed the same.

**Exact arithmetic, rounded one way.** Yield, cover and auction tests multiply both sides out in `BigInt` instead of
dividing, so each boundary is exact to one raw unit. Where a contract must round, a price rounds up and a pro rata
claim rounds down, so neither can be split into small pieces to gain from it. A falling price is safe to act on late:
a purchase built at one height stays valid until the sale closes.

## The bond's life

### Order

The borrower funds an `Order` box with the collateral (nanoERG and any tokens) plus an expiry fee.

| Register | Contents |
|---|---|
| R4 `Coll[Long]` | Borrower terms, 7 to 64 values: 0 repayment, 1 principal nanoERG, 2 repayment ERG floor, 3 maturity height (mode 0) or duration of at least 30 blocks (mode 1), 4 order expiry height, 5 expiry fee (at least 0.002 ERG), 6 maturity mode, 7 and up a payload read only by the liquidation rule |
| R5 `Coll[(Coll[Byte], Long)]` | Principal tokens |
| R6 `Coll[Byte]` | Hash of the borrower's script |
| R7 `Coll[Byte]` | Hash of the serialized liquidation expression |
| R8 `Coll[Byte]`, optional | Hash of a serialized fill guard expression; not copied to the bond (see "Fill and sale guards") |

Constants: `CONST_BOND_HASH` (the bond for this market) and `CONST_REPAYMENT_TOKEN` (empty for ERG).

The one-asset rule, checked on a fill: an ERG order has no principal tokens, a principal above 0,
and a floor no higher than the repayment. A token order has exactly one principal token, the
repayment token, with a positive amount, and at most 1000000 nanoERG in both R4(1) and R4(2).

**Fill.** The order must be `INPUTS(0)`, so the bond asset's id is the order's box id. No context
variables, except var 1 carrying the fill guard when R8 names one; the guard then runs too. Exactly 3
units are minted.

| Output | Contents |
|---|---|
| `OUTPUTS(0)` | The circulating unit, to any script the lender chooses: a wallet, a lend offer's owner, or a mint request. Its R4 to R6 are the asset's EIP-4 name, description and decimals ("0") |
| `OUTPUTS(1)` | The bond: `(asset, 2)` then the order's tokens; value = collateral plus the lender's liquidation fee reserve |
| `OUTPUTS(2)` | The principal plus the unused expiry fee, to the borrower, tagged R4 = the order's box id |

**The borrower's script may be no longer than the bond's own**: 1,545 bytes for an ERG loan and 1,577 for a token loan, on
`PricedOrder` too. A normal wallet's is 36. When collateral covers the debt after a default, returning the rest to that script
is the only settlement, and it must fit in one 4,096-byte box. Everything a bond can hold fits beside a script of that length.
A longer one could lock the loan for good, so no fill accepts it; the borrower can still cancel or be refunded.

The expiry fee must leave at least 0.001 ERG of collateral, and a fill must land before the expiry
height. The bond records the start height, which must lie within 8 blocks of the fill's `HEIGHT` (a
script cannot pin `HEIGHT` exactly), and the maturity: the fixed height in mode 0, or start plus
duration in mode 1. Maturity must leave at least one full block to repay. The bond box's creation height
must equal the start height, because the bond counts its recollateralize wait from it; a lender cannot
stamp a later one to lock the borrower out.

**Cancel and expire.** The borrower cancels at any height by co-spending a box under their script, even
when the order's terms are malformed and it could never fill. From the expiry height on, anyone may return
the order, tagged with its id, to the borrower and keep the expiry fee.

### Priced order

`PricedOrder` is an additional issuer, with the same collateral, lifecycle, three-unit mint and
output positions as `Order`. Repayment and all non-price terms remain fixed. Its expression prices
**principal only**; the bond records the actual payment, excluding the returned expiry fee.
An ERG payment minus that fee equals bond R6(1), and its tokens equal bond R7 exactly.
For a token loan only the principal token amount may change; the nanoERG beside it stays fixed.

R4-R7 follow `Order`, except principal amounts are floors. R8 is a
`Coll[Coll[Byte]]` of exactly `(pricing expression hash, fill guard hash or empty bytes)`.
R9 is a `Coll[Long]` payload of at most 64 values. Fill context var 2 supplies mandatory pricing,
var 1 the optional collateral guard. They run separately with the order as `SELF`.
Pricing cannot change repayment, collateral, maturity rules, borrower, liquidation expression or fees.
Cancel and expiry need neither expression, even if pricing data are malformed.

`YieldOrder_Pricing` uses R9 `(start height, start yield, end height, end yield)`, yields in bps per
262800 blocks. The yield moves in a straight line between the two heights and holds outside them, so
an order can rise or fall without updates. It calculates principal from the fixed repayment and
remaining blocks, exactly, and supports fixed and on-close maturity. The original principal floor
always applies. See [pricing rules and examples](docs/ZC_STANDARD_PRICING.md).

**Window orders** (maturity mode 2) let the lender pick the maturity: any duration from R4(3), at
least 30 blocks, to R9(0) after the fill's start. The shell enforces the window; the bond records the
maturity chosen in R9(2), like any other. `CurveOrder_Pricing` prices them: R9 is
`(maximum duration, maximum yield, then up to 20 (yield bps, blocks left) points)`, the lend offer's
curve read the other way round, a ceiling rather than a floor. Repayment stays fixed, so a longer
maturity pays the borrower less principal now; the principal floor still guarantees a minimum.
`YieldOrder_Pricing` refuses mode 2, since the shell would read its start height as the maximum. One
order, and one pot of collateral, then meets lend offers at many maturities instead of one. Nothing on
chain says which maturity a batcher picks; zcs1 does (see the off-chain rules below).

### Bond

| Register | Contents |
|---|---|
| R4 | Originating order id, which is also the asset id |
| R5 | Borrower script hash |
| R6 | Borrower terms; copied exactly from `Order`, or with actual principal resolved by `PricedOrder` |
| R7 | Principal tokens |
| R8 | Liquidation expression hash |
| R9 `Coll[Long]` | Lender values: (liquidation fee reserve, start height, maturity height) |

Constants: `CONST_VAULT_HASH` and `CONST_REPAYMENT_TOKEN`. The bond has five paths, chosen by
context variables:

1. **Repayment** (variables 1 and 2), anyone, before maturity. The settlement pays the vault with
   the bond's `(asset, 2)` first, tagged R4 = bond id and R5 = `0` (repaid), holding the repayment
   plus the lender's reserve back. The collateral returns to the borrower, tagged with the bond id:
   in full, unless the borrower co-spends. With a borrower co-spend the return may hold up to the
   repayment less of the repayment asset (nanoERG for an ERG bond, the token for a token bond), so
   the borrower **repays from collateral** and brings only the shortfall. The vault is paid the
   same either way, and every other collateral token returns exactly. Without this, a borrower
   whose spare funds sit in the bond would have to find the repayment elsewhere or see it
   sold after maturity.
2. **Liquidation** (variables 0 and 1), anyone. Variable 0 is the expression R8 names, and it
   decides eligibility and what the vault receives. The bond still pins the vault script, the
   reserve at `tokens(0)`, the R4 tag and R5 = `1` (liquidated). The lender's reserve pays whoever
   runs it.
3. **Recollateralize** (variable 3), the borrower only, before maturity. Same script, registers
   and tokens, nothing lower, and more of something: ERG, a held token, or, for a token bond that
   holds none, its repayment token appended last. No other new token, since a token nobody prices
   adds nothing. An open path would let anyone respend the bond and void pending repayments.
   **At most once per 60 blocks**, counted from the box's creation height: the order sets the
   first bond's to its start height, and each successor must stamp one within 15 blocks of
   inclusion. Moves therefore land at least 45 blocks apart, and a bond maturing within 60 blocks
   of its start can never be recollateralized. The wait is what stops a borrower dodging a
   liquidation: moving the bond voids the liquidator's transaction, but the liquidator rebuilds
   against the new box, which the borrower cannot move again in time. (It replaced a 1% growth
   floor, which was cheap to meet whenever one collateral holding was small.)
4. **Refresh** (variable 9), anyone, once the box is more than 525,600 blocks old. See "Storage
   rent and refresh" below. A bond's refresh stamps its successor 60 to 999 blocks back, so the
   borrower may recollateralize at once, and is not allowed in the 720 blocks before maturity, where
   voiding a pending repayment could push the borrower into liquidation.
5. **Extinguish** (variables 0, 1, 3 and 9 all absent), the borrower and the circulating unit's
   holder, at any height (before or after maturity). Requires a borrower-script co-spend,
   `tokens(0) == (R4, 2)`, more than 2 units of the bond asset in `INPUTS`, and 0 units in `OUTPUTS`
   (all 3 units burned). Outputs are unconstrained, releasing the collateral and lender fee reserve
   directly without passing full repayment through `BondVault`. This lets a borrower who acquires
   their own bond unit (e.g. at a discount on a `SaleOrder` or `LotAuction`, via an OTC workout, or
   after un-fractionalizing shares) close the debt and unlock collateral without sourcing face-value
   repayment cash—and even fund a `SaleOrder`/OTC buyback by swapping part of the unlocked
   collateral or atomically unwrap a `WrapVault` receipt in the same transaction. (See "Extension
   and composition rules for Extinguish" below for important constraints on future vaults, contract
   borrowers, `PricedAsk` single-tx buybacks, and settlement-receipt derivatives.)

### Vault and claim

`BondVault` holds `(asset, 2)` and the settlement. The holder claims by spending the vault with their
circulating unit and burning all 3 units; the outputs are theirs to choose. One transaction can sweep
many vaults, each by its own unit, and a contract (such as a fractional vault) can direct a claim into
itself. Anything a settlement pays above what is owed is the holder's too. Anyone may refresh a vault
more than two years old (variable 9); its R4 keeps naming the bond box that settled.

**After a default the vault may sell first.** The liquidation expression decides, through the vault's R6:

| R6 | The vault |
|---|---|
| Absent | **Plain.** Claimed at any time, as above. Every repayment is plain, whatever its R6 says: the vault reads R6 only when R5 = `1` |
| The hash of a sale rule | **Selling.** The rule, run from variable 8, decides what may be bought, at what price, and when the holder may claim |

The vault holds no auction of its own, so another expression can name another rule and no other contract changes. What it checks itself:

- **A purchase** (variable 0 names the next vault) keeps the script, R4, R5 and the 2 reserved units, and stamps the next vault within 15 blocks. The next vault
  keeps R6, or drops it and is plain from then on. A bad rule can lose the collateral, never the proof of who is owed.
- **A claim** burns the 3 units as always, and needs the rule's consent while the vault sells.
- **Last resort:** a selling vault that has not moved for 21,600 blocks (30 days) is claimed without the rule.
- **A refresh** of a selling vault makes it plain, since its last resort has long been open by then.

### Liquidation rules

| Expression | Fires |
|---|---|
| `AuctionLiquidation` | From maturity |
| `ERG_SigUSD_Liquidation` | Before maturity when collateral is strictly below the borrower's ratio R6(7) on a USD oracle no older than R6(8) blocks; from maturity |

**The debt** is the repayment and a 10% charge, rounded up. A lender is owed that after a default, and the borrower keeps
what is over it. Whoever sends the liquidation keeps the lender's fee reserve, and needs no buyer. Both rules read the loan's currency from the bond's R7,
so one expression, and one hash, serves every market. Their one constant is the hash of the sale rule. The first of these applies:

| Collateral | What happens |
|---|---|
| Holds the debt in the loan's own currency | Split at once: the debt to a plain vault, the rest to the borrower in one output tagged R4 = bond id (variable 2 names it) |
| Holds only currency, and too little | All of it to a plain vault |
| Anything else | All of it to a vault that sells it by `ZC_Standard_VaultSale` |

**The oracle only decides when** a loan may be sold early. No amount and no price comes from it: a lender paid in collateral at SigUSD = $1 lost
whenever SigUSD traded higher, and a borrower could bring that about.

**The start price** is in basis points of the repayment, and written into the vault with the start height:

| Sale | Start |
|---|---|
| From maturity | 300%. A borrower may choose up to 600%, with one more value after the rule's other terms: R6(7) for `AuctionLiquidation`, R6(10) for the oracle rule. Any other value is held to that range, so none can stop a liquidation |
| Under the ratio | 1.2 times the loan's ratio, at most 600%. At least 300% when the collateral holds a token the oracle cannot price |

**`ZC_Standard_VaultSale`.** The price of the whole lot halves every 60 blocks, in a straight line inside each, down to the debt and no lower. `t` blocks after the start,
with `k = t / 60` and `r = t % 60`:

> `price = repayment × start / 2^k × (120 - r) / 120`

| Start | At 110% after |
|---:|---:|
| 156% (a ratio of 130%) | 36 blocks, 1.2 hours |
| 180% (a ratio of 150%) | 47 blocks, 1.6 hours |
| 300% | 92 blocks, 3.1 hours |
| 600% | 152 blocks, 5.1 hours |

- **Parts.** The vault counts what is left in billionths of the original lot (R7(3)). A buyer names what is left after them (variable 3), pays that share of the price
  rounded up, and may take the same share of each thing. At least 0.01% at a time, unless it is all that is left or ends the sale.
- **Rounded for the vault.** `amount × left after / left before` stays, rounded up. So an NFT leaves only with everything that is left. A buyer may leave anything behind.
- **The loan's own currency** in the collateral is not for sale. It counts as raised and comes off the price.
- **The end.** The purchase that brings the vault to the debt must end the sale: the vault is plain and holds the debt, and the borrower's output, tagged with the
  **vault's** box id (variable 2), gets everything else. A buyer may pay the rest of the debt and take nothing, which is how a borrower buys everything back for 110%.
- **Collecting early.** From the block where the price is the debt, the holder may claim the vault as it is, with variable 8. The sale stays open until they do.

Registers of a selling vault: R7 `Coll[Long]` (repayment, start in bps, start height, left, own currency at the start), R8 the borrower's script hash and then the loan's token id.
[`sale-prices.tsv`](src/main/resources/zc-standard/sale-prices.tsv) lists prices every client can be checked against.

What the lender still risks:

- **Nobody pays 110%.** The lender then has what was raised and the collateral that is left, which may be worth less than the repayment. A SigUSD loan with a low
  ratio is the usual case, when SigUSD trades far above $1.
- **A large reserve.** The reserve goes to whoever liquidates, so it comes off the 10% charge.

What the borrower risks: the rules do not know what the collateral is worth. Collateral worth more than the start price sells too cheaply, and one buyer may
take all of it at once. If others buy most of a lot first, an NFT goes with a small remainder.

The collateral policy refuses a reserve worth over 5% of the repayment, a loan below its own ratio, over 30 collateral tokens, which a
share vault might not have room to pull, and collateral that lists one token twice: Ergo allows it, but the SDK
that wallets and batchers build with cannot sign for such a box, so nobody would liquidate the loan. An order itself does not
refuse these, so whoever fills one by hand must check.

Both parties must inspect the expression: its hash is a commitment, not a proof that it is fair.

**Writing another liquidation expression.** The bond checks only that the output named by variable 1 is at the vault's script, holds the
2 reserved units first, and carries the R4 tag and R5 = `1`. Everything else is the expression's to enforce:

- **R6 of the vault. Always check it:** absent for a plain vault, else exactly your own sale rule's hash and its registers. **An expression that says nothing about R6 lets whoever
  sends the liquidation name a rule of their own and take the collateral for nothing.** `ZcStandardLiquidationSpec` tries every expression in the folder for this.
- **The vault's creation height,** within a few blocks of `HEIGHT`. The last resort counts from it.
- **What the vault receives.** The bond counts no collateral. A rule that does not check it lets whoever liquidates keep
  the rest.
- **Other outputs.** Tag each with the bond's id, and require its index to differ from the vault's.
- **A way through.** A bond that never settles locks both sides out, so no term a borrower writes may block every path.
  Hold a bad value to a valid range rather than reject it. Nor may an output be too large to make: the orders limit the
  borrower's script for that reason.
- **No foreign tokens in the vault, and no repeated ones.** Share vaults treat every token there as collateral, so a stray
  one can open an auction. A box may also list one token many times, which can make it too large to pull. Allow one entry.
- **Variables.** The standard rules use variable 2 for the borrower's output. Variable 9 always selects a refresh, and 64
  to 127 are reserved for off-chain data.

## Verifying a bond asset

A token X is a genuine standard bond if two things hold:

1. **Origin.** The box whose id is X was spent as an accepted `Order` or `PricedOrder`. Off-chain, fetch the box by id
   from the indexed node and compare its script. On-chain, a contract takes the serialized box as a
   context variable and checks `blake2b256(bytes) == X` and that `Global.deserializeTo[Box](bytes)`
   carries the order script. The box must also have been spent under 1,051,200 blocks after its creation
   height, since an older one may have been taken for storage rent without its script running. A contract
   cannot see when it was spent, so it requires the order to be under that age now. Because that box minted X
   under the order's rules, the supply is 3 with 2 locked.
2. **State.** The box holding 2 units of X is the state box. Under the bond script it is live, and
   its registers are the terms; under the vault script it has settled.

A hand-made box under the bond script proves nothing by itself: always check the origin.

Shares are verified one link further out. A share token Y is genuine if the box whose id is Y was
spent under a standard mint script. That box held the bond unit X, and its R8 gives the share count
N (and, for the Dutch mint, the auction terms). Then X is verified as above. The mints do not check that X is
genuine, so a share proves nothing until X does. A share request is never older than the order behind its
bond, because no output may be stamped below its inputs' creation heights, so checking the order's age covers both.
A buyer of Dutch or Selective shares also reads the auction terms: a low floor can sell the collateral cheaply, and a
long expiry holds back claims on an unsold lot.

## Fractional shares

`FractionalMint` is a request box holding one bond unit. It commits to everything a mint needs in
R7 to R9: the owner script hash, `(N, pull fee, mint fee)`, and the share token's EIP-4 metadata.
Any batcher runs the mint for the mint fee, with the request as `INPUTS(0)`, so the share id is the
request's box id. A fill can deliver its unit straight into a request, but the shares need a second
transaction: one transaction mints one token id, and the fill used it for the bond.

The mint creates 2N+1 shares: N to the owner, and N+1 locked in a `FractionalVault` with the bond
unit. As with the bond, the box holding N+1 shares is the shares' state box.

The request pays for the share output (0.001 ERG), the vault (0.001 ERG plus the pull fee) and the mint fee. The vault
must receive at least the request's value less the mint fee and 0.001 ERG, so anything funded above those amounts
lands there as a refresh reserve and the minter cannot send it elsewhere. The Dutch pair and wraps follow the same rule.

`FractionalVault` pins `CONST_VAULT_HASH` (one shared constant across all markets, keeping one
universal vault address). Paths:

- **Pull** (anyone, for the pull fee): spends the settled bond vault (verified under
  `CONST_VAULT_HASH`) with this vault, burns all 3 bond units, and takes the settlement in.
- **Partial claim**: burn u shares and take `floor(balance * u / outstanding)` of the nanoERG and of
  each token. Small claims can round an asset to zero; the dust stays for later claimants. Whoever supplies the
  shares names the payout, which is tagged with the vault's id, and claims on one vault follow each other one by one.
- **Final claim**: burn every outstanding share and the reserve, and take everything. Before the pull,
  holding all shares returns the bond unit itself.

Share count N is free and decimals are display only. The off-chain rules set N = 100,000,000 with 6
decimals, 100 shares in all (see "Off-chain rules").

## Selective and Dutch auction shares

`DutchAuctionMint` is a fractional mint with five more terms in R8: opening and floor prices in basis
points of the bond's repayment, an auction length and an expiry in blocks from the auction's start,
and an **in-kind threshold** in raw units, at least 100. The mint reads the repayment from the live
bond as a data input. If the bond has settled while the request waited, it reads the bond from its
serialized bytes (context variable 1), proved by hashing to the settlement's R4. So a batcher can
always run the mint.

The threshold names two settings of the one contract pair:

- **Selective** (threshold 100, the CLI's default): a liquidated bond's collateral is auctioned only
  if some item holds fewer than 100 raw units, such as an NFT or a token too thin to split pro rata.
  Collateral that splits is paid in kind.
- **Dutch** (threshold `Long` max): liquidated collateral is always auctioned.

The decision is made at the pull, on what the settlement actually holds. The bond allows no new
collateral token but its repayment token (the auction's currency, which the test leaves out) and
never lowers an amount, so a borrower cannot flip a vault either way after the fill. The plain
`FractionalMint` still works, but pays any collateral in kind, so lend offers no longer buy its shares.

`DutchAuctionVault` likewise pins `CONST_VAULT_HASH` on its pull path (one universal address across
all markets) and pays out exactly as the fractional vault when the bond was repaid. When it was
liquidated, the pull opens an auction that sells the collateral for the bond's repayment asset:

- The **price** of the whole lot starts at what the vault's currency is short of the opening, and halves every R7(3) blocks until it reaches its share of the
  floor: `missing × floor / opening`. So currency already in the vault counts, and what is left never gets cheap because much was raised before.
- It sells **in parts**, as the loan's own sale does: any share of 0.01% or more for that share of the price, rounded for the holders, an NFT only with everything left. The pull adds what
  is left (R7(7)) and the currency held at the start (R7(8)).
- An auction opens only if some lot item is under the threshold. Otherwise holders take the
  collateral in kind.
- If the vault holds less currency than the floor target, it is the floor auction (state 1). The lot
  stays on sale at the floor until the **expiry**. Partial claims wait for the
  expiry; a claim after that takes the unsold collateral in kind and closes the auction. Until that first
  claim the lot can still be bought at the floor. The puller records the start within 8 blocks of `HEIGHT`,
  so an auction can open up to 8 blocks into its fall.
- If the vault already holds the floor target, it is the **excess auction** (state 4). Only the thin
  items are sold: the lot tokens under the threshold, and for a token currency the nanoERG if that is
  under it too. They are surplus that pro rata claims would round away, leaving them all to the last
  claimant: an NFT, a wrapped LithosDex receipt. Every other item stays in the vault and splits pro
  rata, so one thin item (a dust token a borrower put in the collateral, say) cannot put the rest of
  the collateral up at a falling price. With the Dutch threshold every item is thin, so the whole lot
  is sold. They go to one buyer, together. Nothing values them, so the price is not measured against the currency held: it
  halves from `opening × repayment`, with no floor, until the expiry. Then claims open and take everything in kind. An opening of 0 opens no auction.
- Which auction opens is fixed at the pull and recorded in R6, so nothing later (a refresh's bounty
  out of an ERG currency) can move an auction from one case to the other. The final claim works in
  every state.

The guarantee to holders: after a liquidation the vault holds at least `floor × repayment` in the
repayment asset, unless every collateral item splits pro rata (Selective), or a floor auction reaches
its expiry with no buyer. A thin item now goes in kind only when nobody pays anything for it in an
excess auction, or a floor auction expires unsold; both are unavoidable without a price reference,
and the floor is the lenders' own reserve, which offers rely on.

Two operational notes on `DutchAuctionVault`:
- **Settlements in the currency alone:** a sale or a split usually leaves the lender only currency. No auction opens
  then, and holders claim at once. In a token market the settlement's box also holds ERG. Up to 0.01 ERG of it is paid
  pro rata; more is a lot like any other. Both standard rules pay 110% of the repayment, so a floor above that is
  never reached this way, and a lend offer should not ask for one.
- **A vault still on sale** can be pulled from the block where its price is at 110%, with the sale rule in the vault's own variable 8.
- **Collateral token count vs. 4 KB box limit:** `DutchAuctionVault`'s ErgoTree is 2,416 bytes. Pulled with 30 tokens of the largest amounts it takes 3,833
  bytes of the 4,096, and 3,866 once a part is sold. Both order contracts, the
  collateral policy, and `zcs1` clients cap standard bonds at 30 distinct collateral tokens so a liquidated settlement always
  fits on `PULL` and can be signed by standard SDK wallets.

The vault's state is R6: 0 repaid, 1 floor auction open, 2 sold or nothing to sell, 3 paid out in
kind, 4 excess auction open. Registers are dense, so the mint places R6 to carry R7 and R8, and pins
it to the byte 0: the vault's refresh reads it as a byte before the pull, and a register of another
type would make that read fail and leave the box to storage rent. The plain fractional mint, for the
same reason, gives its vault no R6.

## Custody wraps

`LD_Provision` (LithosDex) authorizes Claim and Resize by "the owner NFT in any input". Any ZC path
in which a third party spends a box holding that NFT (an order fill, a liquidation, a vault pull or
claim, an ask or lot refund) could therefore drain the position while the NFT moves on, passing every
ZC check. A wrap keeps such a capability token out of every transaction but its own:

- `WrapMint` is a request holding the token, an owner hash (R4), a mint fee (R5) and the receipt's
  EIP-4 (R6). Any batcher mints 3 receipt units, whose id is the request's: 1 to the owner, 2 and the
  token into a bare `WrapVault`. The vault must receive at least `SELF.value - mintFee - 1,000,000`
  (and at least `1,000,000`), guaranteeing that the owner's refresh reserve lands in `WrapVault`
  rather than being diverted to the receipt output. The request must be the transaction's **only input**,
  so nothing the token has authority over can be spent beside it; it pays the vault, the receipt and
  the miner itself. A cancel is the one spend with other inputs, so an owner script that strangers can spend from
  would expose the token while it waits here.
- `WrapVault` releases the token only when all 3 receipt units burn: the holder's and the vault's
  two. Its refresh, too, must be the only input. Nothing claims or compounds a LithosDex position's
  fees while it is wrapped (that would put the NFT in an input); they keep accruing and are claimed
  after unwrapping.
- Verifying a receipt Y is the share pattern: the request's serialized bytes hash to Y under
  `WrapMint`, so the supply is 3; the box holding 2 of Y under `WrapVault` is the state box, and its
  `tokens(1)` is the wrapped token. A collateral policy that values a LithosDex position follows it
  from there to the provision box naming it in R6 and to the pool.

The receipt, not the raw token, goes into orders, bonds and asks: their own rules keep every
collateral token in their successors and settlements, so none can be burned there, and whoever buys
or claims a receipt outright may unwrap it. The contract is generic: it serves any token whose
presence among inputs grants authority elsewhere.

## Storage rent and refresh

Ergo lets anyone take a box four years old (1,051,200 blocks) whose value does not cover its rent
(about 0.00125 ERG per byte at the launch parameter), **tokens included**. For a bond, a vault or a
wrap that would free the authority tokens: a taken bond vault frees the 2-unit reserve, and a
hand-made box under the bond script holding it would pass every state-box check.

Bonds, bond vaults, fractional, Selective and Dutch vaults, and wrap vaults therefore have a paid
refresh, matching LithosDex's T2T provisions so one refresher rule covers both: once a box is more than
525,600 blocks (about two years) old, anyone may re-create it unchanged (script, tokens, registers),
with a creation height within 1,000 blocks of inclusion, keeping up to **0.01 ERG** of its value as a
bounty. A refresh never takes a box below its own floor: a bond's fee reserve plus 0.001 ERG, a
vault's 0.001 ERG plus its pull fee while it still holds the bond unit, 0.001 ERG otherwise (or its
consensus `360 nanoERG/byte` minimum if larger). At that floor a bond, bond vault or share vault is
renewed for nothing with an external fee input; a `WrapVault` requires `INPUTS.size == 1`, so its
bounty must cover the miner fee (without a refresh reserve, it waits for its owner to unwrap). Each
extra 0.01 ERG in a box buys about two more years. A bond's successor is stamped at least 60 blocks back, and no output
may be stamped below any input (EIP-39), so every input of its refresh must be at least 60 blocks old.

Boxes need not hold a whole rent payment (1.5 to 2.5 ERG for these 1 to 2 KB boxes): whoever refreshes
first takes the bounty, so the refresh lands as soon as it opens, two years before rent is due. The
safety rests on someone refreshing within that window; the bounty, and Lithos clients' batch scans, are
the reason to. Orders, offers, asks and lots expire long before, so they have no refresh.

What a refresh does not change: the bond asset, its origin, its state box (the box holding 2 units),
the Dutch mint's settled-bond proof (the vault names the bond box that actually settled), share and
wrap state boxes, or any price. What it does change is the box id, so pending transactions against
the old box are rebuilt; the bond's two limits (stamped at least 60 blocks back, none in the 720 blocks
before maturity) keep a third party from using that against the borrower.

## The exchange

Everything a lender can buy is an **ask**, and the lend offer is the one **bid** that hits any of them.
A borrow order is already an ask: it sells a new bond for its principal.

### The ask convention

An ask is any box that sells its `tokens(0)` this way. R4 is the seller's script hash. A fill pays one
payout box at the seller's script with R4 = the ask's box id and R5 (a `Long`) = the raw units it
pays for. The payment is the payout's nanoERG for an ERG price, or its `tokens(0)` for a token price.
The ask's own script enforces this.

A buyer reads the payout, not the ask's price, and requires R5 to equal the units it received. So a
batcher cannot have an ask sell 10 units, deliver 6 and charge the buyer for all 10. An ask that sells in part
continues under the same script and terms with no less ERG, tagged with the id of the box it continues. Any new
kind of ask that keeps the convention works with existing offers.

### Sale order and priced ask

`SaleOrder` sells at a fixed price per raw unit, `ceil(units × numerator / denominator)`, with
partial fills and a minimum fill, which a purchase may go under only by taking everything left. For a token price the
buyer funds the payout box's ERG. `PricedAsk` does the same with a fixed floor price, plus a pricing
expression the seller pins in R6; a new pricing method is a new expression, not a new ask. An ask's
box ERG (`0.001 ERG` minimum plus its refund fee, `0.003 ERG` by default) survives partial fills and
is not returned separately on a **full fill**: it serves as a seller-paid closing/expiry fee (keep
the refund fee small). An ask funded with no more than 0.001 ERG pays nobody to return it after expiry, so its
tokens wait for the seller to cancel.

`YieldAsk_Pricing` prices a live bond, or u of its N shares, at a buyer's simple block yield to
maturity that moves in a straight line between two points in time. Ask R5 is `(floor numerator,
floor denominator, minimum fill, expiry, N, start height, start yield, end height, end yield)`; the
yield at HEIGHT is exactly `Y / L` with `L = end − start` and `Y = y0 × L + (y1 − y0) × (at − start)`,
`at` being HEIGHT clamped to the two heights. A fill must satisfy `paid × N × (B × L + Y × D) ≥ sold × R × B × L`,
`B = 10000 × 262800` and D the remaining blocks: exact, with no division. It stops at maturity and at
settlement, because the state box is then no longer a live bond; the units come back by a cancel or an expiry
refund, and can then claim the settlement. Yields are quoted returns
conditional on repayment, not collateral valuations or guaranteed returns.

Both asks are paid in one asset, compiled in per market. `PricedAsk` retains the former `NavAsk`
script bytes: it is a generic policy shell. NAV pricing and price margins were removed on 2026-11-16;
a margin was only a different yield, so one number now describes every quote. See
[docs/ZC_STANDARD_PRICING.md](./docs/ZC_STANDARD_PRICING.md).

### Lot auction

`LotAuction` sells everything in its box whole, to the first buyer, for one currency (compiled in per
market like the asks). For an ERG currency the lot is the tokens, and the box's nanoERG returns to the
seller with the payment; for a token currency the lot is the tokens and all the nanoERG, and the box
may not hold the currency itself. R5 is `(opening, floor, start height, end height, expiry, refund
fee)`: the price is the opening until the start, falls in a straight line to the floor at the end, and
holds there until the expiry, when anyone may refund the lot to the seller for the refund fee. The
price only falls, so a purchase priced now stays valid. Prices are absolute; a client may set them
from an oracle. It is how a holder paid collateral in kind, by a Selective vault, a Dutch auction past
its expiry or several bonds at once, gets the repayment asset back without staying online. It does
not follow the ask convention: its payout carries R4 and no R5, and a lend offer requires the payout's
R5 to state the units it receives, so no offer can be matched against a lot.

### Lend offer

`LendOffer` holds a lender's capital and buys at a **simple block yield curve** (normalized over
262800 blocks). R5 holds the offer's fixed terms and then up to 20 points of `(yield bps, blocks left
to maturity)`, blocks strictly increasing. For a bond with D blocks left the required yield is on the
straight line between the two points around D, flat beyond the first and last, and never below the
minimum yield R5(0); with no points R5(0) is the one yield. On a segment of span L the yield is
exactly `Y / L`, and the test is

```
R × 10000 × 262800 × L ≥ P × (10000 × 262800 × L + Y × D)
```

where R is the repayment, P the price and 262800 blocks one year at 2 minutes. For u of N shares,
`R × u` is compared against `P × N`. On an ERG offer, P includes the batcher fee. The curve is keyed
by blocks left, so it rolls with time: a resting offer keeps bidding the same rate per maturity.
R5(1) and R5(2) still bound which maturities are bought.

The batcher fee per fill, R5(3), is at least 0.002 ERG, the floor every standard batching fee
shares. An offer set below it never fills; its owner cancels it, or anyone refunds it after expiry.

A token offer pays its fees in ERG, so R5(11) to R5(14) commit its original capital, a total ERG budget, a minimum
fill of at least 1% of that capital, and a total batcher reward. Each fill may spend only its share of the two totals,
`floor(total × price / original capital)`, so splitting a purchase never raises what batchers earn or the ERG that
leaves. A fill whose reward would be under 0.002 ERG is refused rather than rounded up. Every fill leaves a
continuation with the same terms, which on a token offer keeps enough ERG for the expiry refund.

The offer buys from four sources, chosen by context variables:

1. **A new bond**: it fills an accepted `Order` or `PricedOrder`, funding the bond's liquidation
   fee reserve at exactly `R5(4)`. The issuing script validates the bond.
2. **An existing bond unit** from any ask: it verifies the origin from the order's serialized box
   and requires the live bond as a data input with liquidation fee reserve at least `R5(4)`. The reserve is
   what pays someone to liquidate, so this keeps an offer from being sold a bond nobody would settle.
3. **Shares** from any ask: it also requires the live bond's liquidation fee reserve to be at least
   `R5(4)`, verifies the mint request's serialized box (which must be the Dutch-pair mint: Selective
   or Dutch; plain fractional shares are not bought), and requires its auction to clear the lender's
   bounds: a floor at least R5(9) and an expiry at most R5(10). An R5(10) of 0 buys no shares.
4. **Units of a series pool** from any ask, when its lender allows them. A pool holds many loans, so no single bond stands
   behind a unit. A **unit rule** proves what all units together repay, how many there are and when the pool matures.
   The offer then buys at its own curve, term and price floor, as for shares.

R6 holds two hashes, 32 bytes each: the collateral policy, then the unit rule, or zeros to buy no units. The offer's own
id follows them in a continuation. A lender turns units off with `create-offer --no-pooled-units`.

It delivers a bond unit to the owner, or into a mint request at the script the lender names (the CLI
writes Selective or Dutch), so a batcher mints shares for an offline lender. Bought shares and
units go straight to the owner, who redeems units from the pool's maturity.

The **collateral policy** is an expression the offer pins and runs. `ERG_SigUSD_CollateralPolicy`
requires the bond to carry the oracle liquidation rule, that rule to fire at or above the lender's
floor ratio and accept the lender's oracle age, the collateral to be worth the bond's own ratio now,
the bond's fee reserve to be worth at most 5% of the repayment, and at most 30 collateral tokens. The cover and reserve
checks exist because a
default pays the lender 110% at most, and less when nobody buys. Without them a borrower could take a loan already
below its own ratio, or default for the
reserve. They also set the smallest loan an offer can fund: 20 times its reserve.

The **unit rule** does that work for units. `ZC_Series_UnitClaim` checks that the pool is genuine and runs the standard rules, and buys only
from its deposit cutoff to its maturity. It counts the pool's cash and each loan shown to be live and as well covered as a bond this offer
would buy. Any other loan counts as nothing. The pool lends on afterwards, so its own collateral floor, oracle age and reserve must be at least the offer's,
and its auction must open at exactly 110%, take 60 blocks to halve and keep a floor of 80% of the repayment for 90 blocks, then take 90 to reach nothing. It may lend on prices at most 720 blocks old, and a pool that renews must fit one more
cycle in the offer's longest term. Every slot of the pool must still be shown: a loan repaid and swept in the same block reads as
live, and could otherwise stand in for a bad one while its cash counts too. [The guide](docs/ZC_SERIES_POOLS.md#selling-units-to-lend-offers)
has the transaction.

Each offer tags its delivery (R7) and continuation (R6) with its own input id, so independent
secondary-market offers can fill in one transaction without sharing outputs (new-bond originations
still run one per transaction because minting uses `INPUTS(0)`). Best execution is not enforced: a
batcher chooses which ask it meets, and because no ask script is pinned a batcher can capture spread
via an intermediary box; an offer still never does worse than its committed yield curve. An offer never
reads the ask's price. It judges the payout's whole value, so an ERG purchase priced under a box's minimum
ERG is judged at that minimum. The mint request script in R9 is the lender's own choice and nothing checks it: a wrong
hash strands the unit.

### Fill and sale guards

Nothing else stops a trade that hands a bond's collateral surplus to the other side. A fill checks
nothing about the collateral's value, so an order left open while the price falls can be filled into
a bond that is liquidatable at once, or after a small move, which costs the borrower a 10% charge
and the loan. The bond's 60-block recollateralize wait counts from its start, so the
borrower cannot top up in time. An ask on a bond near its line has the same problem the other way:
a buyer pays at most the repayment, then liquidates for 110% of it. The
guards let the owner of the resting box set a collateral ratio under which it does not trade.

**Fill guard.** An order's optional R8 names a guard expression; a fill must pass it, run from the
order's var 1 with the order as `SELF`. `ERG_SigUSD_FillGuard` requires the new bond, `OUTPUTS(1)`,
to hold collateral worth at least R4(9) of the repayment, measured exactly as the oracle rule
measures it (net of the lender's fee reserve) at one USD oracle no older than the rule's age R4(8).
R4(9) must be at least the rule's ratio R4(7), so a guarded order never starts a bond already
liquidatable; a higher one buys the borrower room after the fill. Without R8 a fill is unchanged.
The guard binds every fill, a lend offer's included, and the order still cancels and refunds as
before.

**Sale guard.** `ERG_SigUSD_GuardedYield_Pricing` is `YieldAsk_Pricing` plus the same check on
the live bond the ask sells, against the seller's minimum R5(9) at an oracle no older than R5(10).
While the guard holds the ask still, anyone may liquidate the bond and the seller claims the vault
with the unit. A yield of 10^15 bps prices next to nothing and leaves the ask's fixed floor as the
price, so the same expression gives a guarded fixed-price ask without another contract.

Both are compiled per repayment asset and, like the oracle rule, support ERG and SigUSD only. Each
needs a fresh oracle at the trade, so a guarded box cannot trade while the pool is stale.

## Exits

Every box that waits on someone has a way out.

| Box | Owner, any time | Anyone |
|---|---|---|
| Order, PricedOrder | Borrower cancels | From expiry: refund to the borrower for the expiry fee |
| Lend offer | Owner cancels | From expiry: refund to the owner for the offer's non-negative batcher fee (or full value with zero fee if the fee exceeds `value - 0.001 ERG`) |
| Sale order, priced ask | Seller cancels | From expiry: refund to the seller for the nanoERG funded above 0.001 ERG |
| Fractional, Selective or Dutch mint request | Owner cancels | The mint itself, for the mint fee, at any time |
| Wrap request | Owner cancels | The mint itself, for the mint fee, at any time |
| Bond | Borrower repays, recollateralizes, or extinguishes with the circulating unit | Liquidation, paid by the lender's reserve; refresh after two years |
| Bond vault, fractional, Selective and Dutch vaults | Holders claim | Pulls, for the pull fee; auction purchases; refresh after two years |
| Wrap vault | Receipt holder unwraps | Refresh after two years, as the only input |
| Lot auction | Seller cancels | Purchase at the current price; from expiry, refund to the seller for the non-negative refund fee (or full value with zero fee if the fee exceeds `value - 0.001 ERG`) |

Refunds are tagged with the box's id, so an owner that is a contract, which cannot co-sign a cancel,
can recognise its funds. The fee cap on offers and lots protects a small leftover, such as a mostly filled offer,
from going to whoever returns it. A box with a negative fee can only be cancelled by its owner. Nothing sweeps lost
shares, a lost circulating unit or a lost wrap receipt: their claims stay stranded rather than going to someone else.

## Cost and size

Measured in the offline harness with appkit's signing estimate (see [TESTING.md](./TESTING.md)).
The reference node's default per-transaction limit is 1,000,000; mainnet's block limits are a cost
of 7,030,268 and a size of 1,271,009 bytes.

Highest cost and size per shape, measured 2026-11-22 over the whole suite (533 tests):

| Transaction | Cost | Bytes |
|---|---|---|
| Offer buys units of a series with 200 loans (measured 2026-12-27) | 124,128 | 20,034 |
| The same with 50 loans | 52,189 | 10,432 |
| The same with 10 loans | 33,013 | 7,871 |
| Two offers buying from two priced asks in one transaction | 37,345 | 12,376 |
| Two offers buying from two sale orders in one transaction | 34,549 | 12,174 |
| Offer fills a new SigUSD bond, with policy and oracle | 27,685 | 5,519 |
| Offer buys shares from a SigUSD priced ask (two serialized boxes, oracle) | 26,311 | 7,578 |
| Offer fills a priced order (curve offer, up to 20 points) | 26,116 | 2,367 |
| Offer fills a new ERG bond | 25,907 | 5,640 |
| Two expired offers refunded together | 26,333 | 490 |
| Priced order filled by a wallet (two-point or window curve) | 21,180 | 2,849 |
| Bond extinguish + WrapVault unwrap (1 tx) | 21,066 | 358 |
| SaleOrder buyback + bond extinguish (1 tx) | 20,950 | 443 |
| Bond extinguish (borrower + circulating unit) | 20,689 | 358 |
| Order filled by a wallet | 20,198 | 2,806 |
| Bond repayment | 20,021 | 2,183 |
| Bond liquidation: oracle split / maturity sale (measured 2026-12-24) | 23,183 / 22,981 | 2,233 / 2,201 |
| Two bonds sold in one transaction (measured 2026-12-24) | 31,653 | 4,004 |
| Dutch vault claim / sale / pull | 18,870 / 16,544 / 18,590 | up to 2,866 |
| Unwrap (vault, receipt, wallet) | 17,933 | 458 |
| Lot auction purchase | 15,824 | 443 |
| Dutch, fractional, bond and wrap vault refresh | 13,478 / 13,434 / 13,245 / 13,215 | 2,568 / 1,558 / 683 / 628 |
| Wrap mint (the request alone) | 13,297 | 657 |
| Wallet-to-wallet payment, for scale | 12,205 | 166 |

Units of a series cost about 485 and 64 bytes for each loan, so a pool of 200 uses 12.4% of the per-transaction limit.
Of the rest, the heaviest transaction, two matched pairs at once, uses 3.7% of the per-transaction limit and 0.53%
of a block's cost; a block holds about 100 of them by size and 188 by cost, so size binds first. A
single match stays under 2.8%. These are appkit's estimates; a node adds signature checks, which are
small next to them.

## Off-chain rules

The contracts fix what must hold for a box to move. What clients write, how batchers find and serve
work, and how tokens are displayed is set by the off-chain profile in
[docs/ZC_STANDARD_OFFCHAIN.md](./docs/ZC_STANDARD_OFFCHAIN.md) (draft, `zcs1`), which the CLI follows.
Off-chain rules cover user experience and batching only; prices and risk terms are always the user's
input. In brief:

- **Script disclosure** (required). A transaction that creates a box naming a borrower, owner or
  seller by hash puts that script's ErgoTree in context variable 64 of `INPUTS(0)`, unless an input or
  output already carries it. Any batcher then finds every script in one lookup. Batchers skip boxes
  that do not do this. Variables 64 to 127 are reserved for off-chain data.
- **Token metadata** (recommended). Plain names, `ZC Bond Unit` for a bond unit and
  `ZC Bond Shares` for its shares, plain, Selective or Dutch, and compact JSON
  descriptions of the bond's terms (and any auction) with a fixed key order. Both are built only from
  chain data, so any client writes the same bytes and readers can flag a mismatch. Descriptions of shares minted
  through a lend offer omit the bond, which the offer cannot know when it is posted.
- **Share count** (recommended). 100 shares with 6 decimals (N = 100,000,000), so `1.000000` is 1%
  of the bond, and share prices are quoted as a percentage of face. It stays off-chain: it protects
  no value, and enforcing it would change both mints and the lend offer.
- **Maturity grid** (default). New fixed maturities snap to multiples of 21,600 blocks (about 30
  days) unless the user keeps an exact height, so most bonds of a market maturing in the same month
  share one height and can join a series later. Every maturity stays matchable: offers, batchers and
  readers ignore the grid.
- **Cover at the fill.** Oracle orders carry the fill guard by default, at their own ratio. Clients
  and batchers never fill or buy a bond under its own ratio (they liquidate it instead), and a
  fixed-maturity order's default expiry leaves at least half its term.
- **Batching.** Pack refunds, liquidations and refreshes into one transaction (the CLI's `pack`),
  chain fills through continuations in one block, use one published matching order, and price yield
  asks and orders at the most they ask over the next 3 blocks.
- **Window maturity.** A batcher filling a window order from an offer picks, among the maturities both
  accept, a grid height first, then the widest gap between the yield the offer earns and the yield it
  requires, then the shorter. Between the window's ends, both curves' breakpoints and the grid heights,
  both raw curves are piecewise linear (on ERG offers the fixed batcher fee makes net implied yield
  mildly concave, so this candidate set is a deterministic heuristic). A wallet lender picks
  freely; the client defaults to the earliest grid height in the window.
- **Refresh.** A bond's successor is stamped 60 blocks back, and the refresh discloses the borrower's
  script. A client that cannot find it there finds it in the fill that minted the bond asset, which
  paid the principal to it, so a refresh by anyone, zcs1-aware or not, never hides a borrower.
- **Wraps.** A raw capability token never goes into an order, bond or ask; its receipt does. Receipts
  are named `SigmaFi Wrap Receipt`, with a JSON description of the token and amount.

## Markets

| Markets | Compiled for each |
|---|---|
| ERG, SigUSD | Every per-market contract and expression |
| RSN, LIT, CYPX, SigRSV, rsBTC, rsFIRO, rsADA, HNS, MEOW, QUACKS | `Bond`, `Order`, `SaleOrder` and `DutchAuctionMint` |

The bond vault, liquidation rules, `DutchAuctionVault`, `FractionalMint`, `FractionalVault` and wraps have no market, so they serve all twelve. The
second group has no price oracle. A loan there is protected by its collateral alone until maturity, and is then auctioned
by `AuctionLiquidation` like any other. Shares may then auction what nobody bought a second time: the bond's own auction
stops at 110% of the repayment, and a share vault's may fall lower. Both are paid in the loan's token.

`ERG_SigUSD_Liquidation` reads a price only for ERG and SigUSD. An order in another market can still name it, or a guard,
since an order does not check either hash. Such a bond is liquidated from maturity only, whatever ratio it shows. Clients
must not value it as SigUSD. The off-chain rules are in
[ZC_STANDARD_OFFCHAIN.md](./docs/ZC_STANDARD_OFFCHAIN.md#markets-without-a-price-oracle-required).

A token with few or no decimals rounds coarsely. The debt after a default is rounded up, so 1 SigRSV owed becomes 2.

## Limits and assumptions

- The deployer compiles each contract's constants consistently (an order's repayment token must
  match its bond's, an offer's hashes must be its market's); scripts cannot check one another's
  constants.
- Liquidation expressions, collateral policies and pricing expressions are commitments, not proofs:
  the parties inspect them.
- The ERG/SigUSD rules trust the USD oracle pool's identity NFT and value SigUSD at $1.
- Only live bonds can be bought by an offer or priced by a yield ask; settled bonds cannot. Nor can an offer
  buy a bond, or shares of one, once the order that issued it is four years old.
- A share's value in the offer and a yield ask ignores the fractional vault's own nanoERG.
- Storage rent is outside script evaluation. The paid refresh keeps bonds and vaults ahead of it only
  if someone sends it within two years of its opening; a box at its floor is renewed for nothing.
- A capability token put raw into an order, bond or ask lends its authority to whoever spends that box;
  wrap it first. Clients cannot yet tell a LithosDex owner NFT from any other token by themselves.
- **Live runs.** On the current contracts, ERG orders, bonds and vaults ran inside series on 31 December 2026: loans filled and repaid,
  and a default whose collateral was bought in part, with the rest returned to the borrower. The LIT market passed its live test on 27 December,
  before the rules for unpaid loans changed: orders, resale, Selective and Dutch shares, and defaults that were sold, split or left unsold.
  The full ERG test, `sbt livetest`, last ran in November 2026. Both are to be repeated. The ERG test covers
  lend offers, priced asks, lots, wraps, extinguishing and an early oracle liquidation. A paid refresh needs a two-year-old box, so it is
  checked offline only.

### Extension and composition rules for Extinguish

Because `Bond` can burn all 3 bond units directly on Extinguish (unconstrained outputs, skipping
`BondVault`), future protocol extensions and consuming contracts must observe four rules:

1. **Pullable lender vaults and Series Pools must pin `CONST_VAULT_HASH`.** Do not rely on
   `numTokenInOutputs(bondAsset) == 0L` (or an accidental `R5` type mismatch) to assume the other
   input holding `bondAsset` is `BondVault`. Every future contract holding `(asset, 1)` with a
   permissionless pull/sweep path—such as Bond Series Pools, Senior/Junior Tranche Vaults, Rolling
   Ladder Vaults, or margin vaults—must verify `blake2b256(source.propositionBytes) == CONST_VAULT_HASH`.
   Both `FractionalVault` and `DutchAuctionVault` enforce this check explicitly; because `BondVault`
   has no constants, pinning `CONST_VAULT_HASH` does not split vaults by market.
2. **Contract borrowers must treat `borrowerHash` as full-custody over live bonds.** Because
   Extinguish leaves outputs unconstrained, `borrowerAuth` releases a live bond completely (matching
   `Order`/`PricedOrder` cancel), extending that full-custody surface from the order-open window to
   the bond's entire life whenever an adversary can acquire `(asset, 1)`. Any smart contract used as
   `borrowerHash` (e.g., a DAO treasury, Refinance Router, or self-repaying
   `WrapVault` borrower) must either keep permissionless/batcher-spendable intent boxes under a
   separate script hash, or pin exact `INPUTS` on every permissionless path—pinning outputs alone is
   not enough, because an attacker can attach the live bond plus `(asset, 1)` and append an output.
3. **`PricedAsk` single-tx buyback caveat (`INPUTS` vs `CONTEXT.dataInputs`).** Fixed `SaleOrder`,
   `LotAuction`, and OTC lender swaps combine cleanly with Extinguish in one transaction (allowing
   zero-cash collateral-to-DEX buybacks), and `WrapVault` unwraps compose atomically as well.
   However, `YieldAsk_Pricing` and `ERG_SigUSD_GuardedYield_Pricing` require the live `Bond` box in
   `CONTEXT.dataInputs` while Extinguish spends that same box in `INPUTS`. Do not assume single-tx
   `PricedAsk` + Extinguish works across node validation (`UtxoState`/`DigestState`), SDKs, and
   EIP-12 wallets without testing on a live node; a 2-tx buy-then-extinguish still avoids sourcing
   face-value repayment `R`. Fractionalized bonds also require 2 txs because `Final Claim` outputs
   `(asset, 1)` intact.
4. **Settlement receipts and derivatives (CDS / credit scoring).** Extinguish burns all 3 units
   without creating a `BondVault` (`R5 = 0/1`). Vault-held CDS / insurance contracts (which custody
   `(asset, 1)` themselves) are unaffected because the borrower cannot obtain the unit to extinguish.
   Naked third-party derivatives or rebate contracts waiting on a `BondVault` data input will never
   observe one for an extinguished bond (and already face fast lender claims destroying `BondVault`
   after settlement); off-chain indexers can distinguish repaid, liquidated, and extinguished bonds
   from the final `Bond` box's spending transaction.

Lenders and borrowers must evaluate collateral authenticity and their own risk before agreeing to a
loan.

## Liquidations that return excess collateral (2026-12-24)

`AuctionLiquidation` replaces `MaturityLiquidation`, and `ERG_SigUSD_Liquidation` and `ERG_SigUSD_CollateralPolicy` were
rewritten. No order, bond, vault, share, offer, ask or series tree changed. The maturity auction has since run on mainnet: a
sale, a split and an unsold auction in LIT, on 25 to 27 December 2026. An early oracle split has not.

## Audit of the changed contracts (2026-12-24)

Changed trees: both liquidation rules, the collateral policy, `DutchAuctionVault`, and through it `DutchAuctionMint` and
`LendOffer`. In the series: the slot, intent, protected order, default settlement rule and, through them, the mint.

- A sale or split pays the vault its currency as **one token entry**. Many entries could make a vault no share vault can pull.
- The policy refuses a bond with **over 30 collateral tokens**. Before, only clients did.
- A Dutch vault opens **no auction for up to 0.01 ERG** beside a settlement in the currency alone.
- A series lot already in its lending currency is **divided at the pull**, in SigUSD too.
- A series **buys no bond with a smaller liquidation reserve than its own**, as lend offers already did. The mint sets
  that reserve's minimum at 0.005 ERG.
- A protected order trusts neither a **lead order nor a pool at the storage-rent age**. Slots and intents check the pool too.

Checked offline only, in the real interpreter.

## Pricing extension compatibility (2026-11-14)

The fixed order, bond, bond vault, fractional and Dutch contracts are unchanged. `PricedAsk` is a
source/pin-name rename of `NavAsk` with identical tree bytes. `PricedOrder` and its pricing expressions
are new. `LendOffer` now pins both accepted issuing hashes for primary fills and secondary origin
checks; its tree/address changes. Existing boxes cannot be upgraded by replacing source files.
The CLI pins and generated reference include the new set. Validation is offline; new priced paths
have not been run against a live node. Historical cost figures above predate this extension.

## Liquidity and collateral changes (2026-11-16)

- **Selective and Dutch vaults.** `DutchAuctionMint` and `DutchAuctionVault` gained an auction expiry
  and an in-kind threshold. Selective (threshold 100) is the CLI's default vault; lend offers buy
  shares only from this mint pair, bounding its floor and expiry. Plain fractional shares remain
  claimable but are no longer bought by offers, since a token too thin to split goes to the last
  claimant.
- **Lot auction.** New `LotAuction` contract for selling collateral received in kind.
- **Pricing.** NAV expressions and price margins removed; yield expressions take two points in time.
  `PricedOrder`, `PricedAsk`, `SaleOrder`, `Order`, the bond and both fractional contracts keep their
  trees.
- **Lend offer.** Replaced by the yield-curve offer under the same name. It pins the Dutch mint only.
  Its tree and address change; existing offer boxes keep their old scripts.

Validation is offline (the real interpreter, by signing); nothing here has run on a live node.
Cost and size figures above were remeasured after the change that follows.

## Refresh, window orders, wraps and excess auctions (2026-11-16)

- **Paid refresh** on the bond, bond vault, fractional, Dutch and wrap vaults (variable 9): after
  525,600 blocks anyone re-creates the box unchanged for a 0.01 ERG bounty, never under its floor. The
  bond's refresh is stamped 60 to 999 blocks back and is not allowed in the 720 blocks before maturity.
- **Window orders.** `PricedOrder` gains maturity mode 2 and the new `CurveOrder_Pricing`;
  `YieldOrder_Pricing` refuses mode 2.
- **Custody wraps.** New `WrapMint` and `WrapVault` under `contracts/bonds/wrappers/`.
- **Excess auction.** `DutchAuctionVault` state 4 sells thin items when the floor is already held,
  falling from the opening to zero; the mint's comments changed, not its logic.

Every tree that pins another changed with them: the bond (through the vault), both orders, the offer,
the Dutch mint and both share mints. Existing boxes keep their old scripts. Validation is offline
(521 tests across 30 suites); nothing has run on a live node.

## Audit fixes (2026-11-17)

From an audit on 2026-11-17, whose report is not in the repository:

- **Share mints pin the vault's R6.** `FractionalMint` gives its vault no R6; `DutchAuctionMint` pins it to
  the byte 0. Before, a minter could put a register of another type there, which made the holding vault's
  refresh fail and left it to storage rent.
- **Excess auctions sell only thin items.** In state 4 a sale takes only the lot items under the threshold;
  every other token, and a token currency's nanoERG unless it is thin, stays in the vault for pro rata
  claims. With the Dutch threshold every item is thin, so a Dutch vault sells everything as before.
- **Lot payouts carry no R5**, so no lend offer can be matched against a `LotAuction`.
- **Bond refresh inputs.** The bond's tree is unchanged; its header now says that every input of a refresh
  must be at least 60 blocks old (EIP-39), and the client picks only such inputs.
- **Client.** Wallet buys, sells, offer matches and listings verify a share's origin before treating it as
  a claim on a bond.

Changed trees: `FractionalMint`, `DutchAuctionVault`, `DutchAuctionMint`, `LotAuction`, and through the
Dutch mint's hash, `LendOffer`. The bond, bond vault, orders and asks keep their trees. Existing boxes keep
their old scripts. Validation is offline (524 tests across 30 suites, plus throwaway probes of each fix);
nothing has run on a live node.

## Early extinguish and pull-vault pinning (2026-11-22)

- **Extinguish on `Bond`.** `ZC_Standard_Bond` gained a 5th path (context vars 0, 1, 3 and 9 all absent):
  with `borrowerAuth`, `tokens(0) == (R4, 2)`, more than 2 units of that asset in `INPUTS`, and 0 units in
  `OUTPUTS` (all 3 units burned), the bond releases unconditionally at any height. Token counts run lazily
  only inside this branch, adding zero runtime cost to existing paths and +206 bytes to the bond ErgoTree
  (1,529 B ERG / 1,561 B SigUSD, shared template hash preserved).
- **`CONST_VAULT_HASH` on share vaults.** `FractionalVault` (1,233 B) and `DutchAuctionVault` (2,211 B)
  now pin `CONST_VAULT_HASH` on `PULL` (`blake2b256(source.propositionBytes) == CONST_VAULT_HASH`), keeping
  both as one universal address across all markets while ensuring a live bond's Extinguish path—or any
  non-`BondVault` box carrying a `Byte` R5—can never satisfy `PULL`.
- **CLI and live plan.** Added `extinguish <bond box id>` to the CLI (`StandardApp.extinguish`), and
  updated live-test Track G (`G6`) to extinguish bond G directly after un-fractionalizing its shares in `G5`.
- **Extension rules documented.** Added "Extension and composition rules for Extinguish" covering mandatory
  `CONST_VAULT_HASH` pinning for future pullable vaults/Series Pools, `INPUTS`-pinning/script-isolation
  requirements for future contract borrowers (e.g. DAOs, routers), the `PricedAsk`
  `INPUTS`/`CONTEXT.dataInputs` overlap caveat, and `BondVault` receipt behavior for derivatives.

Changed trees and expressions: `Bond`, `Order`, `PricedOrder`, `FractionalVault`, `FractionalMint`,
`DutchAuctionVault`, `DutchAuctionMint`, `LendOffer`, `YieldAsk_Pricing`, and
`ERG_SigUSD_GuardedYield_Pricing`. `BondVault`, `SaleOrder`, `PricedAsk` (shell), `LotAuction`, `Wrap*`,
liquidation rules, collateral policies, fill guards, and order pricing expressions are unchanged.
Validation is offline (533 tests across 30 suites); nothing has run on a live node.

## Lend offers that buy pooled units (2026-12-27)

`LendOffer` changed in ERG and SigUSD, and `ZC_Series_UnitClaim` is new in both. No other tree moved. An offer's R6 grew from
32 bytes to 64: the collateral policy's hash, then the unit rule's. A continuation adds its predecessor's id after them, as
before. Clients that wrote or read 32 bytes must change. No offer was open on the old contract.

**Changed the same day,** after an audit. The first `UnitClaim` did not look at a pool's own terms, so the maker of a hostile pool could sell its units to offers,
borrow the pool empty and buy the collateral back for almost nothing. It now bounds them, and takes off the fee a renewing ERG pool may pay for
opening its window. Only `UnitClaim` moved. **An offer posted with the first rule's hash stays exposed: cancel it.** The CLI no longer matches units with one.

## New rules for unpaid loans (2026-12-30)

The lender's vault now sells the collateral of an unpaid loan, in parts, by a rule the liquidation expression names. **It closes a hole:** a borrower could
liquidate their own SigUSD loan early and pay in ERG with SigUSD counted as $1, which cost the lender whenever SigUSD traded well above that.

| Contract | Change |
|---|---|
| `BondVault` | Runs a sale rule when R6 names one, with a last resort. The plain path is as before |
| `VaultSale` | New. The sale rule |
| `AuctionLiquidation`, `ERG_SigUSD_Liquidation` | Start the sale. The auction and the split at the oracle's price are gone |
| `DutchAuctionVault` | A price that halves, and sales in parts |
| `Series_BondSlot`, `Series_AuctionSettlement` | The same for a pool. It keeps all it raises: the borrower was paid in the loan's own sale |
| `Series_PoolMint`, `Series_UnitClaim` | A pool's own part takes at most 180 blocks, so a default takes under 12 hours in all |

The vault's hash is in the bond, and the bond's in most others, so nearly every pin moved. Checked offline only. The CLI follows
the new rules since the same day: `liquidate`, `sales`, `buy-lot` and `buy-slot` ([off-chain rules](docs/ZC_STANDARD_OFFCHAIN.md#liquidating)).
