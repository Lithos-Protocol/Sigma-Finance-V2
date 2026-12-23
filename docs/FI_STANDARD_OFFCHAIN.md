# FI Standard off-chain rules

The contracts decide whether a box may move. This document covers what they leave to wallets, front ends,
batchers and deployers: what to check before posting a box, when to send each transaction, and what to
show a user. [FI_STANDARD.md](./FI_STANDARD.md) explains the design,
[FI_STANDARD_TRANSACTIONS.md](./FI_STANDARD_TRANSACTIONS.md) gives the boxes of every transaction, and
[FI_STANDARD_PRICING.md](./FI_STANDARD_PRICING.md) has the price formulas.
[ZC_STANDARD_OFFCHAIN.md](./ZC_STANDARD_OFFCHAIN.md) is the ZC counterpart.

**There is no FI client yet.** The transaction builders and the checks named here exist only in the test
tree, `src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/`. `src/main` holds the compiler and the
pinned scripts, `FiStandardContracts.scala`, and nothing that builds or checks an FI transaction. A client
has to port them.

Heights are in blocks and `H` is `HEIGHT`, the height of the block that includes the transaction. In the
check tables a register is that of the box in the heading. Elsewhere R6 and R9 without a box name are the
bond's: R6 its terms, R9 its state.

## Check before posting

No contract runs when a box is created. A box with wrong terms is accepted, and then never fills or, with a
wrong owner hash, can never be spent. The helpers are in `FiStandardPricing.scala`; each returns the
problems it finds as text.

### Order and priced order

| Rule | Helper |
|---|---|
| R6 is the 32-byte hash of the borrower's own script | `orderProblems` |
| With coupons, the period R4(10) is at least 15 | `orderProblems` |
| With a covenant and the standard fill guard, the first coupon offset R4(9) is at least 128 | `orderProblems` |
| The box that returns the order, and the one that returns the bond's collateral, are at most 4,096 bytes | `orderProblems` |
| The value is at least the expiry fee R4(5) plus 1,000,000 nanoERG, and the repayment floor R4(2) is above 0 nanoERG | None |
| Priced order: R8(0) is the hash of the yield expression for its own market, and R9 is a line of four values: start height, start yield, a later end height, end yield | `orderProblems` |
| Warn when the first coupon is so close that a fill has fewer than 8 blocks to be mined | `orderWarnings` |
| Priced order quoted exactly at the repayment: show the last height at which it can fill | `parWarnings` |

The contract also limits the schedule at the fill, so choose the expiry R4(4) such that the terms still
hold at the last height you want a fill. The ranges are in the header of `FI_Standard_Order.ergo`. The
bond may be at most 4,040 bytes, without its transaction id and index.

### Lend offer

| Rule | Helper |
|---|---|
| R4 is the 32-byte hash of the owner's own script | `offerOwnerProblems` |
| With the standard collateral policy, the terms can be met by some bond (see below) | `leastTermProblems` |
| SigUSD offer: ranges, batcher fee, minimum fill and nanoERG budget allow at least one fill | `tokenOfferProblems` |
| The offer never pays more for a bond than the same owner's ask for that bond asks | `crossingProblems` |

**Least terms that can fill.** Under `FI_Standard_ERG_SigUSD_CollateralPolicy` an offer needs at least:

| Offer term | Least value, in blocks |
|---|---|
| R5(8), oracle age | 6 |
| R7(2), longest gap between covenant checks | 961 |
| R7(3), grace | 240 |
| R7(4), cure window | 30 |
| R5(10), call protection left | Any value from 0 to R5(2) − 720 |
| R5(2), most blocks left, for new bonds whose order names the standard fill guard | 1,081, and 361 + 240 × (n − 1) when R7(1) asks for n coupons; write 1,089 or more, since orders put the first coupon at 128 |

An offer meant only for existing bonds has no least R5(2).

**Minimum price.** A Record breach may take 500,000,000 nanoERG out of the collateral. A lender whose
policy has a floor of `F` should set the minimum price R5(7) above the value of 0.5 ERG / (`F` − 100%), so
that the collateral left still covers the price at the fill's oracle price. To cover the fee reserve too, use
(0.5 ERG + R5(4)) / (`F` − 100%).
On a SigUSD offer, convert at the highest ERG price expected before the offer expires.

### Share mint request and ask

| Rule | Helper |
|---|---|
| Request: R7 is the hash of the owner's own script; the pull fee is at least 100,000,000 nanoERG and the mint fee at least 2,000,000 nanoERG; the value covers both fees and 2,000,000 nanoERG more | `mintRequestProblems` |
| Request: warn when the owner is not a public key. A plain multisig is fine; any other script may be unable to spend a cancel's refund | `ownerWarnings` |
| Priced ask: collect first, then list, stamped 16 or more blocks below the current height, so that a later Pay cannot hold it up. While coupons are uncollected, the ask sells only if it was stamped below the pot | None |
| Priced ask: R5(4) equals the bond's maturity, and R7 is an empty `Coll[Byte]` | None |

A creation height cannot be below that of any input, so list a unit from inputs at least 16 blocks old and
stamp the listing as low as they allow.

### Any box that names an owner

- Name only a script that its owner alone can spend: a public key, a multisig, or a contract with its keys
  compiled in. For a share mint request, use a key or a multisig only. Never name one of the FI share
  scripts, which anyone can create a box for.
- Never send a bond unit to the coupon pot's script. It could not be spent.
- Keep the box holding a bond unit out of automatic coin selection. The outputs of a claim from a key are
  free, so any transaction that spends the unit could include the pot.
- Do not claim into a listing. Claim before listing or after cancelling.

## Timing

`due(k)` is the height coupon `k` falls due: `start + R6(9) + k × R6(10)`, counted from 0. Its miss height
is `due(k)` plus the grace R6(11). From the miss height of the next unpaid coupon, from an open breach's
deadline, or from maturity, the bond can be liquidated and most other paths close.

| Action | When it is accepted | What a builder should do |
|---|---|---|
| Fill | The bond's start is `H - 8` to `H`, and the order's schedule still holds at `H` | With coupons, a signed fill is good for `min(9, R4(9) + 1, R4(9) + R4(11) - 29)` heights, counting its start; without, for 9; with the standard fill guard on a covenant order, at most `R4(9) - 119`. Rebuild after that |
| Priced fill | As above, and the principal meets the yield at `H` | Pay the highest least principal of all the heights the transaction should be good for |
| Pay | From `due(k)` less one period until one block before the miss height | One coupon per transaction, in order. Do not leave it to the last blocks: a claim mined first means rebuilding on the new pot |
| Claim, Absorb | The pot was last spent 16 or more blocks ago, and no window below is closed | Wait 16 blocks after every spend of the pot, the borrower's top-ups included |
| Record breach | `due(k)` to its miss height, before `maturity - 720`, not in the coupon window below | Write the deadline as `H + R6(13)`, up to 15 more to keep the signed transaction good for longer |
| Cure | After the block of the record, before the deadline | If the record wrote a deadline up to 15 blocks later than `H + R6(13)`, the first cure is that much later too |
| Recollateralize | 60 blocks after the start or the last top-up | Its clock R9(6) goes in `[H - 15, H]` |
| Repayment | Before the bond can be liquidated; with call protection, from `start + R6(15)` | The debt grows every block. Compute it a few blocks ahead, 5 for example, so that the transaction still pays enough when it is mined |
| Breach exit | During call protection, while a breach is open, before the deadline | The amount is fixed: R6(0) and all unpaid coupons |
| Refresh | The box is more than 525,600 blocks old. A bond's is closed in the last 720 blocks before maturity and, unless it can be liquidated, in the two windows below | Every input of a bond refresh must be at least 60 blocks old |

**Windows in which claims are closed**, so that a claim cannot void a payment made close to a deadline:

- the last `min(720, R6(11) / 2)` blocks, and at least 2, before the next unpaid coupon's miss height;
- the last `min(720, R6(13) / 2)` blocks before an open breach's deadline;
- the last 720 blocks before maturity.

They do not apply once the bond can be liquidated. The 16-block wait always does.

**How long a signed transaction stays good.** A box's creation height may not be above the block that
includes it, and most contracts limit how far below it may be.

| Transaction | Good for, if stamped at the current height |
|---|---|
| First Pay, later Pay, Claim, Absorb, Repayment, Liquidation, Recollateralize | 15 blocks more; a Repayment also only while its amount is enough |
| Fill | 8 blocks more, or fewer as above |
| Record breach | As many blocks more as its deadline lies above `H + R6(13)` at signing, 15 at most |
| Offer purchase, purchase from a priced ask, Pull, share claim, cancel, expiry refund | 999 blocks more |
| Share mint | 1,000 blocks more |
| Cure | Until the deadline or the oracle age limit; 15 blocks more at most if it carries the pot |
| Refresh | Until its stamp is 1,000 blocks old |
| Settlement payout | No limit |

An oracle age limit, an accrued price, an expiry, a claim window, a miss height, a cure deadline or maturity
can end it sooner. Any spend of the bond or the pot voids every pending transaction built on the old box, so
look up the live box and rebuild.

**Age limits.** An input that proves who the borrower or owner is must be fewer than 1,051,200 blocks old;
so must the box a unit is claimed from, and a share vault that absorbs. Move an old unit to a fresh box
first. An offer buys only units whose order box was created fewer than 1,051,200 blocks before the bond's
maturity. Give a lend offer an expiry well within that age.

## What to show a user

- **Call protection.** For a bond with R6(15) above 0: "Cannot be repaid before block `start + R6(15)`,
  except during an open breach, when every unpaid coupon is owed in full." Show this to the borrower
  before they post and to the lender before they buy.
- **Coupons paid with the settlement.** Between two coupons paid at the last possible height, a claim is
  open for `R6(10) - 15 - max(2, min(720, R6(11) / 2))` blocks (`claimWindow`). If that is 0 or less, say
  that coupons may only arrive with the settlement. The same goes for coupons still in the pot in the last
  720 blocks before maturity.
- **A resale above the repayment.** Without call protection the borrower may repay at any time. When a price
  is above R6(0), show the yield to maturity and the return if the bond is repaid at once.
- **Uncollected coupons.** Find the pot by the NFT id in the bond's R4, once R9(3) is 1 or more. The
  uncollected count is the bond's R9(3) less the pot's R5. They go with the unit when it is sold. Do not
  look the pot up by its script address: anyone can create a box there.
- **State.** Coupons paid R9(3), an open breach and its deadline R9(5), the next due and miss heights, and
  whether the bond can be liquidated.

Before showing a box as an FI bond, check that `X` came from a genuine order: the bytes of the order box
hash to the id of `X`, its script is one of the market's two order scripts, and it was spent fewer than
1,051,200 blocks after its creation height. The bond is then the box at the market's bond script that holds
2 units of `X`. For a share, do the same with its mint request. `FiVerifiabilitySpec.scala` has readers for
a genuine bond, coupons paid, an open breach, a liquidatable bond, a settled bond, uncollected coupons and a
share.

## Script disclosure

Boxes name borrowers, owners and sellers by the hash of their script, and someone who builds a refund or a
repayment needs the script itself. A transaction that creates such a box therefore puts, in **context
variable 64 of input 0**, a `Coll[Coll[Byte]]` with the ErgoTree of every named script that none of its
outputs has, change included. If there is none, leave the variable out. This is the same rule as for ZC, and
`AppBase.disclose` in the repo's client writes it.

| Box | Register that names a script |
|---|---|
| `FI_Standard_Order`, `FI_Standard_PricedOrder` | R6, borrower |
| `FI_Standard_Bond` | R5, borrower |
| `FI_Standard_LendOffer` | R4, owner |
| `FI_Standard_FractionalMint` request | R7, first 32 bytes, owner |
| `ZC_Standard_SaleOrder`, `ZC_Standard_PricedAsk` | R4, seller |

It applies to every new version of a box as well: a Record breach or a Refresh sent by a stranger re-creates
the bond, so it must disclose the borrower's script. The FI contracts read variables 0 to 9 only; 64 to 127
are free for off-chain data.

**Order of variables.** A signature covers an input's variables in the order the signer held them, and a node
rebuilds them in the order the JSON lists them. When an input has two or more variables, the two orders must
agree. The runner `FiLive.scala` signs, reads the order from its own JSON, and signs again in that order.

## Token metadata

- The fill writes the unit's name in R4, its description in R5 and "0" decimals in R6, as EIP-4 expects. The
  contract requires the three registers and the "0"; the text is free.
- A share's name, description and decimals are the three items of the request's R9, copied by the mint.
- The pot's NFT has no metadata: the pot's R4 to R6 hold its own state. Show it by its role, not by its
  registers.

## Deploying a market

The scripts name each other by hash, and no script can check that its constants agree. Each market, ERG and
SigUSD, is compiled as one set. These must match:

| Constant | In | Must be |
|---|---|---|
| `CONST_REPAYMENT_TOKEN` | Bond, both orders, lend offer, share vault, collateral policy, both pricing expressions | The same asset: empty for ERG, or the SigUSD id |
| `CONST_VAULT_HASH` | Bond, coupon pot, share vault | `ZC_Standard_BondVault` |
| `CONST_COUPON_VAULT_HASH` | Bond, share vault, accrued-ask expression | `FI_Standard_CouponVault` |
| `CONST_BOND_HASH` | Both orders, lend offer, share vault, accrued-ask expression | This market's bond |
| `CONST_ORDER_HASH`, `CONST_PRICED_ORDER_HASH` | Lend offer | This market's two orders |
| `CONST_LIQUIDATION_HASH` | Both orders, collateral policy | The `FI_Standard_Liquidation` expression |
| `CONST_COVENANT_HASH` | Bond | The covenant expression |
| `CONST_PRICING_HASH` | Priced order | This market's yield expression |
| `CONST_FRACTIONAL_VAULT_HASH` | Share mint | This market's share vault |
| `CONST_MINT_HASH` | Lend offer | This market's share mint |
| `CONST_RECORD_BOUNTY` | Bond | 500,000,000 nanoERG, the number written in the collateral policy |
| Oracle NFT id and SigUSD id | Covenant, fill guard, collateral policy | The same in all three |

A priced ask must use the accrued-ask expression of the market whose asset the ask is paid in.

**Launch check.** Before a front end offers a market, compare every script it will use, byte for byte, with
the pinned trees in `src/main/resources/fi-standard/contracts.tsv`, which `FiStandardPins.load` reads, and
compare the hashes with [FI_STANDARD_REFERENCE.md](./FI_STANDARD_REFERENCE.md). `FiStandardReferenceSpec.scala`
checks that the pins equal the compiler's output ("the pinned trees and the reference document match the
compiler"); it does not look at a chain. The scripts need ErgoTree version 3.

## Open items

1. No batcher: finding orders, offers and asks, matching them and packing transactions is not written.
2. An order accepts any fill guard its borrower names. Whether a client always names
   `FI_Standard_ERG_SigUSD_FillGuard` is a client's decision; that guard adds no margin above the ratio, so
   a borrower who wants headroom posts more collateral.
3. No defaults are set for expiries, schedules, oracle ages, cure windows, offer bounds, token names or
   share counts.
