# ZC Series pools

A series is a closed fund with one currency and one maturity. Lenders pool cash, the pool lends it to ordinary
ZC Standard orders (or buys live bonds from asks), and holders share what comes back. Its units are fungible and
transferable.

These are the production candidates for Product 1 of [the specification](SIGMAFI-ZC-SERIES-POOLS-SPEC.MD). An
ERG series has run from mint to close on mainnet, before the mint contract last changed. SigUSD series are tested
offline only, and there has been no independent audit. Every tree and hash is in
[the reference](ZC_SERIES_POOLS_REFERENCE.md); test coverage is in [TESTING.md](../TESTING.md#series-pools).

## Contracts

Sources are in [`contracts/bonds/series`](../contracts/bonds/series). Each file's header is the authoritative
schema for its box.

| Contract | Role |
|---|---|
| `ZC_Series_PoolMint` | The request that starts a series. Anyone mints it for the fee; only its creator cancels it |
| `ZC_Series_PoolGuard` | The pool box. Runs one of six pinned operations from context variable 0 |
| `ZC_Series_FillPrimary` | Operation 0: fill a standard order |
| `ZC_Series_BuySecondary` | Operation 1: buy a live bond unit from an ask |
| `ZC_Series_DepositRedeem` | Operation 2: deposits and redemptions, direct or up to 12 resting orders at once |
| `ZC_Series_SweepSlots` | Operation 3: return up to 12 finished loans to the pool |
| `ZC_Series_Refresh` | Operation 4: renew a pool box older than 525,600 blocks for at most 0.01 ERG |
| `ZC_Series_RefillErg` | Operation 5: sell a SigUSD pool ERG for its SigUSD, or give it ERG |
| `ZC_Series_BondSlot` | One loan in custody. Settles it, auctions collateral, returns the borrower's surplus |
| `ZC_Series_PoolIntent` | A resting deposit or redemption a batcher fills |
| `ZC_Series_LithosOrder` | A protected deposit, filled only beside a proof that every loan was live a block before |
| `ZC_Series_CurvePricing` | The default pricing rule: the least a loan repays |
| `ZC_Series_AuctionSettlement` | The default settlement rule: how a liquidated lot sells, and the borrower's part |

Each market (ERG, SigUSD) has its own trees and shares one template per contract. Nothing in the bond, order, ask
or vault contracts changed.

## Boxes

**Pool.** Tokens are the reserve of units (more than half of the 2 × 10^15 + 1 issued, which is what proves the box
genuine), the reserve of slot tokens, then any SigUSD.

| Register | Content |
|---|---|
| R4 `Coll[Long]` | Loans not swept: count, repayments, prices paid, slopes, counted reserves |
| R5 `Coll[Long]` | The 27 terms below, then up to 8 parameters for the series' own rules. They never change |
| R6 `Coll[Byte]` | Hashes: collateral policy, slot tree, intent tree, pricing rule, settlement rule |

**Terms.** Rates are simple yields in basis points per 262,800 blocks.

| Index | Term | Bounds at the mint |
|---:|---|---|
| 0, 10, 11 | Rate with nothing lent, at the kink, with everything lent | Rising, at most 1,000,000 |
| 9, 12 | Kink and lending cap | Kink ≤ cap ≤ 10,000 bps |
| 2 | Maturity `M` | |
| 1 | Shortest loan, in blocks | ≥ 30 |
| 6 | Deposit cutoff `K` | After the mint, at least the shortest loan before `M`, and at least a quarter of the series' life before `M` |
| 22 | First lending height `H` | 0 (lend at once), or between the mint and `K` |
| 3, 14, 15 | Fill, pull and sweep fees | 0.002 to 1 ERG each |
| 4 | Liquidation reserve put in each new bond | 0.005 to 1 ERG |
| 5, 8 | Collateral floor and oldest oracle price | Oracle age 1 to 100,000 blocks |
| 7, 13 | Smallest loan and deposit | Positive |
| 16, 17 | Auction opening and floor, of the repayment | Floor ≤ opening ≤ 1,000,000 bps |
| 18, 19, 20 | Fall, last block of the floor, fallback to nothing | Fall ≤ expiry ≤ 21,600; fallback ≤ 21,600 |
| 21 | Most collateral tokens | 1 to 30 |
| 23 | Fixed charge per loan, in the lending currency | 0 to 10^12 raw units |
| 24 | Liquidation charge, of the repayment | 0 to 5,000 bps |
| 25 | ERG up to which the pool buys ERG with its SigUSD | 0 to 100 ERG; 0 in an ERG series |
| 26 | Premium over the oracle price it pays for that ERG | 0 to 1,000 bps; 0 in an ERG series |

**Mint request.** Posting it issues the slot token, so its R4 to R6 are that token's name.

| Register | Content |
|---|---|
| R4, R5, R6 `Coll[Byte]` | The slot token's EIP-4 name, description and decimals |
| R7 `Coll[Byte]` | Hashes: creator's script, collateral policy, pricing rule, settlement rule |
| R8 `Coll[Long]` | Mint fee, ERG reserve (0 in an ERG series), then the terms |
| R9 `Coll[Coll[Byte]]` | The series unit's EIP-4 name, description and decimals, which the mint copies to its first output |

**Slot.** R7 is the series id, the borrower's script hash and the settlement rule's hash. R8 holds the repayment, price
paid, fees, auction terms, slope, counted reserve, what the series is owed after a default and what the loan cost, then
the series' own parameters. R9 is 0 while it holds the bond
unit, 1 while its collateral is at auction, and 2 when it holds only cash.

## Prices

**Deposits.** Every path pays the same price. Each loan is valued on a straight line from what the pool paid to its
repayment at `M`. A SigUSD deposit also pays its share of the pool's ERG, rounded up.

A node wallet signs at height `h`, but the transaction is mined at `h + 1` or later. A deposit therefore names its
quote height in variable 5, from the current height to 8 blocks ahead, and pays the price at that height. The client
quotes 8 ahead, which costs a depositor those few blocks of interest.

**Loans.** A loan pays the average of the rate curve over the part of the pool it uses, plus the fixed charge.
It also pays the fill, pull and sweep fees. A SigUSD loan pays those in SigUSD, with the 0.001 ERG its payment
carries, at the oracle price plus the refill premium. Splitting a loan never makes it cheaper. A purchase is priced
from the slot's creation height, which may be up to 8 blocks old.

**ERG for a SigUSD series.** Its loans' boxes, reserves and fees are paid in ERG. While it holds less than its target
and can still lend, anyone may sell it ERG at the oracle price plus the premium (`refill-series`). Anyone may also give
it ERG at any time (`--gift`), and an ERG refill adds at least 0.01 ERG. The price takes SigUSD as $1.

**Defaults.** The series keeps at most the repayment, the liquidation charge and the liquidation reserve that was
spent. The rest goes to the borrower in
one output tagged with the slot's box id. A lot already in the lending currency is split as soon as it is
pulled: all ERG in an ERG series, or in a SigUSD series only SigUSD, with at most 0.01 ERG beside it that goes to the series.
Anything else is auctioned.

## Choosing the rate curve

`--rates 4:10:50` sets the curve: 4% with nothing lent, 10% at the kink (80% lent), 50% with everything lent. A loan
pays the **average** of the curve over the part of the pool it uses, not the rate at the point it reaches. The average
is always lower, so read the curve through this table.

| Pool lent out | Point on 4:10:50 | Average loan rate, 4:10:50 | Average loan rate, 4:16:60 |
|---:|---:|---:|---:|
| 50% | 7.75% | 5.88% | 7.75% |
| 80% | 10% | 7.00% | 10.00% |
| 90% | 30% | 8.44% | 11.89% |
| 95% | 40% | 9.84% | 13.55% |

- For example, one loan of 900 ERG from a fresh 1,000 ERG series on 4:10:50 pays about 8.44% a year. Over 21,600
  blocks (30 days) that is about 6.25 ERG of interest, before the fixed charge and fees.
- Lenders earn about the average loan rate times the share lent. With 4:16:60 and 90% lent that is about 10.7% a year
  on the whole pool, before defaults.
- Up to the kink the average is halfway between the first rate and the rate reached. So to average 10% there from a
  start of 4%, set the kink rate to 16%.
- The last rate matters little to the average, because it covers only the last fifth of the pool. It decides what the
  last borrowers pay.

Rates are simple yields per 262,800 blocks. `create-series` and `series <id>` print the averages for the terms given.

## Commands

A series is named by the token id of its units. Every command is a dry run without `--send`.

```text
create-series --capital 100 --term 43200 --rates 4:10:50 --collateral-floor 150 --auction-opening 250 --auction-floor 100
mint-series <request id>
series                                     every open series
series <series id>                         its terms, loans and resting orders
deposit-series <series id> --amount 10     add --queue to leave it for a batcher
lend-series <series id> --order <order id>       or --ask <ask id>
sweep-series <series id>
pull-slot <slot id>                        after a liquidation
buy-slot <slot id>                         buy the collateral at auction
refill-series <series id>                  sell a SigUSD series the ERG its loans need
redeem-series <series id>                  from maturity
```

`help` lists every option. The rates, collateral floor and auction prices have no defaults: the person creating the
series must choose them. `batch --run` does series work too: mints, fills, sweeps, pulls, resting orders, refunds and
refreshes. It sweeps before it fills deposits. Refills trade the batcher's own ERG, so it lists
them but runs them only with `--refill`.

The client also refuses some things the contracts allow:

- A deposit while a liquidated loan is unswept, unless `--allow-unswept` is given. That loan still counts in full, so
  the depositor could pay for a loss.
- Redeeming before every loan is swept, unless `--early` is given. That gives up a share of what is still out.
- Any series whose units did not come from the pinned mint, or that runs a collateral policy, pricing rule or settlement rule it does not know. It still
  buys such a series' liquidated lots by the last resort below.

## Limits to know before using one

- **Cancelling needs a recent box.** A request or resting order is cancelled beside another box at the owner's address,
  which must be under 1,051,200 blocks old (about four years). Older boxes can be spent for storage rent without the owner.

- **An unswept loss is still in the price.** The contract cannot tell that a loan has already failed. The client check
  above helps, but a loan can default just after it. Only the protected order enforces this on chain.
- **An early repayment raises the unit price at the sweep.** Someone who deposits just before that sweep takes a small
  part of the gain.
- **The protected order needs a block builder.** Its price must match the block's exact height, and its proof covers
  the previous block's state. A wallet can post, cancel and refund one, but filling it is work for the Lithos Client.
  Until that exists, a protected deposit only waits and expires.
- **A low auction opening hurts borrowers.** If the opening price is below what the collateral is worth, the first
  buyer keeps the difference that should go to the borrower.
- **A refill needs someone willing.** Each SigUSD loan locks about 0.067 ERG at the default terms and uses up about
  0.016 of it. The series pays 2% over the oracle price to replace that, but if SigUSD trades more than about 2% under
  $1 nobody gains by selling to it. Gifts still work, and sweeps still return ERG. The premium must also cover a miner
  fee, so a very small `--erg-target` is seldom refilled.
- **A refill trusts the oracle.** If the price lags the market, the series can overpay by that lag on the ERG it buys,
  and never on more than its target at a time.
- **The liquidation reserve sets a smallest loan.** The collateral policy takes a reserve worth at most 5% of the
  repayment, because whoever liquidates keeps the reserve and the bond pays the series 105%. The default 0.05 ERG reserve
  so needs a repayment of 1 ERG. The collateral floor must also cover the repayment, the liquidation charge and the
  reserve, which asks for less. Lower `--fee-reserve` for smaller loans.
- **A bond settles by its own rule first.** The rule pays the series 105% and returns the rest to the borrower, so most
  lots reach the slot as currency. Collateral that needs a buyer is offered for 1,440 blocks from maturity before it can
  reach the slot, which then auctions it again.
- **Keep the auction floor under 105%.** After the bond's own rule, a lot is rarely worth more than that. With a higher floor it
  waits for the fallback, and the final sweep waits with it. The client notes this when a series is created.
- **A bought bond needs at least the series' own liquidation reserve** (term 4). The reserve pays whoever liquidates. It is
  at least 0.005 ERG, and may be worth at most 5% of a repayment, so the smallest loan any series can make repays 0.1 ERG.
- **One transaction at a time spends the pool.** Deposits, loans and sweeps of one series queue behind each other,
  chained through the mempool or one per block.
- **No loan size cap.** One loan can use the whole pool up to the lending cap, and its default falls on every holder.
- **Extra ERG in a bought bond is not counted.** A seller chooses the liquidation reserve in the bond they sell, so
  entry prices count at most the series' own reserve term.

## Rules a series chooses

A series fixes three expressions when it is created, and nothing changes them later.

- **Collateral policy:** which loans it accepts as covered.
- **Pricing rule:** the least a loan must repay. The default is the rate curve above. Under any rule, a loan repays at
  least its price and its costs, and lending stops at the cap.
- **Settlement rule:** what a liquidated lot sells for and what the borrower gets back. The default is the auction above.
  The contract does not check another rule's prices, so a bad one can lose the lot.

`create-series` always uses the defaults, and `series <id>` names the ones a series runs. Deposits, redemptions and sweeps
are the same in every series.

**Last resort.** If the settlement rule never sells a lot, anyone can buy it without the rule once the auction's expiry and
fallback have passed. They pay the currency in it plus an extra that falls from the opening price to nothing over 21,600
blocks. The borrower gets nothing on this path. `buy-slot` uses it only when it does not know the series' rule.

`EXP_Series_FlatRatePricing` and `EXP_Series_OracleSettlement` are experiments that show other rules work. The client does not
offer them. [Section 8.8 of the specification](SIGMAFI-ZC-SERIES-POOLS-SPEC.MD#88-pricing-and-settlement-rules) has the
layout and limits.

## Live test

`sbt livetest-series` runs the whole life of a series on mainnet from one wallet. See the
[README](../README.MD#series-pool-live-test).
