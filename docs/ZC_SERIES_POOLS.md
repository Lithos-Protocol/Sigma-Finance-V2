# ZC Series pools

A series is a closed fund with one currency and one maturity at a time. It ends after its maturity, or renews into another cycle. Lenders pool cash, the pool lends it to ordinary
ZC Standard orders (or buys live bonds from asks), and holders share what comes back. Its units are fungible and
transferable.

These are the production candidates for Product 1 of [the specification](SIGMAFI-ZC-SERIES-POOLS-SPEC.MD). ERG series
ran from mint to close on mainnet on 23 and 25 December 2026. On the current contracts they did so again on 31 December, with resting deposits,
loans that were repaid, and a default that was sold, pulled and swept. Renewal and SigUSD series are tested
offline only. Outside reviews are done, and the pins are frozen once the live tests have passed on them. Every tree and hash is in
[the reference](ZC_SERIES_POOLS_REFERENCE.md); test coverage is in [TESTING.md](../TESTING.md#series-pools).

## Contracts

Sources are in [`contracts/bonds/series`](../contracts/bonds/series). Each file's header is the authoritative
schema for its box.

| Contract | Role |
|---|---|
| `ZC_Series_PoolMint` | The request that starts a series. Anyone mints it for the fee; only its creator cancels it |
| `ZC_Series_PoolGuard` | The pool box. Runs one of seven pinned operations from context variable 0 |
| `ZC_Series_FillPrimary` | Operation 0: fill a standard order |
| `ZC_Series_BuySecondary` | Operation 1: buy a live bond unit from an ask |
| `ZC_Series_DepositRedeem` | Operation 2: deposits and redemptions, direct or up to 12 resting orders at once |
| `ZC_Series_SweepSlots` | Operation 3: return up to 12 finished loans to the pool |
| `ZC_Series_Refresh` | Operation 4: renew a pool box older than 525,600 blocks for at most 0.01 ERG |
| `ZC_Series_RefillErg` | Operation 5: sell a SigUSD pool ERG for its SigUSD, or give it ERG |
| `ZC_Series_Renew` | Operation 6: open a renewing series' withdrawal window, or start its next cycle |
| `ZC_Series_BondSlot` | One loan in custody. Settles it and sells collateral in parts |
| `ZC_Series_PoolIntent` | A resting deposit or redemption a batcher fills |
| `ZC_Series_LithosOrder` | A protected deposit, filled only in a Lithos miner's block, beside a proof that every loan was live a block before |
| `ZC_Series_CurvePricing` | The default pricing rule: the least a loan repays |
| `ZC_Series_UnitClaim` | Run by a lend offer, not by the pool: proves what units repay, so that the offer can buy them |
| `ZC_Series_AuctionSettlement` | The default settlement rule: how collateral the loan's own sale left over sells |

Each market (ERG, SigUSD) has its own trees and shares one template per contract. Nothing in the bond, order, ask
or vault contracts changed for pools, except that a lend offer now names a rule for buying units.

## Boxes

**Pool.** Tokens are the reserve of units (more than half of the 2 × 10^15 + 1 issued, which is what proves the box
genuine), the reserve of slot tokens, then any SigUSD.

| Register | Content |
|---|---|
| R4 `Coll[Long]` | Loans not swept: count, repayments, prices paid, slopes, counted reserves |
| R5 `Coll[Long]` | The 30 terms below, then up to 8 parameters for the series' own rules. Only a renewal changes any: 2, 6, 22 and 29 |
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
| 18, 19, 20 | Blocks for the auction's price to halve, last block of the floor, fallback to nothing | Halving ≤ expiry; expiry and fallback together ≤ 180 |
| 21 | Most collateral tokens | 1 to 30 |
| 23 | Fixed charge per loan, in the lending currency | 0 to 10^12 raw units |
| 24 | Liquidation charge, of the repayment | 0 to 5,000 bps |
| 25 | ERG up to which the pool buys ERG with its SigUSD | 0 to 100 ERG; 0 in an ERG series |
| 26 | Premium over the oracle price it pays for that ERG | 0 to 1,000 bps; 0 in an ERG series |
| 27 | Cycle length `L` | 0 for a series that closes, else at most `4 × (M - K)`, and at least `(M - K) + 2W + 180 + expiry + fallback + 720` |
| 28 | Withdrawal window `W` | At least 720 blocks; 0 without cycles |
| 29 | End of the open window | 0 at the mint and while the series runs |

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

**Defaults.** The loan's own sale comes first, the same as for any other lender: the bond's vault sells the collateral in parts until 110% of the repayment is
raised, and the borrower gets the rest ([SigmaBonds.MD](../SigmaBonds.MD#liquidation-rules)). The series can pull the vault once that is done, or once its price has
fallen to 110% with collateral left. For the second it runs the vault's sale rule in the vault's variable 8.

- **Cash comes in at the pull:** all ERG in an ERG series, or in a SigUSD series only SigUSD, with at most 0.01 ERG beside it that goes to the series.
- **Anything else is sold by the series,** in parts and only for its own currency. The price of the lot starts at what the cash in it is short of the opening (110%), halves every 60
  blocks down to its share of the floor (`missing × floor / opening`), stays there until the expiry (block 90), then falls in a straight line to nothing (block 180).
- **The series keeps all of it.** The borrower was paid in the loan's own sale, so nothing here concerns them.

A part is 0.01% of the lot or more, costs that share of the price rounded up, and takes the same share of each thing, rounded for the series. An NFT goes only with everything left.
While it sells, the slot's R4 holds what is left in billionths and R5 the currency it held at the start, each as 8 bytes.

## Series that renew

A series minted with a cycle length keeps one unit token and runs again after each maturity.

1. **Loans end.** Each is repaid or sold and swept. Holders may redeem from `M`, as in any series.
2. **The window opens.** With no loan left, anyone runs `ZC_Series_Renew`. Term 29 becomes the height the window ends: `W`
   blocks after the transaction, or up to 8 more so that a signed one can land later.
3. **The next cycle starts.** From that height anyone runs it again. `M` and `K` move by the fewest whole cycles that leave
   `W` blocks before the new `K`, and terms 22 and 29 return to 0. The contract works the dates out, so nobody chooses them.

Each step pays its sender at most the sweep fee. Units, slot tokens, rules and all other terms stay the same. A pool with less
cash than its smallest loan, or fewer circulating units than a mint allows (10^8 in ERG, 10^9 in SigUSD), does not renew, and its holders redeem.

**How long money is held.** Someone who stays is in for one more cycle. The bounds on `L` leave room for the slowest default:
180 blocks for a loan's own sale, then the series' auction, with a day to spare. If nobody settles the loans or renews in
time, a cycle can be skipped. The longest lock is then `L + (M - K) + W`.

**Rules for clients and batchers**

- Pull, sweep, fill waiting redemptions, then open the window. When it ends, fill waiting redemptions again, start the next
  cycle, fill deposits, then lend. **The contract cannot see a resting redemption**, so never start a cycle past one that
  can be filled.
- A resting deposit must expire at or before the current `K`. A later one could fill in a cycle its owner did not choose.
- Keep a resting deposit short: 30 blocks, and 60 at most. A batcher who holds units can fill it before sweeping a loss, and its
  minimum does not catch that. SigmaFi.app, the CLI and the Lithos Client all do this. A protected deposit may rest until the cutoff.
- The units are named `ZC Pool Series #3FA2C1`, with the start of the slot token's id
  ([Names](ZC_STANDARD_OFFCHAIN.md#names)). Show that code wherever a pool is named.
- To check a renewed pool against its mint request, compare every term except 2, 6, 22 and 29. The pool contract vouches
  for those. A series with no cycle length must match in full.
- Always show the next date to leave, what happens if the holder does nothing, and the longest lock.
- The unit's description gives the cycle length as `"renews"` and no dates, since they change.

## Closing early

Whoever holds **every** unit may end a series at any height while no loan is out (`close-series`). It burns all units and slot
tokens and pays out everything in the pool. It must be a direct withdrawal: a resting redemption still waits for `M`. Any
other holder, even of one unit, makes closing wait for maturity.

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
create-series --capital 100 --term 43200 --rates 4:10:50 --collateral-floor 150
mint-series <request id>
series                                     every open series
series <series id>                         its terms, loans and resting orders
deposit-series <series id> --amount 10     add --queue to leave it for a batcher
lend-series <series id> --order <order id>       or --ask <ask id>
sweep-series <series id>
pull-slot <slot id>                        after a default, once the loan's own sale is over or down to 110%
sales                                      everything on sale now, from loans, share vaults and series
buy-slot <slot id>                         buy what a series auctions; --percent or --pay for a part
refill-series <series id>                  sell a SigUSD series the ERG its loans need
redeem-series <series id>                  from maturity
renew-series <series id>                   open a renewing series' window, or start its next cycle
close-series <series id>                   end it early, holding every unit
```

`create-series --renews 21600 --window 2160` makes a series that renews. `help` lists every option. The rates and the collateral floor have no defaults: the person creating the
series must choose them. The auction defaults to what lend offers ask for: 110%, 80%, 60 blocks to halve, 90 and 90. `batch --run` does series work too: mints, fills, sweeps, pulls, renewals, resting orders, refunds and
refreshes. It starts the sale of a series' unpaid loans like any other, and takes a lot nobody bought
once it is free, so that the series can go on. It sweeps before it fills deposits. Refills trade the batcher's own ERG, so it lists
them but runs them only with `--refill`.

The client also refuses some things the contracts allow:

- Starting a cycle while a resting redemption can be filled, and a resting deposit that outlives the cutoff.
- A deposit while a liquidated loan is unswept, unless `--allow-unswept` is given. That loan still counts in full, so
  the depositor could pay for a loss.
- Redeeming before every loan is swept, unless `--early` is given. That gives up a share of what is still out.
- Any series whose units did not come from the pinned mint, or that runs a collateral policy, pricing rule or settlement rule it does not know. It still
  buys such a series' liquidated lots by the last resort below.

## Selling units to lend offers

Before maturity the only way out of a series is to sell its units. Any fixed-price ask does it: `sell <series id> --amount <raw units> --price <total>`.
A person can `buy` it at any time. A lend offer that takes pooled units, which is the default, can buy it **from the deposit
cutoff until maturity**.

**Why only then.** Until the cutoff a new deposit shares the interest of loans already made. After it no unit is issued, and
every loan must earn more than it costs the pool. So without a default, what a unit repays can only stay the same or rise. Three exceptions: a SigUSD pool
that buys ERG, a renewing pool that pays for opening its window, and a pool box unmoved for two years, which may pay up to 0.01 ERG for its refresh.

**Which pools.** A pool lends on after its units are sold, on terms its creator chose. So an offer buys only from a pool whose terms meet these limits,
since the mint itself allows an auction that gives a loan's collateral away:

| Pool term | At least |
|---|---|
| Liquidation reserve (4), collateral floor (5), oracle age (8) | The offer's own |
| Auction opening (16) and floor (17) | **Exactly** 110%, and 80% of the repayment. A higher opening would keep other buyers out until the lot is free |
| Blocks for the price to halve (18) | 60 |
| Last block of the floor (19) and fallback (20) | 90 blocks each, the longest the mint allows together |

Two terms have a most instead. The pool's oracle age (8) may be 720 blocks, since it is also the oldest price the pool lends on. And in a pool that
renews, the maturity after the next one must fit the offer's longest term, since a holder who misses the window stays for a cycle.
**A renewal started so late that it skips a cycle can still pass that limit.**

After the fallback a lot is free to anyone. Before that it was offered down to 110% in the loan's own sale, then for six hours here, three of them at 80% or above. The limits do not promise that there is a buyer.

`create-series` and `sell` say so when a series misses a limit that is the same for every offer. Units of any series can still be sold to a person.

**What an offer counts**

| Part | ERG series | SigUSD series |
|---|---|---|
| Cash | The box's ERG less 0.001 | Its SigUSD |
| Each counted loan | Repayment + counted reserve + 0.002 ERG, which a sweep returns | Repayment |
| Taken off | The sweep fee, if the pool renews: whoever opens its window may keep it before anyone redeems | What the pool can still pay for ERG up to its target, until it stops lending |
| Not counted | | Its ERG |

A loan counts when its bond is live and passes what the offer asks of a bond: a ratio at least the offer's floor, an oracle age at least the
offer's, a reserve at least the offer's and at most 5% of the repayment, and collateral worth its own ratio now. Any other loan counts as nothing.
Money of a repaid loan counts only once it is swept.

**The transaction.** As a purchase of shares, with these changes to the offer's input:

| Variable | Content |
|---|---|
| 1 | The unit rule's bytes, in place of the collateral policy |
| 3 `Int` | The pool's data-input index `P` |
| 4 `Coll[Byte]` | The serialized mint request, whose id is the series id |
| 6 | Absent |
| 8 `Coll[Long]` | The claim: repayment of all units (at most the sum above), units in circulation, maturity |
| 9 `Int` | `M`, the number of loans counted |

Data inputs from `P`: the pool, the USD oracle pool, the `M` counted slots, their `M` bonds in the same order, then **every other
slot of the pool**. Counted slots go by increasing bond asset id and the others by box id, both read as signed numbers, as
`byteArrayToBigInt` does. The slots together must match the pool's count, repayments, prices and slopes, so none can be left out silently.

- The units go to the offer's owner with the offer's id in R7. The owner redeems them, and in a series that renews must do so in the
  withdrawal window or stay in for another cycle.
- **A loan can still go bad just after the purchase,** as a bond can.
- **Loans with equal totals,** most simply two with the same price, repayment and start, cannot be told apart. If one is repaid and swept in the same block as the
  purchase, it can be counted in place of the other, a bad one. It needs both loans, and the gain is at most what the bad one lost.
- **After about four years** offers stop buying a renewing series' units, since its mint request is then too old to prove anything. People still can.
- **A SigUSD pool can refill more than once.** Only the ERG it can buy now is taken off. Loans made after the purchase use ERG and reopen the gap. The ERG
  stays with the holders, so what they lose by it is the premium. At the worst terms a pool can have, a 5% reserve and a 10% premium, up to about 5.5% of the SigUSD
  an offer counted comes back as ERG instead, with every loan repaid. Holders carry that ERG's price until they redeem.
- An offer buys no units of a series on other rules than the defaults.

## Limits to know before using one

- **Cancelling needs a recent box.** A request or resting order is cancelled beside another box at the owner's address,
  which must be under 1,051,200 blocks old (about four years). Older boxes can be spent for storage rent without the owner.

- **An unswept loss is still in the price.** The contract cannot tell that a loan has already failed. The client check
  above helps, but a loan can default just after it. Only the protected order enforces this on chain.
- **An early repayment raises the unit price at the sweep.** Someone who deposits just before that sweep takes a small
  part of the gain.
- **Only a Lithos miner's block fills the protected order.** Its price must match the block's exact height, and its proof covers
  the previous block's state. A wallet can post, cancel and refund one, but filling it is work for the Lithos Client. Other block builders can write an order of their own.
  Until that exists, a protected deposit only waits and expires.
- **Open the auction at 110% or more.** The loan's own sale stopped there. With a lower opening, a lot whose cash already reaches it is free from the start.
- **A refill needs someone willing.** Each SigUSD loan locks about 0.067 ERG at the default terms and uses up about
  0.016 of it. The series pays 2% over the oracle price to replace that, but if SigUSD trades more than about 2% under
  $1 nobody gains by selling to it. Gifts still work, and sweeps still return ERG. The premium must also cover a miner
  fee, so a very small `--erg-target` is seldom refilled.
- **A refill trusts the oracle.** If the price lags the market, the series can overpay by that lag on the ERG it buys,
  and never on more than its target at a time.
- **The liquidation reserve sets a smallest loan.** The collateral policy takes a reserve worth at most 5% of the
  repayment, because whoever liquidates keeps the reserve and a default brings the series 110% at most. The default 0.05 ERG reserve
  so needs a repayment of 1 ERG. The collateral floor must also cover the repayment, the liquidation charge and the
  reserve, which asks for less. Lower `--fee-reserve` for smaller loans.
- **A default takes under 12 hours,** as long as someone sends each step: at most 152 blocks for the loan's own sale to reach 110%, then at most 180 here. A lot may sell for
  less than it would in a longer auction when few buyers are watching, and at the end for nothing.
- **Someone who deposits while a lot is on sale** shares what it brings. The client refuses deposits then.
- **A bought bond needs at least the series' own liquidation reserve** (term 4). The reserve pays whoever liquidates. It is
  at least 0.005 ERG, and may be worth at most 5% of a repayment, so the smallest loan any series can make repays 0.1 ERG.
- **One transaction at a time spends the pool.** Deposits, loans and sweeps of one series queue behind each other,
  chained through the mempool or one per block.
- **No loan size cap.** One loan can use the whole pool up to the lending cap, and its default falls on every holder.
- **A SigUSD series cannot sell a large default for what it is worth,** since it is only paid in SigUSD and little of it is for sale. From about $12,500 of loans at
  130% collateral, defaulting can cost a borrower less than repaying. The client warns lenders and depositors once a series is owed more than 30% of the SigUSD in the
  largest pool, or 45% with a collateral floor of 150% or more ([rule](ZC_STANDARD_OFFCHAIN.md#sigusd)). It does not stop them.
- **Extra ERG in a bought bond is not counted.** A seller chooses the liquidation reserve in the bond they sell, so
  entry prices count at most the series' own reserve term.

## Rules a series chooses

A series fixes three expressions when it is created, and nothing changes them later.

- **Collateral policy:** which loans it accepts as covered.
- **Pricing rule:** the least a loan must repay. The default is the rate curve above. Under any rule, a loan repays at
  least its price and its costs, and lending stops at the cap.
- **Settlement rule:** what a liquidated lot sells for, and in which parts. The default is the auction above.
  The contract does not check another rule's prices, so a bad one can lose the lot.

`create-series` always uses the defaults, and `series <id>` names the ones a series runs. Deposits, redemptions and sweeps
are the same in every series.

**Last resort.** If the settlement rule never sells a lot, anyone can buy it without the rule once the auction's expiry and
fallback have passed. They pay the currency in it plus an extra that falls from the opening price to nothing over 2,160
blocks. The borrower gets nothing on this path. `buy-slot` uses it only when it does not know the series' rule.

`EXP_Series_FlatRatePricing` and `EXP_Series_OracleSettlement` are experiments that show other rules work. The client does not
offer them. [Section 8.8 of the specification](SIGMAFI-ZC-SERIES-POOLS-SPEC.MD#88-pricing-and-settlement-rules) has the
layout and limits.

## Live test

`sbt livetest-series` runs the whole life of a series on mainnet from one wallet. See the
[README](../README.MD#series-pool-live-test).
