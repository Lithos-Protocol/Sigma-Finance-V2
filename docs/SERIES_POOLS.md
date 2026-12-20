# Fixed-maturity series pools

Experimental ERG and SigUSD extension to the [ZC Standard](../SigmaBonds.MD).
[Contract sources](../contracts/bonds/pools/) · [Compiled pins](SERIES_POOLS_REFERENCE.md) ·
[Offline tests](../TESTING.md#experimental-series-pools)

A pool lends one currency against one collateral policy until a fixed maturity `M`.
The lender holds a transferable share in the pool's eventual proceeds. Borrowers use the
existing order, bond and settlement contracts. A pool can also buy a whole live bond from
an ask. It does not acquire fractional or auction-vault shares.

This guide covers **cash-only subscriptions** with a protected fundraising window.
For immediate lending and deposits during active loans, see
[continuous series pools](CONTINUOUS_SERIES_POOLS.md) and their separate script pins.

## What a lender owns

| Asset | Supply | Where it goes |
|---|---|---|
| Series share `L` | `2N + 1`, where `N = 10^15` | At most `N` circulate. Each is the same pro-rata claim in this pool. |
| Slot token `A` | `Long.MaxValue` | One per unswept position. The pool keeps the rest. No holder needs one. |
| Standard bond asset | Three per underlying order | Two stay in the bond or its settlement vault. The slot holds the third until claim. |

**Trade `L` by token ID.** Its ID is the spent mint request's box ID. A transfer, split, AMM
trade or gift of circulating units needs no slot, pool input, identity check or holder registry.
The buyer can redeem under the same rules as the creator. An AMM's own liquidity receipts
are a different asset again. A second pool has a different `L` even with identical dates and
terms. For deep markets, direct liquidity to a small set of verified series on the
[21,600-block maturity grid](ZC_STANDARD_OFFCHAIN.md). The grid is client policy.

A client must verify the issuing request's script against the market's mint pin and find
the guard with `(L, reserve > N)` at position 0. Check the immutable terms, policy and
script hashes. Resolve the exact policy before accepting deposits. A name, a date or a
guard address alone says nothing about a pool's origin. Use `S = 2N + 1 - reserve` as the
outstanding share count. Using total issuance in a per-share valuation would
include the pool's locked reserve.

**Exit timing matters.** Until maturity and the last sweep, an early exit needs a willing
counterparty. The AMM price can differ from eventual proceeds. Each market needs liquidity and an
unwind plan. Units sitting in a DEX still participate in `S`. Closing the pool requires all
remaining units, so permanently locked, lost or independently burned shares can prevent
the last close. Other holders can still return their own shares for a partial redemption.

## Fundraising and reopening

The creator sets the first lending height `H`, the exclusive deposit cutoff `K`,
the maturity `M` and the minimum remaining loan duration `Dmin`.
The mint enforces `mint height < H < K <= M - Dmin`. Choose `H` far enough ahead
to let subscribers fund their intents and a batcher execute them.

| Inclusion height | Deposits | New loans and purchases | Redemption |
|---|---|---|---|
| Before `H` | Open | Closed | Closed |
| `H` through `K - 1` | Only when entirely in cash | Open | Closed |
| `K` through `M - Dmin` | Closed | Open | Closed |
| After `M - Dmin` and before `M` | Closed | Closed | Closed |
| From `M` | Closed | Closed | After the final sweep |

The guard checks both purchase paths at `H`. The first purchase closes deposits.
Every purchase increments the unswept count. Repayment into a standard vault, pulling
collateral and completing an auction all leave the pool's counters untouched. Only the
last sweep restores `R4 = (0, 0, 0)`. If cash is positive and the cutoff has not
passed, a deposit can now spend that successor without an extra transaction to reopen.
The next purchase closes deposits again. This rule needs no portfolio scan or new
state flag. Share transfers and AMM trades remain independent of the schedule.

For example, if a pool has 1,000 outstanding shares and the last sweep brings its
cash to 1,040 ERG, a deposit of 104 ERG buys 100 shares. If the sweep instead leaves
800 ERG, that deposit buys 130 shares. Neither deposit can execute before the sweep.

## Genesis and authentication

1. The creator's ordinary posting transaction issues all `9,223,372,036,854,775,807` units
   of `A` into the request at `EXP_SeriesPoolMint`. Use a dedicated ID from the posting
   transaction's first input. The request holds `(A, Long.MaxValue)` first, followed by
   the SigUSD seed only in the token market. Encode token quantities losslessly in clients.
2. Anyone can open the pool in one transaction with the request at `INPUTS(0)`. It
   issues exactly `2,000,000,000,000,001` units of `L`. Output 0 pays the creator the seed
   shares and copies the EIP-4 fields. Output 1 starts the guard with all remaining shares,
   all slot tokens and all seed capital. With zero issuance, cancellation needs another
   input under the creator's script.
3. On each purchase the guard releases exactly one `A` into the new slot. The slot
   preserves it through pull, sale and refresh. Only a sweep returns it. At all times
   `pool.A = Long.MaxValue - unsweptCount`. Terminal redemption burns both reserves.

The two supplies answer different questions. The majority of `L` authenticates the unique
guard. Anyone can copy a slot's script and registers, so each accounting entry also needs
a unit of `A`. Ergo checks the per-ID output total with checked addition and only permits a
new issuance under the first input ID. Holding the full signed-Long maximum proves there
are no extra units to put in a copy. See the node's
[asset aggregation](https://github.com/ergoplatform/ergo/blob/master/ergo-wallet/src/main/scala/org/ergoplatform/wallet/boxes/ErgoBoxAssetExtractor.scala#L22-L39)
and [transaction validation](https://github.com/ergoplatform/ergo/blob/master/ergo-core/src/main/scala/org/ergoplatform/modifiers/mempool/ErgoTransaction.scala).
The extra token has no effect on share issuance and imposes no 8,192-position limit.

### Request and pool layout

All numbers below are raw units. `m = 1,000,000` nanoERG. Hashes are Blake2b-256.
On posting a request or intent, disclose the owner tree in input 0 variable 64
(`Coll[Coll[Byte]]`) if no output already carries it. This makes the intended recipient
resolvable from an unconfirmed transaction. It is a client convention.

| Register | Mint request | Pool |
|---|---|---|
| R4 | Creator tree hash, `Coll[Byte]` | `Coll[Long](unsweptCount, F, P)`, initially all zero |
| R5 | The 23 terms below, `Coll[Long]` | Same |
| R6 | Policy expression hash, `Coll[Byte]` | 96 bytes, policy hash then slot tree hash then intent tree hash |
| R7 | `Coll[Long](mintFee, initialErgReserve)` | Absent, including on refresh |
| R8 | `Coll[Coll[Byte]](name, description, decimals)` | Absent |

The mint binds both tree hashes into R6 to avoid a compilation cycle. Operations compile
first. The guard pins their expression hashes. The slot and intent pin the guard. The mint
pins all three and enforces the initial R6. The guard preserves it byte for byte.

- **ERG** — Fund the request with `seed + 2m + mintFee`. One floor goes to each output.
  Set `initialErgReserve = 0`. Minimum seed is 0.1 ERG. Each seed nanoERG gets one raw share.
- **SigUSD** — Fund `initialErgReserve + m + mintFee`, including an ERG reserve of at least
  `m`. Minimum seed is 1,000 raw units (10 SigUSD). Each raw unit gets 1,000,000 raw shares.
- The examples use 9 and 8 decimals respectively so one displayed seed unit buys one
  displayed share. The mint enforces the request's metadata, leaving the display convention
  to clients. Both seeds must fit the circulating cap. Mint fee is at least `2m`.
- Pool tokens in order are `(L, reserve)`, `(A, Long.MaxValue - unsweptCount)`, then
  `(SigUSD, cash)` only when positive in the token market. In ERG pools `cash = value - m`.
  In SigUSD pools the ERG balance funds execution separately.

| R5 index | Term and constraint |
|---|---|
| 0, 10, 11 | Base, kink and full-utilization rates, nondecreasing from 0 to 1,000,000 bps |
| 1, 2, 6 | Minimum duration `Dmin` of at least 30 blocks, maturity `M` within Int height and exclusive deposit cutoff `K <= M - Dmin` |
| 3, 4 | Fill fee of at least `2m`, nonnegative liquidation fee reserve for new bonds |
| 5, 8 | Positive collateral floor in bps, maximum oracle age of 1 to 100,000 blocks |
| 7, 13 | Minimum purchase and minimum deposit, each at least one currency unit |
| 9, 12 | Utilization kink in 1 to 9,999 bps and cap from kink to 10,000 bps |
| 14, 15 | Slot pull and sweep fees, at least `2m` each |
| 16, 17 | Auction opening and floor in bps, `0 <= floor <= opening <= 1,000,000` |
| 18, 19, 20 | Fall duration, expiry and fallback duration in blocks, each 1 to 1,000,000. Expiry must cover the fall. |
| 21 | Maximum number of collateral tokens at purchase, 1 to 30 |
| 22 | First lending height `H`, strictly after mint and strictly before `K` |

This mint requires 23 terms. The continuous mint uses indices 0 through 21 and a
different registry. Select the family by the mint pin before interpreting the terms.

## Spending the pool

On `EXP_SeriesPoolGuard`, variable 0 holds the serialized operation expression. Purchases
also supply the collateral policy in variable 1. Both execute with the guard as `SELF`,
as independent top-level expressions. In the standard ERG/SigUSD policy, R5(5) and R5(8)
have the same meaning as on a `LendOffer`. The policy requires the matching liquidation
rule, borrower cover terms and a fresh USD oracle data input.

Only one input at this guard script is allowed. Inputs at the pinned slot script are
permitted only for a sweep, and inputs at the pinned intent script only for liquidity.
Indices below are `Int`. Each transaction with a successor preserves the script and
terms and keeps the share and slot reserves consistent with R4.

| Op | Additional guard variables | Transaction layout |
|---|---|---|
| 0 · FillPrimary | 2 and 3 absent, 4 pool output | Input 0 is the standard order or priced order. Outputs 0, 1, 2 are slot, bond and borrower payment. Pool output starts at index 3. |
| 1 · BuySecondary | 2 ask input, 3 live bond data input, 4 serialized origin box bytes, 5 slot output, 6 pool output, 7 seller output | Authenticate the original issuance and live two-unit bond. The one-unit seller payment has the ask's owner script, R4 = ask ID, R5 = 1L. Use the amount actually paid. |
| 2 · DepositRedeem | 4 pool output, absent only on terminal burn | Direct spends or 1–12 intents for this pool and action. Pay each intent in filtered input order at outputs 0 through K−1. |
| 3 · SweepSlots | 4 pool output | Consume 1–12 slots in any mix of ready and directly repaid positions. The latter each need the matching settlement vault. |
| 4 · Refresh | 4 pool output | Preserve tokens and state. Check age, new creation height, floor and bounty. |

### Purchases and rates

From the lending start, both purchase paths check exact series maturity, minimum time
remaining, minimum price, collateral count cap, policy and post-purchase utilization limit. A mode-2 priced
order can select `M` inside the borrower's window. The issuer still checks its own price
and optional fill guard. Primary issuance uses one order per transaction.

Each purchase adds one to the count, repayment to face `F` and purchase price to
principal `P`. A new slot gets at least `2m + pullFee + sweepFee`. The maximum ERG debit
is that funding plus the fill fee, plus the new bond's fee reserve on primary only,
plus the ERG price or the permitted box value on a token purchase. For SigUSD the token
debit must equal the price exactly. The LP reserve stays unchanged.

With post-trade cash `C`, utilization in bps is `u = 10000 P / (C + P)`. Interpolate the
annual rate between base and kink, then kink and full utilization. Use the exact fraction
`Y/W` through both segments. With `B = 10000 × 262800`, `D = M - HEIGHT` and
`Q = B × W + Y × D`, accept a purchase only when

```text
repayment × B × W >= cost × Q
cost = price + fillFee   (ERG)
cost = price             (SigUSD)
```

### Deposits and withdrawals

Direct and batched deposits require all three R4 entries to be zero, positive cash
and inclusion before `K`. Calculate the shares `s` for each deposit `d` using the same
pre-transaction cash `C` and outstanding shares `S`. The rate curve only prices purchases.

```text
s = floor(d × S / C)
```

Each allocation must be positive. The guard releases exactly the calculated amount
for a direct deposit or the sum of the individual floors for a batch. A direct
signer chooses the recipients. If all lending currency is lost, the current pool
cannot reopen at a zero price. Holders can still redeem any remaining ERG at maturity.

**SigUSD deposits also replenish the ERG reserve.** For each allocation, the pool
must gain at least `ceil((pool.value - m) × s / S)` nanoERG, calculated before the
deposit. The delivery floor is separate. This keeps the ERG backing per share from
falling when new shares enter circulation. In a batch the pool must receive at least
the sum of the individual ceilings. A direct signer can contribute more.

Redemptions start at `HEIGHT >= M` only when R4 is all zero. For `u` returned shares,
the pool may pay out at most `floor(C × u / S)` in currency. SigUSD holders also receive
their proportional share of ERG above the floor. Partial returns replenish the LP reserve.
Direct signers must verify their own recipients and amounts. Intent payouts are individually
enforced. In the final batch, the last intent receives the remaining rounding dust and the
box floor. A close has no successor and must consume and burn every share and slot token.

**Intent layout.** `EXP_PoolIntent` holds R4 owner hash, R5 verified `L` ID, both byte
collections, and R6 `Coll[Long](action, minOut, fee, expiryHeight)` with fee at least `2m`.
An ERG deposit (0) lends its value less the fee and one delivery floor. A SigUSD deposit
carries only SigUSD as tokens. Its value above the fee and delivery floor is the maximum
ERG contribution the owner authorizes. Reject an insufficient budget and return any
unused amount to that owner. A redemption (1) carries only `L`. Tag each payment to the
owner with the intent box ID in R4, respect the minimum and return unused ERG net of the fee.
A co-spend at the owner script can cancel. From expiry, anyone can use intent variable 0
to select a tagged refund returning all tokens and at least `value - fee`.

## Bond custody and recovery

`EXP_PoolBondSlot` has R4–R6 EIP-4 byte collections on primary issuance and empty byte
collections on secondary purchase or after pull. R7 is `L` as bytes. R8 is a ten-Long
vector with face, purchase price, terms 14 through 20, then auction start (initially
zero). R9 is a Byte. The slot remains included in all three pool counters until sweep.

| State | Assets in order | Allowed transitions besides refresh |
|---|---|---|
| 0 · holding | One bond unit, one `A` | Pull into 1 or 2, or sweep a repayment directly |
| 1 · auction | One `A`, then the vault's proceeds | Sell the lot and move to 2 |
| 2 · ready | One `A`, then any positive SigUSD cash on token pools | Sweep into the guard |

- **Pull** with slot variable 0 selecting its successor. Both pull routes require
  the pinned `BondVault` holding two units of the right bond and the burn of all three.
  This distinguishes a settlement from the borrower's Extinguish path. Repayment goes
  to ready. Liquidation opens an auction for any non-currency tokens or, on SigUSD,
  ERG above `m + sweepFee`. Other liquidations go straight to ready.
- **Sell** with slot variable 0. The auction starts within the last eight blocks.
  The target falls linearly from opening to floor and holds through expiry. If held
  cash already covers the floor, the required *additional* payment instead falls
  from opening to zero. After expiry, the total target falls from floor to zero over
  the fallback interval. Buyers must add at least one raw unit through its last block.
  After that any remaining lot can clear for zero. Held currency always stays in the
  slot. Competing buyers and timely settlement matter for recovery.
- **Sweep** with slot variable 1 identifying the guard input. Sum every slot's actual
  cash and residual ERG, including released floors and overpayments. Deduct at most the
  sweep fee and, on direct repayment, the pull fee. Restore one `A` per slot and
  subtract the exact count, face and purchase prices. The direct route saves a transaction.
- **Refresh** with slot variable 9 or pool op 4. The old creation height must be below
  `HEIGHT - 525600`, the new one in `(HEIGHT - 1000, HEIGHT]`. Keep at least `m` plus
  any unpaid slot fees, preserve the tokens and registers and take at most 0.01 ERG.
  A refresh cannot change the ERG auction pricing mode. When several inputs use the
  same slot tree, each non-sweep successor must be at its input's own index.

## Economic limits and client priorities

**The rate is a purchase threshold.** Idle funds earn nothing. Fixed execution fees,
liquidation proceeds and the time until the last sweep all affect realized returns.
For example, at 10% annual simple yield with 21,600 blocks left, a 0.1 ERG principal
and 0.005 ERG fill fee require about 0.105863014 ERG of repayment. Even with full
repayment and recovery of the liquidation reserve and box floors, taking both
0.002 ERG slot fees leaves a loss of about 0.003137 ERG. Set a meaningful minimum
fill for the term and fee schedule. A SigUSD pool also needs a funded ERG balance.
Repayment replenishes the liquidation reserve but repeated fills still consume ERG.

**Reopening is conditional.** One unswept slot keeps deposits closed. A repayment
or completed auction elsewhere cannot change the share price used to issue new shares.
It still counts toward utilization until swept. If a new purchase follows the last
sweep immediately, the pool can resume lending before another subscription executes.
Clients should show pending recoveries and the cutoff. A batcher can prioritize waiting
intents between the last sweep and the next purchase. Owners can cancel waiting intents
or use the expiry refund. Every remaining lot needs someone to transact even after fallback.

## Offline evidence

The [compiler](../src/main/scala/org/lithosprotocol/sigmafi/standard/SeriesPoolContracts.scala)
uses the project's V6 mock context, Scala 2.12.18 and Appkit 6.0.0. Four ErgoTree v3
contracts share their respective templates across markets. Five operations per market
include one common refresh expression. The [registry](../src/main/resources/series-pools/contracts.tsv)
contains compilation trees. For expression variables use their serialized `valueBytes`.

The [signed specs](../src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/) include
the standard collateral policy, real order, bond and settlement scripts, a mode-2 window,
a full mint-to-close chain and the [ErgoDEX native pool tree](../src/test/resources/series-pools/ergodex-native.hex)
from box `730d34e5a5a74ad10dab2f5be7ec46968b5ad7643d7fecf297977955a3ab1690`.
The exchange test seeds synthetic ERG/share reserves. A buyer acquires shares, sells half
back before maturity, then redeems the balance. The script rejects one unit above the
quote in each direction. The pool rejects redemption one block early. No public market
or liquidity is implied.

Selected observed Appkit costs from `SIGMAFI_COST`, with a 1,000,000 signing limit.
These are fixture measurements. See [reproduction steps](../TESTING.md#experimental-series-pools).

| Signed transaction | ERG | SigUSD |
|---|---:|---:|
| Mint | 13,761 | 14,215 |
| Order fill, largest tested | 36,957 | 37,722 |
| Priced window order | 27,865 | 28,728 |
| Priced ask | 24,760 | 25,606 |
| 12 deposits | 52,719 | 54,397 |
| 12 redemptions and close | 51,645 | 53,559 |
| 12 ready slots | 45,408 | 47,297 |
| 6 direct and 6 ready | 69,448 | 72,210 |
| 12 direct repayments | 99,461 | 103,095 |

Box sizes in bytes with 30 collateral tokens each at `Long.MaxValue` follow.
Each box also met the harness's minimum value check at 360 nanoERG per byte.

| Market | Guard | Holding slot | Bond | Liquidated vault | Pulled slot |
|---|---:|---:|---:|---:|---:|
| ERG | 1,061 | 1,780 | 2,988 | 1,710 | 2,919 |
| SigUSD | 1,121 | 1,806 | 3,048 | 1,710 | 2,945 |

A SigUSD recollateralization after purchase appended the repayment token and produced
a 3,081-byte bond and 2,978-byte pulled slot, both under 4,096 bytes. Builders still
need to measure their own metadata, boxes, fees and complete transactions.

These experimental scripts have no deployment record. Live-node validation, production
wallet and Lithos batching support, mempool chaining, load tests and a separate review
remain open. Existing ZC Standard scripts and the CLI registry are unchanged.
