# SigmaFi V2 (ZC Standard) — Fixed-Maturity Bond Series Pools Specification

**Revision 17 · 31 December 2026 · What has run live on the current contracts (§8.14)**

**Build accrual Series first.** A pool is a closed fund with one maturity.
Everyone who enters after the first loan pays the same price, in which each
loan rises on a straight line from its purchase price to its face. Loans are
charged the average rate over the utilization they use, so splitting a loan
saves nothing. A lender who wants proof that no settled loan is hiding in
the price can post a separate Lithos order. It needs no change to the pool
and gets no special price. This replaces the hybrid plan of revision 5, in
which ordinary entry paid face and only a verified Lithos batch could use
the discounted model.

**Product 1 now has full contracts**, the `ZC_Series_*` family, with client
support and a live test plan. §8.7 describes them and records where they
differ from the design in §4 and §6. Each series also chooses its pricing and
settlement rules at the mint (§8.8). All are signed offline in both markets.
ERG series ran from mint to close on mainnet on 23 and 25 December 2026, and on the
current contracts on 31 December, with a default among the loans (§8.14). Internal audits
and outside reviews are done.

The `series-pools` branch of `Sigma-Finance-V2` starts at `master` `17b7079`.
The two committed `EXP_*` families are engineering baselines and neither is
the product. §3 describes those baselines unless it says otherwise.
Repository links resolve from the `docs` directory of that branch.

| Scope | Status | Reference |
|---|---|---|
| Fundraising with cash-only reopening | Implemented in `d0e7385` | [Guide](SERIES_POOLS.md) · [Pins](SERIES_POOLS_REFERENCE.md) |
| Continuous deposits | Implemented in `adee7e8` | [Guide](CONTINUOUS_SERIES_POOLS.md) · [Pins](CONTINUOUS_SERIES_POOLS_REFERENCE.md) |
| ZC Standard | Existing contracts, expressions and `zcs1` conventions retained | [Standard](../SigmaBonds.MD) · [Compiled reference](ZC_STANDARD_REFERENCE.md) |
| Product 1 · Contracts, client and live test plan | Implemented as `ZC_Series_*`, signed offline in ERG and SigUSD. ERG has run live (§8.14) | [Guide](ZC_SERIES_POOLS.md) · [Pins](ZC_SERIES_POOLS_REFERENCE.md) · §8.7 |
| Protected Lithos order | Contract implemented and signed. Only a Lithos miner's block can fill it | §6.7–6.10, §8.7, §8.11 |
| Client batching and auction routing | Built in Lithos Client 1.1.2, not released. §6 is the earlier proposal | §8.14, §6.1–6.6 |
| Product 2 · Series with integrated liquidity | Later proposal, enforceable ceiling plus a separately funded market | §4.5–4.7, §7, §8.4–8.5 |
| 30-block cycle on ordinary Ergo blocks | Deferred research, isolated live-position check signed | §6.11–6.13, §8.4 |

**Reading guide.** [Product sequence](#11-product-sequence) ·
[Accrual entry](#48-accrual-entry-for-product-1) ·
[Average-rate loans](#49-average-rate-loan-pricing) ·
[Protected order](#67-the-protected-lithos-order) ·
[Chained check](#68-checking-a-portfolio-of-any-size) ·
[Pool input contention](#pool-input-contention) ·
[Liquidation](#12-borrower-friendly-liquidation) · [Entry and routing](#13-entry-and-routing) ·
[Lifecycle](#2-system-topology-and-lifecycle) · [Contracts](#3-contract-specification) ·
[Recovery ceiling](#45-an-enforceable-recovery-ceiling) · [Limits](#5-guarantees-and-limits) ·
[Integrated market](#7-series-with-integrated-liquidity) · [Interactive worksheet](SERIES_POOL_ECONOMICS.html) ·
[Evidence](#8-implementation-and-verification) · [Prototypes](#86-accrual-and-order-prototypes) ·
[Product 1 contracts](#87-product-1-contracts) ·
[Chosen rules](#88-pricing-and-settlement-rules)

---

## 1. What the pool offers

A series pool combines capital from many lenders in one currency, ERG or SigUSD.
It lends against one collateral policy at one maturity `M`. It can fill standard
borrow orders and buy whole bonds from sellers. Each lender receives transferable
shares in the same pool. The lender takes a proportional interest in the final
proceeds, including any losses. The purchase rate is a threshold for each loan.
Idle cash earns no interest.

### 1.1 Product sequence

The lender chooses a currency, maturity and amount. Show an estimated
payout, downside, costs and the earliest redemption conditions. All holders
of a given `L` have the same rights however they acquired it. The underlying
ZC bonds keep their separate asset IDs and three-unit supply.

| Decision | Product 1 · Accrual Series | Product 2 · Series with integrated liquidity |
|---|---|---|
| Purpose | Learn whether users want pooled fixed maturities and where trading demand concentrates | Protect existing recoveries on new issues and fund a market for transfers |
| Primary issuance | §4.8 accrual price on every path | §4.6 maximum remaining credit on every path |
| Loan pricing | §4.9 average rate and a fixed charge per loan | Same |
| Fundraising | Opening window before the first loan | Same option. Market funding is a separate commitment |
| Liquidation | Return borrower surplus under §1.2 | Same objective plus exact per-slot limits on all net LP credits |
| Early exit | Independent bids, asks and AMMs where available | The same routes plus a dedicated, finite bid |
| Principal risk | An unswept loss still counts on its line. Later repayments and defaults are shared | Entrants can pay for unrealized gains. The market sponsor bears inventory risk |

**A closed fund, with limited late entry.** Lenders subscribe before the
first loan, the pool lends until its last purchase height, then collects and
pays out. Entry after lending starts is a convenience. Late money dilutes
the unlent cash and arrives with less time to earn, so the usual answer for
a late lender is the next series.

| Term | Status | Rule |
|---|---|---|
| Accrual entry price | Agreed | §4.8, one price for direct deposits, intents and orders |
| Average-rate loans | Agreed | §4.9 |
| Opening window | Agreed | An immutable first lending height `H`. Zero means immediate lending, otherwise `mint height < H < K` |
| Earlier deposit cutoff | Agreed | `K` is at least a quarter of the series' life before `M` (§8.7). Return falls quickly for late entrants (§4.8) |
| Redemption while slots remain | Agreed | From `M`, a holder may take their share of current cash and give up the unswept claims. One stuck slot then cannot block everyone |
| Auction length limits | Agreed | Expiry and fallback together are at most 2,160 blocks (§8.9) |
| Renewal and early closing | Agreed | A pool may renew after a withdrawal window, and its only holder may close it early (§8.9) |
| ERG refill for SigUSD pools | Agreed | The pool buys ERG with its SigUSD, and anyone may give it ERG (§8.7) |
| Few templates per maturity | Agreed | One or two standard term sets per date, so liquidity is not split |
| Loan size cap | Not included | Any loan the pool can fund and price is allowed. Revisit only on evidence, perhaps through pricing |

**Early redemption.** From `h >= M` with `n > 0`, returning `u` of `S` shares
pays at most `floor(C × u / S)`, plus `floor((pool.value - m) × u / S)` ERG in
a SigUSD pool. Leave all five R4 totals unchanged and keep `u < S`, so the
unswept claims pass to the remaining holders. The terminal burn still needs
an empty book. No new pool register is needed.

Giving up a claim must be the owner's choice. A direct redeemer signs for it.
An intent needs a separate action, say 2, while action 1 keeps waiting for
the final sweep. Otherwise a batcher holding shares could fill ordinary
redemptions just before a sweep and keep part of the difference. The client
should sweep every settled slot first and show the face amount being given up.

**No loan size cap.** A cap would make large orders harder to fill, and a
borrower could pass it by splitting. The collateral ratio, oracle limits and
liquidation terms govern the risk of each loan. The average rate already
charges a loan more as it uses more of the pool (§4.9). None of these limits
concentration, so a series can hold one large loan and its default falls on
every holder. Show the largest loan as a share of the pool. If this proves
a problem, consider a size charge in the price before a hard limit.

Borrow the first-lending-height check from the fundraising family for both
primary and secondary purchases. Before `H` admit cash deposits and prevent
purchases. Keep the §3 custody model, `2N + 1` supply and dedicated slot
markers. Update register lengths, mint, operations, intent budgets, compiler
pins and client recognition together. The `ZC_Series_*` family implements
these combined rules (§8.7).

**Separate releases.** Decide the product at genesis. A series priced on
accrual cannot promise universal non-dilution retroactively. A future
integrated series has its own `L`. Avoid opening two thin markets for
identical dates by default. Keep the verified origin, terms and product
visible in every route.

### 1.2 Borrower-friendly liquidation

The borrower should keep realizable collateral value above the contractual
debt and disclosed liquidation costs. Distinguish **returning surplus** from
**how new lenders pay for old claims**. Product 1 requires the former and
prices unswept loans on their accrual line. It needs no aggregate recovery
ceilings. Product 2 additionally constrains every receipt under §4.5,
including voluntary overpayments and residual ERG.

The [standard bond](../contracts/bonds/core/ZC_Standard_Bond.ergo) pins
the vault, two reserve units, originating bond box ID and liquidation tag.
It executes the expression committed in R8. The [current oracle rule](../contracts/bonds/liquidations/ZC_Standard_ERG_SigUSD_Liquidation.ergo)
required the collateral to enter the vault. Since 24 December 2026 it pays the
lender 105% of the repayment and returns the rest to the borrower. A new expression
can enforce a different split at liquidation. The [collateral policy](../contracts/bonds/policies/ZC_Standard_ERG_SigUSD_CollateralPolicy.ergo)
must authorize that exact new expression on primary and secondary purchases.
A later auction is a separate spend. The [vault](../contracts/bonds/core/ZC_Standard_BondVault.ergo)
alone does not bind the destinations of a holder's subsequent claim.

**Candidate settlement rules, subject to design review.** The `ZC_Series_*`
slot implements them for Series loans as described in §8.7.

1. Keep separate eligibility checks for a fresh pre-maturity ratio breach
   and maturity default. Keep the [fill guard](../contracts/bonds/policies/ZC_Standard_ERG_SigUSD_FillGuard.ergo).
   A refund reduces the cost of an immediate liquidation. The guard can
   prevent originating the distressed loan in the first place.
2. For collateral already in the repayment currency, allocate the required
   debt and permitted costs once. Return the excess to the original
   borrower with the correct bond ID tag. Exclude the lender's execution
   reserve from borrower collateral. If recovery is short, record the
   actual loss. A liability limit cannot make a shortfall disappear.
3. For collateral requiring conversion, define whether the borrower gets
   assets in kind at liquidation or the realized excess after sale. Prefer
   realized proceeds for a pooled auction. Preserve the borrower script
   hash, position identity and immutable cost terms through every custody
   change. Enforce the split on the final spend, including a ready path
   with no auction. A promise extending to ordinary, non-Series lenders
   needs its own enforceable settlement path. A freely claimable vault
   cannot make those lenders honor a future auction refund.
4. Fund dust and claim boxes before accepting the loan. No borrower
   signature should be necessary to recover pool funds. Reconcile every
   token and nanoERG, including later collateral additions, and block
   reuse of a refund across bonds. Define the treatment of third-party
   excess payments separately from collateral surplus.

Before launch, fix the liquidation charge, treatment of mixed lots,
rounding, box funding and stale-oracle behavior at maturity. Compare the
borrower's cost of repayment with waiting for default. A free or cheaper
default can change incentives. Do not silently assign surplus to the
executor or force an auction to accept a particular maximum bid.

### 1.3 Entry and routing

A single **Lend** action can compare primary issuance with acquisition of
the same `L` from existing holders. Compute executable output after the
posting fee, execution fee, liquidity charge if any, price impact and reserve
funding. Show recoverable box value separately. A swap moves outstanding
claims. Only the net primary contribution funds new loans. An exit before
maturity is a sale, subject to available bids.

- **Ordinary.** Quote cash plus accrued loans on the actual input. A lender
  may use this route in any block. Requote after every change to the pool.
  Show the possible cost of entering before a loss is swept, 16.3% of the
  shares in the §4.8 example.
- **Protected order.** The same price, filled only when every open loan was
  live at the end of the previous block and every settled one has been swept
  (§6.7). Show the fee, expected wait, minimum shares and expiry. An
  unfilled order costs no execution fee and falls back only if its owner
  posts something else.
- **Split.** Compare marginal units at actual depth, including fixed costs
  and integer rounding. Stop buying existing shares when the next unit
  costs more than the available primary alternative or the lender's limit.
  Promise an atomic aggregate minimum only if a contract verifies all legs.
  Otherwise quote separate transactions, bound partial fills and preserve
  a refund path.

In Product 2 a lender entering at the ceiling earns little on an already
deployed book unless new lending adds value. With 100 original shares and
110 due, an entrant paying 11 receives 10 shares. If only the new 11 is lent
for a 10% term return, the entrant receives just `10/110 × 1.1 = 0.1` ERG
of that interest, about 0.91% on their capital. The example assumes full
collection and ignores fees and rounding. Quote the expected return on the
lender's purchase price, never the loan rate as a pool APY.

### Existing contract families

| Decision | Fundraising with cash-only reopening | Continuous series |
|---|---|---|
| First loan or secondary purchase | At the first lending height `H` | From genesis |
| While loans remain outstanding | Deposits wait | Deposits may execute before cutoff |
| When a loan settles elsewhere | Deposits wait for the last sweep | Unswept face still enters the price |
| Deposit valuation | Realized cash per outstanding share | Cash plus discounted unswept face per share |
| SigUSD execution reserve | Each entrant funds a proportional share above the box floor | Top-ups voluntary, reserve excluded from the quote |
| Series pool in this revision | Supplies the opening window | Supplies the live-loan entry path, repriced in §4.8 |
| Useful when | Lenders want a funding window and an entry price based on settled cash | A creator wants to deploy the seed immediately and admit later lenders |
| Main limitation | One remaining position can close entry through the cutoff | Settlement timing and model error can transfer value between cohorts |

Both contracts allow redemption only at or after maturity once every slot has
been swept. Product 1 relaxes this under §1.1. A pending deposit gives no reservation of price, capacity or priority.
A creator selects the family at issuance. Its terms and scripts stay fixed. A
deposit order can impose stricter conditions on its own execution. It cannot
advance the opening height or loosen the pool's rules.

The fundraising family's cash-only reopening remains a tested reference.
The recurring 30-block cycle in §6.11–6.13 and the rolling ladder in §7.8
are outside the initial product scope.

### Compatibility with the ZC Standard

The pooled lender uses the existing issuer, borrower and settlement paths.
The 21,600-block maturity grid is a `zcs1` convention for concentrating liquidity.
The contracts check the chosen maturity exactly and do not require grid alignment.

| Standard component | Integration |
|---|---|
| `ZC_Standard_Order` and `ZC_Standard_PricedOrder` | The primary lender's output is a custody slot. R4–R6 retain EIP-4 data and R7–R9 describe the pool position. A mode-2 window can select `M`. |
| `ZC_Standard_Bond` and `ZC_Standard_BondVault` | The bond or vault holds two of the three original bond units. The slot holds the third until claim. Standard borrower actions are unchanged. |
| `ZC_Standard_ERG_SigUSD_CollateralPolicy` | The guard runs the policy at top level with pool R5(5) and R5(8) and the usual primary or secondary context. Verify the exact policy hash before funding. |
| `ZC_Standard_SaleOrder` and `ZC_Standard_PricedAsk` | A whole-bond purchase checks the original issuance, a live bond data input and a payment tagged with the ask ID and one unit. |
| `ZC_Standard_LendOffer` | Peer-to-peer offers can compete for the same sources. Neither pool buys fractional or auction-vault shares. |

### What can trade on an AMM

The series share `L` is one ordinary fungible token ID per pool. Splits, transfers,
gifts and AMM swaps of circulating shares need no pool input, slot token, holder
registry or permission from the creator. Buying shares on an AMM transfers existing
claims and leaves pool accounting untouched. A buyer can redeem on the same terms
as the original holder. A DEX's own liquidity receipts and the underlying bond
assets are separate tokens.

Shares of different pools have different IDs even when dates and terms match.
Verify origin before listing a pair. A matching name, address or template alone
is insufficient. A market can trade above or below expected redemption value.
Before maturity an exit depends on a willing buyer. A DEX, lost wallet or
independent burn can leave shares outstanding and prevent terminal close.
Remaining holders can still redeem partially. Plan to unwind AMM liquidity.

---

## 2. System topology and lifecycle

```text
Creator posts mint request containing seed and the entire slot-token supply A
        |
        +-- open using request at INPUTS(0) --> creator receives seed shares L
                                            --> PoolBox keeps L reserve, A and cash
                                                    |
       direct deposits or PoolIntent batches <----> PoolBox <----> redemptions
                                                    |
                                      primary fill or whole-bond purchase
                                                    |
                                         holding slot (bond x1, A x1)
                                                    |
                                 standard bond (bond x2) settles to BondVault
                                                    |
                    +-------------------------------+------------------------+
                    |                               |                        |
              direct repayment                pull to cash             pull to auction
                    |                               |                        |
                    |                               |                  sale to cash
                    +-------------------------------+------------------------+
                                                    |
                                  sweep proceeds and A back into PoolBox
```

### Schedule and reopening

Let `h` be the inclusion height, `K` the exclusive deposit cutoff, `M` maturity,
and `Dmin` the minimum blocks left for a purchase. The fundraising mint enforces
`mint height < H < K <= M - Dmin`. The continuous mint enforces
`mint height < K <= M - Dmin` and has no `H`.

| Height | Fundraising deposit | Fundraising purchase | Continuous deposit | Continuous purchase |
|---|---|---|---|---|
| Before `H` for a fundraising pool | Open with positive cash | Closed | Open before its own `K` | Open from genesis |
| `H` through `K - 1` | Only when all cash | Open | Open | Open |
| `K` through `M - Dmin` | Closed | Open | Closed | Open |
| After `M - Dmin` | Closed | Closed | Closed | Closed |

An open path still requires all its price, capacity, funding and policy checks.
The continuous entries in the first two rows describe the same uninterrupted
interval. Both families support settlement and recovery before and after maturity.

1. **Post and open.** The posting transaction supplies the slot tokens. Anyone
   can spend the request to create a pool in one subsequent transaction. The
   creator can instead cancel via a co-spend. Choose `H` with enough time for
   funding, confirmation and batching in a fundraising pool.
2. **Subscribe and lend.** The first purchase increases the unswept count.
   Fundraising pools immediately close deposits. Continuous pools can still
   issue shares using §4.3. A purchase never changes the share reserve.
3. **Recover and recycle.** A repayment, liquidation, pull or auction sale
   outside the guard leaves the count, face and principal unchanged. Only a
   sweep credits cash and reduces those counters. After the last sweep, a
   fundraising pool reopens automatically if cash is positive and `h < K`.
   No reopening transaction or voting step is required. A new purchase can
   take the next spend and close entry again.
4. **Wind down.** From `h >= M`, finish repayments or liquidation recovery.
   Once `R4 = (0,0,0)`, holders may return shares for cash and any applicable
   ERG residue. A partial return replenishes the share reserve. A terminal
   return consumes the entire issuance and burns both reserves.

**Example.** With 1,000 outstanding shares, a final sweep to 1,040 ERG lets
104 ERG buy 100 shares. A final balance of 800 ERG lets the same amount buy
130 shares. The fundraising guard rejects either deposit with a slot outstanding.
A total loss leaves no positive cash price at which to reopen.

---

## 3. Contract specification

[Sources](../contracts/bonds/pools/) · [Continuous sources](../contracts/bonds/pools/continuous/) ·
[Compiler](../src/main/scala/org/lithosprotocol/sigmafi/standard/SeriesPoolContracts.scala)

Unless identified as a client convention, this section describes the implemented
contracts. Amounts are raw units. `m = 1,000,000` nanoERG. Hashes are Blake2b-256.
Box scripts use serialized ErgoTrees. Operation and policy pins use serialized
expression `valueBytes`. Use lossless integer parsing, especially for token balances.

### 3.1 Reserve authentication and the two token IDs

| Asset | Issuance | Invariant |
|---|---:|---|
| Series shares `L` | `2N + 1 = 2,000,000,000,000,001`, `N = 10^15` | Pool token 0 holds more than `N`. Outstanding `S = 2N + 1 - reserve` stays in `1..N` until close. |
| Dedicated slot token `A` | `Long.MaxValue = 9,223,372,036,854,775,807` | Pool token 1 holds `Long.MaxValue - n` with `n` unswept slots. Each genuine slot holds one. |
| Original bond asset | 3 per standard primary issuance | One in custody, two in the bond or vault. Claim consumes all three. |

The posting transaction mints `A` under its first input ID and puts the full
supply in the request. Ergo [adds each token's output amounts with overflow checks](https://github.com/ergoplatform/ergo/blob/master/ergo-wallet/src/main/scala/org/ergoplatform/wallet/boxes/ErgoBoxAssetExtractor.scala#L22-L39)
and [permits new issuance under the first input ID](https://github.com/ergoplatform/ergo/blob/master/ergo-core/src/main/scala/org/ergoplatform/modifiers/mempool/ErgoTransaction.scala).
Holding the maximum signed Long leaves no other units of that ID available.
The later opening transaction mints `L` under the request ID. Only shares
count toward the circulating cap. No LP units are locked in slots and there
is no 8,192-position design limit.

The majority of `L` identifies a unique guard for an authenticated issuance.
A copied slot script and registers alone could otherwise claim invented face
and principal when swept. Requiring `A` ties every accounting removal to a
genuine purchase. Each pull, refresh and sale retains it. Each sweep returns
it. Token quantities also prevent a sweep from leaving duplicate slots.

**Discovery.** For a candidate `L`, resolve the spent request with ID `L`,
check the market and family mint pin, verify issuance and locate the matching
guard with the majority reserve. Verify `A`, terms, R6 and policy. Cache
confirmed origin separately from live state and handle reorgs. Compute supply
from the reserve even when units have been independently burned or lost.

### 3.2 Mint request and genesis

Use `EXP_SeriesPoolMint` for fundraising or `EXP_ContinuousSeriesPoolMint`
for continuous entry. Both bind the repayment token, guard, slot and intent
hashes. ERG uses the empty repayment ID and the shared-template comparison
`CONST_REPAYMENT_TOKEN == SELF.id.slice(0, 0)`.

| Request field | Value |
|---|---|
| R4 `Coll[Byte]` | Creator tree hash, 32 bytes |
| R5 `Coll[Long]` | 23 fundraising terms or 22 continuous terms, see §3.3 |
| R6 `Coll[Byte]` | Collateral policy expression hash, 32 bytes |
| R7 `Coll[Long]` | Exactly `(mintFee, initialErgReserve)`, fee at least `2m` |
| R8 `Coll[Coll[Byte]]` | Three metadata fields, name, description and decimals |

| Funding | ERG market | SigUSD market |
|---|---|---|
| Tokens in order | `(A, Long.MaxValue)` | `(A, Long.MaxValue)`, then `(SigUSD, seed)` |
| Request value | `seed + 2m + mintFee` | `initialErgReserve + m + mintFee` |
| Initial ERG reserve term | Zero | At least `m` |
| Minimum seed | 100,000,000 nanoERG (0.1 ERG) | 1,000 raw units (10 SigUSD) |
| Raw seed shares | `seed` | `seed × 1,000,000` |
| Suggested share decimals | 9 | 8 |

The slot ID must differ from the repayment ID. Both seed allocations must
fit `1..N`. Decimals are a display convention. The mint preserves the supplied
metadata. For an unconfirmed post, disclose an otherwise missing creator
script as in §3.5.

- **Open.** Spend the request at input 0 without context variables. Issue
  exactly `2N + 1` units of `L = request.id`. Output 0 pays only the seed
  shares to the creator tree with value at least `m` and R4–R6 copied from R8.
  Output 1 starts the pinned guard with the remaining shares, the complete
  marker supply and the seed. ERG value is exactly `seed + m`. SigUSD value
  is at least the declared reserve and the seed is at token index 2. R4 is
  all zero, R5 is copied, R6 is assembled as below and R7 is absent.
- **Cancel.** When zero units of `L` are issued, another input must spend at
  the creator's script. That path delegates refund selection to the owner.

### 3.3 Guard, terms and operations

The fundraising and continuous compilers build the five operations first.
The guard pins those expression hashes in index order. Slot and intent each
pin the guard. The mint commits to all three trees and constructs R6. This
avoids a circular compilation dependency. Shared source for the slot and
intent produces distinct family-specific tree hashes.

| Pool field | Required representation |
|---|---|
| Tokens | `(L, reserve)`, `(A, Long.MaxValue - n)`, then `(SigUSD, cash)` only when positive in the token market |
| Value | At least `m`. ERG cash `C = value - m`. In SigUSD pools `C` is the token amount or zero and ERG is held separately. |
| R4 `Coll[Long]` | Exactly `(n, F, P)`. Count, sum of face amounts and sum of purchase prices across **all unswept** slots. Zero count implies zero totals. Otherwise all three are positive. |
| R5 `Coll[Long]` | Immutable terms listed below |
| R6 `Coll[Byte]` | 96 bytes, policy expression hash `[0,32)`, slot tree hash `[32,64)`, intent tree hash `[64,96)` |
| R7 onward | Absent on the pool, including refresh |

#### R5 terms

| Index | Field | Type / Units | Notes |
|---:|---|---|---|
| `0` | `rBase` | bps / 262,800 blocks | Base simple yield at $U = 0$ (e.g. `400` = 4%) |
| `1` | `minBlocks` | blocks (`>= 30`) | Minimum blocks left to maturity `M` for fills |
| `2` | `maturity` | block height `M` | Fixed series maturity (conventionally `M % 21600 == 0`) |
| `3` | `batcherFee` | nanoERG (`>= 2_000_000`) | Batcher fee per primary fill / secondary buy |
| `4` | `feeReserve` | nanoERG (`>= 0`) | Exact lender liquidation fee reserve funded into new `Bond`s |
| `5` | **`floorBps`** | bps of repayment | **Read directly by `ZC_Standard_ERG_SigUSD_CollateralPolicy`** |
| `6` | `depositCutoff` | block height | Exclusive cutoff `K <= M - minBlocks` |
| `7` | `minFill` | raw market units | Minimum principal/price per fill (protects token-pool ERG reserve from dust fills) |
| `8` | **`maxOracleAge`** | blocks (`1..100_000`) | **Read directly by `ZC_Standard_ERG_SigUSD_CollateralPolicy`** |
| `9` | `uOpt` | bps (`1..9999`) | Kink utilization threshold (e.g. `8000` = 80%) |
| `10` | `rOpt` | bps / 262,800 blocks | Target yield at kink $U = u_{\text{opt}}$ (`>= rBase`) |
| `11` | `rMax` | bps / 262,800 blocks | Max yield at $U = 100\%$ (`>= rOpt`) |
| `12` | `uCap` | bps (`uOpt..10000`) | Hard utilization ceiling (e.g. `9800` or `10000`) |
| `13` | `minDeposit` | raw market units | Minimum deposit size per deposit intent / direct deposit |
| `14` | `slotPullFee` | nanoERG (`>= 2_000_000`) | Batcher fee funded into each `PoolBondSlot` for `BondVault` pull |
| `15` | `sweepFee` | nanoERG (`>= 2_000_000`) | Batcher fee funded into each `PoolBondSlot` for sweep back to `PoolBox` |
| `16` | `auctionOpeningBps` | bps of repayment | Dutch auction opening target (e.g. `12000` = 120%) |
| `17` | `auctionFloorBps` | bps of repayment | Dutch auction floor target (e.g. `9000` = 90%) |
| `18` | `auctionLength` | blocks (`1..1_000_000`) | Phase 1 linear fall duration (`openingBps -> floorBps`) |
| `19` | `auctionExpiry` | blocks (`>= auctionLength`) | Last block of floor hold |
| `20` | `fallbackLength` | blocks (`1..1_000_000`) | Phase 2 linear fall (`floorBps -> 0` with a one-unit payment through the last block) |
| `21` | `maxCollateralTokens` | count (`1..30`) | Maximum `bond.tokens.size - 1` at purchase |
| `22` | `firstLendingHeight` | block height `H` | Fundraising only. Mint strictly before `H`, require `H < K`. Omit this term for continuous pools. |

All rates are nonnegative and nondecreasing with `rMax <= 1,000,000`.
Require `M <= Int.MaxValue`, positive `floorBps`, `minFill` and `minDeposit`,
and `0 <= auctionFloorBps <= auctionOpeningBps <= 1,000,000`. The fall,
expiry and fallback terms each lie in `1..1,000,000` with expiry at least
the fall duration. The mint enforces vector length for the selected family.

#### Dispatch and isolation

Guard variable 0 contains the serialized operation expression. Find its hash
in `CONST_OP_HASHES` and reject an unknown index. For purchases only, variable
1 contains the pinned policy expression. The two `executeFromVar[SigmaProp]`
calls are top-level siblings with the pool as `SELF`. The fundraising guard
also checks `h >= H` on **both** purchase operations.

Allow just one input at this guard script. Inputs matching the pinned slot tree
are allowed only for op 3, those matching the pinned intent tree only for op 2.
Every nonterminal spend preserves the guard, token IDs, immutable terms, pins,
register shape, reserve bounds and the relationship between `n` and `A`.
Indices below are `Int` unless indicated otherwise.

| Op | Expression | Additional guard variables |
|---|---|---|
| 0 | `Pool_FillPrimary` | 2 and 3 absent, 4 pool output |
| 1 | `Pool_BuySecondary` | 2 ask input, 3 live bond data input, 4 serialized issuing box `Coll[Byte]`, 5 slot output, 6 pool output, 7 seller output |
| 2 | `Pool_DepositRedeem` or `ContinuousPool_DepositRedeem` | 4 pool output, absent only for terminal burn |
| 3 | `Pool_SweepSlots` | 4 pool output |
| 4 | `Pool_Refresh` | 4 pool output |

#### Op 0 · FillPrimary

Input 0 is a standard `Order` or `PricedOrder` with asset ID `b = order.id`.
The pool is a separate input. Pin both permissible order scripts and the market's
bond script. A primary fill mints one new bond asset ID. The issuing order
also checks its own price, validity window, collateral, EIP-4 metadata, borrower
payment and any fill guard.

| Output | Required result |
|---|---|
| 0 | Pinned holding slot with `(b,1)`, `(A,1)`, `R7 = L`, terms per §3.4 and `R9 = 0` |
| 1 | Pinned bond with `(b,2)`, `R9(0) = feeReserve` and `R9(2) = M` |
| 2 | Borrower principal and any refund due under the issuing order |
| Variable 4, index at least 3 | Updated pool |

Use `R = bond.R6(0)` as face and `p = bond.R6(1)` in ERG or
`p = bond.R7(0)._2` in SigUSD as price. With pool variables 2 and 3 absent
the standard collateral policy reads output 1. For a window order select
`M` within the allowed interval and price that exact term.

#### Op 1 · BuySecondary

Read the ask, live bond, serialized issuing order, slot, continuation and
seller payment at the indices above. The ask carries `(b,1)` at index 0.
Hash the serialized origin to `b` and deserialize it to verify the market's
order or priced-order script. The live data input must be the corresponding
bond script with `(b,2)`. The same data input feeds the collateral policy.

Pay the ask's R4 owner at the actual seller output. Require payment
`R4 = ask.id`, `R5 = 1L`. Use the output value in ERG or token 0 quantity
of the correct SigUSD ID as `p`. The ask enforces its own terms. The pool
accepts the payout convention without requiring one particular ask script.
The new holding slot has empty byte collections in R4–R6. No new bond or
liquidation reserve is created.

#### Common purchase accounting

Both operations require `bond.R9(2) = M`, `M - h >= Dmin`, `p >= minFill`,
and `bond.tokens.size - 1 <= maxCollateralTokens`. Apply §4.1–4.2 to the
actual successor. The standard ERG/SigUSD policy also checks the liquidation
rule, collateral cover, borrower terms and oracle age. A different creator
policy requires its own review.

The slot must receive at least `g = 2m + slotPullFee + sweepFee`. The
following are maximum ERG debits from the pool, before the independent
minimum-value check. The SigUSD debit must equal `p` exactly on both paths.

| Operation | ERG pool | SigUSD pool |
|---|---|---|
| Primary | `p + feeReserve + g + batcherFee` | `bond.R6(1) + feeReserve + g + batcherFee` |
| Secondary | `p + g + batcherFee` | `m + g + batcherFee` |

Set `R4' = (n + 1, F + R, P + p)`. Leave the LP reserve unchanged. Move
one `A` into the slot. Omit pool token 2 when the last SigUSD unit is spent.

#### Op 2 · DepositRedeem

The guard uses the intent script hash in R6. Filter **all** inputs at that
hash in input order. Zero matches selects direct execution. Otherwise use
one to twelve intents for this pool, all with the same action, and pay
them at outputs `0..k-1` in that order. Each delivery goes to its owner
script with `R4 = intent.id`. Validate the exact R6 length, nonnegative
minimum, fee, funding, expiry and asset shape. Preserve all pool accounting
registers on a continuation. A zero share delta is invalid.

**Deposit.** Let `d = C' - C` and `s = reserve - reserve'`. Require
`h < K`, `d >= minDeposit`, `s > 0` and the cap on outstanding shares.
Every intent separately meets `minDeposit`, gets only the correct LP token,
and receives its positive individual floor subject to `minOut`.
The sum of contributions equals `d` and the sum of allocations equals `s`.

| Rule | Fundraising | Continuous |
|---|---|---|
| Portfolio | `R4 = (0,0,0)` and `C > 0` | Positive modeled NAV, unswept positions permitted |
| Direct release | Exactly `floor(d × S / C)` | Any positive amount through the §4.3 maximum |
| Batch release | Sum of cash-price floors | Sum of §4.3 floors at the same post-batch utilization |
| SigUSD pool value | Increase by at least the §4.4 requirement | Cannot decrease |
| SigUSD owner ERG | Return the unused contribution budget plus the delivery floor | Return at least intent value less fee |

**Redemption.** Both families require `h >= M` and `R4 = (0,0,0)`.
For `u` returned units with `0 < u < S`, increase the reserve by `u`.
The maximum debit in lending currency is `floor(C × u / S)`. For SigUSD,
also limit ERG to `floor((pool.value - m) × u / S)`. Partial redemptions
leave the pool floor. Direct signers verify their own recipients, amounts,
fees and change. The pool enforces aggregate limits on partial spends.

A redemption batch sums individual floors in each asset. Each owner gets
the corresponding currency, the ERG due and at least their original intent
ERG less its fee, with the requested currency minimum enforced. There is no
zero-quantity token entry. For a terminal batch the last intent gets the
currency rounding remainder, any ERG remainder and the pool box floor.
Rounding can thus affect which owner receives the last few raw units.

**Close.** Omit variable 4. Consume all `2N + 1` units of `L` across inputs
and leave neither `L` nor `A` in any output. There is no successor. All
outstanding shares and both pool reserves are burned. A direct close relies
on the holders' own spending authorization for the final recipients.

#### Op 3 · SweepSlots

Use one to twelve inputs at the pinned slot tree, all for this `L` and
each holding one genuine `A`. Mixing two ready paths in one batch is valid.
Each slot uses its own variable 1 to identify the guard input.

| Source | Eligibility | Minimum ERG credited to the pool |
|---|---|---|
| Ready slot, state 2 | Currency only besides the marker | `slot.value - sweepFee` |
| Holding slot, state 0 | Matching genuine repaid vault, all three bond units burned | `slot.value + vault.value - pullFee - sweepFee` |

Credit all SigUSD present on the ready slot or matching repayment vault
in the token market. Include released floors, overpayments and residual
ERG. Require at least the summed net credits. Leave the LP reserve unchanged.
For `k` slots set `R4' = (n - k, F - sum(face), P - sum(price))` and
return exactly `k` markers to the guard. An open auction is ineligible.
A combined repayment pull and sweep saves a transaction while still allowing
both fee deductions.

#### Op 4 · Refresh

Allow only when the previous creation height is strictly below `h - 525600`.
Stamp the successor in `(h - 1000, h]`. Preserve tokens, registers, script and
the pool floor. The maximum value reduction is 10,000,000 nanoERG (0.01 ERG).
An external input may fund refresh. A transaction still has to be submitted.

### 3.4 Bond custody and liquidation auctions

`EXP_PoolBondSlot` and the compiled `EXP_ContinuousPoolBondSlot` use the same
source. Each pins the market's repayment asset, its own guard and the standard
`BondVault`. The marker stays with the position throughout custody.

| R9 `Byte` | State | Tokens in order | Next operation |
|---:|---|---|---|
| 0 | Holding | `(b,1)`, `(A,1)` | Pull, direct repayment sweep or refresh |
| 1 | Auction | `(A,1)`, followed by settlement tokens | Sell or refresh |
| 2 | Ready | `(A,1)`, then positive SigUSD proceeds if present in the token market | Sweep or refresh |

R4–R6 are byte collections with primary EIP-4 metadata, empty on a secondary
purchase and after a pull. R7 contains `L`. R8 is exactly ten Longs in order,
`(face, price, pullFee, sweepFee, openingBps, floorBps, fallLength, expiry, fallbackLength, auctionStart)`.
Here `floorBps` is the auction floor at pool R5(17), distinct from the collateral
floor at R5(5). The slot starts with auction height zero.

Choose exactly one slot variable, all `Int`. Variable 0 selects the successor
for a pull or sale, 1 the pool input for a sweep and 9 the refresh successor.
When several inputs use the same slot script, each non-sweep successor must
occupy its own input index. Preserve the marker, script, pool ID and first nine
R8 values through every non-sweep transition.

**Pull.** Require exactly one pinned vault holding `(b,2)`, with path byte
R5 equal to 0 for repayment or 1 for liquidation. Burn all three units of `b`.
The borrower's Extinguish path can burn three units without producing a vault.
The vault pin therefore matters on both direct and asynchronous paths.

The asynchronous successor copies the vault token tail after `A` and retains
at least `slot.value + vault.value - pullFee` and at least `m + sweepFee`.
A repayment becomes ready. A liquidation opens an auction if there is a
non-currency token or, in the SigUSD market, ERG above `m + sweepFee`.
Otherwise it goes straight to ready. On opening require a positive start in
`[h - 8, h]`. Otherwise the start stays zero.

**Sale.** Write `t = h - auctionStart >= 0`, `O` for opening bps, `J` for
floor bps, `a` for fall length, `e` for expiry, `f` for fallback length
and `R` for face. In ERG, `held` and `after` are respective box values less
the sweep fee. In SigUSD use the respective SigUSD amounts. The following
integer tests define the exact sale rule.

```text
t <= e
    x = min(t, a)
    excess = held × 10000 >= R × J
    counted = if excess then after - held else after
    end = if excess then 0 else J
    counted × 10000 × a >= R × (O × a - (O - end) × x)

e < t < e + f
    after × 10000 × f >= R × J × (e + f - t)

at every height
    after >= held
    after > held whenever t <= e + f
```

The ordinary target falls to the floor and holds through expiry. If the slot
already covers the floor, the first phase instead prices the additional
payment down to zero. Through the final fallback block the buyer must still
add at least one raw unit. Only **after** that block can a buyer clear the
lot without additional payment. The ready successor keeps the marker, only
repayment currency and at least `m + sweepFee` in ERG. The buyer can take
the remaining collateral. Recovery may be very low and requires a transaction.

**Refresh.** Apply the pool age, new stamp and maximum bounty rules. Keep
all slot tokens and registers, at least `m + sweepFee` and also `pullFee`
while holding. For an ERG auction, taking a bounty may not change whether
the held balance covers the auction floor.

### 3.5 Standard deposit and redemption intents

For a verified pool, post at its own `EXP_PoolIntent` or
`EXP_ContinuousPoolIntent` tree. This avoids needing to sign against a
particular live pool box in advance. The eventual executions still contend
for the same pool input.

| Field | Meaning |
|---|---|
| R4 `Coll[Byte]` | Owner tree hash for delivery, cancellation and refund |
| R5 `Coll[Byte]` | Verified series token ID `L` |
| R6 `Coll[Long]` | `(action, minOut, fee, expiryHeight)`. Action 0 deposits, 1 redeems. Minimum at least zero, fee at least `2m`. |
| ERG deposit | No tokens. Deposit `value - fee - m`. Deliver shares with at least `m`. |
| SigUSD deposit | Only the SigUSD deposit. Value covers fee, delivery floor and any authorized reserve contribution. |
| Redemption | Only the shares to return. Value funds the fee and delivery floor. |

Before expiry, anyone can execute a valid batch under §3.3. The intent checks
the matching guard and majority reserve. The guard admits that intent only
with op 2 and its liquidity expression enforces the payout. A co-spent input
at the owner script permits unrestricted cancellation. Owners must trust that
script's authorization policy. At or after expiry anyone can instead select
a refund output with intent variable 0. The owner receives all input tokens,
`R4 = intent.id` and at least `intent.value - fee` in ERG.

When posting the mint request or an intent, disclose the creator or owner
tree in input 0 variable 64 as `Coll[Coll[Byte]]` if no output contains it.
This is a client convention for resolving unconfirmed orders. The execution
fee is a permitted deduction. An ordinary intent has no field that enforces
Lithos participation, proof quality or execution priority.

---

## 4. Utilization, rates and deposit pricing

### 4.1 Post-purchase utilization

Let `C'` be actual lending cash after the purchase, `P` the prior unswept
principal and `p` the new price. Set `U_num = P + p`, `U_den = C' + P + p`.
Require `10000 × U_num <= uCap × U_den`. Measure utilization after the full
trade, including the ERG debits that actually came from pool cash. This keeps
a large order from consuming the remaining capacity at the initial rate.
For example, the curve below rises from 9.625% at 75% utilization to 46% at
98%. Splitting orders can change rates, fees and collateral requirements.
Recompute every leg against its own successor.

### 4.2 Kinked yield curve and loan acceptance

This section describes the committed contracts. Product 1 keeps the curve and
replaces the acceptance test with §4.9.

The annual simple rate in basis points is the exact fraction `Y/W`. Interpolate
between base, kink and full utilization. Keep the rational value until the final
comparison. The graph is schematic and uses illustrative term values.

```text
Yield (bps/yr)
  rMax (5000) │                                     ╱
              │                                   ╱
              │                                 ╱
              │                               ╱
  rOpt (1000) │─────────────────────────────●
              │                     ╱       ┆
              │             ╱               ┆
  rBase (400) │─────●                       ┆
              └─────────────────────────────┴───────► Utilization U
                   0%                     uOpt    100%
                                         (80%)
```

- **Below or at kink** ($U_{\text{num}} \cdot 10000 \le U_{\text{den}} \cdot u_{\text{opt}}$)
  $$W = U_{\text{den}} \cdot u_{\text{opt}}$$
  $$Y = r_{\text{base}} \cdot W + (r_{\text{opt}} - r_{\text{base}}) \cdot U_{\text{num}} \cdot 10000$$

- **Above kink** ($U_{\text{num}} \cdot 10000 > U_{\text{den}} \cdot u_{\text{opt}}$)
  $$W = U_{\text{den}} \cdot (10000 - u_{\text{opt}})$$
  $$Y = r_{\text{opt}} \cdot W + (r_{\text{max}} - r_{\text{opt}}) \cdot \big(U_{\text{num}} \cdot 10000 - U_{\text{den}} \cdot u_{\text{opt}}\big)$$

Let `B = 10000 × 262800 = 2,628,000,000`, `D = M - h` and `Q = B × W + Y × D`.
The purchase passes the rate test when

```text
R × B × W >= cost × Q
cost = p + batcherFee    for ERG
cost = p                 for SigUSD
```

This test does not recover every operating expense. The credit policy, cost
bounds and utilization ceiling must pass independently.

#### Worked example with 1,000 ERG of total capital

This is the baseline rule, which charges the rate at the utilization a loan
leaves behind. Product 1 charges the average instead (§4.9), so the same
curve gives lower rates. §8.7 compares them.

Use `rBase = 400`, `uOpt = 8000`, `rOpt = 1000`, `rMax = 5000`, `uCap = 9800`
and 21,600 blocks left. For illustration the rows ignore fees and show
approximate repayment thresholds. Builders must use the exact inequality.

| Cash and deployed principal before | Price | Post utilization | Annual rate | Approximate repayment in ERG |
|---|---:|---:|---:|---:|
| 1,000 and 0 | 100 | 10% | 4.75% | 100.3904 |
| 600 and 400 | 200 | 60% | 8.50% | 201.3973 |
| 300 and 700 | 100 | 80% | 10% | 100.8219 |
| 200 and 800 | 100 | 90% | 30% | 102.4658 |
| 200 and 800 | 190 | 99% | Above cap | Refused |
| 1,000 and 0 | 900 | 90% | 30% | 922.1918 |

#### Arithmetic limits

For valid nonnegative Long balances and a valid successor, the sum of cash
and principal is below `2^64`. Thus `W < 2^78`, `Y < 2^98` at the rate cap,
`D < 2^31` and `Q < 2^130`. With `S <= 10^15 < 2^50`, the product
`S × (C × Q + F × B × W)` is below `2^244`. The other side
`d × S × Q` is below `2^243` for a positive Long deposit. Both fit the
signed 256-bit calculation. These estimates concern the displayed products.
Use checked arithmetic for Long sums, fees, scaling, batch totals and conversions
back to Long. Reject out-of-range constructions before signing.

### 4.3 Subscription pricing and the NAV issue

Let `S` and `C` be the outstanding supply and lending cash **before** the
deposit. Let `d` be the total new lending currency and `d_i` each entrant's
contribution. Quantities are rounded down in raw share units.

**Fundraising and cash-only reopening.** Require `n = F = P = 0` and
positive cash. The rate curve has no role in pricing this deposit.

```text
shares_i = floor(d_i × S / C)
```

**Existing continuous series only.** Evaluate the
same rate curve using
`U_num = P`, `U_den = C + d + P`. All entrants in the transaction use the
same post-deposit utilization. With `Q` defined above,

```text
modeled value of unswept claims = F × B × W / Q
modeled NAV                    = C + F × B × W / Q
shares_i                       = floor(d_i × S × Q / (C × Q + F × B × W))
direct release bound           = s × (C × Q + F × B × W) <= d × S × Q
```

With positive cash and no positions the price reduces to the cash formula.
A larger deposit can lower the rate and raise the assigned value of the existing
claims. Batch composition and time to maturity can therefore affect a quote.
The aggregate calculation runs in constant time with respect to portfolio
size. A shared maturity makes this calculation simple. It supplies
no evidence about the realizable value of a specific loan.

**Worked continuous quote.** With 1,000 displayed shares, 200 ERG cash,
800 ERG principal, 880 ERG face and 131,400 blocks left, a 200 ERG deposit
gives utilization `800 / 1200` and a 9% rate on the example curve.
The discounted claims are about 842.105263 ERG and NAV is about
1,042.105263 ERG. Using full precision and nine share decimals, the
maximum is **191.919191919 shares**.

#### What a sweep changes

Repayment writes a vault with R5 equal to 0. Liquidation writes a vault
with R5 equal to 1 and may lead to an auction. A slot can progress from
holding to auction to ready without spending the pool. Until a sweep, the
model still counts the original face amount. A repayment can make that
value too low. A loss can make it too high. The error can be material.

[Signed continuous fixtures](../src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/ContinuousSeriesPoolSpec.scala)
use 20 units of seed, 6 principal, 7 face, a flat 10% rate and a deposit
of 2 in the lending currency. The flat rate isolates timing from utilization.
Each row holds the outcome and height fixed and signs both possible orders.
Final pool cash is the same within each row.

| Currency | Settlement | Deposit before sweep, shares | Sweep before deposit, shares |
|---|---|---:|---:|
| ERG | Full repayment | 1.912827996 | 1.905578581 |
| ERG | Sale at 45% of face | 1.912827996 | 2.334539512 |
| SigUSD | Full repayment | 1.91136555 | 1.90476190 |
| SigUSD | Sale at 45% of face | 1.91136555 | 2.33236151 |

Before the repayment sweep the entrant receives more shares, capturing
some value earned before entry. Before the sale sweep the entrant receives
fewer shares, absorbing part of an earlier loss. A minimum output can reject
a bad quote for the entrant. It cannot prevent later issuance to someone
else. The fundraising family excludes both early entries by waiting for the
last sweep. Product 1 replaces this price with the accrual line in §4.8. Product 2
protects every issue using the hard bound in §4.5–4.6.

### 4.4 Operating costs and SigUSD reserves

This section describes the `EXP_*` baselines. Product 1 also refills its ERG
and charges each loan's ERG costs at the oracle price (§8.7).

For a SigUSD pool let `V = pool.value - m` be the ERG balance available
above the floor. In the fundraising family, a direct deposit must add at
least `ceil(V × s / S)` nanoERG. A native batch must add at least the sum
of `ceil(V × shares_i / S)` computed separately for each owner. The
intent's ERG above the fee and delivery floor caps that owner's contribution.
Reject an insufficient budget and return the unused balance to the owner.
This preserves the pre-deposit ERG backing per share.

For the existing continuous contracts the balance cannot decrease during deposit. An outside
top-up is possible, but the ordinary SigUSD intent returns its ERG less the
fee. Remaining ERG above the floor participates in redemption. Its per-share
amount can fall even when every settled claim is swept first.

Each purchase consumes operating funds. Repayment can return the liquidation
reserve, slot funding and box floors, less permitted deductions. Repeated
fills still cost ERG. If execution funding runs short, the pool may be unable
to buy further loans. Choose a meaningful minimum price and budget for the
whole series. Execution still depends on a willing batcher.

For example, at 10% with 21,600 blocks left, 0.1 ERG principal and a
0.005 ERG fill fee require about 0.105863014 ERG repayment. Even with
full repayment and recovery of the liquidation reserve and floors, spending
0.002 ERG on each of pull and sweep leaves a loss of about 0.003137 ERG.

### 4.5 An enforceable recovery ceiling

**Product 2 only.** Define the most each position can ever
add to the assets shared by `L` holders. Price new shares against that
maximum until the position is swept. A borrower can still repay the whole
debt and a buyer can still pay the clearing price for the collateral.
Enforcement belongs in the pool and slot scripts. The underlying ZC bond,
vault, three bond units, `2N + 1` LP issuance and separate `A` supply can
stay as they are. Every share of one series has the same rights and can
trade on an AMM.

#### What the current scripts actually bound

- [Bond settlement](../contracts/bonds/core/ZC_Standard_Bond.ergo)
  accepts at least the required repayment. ERG includes the lender fee
  reserve. A token repayment has a separate ERG requirement. Liquidation
  returns collateral whose composition may have changed since purchase.
- [Slot custody and sale](../contracts/bonds/pools/EXP_PoolBondSlot.ergo)
  impose minimum amounts. The auction opening is a starting **ask**.
  A buyer may pay more. With enough currency already held, even the ask
  applies to additional proceeds. A slot can also receive extra ERG.
- [Sweep](../contracts/bonds/pools/EXP_Pool_SweepSlots.ergo) requires the
  entire net amount described in §3.3, including overpayments. Refusing to
  sweep an excessive receipt could strand the position and delay every
  redemption. Reducing the credit by one unit already fails today.

In the ERG example in §4.3, `C = 13.984`, `S = 20`, `R = 7` and `d = 2`.
The same 120% opening admitted both of the high bids below. The columns
through "Current shares" are offline signing results for alternative
histories. The last two columns illustrate a **proposed** net limit of
7.007 ERG on the same position, holding the starting cash fixed.

| Outcome | Net ERG today | Current shares if swept first | LP credit with cap | ERG outside pool |
|---|---:|---:|---:|---:|
| Normal repayment | 7.007 | 1.905578581 | 7.007 | 0 |
| Repayment plus 1 ERG | 8.007 | 1.818925924 | 7.007 | 1 |
| Sale at 120% of face | 8.400 | 1.786990707 | 7.007 | 1.393 |
| Sale at 150% of face | 10.500 | 1.633719980 | 7.007 | 3.493 |
| Sale at 45% of face | 3.150 | 2.334539512 | 3.150 | 0 |

Before **any** of these sweeps the current model issued 1.912827996 shares.
There is no useful ceiling in these rules based solely on face, initial
collateral or opening bps. A fixed entry fee calibrated to ordinary
repayment can leave substantial dilution on a high sale.

#### Fix the entitlement when buying the bond

One candidate gives lenders the ordinary full repayment economics. All
amounts below are raw units. Let `r_i` be the **actual** lender reserve
`bond.R9(0)`, including on secondary purchases. It can differ from the new
pool's fee setting. With slot funding `g = 2m + pullFee + sweepFee`, charging
both scheduled fees once leaves `2m`. Use `m` as the standard token
repayment box allowance for the quote. The bond's required ERG floor can
be smaller.

| Market | Maximum lending currency `b_i` | Separate maximum nanoERG `e_i` |
|---|---:|---:|
| ERG | `R_i + r_i + 2m` | 0, already included |
| SigUSD | `R_i` in raw SigUSD | `r_i + m + 2m` |

For the fixtures `r_i = 0.005` ERG. Ordinary repayment therefore contributes
at most 7.007 ERG or 7 SigUSD plus 0.008 ERG. A higher immutable limit
could retain more auction upside. It raises the entry price of every
unswept claim with that limit, even if it ultimately repays normally.
These are proposed terms, never a promised recovery or an oracle valuation.

1. At mint initialize two additional R4 totals `T = sum(b_i)` and
   `Terg = sum(e_i)` to zero. At both primary and secondary purchase check
   the genuine bond, derive the limits and add exactly one pair to the
   totals alongside `n, F, P`. Carry the pair in an extended slot R8.
   If refunding the borrower, also bind the original `bond.R5` script hash,
   for example in an extended slot R7 beside `L`. The vault does not supply
   it later. Preserve these commitments through pull, auction, sale and
   refresh, including when stripping metadata.
2. Keep gross custody through settlement. At the final sweep compute the
   actual net receipt `x_i` as in §3.3. A direct repayment deducts pull
   and sweep once. A ready slot already paid for its pull and deducts only
   sweep. Exclude any separately reserved refund funding. In SigUSD compute
   the net ERG amount `y_i` independently. Pin fees and their disposition
   so retained execution budgets cannot bypass the limits.
3. For each position credit **exactly** `min(x_i, b_i)` and in SigUSD
   **exactly** `min(y_i, e_i)`. Route every remaining unit to the committed
   destination in that transaction. Enforce exact pool deltas, distinct
   outputs tagged by the spent slot ID and conservation in both currencies.
   Return one genuine `A` and subtract the original limits exactly once,
   even on a loss. Check for zero totals when the last position leaves.
4. Use wide arithmetic before addition and multiplication. Bound stored
   totals, future cash plus maximum credits, token quantities and output
   values to encodable ranges. Reject a purchase or subscription that
   exhausts required headroom. Preserve the totals on every other path.
   Recompile and pin the full family, including mint, guard, operations,
   slot and intent. A change confined to the quote or the order leaves
   other entry and recovery paths free to break the invariant.

Apply the limit **per slot** before summing. With two limits of 7.007,
receipts of 3.150 and 10.500 credit 10.157 and send 3.493 outside the pool.
Capping the combined 13.650 at 14.014 would credit it all. A batcher could
then change the payout by grouping a gain with a loss.

#### Who receives the excess

**Return liquidation surplus to the original borrower.** One candidate
is a separate claim using §1.2. The treatment of other overpayments remains
open. Returning every excess unit to the borrower would also give them
amounts overpaid by a third party. Specify that choice before issuance.
A discretionary batcher output or a promise to return the excess to the
same shares later would defeat the design.

Even one nanoERG or one token unit needs a spendable destination. One
implementation would pre-fund a fixed ERG amount per slot, separate from
`g`, at purchase. Preserve it outside the auction lot, held balance,
refresh bounty and LP credit. At sweep create a small pinned claim holding
that funding and any excess, bound to the slot ID and beneficiary hash.
Require the claim to pay its beneficiary under a specified withdrawal rule.
This lets a sweep finish without the borrower online or their full script
available. Always sending the funding to the beneficiary, even at zero
excess, is simple but costs the pool money on every purchase. Include it
in utilization, funding and net yield estimates. Test minimum value, rent,
fees, token dust and unavailable beneficiaries. Another design must account
explicitly for unused funding without adding an unpriced LP receipt.

The ceiling has to be part of the original lender rights. Switching it on
only when a new depositor appears could take an already-earned surplus from
incumbents. Existing uncapped series keep their rights.

**Compare the amounts before choosing a cap.** In the 150% sale, waiting
for the sweep would leave the original holders with 24.484 ERG. Under
today's model an early 2 ERG deposit leaves those holders with a claim on
`20 × 26.484 / (20 + 1.912827996)`, about 24.1721 ERG. The transfer caused
by issuance is about **0.3119 ERG**. A 7.007 limit prevents that transfer
but gives up **3.493 ERG** of sale proceeds even without a deposit. This
example tests the rules with a funded bid. It gives no estimate of how
often such a bid occurs. Evaluate high-sale frequency and net yield before
choosing a face-based ceiling. If all liquidation upside must stay with
holders, cash-only reopening or buying existing `L` on a secondary market
avoids issuing against unknown receipts.

### 4.6 Issuing shares without diluting existing recoveries

For Product 2 read the **pre-deposit** supply `S`, settled cash `C`
and remaining maximum credits. Write `U` for the upper bound in lending
currency and `Uerg` for the independent SigUSD operating balance bound.
The pool floor `m` is excluded, as in §3.3. For each order use

```text
U          = C + T
shares_i   = floor(d_i × S / U)
Uerg       = (pool.value - m) + Terg                 [SigUSD only]
required_i = ceil(shares_i × Uerg / S) nanoERG       [SigUSD only]
```

Use the same inputs for every owner. Require positive supply, denominator,
deposit and allocation, enforce `minOut`, owner fee and ERG budgets, and
respect the circulating cap. The entire `d_i` must reach lending cash.
Return unused funding. Sum individual floors and reserve ceilings without
awarding rounding leftovers to the executor. For a direct path use the
same rule with one contribution or disable the path. Apply it to **all**
issuance, including any Lithos route. Keep §4.1–4.2 for purchase eligibility.
Entry no longer depends on guessing the market rate of a live position.

**Proof.** Consider the same outcomes for the old book with and without a
deposit. Let `V` be old cash plus all actual net credits from those positions.
Each credit is bounded, so `0 <= V <= U`. For total new shares `s` and net
new cash `d`, the issuance rule implies

```text
s × V <= s × U <= d × S
(V + d) / (S + s) >= V / S
```

Thus adding the deposit cannot reduce the old holders' proportional claim
on that cash and those recoveries. The independent ERG contribution gives
the same inequality for the SigUSD reserve. At a sweep the bound falls by
the unused part of that position's entitlement. At another issue the proof
applies again to the then-current book. When no positions remain, the rule
reduces to §4.3 cash pricing and §4.4 proportional reserve funding.

**Scope.** This isolates the effect of issuance. Defaults still hurt all
holders. New lending decisions, execution costs, refresh, rent, terminal
box value and redemption rounding are outside the comparison. There is no
guarantee of return, time to recovery or AMM price. A depositor paying the
full cap receives no discount for waiting on old loans. Their prospective
yield can depend mostly on redeployment. Near `K`, that may be unattractive.

For the ERG example the upper bound is `13.984 + 7.007 = 20.991`. Depositing
2 ERG buys **1.905578581 shares** before settlement, exactly the normal
repayment quote at this precision. If only 3.150 is recovered the bound
falls to 17.134 and the same deposit after the sweep buys **2.334539512**.
The early entrant bears the pricing disadvantage. A completed high sale
still credits at most 7.007 under these terms.

### 4.7 Entry fees and the value of better timing

An issuance discount can compensate existing lenders without enumerating
addresses. Keep all the new cash inside the pool and issue fewer shares.
A fee paid to a batcher does not fund LP backing. A separate transfer out
of the deposit reduces `d` and must reduce the share calculation too.

Let `Vmodel` denote the §4.3 continuous estimate at this batch's size.
Ignoring integer rounding, the reduction in modeled shares needed to reach
the conservative quote is `max(0, 1 - Vmodel / U)`. Compute the actual floor
directly from `U`. Do not charge this difference twice. The deposit itself
funds the protection. Entrants also participate in the resulting pool.

In the worked example `Vmodel` is about 20.911446 ERG. Reducing modeled
shares by about 37.90 bps would cover the normal repayment. A fixed 40 bps
would miss the uncapped 150% sale, which would require about 1,459.14 bps
for that realized outcome. Neither number is a recommended fee.

Product 2 could add an explicit surcharge above the universal
minimum. A protected order can
help clear losses sooner and lower `U`. It cannot discount outstanding
rights. To release a larger `s` for the same `d`, a sponsor must add at
least `max(0, ceil(s × U / S) - d)` of real lending cash and cover any ERG
shortfall. Quote proof fees separately. Start with no extra surcharge until
there is evidence that it improves execution or participation.

### 4.8 Accrual entry for Product 1

Every deposit after genesis, on every path, values each unswept loan on a
straight line from its purchase price to its face at maturity.

```text
at purchase, height h0      slope_i = floor((R_i - p_i) × 10^6 / (M - h0))
stored in the pool          G = sum(slope_i), Rsum = sum(r_i)
value at height h           V = C + F - G × (M - h) / 10^6 + allowance
allowance, ERG market       Rsum + 2m × n
allowance, SigUSD market    0, with ERG handled separately below

shares_i = floor(d_i × S / V)
SigUSD ERG due_i = ceil(shares_i × E / S)
E = (pool.value - m) + Rsum + 3m × n
```

`R_i` is face, `p_i` the price paid and `r_i` the liquidation reserve
`bond.R9(0)`. All loans in a pool share `M`, so one sum of slopes replaces
the whole list and a quote takes constant time. The contract keeps the
`10^6` scale on both sides: `shares × V × 10^6 <= d × S × 10^6`. With no
loans the price is realized cash.

**State.** Pool R4 becomes `(n, F, P, G, Rsum)`. Slot R8 gains `slope_i` and
`r_i`. A purchase adds both, every slot transition preserves them and a sweep
subtracts them once. Require all five totals to be zero together. Deposits,
refresh and redemption leave them unchanged.

**Rounding.** Flooring a slope can only raise the value, against the entrant,
by less than `(M - h0) / 10^6` raw units per loan. That is under one raw
unit for any loan shorter than about 3.8 years.

**Bounds.** With `S <= 10^15 < 2^50`, Long totals and the `10^6` scale, both
sides of the share check stay below `2^136`. Reject a purchase whose slope or
running total does not fit a Long.

#### Why accrual

| Price for an open loan | Effect on holders | Effect on entrants | Main weakness |
|---|---|---|---|
| Face plus reserves (revision 5 ordinary route) | An entrant can never buy earned or unearned interest cheaply | Pays today for interest not yet earned, so late entry earns little | Discourages top-ups |
| Curve at current utilization (revision 5 verified route, §4.3) | Value moves when utilization moves, without any loan changing | Gains when a loan repays | Can value a new loan below its cost, and depends on deposit size |
| **Accrual line** | Starts at cost and reaches face. Earned interest stays with holders | Pays for interest as it is earned | Still counts an unswept loss, and an early repayment pays the rest of the line at once |

On the example curve, a loan at 98% utilization with 30 days left costing
1,000 is worth 974.4 under the curve price on the day it is made. One 90 ERG
loan made at 80% utilization lowers pool value from 998.1 to 986.5. On the
accrual line a new loan changes pool value only by its execution fees.

**Signed comparison.** One loan of 30% of a pool, half way to maturity, and
a deposit of 10% of the seed. Raw shares, ERG market.

| When the deposit lands | Face | Accrual |
|---|---:|---:|
| Loan live | 1,901,817,950 | 1,951,387,368 |
| After its repayment is swept | 1,901,817,950 | 1,901,817,950 |
| After a sale at 45% of face is swept | 2,331,997,329 | 2,331,997,329 |

A deposit just ahead of an early repayment gains about 2.6% on the shares.
Face pricing removes that gain. Entering before the loss is swept costs the
entrant 18.4% of the shares under face and 16.3% under accrual. SigUSD gave
the same proportions.

**Simulation.** 1,500 random 90-day series per scenario, with sweeps within
a day. Yearly return by time of entry, in percent.

| Price | No default: founders / first half / second half | 5% of loans default |
|---|---:|---:|
| Face | 25.2 / 17.9 / 7.0 | 11.2 / 1.6 / −18.7 |
| Curve | 20.4 / 25.0 / 20.6 | 6.5 / 8.5 / −5.3 |
| **Accrual** | **21.4 / 22.7 / 20.3** | **7.5 / 6.2 / −5.6** |

Accrual gives the closest returns across entry times without default. Late
entrants lose under every price when loans default, because they share the
losses with little time to earn. That supports an earlier cutoff. The best
and worst instant gains from timing were +0.32% and −1.55% under accrual,
and zero once everything was swept. The curve price gave a well-timed
entrant about +5.2%, and +5.0% even on a swept book. The levels come from
the example curve and strong demand. They compare prices and forecast
nothing.

#### How other protocols handle the same problem

| Protocol | Approach | Relevance |
|---|---|---|
| [Maple](https://docs.maple.finance/technical-resources/pools/pool-accounting.md) | One aggregate issuance rate accrues interest in a straight line. [Deposits ignore and withdrawals include](https://docs.maple.finance/technical-resources/pools/exchange-rates.md) unrealized losses | Same constant-time sum. The same choice as here: an entrant pays the price before the loss |
| [Morpho, fixed-rate vault adapter](https://github.com/morpho-org/vault-v2/pull/1252) | Values each position from its own entry rate. The linked pull request was closed | Price from purchase terms, never from today's rate |
| [Exactly](https://docs.exact.ly/guides/features/earnings-accumulator.md) | Releases fixed-rate earnings gradually through an accumulator | Avoids a jump that a fast depositor could take |
| [Notional](https://docs.notional.finance/notional-v3/product-guides/providing-liquidity.md) | Values fixed-rate assets at market rates | Closer to the curve price, with a traded market behind it |

None of them removes the information advantage of someone who knows about a
repayment or default first. They shrink the step in price, or restrict exits.

### 4.9 Average-rate loan pricing

**The problem.** The committed contracts charge a whole loan the rate at the
utilization it leaves behind. Borrowing 900 ERG from a fresh 1,000 ERG pool
for 30 days costs about 22.19 ERG in one loan and 7.32 ERG in nine. That
rewards splitting, which costs block space and slots.

**The rule.** Charge the average of the curve over the utilization the loan
uses. Let `T = C' + P + p`, unchanged by a loan apart from its costs, and
let `y(u)` be the §4.2 curve in basis points.

```text
interest >= (D / B) × T × integral of y(u) du,  from P/T to (P + p)/T
R - p    >= interest + fixed
fixed     = perLoanCharge                                  SigUSD
fixed     = perLoanCharge + batcherFee + pullFee + sweepFee   ERG
```

The integral depends only on its two ends. Two loans that cover the same
range at the same height pay the same interest between them, rounded up
once more. Each also pays its own fixed amount, so splitting costs the same
or more. The 900 ERG example pays 6.247 ERG of interest however it is split.
The kink is integrated exactly, in integers, and the test is a single
comparison.

`perLoanCharge` is a new immutable term in the lending currency. It matters
most in SigUSD, where today's check counts no execution cost at all. ERG
counts only the batcher fee today, and the prototype counts all three.

| Signed total of interest and costs, 920 of a 1,000 pool | 1 loan | 2 loans | 4 loans |
|---|---:|---:|---:|
| 9.2 ERG, nanoERG | 96,485,723 | 105,868,775 | 124,641,796 |
| 9.20 SigUSD, raw units, zero fixed charge | 9 | 9 | 11 |

**Effect on borrowers.** A single large loan becomes much cheaper than
today and a sequence of small ones slightly dearer. Lenders earn less at
high utilization than the current curve suggests. Choose `rOpt` and `rMax`
again for the average, since the same numbers give a gentler curve.
Splitting across blocks, accounts or pools remains possible. It no longer
pays in a single pool, except to the extent that cash returns in between.

**Bounds.** With cash and principal below `2^63` each, rates at most `10^6`
bps and fewer than `2^31` blocks, the interest side is below `2^225` and
the other side below `2^203`. Both fit a signed 256-bit integer.

---

## 5. Guarantees and limits

| Concern | Enforced behavior and remaining responsibility |
|---|---|
| Counterfeit pool or slot | Verify mint provenance and the guard's majority of `L`. A genuine `A` is required even after a slot no longer holds a bond. A copied R7 or tree proves nothing by itself. |
| Extinguish | Both claim paths pin the two-unit vault and require a three-unit burn. The ordinary borrower Extinguish path supplies no vault. |
| Reuse of an output or mixed pools | One input at the given guard script, exact script routing, matching pool ID and marker, indexed non-sweep successors and tagged per-intent payments. Validate every leg before signing a composite transaction. |
| Entry price and unswept losses | §4.8 counts an unswept claim on its line, so a new entrant can overpay after a loss and gain a little before an early repayment. The protected order covers one entrant against the first case. |
| Early bank run | No redemption before maturity. The committed families also wait for complete recovery, while Product 1 lets a holder leave earlier by giving up unswept claims (§1.1). Secondary exits rely on liquidity and do not remove pool cash. |
| First deposit and rounding | The seed and cap constrain initial supply. Require positive allocations. Individual floors, the SigUSD ceilings and terminal residue are specified in §3–4. |
| Stale or impaired claims | The continuous model can misprice unswept claims in either direction. A live bond can already be undercollateralized. A position count alone says nothing about credit quality. |
| Auction liveness | The final fallback permits disposal of worthless dust. Someone must still pull, buy or clear, and sweep. Even one unprocessed slot can delay full redemption. |
| Storage rent and register shape | The pool has no R7. Slots use R4–R9. Refresh incentives have height, preservation and value bounds. Operators still need to monitor age and fees. |
| Box and transaction limits | The collateral cap applies at purchase. Metadata stripping reduces the pulled box size. Recollateralization can change the asset list. Measure complete serialized boxes, output values, transaction bytes and execution cost. |
| Disclosure and confirmation | Resolve creator, owner and policy scripts, verify confirmed origins and account for reorgs. A UI label or cached quote confers no on-chain authority. |
| Lost shares or locked liquidity | Shares removed from circulation outside the pool remain counted in `S`. Terminal burn requires every unit, though other holders can still redeem partially. |

---

## 6. Proposed Lithos Client integration

**The proposal of December 2026, kept for its reasons.** Lithos Client 1.1.2 has since built §6.1 to §6.6 for the `ZC_Series_*` contracts, with other
names and limits. §8.14 lists what differs. The protected order's contract exists (§8.7, §8.11), and no client fills it.

The pool scripts in §3 do not depend on Lithos. A wallet
or an independent batcher can submit their ordinary transactions. This
section describes work for `Lithos-Client`, based on its existing ZC and
LithosDex V2 paths at `dc3961771`. The cited modules exist, while the pool
extensions, configuration and endpoints below are proposed. The cycle
in §6.11 also works as a design for independent batchers.

### 6.1 Module-by-module integration map

Use `app/transactions/batching/sigmafi/zc/` for ZC execution and the
existing candidate and arbitrage stages for producer-specific dependencies.

| Layer | Client files | Proposed work |
|---|---|---|
| Pins | `lithos-lib/src/main/resources/sigmafi/zc/`, `ZcContracts.scala`, `ZcContractsSpec.scala` | Import both experimental registries separately. Check per-market tree and expression hashes. Distinguish `ZcKind` and `ZcExpression` by family even when template hashes match. |
| Readers | `ZcBoxes.scala` | Parse mint, pool, slot and intent defensively. Check types, sizes, bounds, pins, marker ID and schedule before indexing. Reject truncated or ambiguous states. |
| Tracking | `ZcBook.scala`, `ZcTracker.scala`, `ZcFeed.scala` | Index by `L`, slot by pool and bond asset, intent by pool. Maintain parent-anchored confirmed state, candidate changes and a separate `CompleteMempool` overlay. Roll back all three on a branch change. |
| Resolution | `ZcResolver.scala`, `ZcBatchPlanner.warmCaches` | Resolve verified request origins, collateral policies and variable-64 disclosures in the background. Bound positive and negative caches, invalidate on a reorg. |
| Price and rules | `ZcPricing.scala`, `ZcRules.scala` | Port the §4.8 accrual price, the §4.9 integral, purchase limits, reserve requirements, auction targets and maturity checks. Expose a refusal reason per path. |
| Matching | `ZcMatcher.scala`, `ZcPrecomputedMatches`, `ZcBatcher.cachedMatches` | Let verified pools compete with offers. Simulate successive signed outputs and invalidate stale matches. |
| Transactions | `ZcBatchTransactions.scala`, `ZcSizing.scala` | Build mint, primary, secondary, pull, direct and mixed sweep, deposit, redemption, refund and both refresh paths. Check actual serialized bytes, costs and minimum value at each output. |
| Scheduling | `ZcBatchPlanner.scala`, `ZcBatcher.scala` | Coordinate public and candidate claims, select the first guard spend, advance signed successors and rebuild stale chains under §6.4. |
| Liquidations | `ZcCollateralPricing.scala`, `ZcCollateralArb.scala`, `ZcMempoolArb.scala`, `ArbStage` | Add a slot target using §3.4. Treat the carried marker and protected currency separately from saleable collateral. |
| Accounting | `BatchingStatistics.scala` | Attribute execution fees to SigmaFi and realized auction trading profit to arbitrage, counting each once. |
| API and wallet | `ZcReads.scala`, `ZcWrites.scala`, `ZcDrafts.scala`, `ZcJson.scala`, `ZcUserTransactions.scala` | Expose pool discovery, creation, deposit and redemption. Show family, dates, idle cash, unswept claims, auction exposure and reserve. Return the accrual quote, input ID, cutoff, fees, minimum and expiry. For a protected order add the count of live and unswept loans and an estimated wait. |

Suggested records are `ZcSeriesPoolMint`, `ZcSeriesPool`, `ZcPoolSlot` and
`ZcPoolIntent`. Index pools by LP ID, then slots by pool and underlying
asset, and intents by pool. For the proposed builders, map each operation
to a named function so execution and accounting can share the same result.

| Purpose | Suggested builder names |
|---|---|
| Open and deploy | `mintSeriesPool`, `poolFillOrder`, `poolBuyAsk` |
| Recover | `poolAsyncPull`, `poolDirectPullSweep`, `poolSweepSlots` |
| Handle subscriptions and returns | `poolBatchDeposit`, `poolBatchRedeem`, `poolIntentRefundPiece` |
| Renew | `poolSlotRefreshPiece`, `poolRefreshPiece` |

Example routes for a future API are `/sigmafi/zc/pools`, `/create-pool`,
`/deposit` and `/redeem`. An order-book curve can display a pool's rate for
the matching maturity. Price the actual order size again before signing.

### 6.2 Unified matching with lend offers

1. Rank verified active pools and eligible offers deterministically. The draft
   proposes descending batcher fee, breaking ties by ascending box ID. A
   protected deposit premium must not change the borrower quote or purchase
   fee. Priority is a client policy.
2. For a fixed maturity require equality to `M`. For a mode-2 window check
   the whole intended inclusion window and solve the principal at `M`.
   For an on-close duration the chosen start plus duration must equal `M`.
   Secondary buys need a genuine one-unit ask, issuing box, matching live
   two-unit bond and a valid payment under the seller's own terms.
3. Exclude purchases before `H` when applicable and after `M - Dmin`.
   Test collateral, oracle freshness, order guard, remaining cash, ERG
   budget, slot funding, token count, utilization and exact yield.
4. Among eligible sources consider the highest annualized yield first,
   using exact integer comparisons and stable box-ID ties. Recompute the
   successor's cash, `n`, `F`, `P` and marker count after each selected leg.
   Stop on budget, cap, deadline or lack of qualifying orders.
5. Precompute during `discover()` against a specified parent, inclusion
   height, resolver generation, oracle ID and pool input ID. Simulate prior
   sweeps and deposits. Rebuild descendants if a predecessor or the deposit
   set changes. Keep expensive proof generation off the candidate path.

### 6.3 Transaction dependencies in a candidate block

A pool is a singleton. Each successor spend must take the actual signed
output of its predecessor. Record all parents, including vault, oracle,
slot and funding dependencies. The following is a preferred scheduling
policy. Decide whether a protected fill will use the pool **before**
committing any other guard spend (§6.4). Its sweeps must include the order.

| Stage | Proposed action | Pool effect |
|---:|---|---|
| 0 | Include available repayments, eligible liquidations and independent packed refunds or refreshes. | A bond can become a vault without spending the pool. |
| 1 | Pull vaults as needed, retaining the direct repayment route where possible. Sell eligible auction lots when a buyer exists. | Holding can become ready or auction. Sale can make it ready. No R4 change yet. |
| 2 | Sweep up to 12 direct repayments and ready slots per spend, chaining additional sweeps when affordable. | Credit actual cash, return markers, update counters. |
| 3 | Fill protected orders on the previous block's pool box or a sweep they joined. Then quote other deposits on the latest input. | Issue shares and add cash. The legacy fundraising guard requires a complete sweep. |
| 4 | Fill one primary order or purchase one existing bond per pool spend. | Deploy cash and create authenticated custody. |
| 5 | At maturity, after the final sweep, pay redemptions in place of new deposits and lending. | Replenish the reserve or close. |
| Independent | Open valid requests, process expiry refunds and refresh aged boxes where eligible. | A mint creates a new chain. A pool refresh spends the current singleton. |

An order fill needs the issuing order at input 0. Each primary mint is a
different transaction. Multiple repayments and ready positions can share
one sweep. A batch of native intents can share one op 2 transaction.
The current guard isolates these operations, so a sweep and a deposit are
two linked transactions even in the same block.

The current `CandidateBuilder.scala` orders pre-arbitrage sources before
the arbitrage and V2 settlement stage, then post-arbitrage work. A sale
or a V2 witness produced in that later stage is unavailable to an earlier
planner. Add an explicit dependent pass with its own time and cost budget,
or defer the deposit. Never treat a planned auction as realized cash.

### 6.4 Candidate and public broadcast paths

| Question | Producer candidate | Public broadcast |
|---|---|---|
| Height | Build and sign for the exact candidate height. | Evaluate the possible inclusion heights, cutoff, expiry and oracle age. |
| Fees | Account for candidate collection and actual builder policy, including any zero explicit miner fee. | Budget the current miner fee and fund the ordinary batch from authorized deductions. |
| Conflicts | Resolve competing spends, inclusion of parents and available budget as a package. | Skip spent, refused and pending-conflict inputs until the configured wait clears. |
| Oracle updates | Include the exact required ancestor before dependent purchases. | Defer if the referenced oracle is being refreshed and stale execution is possible. |
| Failure | Keep only a valid prefix with every required ancestor. | Never submit a child after a parent is refused. Rebuild on the next eligible state. |
| Quotes | Compute the exact batch allocation at the target height. | For the existing three-block quote policy, check every possible inclusion height. Accrual prices are independent of the curve and rise each block by at most `G / 10^6`. The input, cutoff or expiry can also change. |
| Protected execution | Sign checks, joined sweeps and fill for this height, with the parent proof and the producer input. | Not possible: only this block's Lithos producer can fill it. |

A minimum share check alone does not make one fixed transaction valid
throughout a height window. Native continuous allocations must equal the
individual floors at inclusion. If those floors vary, the signed outputs
can be wrong even when every quote clears the owner's minimum.

#### Pool input contention

**First-release batching requirement.** Every subscription, sweep, purchase,
redemption and guard refresh for one `L` competes for the same live pool
box. A stale quote can also lose its proof, a producer funding input or a
shared ancestor. Run one coordinated plan per series and check its input
claims against other series and candidate stages. Parallelize discovery,
proof preparation and independent work. Only one selected transaction can
consume each box ID.

**Reuse the LithosDex V2 planning patterns.** These are implementation
references in `Lithos-Client` at `dc3961771`. The Series planner still needs
its own pricing, evidence, priority and conflict tests.

| Reference under `app/transactions/` | Behavior to carry over |
|---|---|
| `batching/lithosdex/LD2ArbSource.scala` · `prepare`, `commit` and sequential rounds | Prepare by parent off the signing path. Exclude claimed inputs, carry missing selected ancestors once, check the budget, then advance local state from the signed outputs. Continue only on progress. |
| `candidate/CandidateBundle.scala` · `carriesItsParents` and admission | Declare dependencies, reject duplicate input claims and missing package parents, and budget the complete selected package. Local package admission gives no on-chain guarantee that a later child will be included. |
| `batching/lithosdex/LD2FallbackExecutor.scala` and `engine/PublicTxRetry.scala` | Check a fresh complete mempool view at the expected parent, exclude pending spends and held inputs, and mark pool boxes used after an accepted broadcast. Bound retries and release unused funding. |

**Select the first spend before signing descendants.** Index verified
series by `L` and reservations by the concrete input box ID. Pin the parent
header, target height, pool box ID, selected order IDs, progress, fee inputs
and relevant oracle versions to each plan. Track read-only witnesses
separately from ordinary spend claims. Deduplicate unconfirmed ancestors
and include them before their children. Do not treat two observations of the
same box as two available spends.

1. **Resolve recovery and maturity first.** Prioritize needed sweeps, and
   eligible redemptions once the book is clear at maturity. Keep independent
   bond settlement, slot work and refunds serviceable. When protected orders
   wait on the same pool, run their checks first and let them join the sweeps.
2. **Give the first guard spends to at most one protected chain.** If every
   loan is live or can be swept now, group the compatible orders and fill
   them once. An ordinary deposit, purchase or public worker that spends the
   pool first breaks the chain for this block. If the proof or producer input
   is unavailable, release the reservation promptly. Never withhold the pool
   waiting for a future Lithos block.
3. **Advance one transaction at a time.** Reparse the exact guard successor,
   verify its script, ID tokens, reserves, counters, terms and cash, then
   reprice the next compatible batch or purchase. Stop
   at close, lack of progress, budget, ancestor depth or deadline. Rebuild
   the affected suffix if a signed parent, order set, fee input or quote
   changes. Never promote an unsigned output or a dropped candidate to
   confirmed state.
4. **Coordinate public and candidate workers.** Maintain separate confirmed,
   candidate and mempool views with a shared local reservation check.
   Recheck freshness, conflicts and expiry before signing
   and before broadcast or final admission. A fresh snapshot must account
   for in-flight public submissions and retry holds. Do not publish a rival
   spend of a locally reserved box. Follow a pending successor only when
   the path permits it and all ancestors are available. A mempool successor
   cannot satisfy the parent proof of a protected fill.
5. **Recover without blocking others.** On contention, rejection, timeout,
   dropped ancestors or reorg, discard invalid proofs and descendants.
   Reconcile outstanding broadcasts and holds before releasing inputs.
   Rebuild from the winning authenticated successor or the restored parent.
   Bound the queue, conflicts retried per parent, proof work and wall time
   per pool. Rotate across series. Track order age, skipped windows, stale
   proofs, competing spends, rebuilt descendants and confirmed
   fills. Local reservations coordinate this client only.

**Example.** A parent pool `P0` has three loans, one of them repaid earlier
and unswept. In block `h` the producer checks the two live loans, joins the
sweep that turns `P0` into `P1`, and fills the protected orders from `P1`,
creating `P2`. An ordinary batch can spend `P2` and a purchase the next
successor. A second protected chain for this series waits for the next block.

### 6.5 Collateral sales and arbitrage

Add a `ZcPoolSlotTarget` carrying the slot, market, additional price and
post-sale currency. Quote §3.4 with integer ceiling arithmetic. In the
ordinary mode subtract held currency from the total target. In excess
mode price only the additional payment. Apply the one-unit minimum through
the final fallback block and maintain the ERG floor on the successor.

A candidate may fund a purchase from a permitted `ArbStake`, acquire any
required SigUSD, buy the lot, trade saleable collateral through available
venues and return funding in an atomic route. Evaluate liquidity, slippage,
fees and unpriced residue before accepting. Public `ZcMempoolArb` execution
also requires a valid route and budget. A profitable plan is conditional on
actual market depth. No buyer, positive recovery or miner participation is
guaranteed. The pool counts proceeds only after the resulting slot is swept.

### 6.6 Bounds, configuration and attribution

The first two limits are on-chain. The remaining proposed settings are
starting points for load tests. A cap can delay a protected order. It must
never count a partial portfolio as complete.

| Bound | Value | Scope |
|---|---:|---|
| `MaxSweepSlotsPerTx` | 12 | Contract limit, ready and direct combined |
| `MaxIntentsPerTx` | 12 | Contract limit for native intents |
| `MaxLoansPerCheck` | 200 | Suggested, the largest step measured. Chain further steps |
| `MaxTrackedPools` | 256 | Suggested verified pool cache, with isolation for high-activity pools |
| `MaxPoolsPerPass` | 16 | Suggested CPU bound |
| `MaxPoolFillsPerPool` | 8 | Suggested chain bound within the overall match budget |
| `MaxPoolSlotPullsPerPass` | 16 | Suggested limit to keep other actions serviceable |

Keep the existing planner budgets in view. At the reviewed revision,
`ZcBatchPlanner` defines 128 background resolver reads, 32 candidate
resolver reads, 16 matches per build and 32 standalone actions. Bound
tracked slots, intents, proof bytes, stale cache entries and queued
parents separately. Filter malformed and unknown origins before expensive
work. Bisect a failing native batch to isolate bad inputs, recomputing every
quote and successor. Split a portfolio check into chained steps, never into partial coverage.

Illustrative configuration for future implementation, to reconcile with
`SigmaFiBatchingConfig` and shipped defaults before enabling it.

```hocon
batching.sigmafi {
  poolsEnabled = true
  maxPoolFillsPerPass = 8
  maxSweepSlotsPerTx = 12
  maxPoolIntentsPerTx = 12
}
```

Keep existing `batching.arb.zcEnabled` and `batching.sigmafi.collateralArb`
controls separate. In `BatchingStatistics`
attribute mints, trades, subscriptions, returns, sweeps, refunds and refreshes
to `sigmafi`. Record profitable auction legs under `arb`. Track any protected
service fee separately from its base execution cost, miner fee and refundable
budget. Distinguish projected fees, signed packages and confirmed outcomes.

### 6.7 The protected Lithos order

**What it promises.** *Fill my deposit only if every open loan in this pool
was live at the end of the previous block, and every settled one has been
swept.* The price is the pool's ordinary accrual price. The order is a
separate contract using the direct deposit path, so a pool needs no Lithos
code and other lenders are unaffected.

**Is it useful?** Yes, for one specific risk. A loss that has happened but
not been swept still counts on its line, and entering then costs 16.3% of
the shares in the §4.8 example. An ordinary deposit can only set a minimum,
which does not tell the lender why a quote is good or bad. In simulation the
book was fully swept 71–72% of the time when sweeps took up to a day, and
97% when they took up to an hour. The order turns that uncertainty into a
wait, on average 3.3 to 3.4 hours in the slower case.

It is worth less when keepers are quick, and nothing on a pool without
loans. It cannot see a loan about to default, a collateral shortfall or a
settlement in the same block. It protects the entrant. Holders gain only
because sweeps are paid for sooner.

**Why it carries no special price.** A discount would make existing holders
pay for the entrant's protection, and the evidence does not show that the
loans are worth less. It would also need pool code that trusts Lithos, proof
that orders were committed early, and a second price in every path. Charge
the entrant a service fee for the work instead. Miners earn that fee and the
sweep and pull fees behind it.

**Terms.** The prototype has this layout.

| Field | Content |
|---|---|
| R4 | Owner script hash, for delivery, cancellation and refund |
| R5 | Series ID `L` and slot marker ID `A`, 64 bytes. The wallet verifies both before posting |
| R6 | Minimum shares, fill fee, refund fee, expiry height |
| R7 | Last bond asset ID checked |
| R8 | Height of the check, live loans counted, 1 if linked to a sweep |

| Operation | Who | Effect |
|---|---|---|
| Check | Anyone | Verifies more loans and records progress. Value, tokens and terms stay fixed |
| Join a sweep | Anyone | Rides along with a sweep that clears loans settled before this block |
| Fill | The block's Lithos producer | Requires a complete check. Pays exact shares, tagged with the order ID |
| Refund | Anyone after expiry | Returns the deposit less the refund fee |
| Cancel | Owner, at any time | Co-spend at the owner script |

Several orders for the same pool, with the same progress, share
each transaction. The first does the shared work once and the rest check
that it did. Each owner gets the individual floor, and the pool's total
release must equal the sum. Nobody can add an unprotected deposit to the
same spend. A failed or incomplete check costs the owner nothing.

Native intents and protected orders need separate transactions, because the
pool's direct path requires that no native intent is spent.

### 6.8 Checking a portfolio of any size

One transaction can check a few hundred loans. The order carries its
progress in registers, so a chain of transactions can check any number.

```text
order ── check loans 1..200 ── check 201..400 ── join sweep ── fill
            (h, 200)              (h, 400)        (h, 400, linked)
```

For each loan the transaction reads two boxes: the slot, which must hold one
`A` and be in the holding state, and the live bond, which must have the
pinned script and hold two units of the asset named by the slot. A settled
loan has a vault in place of the bond and fails.

**Why the count is complete.** Four facts carry the argument.

1. **No loan counts twice.** Bond asset IDs must strictly increase within
   and across transactions. The order needs to remember only the last one,
   and the cost stays linear. Comparing every pair is quadratic (§8.4).
2. **Every loan counted was live at the end of the previous block.** A data
   input either existed then or was created in this block. A settled bond
   cannot become live again, so a live bond seen now was live then. A loan
   added in this block needs the pool to be spent first, which breaks the
   next condition.
3. **The pool's count is exact.** The fill proves the pool box itself under
   `CONTEXT.LastBlockUtxoRootHash`. The pool holds every marker except one
   per open loan. Counted equal to `n` therefore leaves none unchecked.
4. **Progress is bound to one block.** A count recorded at another height is
   read as zero. An order that misses its block needs no repair and simply
   starts again.

**Sweeping in the same block.** Without more, a producer who sweeps a
settled loan could not fill until the next block, since the new pool box is
absent from the previous one. The order can instead join the sweep. That
step proves two things under the previous root: the pool being spent, and
the repayment vault or cash slot of **every** loan being removed. The order
and the new pool are then outputs of one transaction, and the fill compares
their transaction IDs. More sweeps can follow, each linked to the last.

The second proof is essential. Suppose loan X is live, loan Y is settled but
unswept, and X repays and is swept in this block. An old view of X could
then stand in for Y and the count would still match. Requiring that every
swept loan had already settled keeps the two sets apart. A signed test
rejects this case.

The join step does not insist that the pool spend is a sweep. Joining a
deposit or purchase is safe for the same reason: a settled loan that was not
swept stays in the pool's count, so the totals cannot match. A signed test
joins an ordinary deposit, fills after it, and fails if one loan is unchecked.

**Measured cost** of one check step with one order and its funding input.
Each loan adds about 290 cost units and 64 bytes.

| Loans in one step | ERG cost | ERG bytes | SigUSD cost | SigUSD bytes |
|---:|---:|---:|---:|---:|
| 1 | 15,445 | 2,728 | 15,849 | 2,795 |
| 25 | 22,351 | 4,265 | 22,759 | 4,332 |
| 50 | 29,544 | 5,865 | 29,958 | 5,932 |
| 100 | 43,932 | 9,068 | 44,355 | 9,135 |
| 200 | 72,706 | 15,468 | 73,150 | 15,535 |

The fill after those 200 checks cost 21,991 in ERG and 22,716 in SigUSD.
The harness limit is 1,000,000 per transaction. Steps larger than 200 were
not run. Chains multiply the fixed cost of about 15,000, so use large steps.

**Not covered.** Collateral health needs a separate oracle check on each
loan. Order boxes need not exist in the previous block, since entering late
gains no better price.

### 6.9 Reusing Lithos block authentication

The fill uses the genesis evidence that `LD2_RollupFeeBox.ergo` already
trusts, plus the producer co-spend from `LD2_Settlement.ergo`. Paths are
relative to `Lithos-Client/lithos-lib/src/main/resources/lithosdex/`.

1. The beacon holds one collateral token at the pinned gate script and was
   created at this height.
2. The emission config, identified by its NFT, names the Holding script.
3. The Holding is output 0 of the beacon's own transaction and its R7 is
   `(HEIGHT, HEIGHT, 0)`.
4. An input is spent at the producer script named by Holding R8.

This works in every Lithos block, including those without a DEX settlement.
The test uses stand-in scripts and tokens for the beacon, config and Holding.

**What Lithos adds.** The portfolio proof itself does not depend on Lithos.
Another builder could make the same chain under a contract of its own. The
order asks for a Lithos producer all the same (decided on 27 December 2026, §8.11).
A producer chooses the block's contents, can place sweeps, checks and fill in
the right order, and knows the previous root. The fill needs that block's own
previous root, so it cannot be prepared earlier.

**What orders transactions.** A read-only witness establishes a fact about
a block or a snapshot. Ergo's [block output lookup](https://github.com/ergoplatform/ergo/blob/master/src/main/scala/org/ergoplatform/nodeView/state/UtxoState.scala)
can resolve a data input across the block, including one already spent in
it. A same-height reference alone cannot prove that a deposit came after a
particular sweep. Spending the sweep's actual successor does.

### 6.10 How far the guarantee extends

- **Ordinary path.** Prefer repayments, liquidations, sweeps, deposits and
  then purchases. Pull and sweep fees reward the clearing work. The pool
  does not force any wallet into that order.
- **Protected order.** It covers this deposit only. Another deposit can still
  enter at the accrual price while a loss waits to be swept. A verified
  entry has no seniority or insurance.
- **Informed parties.** A producer may see a pending repayment or default
  and choose what to include. The order shows the state at the end of the
  previous block and nothing about what the producer knows. Enough paid
  sweeping, from fees and order volume, narrows the window in which that
  knowledge has value.
- **Contention.** An order can fill only from the previous block's pool box
  or one it followed by joining each spend. Any pool spend it did not join
  ends its chance for that block. Put all compatible orders in one fill,
  since an order left out of a fill waits for the next block.
- **Liveness.** An open auction prevents a complete check, since that loan is
  neither live nor swept. Orders for that pool wait, expire or are cancelled.

### 6.11 A 30-block entry cycle

**Deferred research.** Neither launch plan requires periodic admission.
Sections 6.11–6.13 retain the ordering options for future comparison.

**Proposed guard policy, independent of Lithos.** Ordinary Ergo height can
enforce when the pool may change. The important extra step is to define
what "settle first" means and require evidence at admission. A timer alone
cannot tell whether a borrower has created a repayment vault elsewhere.

One example starts cycles at a fixed height `h0` committed at genesis.
For `h >= h0` set `epoch = floor((h - h0) / 30)` and `phase = (h - h0) % 30`.
The first admission height is `h0 + 29`. The last admission must be strictly
before `K`. Require a usable first window when promising periodic entry.
Use consensus `HEIGHT`. A participant cannot select the phase by choosing
a creation stamp.

| Phase | Pool transactions before `K` | Independent activity |
|---|---|---|
| 0–24 | Buy eligible bonds, sweep settled slots, refresh. No subscription. | Lenders post or cancel orders. Borrowers and keepers can settle. |
| 25–28 | Pause both purchases. Allow sweeps and maintenance. | Keepers pull vaults, sell lots and clear ready slots. Lenders can still queue for the next snapshot. |
| 29 | Allow at most one eligible subscription batch at the common input price. Freeze other guard transitions for this height. | Borrowers can still repay, liquidate or recollateralize under ZC rules. Independent slot actions can continue. |
| Next phase 0 | Resume lending and sweeps, even if nobody filled the previous batch. | Unfilled eligible orders can wait for another window, expire or cancel. |

The four dedicated clearing heights are illustrative. Sweeping throughout
the earlier heights helps keep the backlog small. At and after `K` remove
the periodic restrictions and keep subscriptions closed. Ordinary purchase
limits through `M - Dmin`, recovery, refresh and mature redemption still
apply. Never make a borrower wait for an admission window or a producer.

**Enforce the boundary.** Write `a = h0 + 30 × epoch + 29`. A strict
admission at `a` requires proof that every position unsettled in the pool
accounts was still a live bond at the **end of `a - 1`**. Use §6.8 as the
reference check, including reconciliation of the two ceiling totals if
enabled. Thus a completed repayment or liquidation must already have made
it through any pull, sale and sweep. A holding slot matched to a vault,
an open auction or ready cash prevents this admission. Live loans may
remain. Check any collateral-health requirement separately.

Store `lastAdmittedEpoch` in authenticated pool state, initially below the
first epoch. Require a strictly newer epoch and a nonempty, positive,
funded batch. Advance it in the successor and preserve it elsewhere.
Disable direct issuance and all alternative admission paths during a strict
cycle. Enforce the freeze in **every** dispatch branch, including after
the deposit in the same block. Bind genesis so it cannot introduce an
extra admission or fresh inventory in a closed phase. Do not rely on a
batcher to keep a phase flag up to date. No transaction is needed to roll
over an empty or failed window.

**Example with `h0 = 100`.** Stop purchases at 125. A bond repaid at 127
can be pulled and swept at 128. At 129 the pool can issue against realized
cash and the remaining live positions. If the repayment vault is still
there at the end of 128 the strict window fails. Clear it from 130 and try
again at 159 if still before `K`. A bond first repaid in 129 was live at
the cutoff. It does not invalidate the snapshot, even if repayment appears
earlier in that block than the deposit.

A liquidation that is merely eligible, an unpublished transaction and a
mempool repayment have no settled receipt at the cutoff. Eligibility tests
could require a particular fresh oracle and rule. They cannot prove someone
will execute the liquidation. An auction can span many cycles. A strict
gate can therefore close to entrants indefinitely. Height can reject an
out-of-order admission. It cannot make someone buy a lot, submit a sweep,
include a batch or select orders fairly.

#### Can the scheduled check be cheaper?

A possible optimization proves just **live status** at the boundary. It
depends on stronger guard restrictions than §6.8. It has only been tried
as an isolated predicate (§8.4).

1. Freeze the set of positions for the entire admission height. No route
   may add, replace or retire a slot for this series, even after the batch.
   Maintain the authentic marker invariant and one-way ZC transitions.
2. From the genuine guard require exactly `n` holding slots with one `A`
   each and exactly `n` matching live two-unit bonds as data inputs.
   Check script hashes, `L`, the distinct **bond asset IDs**, unit amounts,
   face, maturity and all position totals. Different box IDs can represent
   successive versions of one position. Reject a repeated underlying ID.
3. With no additions, every witnessed identity must belong to the boundary
   inventory. A refresh or recollateralization can only continue a live
   identity. A previously settled bond cannot return from its vault to a
   live two-unit bond. Hence `n` different live identities account for all
   `n` positions under those assumptions.

This argument deliberately tolerates a version visible elsewhere in the
same block (§6.9). It establishes neither exact parent bytes nor parent
collateral balances. Without the full-height freeze a new live purchase
could substitute for an omitted old position with matching totals.
Use the parent-root check for exact snapshots, arbitrary-height execution
or any case where the assumptions have not been established. Test actual
block validation, rent handling, origin and every route that moves a marker
before relying on the shortcut. Bound portfolio size at purchase if a
pool promises a full scan. Oversized portfolios must never silently pass.

### 6.12 What the queue promises

**Simple queue.** An order escrows one owner's funds and identifies the
series, earliest eligible cycle, expiry, required mode, minimum shares,
reserve budget, maximum execution fee, recipient and cancellation rule.
For a batch at `a`, prove each spent order existed under the parent root at
`a - 1` if promising prior commitment. Bind the exact input IDs. A creation
stamp alone cannot prove prior inclusion. A commitment before the clearing
phase needs an earlier authenticated checkpoint or registration.

Apply §4.6 once per owner using the same pre-batch state. One proposed
limit is twelve orders, subject to measurements with the portfolio proof.
Require distinct payments tagged by order ID, return unused funds and
charge execution fees only on a successful fill. Unspent orders remain
independently cancellable or refundable. Never force a weaker condition
on rollover. Show the last eligible window before `K` and provide a refund
path when no window remains.

A batcher can choose among eligible independent boxes. The pool cannot
infer that an unreferenced public order exists. A one-batch limit also
makes a small early batch capable of using the whole window. A minimum
batch size can make quiet rounds fail. Neither setting guarantees FIFO.

**If queue priority is contractual**, register orders into an authenticated,
bounded per-series queue before the cutoff. Commit to sequence numbers,
order IDs, count and head, freeze that commitment and consume the required
prefix with the guard. Require a deterministic rule for capacity, partial
fills, expired, cancelled, unfunded and unfillable entries. Prove each skip
and update the queue atomically. Provide bounded cleanup and refunds so a
single unfillable head cannot hold everyone indefinitely. Registration
adds contention and fees. Start with the simple queue unless inclusion
priority justifies that cost.

### 6.13 Combining the ceiling, cycle and Lithos

These mechanisms address different interests. A creator must commit to the
pool-wide admission rules before issuing `L`. The order can ask for more
protection within those rules.

| Choice | Protection for holders | What a depositor can require |
|---|---|---|
| Existing fundraising | No issuance while any position remains | Enter against cash in an eligible window |
| Existing continuous with an optional order | Other issues still use the model | Require cash, a snapshot, a Lithos witness or a combination on this order |
| Product 1 · Accrual Series | Every issue pays the accrual price | Enter now, or post a protected order at the same price |
| Product 2 · Integrated market | Every issue satisfies §4.6 | Enter at the ceiling or buy existing shares at available prices |
| Proposed strict cycle with capped receipts | Same bound on every issue and one common scheduled batch | Verify prior clearing on ordinary blocks, optionally require Lithos as well |

**Current choice.** Begin with accrual pricing (§4.8), average-rate loans
(§4.9), an opening window and borrower refunds (§1.1–1.3). Reserve the universal issuance rule
for the later integrated market. Both proposals keep continuous access.
A queue protects participating orders only. A strict cycle would trade
that access for a common cutoff. A timing rule alone still leaves
unrealized interest and future recoveries subject to model error.

Lithos can coordinate the preceding sweeps, share evidence across orders
and authenticate a producer under §6.9. On a strict cycle the
order also needs a qualifying block at the admission height. It may wait
several rounds or expire. An express route outside that height must be a
separate policy explicitly allowed at mint. Require the full parent check,
the same economic minimum and any queue priority promised to others. That
policy gives up the single scheduled admission guarantee. A producer
witness by itself can never waive the cap price, settle a still-live loan
or prove that no other orders were waiting.

---

## 7. Series with integrated liquidity

**Product 2, conditional on demand.** Pair one maturity's `L` with its own
lending currency. Use ERG for an ERG series and SigUSD for a SigUSD series.
Make it possible to sell a claim to someone else before redemption. Keep
primary issuance open under §4.6. Only new subscriptions increase lendable
capital. Transfers at a discount offer access to interest already embedded
in the book without releasing new shares below the ceiling.

[Dexy](https://docs.ergoplatform.com/eco/dexy/) and
[USE](https://ergoplatform.org/en/blog/Ecosystem-Spotlight-USE-a-Universal-Stablecoin-for-Ergo/)
provide precedents for linking issuance to a secondary market. A Series
has no target peg. Its price reflects remaining time, expected recoveries,
opportunity cost and inventory. A fungible claim on a finite loan book
can rationally trade below its maximum recovery. Never use the attached
market's spot quote as the issue price, solvency proof or collateral oracle.

### 7.1 Who owns the market

Bind one canonical position to the series, while allowing unrelated venues
to trade the same asset. Keep the market's budget, rights and losses
separate from the pool. A sponsor could be the creator, a treasury or a
separate liquidity provider. Its commitment, fee rights and terminal
recipient must be public before launch. A lock restricts withdrawal. It
cannot create liquidity or guarantee the sponsor a return.

**Why the separation matters.** Suppose the holders own both the loan
book and the market. Let `A` be lending assets excluding market inventory,
`Y` the market's cash, `S` all outstanding shares and `X` the shares held by
the market. Cancelling the internal claim gives a value per external share
of `(A + Y) / (S - X)`. With 100 in lending assets, 10 in market cash,
110 shares and 10 internal shares, each external share represents 1.10.
Selling those ten shares for 10 gives `120 / 110 = 1.0909`. Existing
holders have lost about 0.909 in aggregate without any new issuance.

For the proposed independent market, all its shares are genuine outstanding
`L`, purchased or subscribed on ordinary terms. Count them in `S`. Its
cash never enters `C`, `T` or the operating reserve. Its trading losses
have no claim on pool funds. Selling its inventory transfers value between
the sponsor and trader. Exclude the maker's residual assets from promised
LP recoveries. No free shares, synthetic quote reserves counted as cash,
hidden loan subsidy, guaranteed buyback or recurring claim on borrowers'
surplus is allowed.

### 7.2 Seed capital and exit depth

[Open the interactive worksheet](SERIES_POOL_ECONOMICS.html). All numbers
in §7.2–7.4 use a hypothetical market. No Series trading history is
assumed. The model uses a shifted constant-product curve, as in the
[concentrated liquidity construction](https://app.uniswap.org/whitepaper-v3.pdf).
It separates the full swap fee from active reserves to isolate inventory
effects. The calculation uses continuous units. Actual LithosDex V2 fees,
integer quotes, pending balances and compounding differ (§7.5).

**Opening assumptions.** There are 1,000 outstanding shares. One share
opens at one ERG. A pre-existing loan book can eventually pay 1.06 ERG
per share in the full recovery scenario. The sponsor has 50 ERG outside
the pool and can optionally acquire 50 of the 1,000 shares at launch
for another 50 ERG. The new loans and trading path are held fixed within
each comparison. A 30 bps fee on gross input stays with the sponsor.
The 6% payout increase is for the example term, without annualization.
The 30 bps fee applies to each trade.

| Starting inventory | Cost at launch | Initial service | When buyers arrive first |
|---|---:|---|---|
| Cash only | 50 ERG | Buys shares from exiting lenders. Can resell acquired inventory. | No shares to sell. Seek another seller or use primary entry. |
| Two-sided | 50 ERG + 50 purchased L | Buys and sells at launch | Can sell up to 50 L, subject to limits. |

**Same opening bids with half the capital.** In this example both start
with identical shifted balances. The cash-only case begins at its upper
endpoint. A buyer cannot withdraw virtual shares. Both designs can run
out of real cash during a wave of sales.

For `X` real shares, `Y` real cash and fixed offsets `Vx, Vy`, let
`x = X + Vx`, `y = Y + Vy`, `k = x × y` and `p = y / x` in ERG per L.
Use `J` starting cash, `w` the width parameter and `g` the fraction of input
left after the fee. At the opening price of one, set

```text
D = J / (1 - 1 / sqrt(1 + w))
x = y = D                     k = D²
Vx = D - X                    Vy = D - J
lower spot = 1 / (1 + w)      upper spot = 1 + w for two-sided, 1 for cash only

Sell q gross L      cash received = D × g × q / (D + g × q)
Buy q net L         cash required = D × q / (g × (D - q))     if q <= X
Maximum gross sale  qMax = D × J / (g × (D - J))
Gross sale at average >= 0.99 ERG
                    q99 = min(qMax, max(0, D × (g / 0.99 - 1) / g))
```

Reject a full order beyond available inventory or fill only its authorized
part at the minimum input for the amount paid. These opening formulas
assume a single fill. Recompute from the successor for subsequent trades.

| Width `w` | Lower spot | L sold at average ≥ 0.99 | L sold before cash runs out | Cash for selling 20 L | Cash seed for selling 50 L at average ≥ 0.99 |
|---:|---:|---:|---:|---:|---:|
| 2% | 0.9804 | 35.99 | 50.65 | 19.862 | 69.46 |
| 6% | 0.9434 | 12.35 | 51.63 | 19.714 | 202.44 |
| 12% | 0.8929 | 6.44 | 53.07 | 19.511 | 388.39 |

At `w = 6%` and `g = 0.997`, `D = 1,741.3025`. Only about **1.23% of
the series** can exit in one trade within 1% of par. A 50 L sale receives
48.463 ERG. If 5% of the series must exit within 1%, the required 202.44
ERG seed is about 20.24% of launch capital, before purchasing any shares.
For a different target, scale `J` by the desired size divided by `q99`.
A fee of 1% or more consumes that entire discount budget for any positive
sale. At 3% this model pays 19.186 ERG for 20 L. High quoted fee revenue
has little meaning if traders choose a cheaper route or decline to trade.

### 7.3 Who earns the spread and who bears the loss

**Inventory stress.** Hold `w = 6%`. Give a trader perfect information
about the eventual payout `R` while the venue is still open. They maximize
the proceeds of one trade against the opening reserves. They buy while
`p / g < R` and sell while `g × p > R`, stopping at equality or an empty
reserve. Equivalently, on a buy set `x' = max(Vx, sqrt(k / (R × g)))`,
and on a sale set `y' = max(Vy, sqrt(k × R / g))`. Derive the other shifted
balance from `k`. No trade occurs inside the fee spread. Mark acquired
shares and fees in L at `R`. Each row starts from the original position.

| Final ERG per L | Cash-only sponsor gain | Two-sided sponsor gain | Two-sided gain vs keeping original cash and L |
|---:|---:|---:|---:|
| 1.06 | 0.000 | +1.629 | −1.371 |
| 1.00 | 0.000 | 0.000 | 0.000 |
| 0.96 | −0.611 | −2.611 | −0.611 |
| 0.85 | −6.112 | −13.612 | −6.112 |

All gains are in ERG, including the swap fee. The first two columns deduct
the respective upfront cost. The last deducts `50 + 50 × R` from terminal
wealth. A healthy book can make the two-sided sponsor money while leaving
it worse off than holding. At 1.06 traders buy about 47.46 L before the
marginal price reaches their limit. The sponsor gives up much of the
interest on its starting shares. At 0.85 both designs spend all 50 cash
on about 51.63 L including fees. The two-sided sponsor also loses 7.50
on the original 50 shares. At zero recovery the cash commitment can be
lost in full, in addition to the starting shares.

**What a route can save.** Before `K`, suppose a buyer wants exactly 100 L,
the primary price is 1.06, the buyer accepts that limit and the two-sided
market is still at its opening state. Ignore other bids and fixed costs.
Buy 47.457 L through the curve for 48.934 ERG until the next unit costs
1.06. Subscribe for the remaining 52.543 L for 55.695 ERG. Total cost is
104.629 versus 106 for primary issuance alone. That 1.371 ERG saving
equals the sponsor's foregone value in the full-recovery case. Only 55.695
reaches the loan book. With cash-only initial inventory this order would
all be primary unless another seller appeared. After `K` there is no
primary fallback. A trader can decline both routes if neither offers
adequate expected yield.

Concentrating deeper bids near par increases this exposure. At 0.85 the
incremental trading loss is 6.948, 6.112 or 4.887 ERG for widths of 2%,
6% or 12%, respectively. The experiment deliberately exposes the cost of
trading on stale information. It does not forecast impairments or estimate
the [loss-versus-rebalancing metric](https://arxiv.org/abs/2208.06046).
Use actual flow and quote timing to estimate sponsor returns.

**Two-way demand.** At the same settings a sale of 20 L adds 19.94 L to
active inventory and 0.06 L to fees. A later buyer restoring the opening
reserves pays `19.714248 / 0.997 = 19.773569` ERG for 19.94 L. At `R = 1.06`
the sponsor earns about 0.12292 ERG across both fills. The ordinary cash
seed would have earned 3 ERG if it could instead have been lent for 6%
over the same term with full repayment. It takes **25** such cycles to
cover that opportunity cost. At `R = 0.85` each completed cycle is worth
0.11032, so **56** would cover a subsequent 6.112 trading loss alone.
Both figures exclude operating costs. They assume repeated willing
counterparties, fees kept aside and an identical restored curve. Neither
is an estimate of attainable volume.

**Match buyers and sellers first.** An independent 20 L buy costs 20.293
ERG at the opening two-sided quote. A simultaneous 20 L sale would fetch
19.714 on its own. If executable limits overlap at par, a direct match at
1 ERG with 30 bps of quote value charged on each side costs the buyer
20.060 and pays the seller 19.940. This hypothetical match needs no maker
capital. Enforce both limits, agree the fee destination and route only
unmatched amounts through the curve or primary issuance. Compare a match
with the best executable split, including minimum fees. The maker earns
no swap fee on bypassed volume unless explicitly allocated a share.

### 7.4 Funding the position

**Seed first, replenish from fees.** Start with sponsor funds whose loss
is explicitly accepted. Trial a cash-only bid if the unmet need is early
exit. A two-sided start makes sense when lenders also want to buy before
anyone exits and someone will commit genuine shares. A sponsor can acquire
them during fundraising at the same terms as other lenders. Deduct neither
seed asset from existing holders. A fee pot with no initial capital cannot
promise a market on day one.

For a primary fee `a` charged **on top of** net subscriptions `Dnet`, the
market receives `a × Dnet`. If collected from a fixed wallet budget, take
the fee out before computing shares. A 25 bps fee on 1,000 ERG raises
2.50 ERG. The required net primary flow at that rate is

| Funding goal | ERG required | Equivalent net deposits |
|---|---:|---:|
| Initial 50 ERG cash alone | 50.000 | 20,000 ERG |
| Two-sided seed valued at par | 100.000 | 40,000 ERG |
| Offset foregone interest in the 1.06 example vs holding | 1.371 | 548.40 ERG |
| Offset the incremental trading loss at 0.85 | 6.112 | 2,444.76 ERG |

These are separate fixed-book equivalents using unrounded losses. Future
deposits change the loan book and may go elsewhere. Even a successful
launch need not produce that flow. If shares trade below the primary
price, buyers may prefer the market precisely when fee income is needed.
A deposit surcharge raises the price of that route further.

- Keep ordinary execution, Lithos service fees, LP compensation in §4.7
  and a market contribution distinct. A unit paid to the market is no
  longer in pool backing. No lender surcharge is selected for Product 1.
- A market contribution on primary issues would require every issuance
  path to enforce the same accounting, including direct spends. Secondary
  trades through the position pay its fee. Unrestricted token transfers
  and sales elsewhere cannot be forced to pay it.
- Prefer no dedicated market charge on maturity redemption. Its proceeds
  arrive too late to deepen that series before maturity. Any late fee or
  unused pot needs an agreed beneficiary, never an implicit rollover.
- Report collected fees by asset, active inventory, pending income, funding
  and trading losses separately. A fee paid in shares can lose value in the
  same event that consumes the bid. Supply no guarantee of self-financing.

### 7.5 LithosDex V2 or a dedicated contract

The comparison uses `Lithos-Client` at `dc3961771`. Paths beginning with
`LD2_` are in `lithos-lib/src/main/resources/lithosdex/`. The Scala sources
below are in `lithos-lib/src/main/scala/lithosdex/v2/`.

| Decision | Existing V2 behavior | What SigmaFi would need |
|---|---|---|
| Creation | `LD2_PositionMint.ergo` accepts one-sided or two-sided starting reserves. It mints three position units, sends one to the owner script and locks two. | Verify actual pair, position origin, terms, inventory, owner custody, rent and refund paths for both currencies. |
| Custody | `LD2_CLAdmin.ergo` controls resize, pending fee sweep, reconfiguration and extinguishment through the owner unit. | A separate owner contract must constrain every admin spend, successor, fee recipient and final release. Locking only the owner key has no such guarantees. |
| Swap fees | `LD2Genesis.scala` sets the Balanced preset at 300 bps public and 30 bps protected with 15 bps paid out and zero explicit compounding. | Measure Series-specific fees and actual inclusion. Protected pricing may require waiting. Presets are configuration, not production quotes. |
| Reinvestment | `LD2Swaps.scala` and `LD2SettlementBuilder.scala` compound eligible paired extras at the shifted price. `LD2_PoolSwap.ergo` checks proportionality. | One-sided entry fees need a funded counterpart or a separate resize plan. Do not promise automatic reinvestment. |
| Routing | `LD2_SettlementLogic.ergo` checks income. The builder chooses how much compounds. It recognizes specific venue types. | Test discovery, empty-side handling, protected and public quotes, income attribution and ordering. A custom script gets no automatic settlement recognition. |

**Depth and range are different.** With fixed offsets the price endpoints
are `Vy² / k` and `k / Vx²`. Proportional additions to shifted balances
increase `k` and widen the range. A resize that scales real reserves and
both offsets together deepens the market at approximately unchanged
endpoints, subject to rounding. A cash-only position at its endpoint can
in principle resize with just cash. Once it owns both assets, the required
mix changes. Never force a market buy of L at an unconstrained price to
compound. Accumulate small fees and reinvest only when a bounded, valuable
trade or resize exists. A wider range is not a rule for moving the quote
toward the actual maturity payout.

For example, start from 50 L and 50 ERG at the 6% settings. Assume
**both** 2.5 L and 2.5 ERG of reinvestable income. Adding them with
unchanged offsets raises each shifted balance from 1,741.303 to 1,743.803.
The upper spot moves from 1.0600 to 1.0630 and the lower from 0.9434 to
0.9407. Yet the size sellable within 1% rises only from 12.35 to 12.37 L.
Resizing the whole position by 5% with the same two assets leaves the
range unchanged and lifts that size to 12.97 L before rounding. If the
objective is better execution near the quote, compare measured depth
after each action. A 5% increase in real balances need not buy 5% more
depth near that quote.

**Alternative worth prototyping.** A purpose-built contract could accept
cash contributions into a separate buffer, quote limited bids for `L`,
resell acquired inventory, match compatible orders and stop accepting
trades at a committed height. Require exact reserve deltas, bounded fees,
real inventory limits, distinct payouts and a funded independent close.
It could pause bids on verified unresolved settlements or impose a maximum
spend per period. Neither mechanism detects unannounced losses. Publishing
a predictable future increase in a bid can transfer sponsor value to
earlier buyers. Avoid automatic repricing from the venue's own spot.

First compare an existing V2 position with constrained owner custody
against that simpler custom bid at identical cash, inventory, fee, credit
events and user limits. V2 is attractive for distribution and execution.
Choose a custom venue if guaranteed stop, direct fee funding, matching or
inventory controls justify the additional contract, quote, indexing,
settlement integration and testing. No venue design has been selected.

### 7.6 Creation, operation and close

1. **Commit before launch.** Fix the sponsor, pair, verified scripts,
   seed, fees, activation, expiry, withdrawal conditions and terminal
   beneficiary. Bind a unique authenticated position to this `L`.
   The Series request and V2 position request each require input zero
   for issuance. Use separate dependent transactions or a different
   design. Do not promise both mints in one transaction. Preserve the
   Series `2N + 1` supply and independent `A`. A position unit is a
   third identity, wholly separate from either and from any bond asset.
2. **Activate once.** A staged design could commit to immutable market
   terms and a unique activation right at genesis, then record the exact
   position after a verified mint. Reject a second binding or substitution.
   Before acceptance of public funds either complete activation or disclose
   the pending state and enforce a timeout and funded refund before any
   loan purchase. No undisclosed downgrade to modeled entry. Test this
   state machine before relying on it.
3. **Trade independently.** Avoid spending the lending guard on ordinary
   market swaps. Collect and batch fees without making borrower repayment,
   liquidation, slot recovery or redemption depend on market activity.
   Liquidity orders should not reserve the entire lending pool. Recheck
   trade eligibility and order expiry after reorganizations.
4. **Wind down.** End support for new market funding before maturity.
   Choose a last trading height, orderly withdrawal and a permissionless
   fallback with explicit execution funding. A V2 owner script can
   authorize extinguishment. It cannot force a transaction to occur or
   forbid independent public swaps on a still-live position by itself.
   An exact trading deadline requires a venue rule that checks it.
5. **Return inventory.** Burn all three V2 position units on extinguishment,
   collect pending balances and isolate rent and fees. Route the recovered
   `L` to an authorized redemption path once `h >= M` and all slots have
   cleared. Pay the sponsor only according to its committed rights. Support
   partial redemption by other holders while waiting. Locking any `L`
   indefinitely can prevent the all-unit terminal burn in §3.3. Avoid a
   circular requirement that the Series close before the position can exit.

### 7.7 What would justify the second product

Use Product 1 to learn which maturities attract capital, whether loans
use it, and how often ordinary matching leaves lenders unable to exit.
Measure per asset and maturity over the full life of a cohort.

| Evidence | Decision it informs |
|---|---|
| Fundraising take-up, idle cash, utilization, realized net yield and returns by entry height | Whether continuous Series is useful and how much late entrants earn |
| Protected order volume, waits and expiries, quotes before and after sweeps, conflicts, fees and sweep delays | Whether lenders pay for protection, how much value moves around unswept settlements and how often a competing spend breaks a chain |
| Actual requested exits, executable bids, unfilled size and overlap with buyers at compatible limits | How much residual liquidity is needed after matching |
| Price impact at observed trade sizes, depth near the quote and sponsor losses in impairment scenarios | Whether available cash can fund a useful range within the agreed loss budget |
| Primary fee base after routing, genuine swap income, execution cost, rent and unwind proceeds | Whether fee replenishment or committed subsidy can support the market |

Separate observed fills from quotes, cancelled orders and repeated retries.
Use opt-in or aggregate client telemetry for abandoned requests. Chain data
alone does not reveal unmet demand. Replay chronological orders against
ordinary trading, direct matching, a cash-only bid and a two-sided
position. Let users decline uneconomic routes. Account for changes in
volume when pricing changes. Count maker gains, lender proceeds and
producer fees independently. Include actual protected block availability.

Proceed only if a specific market shows recurring unmatched demand, a
sponsor accepts a quantified downside and the chosen design can unwind
without trapping claims. Set size, spread and budget targets from that
evidence. If existing bids and matching suffice, keep Product 1 as the
sole offering. No universal threshold or launch date is assumed.

### 7.8 Other possible extensions

These are future designs. They inherit the liquidity and timing constraints
of the underlying series.

1. **Rolling ladder.** An allocator holds shares across consecutive maturity
   dates. Allow for recovery after nominal maturity before promising the next
   rollover or cash withdrawal. Define who bears idle-time and valuation risk.
2. **Senior and junior tranches.** A wrapper can distribute actual proceeds
   through a senior-first waterfall. Define shortfall, residual ERG, dust
   and delayed liquidation treatment. A senior target is subject to available
   proceeds.
3. **Yield-priced secondary asks.** A dedicated `SeriesPoolAsk_Pricing`
   expression could reference a verified pool and price its shares on a
   curve to maturity. Existing whole-bond purchase logic cannot verify LP
   shares as ordinary bonds. Verify every proposed buyer and pricing path
   separately. The generic token transfer and native AMM fixture already
   work independently of such an expression.

---

## 8. Implementation and verification

### 8.1 Source map and reproducible pins

The base is `17b7079279b80eeabb406cee9d84b0f67c61a9b2`. The local implementation
commits are `d0e738521c9f19da96d094a29c5b77b85865ba83` for fundraising and
`adee7e8ed29e067d4296bd45f4293ddd5017a6ba` for continuous pools.
The two entry points, `SeriesPoolContracts.compile` and
`ContinuousSeriesPoolContracts.compile`, keep separate caches and registries.

| Artifact | Fundraising | Continuous |
|---|---|---|
| Mint | [EXP_SeriesPoolMint](../contracts/bonds/pools/EXP_SeriesPoolMint.ergo) | [EXP_ContinuousSeriesPoolMint](../contracts/bonds/pools/continuous/EXP_ContinuousSeriesPoolMint.ergo) |
| Guard | [EXP_SeriesPoolGuard](../contracts/bonds/pools/EXP_SeriesPoolGuard.ergo) | [EXP_ContinuousSeriesPoolGuard](../contracts/bonds/pools/continuous/EXP_ContinuousSeriesPoolGuard.ergo) |
| Liquidity expression | [EXP_Pool_DepositRedeem](../contracts/bonds/pools/EXP_Pool_DepositRedeem.ergo) | [EXP_ContinuousPool_DepositRedeem](../contracts/bonds/pools/continuous/EXP_ContinuousPool_DepositRedeem.ergo) |
| Tree registry | [series-pools](../src/main/resources/series-pools/contracts.tsv) | [continuous-series-pools](../src/main/resources/continuous-series-pools/contracts.tsv) |
| Generated hashes and sizes | [SeriesPoolReference](SERIES_POOLS_REFERENCE.md) | [ContinuousSeriesPoolReference](CONTINUOUS_SERIES_POOLS_REFERENCE.md) |

Shared sources are [FillPrimary](../contracts/bonds/pools/EXP_Pool_FillPrimary.ergo),
[BuySecondary](../contracts/bonds/pools/EXP_Pool_BuySecondary.ergo),
[SweepSlots](../contracts/bonds/pools/EXP_Pool_SweepSlots.ergo),
[Refresh](../contracts/bonds/pools/EXP_Pool_Refresh.ergo),
[PoolBondSlot](../contracts/bonds/pools/EXP_PoolBondSlot.ergo)
and [PoolIntent](../contracts/bonds/pools/EXP_PoolIntent.ergo).
The last two bind a specific guard at compilation. Load the matching generated
entry even if the template is shared across families. Each registry holds
eight compiled trees and nine operation entries, including a single common
refresh. The main ZC registry and CLI do not operate these pools.

Use the repository's [offline harness](../TESTING.md#experimental-series-pools).
Scala 2.12.18 and Appkit 6.0.0 compile ErgoTree v3 in the mock V6 context.
Run from the project root. Set `SIGMAFI_COST` to a new TSV path to collect
successful signing costs.

```text
sbt "Test / runMain org.lithosprotocol.sigmafi.specs.bonds.SeriesPoolReference --check"
sbt "Test / runMain org.lithosprotocol.sigmafi.specs.bonds.ContinuousSeriesPoolReference --check"
sbt "testOnly *SeriesPool*"
sbt "testOnly *ContinuousSeriesPool*"
sbt test
```

Both registry checks passed. At revision 5 the full run passed **663 tests
across 42 suites**, including **120 pool tests across 12 suites** for the
committed families. §8.6 gives the current total. The following counts come
from the revision 5 offline reports, including signing and compilation checks.

| Suite area | Fundraising | Continuous | Examples |
|---|---:|---:|---|
| Mint | 6 | 8 | Seed and terms, majority reserve, slot supply, cancellation, transfers, registry drift and family separation |
| Purchase | 12 | 12 | Fixed and mode-2 priced primary fills, secondary asks, maturity, sale proceeds, policy and one-unit kink boundaries |
| Liquidity | 16 | 18 | Direct and native batches, minimums, rounding, expiry, cutoff, reserve contributions, caps, mixed-family rejection and close |
| Slots | 16 | 16 | Real repayment, oracle liquidation, Extinguish distinction, mixed sweeps, auctions, final reopening and alternative ordering |
| Refresh | 6 | 6 | Age, value, successor preservation and isolation |
| Exchange | 2 | 2 | Buy, resell and redeem through a local native ERG/share pair |
| **Total** | **58** | **62** | Both ERG and SigUSD |

The [signed suites](../src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/)
include a two-loan fundraising chain where only the last sweep reopens entry,
and the alternative continuous histories in §4.3. The [AMM fixture](../src/test/resources/series-pools/ergodex-native.hex)
uses the ErgoDEX native pool tree from box
`730d34e5a5a74ad10dab2f5be7ec46968b5ad7643d7fecf297977955a3ab1690`
with synthetic reserves. A trader acquires shares, sells half back before
maturity and redeems the balance. Quotes one unit too favorable to the trader fail in
each direction. The pool rejects a redemption one block early.

### 8.2 Measured offline costs and sizes

Selected Appkit signing costs, with a harness signing limit of 1,000,000.
These describe the committed families. §8.6 covers the accrual pool and §6.8
the order. Twelve-deposit batches start from an all-cash pool.

| Transaction | Fundraising ERG | Fundraising SigUSD | Continuous ERG | Continuous SigUSD |
|---|---:|---:|---:|---:|
| Mint | 13,761 | 14,215 | 13,750 | 14,204 |
| Order fill, largest measured | 36,957 | 37,722 | 36,907 | 37,671 |
| Priced window order | 27,865 | 28,728 | 27,815 | 28,677 |
| Priced ask | 24,760 | 25,606 | 24,709 | 25,555 |
| 12 deposits | 52,719 | 54,397 | 51,941 | 53,609 |
| 12 redemptions and close | 51,645 | 53,559 | 51,644 | 53,558 |
| 12 ready slots | 45,408 | 47,297 | 45,376 | 47,265 |
| 6 direct repayments and 6 ready slots | 69,448 | 72,210 | 69,416 | 72,178 |
| 12 direct repayments | 99,461 | 103,095 | 99,429 | 103,063 |

Serialized box sizes in bytes with 30 collateral tokens at `Long.MaxValue`
each. The fixtures met the 4,096-byte box limit and the minimum-value check
at 360 nanoERG per byte. The two guard columns refer to whole pool boxes.

| Market | Fundraising guard | Continuous guard | Holding slot | Bond | Liquidated vault | Pulled slot |
|---|---:|---:|---:|---:|---:|---:|
| ERG | 1,061 | 1,042 | 1,780 | 2,988 | 1,710 | 2,919 |
| SigUSD | 1,121 | 1,102 | 1,806 | 3,048 | 1,710 | 2,945 |

A SigUSD recollateralization that appended the repayment token after purchase
produced a 3,081-byte bond and a 2,978-byte pulled slot. Recheck different
asset lists, metadata, scripts and transaction combinations.

### 8.3 Remaining work and acceptance criteria

**Product 1.** Items 1, 2 and 5 are done offline in §8.7 and §8.8. In item 3 the bounds
and early redemption are done. §8.7 shows how to choose a curve for average
pricing, and each creator picks their own. An ERG series ran live on earlier contracts (§8.7).
Left: a live run with loans on the current contracts, in ERG and SigUSD (§8.14), and item 4 on a node. No integrated market, hard recovery cap or
periodic cycle is needed for this release.

1. **Contracts.** Move the prototype into a full family with mint, secondary
   purchases and native intents. Extend pool R4 and slot R8 (§4.8), add the
   fixed-charge term (§4.9) and `H`. Cover `H - 1`, `H`, `K`, `M`, zero
   positions, one-unit rounding, reserve funding and secondary reserves that
   differ. Verify borrower refunds and conservation under §1.2.
2. **Accounting.** Check `G` and `Rsum` after every transition. A mixed
   sweep must remove each contribution once. Prove all ranges in the contract
   sources, including the §4.9 integral at its term limits. A secondary
   purchase accrues from its own price and height.
3. **Set the open values.** Choose the deposit cutoff and auction limits of
   §1.1, and recalibrate the curve for average pricing. Test early redemption
   on both sides of a sweep, with zero cash, the last share and a batcher
   that tries it on an ordinary redemption intent.
4. **Recovery under load.** Exercise a stale mempool snapshot, a held
   broadcast, an omitted ancestor, refusal, dropped candidate, timeout and
   reorg. Confirm that borrower settlements, maturity redemptions and refunds
   still progress. Record §7.7 evidence before selecting Product 2 terms.
5. **Pricing and settlement expressions.** Done offline in §8.8, ahead of the
   live test because it changed the contract hashes.

**Protected order.** This can follow the pool, since it needs no pool change.

1. **On a node.** Build a chain of checks, sweep and fill for a real block.
   Measure proof size and time against the full UTXO set. Validate the
   beacon, config and Holding from a real Lithos block, including one with
   no DEX settlement.
2. **Capacity.** Measure several orders and large portfolios together, and
   the share of a block they use. Set the fee from that measurement.
3. **Contention.** Race a chain against an ordinary deposit, purchase and
   refresh on the same pool. Confirm that a broken chain costs only a rebuild
   and that the orders fill at a later height.
4. **Review.** Check the §6.8 argument independently, especially linking to
   a joined sweep. Every rule that creates or moves a marker is part of it.

**Shared implementation and release checks**

1. **One price everywhere.** Compare direct, native and protected entry on
   the same pool state. All must give the same shares, apart from individual
   rounding, and the same `L`.
2. **Signed rejection cases.** Cover mismatched markers, foreign pools, wrong
   op or successor, duplicate owner payments, rounding and expiry on the
   final contracts. Verify that ordinary repayment, sweep, cancellation and
   redemption never need a Lithos witness.
3. **Client.** Implement the readers, planner, API, wallet and auction routing
   in §6. Test reorgs, missing ancestors, candidate dependencies and public
   broadcast separately. Stress the tracker and planner with 10,000 boxes,
   measuring memory, candidate latency, fairness and bounded resolver work.
4. **Independent review and live verification.** Verify on a node from request
   posting through deployment, subscriptions, both purchase paths, repayment,
   liquidation, sale, recovery, transfers and final close. Reproduce fees,
   size and cost limits under the intended network parameters. Review the
   trusted script pins and governance assumptions before any promotion to
   the ZC Standard.

**Product 2 only**

1. **Ceiling integration.** Decide the entitlement, overpayment handling
   and refund funding before mint. Exercise different secondary reserves,
   exact and excessive settlements, changes to collateral, mixed sweeps,
   box floors, unused fees, one-unit excess in either asset, overflow,
   multiple admissions and close. Verify that splitting or regrouping
   sweeps gives identical credits at fixed net receipts. Check every
   direct, batched, refreshed and producer-authorized transition.
2. **Market integration.** Test both seed shapes, binding, failed activation,
   distinct inventory and fee ownership, integer quotes in both currencies,
   crossing, conflicting orders, venue exhaustion, reserve top-ups and
   public versus protected execution. Prove the sponsor cannot spend pool
   assets through administration. Sign complete exits with pending fees,
   no active sponsor, an exhausted side and a final unswept bond. Verify
   that external shares and all three position units can be retired.

**Deferred investigation**

If cycle integration is revisited, test the last purchase height, the first and
last possible admission, a second batch at the same height, missed
rounds, long auctions, earlier order membership, cancellations and
queue capacity. Validate real parent proofs and same-block changes
on a node. Measure a complete admission before setting an inventory
limit. Confirm that a failed window cannot block recovery or maturity.

The experiments in §8.4 predate the accrual pool. §8.6 describes what the
prototypes established and §8.7 what the contracts do.

### 8.4 Recovery and cycle experiments

**Offline investigation for revision 3.** Temporary Appkit fixtures reused
[the shared pool harness](../src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/SeriesPoolSpecBase.scala)
and [settlement helpers](../src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/SeriesPoolSlotSpec.scala).
The temporary run passed 20 tests across three suites, including 14
inherited slot tests. This is separate from the 663 repository tests. Only the
first experiment ran the committed scripts through complete pool actions.
Signing establishes the tested predicates in the supplied context. It
does not demonstrate inclusion, prove an actual parent UTXO root or predict
an economically rational bid.

**Existing continuous pool.** Repeat the §4.3 flat-rate fixture at height
123676 with a normal repayment, repayment plus one displayed currency unit,
two auction sales at elapsed time zero (120% and 150% of face) and a 45%
sale at elapsed time 250. Use separate histories, an early liquidation
oracle and a funded buyer. Sign entry both before and after each sweep.
For all ten market/outcome combinations the ending cash agreed between
the two sequences. A sweep short by one raw lending unit failed to sign
in both sequences. §4.5 gives the ERG results. With 14 SigUSD starting
cash and a 2 SigUSD entry the token results were

| Outcome | Net SigUSD | Net ERG | Shares before sweep | Shares after sweep |
|---|---:|---:|---:|---:|
| Normal repayment | 7.00 | 0.008 | 1.91136555 | 1.90476190 |
| Repayment plus 1 SigUSD | 8.00 | 0.008 | 1.91136555 | 1.81818181 |
| 120% sale | 8.40 | 0.001 | 1.91136555 | 1.78571428 |
| 150% sale | 10.50 | 0.001 | 1.91136555 | 1.63265306 |
| 45% sale | 3.15 | 0.001 | 1.91136555 | 2.33236151 |

**Isolated ceiling predicates.** Compile a test guard with two recorded
limits from §4.5 and supply 20. Use 7.984 ERG cash or 8 SigUSD with 0.500
ERG box value. A deposit of 2 signed for 1.818347122 ERG-series shares
or 1.81818181 SigUSD-series shares. The latter required 46,818,182 nanoERG
of reserve funding. An extra share unit or one nanoERG short failed.
Pair a 45% recovery with each of the cap, cap plus one raw unit and 150%
of face. Use a separate 0.002 ERG per output and fixed beneficiary scripts.
The split signed in both markets. Swapped tags, underpaid outputs and
excess credit to the pool failed. These synthetic ready inputs used test
signers. The check omitted authenticated slot evolution and the proposed
claim contract. A separate integer model checked 15,375 positive, in-range
two-position deposit cases for both inequalities and exact rounding.

**Isolated live-position predicate.** Compile a height check for phase 29
with `h0 = 0`. Supply a synthetic guard and `n` holding slots followed by
`n` matching live bonds. Check the current pinned scripts, marker counts,
distinct bond asset IDs, asset amounts, `L`, face, maturity and sums of
face and price. At four positions the wrong height, an omitted input, a
repeated asset under different box IDs, an auction state, a vault script
and a mismatched bond each failed to sign in each market.

| Live positions | ERG cost | ERG tx bytes | SigUSD cost | SigUSD tx bytes |
|---:|---:|---:|---:|---:|
| 0 | 15,579 | 1,067 | 15,979 | 1,102 |
| 1 | 15,992 | 1,139 | 16,393 | 1,169 |
| 4 | 17,335 | 1,334 | 17,741 | 1,361 |
| 12 | 21,681 | 1,846 | 22,097 | 1,874 |
| 24 | 30,281 | 2,614 | 30,715 | 2,643 |
| 48 | 54,967 | 4,150 | 55,434 | 4,179 |

Each row includes one synthetic continuation and funding. Transaction bytes
include data input references. The fixtures did not include a deposit
batch, full phase guard, extra ceiling fields, order queue, AVL proof or
Lithos evidence. The pairwise uniqueness check grows quadratically.
Production limits require a complete transaction measurement.

### 8.5 Reproducing the economic scenarios

Open [the local worksheet](SERIES_POOL_ECONOMICS.html) in a browser.
Reset to 50 ERG cash, 6% width and 0.30% per trade. Move the width to
2% and 12% to reproduce the other depth rows. Set the fee to 3% to
compare higher execution costs. No node or market data is required.
The file contains the functions `book`, `sellQuote`, `path` and `roundTrip`.
The equations and assumptions in §7 stand alone if the file is unavailable.

For revision 4, a local arithmetic check ran every combination of the
49 cash settings, 20 widths and 61 fee settings, **59,780 combinations**.
It checked cash exhaustion, rejection beyond capacity, the average-price
boundary including full depletion, identical initial bids, shifted-product
conservation and nonnegative inventory. It also compared the informed
trader's solution against sample sizes in both directions and reconciled
the two profit benchmarks. These checks validate the numerical worksheet.
They do not measure trade demand, live fee income, block inclusion or
contract feasibility. Prior Appkit results in §8.1–8.4 concern different
code and tests.

### 8.6 Accrual and order prototypes

**Test code only, now superseded by §8.7.** The scripts are under
[test resources](../src/test/resources/series-pools/accrual/). They derive
the guard, slot, sweep and purchase from the committed continuous sources by
exact replacement, so a change there fails loudly.

| Part | Source | Signed tests |
|---|---|---|
| Accrual and face deposits | [DepositRedeem](../src/test/resources/series-pools/accrual/DepositRedeem.ergo) | [SeriesPoolAccrualSpec](../src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/SeriesPoolAccrualSpec.scala), 12 |
| Average-rate purchases | [average-yield](../src/test/resources/series-pools/accrual/average-yield.txt) | Same suite |
| Pricing simulation | None, arithmetic only | [SeriesPoolPricingSimulationSpec](../src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/SeriesPoolPricingSimulationSpec.scala), 4 |
| Protected order | [LithosOrder](../src/test/resources/series-pools/accrual/LithosOrder.ergo) | [SeriesPoolLithosOrderSpec](../src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/SeriesPoolLithosOrderSpec.scala), 17 |

All 33 pass, and the full repository run passed 696 tests in 45 suites. The
case that joins an ordinary deposit was added to the order suite after that
run, and only the order suite was run again.

| Highest signing cost in the accrual suite | ERG | SigUSD |
|---|---:|---:|
| Loan purchase at the average rate | 25,165 | 25,930 |
| Direct repayment sweep | 21,710 | 22,407 |
| Direct deposit at the accrual price | 19,207 | 19,896 |

The accrual price added about 20 cost units to a deposit over face.

**Order cases signed in both markets.** One fill with its own check. Three
chained checks over nine loans for two owners, then one fill. A check, a
sweep and a fill in one block. A check, an ordinary deposit and a fill. Recovery at the next height. An empty pool.
Producer mode, cancellation and expiry refund.

**Order cases rejected in both markets.** One share more or less, a wrong
tag, an underpaid owner, an extra unprotected deposit, a missed minimum and
an expired order. A missing, repeated or unsorted loan. Progress from the
previous height, or borrowed from a forged leader. A repaid loan, mismatched
bond, open auction or foreign marker. A check that alters its count, terms,
owner or value. A pool box absent from the previous block, or not linked to
the joined sweep. A sweep of a loan that settled in the same block. A stale
Holding, one from another transaction, and a producer who did not co-spend.

**What these tests do not show.** Proofs come from a real AVL+ prover over
about 200 boxes, and its digest replaces the root in a mocked header. The
size of a proof over the real UTXO set was not measured. Loans in the larger
portfolios are copies of one signed purchase under different asset IDs. The
chains were signed but never placed in a block. Mint, secondary purchases,
native intents, `H`, borrower refunds and the other new terms in §1.1 are not
in the prototype.

```text
sbt "testOnly *SeriesPoolAccrualSpec *SeriesPoolPricingSimulationSpec *SeriesPoolLithosOrderSpec"
```

### 8.7 Product 1 contracts

The [`ZC_Series_*` sources](../contracts/bonds/series/) are complete contracts,
separate from the `EXP_*` families and the prototypes. The
[guide](ZC_SERIES_POOLS.md) covers boxes, terms and commands. The
[reference](ZC_SERIES_POOLS_REFERENCE.md) lists every pinned tree. The largest
is 2,300 bytes.

**What was built as designed.** Accrual entry with five totals in R4 (§4.8).
Average-rate loans with a fixed charge (§4.9). `H` on both purchase paths. One
price for direct, resting and protected deposits. Early redemption as intent
action 2. Dedicated slot tokens and the `2N + 1` supply (§3.1).

**Differences from the design**

| Topic | Design | Contracts | Reason |
|---|---|---|---|
| Pricing height | Exact inclusion height | A deposit names a quote height, 0 to 8 blocks ahead. A loan runs from its slot's stamp, 0 to 8 blocks old | A node wallet signs at `h` and is mined at `h + 1` or later, so an exact price could not be mined. Eight blocks ahead cost an entrant 27,706 of 1,984,810,435 raw units in the ERG example |
| Protected order | Same price | Same price at the exact height | Its proof already ties it to one block, so a block's builder must assemble it, and only a Lithos one may (§8.11) |
| Counted reserve `r_i` | `bond.R9(0)` | The series' own reserve term, which is also the least a bought bond may carry | A seller picks the reserve in a bond it made. Counting all of it would let the seller raise every later entry price, then take the reserve back by liquidating |
| Pool terms | 23, plus the fixed charge | 27, adding the liquidation charge, the ERG target and the refill premium | §1.2 needs a disclosed charge, and a SigUSD pool must be able to replace its ERG |
| SigUSD loan costs | A fixed SigUSD charge | The ERG a loan uses up, at the oracle price plus the refill premium. The fixed charge is extra and zero by default | A charge fixed at mint falls short when ERG rises. With refills, that shortfall could be farmed |
| Debt after a default | Repayment plus the liquidation charge | Also the liquidation reserve that was spent. A purchase needs the collateral floor to cover all three | See consequence 6 |

**ERG refill.** Operation 5, `ZC_Series_RefillErg`, adds ERG to a SigUSD pool and
changes nothing else. Anyone may run it. It pays at most the ERG's oracle value
plus the premium, `paid × price × 10000 <= added × 100 × (10000 + premium)`,
where `price` is nanoERG per USD. A paid refill needs one oracle box within the
series' age limit, may not lift the ERG above the target, and stops when the
pool can lend no more. Each refill adds at least 0.01 ERG. One that takes
nothing is a gift, with no other condition. The premium leaves holders slightly
worse off on each refill, and the loan that used the ERG has already paid it.
SigUSD is taken as $1, as in the collateral policy. If it trades lower than
the premium covers, only gifts remain. A lagging oracle can cost holders that
lag on at most one target of ERG at a time.

**Choosing a curve.** A loan pays the average of the curve over what it uses.
A single loan of 900 from a fresh 1,000 ERG pool with `4:10:50`, an 80% kink and
21,600 blocks left paid 22.19 ERG of interest under the baseline rule and pays
6.25 under this one, before fees. Many small loans always paid close to the
average, so what changed is that a large loan no longer pays its last slice's
rate on everything.

| Lent | `4:10:50` at that point | `4:10:50` average | `4:16:60` average | Pool yield, `4:16:60` |
|---:|---:|---:|---:|---:|
| 50% | 7.75% | 5.88% | 7.75% | 3.88% |
| 80% | 10% | 7.00% | 10.00% | 8.00% |
| 90% | 30% | 8.44% | 11.89% | 10.70% |
| 95% | 40% | 9.84% | 13.55% | 12.87% |

Up to the kink, doubling the rise from `rBase` restores what a single loan paid
before: `4:16` averages what `4:10` reached. Above it no sensible curve restores
the old charge, nor should it.

**Borrower surplus.** After a default the series keeps at most the repayment,
the liquidation charge and the liquidation reserve that was spent. The excess goes to the borrower in one output
tagged with the slot's box ID, on whichever spend realizes it. That is the
pull for a lot already in the lending currency, and the auction sale otherwise. ERG
excess under one box minimum stays with the series. Since 24 December
2026 a bond's own rule already returns the excess over 105%, for any lender, so little is left for the slot to return. It
is the default settlement rule that enforces it, so a series on another rule
promises only what that rule does (§8.8).

**Values chosen during implementation.** The cutoff and auction
limits were confirmed on 23 December 2026. The rest are open to change. `K` is at least 30 blocks, the shortest
loan and a quarter of the series' life before `M`. The auction's expiry and
its fallback are each at most 21,600 blocks (2,160 together since 27 December 2026, §8.9). The three fees are 0.002 to 1 ERG
each, the liquidation reserve is 0.005 to 1 ERG (since 24 December 2026), and the liquidation charge is at most 50%. Client defaults are an 80%
kink, a 95% cap, a cutoff halfway to `M`, a 5% liquidation charge, a 1 ERG
target with a 2% refill premium, and an
auction that falls over 720 blocks, holds to 2,160 and then falls to nothing
over 5,040 (360, 1,080 and 360 since §8.12). The client has no default for rates, the collateral floor or the
auction's floor. It opens at 105% (§8.13).

**Consequences found while building**

1. **Splitting.** For 920 of a 1,000 pool, one, two and four loans cost
   96,585,723, 106,068,775 and 125,041,796 nanoERG in ERG, and 15, 21 and 35
   raw units in SigUSD.
2. **Auction opening.** If it is below what the collateral is worth, the first
   buyer takes the surplus meant for the borrower. Set it well above the
   collateral floor. **Updated 29 December 2026:** a bond now returns the
   surplus itself, so a lot is rarely worth over 105%. Open at 105% (§8.13).
3. **SigUSD series spend ERG for good.** Each loan locks about 0.067 ERG at the
   default terms, and about 0.016 of it never returns. The refill replaces it.
4. **Resting minimums.** The unit price jumps when a loan is repaid early or
   pays a liquidation charge. A tight minimum then goes unfilled, so the client
   allows 5% by default.
5. **Entry around a sweep.** The §4.8 limits remain. An entrant before an
   unswept loss overpays, and one before the sweep of an early repayment gains
   a little. The client refuses the first case unless told otherwise.
6. **Reserve drain, fixed.** Whoever liquidates a bond keeps its reserve. The
   collateral policy admits a bond that is already below its own ratio, so a
   borrower could take a small loan and liquidate it in the same block. With
   collateral at the floor, the recovery covered the repayment but not the
   reserve. A signed 0.1 ERG loan with a 0.05 ERG reserve and a 150% floor cost
   the series 0.044 ERG each time. The debt now includes the reserve, and both
   purchase paths require `debt × 10000 <= face × floor`. The same loan now
   leaves the series no worse off. A larger reserve therefore needs larger
   loans: `face >= reserve / (floor - 100% - charge)`.
   **Updated 24 December 2026.** The bond's own rule now returns the excess before the
   slot sees it, so the slot can no longer recover the reserve. The collateral policy
   closes the drain instead. It refuses a bond below its own ratio, and a reserve worth
   more than the rule's 5% charge: `face >= 20 × reserve`.

**Evidence.** The contract suites cover both markets, including counterfeit
supply, every mint bound, forged proofs and 30-token lots. A lot with 30
tokens is 2,928 bytes. The CLI suite runs both markets from mint to close,
also with each transaction landing three blocks late. The live plan's 63
transactions are signed in two different orders and return every token, for
miner fees alone. The full repository run passed 893 tests. A Lithos
check of 200 loans costs about 73,000 units and
15,500 bytes, and the fill after it about 24,000 units.

**Live run.** `sbt livetest-series` ran its ERG tracks on mainnet on 23 December
2026, from height 1,944,825 to 1,944,901. Two series went from mint to close and a
third request was cancelled. Every step passed except the first listing, which
was launched without the node's API key and did not touch a contract. The test
now stops before its first step when the node will not answer for its wallet.

**Slot token name.** In that run the slot token had no readable name. Posting a mint
request issues the token, so wallets take its EIP-4 fields from the request's R4
to R6, which held the creator's hash, the terms and the rules. The request now
keeps those three registers for the name:

| Request field | Value |
|---|---|
| R4, R5, R6 | The slot token's name, description and decimals |
| R7 `Coll[Byte]` | Creator script hash, then the policy, pricing and settlement hashes, 128 bytes |
| R8 `Coll[Long]` | Mint fee, initial ERG reserve, then the 27 to 35 terms |
| R9 `Coll[Coll[Byte]]` | The series unit's name, description and decimals |

Only the two `ZC_Series_PoolMint` trees changed for this. The new ones ran on a node
on 25 December 2026. No request in the old layout was open when they
changed.

**Storage-rent age.** From 1,051,200 blocks of age the node may let anyone spend a box without
running its script. On 24 December 2026 every owner check gained that age limit: the mint request, resting
intents and the protected order, whose producer check has it too. Both purchase paths require the issuing
order to be younger. This changes the guard, and so every series tree that pins it. The live run above used the
earlier trees.

**Re-audit, 24 December 2026.** After the new liquidation rules the series contracts were read again, with
every place that relies on another input's script. Four things changed:

- **Cash lots.** A SigUSD series used to auction every default, even one that left only SigUSD, because the
  settlement's box also holds 0.001 ERG. With an auction floor over 105% nobody would pay for that, and the
  final sweep waited for the fallback. The slot now treats SigUSD with at most 0.01 ERG beside it as cash.
  The settlement rule divides it at the pull, and the ERG goes to the series, less 0.001 ERG if the borrower
  has a refund. Nobody can send such a lot to auction before its vault is 21,600 blocks old, and then it is
  still only divided.
- **The lead order.** Protected orders filled together leave the liveness proof to a lead. An input at the
  storage-rent age is accepted without running its script, and its context variables remain. Anyone with a
  box that old could post a lead that proved nothing, and every order beside it would have filled without
  protection. A lead must now be under 1,051,200 blocks old.
- **The pool as a witness.** A resting intent, a slot's sweep and a protected order rely on the guard's
  script. They now require the pool to be under the same age. A refresh renews it.

- **Reserve of a bought bond.** It must now be at least the series' own term, as lend offers already require.
  Before, a borrower could sell a series a bond with no reserve, which nobody is paid to liquidate.
  The mint requires that term to be at least 0.005 ERG, so a series cannot set it to nothing.
  Both were decided on 24 December 2026.

The slot, intent, protected order, default settlement rule and secondary purchase changed, and with them the
guard and the mint. The other five operations kept their trees.

**Not shown.** A SigUSD series, a renewal, a filled protected order and a refresh have not run
on a node (§8.14). The Lithos IDs compiled into the
protected order come from a local export of the mainnet contracts and should
be checked against the release configuration before use.

```text
sbt "testOnly *specs.series.* *SeriesAppSpec *SeriesLivePlanSpec"
sbt livetest-series
```

### 8.8 Pricing and settlement rules

**Implemented. The default rules have run on a node, in ERG.** A series now chooses
three expressions at its mint: the collateral policy as before, a pricing rule
and a settlement rule. Their hashes never change afterwards, so a new rule
reaches the next series and never a live one.

| | Pricing rule | Settlement rule |
|---|---|---|
| Decides | The least repayment for a purchase | What a liquidated lot sells for, and the split with the borrower |
| Runs in | The pool guard, from var 8, beside the operation and the policy | The slot, from var 8, when a liquidated lot turns to cash |
| Default | `ZC_Series_CurvePricing`, the average-rate curve of §4.9 | `ZC_Series_AuctionSettlement`, the auction and refund of §8.7 |
| Still enforced by the contracts | Pool accounting, lending cap, the price and the loan's costs repaid, slot contents, collateral policy | Slot token, ids and terms carried. Only the lending currency left in the slot. One successor per slot |
| Worst a bad one can do | Lend at cost, or refuse every loan | Lose the liquidated lot, or hold it until the last resort |

With the default rules, prices and payouts are the ones §8.7 describes. The
existing suites check them against models written apart from the contracts.

**Layout**

| Box | Field | Content |
|---|---|---|
| Mint request | R7 | Creator script hash, then policy, pricing and settlement hashes, 128 bytes |
| Pool | R6 | Policy, slot tree, intent tree, pricing and settlement hashes, 160 bytes |
| Pool | R5 | The 27 terms, then up to 8 parameters that only the series' rules read |
| Slot | R7 | Series id, borrower script hash, settlement hash, 96 bytes |
| Slot | R8 | The 13 fields as before, the loan's costs, then the same parameters |

A purchase works out the loan's costs and fixes them in the slot. A pricing rule
reads the price, repayment and costs there, so it needs no oracle code of its
own. By convention a pricing rule counts its parameters from the front and a
settlement rule from the back, so the two do not collide.

**The open questions, answered**

1. **Hashes and parameters.** As in the table above. The 27 terms keep their
   mint bounds whichever rules a series runs. The mint checks nothing about the
   extra parameters, so a rule must treat a missing or absurd one as a refusal.
2. **Last resort.** The slot has one. Once the auction's expiry and fallback
   have both passed, anyone may buy the lot without the rule. They pay the
   currency it holds plus an extra, which falls from the opening price to nothing
   over 21,600 blocks. All of it goes to the series. A lot already in the lending
   currency normally settles at the pull. If its vault is over 21,600 blocks old
   it may enter the auction state instead, so a failing rule cannot hold it.
3. **Borrower's refund.** The settlement rule sets it, so §1.2 holds only for
   rules that keep it. The client knows the default and names it. It lends
   nothing from a series on any other.
4. **Size and cost.** The purchase operations shrank to at most 1,276 bytes (1,294 with the age limit of §8.7) and
   the slot to 1,521. The rules are at most 400 and 796 bytes. The largest
   purchase measured used 39,554 cost units and 8,368 bytes, the largest pull or
   single sale 34,014 units.

**Two more rules, to prove the interface.** They are experiments. The client
does not offer them, and they are not pinned.

- `EXP_Series_FlatRatePricing` charges one yield at any utilization, from one
  extra parameter.
- `EXP_Series_OracleSettlement` sells a lot of ERG and SigUSD at the oracle
  price less a discount, at any height. It takes a discount and an oldest oracle
  age. Any other token in the lot sends it to the last resort.

**Changed beside this.** Refreshing a slot at auction in an ERG series no longer
pays a bounty. Its ERG is proceeds that any rule may price by. Before, the slot
allowed the bounty when it did not cross the default auction's floor.

**What the client does**

- `create-series` always uses the default rules. `series <id>` names each of the
  three, and warns about any it does not know.
- It refuses to deposit in or lend from a series with an unknown rule.
- It still pulls and buys lots under an unknown settlement rule, by the last
  resort alone, so holders of such a series are not stuck.

**Limits**

1. A pull into the auction state is the only step with a clock. The time a rule
   has is `expiry + fallback`, at most 43,200 blocks. After that it competes with
   the last resort.
2. The last resort pays the borrower nothing. Under the default rule anyone can
   take the lot for nothing from the same height with the refund paid, so
   skipping it costs the extra until that reaches zero. An opening price of
   zero removes this protection.
3. A lot is sold whole and once. A rule cannot sell it in parts.
4. A rule may ask for a signature, which would make a managed series. Nobody has
   reviewed that use.

**What stays fixed.** Deposits, redemptions, sweeps, refill and refresh. A bad
expression there could take the whole pool. Entry prices use only what was paid,
what is due and the blocks left (§4.8), so they work with any pricing rule. A
sweep removes a loan's recorded amounts whatever it recovered, so a settlement
rule cannot upset the pool's totals.

**Evidence.** `SeriesRulesSpec` signs a loan from genesis to sweep on the second
rule of each kind, in both markets. It also runs rules that allow everything,
refuse everything, are missing, or belong to another series. It covers both
purchase paths, two slots in one transaction, and each block at which the last
resort opens and ends. `SeriesAppSpec` covers the client's refusals and its use of
the last resort. The protected order, the live plan and the pins pass on the new
layout.

**Next.** Repeat the live test on the current contracts, with `--sigusd` (§8.14). It exercises
the default rules only. The experimental rules need their own review before
anyone uses them.

### 8.9 Renewal, early closing and shorter auctions

**Implemented on 27 December 2026.** Closing early has run live since. A renewal is tested offline only. This section replaces what §8.7 and §8.8 say about the
number of terms and the auction limits. [The guide](ZC_SERIES_POOLS.md#series-that-renew) has the rules for clients.

| Item | Now |
|---|---|
| Terms | 30. The new ones are 27 cycle length, 28 withdrawal window and 29 window end |
| Parameters of a series' own rules | From R5(30), still at most 8, so 38 values in all. In the mint request's R8, 32 to 40 |
| Slot R8 | Same layout. Its parameters are now copied from R5(30) on |
| Pool guard | A seventh operation, `ZC_Series_Renew`. R5 may change in that one alone |
| Auction and fallback | At most 2,160 blocks together. Client defaults 360 to fall, a hold of 720 (none before §8.12), 360 to nothing |
| Slot's last resort, and a cash lot's wait for the auction state | 2,160 blocks each |
| Terminal redemption | Also before `M`, when it is direct, burns every unit and no loan is out |

**Trees.** 16 series trees changed and two are new. `SweepSlots`, `Refresh`, `RefillErg`, `CurvePricing` and
`AuctionSettlement` kept theirs, and so did every ZC Standard tree.

**Window end.** The transaction's builder names it, from `W` to `W + 8` blocks after the block that includes it. Requiring
exactly `W` would refuse any transaction mined later than the height it was signed for.

**Vault stamps.** A cash lot may enter the auction state once its vault is 2,160 blocks old. Whoever settles the bond sets that
stamp, and it may be as old as the bond. So this wait does not bind for a loan older than that, as was already true
of 21,600 blocks for a loan of 30 days. The default rule divides such a lot at any height, so only time is lost. The client's
batcher takes the extra step.

### 8.10 Lend offers that buy units

**Implemented on 27 December 2026, tested offline only.** Units sell to lend offers through ordinary asks, from the deposit cutoff to
maturity. [The guide](ZC_SERIES_POOLS.md#selling-units-to-lend-offers) has the transaction and its limits.

| Item | Now |
|---|---|
| `ZC_Series_UnitClaim` | New expression in ERG and SigUSD, which a lend offer names in R6. It proves what all units repay |
| `ZC_Standard_LendOffer` | R6 is the policy's hash and the unit rule's, 64 bytes. The rest of the purchase is as for shares |
| Series and other ZC trees | Unchanged. No pool, slot or bond knows of the rule |
| Pools it accepts | Limited since §8.12 |

**Every slot is shown.** The first design let a loan be left out without a word, since that only lowers the price. That is unsafe: a data
input may have been spent earlier in the same block. A loan repaid and swept in that block still reads as live while its cash is already in the
pool, and could stand in for a bad loan nobody mentions. So all slots must be shown, and their count, repayments, prices and slopes must match the
pool's. Loans whose totals are equal can still be exchanged. That gap is accepted for now.

**Cost.** 123,868 units and 20,191 bytes with 200 loans, about 12% of the per-transaction limit. A proof spread over several transactions is not needed.

### 8.11 The protected order is Lithos only

**Decided on 27 December 2026.** The order used to carry a mode: any block, or a Lithos producer's block only. It now always asks for the
producer. Centralized pools and other block builders can write orders of their own: a pool takes any direct deposit, so theirs need nothing from ours.

| Item | Now |
|---|---|
| R6 | Minimum shares, fill fee, refund fee, expiry height. The mode is gone |
| Fill | Always reads the block's beacon, emission config and Holding (vars 4 to 6), and needs an input at the producer's script |
| Check a loan, join a sweep | As before, by anyone. Neither pays anything or moves the deposit |
| Cancel, refund | As before |
| CLI | `deposit-series --protected`. `--lithos-only` is gone |

Only the two `ZC_Series_LithosOrder` trees changed. Nothing pins them.

### 8.12 Which pools a lend offer buys units from

**Implemented on 27 December 2026, tested offline only,** after two internal audits. A pool lends on after its units are sold, on terms its creator
chose, and the mint accepts terms that give a loan's collateral away. The first `UnitClaim` did not look at them. One person could
sell units to offers, borrow the pool empty, default, and buy the collateral back for nothing.

| Pool term | `UnitClaim` asks for |
|---|---|
| 4 reserve, 5 collateral floor, 8 oracle age | At least the offer's own |
| 8 oracle age | Also at most 720 blocks: it is the oldest price the pool lends on |
| 16 opening, 17 floor | At least 105% and 80% of the repayment |
| 18 fall, 20 fallback | At least 360 blocks each |
| 19 less 18, the hold | At least 720 blocks |
| 2 plus 27, the maturity after the next | Within the offer's longest term. For a pool that ends, term 27 is 0 |

In an ERG pool that renews, the claim leaves out the sweep fee, which whoever opens the withdrawal window may keep.

**What remains.** After the fallback a lot is free to anyone, so the limits give rival buyers about two days and rely on there being one. A renewal
started so late that it skips a cycle can pass the last limit. In SigUSD, up to about 5.5% of a claim can come back as ERG at
the worst terms, with every loan repaid.

**Trees.** Only `UnitClaim` moved. The mint is unchanged: a depositor can read a pool's terms, and a resting offer cannot.

### 8.13 Queued deposits and the auction's opening

**Agreed on 29 December 2026.** No contract changes. SigmaFi.app, the CLI and the Lithos Client have the deposit rules. The site and the
CLI open auctions at 105% by default. The Lithos Client creates no pools.

**Names.** Units are named `ZC Pool Series #3FA2C1` (since 30 December 2026, with a colon for a day before), after the start of the slot token's id. The unit's own id cannot be used:
it is the hash of the mint request, whose R9 holds the name. [Names](ZC_STANDARD_OFFCHAIN.md#names) has the rule.

**Queued deposits.** An unswept loss still counts in full (§4.8), and any batcher may fill a `PoolIntent`. One who holds units can fill deposits
before the sweep, so that the entrant pays part of the loss. The intent's minimum does not help, since the price it is checked against looks normal.
For example, in a pool counted at 1,000 with a hidden loss of 100, a deposit of 500 is worth about 467 after the sweep.

| Rule for clients | Value |
|---|---|
| Post no deposit, direct or queued, while a loan has ended at a loss or cannot be read | Always on the site. The CLI and the Lithos Client allow it on request (`--allow-unswept`, `allowUnswept`) |
| Expiry of a queued deposit | 30 blocks by default, 60 at most, and never past `K` |

This narrows the window and does not close it. Only the protected order (§6.7) proves that no loan has ended. A direct deposit is bound to 8 blocks
by its quote height. Redemptions are not affected: action 1 waits for the last sweep, and action 2 names its owner's price.

**Opening price.** 105% of the repayment suits the default rules. An early split gives the series at most 105% at the oracle's price, and at maturity
the bond's own auction has offered the collateral down to 105% already. A higher opening mostly adds time. The cost falls on the borrower: if nobody
watched the bond's auction, the first buyer of a lot worth more keeps the difference. 105% is also the least `UnitClaim` accepts (§8.12).

**Length.** Unchanged. The hold gives rival buyers a day. After an early liquidation the series' auction is the only one there is.

### 8.14 What has run live, and what the client built

**State on 31 December 2026,** read from a mainnet node at height 1,950,304 and its mempool. The contracts last changed that day, so only what ran since counts here.

| On the current contracts | State |
|---|---|
| Opening a pool | Two ERG pools, both opened by a test build of Lithos Client 1.1.2 |
| Resting deposits | Two, filled by the client |
| Lending | Three loans, each to an ERG order, sent by the client |
| Repayment and sweep | Two loans |
| A default | One. The client started the sale, a purchase of part of the collateral ended it, the borrower got the rest back, and the client pulled and swept the loan |
| Closing | Both pools, by the holder of every unit |
| Direct deposits, resting redemptions, bonds bought from an ask, a series' own auction | Not yet. Each ran in December on earlier versions |
| Renewal, refills, units sold to a lend offer | Never run, on any version |
| Anything in SigUSD | Never run, on any version |

`sbt "livetest-series --sigusd"` covers all but renewal, which `--renew` adds. A protected fill, a refresh and an early oracle liquidation stay offline only.

**The Lithos Client.** Version 1.1.2 reads, checks and works these pools: mints, loans, pulls, sweeps, lots, resting orders, renewals, refills, refreshes and refunds. Where it
differs from §6:

| §6 proposed | Built |
|---|---|
| Readers for both `EXP_*` families | `ZC_Series_*` only |
| Offers and pools ranked together | Lend offers choose first. A pool takes the source paying most over its own minimum |
| Routes under `/sigmafi/zc/pools`, with pool creation | `/sigmafi/zc/series`. No creation |
| `poolsEnabled`, `maxPoolFillsPerPass` and others | `seriesEnabled`, `maxSeriesTxsPerPass` (10), `maxSeriesTracked` (50) |
| A lot bought on the arb stake | One transaction pays for the lot with what it sells for. The stake is only for lots that need more |
| Protected orders filled | Only refunded, once expired |

### 8.15 New rules for unpaid loans

**Built on 30 December 2026.** They replace what §8.7, §8.8, §8.12 and §8.13 say about liquidation, auctions, the borrower's surplus and the auction's terms. The reason is in [SigmaBonds.MD](../SigmaBonds.MD#new-rules-for-unpaid-loans-2026-12-30).

- **The loan's own sale comes first,** the same for every lender: the bond's vault sells the collateral in parts until 110% of the repayment is raised, and the borrower gets the rest.
- **A pool sells only what nobody bought at 110%,** and keeps all of it. The default settlement rule returns nothing to the borrower. The interface still allows a rule that does.
- **In parts:** a lot can stay on sale after a purchase. The slot writes what is left (R4, in billionths) and the currency held at the pull (R5), each as 8 bytes. The rule checks each new count.
- **Price:** what is missing to the opening, halving every term 18 blocks to its share of the floor, held until term 19, then to nothing over term 20.
- **Limits at the mint:** terms 19 and 20 together at most 180 blocks. A cycle keeps 180 for the loan's own sale instead of 1,440, so the shortest one falls from 22 days to 15 at a window of 2,160.
- **Offers buy units** only from pools that open at exactly 110%, take 60 blocks to halve, hold 80% for 90 blocks and take 90 more to reach nothing.
- **The longest a default can hold a pool's money** is 332 blocks, 11.1 hours, if someone sends each step.
- **Term 24,** the liquidation charge, no longer decides what a pool keeps. It is part of the least collateral a loan must have.

The CLI, SigmaFi.app and the Lithos Client follow these rules.
