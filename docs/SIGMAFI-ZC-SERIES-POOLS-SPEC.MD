# SigmaFi V2 (ZC Standard) — Fixed-Maturity Bond Series Pools Specification

**Revision 2 · 20 December 2026 · Experimental contracts, signed offline**

This revision updates the 19 December 2026 draft against `Sigma-Finance-V2` on
`series-pools`, based on `master` at `17b7079`. The two pool families are implemented
locally. The client integration, optional protected orders and Lithos settlement
rules below are proposals. No deployment, live market or audit is claimed.
Repository links resolve from the `docs` directory of that branch.

| Scope | Status | Reference |
|---|---|---|
| Fundraising with cash-only reopening | Implemented in `d0e7385` | [Guide](SERIES_POOLS.md) · [Pins](SERIES_POOLS_REFERENCE.md) |
| Continuous deposits | Restored separately in `adee7e8` | [Guide](CONTINUOUS_SERIES_POOLS.md) · [Pins](CONTINUOUS_SERIES_POOLS_REFERENCE.md) |
| ZC Standard | Existing contracts, expressions and `zcs1` conventions retained | [Standard](../SigmaBonds.MD) · [Compiled reference](ZC_STANDARD_REFERENCE.md) |
| Client batching and auction routing | Proposed integration with `Lithos-Client` at `dc3961771` | §6.1–6.6 |
| Optional protected deposits and Lithos block proofs | Design only, no compiled contract or measured premium | §6.7–6.10 |

**Reading guide.** [Choose an entry policy](#1-what-the-pool-offers) ·
[Lifecycle](#2-system-topology-and-lifecycle) · [Contracts](#3-contract-specification) ·
[Pricing](#4-utilization-rates-and-deposit-pricing) · [Limits](#5-guarantees-and-limits) ·
[Client and Lithos proposals](#6-proposed-lithos-client-integration) ·
[Protected orders](#67-optional-protected-deposit-orders) · [Evidence](#8-implementation-and-verification)

---

## 1. What the pool offers

A series pool combines capital from many lenders in one currency, ERG or SigUSD.
It lends against one collateral policy at one maturity `M`. It can fill standard
borrow orders and buy whole bonds from sellers. Each lender receives transferable
shares in the same pool. The lender takes a proportional interest in the final
proceeds, including any losses. The purchase rate is a threshold for each loan.
Idle cash earns no interest.

### Choosing between the two implemented families

| Decision | Fundraising with cash-only reopening | Continuous series |
|---|---|---|
| First loan or secondary purchase | At the first lending height `H` | From genesis |
| While loans remain outstanding | Deposits wait | Deposits may execute before cutoff |
| When a loan settles elsewhere | Deposits wait for the last sweep | Unswept face still enters the price |
| Deposit valuation | Realized cash per outstanding share | Cash plus discounted unswept face per share |
| SigUSD execution reserve | Each entrant funds a proportional share above the box floor | Top-ups voluntary, reserve excluded from the quote |
| Useful when | Lenders want a funding window and an entry price based on settled cash | A creator wants to deploy the seed immediately and admit later lenders |
| Main limitation | One remaining position can close entry through the cutoff | Settlement timing and model error can transfer value between cohorts |

Both contracts allow redemption only at or after maturity once every slot has
been swept. A pending deposit gives no reservation of price, capacity or priority.
A creator selects the family at issuance. Its terms and scripts stay fixed. A
deposit order can impose stricter conditions on its own execution. It cannot
advance the opening height or loosen the pool's rules.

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

**Continuous series.** Evaluate the same rate curve using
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
size. A shared maturity makes the discount calculation simple. It supplies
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
last sweep. §6.7 describes an optional order for a narrower guarantee.

### 4.4 Operating costs and SigUSD reserves

For a SigUSD pool let `V = pool.value - m` be the ERG balance available
above the floor. In the fundraising family, a direct deposit must add at
least `ceil(V × s / S)` nanoERG. A native batch must add at least the sum
of `ceil(V × shares_i / S)` computed separately for each owner. The
intent's ERG above the fee and delivery floor caps that owner's contribution.
Reject an insufficient budget and return the unused balance to the owner.
This preserves the pre-deposit ERG backing per share.

For continuous pools the balance cannot decrease during deposit. An outside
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

---

## 5. Guarantees and limits

| Concern | Enforced behavior and remaining responsibility |
|---|---|
| Counterfeit pool or slot | Verify mint provenance and the guard's majority of `L`. A genuine `A` is required even after a slot no longer holds a bond. A copied R7 or tree proves nothing by itself. |
| Extinguish | Both claim paths pin the two-unit vault and require a three-unit burn. The ordinary borrower Extinguish path supplies no vault. |
| Reuse of an output or mixed pools | One input at the given guard script, exact script routing, matching pool ID and marker, indexed non-sweep successors and tagged per-intent payments. Validate every leg before signing a composite transaction. |
| Early bank run | No redemption before maturity and complete recovery. Secondary exits rely on liquidity and do not remove pool cash. |
| First deposit and rounding | The seed and cap constrain initial supply. Require positive allocations. Individual floors, the SigUSD ceilings and terminal residue are specified in §3–4. |
| Stale or impaired claims | The continuous model can misprice unswept claims in either direction. A live bond can already be undercollateralized. A position count alone says nothing about credit quality. |
| Auction liveness | The final fallback permits disposal of worthless dust. Someone must still pull, buy or clear, and sweep. Even one unprocessed slot can delay redemption. |
| Storage rent and register shape | The pool has no R7. Slots use R4–R9. Refresh incentives have height, preservation and value bounds. Operators still need to monitor age and fees. |
| Box and transaction limits | The collateral cap applies at purchase. Metadata stripping reduces the pulled box size. Recollateralization can change the asset list. Measure complete serialized boxes, output values, transaction bytes and execution cost. |
| Disclosure and confirmation | Resolve creator, owner and policy scripts, verify confirmed origins and account for reorgs. A UI label or cached quote confers no on-chain authority. |
| Lost shares or locked liquidity | Shares removed from circulation outside the pool remain counted in `S`. Terminal burn requires every unit, though other holders can still redeem partially. |

---

## 6. Proposed Lithos Client integration

**Design only.** The pool scripts in §3 do not depend on Lithos. A wallet
or an independent batcher can submit their ordinary transactions. This
section describes work for `Lithos-Client`, based on its existing ZC and
LithosDex V2 paths at `dc3961771`. The cited modules exist, while the pool
extensions, configuration and endpoints below are proposed.

### 6.1 Module-by-module integration map

Use `app/transactions/batching/sigmafi/zc/` for ZC execution and the
existing candidate and arbitrage stages for producer-specific dependencies.

| Layer | Client files | Proposed work |
|---|---|---|
| Pins | `lithos-lib/src/main/resources/sigmafi/zc/`, `ZcContracts.scala`, `ZcContractsSpec.scala` | Import both experimental registries separately. Check per-market tree and expression hashes. Distinguish `ZcKind` and `ZcExpression` by family even when template hashes match. |
| Readers | `ZcBoxes.scala` | Parse mint, pool, slot and intent defensively. Check types, sizes, bounds, pins, marker ID and schedule before indexing. Reject truncated or ambiguous states. |
| Tracking | `ZcBook.scala`, `ZcTracker.scala`, `ZcFeed.scala` | Index by `L`, slot by pool and bond asset, intent by pool. Maintain parent-anchored confirmed state, candidate changes and a separate `CompleteMempool` overlay. Roll back all three on a branch change. |
| Resolution | `ZcResolver.scala`, `ZcBatchPlanner.warmCaches` | Resolve verified request origins, collateral policies and variable-64 disclosures in the background. Bound positive and negative caches, invalidate on a reorg. |
| Price and rules | `ZcPricing.scala`, `ZcRules.scala` | Port the exact kink, purchase limits, window choice, subscription floors, reserve ceilings, auction targets and maturity checks. Expose a refusal reason per path. |
| Matching | `ZcMatcher.scala`, `ZcPrecomputedMatches`, `ZcBatcher.cachedMatches` | Let verified pools compete with offers. Simulate successive signed outputs and invalidate stale matches. |
| Transactions | `ZcBatchTransactions.scala`, `ZcSizing.scala` | Build mint, primary, secondary, pull, direct and mixed sweep, deposit, redemption, refund and both refresh paths. Check actual serialized bytes, costs and minimum value at each output. |
| Scheduling | `ZcBatchPlanner.scala`, `ZcBatcher.scala` | Order spends per pool, declare every dependency, isolate invalid pieces, and stop dependent chains after refusal. |
| Liquidations | `ZcCollateralPricing.scala`, `ZcCollateralArb.scala`, `ZcMempoolArb.scala`, `ArbStage` | Add a slot target using §3.4. Treat the carried marker and protected currency separately from saleable collateral. |
| Accounting | `BatchingStatistics.scala` | Attribute execution fees to SigmaFi and realized auction trading profit to arbitrage, counting each once. |
| API and wallet | `ZcReads.scala`, `ZcWrites.scala`, `ZcJson.scala`, `ZcDrafts.scala`, `ZcUserTransactions.scala` | Expose pool discovery, creation, deposit and redemption. Show family, dates, idle cash, unswept claims, auction exposure, execution reserve, quote, fees, minimum, expiry and proof cutoff. |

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
policy for ordinary transactions. The snapshot rule in §6.8 is stricter.

| Stage | Proposed action | Pool effect |
|---:|---|---|
| 0 | Include available repayments, eligible liquidations and independent packed refunds or refreshes. | A bond can become a vault without spending the pool. |
| 1 | Pull vaults as needed, retaining the direct repayment route where possible. Sell eligible auction lots when a buyer exists. | Holding can become ready or auction. Sale can make it ready. No R4 change yet. |
| 2 | Sweep up to 12 direct repayments and ready slots per spend, chaining additional sweeps when affordable. | Credit actual cash, return markers, update counters. |
| 3 | Quote eligible deposits on that successor. Defer ordinary continuous entries under the proposed policy when recovery is unresolved. | Issue shares and add cash. The fundraising guard requires a complete sweep. |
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
| Quotes | Compute the exact batch allocation at the target height. | For the existing three-block quote policy, recompute every candidate height. A native continuous batch may need height-specific rebuilding. |
| Protected execution | Obtain the correct parent proof and any same-height witness before signing. | A public relay cannot promise a future Lithos block or a future parent root. Relay the order and let an eligible builder construct the spend. |

A minimum share check alone does not make one fixed transaction valid
throughout a height window. Native continuous allocations must equal the
individual floors at inclusion. If those floors vary, the signed outputs
can be wrong even when every quote clears the owner's minimum.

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
starting points for load tests. A tracking or proof cap can make a protected
quote unavailable. It must never authorize a partial portfolio proof.

| Bound | Value | Scope |
|---|---:|---|
| `MaxSweepSlotsPerTx` | 12 | Contract limit, ready and direct combined |
| `MaxIntentsPerTx` | 12 | Contract limit for native intents |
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
quote and successor. Never bisect a required proof into incomplete coverage.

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

### 6.7 Optional protected deposit orders

**Proposal only.** Keep the ordinary continuous pool, existing
low-fee intent and fungible share `L`. Add a separate, batchable protected
deposit order. The user chooses a condition when committing funds. The
premium pays for a demonstrable execution service. A larger fee on today's
`PoolIntent` by itself buys no additional guarantee.

| User choice | When a deposit can fill | What the order adds |
|---|---|---|
| Standard | Whenever the selected pool and ordinary intent allow it | Current minimum shares, owner delivery and expiry. No extra witness fee. |
| Cash only | The pool input has `R4 = (0,0,0)`, positive cash and an open cutoff | A continuous subscriber can wait for the same realized-price condition as a fundraising subscriber. No portfolio scan is needed. |
| Verified portfolio | All remaining positions pass the complete prior-block check in §6.8 | Refuse stale settled claims at the agreed snapshot. Live loans may remain outstanding. |
| Lithos execution | An eligible protected condition passes and a Lithos witness is present | Add the block or producer requirement from §6.9. This is a separate choice from portfolio completeness. |

The existing fundraising pool already enforces cash-only pricing for every
subscription. Use its ordinary intent for that service. Paying a premium cannot
allow a live-loan deposit there. A continuous pool could support both ordinary
and protected subscribers without creating another LP token or dividing its
secondary liquidity. A cash-only order on a continuous pool cannot reserve a
fundraising interval or prevent a different buyer from spending the pool first.

#### How a separate order could use the existing contracts

The mint fixes a single native intent hash in pool R6. Op 2 counts inputs at
**that exact hash**. An additional script cannot register as a second native
intent. When the native intent count is zero, the guard exposes the direct
deposit path. A new order could co-spend that path and enforce its own
requirements atomically. There is no need to release an ordinary, weaker
intent between posting and execution.

```text
Inputs    current authenticated PoolBox + protected orders for the same L
          + optional fee funding or authenticated producer input
Data      proof boxes and any required Lithos witnesses
Outputs   one successor PoolBox + one tagged LP payment per order
          + authorized service payment, network fee and bounded change
```

Keep protected orders and native intents in separate transactions. Its order script must
enforce the following requirements independently of the existing intent code.

1. **Commit to terms.** Bind owner, network and market, verified `L`, allowed
   family and script pins, net principal, minimum raw shares, exclusive expiry,
   protection mode, any producer requirement, execution and refund fee limits
   and maximum reserve contribution. Do not rely on a batcher-selected mode.
2. **Bind the spend.** Require exactly one matching majority-reserve guard,
   its real op 2 deposit and its actual successor. Pin the expression and
   link the chosen successor index to the guard input's context. Check increasing
   lending cash, decreasing share reserve, preserved terms and counters, and
   no native intents or unrelated pool operations. Selling existing LP tokens
   from a wallet cannot satisfy a protected deposit.
3. **Verify once per compatible group.** A deterministic coordinator, for
   example the first input of the protected script, checks the complete batch
   and proof once. Every participant must bind to that coordinator's actual
   execution branch, the same pool, terms and proof mode. Reject inconsistent
   indices, cancellation or refund branches in the execution group and
   unaccounted orders. This coordination mechanism requires signed tests.
4. **Account for every unit.** Sum only authorized principal. Require the exact
   corresponding pool cash increase, agreed ERG contribution and reserve
   release. Check owner script, unique order-ID tag, token ID, exact allocation,
   `minOut` and ERG refund for every output. Recompute using one pre-deposit
   supply and one post-batch rate. No fees may come out of the promised net
   deposit or the pool's existing balance.
5. **Protect cancellation and expiry.** Permit owner cancellation and permissionless tagged
   expiry refunds with a separately capped refund cost. A failed proof, missed
   cutoff or unprofitable batch leaves the order unfilled. Never silently
   downgrade to ordinary execution or pay the proof premium on expiry.

**Rounding matters.** A continuous direct deposit permits the sum of the
individual floors because it is at most the aggregate maximum. Require exactly
that sum in the proposed order. A fundraising direct deposit requires the
aggregate floor. With `S = 5`, `C = 3` and two contributions of one raw unit,
the aggregate floor is 3 and the two separate floors total 2. Native fundraising
intents already handle their own separate floors. Use that native route, or
specify a deterministic residual distribution in a new adapter, for example
largest fractional remainder with order ID as the tie-break. Allocate every
released share, and charge reserve ceilings using the actual allocations.
A batcher must never keep the difference.
For a continuous SigUSD order the owner could opt into a separately capped
proportional ERG contribution, but ordinary deposits into the same pool
would remain free to omit it.

**Fee example, illustrative only.** Suppose each of four depositors authorizes
0.002 ERG base execution plus at most 0.001 ERG extra. If a shared proof is
quoted at 0.003 ERG for the batch, equal division adds 0.00075 ERG per order.
Each pays 0.00275 ERG and receives 0.00025 ERG of unused premium back. If the
batch shrinks to two orders, the same quote exceeds their combined caps.
Wait, requote within the caps or obtain an explicit sponsor. Bind the actual
fee formula or quoted amount to the order, distribute any integer remainder
deterministically, and cap total fee outputs. Show the wallet posting fee,
execution fee, premium, refundable delivery value and reserve funding separately.
No measurement yet establishes that a small premium covers the work.

### 6.8 A complete portfolio check at a defined cutoff

For a deposit in block `h`, use the state at the end of `h - 1`. The proposed
witness uses the same `CONTEXT.LastBlockUtxoRootHash.getMany` technique as
the venue initialization in `LD2_SettlementLogic.ergo`. SigmaFi would supply
its own proof over its own positions. An LD2 venue digest contains no such
inventory.

1. Verify membership of the **exact pool input** under the parent root.
   Read its authenticated slot ID `A` and count `n`. Check that the pool
   holds `Long.MaxValue - n` markers. For zero positions use the cheaper
   positive-cash check if allowed by the signed mode.
2. Require exactly `n` distinct parent-state holding slots for this `L`.
   Check their IDs, script pin, R7, R8, R9, one genuine `A` per slot and
   one distinct underlying bond unit per slot. Reject repeated IDs or data
   indices. Reconcile the sums of recorded face and price with `F` and `P`.
3. For every slot require the corresponding parent-state live bond under
   the correct market pin with the same asset ID, exactly two units, matching
   face and maturity. Use the current bond version so a valid refresh or
   recollateralization can be recognized. A settlement vault fails this test
   even when the holding slot has yet to be pulled.
4. Bind every witnessed box ID to the actual input or data input and require
   successful membership for the complete set under one root. Reject missing,
   duplicate, wrong-pool or wrong-height evidence. Do not trust the tracker
   to declare that a subset is complete.
5. If an order also requires collateral health, specify a separate oracle,
   age, policy and threshold check for every live position. Mere existence
   of a bond cannot establish its resale value or rule out liquidation.

**Why the count helps.** The pool keeps all except `n` markers. Producing
`n` distinct boxes at one snapshot, each with one such marker, accounts
for every marker outside the guard. Every one of those slots must then
match a live bond. Omitting a ready slot, open auction or already repaid
position cannot be remedied by presenting the same healthy bond twice.

**Timing example.** At the end of block 100 a pool has three slots. Two
bonds are live and the third has a repayment vault. A verified entry in
block 101 fails even if the third slot still says holding. Sweep it in 101.
Block 102 can verify the resulting pool and the other two bonds against the
root of 101. The pool input created by the sweep cannot itself have been
present at the end of 100. A simpler cash-only order can spend a same-block
final sweep successor because it needs no parent membership proof.

A settlement in the deposit block lies outside the verified snapshot.
Even a producer who sees a pending repayment could leave it for a later block.
A committed order placed before the snapshot may reduce selective entry,
but it cannot compel inclusion or ensure a fair choice of competing orders.
The parent snapshot can be checked independently of Lithos. Lithos adds
candidate coordination and an optional execution condition.

The basic proof covers `1 + 2n` box IDs for `n` outstanding positions. The
slot and bond boxes can be data inputs. Proof bytes, validation work, fetching
and uniqueness checks grow with the portfolio. Sharing one proof across
depositors amortizes that work only within a compatible batch. A signed
program must bound the witness before costly processing and reject oversized
portfolios without weakening the user's condition. The native twelve-intent
limit supplies no evidence of how many positions a proof can cover.

### 6.9 Reusing Lithos block authentication

Three existing mechanisms answer different questions. The source paths
below are relative to `Lithos-Client/lithos-lib/src/main/resources/`.

| Evidence | What it establishes | Limitation |
|---|---|---|
| `lithosdex/LD2_Settlement.ergo` successor | Under trusted settlement governance, a genuine current-height V2 settlement took place. | It need not occur in every Lithos block and does not list SigmaFi positions. |
| `lithosdex/LD2_RollupFeeBox.ergo` authentication | A valid same-height genesis beacon and its matching Holding can identify a Lithos block even when DEX settlement is idle. | A data witness alone does not authorize the specific deposit or determine its fee recipient. |
| `lithosdex/LD2_SettlementLogic.ergo` initialization | A pattern for checking previous-block UTXO membership and distinct entries. | Its state commitment is scoped to DEX venues. SigmaFi must define and check portfolio completeness separately. |

**Reuse the settlement successor when available.** As a data input verify
the expected network's settlement NFT with amount one, the trusted script
and upgrade policy, and `R8[(Int, Coll[Byte])]._1 == HEIGHT` with the expected
digest shape. The settlement guard checks the live lender and exclusion list,
genesis beacon, configuration, Holding and producer co-spend. The successor
records the height and digest in R8 and links its predecessor in R9. A vote
preserves R8. Creation height alone is insufficient. Governance can change
the script, so define the trust boundary and review upgrades. The client
`LD2ArbSource.build` can skip initialization when no actionable DEX work
exists. Requiring that witness alone would skip those blocks.

**Prefer the genesis witness for a general Lithos route.** Reuse the checks
in `LD2_RollupFeeBox` and `collateral/Collateral_Mainnet.ergo`. Verify the
gate tree and genuine unit of the collateral token, exact beacon creation
height, authenticated configuration NFT, configured Holding script and
Holding output 0 from the same genesis transaction. Verify the initial
Holding state `(HEIGHT, HEIGHT, 0)`. When producer authorization is promised,
also bind an input spent at the producer script identified by Holding R8.
Specify any lender exclusion policy separately. The beacon's lender identity
alone cannot identify the fee beneficiary.

**What orders transactions.** A read-only witness establishes a fact about
a block or a snapshot. Ergo's [block output lookup](https://github.com/ergoplatform/ergo/blob/master/src/main/scala/org/ergoplatform/nodeView/state/UtxoState.scala)
can resolve outputs across the block. [State changes](https://github.com/ergoplatform/ergo/blob/master/src/main/scala/org/ergoplatform/nodeView/state/ErgoState.scala)
handle data lookups separately from consumption of ordinary inputs. A
same-height reference alone cannot prove that a deposit came after a
particular sweep, that a bond is still unspent after all block transactions
or that all pending repayments were included. Spending the actual sweep
successor makes that sweep a required predecessor. A producer can choose
the order of otherwise independent transactions in its candidate.

### 6.10 How far the guarantee extends

- **Policy available with today's contracts.** Prefer repayments, liquidations, recovered cash,
  deposits and then purchases. Existing pull and sweep fees reward completed
  work. A producer can arrange this sequence within its candidate. Neither
  current family binds every wallet to that sequence.
- **Optional protected order.** The premium buys the user's specified
  conditions on this entry. Existing holders may benefit from better timing
  of that batch, but another ordinary deposit can still enter later at a
  stale model price. A verified entry confers no seniority or insurance.
- **Pool-wide alternative.** A new guard could require a verified portfolio
  on every live-loan deposit, including direct deposits, while leaving
  positive-cash entry cheap. An optional initial lending height could protect
  fundraising. Binding checks only to an intent would leave the direct path
  open. Consider carrying forward the proportional SigUSD reserve rule.
- **Strict same-block alternative.** A new authenticated settlement sequence
  could record a reconciliation step, one or more admitted deposit batches
  and the subsequent lending phase. A phase flag alone cannot see independent
  ZC settlements. Stronger coverage would require all relevant state changes
  to participate in the same accounting chain or defer pricing until a later
  verified snapshot. Coupling borrower repayment to one busy pool could
  create contention near maturity. Keep repayments, recovery, refunds and
  redemption available without a Lithos witness in the proposed order design.

The first prototype should compare cash-only orders with the complete
parent snapshot on the current continuous guard. Measure feasibility before
selecting proof caps, fees or a new contract family.

---

## 7. Other possible extensions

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

Both registry checks passed. The full run passed **663 tests across 42 suites**.
That includes **120 pool tests across 12 suites**. The following counts come
from this revision’s offline reports, including signing and compilation checks.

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
These describe the listed fixtures. They do not cover the proposed order
or portfolio proof. Twelve-deposit batches start from an all-cash pool.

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

1. **Protected order prototype.** Compile the independent order, measure
   one shared proof for 1, 4, 12 and larger portfolios, vary the deposit
   batch size independently, and measure bytes, cost, proof generation time,
   stale-parent retries and fees. Compare ordinary, cash-only and verified
   entries on the same pool and show that all receive the same `L`.
2. **Signed rejection cases.** Cover omitted or duplicated slots, substituted
   bonds, mismatched markers, unpulled repayments, open auctions, ready cash,
   stale roots, same-block changes, foreign pools, wrong op or successor,
   coordinator cancellation, charge without proof, duplicate owner payments,
   rounding, downgrade and expiry. Exercise idle DEX blocks, stale or
   vote-only settlement witnesses and unavailable producers. Verify that
   ordinary repayment, sweep, cancellation and redemption retain liveness.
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

All work in §8.3 remains open. The off-chain client plan and protected
order design do not alter either committed contract family.
