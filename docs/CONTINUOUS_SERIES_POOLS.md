# Continuous series pools

Experimental ERG and SigUSD extension to the [ZC Standard](../SigmaBonds.MD).
[Contract sources](../contracts/bonds/pools/continuous/) ·
[Compiled pins](CONTINUOUS_SERIES_POOLS_REFERENCE.md) ·
[Offline tests](../TESTING.md#experimental-series-pools)

A creator can seed a continuous pool and fund the first loan immediately. Other lenders
can subscribe before the cutoff while loans are outstanding. Every loan still has the
same maturity. **Continuous refers to entry.** Early exit requires a willing buyer,
such as an AMM. Redemption starts at maturity after every position has been swept.

The tradeoff is the entry price. A subscriber buys a share of cash and outstanding
claims at a modeled net asset value (NAV). Even a completed repayment or collateral
sale can still be priced as a live loan. For pools that only admit deposits at a
realized cash price, see [cash-only subscriptions](SERIES_POOLS.md).

## Contract selection and layout

Use `ContinuousSeriesPoolContracts.compile` and the
[continuous registry](../src/main/resources/continuous-series-pools/contracts.tsv).
Verify the issuing request against the continuous mint pin for the correct market.
A name, maturity or register count alone cannot authenticate a pool.

- [Mint](../contracts/bonds/pools/continuous/EXP_ContinuousSeriesPoolMint.ergo)
  uses the [common funding and register layout](SERIES_POOLS.md#genesis-and-authentication)
  with **exactly 22 terms** in R5, indices 0 through 21. There is no first lending height.
  Require `mint height < K <= M - Dmin`, where `K = R5(6)`, `M = R5(2)` and `Dmin = R5(1)`.
- [Guard](../contracts/bonds/pools/continuous/EXP_ContinuousSeriesPoolGuard.ergo)
  uses the [same operation indices and variables](SERIES_POOLS.md#spending-the-pool).
  Primary fills and secondary purchases can execute from genesis through `M - Dmin`.
  The deposit cutoff leaves lending open. R4 holds the unswept count, face and principal.
- [Deposit and redemption](../contracts/bonds/pools/continuous/EXP_ContinuousPool_DepositRedeem.ergo)
  is the continuous expression for op 2. Use its serialized value bytes in variable 0.
  Direct deposits and batches of 1–12 intents can execute at `HEIGHT < K`.
  The [redemption, cancellation and expiry rules](SERIES_POOLS.md#deposits-and-withdrawals)
  are common to both families.
- The two families share the purchase, sweep and refresh expressions and the
  [slot transitions](SERIES_POOLS.md#bond-custody-and-recovery). Each compiled slot and
  intent pins its own guard, so their hashes differ between families. A pool cannot
  switch families.

The creator posts the entire `Long.MaxValue` supply of a dedicated slot token into
the mint request. Opening the pool issues `2N + 1` shares with `N = 10^15`. The guard
holds more than `N` and each unswept position holds one slot token. Circulating shares
of a single pool are freely transferable under one token ID. Neither transfer nor AMM
trading changes the pool's cash or share count. Different pools have different IDs.

## Entry calculation

Let `S = 2N + 1 - reserve` be the shares outstanding and `C` the cash before the deposit.
ERG cash excludes the 1,000,000 nanoERG box floor. SigUSD cash is the token balance,
zero when absent. Let `F = R4(1)` and `P = R4(2)`. For a deposit batch, `d` is the total
amount entering the pool and `d_i` is one depositor's amount. Use the
[common rate curve](SERIES_POOLS.md#purchases-and-rates) at **post-deposit** utilization.
Keep annual basis points as the fraction `Y/W` without intermediate rounding.

```text
utilization in bps = 10000 × P / (C + d + P)
B                  = 10000 × 262800
Q                  = B × W + Y × (M - HEIGHT)
NAV                = C + F × B × W / Q
shares_i           = floor(d_i × S × Q / (C × Q + F × B × W))
```

Require positive NAV and a positive allocation. Each intent must meet the minimum deposit
and receive its individual floor, subject to its minimum output. A direct signer can
release fewer shares and must check the recipient and exact quote. The outstanding total
cannot exceed `N`. When the pool holds only cash, the calculation reduces to
`floor(d_i × S / C)`. When it still holds loans, changing the batch size can change the
rate and each quote even without settlement activity.

**SigUSD execution reserve.** A deposit cannot decrease the pool's ERG balance. Top-ups
are voluntary. An intent owner gets at least the input ERG less the agreed fee. The
reserve is excluded from NAV and its residue above the floor is shared at redemption.
New shares can therefore dilute the ERG backing per share even with perfect sweep ordering.

## Why settlement order matters

The ZC bond can settle into its vault without spending the pool. Pulling a liquidation
into an auction or selling the lot also leaves R4 unchanged. Only a sweep removes the
position's face and principal and credits actual proceeds. Until then a completed loss,
an unresolved auction and a healthy loan with the same terms contribute the same amount
to the model.

The [signed ordering tests](../src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/ContinuousSeriesPoolSpec.scala)
start with a 20 ERG seed, a 6 ERG loan due to pay 7 ERG and a flat 10% annual rate. For
each outcome the tests sign a 2 ERG subscription on either side of the sweep at the same
height. Final cash is identical within each row. The share count changes.

| Settlement of the loan | Shares if deposit goes first | Shares if sweep goes first |
|---|---:|---:|
| Full repayment | 1.912827996 | 1.905578581 |
| Auction sale at 45% of face | 1.912827996 | 2.334539512 |

In the first row the entrant can capture part of an already earned gain. In the second,
the entrant absorbs part of an existing loss. An intent's minimum output can reject a
poor quote for that entrant. It cannot protect existing holders against excess issuance.

**Suggested batcher policy.** Process available repayments and liquidations, sweep
repaid vaults and ready slots, defer subscriptions during unresolved recoveries, then
quote the deposit batch on the resulting pool and make new loans. The continuous guard
accepts both orderings above. A producer following this policy cannot bind independent
direct deposits or guarantee inclusion of every pending transaction. Neither contract
family requires Lithos or changes the standard borrower's settlement paths.

## Offline evidence

The [test instructions](../TESTING.md#experimental-series-pools) cover both markets,
pin verification and cost logging. Selected Appkit signing costs from the continuous
fixtures follow. Twelve-intent deposits here start from a cash pool.

| Signed transaction | ERG | SigUSD |
|---|---:|---:|
| Mint | 13,750 | 14,204 |
| 12 deposits | 51,941 | 53,609 |
| 12 redemptions and close | 51,644 | 53,558 |
| 12 ready slots | 45,376 | 47,265 |
| 6 direct repayments and 6 ready slots | 69,416 | 72,178 |
| 12 direct repayments | 99,429 | 103,063 |

With the 30-token collateral fixtures the continuous guard boxes measured 1,042 bytes
for ERG and 1,102 for SigUSD. The other box sizes match the
[common measurements](SERIES_POOLS.md#offline-evidence). The suites also sign swaps
against a local ErgoDEX fixture. Live deployment, node and wallet integration, batcher
support, performance under load and independent review remain open.
