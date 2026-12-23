# FI Standard pricing

How the FI contracts price a coupon bond. There are two rules: a **yield rule**, used by the priced order
and the lend offer, and a **clean-price rule**, used to sell a unit.
[FI_STANDARD.md](./FI_STANDARD.md) explains the contracts around them.

Every amount is in the bond's repayment asset: nanoERG on the ERG market, raw SigUSD on the SigUSD market
(100 raw SigUSD = $1). All arithmetic is exact, in BigInt. The same formulas in Scala are in
`FiStandardPricing.scala`, under `src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/` with the specs
cited here.

| Symbol | Meaning | Where |
|---|---|---|
| R | Repayment | bond R6(0) |
| c, n | Coupon; coupon count | bond R6(7), R6(8) |
| k | Coupons paid | bond R9(3) |
| S, M | Start and maturity heights | bond R9(1), R9(2) |
| D | Blocks left, `M - HEIGHT` | |
| B | 10,000 bps × 262,800 blocks = 2,628,000,000 | constant |
| Y / L | Required yield in bps per 262,800 blocks, kept as a fraction | the order's or the offer's terms |

## Rule 1: the yield

A price P satisfies a yield when lending P for D blocks at that simple yield asks for no more than what
the unit still pays, the repayment and the unpaid coupons:

```
(R + c × (n - k)) × B × L  ≥  P × (B × L + Y × D)
```

When a coupon arrives is not weighed: all of them are summed as if paid at maturity.

**The priced order** (`FI_Standard_YieldOrder_Pricing`) takes it from the borrower's side: the lender must
pay at least the exact price.

```
P × (B × L + Y × D)  ≥  (R + c × n) × B × L
```

P is the principal the bond records, R6(1) nanoERG or the amount in R7. The yield comes from the order's
R9 = (start height h0, start yield y0, end height h1, end yield y1): `L = h1 - h0` and
`Y = y0 × L + (y1 - y0) × (at - h0)`, with `at` the fill's `HEIGHT` held to `[h0, h1]`. P must also be at
least the order's own least principal and at most R.

**The lend offer** (`FI_Standard_LendOffer`) takes it from the lender's side, on its whole cost:

```
cost = price + batcher fee
(R + c × (n - k)) × B × L  ≥  cost × (B × L + Y × D)
cost × 10000  ≤  R × (10000 - R5(9))
```

The price is a new bond's principal, or what the seller's payout holds. The fee is R5(3) nanoERG on an ERG
offer and `floor(R5(14) × price / R5(11))` raw units of the repayment token on a token offer. The yield is
the offer's curve at D: on the straight line between the two points around D, from (y1, D1) to (y2, D2), `L
= D2 - D1` and `Y = y1 × L + (y2 - y1) × (D - D1)`; the first point's yield below the first point, the last
one's above the last, and R5(0) with no points, all with `L = 1`. It is never below R5(0).

**Rounding.** Neither test divides, so each side is held to the exact price. The order's least principal is
that price rounded **up**, in the borrower's favour. The offer's greatest cost is rounded **down**, in the
lender's favour.

### Example

Three coupons, none paid, D = 2,000 blocks, a yield of 300,000 bps (30 × the principal per 262,800 blocks,
large so that the numbers are easy to check). Then `B + Y × D` = 3,228,000,000.

| | SigUSD market | ERG market |
|---|---|---|
| Repayment R | 800 raw SigUSD | 4,000,000,000 nanoERG |
| Coupon c | 20 raw SigUSD | 100,000,000 nanoERG |
| R + 3c | 860 raw SigUSD | 4,300,000,000 nanoERG |
| Exact price | 700.148… raw SigUSD | 3,500,743,494.42… nanoERG |
| Priced order: least principal | 701 raw SigUSD | 3,500,743,495 nanoERG |
| Lend offer: greatest cost | 700 raw SigUSD | 3,500,743,494 nanoERG |
| Its batcher fee | 1 raw SigUSD | 100,000,000 nanoERG |
| Lend offer: greatest price | 699 raw SigUSD | 3,400,743,494 nanoERG |

Pinned by `FiStandardPricedOrderTermsSpec.scala` · "priced order starting at its fill: the yield counts the
whole duration; the least principal fills, one raw unit less does not" and `FiStandardOfferPricingSpec.scala`
· "the yield line, flat and curved, with 1 and 3 coupons: the offer pays its most and not one raw unit of
the loan's asset more".

The table also shows that an order and an offer at the same yield do not meet: the order's least is above
the offer's greatest price. The order's yield must exceed the offer's by enough to pay the batcher fee.

## Rule 2: the clean price

The seller of a unit names one number, the clean price, in R5(0) of a `ZC_Standard_PricedAsk`.
`FI_Standard_AccruedAsk_Pricing` adds the rest from the bond and its pot:

```
price = clean + c × (k - claimed) + ceil(c × elapsed / span)
```

- `claimed` is the pot's R5, the coupons already collected. Coupons still in the pot go with the unit, so
  the buyer pays for them. The pot's balance is not read.
- `span` is the period R6(10), and `elapsed` the blocks since the last paid coupon's due height. Before the
  first due height, with no coupon paid, `span` is the first offset R6(9) and `elapsed` counts from S.
  Nothing accrues past the last due height, or on a coupon paid early until its due height.

**Rounding.** The accrued part is rounded **up** to one raw unit, in the seller's favour. It is the amount
the bond itself adds to a repayment at the same height, so a buyer whose borrower repays at once gets it
back.

### Example

Coupons of 30 raw units (raw SigUSD or nanoERG), the first due 1,000 blocks after the start, then every
1,000 blocks, grace 100, a life of 3,500 blocks. Clean price 650 raw SigUSD, or 3,500,000,000 nanoERG.

| Height, coupons paid | Accrued, raw SigUSD or nanoERG | In the pot, raw SigUSD or nanoERG | SigUSD market | ERG market |
|---|---|---|---|---|
| S + 250, none paid | 30 × 250 / 1,000 = 7.5 → 8 | 0 | 658 raw SigUSD | 3,500,000,008 nanoERG |
| S + 1,099, none paid | 30 × 1,099 / 1,000 = 32.97 → 33 | 0 | 683 raw SigUSD | 3,500,000,033 nanoERG |
| S + 250, one paid early | 0 | 30 | 680 raw SigUSD | 3,500,000,030 nanoERG |

At S + 1,100 with no coupon paid the first one is missed, and the ask refuses at any price. Pinned by
`FiStandardAccruedAskSpec.scala` · "priced ask: coupons of 30 raw units of the bond's asset every 1000
blocks: clean, plus 8 after 250 blocks and 33 after 1099, plus 30 for each coupon in the pot, to one raw
unit".

## What the yield promises a lender

The yield is what the lender earns if the borrower pays. It says nothing about a default: the collateral
policy covers that, and it measures the repayment R alone.

- **Held to maturity**, with every coupon paid, a loan bought at the offer's greatest cost returns at least
  the yield asked for.
- **Repaid early**, it returns at least the same simple yield for the blocks it ran, because the cost is at
  most R and a repayment adds the accrued interest. The later coupons are not paid. A unit bought from the
  priced ask at a clean price up to R does too, short by less than one raw unit, the rounding above.
- **Above R**, the buyer can lose the difference: the borrower may repay in the block of the purchase. The
  priced ask does not refuse such a clean price, so a wallet shows the return if repaid at once beside the
  yield to maturity.
- **Call protection** (bond R6(15)) keeps the borrower from repaying before `S + R6(15)`, so the coupons of
  that time are earned. If a breach is open the borrower may repay earlier, with every unpaid coupon in
  full. An offer asks for it with R5(10), the least blocks still to run.
- **A coupon paid ahead** of its due height earns nothing more until that height. An offer therefore refuses
  a unit whose last paid coupon is not yet due. The priced ask sells it, with no accrued interest.
- **Coupons in the pot** go with the unit but not into the offer's yield. A seller claims them before
  selling to an offer, or lists on the priced ask.

`FiStandardYieldSpec.scala` checks the first three on random loans, for example "a loan filled at the most
the offer pays and repaid at any height returns, in coupons, repayment and accrued interest, at least the
offer's yield for the blocks it ran: 150 random loans".

## The cap at the repayment

No order fills at a principal above R, and no offer's cost goes above `R × (10000 - R5(9)) / 10000`,
whatever the coupons add: without a call protection the borrower could repay R at once and keep the
difference. The offer's cap includes its fee, so an offer never fills a loan whose principal is exactly R.

When the coupons alone pay more than the yield asked for, rule 1 gives a price above R. A priced order then
does not fill, and an offer pays its cap.

## Limits a builder must respect

**A loan priced exactly at the repayment.** With one fixed yield that gives exactly R, the least principal
goes above R as soon as fewer blocks are left, because the coupons stay the same. Take R = 10,000 raw SigUSD
with ten coupons of 100 raw SigUSD, or 10,000,000,000 nanoERG with ten of 100,000,000 nanoERG, over 262,800
blocks:

| Yield in the order | Fixed maturity | On-close maturity |
|---|---|---|
| 1,000 bps, exactly R | Fills at 1 height | Fills only in the block of its start |
| 1,001 bps | Fills at 263 heights | Fills up to 8 blocks after its start, all the order allows |

The remedy is to write R as the order's least principal and a yield with room: at least
`c × n × B / (R × D)` bps rounded up, with D the blocks left at the last height that should fill (on close,
the duration less 8). The principal is then exactly R, so the higher yield costs the borrower nothing. Or
use `FI_Standard_Order` with the principal equal to R. The coupon schedule and the order's expiry can end
the window sooner. Pinned by `FiStandardFillLimitsSpec.scala` · "before posting a priced order quoted
exactly at the repayment: the warning names the last height it fills at, by its yield, its schedule or its
expiry".

**A priced fill moves with the height.** At a fixed maturity, with a fixed or falling yield above 0, the
least principal rises as blocks pass. The filler pays the highest least principal over the blocks the
transaction should stay good for.

**An offer's least terms and minimum fill.** Some offer terms can never fill, and a small loan needs a floor
on its price: see "Lend offer" in [FI_STANDARD_OFFCHAIN.md](./FI_STANDARD_OFFCHAIN.md).

**A token offer's fee** is rounded down and must be at least 1 raw unit of the repayment token. With a
reward budget R5(14) of 40 raw SigUSD on a capital R5(11) of 1,000 raw SigUSD, a price of 385 raw SigUSD
pays 40 × 385 / 1,000 = 15.4 → 15 raw SigUSD, and the cost is exactly a repayment of 400 raw SigUSD
(`FiStandardOfferPricingSpec.scala` · "token offer: its batcher is paid 15 raw SigUSD on 385 lent, within
the repayment of 400, and not a raw unit or a nanoERG more"). A small price can round to a fee of 0 raw
units, which never fills.
