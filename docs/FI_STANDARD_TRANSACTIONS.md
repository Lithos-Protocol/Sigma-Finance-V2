# FI Standard transactions

Every transaction the FI contracts accept: who sends it, what it does, and the boxes it needs.
[FI_STANDARD.md](./FI_STANDARD.md) explains the design,
[FI_STANDARD_PRICING.md](./FI_STANDARD_PRICING.md) has the price formulas, and
[FI_STANDARD_OFFCHAIN.md](./FI_STANDARD_OFFCHAIN.md) has the timing rules and the checks to make before
posting. Exact conditions are in the contracts under `contracts/bonds/fi/`. Posting an order, an offer or
a share mint request is an ordinary payment to its script, so no contract checks it.

## How to read the tables

- **Inputs** are spent. **Read** lists data inputs: they are shown to the contracts and never spent.
- **Outputs** are numbered. In a fill and in a share mint the contracts fix the positions. Elsewhere a
  context variable names the output's index, or the contract searches for the box, and the order shown
  is the one the builders use.
- **Variables** are context variables, written `number: type, meaning`. "Index" means an output index
  unless it says otherwise. Paths are chosen by which variables are present, so leave out the others.
- The miner fee output, change, and the sender's own inputs are left out unless a contract depends on
  them.
- `X` is the bond asset: 3 units, whose id is the id of the order box the fill spent. `H` is `HEIGHT`.
  "The coupon" and "the repayment" are nanoERG on an ERG bond and raw SigUSD on a SigUSD bond.
- "The borrower's input" is any box at the borrower's script, created fewer than 1,051,200 blocks
  before `H`. The same goes for an owner's input.
- "Stamped" is an output's creation height, and the row gives the oldest one accepted. Stamp every output at
  `H` unless a row says otherwise.
- The oracle box is the ERG/USD oracle box holding the oracle NFT. Exactly one may be read.

The transactions are built in the test tree (`src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/`), in
the `...SpecBase.scala` file named under each group. The current contracts have not been run on a node.

## Making a loan

Builders: `FiStandardMarketSpecBase.scala`, and `FiStandardPricingSpecBase.scala` for the priced order.

### Fill an order by hand

A lender sends the principal to the borrower and receives the one circulating unit of `X`. The
borrower's collateral moves into the bond with a fee reserve R9(0) of at least 100,000,000 nanoERG,
paid by the lender. The expiry fee the borrower put in the order comes back with the principal.

| | |
|---|---|
| Inputs | 0 `FI_Standard_Order`; the lender's box |
| Read | The oracle box, if the order's fill guard reads one |
| Outputs | 0 `(X, 1)` at the lender's script, R4 name, R5 description, R6 "0", stamped `H - 999` or later · 1 `FI_Standard_Bond` with `(X, 2)` and the collateral, stamped at its start R9(1), which is `H - 8` or later · 2 principal plus the expiry fee R4(5) at the borrower's script, R4 = order id, stamped `H - 999` or later |
| Variables | Order: `1: Coll[Byte]`, fill guard bytes, when R8 names a guard |

### Fill a priced order

The same transaction for an `FI_Standard_PricedOrder`. The borrower fixed the debt and a yield, so the
lender chooses the principal, and the pricing expression refuses less than that yield allows at `H`.
The principal actually lent is written in the bond: R6(1) on an ERG bond, R7 on a SigUSD bond.

| | |
|---|---|
| Inputs | 0 `FI_Standard_PricedOrder`; the lender's box |
| Read | As above |
| Outputs | As above |
| Variables | Order: `1: Coll[Byte]`, fill guard bytes, when R8(1) names a guard · `2: Coll[Byte]`, pricing expression bytes |

### Fill an order from a lend offer

A batcher matches either kind of order with an `FI_Standard_LendOffer`. The offer pays the principal,
the new bond's fee reserve (exactly its R5(4)) and the batcher's fee; the rest stays in its
continuation. The unit goes to the offer owner's script. On a SigUSD offer the fee is raw SigUSD, so
the batcher adds a box with nanoERG for the miner fee.

| | |
|---|---|
| Inputs | 0 the order; 1 the offer; on a SigUSD offer, the batcher's box |
| Read | The oracle box, if the offer's policy or the order's guard reads one |
| Outputs | 0 delivery: `(X, 1)` alone at the owner's script, R4 to R6 as in a fill by hand, R7 = offer id · 1 the bond · 2 principal plus the expiry fee, at the borrower's script · 3 the offer's continuation, R6 = policy hash followed by the spent offer's id, stamped `H - 999` or later. Outputs 0 to 2 are stamped as in a fill by hand |
| Variables | Order: as in a fill by hand · Offer: `0: Int`, continuation index; `1: Coll[Byte]`, policy bytes; neither 2 nor 3 |

## Coupons

Builders: `payTx` and `potClaimTx` in `FiStandardSpecBase.scala`.

### First Pay

The borrower pays the first coupon. This creates the bond's coupon pot, an `FI_Standard_CouponVault`
box, and mints its NFT; from then on the bond's R4 holds the NFT id. The id is the id of the bond box
being spent, so the bond must be the first input.

| | |
|---|---|
| Inputs | 0 the bond; the borrower's input |
| Read | None |
| Outputs | 0 the bond: R4 = pot NFT id, R9(3) = 1 · 1 the pot: `(NFT, 1)`, 1,000,000 nanoERG, and the coupon; R4 = `X`, R5 = 0, R6 = coupon token id, empty for ERG; stamped `H - 15` or later |
| Variables | Bond: `4: Int`, bond successor index |

### Later Pay

The borrower adds the next coupon to the same pot. Coupons are paid in order, one per transaction.
Whatever the lender has not collected stays in the pot.

| | |
|---|---|
| Inputs | 0 the bond; 1 the pot; the borrower's input |
| Read | None |
| Outputs | 0 the bond: R9(3) one higher · 1 the pot, one coupon larger, stamped `H - 15` or later |
| Variables | Bond: `4: Int`, bond successor index |

### Claim

The holder of the circulating unit collects everything in the pot, at least 16 blocks after the pot was
last spent. If the unit is in a public-key box, that key signs and the payout goes wherever the holder
sends it. If the unit is at any other script, anyone may send the claim: the unit returns to the same
script with the same R4 and the whole payout added, and the sender pays the miner fee.

| | |
|---|---|
| Inputs | 0 the pot; 1 the box holding `(X, 1)` |
| Read | The bond |
| Outputs | 0 the pot: its NFT alone and 1,000,000 nanoERG, R5 = the bond's R9(3), stamped `H - 15` or later · 1 the unit, with or beside the payout |
| Variables | Pot: none. The unit's box: whatever its own script needs |

## Covenant and collateral

Builders: `recordTx`, `cureTx` and `recollatTx` in `FiStandardSpecBase.scala`. If a transaction in this
group also spends the pot, it must re-create the pot whole, stamped `H - 15` or later.

### Record breach

Anyone shows, at a coupon checkpoint, that the collateral is below the covenant ratio at the oracle
price. The bond records the checkpoint and a cure deadline. The sender may keep up to 500,000,000
nanoERG of the bond's collateral, and the bond must keep R9(0) + 1,000,000 nanoERG.

| | |
|---|---|
| Inputs | 0 the bond; the sender's box |
| Read | The oracle box |
| Outputs | 0 the bond: R9(4) = checkpoint, R9(5) = deadline, from `H + R6(13)` to `H + R6(13) + 15` |
| Variables | Bond: `6: Int`, bond successor index; `8: Coll[Byte]`, covenant bytes |

### Cure

The borrower adds enough collateral to meet the ratio again, before the deadline and no earlier than
the block after the record. The breach is cleared: R9(5) goes back to 0.

| | |
|---|---|
| Inputs | 0 the bond; the borrower's input |
| Read | The oracle box |
| Outputs | 0 the bond with more collateral, R9(5) = 0 |
| Variables | Bond: `7: Int`, bond successor index; `8: Coll[Byte]`, covenant bytes |

### Recollateralize

The borrower adds collateral while the bond cannot be liquidated, at least 60 blocks after the start or
the last such top-up. No price is read, and an open breach stays open. The amounts already held may grow;
the only new token allowed is the repayment token.

| | |
|---|---|
| Inputs | 0 the bond; the borrower's input |
| Read | None |
| Outputs | 0 the bond with more collateral, R9(6) = a height in `[H - 15, H]` |
| Variables | Bond: `3: Int`, bond successor index |

## Ending a bond

Builders: `fiRepayTx`, `fiLiquidateTx` and `burnUnitsTx` in `FiStandardSpecBase.scala`.

A bond that has paid a coupon settles together with its pot: the pot's content goes into the settlement
and its NFT is burned. This is required while `H < start + 1,000,000`; from there on the bond can settle
without the pot, but builders should always bring it.

### Repayment

Anyone repays the debt R6(0) and the interest accrued since the last paid coupon. The settlement holds
that, the fee reserve and the pot's content; the collateral returns to the borrower. With the borrower's
input present, the repayment may be taken out of collateral held in the repayment asset. A bond with
call protection refuses this until `start + R6(15)`.

| | |
|---|---|
| Inputs | 0 the bond; 1 the pot, once a coupon has been paid; the payer's box |
| Read | None |
| Outputs | 0 settlement at `ZC_Standard_BondVault`: `(X, 2)`, R6(0) and the accrued interest, R9(0) nanoERG, on a SigUSD bond at least R6(2) nanoERG more, and the pot's content; R4 = bond id, R5: Byte = 0, stamped `H - 15` or later · 1 the collateral at the borrower's script, R4 = bond id, stamped `H - 999` or later |
| Variables | Bond: `1: Int`, settlement index; `2: Int`, return index; no 0 |

### Breach exit under call protection

While call protection runs and a breach is open, the bond can be repaid until the cure deadline. The
price is then R6(0) plus every unpaid coupon in full. No oracle is read. The boxes and variables are
those of a repayment.

### Liquidation

Anyone settles a bond that has matured, missed a coupon, or reached a cure deadline. All the collateral
goes to the unit holder's settlement. The sender keeps the fee reserve R9(0), at least 100,000,000
nanoERG, and pays the miner fee from it.

| | |
|---|---|
| Inputs | 0 the bond; 1 the pot, once a coupon has been paid |
| Read | None |
| Outputs | 0 settlement at `ZC_Standard_BondVault`: `(X, 2)`, the collateral, the bond's nanoERG less R9(0), and the pot's content; R4 = bond id, R5: Byte = 1, stamped `H - 15` or later |
| Variables | Bond: `0: Coll[Byte]`, liquidation expression bytes; `1: Int`, settlement index |

### Settlement payout

The unit holder burns all 3 units of `X` and takes everything in the settlement, including coupons that
were never collected. It opens in the block the settlement is created.

| | |
|---|---|
| Inputs | 0 the settlement; 1 the box holding `(X, 1)` |
| Read | None |
| Outputs | Free; no output holds `X` |
| Variables | None |

## Resale

Builders: `askBox`, `buy` and `offerBuys` in `FiStandardPricingSpecBase.scala`; `saleBox` and `buyTx` in
`FiStandardMarketSpecBase.scala`.

### List a unit

The seller sends the unit to an ask. `ZC_Standard_SaleOrder` asks a fixed price.
`ZC_Standard_PricedAsk` with `FI_Standard_AccruedAsk_Pricing` asks a clean price, and adds the accrued
coupon and the uncollected coupons when it sells. No contract runs, so everything depends on the box
being written correctly.

| | |
|---|---|
| Inputs | The seller's box holding `(X, 1)` |
| Read | None |
| Outputs | 0 the ask with `(X, 1)`. R4 = seller's script hash. Sale order: R5 = (price, 1, 1, expiry). Priced ask: R5 = (clean price, 1, 1, expiry, bond maturity), R6 = pricing hash, R7 = empty `Coll[Byte]` |
| Variables | None |

### Buy from an ask

Anyone pays the seller and takes the unit. Uncollected coupons stay in the pot and now belong to the
buyer. The priced ask refuses to sell while a breach is open or the bond can be liquidated.

| | |
|---|---|
| Inputs | 0 the ask; the buyer's box |
| Read | Sale order: none. Priced ask: the bond, and the pot once a coupon has been paid |
| Outputs | 0 payment at the seller's script, R4 = ask id, R5: Long = 1, stamped `H - 999` or later for `FI_Standard_AccruedAsk_Pricing` · 1 the unit, wherever the buyer wants it |
| Variables | Ask: `0: Int`, payment index; no 1, since the whole unit is sold · Priced ask also `2: Coll[Byte]`, pricing expression bytes |

### Buy with a lend offer

A batcher uses an offer to buy the unit of an existing bond from an ask. The offer checks the bond and
the order box it came from, whose serialized bytes the batcher supplies. The owner of the offer cannot
be the seller.

| | |
|---|---|
| Inputs | 0 the ask; 1 the offer; on a SigUSD offer, the batcher's box |
| Read | The bond; the oracle box, if the policy reads one; the pot, if a priced ask needs it |
| Outputs | 0 payment, as in a purchase by hand · 1 delivery: `(X, 1)` alone at the owner's script, R4 = empty `Coll[Byte]`, R7 = offer id, stamped `H - 999` or later · 2 the offer's continuation, R6 = policy hash followed by the spent offer's id, stamped `H - 999` or later |
| Variables | Ask: as in a purchase by hand · Offer: `0: Int`, continuation index; `1: Coll[Byte]`, policy bytes; `2: Int`, **input** index of the ask; `3: Int`, **data-input** index of the bond; `4: Coll[Byte]`, serialized order box; `5: Int`, delivery index; `7: Int`, payment index |

## Shares

Builders: `FiStandardSharesSpecBase.scala`. `S` is the share token; its id is the id of the mint request
box.

### Request and mint

The unit holder posts a request naming the share count `N` and two fees, and anyone completes it. The
sender keeps the mint fee R8(2), at least 2,000,000 nanoERG, and pays the miner fee from it. The vault
starts with 1,000,000 nanoERG and the pull fee.

| | |
|---|---|
| Inputs | 0 the `FI_Standard_FractionalMint` request: `(X, 1)`, R7 = owner's script hash, R8 = (`N`, pull fee, mint fee), R9 = the share's name, description and decimals |
| Read | None |
| Outputs | 0 `(S, N)` at the owner's script, R4 to R6 = the three items of R9 · 1 `FI_Standard_FractionalVault`: `(S, N + 1)`, `(X, 1)`; R4 = `X`, R5 = (`N`, `N`, pull fee). Both are stamped `H - 1000` or later |
| Variables | None |

### Absorb

Anyone moves the pot's coupons into the share vault while the bond is live. It follows the timing of a
claim. The sender pays the miner fee and keeps nothing.

| | |
|---|---|
| Inputs | 0 the share vault; 1 the pot; the sender's box |
| Read | The bond |
| Outputs | 0 the share vault with the coupons added, stamped `H - 999` or later · 1 the pot: its NFT alone and 1,000,000 nanoERG, R5 = the bond's R9(3), stamped `H - 15` or later |
| Variables | Share vault: `0: Int`, vault successor index |

### Pull

Once the bond has settled, anyone burns the 3 units of `X` and moves the settlement into the share
vault. The sender keeps the pull fee R5(2), at least 100,000,000 nanoERG, and pays the miner fee from it.

| | |
|---|---|
| Inputs | 0 the share vault; 1 the settlement |
| Read | None |
| Outputs | 0 the share vault with the proceeds: `(S, N + 1)`, then the repayment token (coupons and proceeds in one entry), then the other tokens in the settlement's order; R6: Byte = the settlement's R5; stamped `H - 999` or later |
| Variables | Share vault: `0: Int`, vault successor index |

### Claim with shares

After the pull, a holder burns shares and takes that part of every asset in the vault, rounded down.
Whoever burns all the shares still outstanding takes everything left. That last form also works before
the pull, and then returns the unit of `X` and the coupons absorbed so far.

| | |
|---|---|
| Inputs | 0 the share vault; 1 the holder's box with `S`; the holder's box for the miner fee |
| Read | None |
| Outputs | 0 the payout, R4 = vault id · 1 the share vault, R5(1) lower by the shares burned, stamped `H - 999` or later; absent in the last claim, which also burns the vault's `N + 1` |
| Variables | Share vault: `1: Int`, payout index; and `0: Int`, vault successor index, unless it is the last claim |

## Cancel, expiry refund, refresh

### Cancel

The owner takes an unfilled box back at any height by spending one of their own boxes beside it. For an
order, an offer and a share mint request, `cancelTx` in `FiStandardSpecBase.scala` builds it.

| Box | Inputs | Outputs | Variables |
|---|---|---|---|
| Order, priced order, lend offer, share mint request | 0 the box; 1 the owner's input, which pays the miner fee | 0 the whole box, value and tokens, at the owner's script, R4 = box id, no R5, stamped `H - 999` or later | `0: Int`, refund index |
| Sale order, priced ask | 0 the ask; 1 the seller's input | The unit, back to the seller | None |

### Expiry refund

From the expiry height on, anyone may send the box back to its owner and keep the fee. A share mint
request has no expiry; only its owner can take it back. These are built inside
`FiStandardOrderSpec.scala`, `FiStandardPricedOrderTermsSpec.scala`, `FiStandardLendOfferSpec.scala` and
`FiStandardAccruedAskSpec.scala`.

| Box | Opens at | Output 0 | Sender keeps |
|---|---|---|---|
| Order, priced order | R4(4) | All tokens at the borrower's script, R4 = box id, no R5, stamped `H - 999` or later | At most R4(5) nanoERG |
| Lend offer | R5(6) | All tokens at the owner's script, R4 = box id, no R5, stamped `H - 999` or later | At most R5(3) nanoERG; nothing if that would leave less than 1,000,000 nanoERG |
| Sale order, priced ask | R5(3) | The unit at the seller's script, R4 = ask id | What is above 1,000,000 nanoERG |

The box is input 0 and carries `0: Int`, the refund index. Nothing is read.

### Refresh

A box more than 525,600 blocks old can be re-created unchanged by anyone, so that it never reaches the
storage-rent age. `refreshTx` in `FiStandardSpecBase.scala` builds the bond's; the others are built inside
`FiStandardSharesSpec.scala` and `FiStandardPotHomeSpec.scala`. The coupon pot has no refresh of its own:
every spend gives it a new creation height, and a bond's refresh can carry it along.

| Box | Sender keeps at most | Value never taken below | Successor's creation height |
|---|---|---|---|
| Bond | 0 nanoERG before maturity, 10,000,000 nanoERG from maturity on | R9(0) + 1,000,000 nanoERG | `H - 999` to `H - 60` |
| Share vault | 10,000,000 nanoERG | 1,000,000 nanoERG, plus the pull fee while it holds the unit | `H - 999` to `H` |
| Settlement (`ZC_Standard_BondVault`) | 10,000,000 nanoERG | 1,000,000 nanoERG | `H - 999` to `H` |

Input 0 is the box, carrying `9: Int`, the successor index. Another box of the sender pays the miner fee.
Output 0 is the successor. Nothing is read.
