# FI Standard off-chain rules

The contracts fix what must be true for a box to move. Everything else is decided off-chain: what a
client writes into the boxes it creates, how a batcher finds and serves work, and how a wallet shows
bonds, coupons and shares. This document is that part of the FI Standard. [FI_STANDARD.md](./FI_STANDARD.md)
describes the contracts; [ZC_STANDARD_OFFCHAIN.md](./ZC_STANDARD_OFFCHAIN.md) is the ZC profile this
one follows where it says "as ZC".

There is no CLI or client command for FI in this repo; the lifecycle runner (`FiLive.scala`) follows
the script-disclosure rule below. The rules are what an FI client and batcher must or should do,
taken from the contract headers and code. Where a rule is only a client's choice it is listed under
"Open items".

## What the contracts leave off-chain

| Area | Fixed on-chain | Left off-chain |
|---|---|---|
| Deployment | Each tree pins the hashes of the trees it reads (see "Core and edge in FI" in [FI_STANDARD.md](./FI_STANDARD.md)) | Whether each market's constants agree: see "Deploy-time couplings" |
| Expressions | The liquidation hash (order `CONST_LIQUIDATION_HASH`), the covenant hash (bond `CONST_COVENANT_HASH`), a fill guard hash (order R8), a policy hash (offer R6) | The bytes a spender supplies; which fill guard a covenant order names (the order requires one but pins none) |
| Verification | Origin, state and not-liquidatable checks inside the lend offer | Every other reader (wallet, UI, a direct purchase) runs the recipe in FI_STANDARD.md |
| Coupon pools | The pool a Pay creates; how a pool may be spent | Finding every pool of an asset: pools carry no token, so they are found by the pool script's address and R4, and nothing proves a list is complete |
| Scripts behind hashes | Borrower, owner and seller as blake2b256 of their scripts | Finding the script to pay: **script disclosure** below |
| Token metadata | A unit's EIP-4 R4 and R5 exist and R6 is "0"; a share's R4 to R6 copy its request's R9 | Every name, description and share decimals |
| Share count | 1 ≤ N ≤ 1,000,000,000 | N |
| Schedule and covenant | Each term's range at the fill, and the schedule rules | The terms themselves: coupon, count, offset, period, grace, ratio, cure window, oracle age |
| Fees | 0.1 ERG floors on the expiry fee, the lender fee reserve, the offer's batcher fee and the pull fee; 0.002 ERG on the mint fee; the record bounty constant | Amounts above the floors; the miner fee |
| Heights | Expiries, start within 8 blocks, maturity at least `HEIGHT + 30` (mode 0) or a duration of at least 30 blocks (mode 1) and at most 788,400 blocks after the start, stamp windows, the 720-block pull wait | Expiry lengths, maturities, oracle-age defaults |
| Matching | Each offer requires its own tagged delivery and continuation | Which order or ask each offer takes, matching order and packing |
| Display | Nothing | Units, rates, coupon status, pools found |

## Script disclosure (required)

FI follows the ZC rule as this repository's client writes it (`AppBase.disclose`): a script counts as
already present only when an output of the transaction has it as its script, because the
unconfirmed-transaction lookup omits input ErgoTrees. A transaction that creates a box naming a
borrower, owner or seller by hash puts in **context variable 64 of `INPUTS(0)`** a `Coll[Coll[Byte]]`
holding the ErgoTree bytes of each named script that no output of the transaction (its change output
included) has, and leaves variable 64 out when there is none. Readers resolve a hash from the box's
creating transaction, as described in ZC_STANDARD_OFFCHAIN.md. The FI lifecycle runner (`FiLive.scala`)
writes variable 64 this way, and `FiDisclosureSpec` checks it over the four lifecycle runs.

**Named scripts:**

| Box | Register | Script |
|---|---|---|
| `FI_Standard_Order` | R6 | Borrower |
| `FI_Standard_Bond` | R5 | Borrower (copied from the order) |
| `FI_Standard_LendOffer` | R4 | Owner |
| `FI_Standard_FractionalMint` request | R7, first 32 bytes | Owner |
| `ZC_Standard_SaleOrder`, when a unit is listed there | R4 | Seller |

Batchers need these to build an order's expiry refund, a fill's principal output, a repayment's
collateral return, an offer's delivery and refund, a share mint's share output, and a sale order's
payout and refund. A Refresh or Record breach re-creates a bond without paying the borrower, so it
discloses the borrower's script in variable 64, and a later repayment reads it from there.

**Reserved variables.** No FI contract or expression reads a context variable above 9; the
variables read are 0 to 9 only. Variables 64 to 127 stay reserved for off-chain data.

**Variable order.** The node rebuilds a transaction from its JSON and keeps each input's context
variables in the order the JSON lists them, while a wallet signature covers them in the order the
signer held them, so the two orders must agree; this is observed behaviour, not a contract rule. The
lifecycle runner works around it by signing, reading the order of each input's variables from the
signed transaction's JSON, and signing again with the variables in that order. Inputs that carry two
or more variables: the bond in a Pay (4, 5), Record breach (6, 8), Cure (7, 8), Repayment (1, 2) and
Liquidation (0, 1); the offer in a fill (0, 1) and in a purchase (0 to 5 and 7); a share vault in a
partial claim (0, 1); and `INPUTS(0)` of any transaction that also needs variable 64.

## Batcher actions

Every permissionless action that pays its runner, as coded. (Anyone may also repay a live bond,
keeping nothing back; that pays nothing and is described under "Bond" in
[FI_STANDARD.md](./FI_STANDARD.md).) "Due", "miss", "quiet zone" and "liquidatable" are as in
FI_STANDARD.md. The runner pays the miner fee from its own box unless noted. A transaction lands at
the next height or later, so every "from height X" needs the signer's height checked against the
inclusion height, not the current one.

| Action | Opens and closes | Inputs | Data inputs | Context variables | Runner keeps | Fails when |
|---|---|---|---|---|---|---|
| Record breach | `HEIGHT` in `[due(k), due(k) + grace]` for a checkpoint k with R9(4) < k < R6(8); R9(5) = 0; R6(13) ≥ 1; `HEIGHT < maturity - 720`; outside the coupon quiet zone; not liquidatable | Bond; runner's box | Exactly one oracle pool box: created at or before `HEIGHT`, at most R6(14) blocks old, R4 > 0, R5 ≥ 0 | Bond: 6 `Int` successor index, 8 `Coll[Byte]` covenant bytes | Up to `CONST_RECORD_BOUNTY` (0.5 ERG) of the bond's nanoERG, never taking it under `R9(0) + 1,000,000` | The covenant finds the bond not below its ratio; no fresh oracle box, or two; R6(12) ≤ 0; successor deadline outside `[HEIGHT + R6(13), HEIGHT + R6(13) + 15]`; successor tokens or other fields changed; a pool included but not carried whole |
| Liquidation | From the first block liquidatable: `HEIGHT ≥ maturity`, or `HEIGHT ≥ due(R9(3)) + grace` with that coupon unpaid, or `HEIGHT ≥ R9(5) > 0`; never closes | Bond (pools optional, carried whole) | None | Bond: 0 `Coll[Byte]` `FI_Standard_Liquidation` bytes, 1 `Int` settlement index; no var 3, 4, 6, 7 or 9 | R9(0), at least 0.1 ERG, which also pays the miner fee | Not liquidatable; var 0 not hashing to R8; settlement not at `ZC_Standard_BondVault`, not exactly the bond's tokens, short of value less R9(0), R4 ≠ bond id, R5 ≠ `1`, R6 present, or stamped below `HEIGHT - 15` |
| Bond Refresh | Box created more than 525,600 blocks ago; shut in `[maturity - 720, maturity)`; unless liquidatable, shut in the coupon quiet zone and the cure-deadline zone | Bond; runner's box at least 60 blocks old | None | Bond: 9 `Int` successor index | Nothing before maturity; from maturity, up to 0.01 ERG, never under `R9(0) + 1,000,000` | Successor stamped outside `[HEIGHT - 999, HEIGHT - 60]`; any input younger than the stamp (node rule); R9, tokens or registers changed |
| Pool Refresh | Box created more than 525,600 blocks ago | Pool, the only input at the pool script; runner's box | None | Pool: 9 `Int` successor index | Up to 0.01 ERG, never under 1,000,000 nanoERG | Another pool input; successor tokens or R4 changed, R5 present, stamped outside `[HEIGHT - 999, HEIGHT]` |
| Share vault Refresh | Box created more than 525,600 blocks ago | Share vault; runner's box | None | Vault: 9 `Int` successor index | Up to 0.01 ERG, never under 1,000,000 nanoERG plus the pull fee while holding (1,000,000 after the pull) | Shares burned; tokens or registers changed; stamp outside `[HEIGHT - 999, HEIGHT]`; a token pool included (an ERG pool may ride into the successor, the runner keeping at most its cut) |
| Bond vault Refresh | Box created more than 525,600 blocks ago | `ZC_Standard_BondVault` (pools optional, carried whole) | None | Vault: 9 `Int` successor index | Up to 0.01 ERG, never under 1,000,000 nanoERG | Tokens, R4 or R5 changed, R6 present, stamp outside `[HEIGHT - 999, HEIGHT]`. Re-creates the vault with a creation height the refresher chooses within 999 blocks of the refresh, so after it a share vault pull may have to wait again, for anything from 0 to 720 blocks |
| Absorb | Any height while the share vault holds the unit and is younger than 1,051,200 blocks | Share vault; every pool of the asset; runner's box | None | Vault: 0 `Int` successor index | 1/200 of the pools' nanoERG and of their repayment token, each rounded down | A pool naming another asset; a pool holding any token but the repayment token; a vault 1,051,200 or more blocks old; another share vault in the transaction; successor not exactly vault plus pools less the cut |
| Pull | From the bond vault's creation height + 720, while the share vault holds the unit | Share vault; bond vault; pools (optional); runner's box when pools are in | None | Share vault: 0 `Int` successor index | The pull fee R5(2) (at least 0.1 ERG through the mint), plus the cut on pools | Before the wait; a unit not burned; successor tokens, value or R6 not exact; with pools, a vault 1,051,200 or more blocks old or a foreign pool |
| Order expiry refund | From R4(4) | Order | None | Order: 0 `Int` refund index | The expiry fee R4(5), at least 0.1 ERG | Refund not at the borrower script, R4 ≠ order id, R5 present, tokens changed, value under the order's less the fee, stamped below `HEIGHT - 999`; R4 not 7 to 64 Longs |
| Offer expiry refund | From R5(6) | Offer; runner's box | None | Offer: 0 `Int` refund index | R5(3) nanoERG | Refund not at the owner script, R4 ≠ offer id, R5 present, tokens changed, value under the offer's less R5(3), stamped below `HEIGHT - 999`; R5 length invalid |
| Sale order refund | From the sale order's R5(3) | Sale order; runner's box; no pool | None | Sale order: 0 `Int` refund index | The nanoERG funded above 0.001 ERG | Refund not at the seller script, R4 ≠ ask id, tokens changed; any pool beside it |
| Share mint | Any height while the request exists | The request, as `INPUTS(0)` (the specs spend it alone); no pool | None | None | The mint fee R8(2), at least 0.002 ERG | Request not `INPUTS(0)`; 2N+1 not minted; share output not at the owner script with N shares and R4 to R6 = R9; vault not exactly `((share, N+1), (asset, 1))`, R4 = asset, R5 = `(N, N, pull fee)`, no R6, value 1,000,000 nanoERG plus the pull fee; outputs stamped below `HEIGHT - 1000`; a pool beside it |
| Offer fill of a new bond | `HEIGHT` below the order's R4(4) and the offer's R5(6); the order's own schedule rules at this `HEIGHT` | Order as `INPUTS(0)`; offer | One oracle pool box (the policy; the guard when it reads one) | Order: 1 guard bytes when R8 is set. Offer: 0 `Int` continuation index, 1 `Coll[Byte]` policy bytes; no var 2 or 3 | The batcher fee: R5(3) on an ERG offer, `floor(R5(14) × price / R5(11))` on a token offer, each at least 0.1 ERG | Any order rule; the guard; the policy; the yield test; the R7 bounds; R9(0) ≠ R5(4); delivery not at the owner script with only the unit, R7 = offer id; continuation not tagged; token budget exceeded; the order created 1,051,200 or more blocks before `HEIGHT` |
| Offer purchase of an existing unit | `HEIGHT` below the offer's R5(6) and the ask's expiry; bond live and not liquidatable; D = maturity − `HEIGHT` in `[R5(1), R5(2)]` | Ask; offer; no pool | The bond's 2-unit state box; one oracle pool box | Sale order: 0 `Int` payout index (1 `Int` continuation index absent for the whole unit). Offer: 0 `Int` continuation index, 1 `Coll[Byte]` policy bytes, 2 `Int` ask input index, 3 `Int` bond data-input index, 4 `Coll[Byte]` serialized origin order box, 5 `Int` delivery index, 7 `Int` payout index; var 6 not read | The batcher fee, as above | Origin order 1,051,200 or more blocks old, or not under `CONST_ORDER_HASH`; bond not under `CONST_BOND_HASH` or settled; fewer coupons paid than missed; breach at or past its deadline; payout R5 ≠ 1 or not tagged; yield, policy or bounds |

A batcher can pack independent offer purchases in one transaction (each offer's delivery and
continuation carry its own input id). A new-bond fill and a share mint each mint the id of
`INPUTS(0)`, so each needs its own transaction. Each pool's script reads every input and counts every
input at the pool script, whatever its asset: two bonds may pay in one transaction, each into its own
pool, but two share vaults cannot absorb in one transaction, and different share vaults share a
transaction only when it takes in no pools.

## Builder obligations

Every instruction to builders, wallets, lenders, borrowers and readers in the ten headers:

1. Name as a borrower only a script that only its owner can spend in every instance: P2PK, multisig,
   or a contract whose keys are compiled-in constants. Refuse any other kind of borrower script.
2. Name as a lend offer's owner only such a script; refuse any other kind.
3. Name as a share mint request's owner only such a script; refuse any other kind.
4. Never name `FI_Standard_FractionalMint` or `FI_Standard_FractionalVault` as a borrower hash or an
   owner hash: anyone can instantiate them.
5. Wallets keep the box holding a bond unit out of automatic coin selection for dApp transactions: a
   key-held unit's signature releases every pool spent beside it, with free outputs.
6. Refuse the coupon pool script as a destination for any unit.
7. In a transaction that burns all 3 units, find and include every unspent pool of the asset whose
   tokens are the repayment token or none; a pool holding another token makes the burn fail.
8. In an absorb or a pull, find and include every unspent pool of the bond whose tokens are the
   repayment token or none.
9. Refresh a share vault 1,051,200 or more blocks old before an absorb or a pull that carries pools.
10. Make every input of a bond refresh at least 60 blocks old.
11. Give a lend offer an expiry well inside 1,051,200 blocks.
12. Lenders keep an offer's minimum fill R5(7) above 0.5 ERG / (floor − 100%) worth of the repayment
    asset; to stay whole on the fee reserve too, `(0.5 ERG + R5(4)) / (floor − 100%)`, plus the
    batcher fee on a token offer; on a SigUSD offer, converted at the highest ERG price expected
    before the expiry.
13. Borrowers who want headroom post collateral above the covenant ratio: the fill guard has no
    margin.
14. Readers authenticate a bond asset's issuing `FI_Standard_Order` (created fewer than 1,051,200
    blocks before the height at which it is read) before treating any box under the bond script as a
    bond.
15. Readers treat only a box a genuine bond's Pay created or topped up as a coupon pool; a box made
    by hand at the pool script is spendable by whoever holds the named unit.
16. Share buyers verify the share token (the box whose id it is, the mint request, was spent under
    `FI_Standard_FractionalMint`, exact script and constant, fewer than 1,051,200 blocks after its
    creation height, and was created fewer than 1,051,200 blocks before the height at which it is
    read), take the share count N from that request's R8(0), then verify the bond the shares wrap and
    match its repayment asset to the share vault's.
17. Joint claimants of a share vault agree on the payout destination: whoever supplies the shares
    chooses it.
18. The deployer compiles each constant as the couplings below require.

## Deploy-time couplings

No script can check these. Each market (ERG, SigUSD) is compiled as one set:

- [ ] `FI_Standard_Bond.CONST_VAULT_HASH` = blake2b256 of `ZC_Standard_BondVault`'s tree.
- [ ] `FI_Standard_Bond.CONST_COUPON_VAULT_HASH` = blake2b256 of `FI_Standard_CouponVault`'s tree,
      and `FI_Standard_FractionalVault.CONST_COUPON_VAULT_HASH` the same value.
- [ ] `FI_Standard_Bond.CONST_COVENANT_HASH` = blake2b256 of the serialized
      `FI_Standard_ERG_SigUSD_Covenant` expression.
- [ ] `FI_Standard_Bond.CONST_RECORD_BOUNTY` equals the literal 500000000 in
      `FI_Standard_ERG_SigUSD_CollateralPolicy`'s cover test.
- [ ] `FI_Standard_Bond.CONST_REPAYMENT_TOKEN`, `FI_Standard_Order.CONST_REPAYMENT_TOKEN`,
      `FI_Standard_LendOffer.CONST_REPAYMENT_TOKEN`, `FI_Standard_FractionalVault.CONST_REPAYMENT_TOKEN`
      and `FI_Standard_ERG_SigUSD_CollateralPolicy.CONST_REPAYMENT_TOKEN` name the same asset (empty
      for ERG, SigUSD's id for SigUSD).
- [ ] `FI_Standard_Order.CONST_BOND_HASH` = blake2b256 of that market's bond tree.
- [ ] `FI_Standard_Order.CONST_LIQUIDATION_HASH` and
      `FI_Standard_ERG_SigUSD_CollateralPolicy.CONST_LIQUIDATION_HASH` = blake2b256 of the exact
      `FI_Standard_Liquidation` bytes.
- [ ] `FI_Standard_LendOffer.CONST_ORDER_HASH` names the order compiled with this market's
      `CONST_BOND_HASH` and `CONST_REPAYMENT_TOKEN`; `CONST_BOND_HASH` names that bond.
- [ ] `FI_Standard_LendOffer.CONST_MINT_HASH` = blake2b256 of the `FI_Standard_FractionalMint` tree
      as finally compiled for this market.
- [ ] `FI_Standard_FractionalMint.CONST_FRACTIONAL_VAULT_HASH` = blake2b256 of this market's
      `FI_Standard_FractionalVault` tree.
- [ ] The oracle pool NFT id and the SigUSD id written as literals in the covenant, the fill guard and
      the collateral policy are the same pool and token.

The compiled trees, addresses and hashes are in [FI_STANDARD_REFERENCE.md](./FI_STANDARD_REFERENCE.md),
generated from the trees pinned in `src/main/resources/fi-standard/contracts.tsv`.

## Timing rules for clients

| Rule | Heights | What it means for a builder |
|---|---|---|
| Coupon k payable | From `due(k) - period` to `due(k) + grace - 1`, for k = R9(3) only, while not liquidatable | Pay coupons in order, one per transaction; a Pay at the miss height is refused and the bond is liquidatable |
| Coupon quiet zone | `[m - Q, m)`, m the next unpaid coupon's miss, `Q = max(2, min(720, grace / 2))` | Inside it a Pay must create a new pool rather than spend existing ones. Record breach and Refresh are refused there, so a keeper plans them before it |
| Cure-deadline zone | `[d - C, d)`, d = R9(5), `C = min(720, R6(13) / 2)` | Refresh is refused; Cure, Repayment, Pay and Recollateralize are not |
| Record window | `[due(k), due(k) + grace]`, below `maturity - 720`, outside the coupon zone | A keeper records the checkpoint whose window contains the inclusion height |
| Cure deadline | Set in `[HEIGHT + R6(13), HEIGHT + R6(13) + 15]` by the recorder | Cure and Repayment must land below it; from it the bond is liquidatable |
| Recollateralize | `HEIGHT ≥ R9(6) + 60`; the successor sets R9(6) in `[HEIGHT - 15, HEIGHT]` | Moves land at least 45 blocks apart; Pay, Record breach and Cure leave the clock alone |
| Start | `[HEIGHT - 8, HEIGHT]`, equal to the bond box's creation height | Stamp the bond at its start |
| Maturity | Mode 0 at least `HEIGHT + 30`; mode 1 duration at least 30; at most start + 788,400 | Choose the expiry so a fill still meets the schedule rules at its height |
| First miss | At least `HEIGHT + 30` at the fill; the last miss at maturity - 1 or earlier | An order whose schedule fails at a later fill height cannot be filled then |
| Bond refresh stamp | Successor stamped `[HEIGHT - 999, HEIGHT - 60]`; not in `[maturity - 720, maturity)` | Every input at least 60 blocks old (no output may be stamped below an input's creation height); the clock R9(6), not the stamp, governs Recollateralize |
| Other refresh stamps | Pool, share vault, bond vault: within 1,000 blocks up to `HEIGHT` | Stamp at the inclusion height or below it |
| 15-block windows | Settlement stamped at `HEIGHT - 15` or later; record deadline slack; recollateralize clock | Stamp settlements at the current height; no backdating of the pull wait |
| 999-block windows | Unit at the fill, principal, collateral return, order refund, pool, top-up, offer delivery, continuation and refund, share vault successors and claim continuations: created at `HEIGHT - 999` or later. Share mint outputs: `HEIGHT - 1000` or later | Stamp outputs at the inclusion height |
| Pull wait | `HEIGHT ≥ bond vault creation height + 720` | Absorb every pool before it; a bond vault refresh re-creates the vault with a creation height the refresher chooses within 999 blocks of the refresh, so after a refresh a pull may have to wait again, for anything from 0 to 720 blocks |
| Refresh age | Box created more than 525,600 blocks ago | Refresh bonds, pools, share vaults and bond vaults from then; a bond pays nothing before maturity |
| Storage-rent age | A co-spend authorizing a borrower or owner, a unit's home at a collect, the order a lend offer fills, and the origin order of a unit it buys: created fewer than 1,051,200 blocks before `HEIGHT` | Use a fresh box for a co-spend; move a unit held 1,051,200 or more blocks to a fresh box, and refresh an old share vault, before collecting; an offer cannot buy a unit whose order was posted 1,051,200 or more blocks ago |

Any spend of the bond voids a Pay, Cure or Repayment built on it, and outside the coupon quiet zone
so does a collect of a pool that Pay spends: rebuild against the new box.

## Token metadata and display

What the contracts fix:

- A bond unit's issuing output (`OUTPUTS(0)` of the fill, including an offer's new-bond delivery)
  has R4 and R5 present as `Coll[Byte]` (the EIP-4 name and description) and R6 the UTF-8 "0". A unit
  delivered by an offer's purchase is a new box whose R4 to R6 no contract checks.
- A share token's issuing output has R4, R5 and R6 equal to the three items of the request's R9,
  which the owner chooses when posting the request.

Everything else is open: names, descriptions, the share count N and share decimals. FI has no naming
convention of its own. A wallet showing a unit cannot show uncollected coupons from the unit or the
bond: they sit in pools found by address and R4, unauthenticated.

## Open items

1. FI is not in the CLI. Pool discovery, matching and packing are unimplemented; script disclosure
   is implemented only in the lifecycle runner.
2. Pool discovery: how a client finds every pool of an asset (all unspent boxes at the pool
   script's address, filtered by R4), and how it handles hand-made boxes there. Nothing proves a list
   is complete.
3. Pay strategy: whether a client creates a new pool on every Pay or merges outside the quiet zone.
   Both are valid; merging is refused in the quiet zone.
4. Listing: whether a client collects every pool before listing a unit, and how it shows coupons paid
   during a listing.
5. Fill guards: the order accepts any guard a covenant order names, including one that always
   passes. Whether clients always name `FI_Standard_ERG_SigUSD_FillGuard`, and at what margin, is
   open.
6. Token names and descriptions for FI units and shares, and the share count.
7. Defaults: order and offer expiries, oracle ages, coupon schedules, cure windows, offer bounds.
   Prices and risk terms stay the user's input.
8. Never run on mainnet: `FI_Standard_ERG_SigUSD_FillGuard`, `FI_Standard_ERG_SigUSD_CollateralPolicy`,
   Recollateralize, every refresh, every expiry refund, the order cancel, repayment from collateral,
   a collect at a contract home other than the share vault, and a pull or claim carrying pools (see
   FI_STANDARD_TRANSACTIONS.md).
