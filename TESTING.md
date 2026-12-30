# Offline contract specs

Ported from c-bonds, which took it from the Lithos client's spec harness. You don't need a node,
dust or mainnet. A suite runs in a few seconds and is safe to put in CI.

```bash
sbt test                                                       # everything
sbt "testOnly org.lithosprotocol.sigmafi.specs.harness.*"      # the harness probe
```

The [Lithos integration reference](./docs/LITHOS_SIGMAFI_V2_REFERENCE.md) pins compiled bytes for the
client rewrite. Regenerate its marked block with
`sbt "Test / runMain org.lithosprotocol.sigmafi.specs.bonds.LithosReference --write"`, or verify it with
`--check`. `BondProbeSpec` checks for drift in the default suite. The exporter uses the same offline
V6 context and `ScriptGenerator` as the contract specs; it never contacts a live node.

The ZC Standard set is pinned the same way. `StandardContracts.compile` is the one compile path: the
specs use it, and `ZcStandardReference` writes its output to the trees the CLI loads
(`src/main/resources/zc-standard/contracts.tsv`) and to
[docs/ZC_STANDARD_REFERENCE.md](./docs/ZC_STANDARD_REFERENCE.md). `ZcStandardProbeSpec` fails while either
is stale, and also checks that every cross-contract hash appears in the tree that pins it. After any
change to a `ZC_Standard_*` contract, regenerate both with
`sbt "Test / runMain org.lithosprotocol.sigmafi.specs.bonds.ZcStandardReference --write"`. A comment-only
change leaves them as they are.

The rules behind the method are in [ERGOSCRIPT_TESTING_GENERAL.MD](./ERGOSCRIPT_TESTING_GENERAL.MD)
and [ERGOSCRIPT_RULES_GENERAL.MD](./ERGOSCRIPT_RULES_GENERAL.MD). Both are project-neutral and
shared with c-bonds; anything in this file or the repository takes precedence over them.

## Series pools

The `ZC_Series_*` contracts and their client have twenty suites, signed offline in both markets:

```text
sbt "testOnly *specs.series.* *specs.app.Series*"
```

| Suite | Covers |
|---|---|
| `SeriesMintSpec` | Tree sizes and pins, genesis, counterfeit supply, every term at its bound and one step past it, cancels |
| `SeriesPurchaseSpec` | Fills of plain, priced and guarded orders, bond purchases, average-rate pricing, late inclusion, caps, inflated reserves |
| `SeriesLiquiditySpec` | Direct and resting deposits and redemptions, quote heights, rounding, early redemption, close |
| `SeriesSlotSpec` | Sweeps, pulls, auctions in parts, lots already in the lending currency, 30-token lots |
| `SeriesSaleSpec`, `SalePricesSpec` | A loan through its own sale and the pool's, and the shared table of prices |
| `SeriesRefillSpec` | ERG refills and gifts, oracle checks, loan costs at the oracle price, and a borrower liquidating their own loan through its real rule |
| `SeriesUnitOfferSpec` | Lend offers buying units: the genuine pool, the claim, every slot shown, each loan's cover, the dates, cost with 200 loans, and that no pool operation lowers what a unit repays |
| `SeriesUnitAppSpec` | Units from the CLI: sold to an offer by the batch and redeemed, bought by a person, left out by an offer, and fakes refused |
| `SeriesChecksSpec`, `SeriesShellSpec` | Each contract alone, with one thing wrong at a time, so that no other script refuses in its place |
| `SeriesBatchStallSpec` | A box nobody can serve does not stop a batcher |
| `SeriesRulesSpec` | A second pricing and settlement rule from loan to sweep, rules that allow or refuse everything, and the slot's last resort |
| `SeriesRefreshSpec` | Pool and slot refresh |
| `StorageRentAgeSpec` | Every ZC and series owner check, and series purchases, one block under the storage-rent age and at it. It also covers a pool that old beside an intent or a sweep, and searches the sources for an owner check with no age limit |
| `SeriesLithosOrderSpec` | The protected order: chained checks, sweeps and fills, forged proofs and progress |
| `SeriesAppSpec` | The CLI end to end, also with every transaction landing 3 blocks late |
| `SeriesRenewSpec` | The withdrawal window, the next cycle and its dates, cycle bounds at the mint, every other term unchanged, and closing early |
| `SeriesRenewAppSpec` | A series through a slow default, its window and a second cycle, by hand and by a batcher alone; early closing; what holders are told |
| `SeriesLivePlanSpec` | Signs every step of `sbt livetest-series`, SigUSD and renewing tracks included, in two different orders |

`SeriesMintSpec` fails when the pinned trees or the generated reference stop matching the sources. After an
intended contract change, run:

```text
sbt "Test / runMain org.lithosprotocol.sigmafi.specs.series.SeriesReference --write"
```

## Experimental series pools

These are the earlier `EXP_*` families.


Run `sbt "testOnly *SeriesPool*"` for both families or `sbt "testOnly *ContinuousSeriesPool*"`
for the continuous contracts alone. Each family runs six suites in the standard offline V6
context. Shared checks sign mint, purchases, liquidity, intents, settlement, auctions, refresh
and native-pair ErgoDEX swaps in both markets. The AMM fixture uses a serialized tree and
local reserves. See the guides for the transaction layouts, measured sizes and costs.

- [Cash-only subscriptions](./docs/SERIES_POOLS.md) cover protected fundraising, the SigUSD
  reserve contribution and refunds. A two-loan chain signs early repayment, oracle liquidation,
  a partial sweep, sale, final sweep, reopening at the realized cash price and another loan.
- [Continuous subscriptions](./docs/CONTINUOUS_SERIES_POOLS.md) cover immediate lending,
  discounted entry on both sides of the kink, mixed-family rejection and the cutoff.
  `ContinuousSeriesPoolSlotSpec` signs alternative deposit and sweep orders for the same
  repayment and auction proceeds. The difference in shares is intentional.

Check the [cash-only pins](./docs/SERIES_POOLS_REFERENCE.md) and
[continuous pins](./docs/CONTINUOUS_SERIES_POOLS_REFERENCE.md) with their respective tree registries.
Both mint suites also check the ZC Standard registry.

```text
sbt "Test / runMain org.lithosprotocol.sigmafi.specs.bonds.SeriesPoolReference --check"
sbt "Test / runMain org.lithosprotocol.sigmafi.specs.bonds.ContinuousSeriesPoolReference --check"
```

Use `--write` in place of `--check` to regenerate a family's reference and TSV after an
intentional script change. Changes to shared sources can affect both families.

## Layout

| Path | What |
|---|---|
| `src/main/scala/org/lithosprotocol/sigmafi/mutations/` | the box and transaction API ported from Lithos, including the miner-reward-delay constant in `NodeWallet.scala` |
| `src/test/scala/org/lithosprotocol/sigmafi/specs/harness/` | `ContractSpecBase`, `HarnessProbeSpec` |
| `src/test/scala/org/lithosprotocol/sigmafi/specs/<product>/` | one `<Product>SpecBase` plus one suite per contract |
| `src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/` | `BondSpecBase`; suites for the first-generation bonds, orders, `MaturityLiquidation`, `BondAssetVault`, template verification and collateral conversion |
| `src/test/scala/org/lithosprotocol/sigmafi/specs/bonds/ZcStandard*` | `ZcStandardSpecBase`, which views `StandardContracts.compile` per market (`scripts`, `exchange`, `marketOf`) and builds an order-to-bond `Flow`; suites for the bond, order and vault, the fractional pair, the asks, the lend offer, the Dutch auction pair, the two liquidation rules (`ZcStandardLiquidationSpec`) and the fill and sale guards (`ZcStandardFillGuardSpec`); `ZcStandardProbeSpec` and `ZcStandardReference` for the pins |
| `src/test/scala/org/lithosprotocol/sigmafi/specs/app/` | `SigmaFiAppSpec` (first generation), and `StandardAppSpec` (bond lifecycle) and `StandardExchangeAppSpec` (shares, asks, lend offers, the batch scan) and `StandardOffchainSpec` (the zcs1 off-chain rules: script disclosure, token metadata, share count, face prices and lots, the maturity grid, cover at the fill and the guards as the CLI builds them, packed refunds and liquidations, ranked and chained batch runs, mempool lookups) for the ZC Standard: the CLI's apps end to end, over `FakeNode`, an in-memory chain served as the node's index and wallet JSON, whose transactions keep each input's spending proof and context extension as the node renders them. `StandardSpecSupport` holds the standard specs' world and seeding helpers. `SigmaFiCliSpec` covers argument and shell-line parsing. `LivePlanSpec` checks the live test's plan (`sbt livetest`, see the README), which only runs against a node: every command parses, every variable is found by a step it builds on, no step that may run first can rebind what a transaction reads, and every standard command is exercised |

When copying updates from Lithos or c-bonds, use the local `org.lithosprotocol.sigmafi.mutations`
namespace. `BoxLoader`, `UTXOSelector` and `NotEnoughInputsException` were left behind because they
call the Lithos node API and nothing here needs them.

`HarnessProbeSpec` touches no SigmaFi contract. It checks the harness itself: the mocked context,
offline signing, 6.0 compilation at ErgoTree v3, and that `rejectsAtSigning` really separates a
contract rejection from a transaction that never balanced. If it fails, distrust every other suite.

## How a spec works

There is no mockchain and no interpreter to call. Build boxes as `UTXO`, turn the one under test
into an input, attach context vars, assemble with `TxBuilder`, call `prover.sign`. Signing runs the
interpreter, so a positive is "sign succeeds" and a negative is "sign throws".

**Build one known-good transaction, then perturb exactly one field per negative.** That is the
whole method. If each negative builds its own transaction from scratch, a rejection might come
from an unrelated mistake and the test proves nothing. Give each spending path one scenario case
class and one curried assembler with a default for every field, so a negative names only the field
it changes. c-bonds' `V2SpecBase` (`matchScenario` / `matchTx`) is the worked example.

Use **`rejectsAtSigning`**, not `rejects`. `rejects` cannot tell a contract rejection from a
transaction that never balanced, so a negative with an arithmetic slip passes while proving
nothing. `rejectsAtSigning` splits it: building must succeed, signing must not. Reserve `rejects`
for negatives that genuinely cannot produce a buildable transaction, and say so in the property
name.

## Measuring transaction cost

Set `SIGMAFI_COST` to a file path and run the suite:

```bash
SIGMAFI_COST=costs.tsv sbt test
```

Every transaction a spec accepts appends one tab-separated line: appkit's cost estimate from
signing, the input scripts in order (ZC Standard contracts by name and market, `wallet` for a
public key, `other` for anything unnamed), the data-input and output counts, and the signed size in
bytes. Without the variable nothing is written. The mocked node's `maxBlockCost` is 1,000,000 and
appkit enforces it while signing, so every accepted transaction is already under the reference
node's default per-transaction limit (`maxTransactionCost`, also 1,000,000). Group the lines by
their second column to get the heaviest case of each transaction shape.

## Writing a suite for a SigmaFi contract

1. Add a `<Product>SpecBase extends ContractSpecBase` under `specs/<product>/`.
2. Compile each contract **once per JVM** in its companion object and cache it (see below). Compile
   through the same code path the client uses to deploy, never a spec-local re-derivation, or the
   spec tests a different tree from the deployed one.
3. Give it the identities (`proverWith` over fixed `BigInteger` secrets), the register builders and
   one scenario per spending path.
4. Add a probe for the contract set: ErgoTree v3, the size bit, and that every cross-contract hash
   actually appears in the tree that pins it.

## Things that cost time to rediscover

- **Use the `_v6` node fixtures.** The plain ones report `blockVersion 3`, which compiles ErgoTree
  v2 and rejects every 6.0 feature with `MethodNotFound`. `withCtx` already loads the `_v6` pair;
  `HarnessProbeSpec` fails if that ever changes.
- **Compile each contract once per JVM.** The sigma compiler mutates `_sourceContext` on shared
  AST nodes, so compiling the same script twice throws `can be set only once`. This is also why
  `Test / parallelExecution := false` is in `build.sbt`.
- **`executeFromVar` needs a literal id.** `executeFromVar[SigmaProp](0)` compiles;
  `executeFromVar[SigmaProp](0.toByte)` fails with `Variable executeFromVar not found in
  environment`. The compiler only resolves it when the argument is a constant.
- **appkit 6 sets the size bit itself on v3 trees.** `ctx.compileContract` already yields header
  `0x1b`, so c-bonds' `Kit.sized` is a no-op here. Assert the bit in the probe anyway, because it
  changes every address and every hash a contract compares against.
- **`withReg` is 0-based over the register `Seq`**, so R4 is index 0 and R9 is index 5. `withRegNum`
  takes the register number.
- **Reducing a token amount in an output is a burn.** Pass it in `burn` or `TxBuilder` rejects the
  transaction before the contract runs. Swapping one token for another needs the replacement to
  arrive on a funding input, or Ergo treats it as a mint and only `INPUTS(0).id` is mintable.
- **Fund every transaction.** Inputs must cover outputs plus the fee. A negative that overpays an
  output fails on funding, not on the contract, which is exactly what `rejectsAtSigning` catches.
- **A preHeader is the only way to move HEIGHT** off the mocked context's `123413`. Every maturity
  and expiry boundary needs `buildAt`.
- **Offline signing runs scripts at the context's own height.** appkit 6.0.0's default pre-header has
  `ctx.getHeight`, where a node includes a transaction at `ctx.getHeight + 1` at the earliest. The apps
  plan for the node's `+ 1`, so an app spec that seeds a box at a boundary (a recollateralize wait, an
  expiry) seeds it one block further back than the contract alone would need.
- **Attach context vars in ascending id order.** Offline signing does not care. A live node does,
  because appkit signs them in attachment order and transmits them in `HashMap` order. Exposure is
  exactly two to four variables.
- **`allOf(Coll(...))` evaluates every element.** It builds the collection before testing it, so an
  `isDefined` next to its `.get` in one `allOf` guards nothing. Use a lazy `&&` chain for any
  condition that reads a register or an index off a foreign box. c-bonds shipped exactly this bug:
  cancel died on `None.get` while every negative still passed, because a throw reads as a
  rejection.
- **A template term must never sit in a constant-only expression.** Orders are compiled
  once with sentinel values and stamped by swapping constants. The compiler folds any expression made
  only of constants, so `CONST_DURATION >= 30` became `true` at the sentinel and disappeared: every
  order stamped from that template, a 29-block one included, skipped the check. Write such checks
  against runtime data (`HEIGHT + CONST_DURATION - HEIGHT >= 30`, or a value read off the bond), and
  test the boundary on a *stamped* instance, never only on a direct compile.
- **A named value in ErgoScript is always evaluated**, so a value belonging to one path still runs
  on the other. Laziness has to live *inside* each named condition, not between them.

The bond suites also cover lender-selected fee witnesses on order fills (including zero, negative,
missing, incorrectly typed and unfunded fees), preserving borrower collateral, refunding unused
reserves to the vault on repayment, pinned principal registers, Long maturity/duration arithmetic and
overflow rejection, and settlement R6 Byte markers (0 repayment / 1 liquidation). The conversion
expression reads principal data directly from bond R6(2)/R7. Application tests exercise fee funding,
refund balances, metadata precision and schedules above Int.MaxValue end to end.

## Expression pricing (2026-11-14)

`ZcStandardPricedOrderSpec` signs both principal policies in ERG and SigUSD, including exact
one-unit price boundaries, independent guard/pricing witnesses, immutable non-price fields,
principal records, delayed on-close NAV, fixed principal floors and malformed-policy exits.
`ZcStandardAskSpec` also signs yield-priced units and partial shares. `StandardPricedAppSpec`
exercises both policies/markets through wallet and lend-offer fills, guarded resale with new
issuer origins, metadata, fractional trading, repayment and claims. `ZcStandardProbeSpec` verifies
pinned trees, both issuer hashes and template consistency of the priced order. See
[docs/ZC_STANDARD_PRICING.md](docs/ZC_STANDARD_PRICING.md) for the full interface.

Regenerate the pins before testing a contract change:

```text
sbt "Test / runMain org.lithosprotocol.sigmafi.specs.bonds.ZcStandardReference --write"
sbt "testOnly org.lithosprotocol.sigmafi.specs.bonds.ZcStandard* org.lithosprotocol.sigmafi.specs.app.Standard*"
sbt test
```

These are offline interpreter checks, not proof of live-node admission or a deployment. Existing
live-test flows remain available, but this session does not broadcast transactions or claim the
new priced paths have passed a live run.

Initial pricing validation on 2026-11-14: all 461 tests across 23 suites passed, and CLI help ran successfully.

### Yield margins and live-plan commands

`LivePlanSpec` asserts both pricing policies and maturity modes are covered, with margins, payment
bindings, ask-policy checks and sale-before-repayment ordering. `LivePricingSpec` signs the actual
A/B/E CLI commands over FakeNode and G's offer match, including guarded yield-priced Dutch shares,
then runs the same historical confirmation checks as the live runner. Interpreter pricing specs
cover signed margins before rounding and unchanged floor/guard enforcement. This remains offline
validation: adding the plan does not broadcast transactions or establish live-node evidence.

Yield-margin/live-plan follow-up on 2026-11-14: all 467 tests across 24 suites passed; CLI help and
pinned-reference checks passed. No live-node transactions were broadcast.

## Two-point yields, curve offers, Selective vaults and lots (2026-11-16)

NAV pricing and price margins were removed, so the specs that covered them now cover their
replacements:

- `ZcStandardPricedOrderSpec`: two-point yield orders in ERG and SigUSD, exact to one raw unit, with
  flat, rising and falling lines and both clamps checked against one known price; malformed lines;
  on-close duration; floors, overpayment records and immutable terms as before.
- `ZcStandardAskSpec`: yield asks on units and shares over flat, rising and falling lines, a falling
  yield that leaves an earlier payment short, live-bond-only state checks, floors and continuations.
- `ZcStandardFillGuardSpec`: the guarded yield expression, including a guarded fixed price through a
  10^15 bps yield.
- `ZcStandardLendOfferSpec`: shares are bought only from the Dutch-pair mint, bounded by floor and
  expiry; plain fractional shares are refused; yield-ask purchases replace NAV-ask ones.
- `ZcStandardDutchAuctionSpec`: the eight mint terms and their bounds (expiry, threshold), the seven-long
  vault R7, a Selective pull that pays a 100-unit token in kind and auctions a 99-unit one, and claims
  that wait for the expiry while the lot stays on sale at the floor.
- App specs and `LivePricingSpec`: the CLI's `--yield/--end-yield`, `--curve`, `--vault`, Selective
  delivery and the updated live plan, signed offline.

Not yet covered by dedicated specs: `ZC_Standard_LotAuction` and the lend offer's curve beyond the
live plan's use. Both were checked once with throwaway probes (exact falling price, floor hold, expiry,
refund, cancel, own-currency refusal; curve midpoints, uneven segments, flat ends, the minimum,
ordering and the 20-point limit), which were not committed.

On 2026-11-16 all 488 tests across 26 suites passed. No live-node transactions were broadcast.

## Refresh, window orders, wraps and excess auctions (2026-11-16)

New suites:

- `ZcStandardRefreshSpec`: the paid refresh on the bond (age boundary, the 0.01 ERG bounty and the
  reserve-plus-0.001 floor, every register, token and the script kept, the 60-to-999-block stamp, no
  refresh in the 720 blocks before maturity and again from it), and what a refreshed bond still does
  (recollateralize in the same block, repay, liquidate into a vault naming the refreshed box, be
  claimed). Bond vaults, fractional vaults (holding: the pull fee kept; pulled: the path byte kept)
  and Dutch vaults (every register; a refresh midway through an excess auction leaves its price).
- `ZcStandardWrapSpec`: the receipt mint (3 units, metadata, a bare vault, the request as the only
  input, the fee floor), a stand-in for LithosDex's "owner NFT in any input" rule that is spent beside
  the raw token and never beside the vault or a bond holding the receipt, unwrap by burning all three,
  cancel, and the wrap vault's refresh, alone.
- `ZcStandardLotAuctionSpec`: the lot auction's falling price to one raw unit before, during and after
  the fall in both currencies, the payout's seller and tag, own-currency lots refused, term bounds,
  buys stopping at expiry, tagged refunds, cancels.
- `StandardWindowRefreshWrapAppSpec`: the CLI and app for window orders (options, the default grid
  maturity, a chosen maturity, refusals, a batch match at zcs1's maturity), refreshes (a copy of a bond
  whose borrower is found through its fill, the 60-back stamp, disclosure, a third party's repayment
  after it, the maturity gap, packed vaults, a wrap vault alone), wraps and Dutch excess auctions.
  Refresh properties run the app 600,000 blocks after the mocked height; `prepare` adds a preheader when
  an app's height differs from its context's.

Additions to existing suites: the lend offer's curve (segments exact, breakpoints, flat ends, the
R5(0) floor, ordering, 20 points, odd payloads) and its purchase of a refreshed bond's unit; window
orders in `ZcStandardPricedOrderSpec`; the Dutch excess auction (state 4 at the pull, its price to one
raw unit, no sale at zero, claims at the end of the fall) and the Dutch mint reading a refreshed bond,
live and settled, in `ZcStandardDutchAuctionSpec`; the wrap and curve-order cross-hashes in
`ZcStandardProbeSpec`. The throwaway LotAuction and curve probes are replaced by these.

On 2026-11-16 all 521 tests across 30 suites passed. Costs from `SIGMAFI_COST` are in SigmaBonds.MD,
"Cost and size". No live-node transactions were broadcast.

### Live plan: window orders and the Dutch excess auction (2026-11-17)

The live plan gained track V (a window order filled from the wallet at maturity `V`, a setup variable
600 blocks after the setup; a second matched by a lend offer at zcs1's default maturity; refusals of a
moving yield on a window order and of a maturity outside the window), a Dutch excess auction on bond D
(pull to state 4, a claim refused while it runs, the lot bought, the final claim) and an end check
that no wraps are left. `LivePlanSpec` asserts these paths; `LivePricingSpec` signs the V commands and
D's Dutch request offline. All 524 tests passed. Nothing was broadcast.

## Audit fixes (2026-11-17)

The fixes from an audit that day, whose report is not in the repository, changed the fractional and Dutch mints, the Dutch vault
and the lot auction (and so the lend offer's tree); pins and the reference were regenerated. The existing 524
tests pass unchanged. Each fix was also checked by throwaway probes, not kept in the suite: both mints refuse a
vault R6 of the wrong type or value; a Selective excess sale must leave its fat token (ERG currency) and its
nanoERG (SigUSD currency) and claims then split them, while a Dutch one still sells everything; a lot payout
with an R5 is refused; the client refuses a hand-made share vault naming a genuine bond, and a bond refresh
beside a box younger than its stamp. Dedicated specs for these are listed in the audit report as test cases
to add.

## First live run without mempool chaining (2026-11-17)

A mainnet run with `chain off` (setup at height 1918919) failed ten steps; three causes, all fixed:

- The batch scan paired a lend offer with a share ask it refuses: it never checked that the offer buys shares or
  that their auction lies inside its floor and expiry bounds, which `match-offer` checks. O3 (delivers shares, buys
  none) claimed ask E, so order G went to O1. `StandardExchangeAppSpec` now has the scan list no purchase for three
  refusing offers and exactly one for the offer that accepts the shares; it failed before the fix.
- The test token sits in one box, and each step that spends it leaves the rest in unconfirmed change, which the
  wallet does not list without chaining. Seven token steps spent their three attempts waiting their turn. Waiting
  on other steps' transactions now spends no attempt (up to 20 times); `LivePlanSpec` round-trips the new count.
- G2 and G3 ran while E9, A10 and V10 were in flight; their block reached the index between G2's scan and G3's
  batch run, which then pulled vault A, spent O1 and bound the wrong box as G's share request. Without chaining
  the batch gate now waits until nothing is in flight, and a step that ran makes the gate scan again.

The runner changes are checked only by compiling and the state round trip; the next `chain off` run is their
test. All 524 tests pass. Nothing was broadcast.

## Early extinguish and pull-vault pinning (2026-11-22)

Added offline specs for `ZC_Standard_Bond`'s Extinguish path and `CONST_VAULT_HASH` pinning on both share vaults:

- `ZcStandardBondSpec`: Extinguish in ERG and SigUSD (fixed and on-close) before, at, and after maturity;
  unconstrained outputs; unit held at borrower address satisfying `borrowerAuth` directly and unit held at a
  non-borrower script with a separate borrower co-spend; negatives for lender-only, stranger co-spend,
  borrower without the 3rd unit, partial burns leaving 1 or 2 units alive, wrong R4, reserve != 2, zero-token
  box, and context-var routing isolation (`var 1/3/9`); atomic 1-tx `SaleOrder` collateral-funded buyback +
  Extinguish; atomic 1-tx Extinguish + `WrapVault` unwrap.
- `ZcStandardRefreshSpec`: a refreshed bond extinguishes cleanly.
- `ZcStandardFractionalSpec` and `ZcStandardDutchAuctionSpec`: adversarial `PULL` negatives pairing a live
  bond + `borrowerAuth` (Extinguish hijack) and a fake non-`BondVault` source carrying a valid `Byte` R5,
  proving `CONST_VAULT_HASH` rejects both.
- `ZcStandardProbeSpec`: asserts `CONST_VAULT_HASH` is pinned in both `FractionalVault` and `DutchAuctionVault`,
  and verifies all regenerated pins and `docs/ZC_STANDARD_REFERENCE.md`.
- `StandardAppSpec` and `LivePlanSpec`: end-to-end `extinguish` on ERG and SigUSD bonds (before and at maturity,
  with zero repayment cash and no `BondVault` created), non-borrower and missing-unit refusals, and Track G
  updated to exercise `extinguish`.

All 533 tests across 30 suites pass, with updated cost measurements recorded in `SigmaBonds.MD`. Nothing was
broadcast.

## Liquidations that return excess collateral (2026-12-24)

- `ZcStandardLiquidationSpec`: both rules in both markets. Exact prices through the auction's fall, the opening's bounds,
  the split, the whole and the dust cases, each refused one raw unit short; the borrower's output (script, tag, index,
  currency); two bonds in one transaction; oracle freshness, ratio and rounding. Random bonds then hold the client's own
  arithmetic (`liquidationOf`) to the contracts.
- `ZcStandardLendOfferSpec`: the policy's two new checks, each at its boundary, and a borrower who tries to take a loan and
  liquidate it in the same block.
- `StandardLiquidationAppSpec`: the CLI end to end in both markets. Rewritten on 30 December 2026 for sales in parts (below).
- Specs about the lender's side (share vaults, series slots) use a bond rule or a hand-made vault that hands over the
  whole lot, so they test only their own contracts.

Each condition of the two rules and the policy was removed or loosened in turn, 80 variants, to check that a spec then
fails. All do but one: `ratioBps <= 0` in the oracle rule is redundant, since no collateral is below such a ratio.

## Audit of the changed contracts (2026-12-24)

Each finding has a spec that failed on the old contracts:

| Suite | Added |
|---|---|
| `ZcStandardLiquidationSpec` | A vault whose currency is split over 2 or 80 entries is refused, in a sale, a split and an early split |
| `ZcStandardLendOfferSpec` | The policy takes 30 collateral tokens and refuses 31, and 30 fit a share vault |
| `ZcStandardDutchAuctionSpec` | A settlement in the currency alone opens no auction up to 0.01 ERG, at floors above and below 105% |
| `SeriesSlotSpec`, `SeriesRulesSpec`, `SeriesAppSpec` | Cash lots divided at the pull, with and without a refund, and every way to auction, shave or snatch one refused |
| `SeriesMintSpec` | A series' reserve of 0.005 ERG mints, and one nanoERG less does not |
| `SeriesPurchaseSpec`, `SeriesAppSpec` | A bond whose reserve is one unit under the series' own is refused, on chain and by the client |
| `SeriesLithosOrderSpec`, `StorageRentAgeSpec` | A lead order or a pool one block under the storage-rent age, and at it |

`ContractSpecBase.scriptAllows` runs one input's script alone. Signing cannot reach two of these cases: the SDK refuses to
balance a box that lists a token twice, though the node allows it, and it cannot skip a script as the node does for storage rent.

Each new condition was removed or shifted by one, 36 variants. A spec fails for all but one: `!paysERG` in the Dutch
vault's lot test is redundant, since an ERG vault with no token for sale has nothing thin. All 895 tests pass.

## Token markets without an oracle (2026-12-25)

- `ZcTokenMarketSpec`: the ten token ids and decimals, written out again; what each of the 40 new trees pins, and the templates
  they share with SigUSD. In every market an order takes no other token or bond, a bond is repaid in no other token, and an
  ask is paid in no other token. A share mint takes only its own market's bond, at that bond's repayment, and makes only a
  vault that auctions for its token.
- `TokenMarketAppSpec`: the CLI end to end. Order, fill, repayment and claim in all ten markets. In SigRSV (no decimals) and LIT
  (nine): on-close and expired orders, the maturity auction, splits and unsold collateral, resale for the token, ERG and
  SigUSD, shares sold in part, Selective and Dutch vaults (auctioned, repaid, already in the token, unsold), the warnings, and a refusal by name of everything that needs an oracle.
- The same suite makes orders and a bond by hand on the oracle rule. The client prices neither as SigUSD, and the contract
  refuses an early liquidation even with a fresh oracle.

- `LitLivePlanSpec`: signs every step of `sbt livetest-lit` in two different orders, from the 6 LIT its briefing asks for.

The pins of ERG, SigUSD and the shared contracts are unchanged, line for line.

## Second review (2026-12-25)

- `SecondReviewAppSpec`: malformed offers and orders in a batch scan, offers the client cannot serve, oracle terms the rule
  never fires on, claims on a bond with an unknown rule, the no-oracle warnings on a purchase, a series loan missing from the
  index, and a hand-made vault in a listing. Each failed on the client before its fix.
- `ZcSecondReviewSpec`: the borrower script limit at its boundary in all twelve markets and in priced orders, why it is needed, and
  that the most collateral a bond can hold still returns beside the longest script. The policy refuses a repeated token.
- `ZcOrderShellSpec`: every check `Order` and `PricedOrder` share, broken alone in each. Many of `PricedOrder`'s copies could
  be removed before without a spec failing.
- `ZcExpressionSpec`: the policy, guards and pricing expressions run alone, so the host's checks cannot refuse in their place.
- `ZcCustodySpec`: refreshes, vault pulls, sales and claims, share mints, asks and recollateralizing, each script run alone.

Every operand of every `&&` and `||` in the ZC and series contracts was removed in turn, 1,748 variants. The new specs came from what
survived. 458 still do: most are bounds or conditions another one implies, and they were not proven so one by one. All 1,010 tests pass.

## Series checks, each alone (2026-12-25)

The second review left 92 conditions in five series contracts that could be removed without a spec failing. Another contract, or
the wallet that balances a transaction, refused the same case first.

- `SeriesChecksSpec` runs the mint, the intent and the pool's purchase, deposit and redemption alone: once on a transaction the
  script accepts, then with one thing wrong. Purchases use a series whose policy and pricing rule accept everything.
- `SeriesLithosOrderSpec` does the same for the protected order: its lead, its successor, a swept slot's proof, the beacon, the
  config and the producer's box.

Each of the 92 was removed again. 80 now make a spec fail. The other 12 cannot matter, since another line of the same script, or
the pool's guard, already refuses the case:

| Contract | Conditions |
|---|---|
| `PoolMint` | `terms.size >= 27`, `shares >= 1`, the request is input 0, the slot token is not the currency |
| `BuySecondary` | the ask is not the pool, `rate > 0`, the pool has three tokens |
| `DepositRedeem` | `delta < supply`, `closed` in the last line |
| `LithosOrder` | `size >= 0`, `slots.size == size`, `shares > 0` |

## Every other check, each alone (2026-12-25)

The second review also left 366 conditions outside those five series contracts. Each was removed again, one at a time, with the unchanged
contract run beside it as a control. **185 now make a spec fail. The other 181 are redundant**, listed below by reason. No contract changed. All 1,091 tests pass.

New suites, and what was added to the others:

- `ZcOfferShellSpec`: the lend offer alone. It names no ask, so an ask of any script is used: who vouches for a bond or a share, what is
  delivered, what stays in the box, and the token budgets.
- `SeriesShellSpec`: `FillPrimary`, `SweepSlots` and `RefillErg` each as the script of a pool-shaped box, the pool guard with an operation
  that allows everything, and the bond slot's refresh, pull, release and last resort.
- `ZcOrderShellSpec`, `ZcCustodySpec` and `ZcExpressionSpec`: negative and undefined terms, boxes of the wrong shape, a second token that
  whoever acts first could keep, self-consent, fees and share counts at their bounds, and cases a high price would hide.

**Redundant because the next line reads what is missing.** A script that reads an output, input, token or term that is not there fails, and
a script that fails refuses.

| Contract | Conditions |
|---|---|
| All with a context index | `index < 0` and `index >= size`, on every path |
| Bond, orders, asks, lot, offer, mints, pricing | `tokens.size > 0` before `tokens(0)`; in the bond and orders, of the settlement, the bond and the lender's box |
| `Order`, `PricedOrder` | Under 7 terms or 3 outputs, on a fill. `payload.size > 0` |
| `PricedAsk` | Under 4 terms |
| Share and wrap mints | Under 2 outputs |
| Oracle rule, policy, guards, yield and curve pricing | Too few terms |
| `DutchAuctionVault` | `next.tokens.size > 1` |
| `FillPrimary` | `SELF.tokens.size == 3` |
| `BondSlot` | `holding` in a sweep: in an auction R5 holds bytes, so reading it as a `Byte` fails |

**Redundant because of Ergo's own rules**

| Rule | Conditions |
|---|---|
| A box never holds 0 of a token | `Order`, `PricedOrder`: a principal over 0. Asks: 1 unit left. Offer: `units >= 1`. Share mints: `shares >= 1` |
| A token is minted under the first input's id | Orders and mints: `SELF.id == INPUTS(0).id` |
| A token is minted once | Share vaults: `burned < 0` |
| Heights are never negative | Oracle rule, policy, guards: `created >= 0` |
| A register has one type | One output in two roles that read R4 or R5 differently: asks, offer (payout and continuation), `FillPrimary` (`index >= 3`) |

**Redundant because another condition says it**

| Contract | Condition | What covers it |
|---|---|---|
| Bond | the return is not the settlement | The reserve units would count as returned collateral |
| Orders | `bond.value >= collateralERG`, `bond.value - fee >= 1000000` | `fee >= 0`, and the value over the collateral is at least the fee |
| Orders | the lender's box holds 1 unit | 3 are minted and the bond holds 2 |
| `Order` | `principal.value >= expiryFee` | The value over the fee is at least R4(1), which is not negative |
| `PricedOrder` | the same, and `borrower(1) >= 0` in a token market | Each covers the other. Removing both fails a spec |
| `PricedOrder` | `resolved.size` | The terms from 2 on are equal |
| `PricedOrder` | `payload(0) >= borrower(3)` | The duration is at least one and at most the other |
| `PricedOrder` | both hashes are 32 bytes | They equal a blake2b256 hash |
| Asks | `next < have`, `sold >= 1` | Each covers the other. Removing both fails a spec |
| Offer | terms 11 and 14 and the price in the fee | A reward of 0 is under the 0.002 ERG floor, and the capital check repeats them |
| Offer | `wholeUnits >= 1` | Between 1 and that many units are bought |
| Offer | `budget > 0`, `terms(14) > 0`, `minPercent <= 10000`, `left >= 0` | The reward is under the budget and over the fee floor; the price is within the capital; no box holds a negative amount |
| Offer, `CurveOrder_Pricing` | `points == 0` | No point lies below either |
| Lot, Dutch vault | `!paysERG` | No token has an empty id. In the vault, an ERG lot without tokens has nothing thin |
| Mints | `pullFee <= SELF.value` | What is left covers the mint fee |
| `WrapMint` | the owner's 32 bytes, and the receipt's id and count | A hash equals it. The request is the only input, and its one token goes to the vault |
| Share vaults | `supply(0) >= 1` | `supply(1)` is at least 1 and no larger |
| Share vaults | the source's first token is the bond's | It holds that token, and any left in its proceeds would reach an output |
| Share vaults | `next.value >= SELF.value - pullFee` | It is also at least the source's value over that |
| Share vaults | a claim's payout is not the vault | R4 cannot be both the vault's id and the bond's asset |
| Dutch vault | `liquidated` in `sells`, `began >= 1`, the first token is the currency | The state is 0 first; the start is at most 8 blocks old; the tokens are compared whole |
| Liquidation rules | `erg` beside the box minimum | A bond always holds 0.001 ERG over its reserve, so a debt it does not cover is larger |
| Oracle rule | `early`, twice | The price is read only before maturity, and from then on the split is entered only with the debt covered |
| Oracle rule | `ratioBps <= 0`, `borrower(0) > 0` | No collateral is worth less than nothing |
| Policy, guards | the market is supported | They are compiled for ERG and SigUSD alone |
| Policy | `maxAge > 100000` | The bond's age is at least it and at most 100000 |
| Yield asks, curve | `wholeUnits < 1`, `principal > 0` | The price test then fails |
| Pool guard | the market is not ERG | No token has an empty id |
| `BondSlot` | `start > 0` | The start is at most 8 blocks old |
| `SweepSlots` | `erg` for a cash slot | An ERG cash slot holds its slot token alone |

Two conditions first taken for redundant were not. A lend offer that splits its units must check that the seller's payout is not the delivery,
since a seller can name the mint's script. It must also count its mint terms when it buys shares, which reads none of them.

To repeat this, keep the project's own classes off the main classpath: compiled contracts are cached for the life of a class loader, so
a second removal in one JVM would test the first one's build.

## Renewal and early closing, each check alone (2026-12-27)

Every condition that renewal, early closing, the shorter auctions and their bounds added was removed or moved by one, 39 variants, beside an
unchanged control. 38 make a spec fail. The other is redundant: the mint's lower limit of 30 terms, because the mint reads the last of them and
fails when it is missing. `Renew`'s check that R4 stays is also implied by the guard, and `SeriesRenewSpec` runs the operation alone to hold it.
All 1,114 tests pass.

## Lend offers that buy units, each check alone (2026-12-27)

Every condition of `ZC_Series_UnitClaim`, and those `LendOffer` gained or changed, was removed in turn: 45 variants. All make a spec fail
in `SeriesUnitOfferSpec` or `ZcOfferShellSpec`, after three of them got a sharper case. A 46th condition was redundant and is gone.

**The pool's own terms (same day, after an audit).** `UnitClaim` gained seven limits on a pool's terms and the window fee. Each was removed in turn, and
`SeriesUnitOfferSpec` fails every time. The specs' usual terms had hidden the gap: give a contract that trusts another's terms the worst ones its mint accepts.

**A second audit (same day)** added a least hold, a highest oracle age and room for one more cycle. Removing any fails that spec too. `SeriesBatchStallSpec` holds
that a box nobody can serve does not stop a batcher: it runs a batch as a node would see it, since `FakeChain` drops the inputs of a transaction it refuses.
All 1,163 tests pass.

## Warnings, names and deposit limits (2026-12-29)

No contract changed, only the CLI. `AuctionCheckSpec` holds the warning for collateral that may not sell: which pools can share a transaction, each swap's exact cost, the
buyer's margin, and that a failed read of the pools never blocks an action. `SecondReviewAppSpec` has the warning for shares of token loans. `SeriesAppSpec` and `SeriesRenewAppSpec`
have the pool units' names, the expiry of queued deposits and the 105% opening. **On 2026-12-30 all 1,175 tests across 75 suites passed,** and both sets of pins match the compiler.

## Running suites in parallel

To run suites in parallel, export the classpath once (`sbt "export Test/fullClasspath"`) and give each JVM a part of the suites through
`org.scalatest.tools.Runner -s`. The whole suite takes under two minutes that way with five JVMs.

## New rules for unpaid loans (2026-12-30)

| Suite | Covers |
|---|---|
| `ZcStandardVaultSaleSpec` | A vault on sale, made by hand: the price at each block that matters in ERG, SigUSD, a token with no decimals and one with 9, parts and random splits, thin tokens and NFTs, the end of a sale, buying back, collecting at 110%, the last resort, and repayments with junk in R6 |
| `ZcStandardLiquidationSpec` | Both expressions through the real bond: when a loan is settled, each register and stamp of the vault, the split, and random loans from default to claim. **It reads `contracts/bonds/liquidations` and fails when an expression is added that it does not try for an open R6** |
| `ZcStandardDutchAuctionSpec` | The share vault's price, parts and count, 30 tokens in one box, and pulls from a vault still on sale |
| `SeriesSlotSpec`, `SeriesRulesSpec` | The same for a pool's slot and its rule, and what holds whatever a rule says |
| `SeriesSaleSpec` | A pool's loan through its own sale and the pool's, to the sweep, within 12 hours, and the same outcome for a borrower whoever filled the request |
| `SalePricesSpec` | Every row of `src/main/resources/zc-standard/sale-prices.tsv`, signed against the contract it is about. Clients test against the same file |

`VaultSaleSupport` builds vaults on sale and their purchases. Its expected prices come from `SalePricing`, whose results the first suite also checks against numbers worked out by hand.

**Each check alone.** 222 conditions of the nine contracts were removed or moved in turn. Six cases had no spec and got one. The two that mattered most: a token swapped for as much of a worthless
one, and ERG alone as the collateral of a SigUSD pool, which a looser cash test would have given away. Redundant conditions were dropped, except that `VaultSale` checks that what is left and
what is sold are not negative: Ergo's arithmetic already refuses the overflow that would make them useful.

975 tests passed in the 58 contract suites that day. The CLI followed later (below).

## Audit of the new rules (2026-12-30)

No contract changed. Three suites from the audit:

| Suite | Covers |
|---|---|
| `SaleFuzzAuditSpec` | The three contracts that sell in parts and both liquidation expressions, against models written from their comments. Random lots and bonds, a transaction that just satisfies the model, and up to two changes to it: the script and the model must agree. No expected price comes from `SalePricing`. `AUDIT_FUZZ=20000` runs that many cases for each contract and market |
| `RepaymentAuditSpec` | A repayment with 20 kinds of junk from R6 on, through every contract that collects one. Finding F3 |
| `UnpaidLoanAuditSpec` | Findings F1 and F2: what a pool's creator and a large borrower can do. F1 is fixed, and its spec now holds the refusal. F2 is for clients to limit, so its spec shows what the contracts allow |

**When you give a contract the limits of another's terms, try the highest value the other accepts too, not only the lowest.** F1 passed every spec, since each limit was tried from below alone.

## The CLI on the new rules (2026-12-30)

No contract or pin changed. Every transaction below is signed, which runs every contract in it. **1,261 tests in 82 suites pass offline.** Nothing was run on a node.

| Suite | Covers |
|---|---|
| `StandardLiquidationAppSpec` | A default from start to claim in both markets, also with every transaction landing 7 blocks late: the batcher that starts the sale, parts by share and by amount, a vault followed after it moved, what ends a sale, buying back, collecting at 110% and a block before. NFTs, the start price of early sales, vaults with an unknown rule or junk, and the vault of earlier clients. 100 random loans with random purchases |
| `BackupSaleAppSpec` | The CLI's price for every row of `sale-prices.tsv`, for loans, share vaults and series. Random share vaults and series selling what a loan's sale left, in parts, down to free |
| `AuctionCheckSpec` | The warning at 110%, and a sale in parts through pools that cannot share a transaction. The SigUSD warnings, each at its boundary: the bank, the distance from $1, and a series' share of the pool |
| `LitLivePlanSpec`, `SeriesLivePlanSpec`, `LivePricingSpec` | The three live tests as rewritten: every step of the LIT and series plans, and the main plan's sales |

**Pass every suite by its class name** when running them apart. `ContinuousSeriesPoolSpec.scala` holds suites under other names, and a runner given a class that does not exist
stops before running the rest.
