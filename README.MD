# Sigma Finance V2

Sigma Finance V2 is an open standard for decentralized P2P contracts on Ergo.

## SigmaBonds: the ZC Standard

[SigmaBonds.MD](./SigmaBonds.MD) describes the ZC Standard: P2P zero-coupon bonds on any collateral,
with a tradeable bond asset, pluggable liquidation, fractional shares with a Selective or Dutch auction
for liquidated collateral, a lot auction for selling collateral paid in kind, an exchange where a
lender's yield-curve bid buys new and existing bonds, window orders whose lender picks the maturity,
custody wraps for capability tokens, and a paid refresh against storage rent. The contracts are pinned at
commit `1d42206`, after outside reviews, and SigmaFi.app and Lithos Client 1.1.2 use the same pins. Every
contract has offline specs, and the CLI below builds all of it: the bond lifecycle, Selective and Dutch
shares, asks, lots, lend offers, wraps and refreshes, plus a batch scan for the work that pays whoever
runs it. [docs/ZC_STANDARD_OFFCHAIN.md](./docs/ZC_STANDARD_OFFCHAIN.md) sets the off-chain rules
that clients and batchers follow: script disclosure, token names and descriptions, share count, the
maturity grid, batching and defaults.

| Folder (`contracts/bonds/`) | Contracts (`ZC_Standard_*`) |
|---|---|
| `core/` | `Bond`, `BondVault`: the bond and the vault its settlement pays |
| `P2P/` | `Order`, `PricedOrder`, `LendOffer`, `SaleOrder`, `PricedAsk`, `LotAuction`: borrowing, lending and trading |
| `lender-scripts/` | `FractionalMint`, `FractionalVault`, `DutchAuctionMint`, `DutchAuctionVault` (Selective or Dutch): shares |
| `wrappers/` | `WrapMint`, `WrapVault`: custody for capability tokens such as a LithosDex position's owner NFT |
| `liquidations/` | `AuctionLiquidation`, `ERG_SigUSD_Liquidation`, `VaultSale`: when a bond may be liquidated, and how its collateral is sold |
| `policies/` | `ERG_SigUSD_CollateralPolicy`, two-point yield and window-curve pricing, and collateral guards: risk and price policies |

How it works, in brief:

- A fill mints exactly 3 units of the bond asset: 2 stay with the bond, then its vault, and 1
  circulates (or all 3 burn together directly on the bond's extinguish path when the borrower holds
  the circulating unit). The box holding 2 units is always the bond's state box, so one lookup by
  token id finds it, and one check that the asset's minting box was a standard order proves the
  asset genuine. Pullable vaults (`FractionalVault`, `DutchAuctionVault`, and series pools)
  pin `CONST_VAULT_HASH` explicitly.
- A loan is lent and repaid in one asset, so every bond's simple yield to maturity is defined.
- An owner consents by spending one of their own boxes, which must be under four years old. Past that age a box can be
  taken for storage rent without its script running, so it no longer proves who spent it. An order that vouches for a
  bond asset has the same limit.
- Each market (ERG, SigUSD, RSN, LIT, ...) has one address per contract, and all markets share one template
  hash, so the Ergo indexed node lists them directly.
- Nobody has to come back online: mints, pulls, liquidations and expiry refunds are run by anyone for
  a fee the user committed when posting, and anyone refreshes a bond or vault older than two years for
  a 0.01 ERG bounty, before storage rent could take it.

## Series pools

A series is a shared fund that lends at one maturity at a time, and can renew. Lenders deposit ERG or SigUSD for fungible units,
the pool fills standard orders and buys bonds from asks, and holders share what comes back.
[The guide](./docs/ZC_SERIES_POOLS.md) covers the `ZC_Series_*` contracts, prices, commands and limits, and
[the reference](./docs/ZC_SERIES_POOLS_REFERENCE.md) lists every pinned tree. The CLI operates them, and
[a live test](#series-pool-live-test) walks through them: ERG series, SigUSD ones with `--sigusd`, and a renewal with
`--renew`. ERG series have also run on mainnet through SigmaFi.app and the Lithos Client, from mint to close, with loans that
were repaid and one that defaulted.

Each series has its own rate curve, set by `create-series --rates`. A loan pays the average of the curve over the part
of the pool it uses, so `4:10:50` earns about 7% with 80% lent, not 10%. See
[Choosing the rate curve](./docs/ZC_SERIES_POOLS.md#choosing-the-rate-curve) before picking numbers.

### Earlier experiments

The `EXP_*` pool families came first and are kept for comparison. Both fund standard orders and buy whole bonds from asks.
Each pool issues one fungible asset for lenders. Separate slot tokens authenticate its positions.

- [Cash-only subscriptions](./docs/SERIES_POOLS.md) protect an initial fundraising period.
  Deposits can reopen before cutoff when every position has been swept back to cash.
- [Continuous series pools](./docs/CONTINUOUS_SERIES_POOLS.md) can lend immediately and
  accept deposits alongside live loans. Entry prices use discounted face value until
  positions are swept, so settlement timing can shift value between holders and entrants.

Each family has its own ERG and SigUSD pins and signed [offline specs](./TESTING.md#experimental-series-pools),
including a native AMM swap. The CLI does not operate them.

## First generation (`contracts/old/`)

The first-generation contracts are `ZC_Order`, `ZC_OrderOnClose`, `ZC_ERG_Bond`, `ZC_Token_Bond`,
`BondAssetVault` and `MaturityLiquidation`, in `contracts/old/`.
[docs/SIGMABONDS_OLD.md](./docs/SIGMABONDS_OLD.md) describes them. The CLI still serves boxes already on
chain under them through its `--old` commands, but new orders use the ZC Standard only.

## CLI
`SigmaFiCli` runs SigmaBonds against a single Ergo node. It needs no explorer and holds no keys. Boxes
come from the node's extra index (`ergo.node.extraIndex = true`), and the node's wallet signs. Run it
from the repository root. Started without a command it is a shell: the JVM and the node connection
start once, and you type one command per line until `exit`.

```bash
sbt "sigmafi --node http://127.0.0.1:9053 --api-key <key> --wallet-pass <pass>"
```

```text
sigmafi> orders
sigmafi> fill-order <order box id> --fee-reserve 0.05
sigmafi> fill-order <order box id> --fee-reserve 0.05 --send
sigmafi> bonds --old
sigmafi> exit
```

`sigmafi` is an sbt alias for `runMain org.lithosprotocol.sigmafi.app.SigmaFiCli`; given a command, it runs that
one command and exits, so scripts keep working:

```bash
sbt "runMain org.lithosprotocol.sigmafi.app.SigmaFiCli help"
```

**ZC Standard, the default.** Commands build from the pinned trees in
`src/main/resources/zc-standard/contracts.tsv`, never from a fresh compile.
- Look around: `info`, `orders`, `bonds` (oracle ratios, recollateralize timing, and whether each bond
  asset was really minted by a standard order), `claims`, and `sales`: the collateral of unpaid loans on sale
  now, from loans, share vaults and series alike
- Borrower: `create-order` (`--market ERG`, `SigUSD`, or one of ten tokens without a price oracle, listed
  below; maturity or oracle-ratio liquidation; a fixed
  maturity at least 21,600 blocks out snaps to the grid unless `--exact-maturity`; any order
  (maturity or oracle liquidation) accepts optional `--yield <percent> [--end-yield <percent>]` to
  create a `PricedOrder` that prices principal at a simple yield, moving in a straight line to
  `--end-yield` by the order's expiry, while keeping repayment fixed (both fixed and on-close
  maturity); an oracle order carries a fill guard that its contract enforces, at `--ratio` or
  `--fill-ratio`, unless `--no-fill-guard`; `--auction-opening <percent>` sets the price its collateral
  is first offered at after maturity, 300% to 600% of the repayment, by default twice what the collateral is worth; `--window <min>:<max> --yield <cap> [--curve ...]`
  makes a window order, whose lender picks the maturity and pays the principal the borrower's curve
  prices there; up to 30 distinct collateral tokens, which the order contracts enforce, so liquidated settlements fit inside
  `DutchAuctionVault` under Ergo's 4 KB box limit),
  `cancel-order`, `repay [--from-collateral]`, `recollateralize`, `extinguish` (close a live bond at
  any height by burning all 3 bond units with the circulating unit you hold, unlocking collateral
  and the fee reserve without passing full repayment through the vault)
- Lender: `fill-order [--fee-reserve <ERG>] [--maturity <height>]` (default 0.05 ERG, at
  least 0.005; lend offers and series take at most 5% of the repayment;
  a window order's maturity defaults to the earliest grid height in it), `claim`. A fill or purchase
  that would leave a bond under its own oracle ratio is refused unless `--allow-liquidatable`
- Anyone: `liquidate`, which puts an unpaid loan's collateral on sale for its fee reserve, `buy-lot <bond asset>`,
  which buys it at a price that halves every 60 blocks, in parts (`--percent`, `--pay`, `--all`) or by default exactly what
  raises the 110% the lender is owed, after which the borrower gets the rest back, `refund-order`, which returns an expired
  order to its borrower for its expiry fee, `refresh`, which re-creates bonds and vaults more than two
  years old for up to 0.01 ERG each, and `pack`, which refunds expired orders, offers, asks and lots,
  liquidates bonds and refreshes old ones in one transaction with one miner fee
- Markets without a price oracle: RSN, LIT, CYPX, SigRSV, rsBTC, rsFIRO, rsADA, HNS, MEOW and QUACKS. They have
  borrow orders at a fixed repayment, maturity liquidation, Selective and Dutch
  shares whose vaults auction for the token, and resale at a fixed price in the
  token, ERG or SigUSD. Lend offers, series, the oracle rule, guards and yields are refused
  ([rules](./docs/ZC_STANDARD_OFFCHAIN.md#markets-without-a-price-oracle-required))
- Wraps: `wraps`, `wrap <token id>` (a capability token, such as a LithosDex position's owner NFT, goes
  into a vault for a receipt; put the receipt, never the raw token, into orders and asks), `mint-wrap`
  (anyone, for the mint fee), `cancel-wrap`, `unwrap`
- Shares: `shares`, `fractionalize` (Selective by default: collateral the loan's own sale left is auctioned
  only if some item is too thin to split, under 100 raw units; `--vault dutch` always auctions; it starts at
  `--auction-opening`, 110% by default, falls to `--auction-floor`, 80%, and ends at `--auction-expiry`, 180 blocks),
  `mint-shares` and `pull` (anyone, for the fees the owner committed), `buy-lot` (anyone, in parts too), `claim-shares`, `cancel-share-request`
- Lots: `lots`, `sell-lot` (a basket of tokens, and in a token market ERG too, sold whole at a price
  falling from `--opening` to `--floor` and then held), `take-lot`, `cancel-lot`, `refund-lot`
- Asks: `asks` (prices also as a percentage of face), `sell` (a fixed `--price`, or `--yield <percent>
  [--end-yield <percent>]` at a simple block yield that can move in a straight line by the ask's expiry;
  `--price` can also set a floor on a yield ask; `--min-cover` adds a sale guard that stops sales while
  the bond's collateral is thin), `buy`, `cancel-ask`, `refund-ask`
- Lend offers: `offers`, `create-offer` (a minimum yield and an optional `--curve` of up to 20
  `<yield>:<blocks left>` points, a maturity window, a collateral floor, and optionally
  `--deliver-shares` into Selective or Dutch shares), `cancel-offer`, `refund-offer`, and
  `match-offer --order | --ask`, which anyone runs for the offer's batcher fee. An offer's policy buys
  only bonds with the oracle liquidation rule, since it measures their collateral at the oracle price,
  and buys shares only from Selective or Dutch vaults. It also buys units of series pools, counting only loans it would
  buy as bonds, unless created with `--no-pooled-units`.
- `batch` lists every mint, pull, expiry refund, liquidation, refresh and offer match that pays its runner, and
  any box it passes over because it does not disclose a script it names; `batch --run` does the work
  in rounds, packing refunds and liquidations, matching each offer to its best-yield source, and
  scanning again with mempool lookups so fills chain through an offer's continuation. `--send` submits.

Pricing formulas, register layouts, fees, block inclusion and examples are in
[docs/ZC_STANDARD_PRICING.md](./docs/ZC_STANDARD_PRICING.md). Pricing is fixed or yield: NAV pricing
and price margins were removed on 2026-11-16. `PricedAsk` is the generic name of the former `NavAsk`:
renaming it does not change its tree. `PricedOrder` is an additional issuing type; fixed `Order` and
`SaleOrder` remain. Lend offers accept both issuing types; existing offer boxes keep their original
scripts. On 2026-11-16 the bond and its vaults gained the paid refresh, `PricedOrder` the window mode,
and the Dutch vault an excess auction for thin items when the floor is already held, so every pinned
hash downstream of them changed. On 2026-11-22 `ZC_Standard_Bond` gained the Extinguish path (borrower
co-spend + all 3 bond units burned, unconstrained outputs) and `FractionalVault` and `DutchAuctionVault` pinned `CONST_VAULT_HASH` on `PULL`, regenerating all
affected pins and addresses. On 2026-11-24 `ZC_Standard_WrapMint` pinned `vault.value >= SELF.value
- mintFee - 1000000L` so a minter cannot divert the wrap vault's refresh reserve into the receipt
output, regenerating `WrapMint`'s pin and address only.

Every transaction follows the zcs1 off-chain rules in
[docs/ZC_STANDARD_OFFCHAIN.md](./docs/ZC_STANDARD_OFFCHAIN.md). It discloses each script its boxes name
by hash in context variable 64, unless an input or output already carries it, so any batcher can pay
it. A fill names the lender's bond unit `ZC Bond Unit`, with a compact JSON description of
the bond's terms. Shares default to 100 with 6 decimals (1.0 shares is 1% of the bond) and are named
`ZC Bond Shares`, plain, Selective or Dutch. The listings flag anything nonstandard.
`help` lists every option.

**First generation, with `--old`.** `info`, `orders`, `bonds`, `claims`, `fill-order [--batching-fee
<ERG>]`, `claim`, `cancel-order`, `repay` and `liquidate`, as before, for first-generation boxes. Those
bonds' units are named `SigmaFi-ZC-Bond-<first6>`; filling mints two units, one in the bond and one for
the lender.

Every action is a dry run unless you pass `--send`: it is built, signed by the node wallet, and checked
by the node (`/transactions/check`), but never submitted. In the shell `--send` applies only to the
command it is typed with; a `--send` given at launch is ignored. `--node`, `--api-key` and
`--wallet-pass` can also come from `SIGMAFI_NODE`, `SIGMAFI_API_KEY` and `SIGMAFI_WALLET_PASS`. If the
CLI unlocks the wallet for a command, it locks it again afterwards.

### Live test

`sbt livetest` walks the CLI through every ZC Standard command on mainnet. Your node wallet is borrower,
lender, seller, buyer and batcher throughout, so everything except miner fees comes back to it. It
needs about 4 ERG and no SigUSD: loans are 0.1 ERG, at most about 3.2 ERG sits in contracts at once,
and the miner fees come to about 0.08 ERG. A run takes about 115 blocks (roughly 4 hours), since two sales wait
92 blocks for their price to fall to 110%.

**Progress saved before 30 December 2026 belongs to other contracts.** Type `reset` first, or give a new `--state <file>`, in all
three tests.

```bash
sbt "livetest --node http://127.0.0.1:9053 --api-key <key> --wallet-pass <pass>"
```

```text
livetest> plan      the steps, by track
livetest> next      run the next ready step; the first transaction asks for a yes
livetest> auto      run steps as they become ready, waiting for confirmations and heights; Enter pauses
livetest> status
```

Each step is a CLI command line, run in one CLI session, with the box ids earlier steps found filled
in. A setup transaction mints a worthless test token and splits ERG into boxes. The token is
collateral the oracle does not price, which the Dutch auction's lot and the token-collateral paths
need. Where the CLI can, a step builds on transactions still in the mempool (`--mempool`). It waits for
confirmation where the CLI reads the chain's history: an offer or a share request checks a bond asset's
origin, which needs the order spent on chain. A step that fails while what it built on is unconfirmed
runs again once that confirms, and the final report lists those. One that fails while only other steps'
transactions are in flight waits for them without spending an attempt: without chaining, the steps that
spend the test token take turns, one a block, since each leaves the rest in unconfirmed change. A step
whose transaction leaves the mempool unconfirmed has the ids it found undone and runs again, and
`retry failed` re-runs every failed step. Without chaining, the batch run (G2, G3) also waits until
nothing is in flight, since its scan cannot see what unconfirmed transactions make.

The pricing paths include fixed-maturity and on-close yield orders, rising and falling, a curve lend
offer, yield-priced unit resale, partial share sales at a rising yield and guarded yield-priced Dutch
shares; bond D's collateral finds no buyer, and its Dutch vault holds its floor, so its thin lot sells in an excess auction (state 4);
bond C's is bought in small part and its Dutch vault auctions the rest in parts;
track V fills a window order from the wallet at a chosen maturity and another from a lend offer at
zcs1's default; track H starts the sale of a matured bond's collateral, buys part of it and then ends the sale; track L sells lots; track W wraps a test token, mints and unwraps its receipt, cancels a
second wrap, and shows a refresh refused as too early (a refresh opens after two years, so a paid
refresh is covered offline only). Priced-fill checks compare the actual borrower payment (less the expiry
refund) with the bond's recorded principal; ask checks verify the committed yield points. Each check
reads the step's own historical outputs even after later steps spend them. The loans last tens of
blocks, so the yields that leave room for batcher fees run to thousands of percent.
The full coverage matrix is in [the pricing guide](docs/ZC_STANDARD_PRICING.md#live-test-coverage).

Steps also run the listings and check what they show, and run commands the CLI must refuse: a claim
before settlement or during a sale, recollateralizing within 60 blocks, an early maturity liquidation, a refund before
expiry, and an offer facing an undercollateralized order. Progress is saved to `sigmafi-livetest.json`,
so `exit` and starting again resumes. Use a fresh `--state <file>` to exercise the revised pricing
paths from scratch; completed steps in an older progress file are not rerun. Everything printed also goes to `sigmafi-livetest.log`. `cleanup`
lists whatever of the wallet's is still open, and `cleanup run` closes it. Options: `--no-chain`,
`--maturity-blocks <n>` (default 40), `--state <file>`, `--log <file>`. SigUSD loans and offers are not
covered; a SigUSD order and ask are only created and cancelled.

### Series pool live test

`sbt livetest-series` does the same for series pools alone, in the same shell. Your wallet is creator,
depositor, borrower, buyer and batcher. It needs about 5 ERG, locks at most about 4.2 ERG at once (6 and 5 with `--sigusd`), and
costs about 0.05 ERG in miner fees. A run takes about 90 blocks, roughly 3 hours.

```bash
sbt "livetest-series --node http://127.0.0.1:9053 --api-key <key> --wallet-pass <pass>"
```

- **Track P** is the whole life of an ERG series. It makes four loans: one repaid and swept in one step, one
  defaulting with test tokens that return to the borrower, one filled from a window order and defaulting in ERG alone, and one bought from
  an ask. Deposits are direct, resting, refunded and protected. After maturity it redeems early,
  sweeps, fills a resting redemption and closes.
- **Track Q** collects deposits before its first lending height. **Track X** cancels a request. **Track C** closes a series before
  its maturity.
- **Track O** sells a series' units to a lend offer. The match has to land between the deposit cutoff and maturity, so use `auto`
  or stay at the keyboard.
- **Track N** is a series that renews: it opens its withdrawal window, starts a second cycle and takes a deposit in it. Add
  `--renew` to run it. It takes about two and a half days, and you can `exit` in between.
- **Track U** is a SigUSD series with one repaid and one defaulted loan, and a refill of its ERG. Add `--sigusd` to run it and the next two. They need
  25 SigUSD, all of which comes back.
- **Track D** is an ERG series whose loan on SigUSD defaults. Little of it is bought, so once the price is down to 110%, about 3 hours after maturity, the series
  sells the rest itself, in parts.
- **Track S** makes two SigUSD loans of this wallet's own. One is put on sale early by the oracle, the other at maturity, and each is bought in parts.

Keep it running for the first hour: loans and deposits must confirm before the cutoff, 40 blocks after the
setup. The steps after that can wait. Progress is in `sigmafi-livetest-series.json`. The test cannot fill a
protected deposit (only a Lithos miner can), move the oracle's price, or reach a refresh
(two years); those are covered offline.

### LIT market live test

`sbt livetest-lit` tests a market without a price oracle, in LIT. It needs about 3 ERG and 4 LIT, all of which comes back
except about 0.04 ERG in miner fees.

```bash
sbt "livetest-lit --node http://127.0.0.1:9053 --api-key <key> --wallet-pass <pass>"
```

- **Track N** resells a loan in LIT, splits it into Selective shares, sells some of them, then repays and claims.
- **Track T** defaults, and its collateral is bought in parts until its sale ends.
- **Track C** defaults holding enough LIT to be split at once, in one transaction with an expired order's refund.
- **Track D** defaults with no buyer. Its collateral reaches a Dutch vault, which auctions it for LIT.
- **Track X** shows what these markets refuse, and cancels an order.

Most of it takes about 2 hours. The end of track D comes about 3 hours later, once the price of its collateral has fallen
to 110%. You can `exit` and start again then: progress is in `sigmafi-livetest-lit.json`.

## Development
- [ZC Standard reference](./docs/ZC_STANDARD_REFERENCE.md): every standard contract's tree hash, template
  hash and addresses, and each expression's hash, generated from the compiler alongside the pinned trees
  the CLI loads.
- [Lithos integration reference](./docs/LITHOS_SIGMAFI_V2_REFERENCE.md): generated ErgoTrees, template hex,
  hashes, constant registries, box/transaction layouts and the Lithos migration map, for the first
  generation.
- [TESTING.md](./TESTING.md): the offline contract specs, how to write them, and how to measure
  transaction cost.
- `sbt "runMain org.lithosprotocol.sigmafi.client.ContractClient"` prints the first generation's addresses,
  script hashes, liquidation scripts and order templates.
