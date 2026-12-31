package org.lithosprotocol.sigmafi
package livetest

import org.lithosprotocol.sigmafi.standard.Market

/**
 * The live test of a market without a price oracle, in LIT, which has nine decimals. This wallet is borrower, lender,
 * seller, buyer and batcher. Tracks run side by side:
 *
 *  - N: a loan resold in LIT, split into Selective shares, sold in part, then repaid and claimed
 *  - T: a loan that defaults, whose collateral is bought in parts until its sale ends
 *  - C: a loan that defaults with LIT enough in its collateral to be split at once, in a pack with an expired order
 *  - D: a loan that defaults and that nobody buys. Once its price is down to 110%, all its collateral reaches a Dutch vault, which auctions it for LIT
 *  - X: what such a market refuses, and a cancelled order
 *
 * Track D cannot be shortened: the price of bond D's collateral takes 92 blocks to fall from 300% to 110%, so its last steps
 * come about three hours after the rest. Only the sweep of listings waits for it.
 *
 * The setup binds `token`, `T0` and `M` (every fixed maturity).
 */
object LitLivePlan extends LiveScript {
  import Gate._
  import Kind._

  val market: Market = Market.Lit
  val name = "SigmaFi LIT market live test"
  val defaultFile = "sigmafi-livetest-lit"
  val defaultMaturityBlocks = 45
  val leastMaturityBlocks = 30
  val splitBoxes = 8
  val minimumBalance = "3"
  /** 4 LIT: bond C holds 2, and bond T's sale raises 1.21 beside it. */
  override val minimumToken: Option[(Market, Long)] = Some(market -> 4000000000L)
  def heights(setup: Int, maturityBlocks: Int): Seq[(String, Int)] = Seq("T0" -> setup, "M" -> (setup + maturityBlocks))
  def briefing(transactions: Int, maturityBlocks: Int): String =
    s"""Loans are 1 LIT. At most about 0.3 ERG and 3.3 LIT sit in contracts at once. All of it comes back to this wallet;
       |the cost is the miner fees, about ${transactions + 5} x 0.001 ERG.
       |
       |The bonds mature $maturityBlocks blocks after the setup, so most of the run takes about ${(maturityBlocks + 15) * 2 / 60} hours. The rest of
       |track D waits until the price of its collateral is down to 110%, about 3 hours later. You can `exit` until
       |then and start again to finish. `skip D7` gives that part up; `cleanup` later returns its collateral.""".stripMargin

  private def tx(id: String, track: String, title: String, command: String, about: String, after: Seq[String] = Nil,
                 settled: Seq[String] = Nil, gate: Gate = Open, binds: Seq[Bind] = Nil, check: Check = Check.NoCheck): Step =
    Step(id, track, title, Tx, command, after, settled, gate, binds, check = check, about = about)
  private def read(id: String, track: String, title: String, command: String, about: String, expect: Seq[String],
                   after: Seq[String] = Nil, settled: Seq[String] = Nil): Step =
    Step(id, track, title, Read, command, after, settled, expect = expect, about = about)
  private def refusal(id: String, track: String, title: String, command: String, about: String, expect: String,
                      after: Seq[String] = Nil, settled: Seq[String] = Nil, gate: Gate = Open): Step =
    Step(id, track, title, Refusal, command, after, settled, gate, expect = Seq(expect), about = about)
  private def end(id: String, title: String, command: String, expect: String): Step =
    Step(id, "end", title, Read, command, expect = Seq(expect), last = true, about = s"Checks that this wallet has $title.")
  private def out(name: String, i: Int) = Bind(name, i)

  private val N = "N resale, shares"
  private val T = "T own sale"
  private val C = "C split"
  private val D = "D vault auction"
  private val X = "X refusals"

  private val lit = market.token.get.toString
  private val loan = "create-order --market LIT --principal 1 --repayment 1.1"
  private val atM = "--maturity {M} --exact-maturity --expires-in 25"
  private def pct(n: Int): Long = n * LivePlan.SharePct

  val steps: Seq[Step] = Seq(
    read("R1", "basics", "Pinned contracts, network and wallet", "info",
      "Prints the pinned contract addresses, the LIT market's among them.", Seq("Bond (LIT)", "Order (LIT)", "MAINNET", "Wallet address")),
    Step("S1", "setup", s"Mint ${LivePlan.TokenAmount} test tokens and split $splitBoxes boxes of ${LivePlan.SplitValue} ERG", Setup, "",
      about = "One wallet transaction: test tokens for collateral, and separate ERG boxes so the tracks need not share one."),

    // The longest chains before M come first.
    tx("T1", T, "Order T: borrow 1 LIT, repay 1.1 at M, on 0.05 ERG and 500 test tokens", s"$loan --collateral-erg 0.05 --collateral-token {token}:500 $atM",
      "An order under LIT's own contracts. Its notes warn that LIT must be found again before maturity.", after = Seq("S1"), binds = Seq(out("orderT", 0))),
    read("T1l", T, "It lists in LIT", "orders --mine", "Shows the amounts with LIT's nine decimals.", Seq("{orderT}", "borrow:      1 LIT; repay 1.1 LIT"), after = Seq("T1")),
    tx("T2", T, "Fill order T from the wallet", "fill-order {orderT} --fee-reserve 0.005", "Pays 1 LIT to the borrower and makes a bond under LIT's bond contract.",
      after = Seq("T1", "T1l"), binds = Seq(out("bondT", 1))),
    refusal("T2x", T, "Bond T cannot be liquidated before maturity", "liquidate {bondT}", "No oracle prices LIT, so nothing before maturity can trigger a liquidation.",
      "it can be liquidated from then on", after = Seq("T2"), gate = Before("M")),
    refusal("T3x", T, "Nothing is for sale until someone starts the sale", "buy-lot {bondT}", "From maturity anyone may start it, and is paid for that.",
      "starts the sale", after = Seq("T2", "T2x"), gate = Reached("M")),
    tx("T3", T, "Put bond T's collateral on sale", "liquidate {bondT}", "It moves into the lender's vault, which sells it in parts from 300% of the repayment, for LIT.",
      after = Seq("T3x"), binds = Seq(out("saleT", 0)), check = Check.BondVault("saleT", selling = true)),
    read("T3l", T, "The sale lists with its price in LIT", "sales --mine", "All that is left, what ends the sale, and what is raised.",
      Seq("{orderT}", "1.21 LIT ends the sale", "0 LIT of the 1.21 LIT owed"), after = Seq("T3")),
    tx("T4", T, "Buy a tenth of it", "buy-lot {orderT} --percent 10", "Pays about 0.33 LIT for a tenth of the ERG and of the test tokens.", after = Seq("T3l"),
      binds = Seq(out("saleT", 0)), check = Check.BondVault("saleT", selling = true)),
    tx("T5", T, "Buy what ends the sale", "buy-lot {orderT}", "Pays what is missing to 1.21 LIT and takes that share. The borrower gets all the rest back at once.",
      after = Seq("T4"), binds = Seq(out("saleT", 0)), check = Check.BondVault("saleT", selling = false)),
    tx("T6", T, "Claim bond T: 1.21 LIT", "claim {orderT}", "Burns all three bond units and takes the vault.", after = Seq("T5"), check = Check.TokenGone("orderT")),

    tx("D1", D, "Order D: the same loan on 0.05 ERG and 50 test tokens", s"$loan --collateral-erg 0.05 --collateral-token {token}:50 $atM",
      "Its collateral will find no buyer in the loan's own sale.", after = Seq("S1"), binds = Seq(out("orderD", 0))),
    tx("D2", D, "Fill order D from the wallet", "fill-order {orderD} --fee-reserve 0.005", "An ordinary fill.", after = Seq("D1"), binds = Seq(out("bondD", 1))),
    tx("D3", D, "Fractionalize bond D's unit into Dutch shares: from 90% to 70%, halving every 10 blocks, for 20",
      "fractionalize {orderD} --dutch --auction-opening 90 --auction-floor 70 --auction-length 10 --auction-expiry 20",
      "The request sits under LIT's own share mint. The loan's own sale stops at 110%, so this one can go lower.", settled = Seq("D2"), binds = Seq(out("reqD", 0))),
    tx("D4", D, "Mint bond D's shares (this wallet as batcher)", "mint-shares {reqD}", "The vault is the one every market shares, set to auction for LIT.",
      after = Seq("D3"), binds = Seq(out("vaultD", 1))),

    tx("C1", C, "Order C: the same loan on 2 LIT, 0.01 ERG and 20 test tokens",
      s"$loan --collateral-erg 0.01 --collateral-token $lit:2000000000 --collateral-token {token}:20 $atM",
      "Collateral in the loan's own token, more than the debt.", after = Seq("S1"), binds = Seq(out("orderC", 0))),
    tx("C2", C, "Fill order C from the wallet", "fill-order {orderC} --fee-reserve 0.005", "An ordinary fill.", after = Seq("C1"), binds = Seq(out("bondC", 1))),
    tx("K1", C, "Order K, expiring in 10 blocks", s"$loan --collateral-erg 0.01 --duration 400 --expires-in 10", "Set up to be refunded in a pack.",
      after = Seq("S1"), binds = Seq(out("orderK", 0))),
    tx("C3", C, "One transaction: split bond C's collateral at maturity and refund expired order K", "pack {bondC} {orderK}",
      "The bond holds its debt in LIT, so no buyer is needed: 1.21 LIT to the lender, everything else to the borrower.",
      after = Seq("C2", "K1"), gate = Reached("M")),
    tx("C4", C, "Claim bond C: 1.21 LIT", "claim {orderC}", "The lender's part of the split.", after = Seq("C3"), check = Check.TokenGone("orderC")),

    // A repaid loan: no height to meet.
    tx("N1", N, "Order N: on-close, 400 blocks after the fill", s"$loan --collateral-erg 0.05 --duration 400 --expires-in 200",
      "The other kind of maturity these markets have.", after = Seq("S1"), binds = Seq(out("orderN", 0))),
    tx("N2", N, "Fill order N from the wallet", "fill-order {orderN} --fee-reserve 0.005", "An ordinary fill.", after = Seq("N1"), binds = Seq(out("bondN", 1))),
    tx("N3", N, "Sell bond N's unit for 1.05 LIT", "sell {orderN} --amount 1 --market LIT --price 1.05", "A fixed-price ask under LIT's own contract.",
      settled = Seq("N2"), binds = Seq(out("askN", 0))),
    read("N3l", N, "The ask shows what it claims", "asks --mine", "Names the repayment and the collateral, since no oracle can value them, and the price as a share of face.",
      Seq("{askN}", "it repays 1.1 LIT", "no oracle prices LIT", "of face"), after = Seq("N3")),
    tx("N4", N, "Buy it back", "buy {askN}", "Pays LIT to the seller, here the same wallet.", after = Seq("N3", "N3l")),
    tx("N5", N, "Offer the unit for ERG instead", "sell {orderN} --amount 1 --price 0.05", "A claim on a LIT loan may sell for ERG or SigUSD too.",
      after = Seq("N4", "X4"), settled = Seq("N2"), binds = Seq(out("askE", 0))),
    tx("N6", N, "Cancel that ask", "cancel-ask {askE}", "The unit comes back.", after = Seq("N5")),
    tx("N7", N, "Fractionalize the unit into Selective shares", "fractionalize {orderN} --auction-opening 120 --auction-floor 80",
      "The default vault, which auctions only what is too thin to split.", after = Seq("N6"), settled = Seq("N2"), binds = Seq(out("reqN", 0))),
    tx("N8", N, "Mint the shares (this wallet as batcher)", "mint-shares {reqN}", "Locks the unit in a vault that pays in LIT.", after = Seq("N7"),
      binds = Seq(out("vaultN", 1))),
    tx("N9", N, "Sell 40% of the shares for 0.42 LIT", s"sell {reqN} --amount ${pct(40)} --market LIT --price 0.42", "Shares can sell in part.",
      after = Seq("N8"), binds = Seq(out("askS", 0))),
    tx("N10", N, "Buy a quarter of them", s"buy {askS} --amount ${pct(10)}", "The ask goes on with the rest.", after = Seq("N9"), settled = Seq("N8"),
      binds = Seq(out("askS", 1))),
    tx("N11", N, "Cancel the rest of the ask", "cancel-ask {askS}", "The unsold shares come back.", after = Seq("N10")),
    tx("N12", N, "Repay bond N in LIT", "repay {bondN}", "Pays 1.1 LIT to the bond vault and returns the collateral.", after = Seq("N11")),
    tx("N13", N, "Pull the repayment into the share vault", "pull {vaultN}", "A repaid bond opens no auction.", after = Seq("N12", "N8"),
      binds = Seq(out("vaultN", 0)), check = Check.VaultState("vaultN", 0)),
    tx("N14", N, "Claim 25% of the shares", s"claim-shares {reqN} --amount ${pct(25)}", "Pays 0.275 LIT.", after = Seq("N13"), binds = Seq(out("vaultN", 1))),
    tx("N15", N, "Final claim on the shares", "claim-shares {reqN}", "Takes the rest and burns every share.", after = Seq("N14", "N11"),
      check = Check.TokenGone("reqN")),

    refusal("X1", X, "No oracle liquidation", s"$loan --collateral-erg 0.05 --duration 400 --liquidation oracle --ratio 150",
      "A ratio nobody can measure would be a false promise.", "no oracle prices LIT", after = Seq("S1")),
    refusal("X2", X, "No yield pricing", s"$loan --collateral-erg 0.05 --duration 400 --yield 5", "These markets have no priced order.",
      "fixed principal and repayment", after = Seq("S1")),
    refusal("X3", X, "No lend offers", "create-offer --market LIT --capital 2 --yield 5 --collateral-floor 150", "An offer must value the collateral it lends on.",
      "has no price oracle", after = Seq("S1")),
    refusal("X4", X, "No yield asks", "sell {orderN} --amount 1 --market LIT --yield 5", "A claim on a LIT loan sells at a fixed price.",
      "fixed price only", after = Seq("N4"), settled = Seq("N2")),
    tx("X5", X, "An order to cancel", s"$loan --collateral-erg 0.01 --duration 400", "Set up to be cancelled.", after = Seq("S1"), binds = Seq(out("orderX", 0))),
    tx("X6", X, "Cancel it", "cancel-order {orderX}", "The borrower takes the collateral back at any time before a fill.", after = Seq("X5")),

    tx("D7", D, "Put bond D's collateral on sale", "liquidate {bondD}", "As T3. This time nobody buys.",
      after = Seq("D2"), gate = Reached("M"), binds = Seq(out("saleD", 0)), check = Check.BondVault("saleD", selling = true)),
    refusal("D7x", D, "The share vault cannot pull it yet", "pull {vaultD}", "The price must be down to 110% first, so that buyers and the borrower had their turn.",
      "is on sale", after = Seq("D7", "D4")),
    // About three hours later.
    tx("D8", D, "Pull the collateral into the share vault: its auction opens", "pull {vaultD}", "The vault holds no LIT, so it offers everything it has for LIT.",
      after = Seq("D7", "D7x", "D4"), gate = Collectable("saleD"), binds = Seq(out("vaultD", 0)), check = Check.VaultState("vaultD", 1)),
    read("D9", D, "The auction lists with its price in LIT", "shares --mine", "The price falls from 90% of the repayment to 70%.", Seq("AUCTION OPEN", "LIT now"), after = Seq("D8")),
    refusal("D9x", D, "Claims wait for the auction", s"claim-shares {reqD} --amount ${pct(10)}", "Holders get LIT if it sells, so nobody may take the collateral first.",
      "claims wait for it", after = Seq("D8")),
    tx("D9b", D, "Buy half of the vault's lot for LIT", "buy-lot {reqD} --percent 50", "This auction sells in parts too. The shares' token id names it, whatever box it is in.",
      after = Seq("D9", "D9x"), binds = Seq(out("vaultD", 0)), check = Check.VaultState("vaultD", 1)),
    tx("D10", D, "Buy the rest", "buy-lot {reqD}", "This wallet, as buyer, takes the other ERG and test tokens.", after = Seq("D9b"),
      binds = Seq(out("vaultD", 0)), check = Check.VaultState("vaultD", 2)),
    tx("D11", D, "Final claim on bond D's shares, in LIT", "claim-shares {reqD}", "Holders are paid in the loan's currency after all.", after = Seq("D10"),
      check = Check.TokenGone("reqD")),

    end("Z1", "no open orders", "orders --mine", "No open orders."),
    end("Z2", "no bonds", "bonds --mine", "No bonds."),
    end("Z3", "no asks", "asks --mine", "No asks."),
    end("Z4", "no share requests or vaults", "shares --mine", "No share requests or vaults."),
    end("Z5", "nothing left to claim", "claims", "Nothing to claim."))
}
