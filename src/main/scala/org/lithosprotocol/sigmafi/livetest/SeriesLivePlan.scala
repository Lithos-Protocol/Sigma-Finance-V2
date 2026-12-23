package org.lithosprotocol.sigmafi
package livetest

import org.lithosprotocol.sigmafi.standard.Market

/**
 * The live test of series pools alone, with this wallet as creator, depositor, borrower, seller, buyer and batcher.
 * Every transaction of one series spends its pool box, so each track is one chain; tracks run side by side:
 *
 *  - P: the whole life of an ERG series. Four loans: a plain order repaid and swept in one step; one defaulting with
 *    collateral that goes to auction; a window order filled at the series' maturity, defaulting in ERG alone; and a
 *    live bond bought from an ask, repaid, pulled and swept. Deposits direct, resting, protected, refunded and refused.
 *    After maturity an early redemption, the auction, the sweep, a resting redemption and the close.
 *  - Q: a series that collects deposits before its first lending height, then lends once and closes
 *  - X: a series request cancelled before anyone mints it
 *  - U (with `--sigusd`): a SigUSD series,  one loan repaid and one liquidated and auctioned, both on SigUSD collateral,
 *    and the ERG its loans use up bought back
 *
 * What it cannot show live: filling a protected order (a block builder's chain, not a wallet's), a liquidation the
 * oracle forces before maturity (the price would have to move), and the two-year refresh, which is only refused.
 *
 * The setup binds `token`, `T0`, `L` (the first lending height of Q), `K` (the deposit cutoff) and `M` (every
 * series' maturity). The mint needs K at least 30 blocks before M, and pools stop lending 30 blocks before M, so everything
 * up to the cutoff has about 25 blocks; a step that comes too late says so, and its track can be skipped.
 */
class SeriesLivePlan(sigUsd: Boolean) extends LiveScript {
  import Gate._
  import Kind._
  import SeriesLivePlan._

  val name = "SigmaFi series pool live test"
  val defaultFile = "sigmafi-livetest-series"
  val defaultMaturityBlocks = 75
  val leastMaturityBlocks = 60
  val splitBoxes = 8
  val minimumBalance = "5"
  override val minimumSigUsd: Long = if (sigUsd) 2500L else 0L
  def heights(setup: Int, maturityBlocks: Int): Seq[(String, Int)] = Seq("T0" -> setup, "L" -> (setup + LendWait),
    "K" -> (setup + maturityBlocks - CutoffGap), "M" -> (setup + maturityBlocks))
  def briefing(transactions: Int, maturityBlocks: Int): String =
    s"""Loans are 0.1 ERG${if (sigUsd) " and 1 SigUSD" else ""}. At most about ${if (sigUsd) "4 ERG and 18 SigUSD" else "3.5 ERG"} sits in contracts at once, and
       |all of it comes back to this wallet; the cost is the miner fees, about ${transactions + 5} x 0.001 ERG.
       |
       |The series mature $maturityBlocks blocks after the setup and close about 15 blocks later: roughly
       |${((maturityBlocks + 15) * 2 + 30) / 60} hours. Keep it running (`auto`) for the first hour: loans and deposits must land before the
       |cutoff, ${maturityBlocks - CutoffGap} blocks after the setup. Later steps can wait as long as you like.""".stripMargin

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

  private val P = "P series"
  private val Q = "Q opening window"
  private val U = "U SigUSD"

  private val basics = Seq(
    read("R1", "basics", "Pinned series contracts, network and wallet", "info",
      "Prints the pinned contract addresses, the network and this wallet's address.", Seq("Series pool (ERG)", "MAINNET", "Wallet address")),
    read("R2", "basics", "Open series", "series", "Lists every open series on chain, anyone's, with cash, loans and unit price.", Seq("open series")),
    Step("S1", "setup", s"Mint ${LivePlan.TokenAmount} test tokens and split $splitBoxes boxes of ${LivePlan.SplitValue} ERG", Setup, "",
      about = "One wallet transaction: test tokens for collateral the oracle does not price, and separate ERG boxes so the tracks need not share one."))

  private val series = Seq(
    tx("P1", P, "Post series P: 0.8 ERG, matures at M, deposits stop at K",
      s"create-series --capital 0.8 $Terms --auction-opening 300 --auction-floor 200",
      "Posts a mint request holding the seed and the whole supply of the slot token. A default auction falls from 300% to 200% " +
        "of the repayment in 10 blocks; real series run far slower.",
      after = Seq("S1"), binds = Seq(out("seriesP", 0))),
    read("P1l", P, "The request lists", "series --mine", "Shows the request waiting for any batcher.",
      Seq("{seriesP}", "waiting to be minted"), after = Seq("P1")),
    tx("P2", P, "Mint series P (this wallet as batcher)", "mint-series {seriesP}",
      "Mints the units: 0.8 to the creator, the rest locked in the pool, which starts empty. The request's id names the series from now on.",
      after = Seq("P1", "P1l"), binds = Seq(out("poolP", 1)), check = Check.PoolLoans("poolP", 0L)),
    refusal("P2x", P, "Units cannot be redeemed before maturity", "redeem-series {seriesP}",
      "Tries to take the cash out at once, which the CLI must refuse: a series is a closed fund until it matures.",
      "pays out from its maturity", settled = Seq("P2"), gate = Before("M")),
    refusal("P2y", P, "A deposit under the series' smallest is refused", "deposit-series {seriesP} --amount 0.01",
      "Tries a deposit under --min-deposit.", "takes deposits of at least", settled = Seq("P2"), gate = Before("K")),

    // Loan 1: a plain order, repaid early and swept straight from the vault.
    tx("P3", P, "Order 1: borrow 0.1, repay 0.12 at M, 0.2 ERG collateral, oracle rule",
      s"create-order --principal 0.1 --repayment 0.12 --collateral-erg 0.2 $Rule", "An ordinary standard order. Nothing in it mentions a series.",
      after = Seq("S1"), binds = Seq(out("order1", 0))),
    tx("P4", P, "Order 2: the same with 1000 test tokens, to default",
      s"create-order --principal 0.1 --repayment 0.12 --collateral-erg 0.2 --collateral-token {token}:1000 $Rule",
      "Its tokens will have to be auctioned: the series keeps only its lending currency.", after = Seq("S1"), binds = Seq(out("order2", 0))),
    tx("P5", P, "Order 3: a window order, 30 to 1000 blocks, at a 100000% yield",
      s"create-order --principal 0.09 --repayment 0.12 --collateral-erg 0.2 --window 30:1000 --yield 100000 $OracleRule --expires-in 30",
      "The lender picks the maturity, so any series inside the window can fill it at its own.", after = Seq("S1"), binds = Seq(out("order3", 0))),
    tx("P6", P, "Order 4: filled by this wallet, whose bond the series will buy",
      s"create-order --principal 0.1 --repayment 0.12 --collateral-erg 0.2 $Rule", "It becomes an ordinary lender's bond first.",
      after = Seq("S1"), binds = Seq(out("order4", 0))),
    tx("P7", P, "Fill order 4 from the wallet", "fill-order {order4}", "A lender who may want out before maturity.", after = Seq("P6"),
      binds = Seq(out("bond4", 1))),
    tx("P8", P, "An order that pays too little", s"create-order --principal 0.1 --repayment 0.1001 --collateral-erg 0.2 $Rule",
      "Repays almost nothing over what it borrows.", after = Seq("S1"), binds = Seq(out("orderLow", 0))),
    refusal("P8x", P, "The series refuses it and names its price", "lend-series {seriesP} --order {orderLow}",
      "The least repayment covers the rate curve and the loan's fixed costs. The error states it, so a borrower knows what to offer.",
      "for a repayment of at least", after = Seq("P8"), settled = Seq("P2"), gate = Before("K")),
    tx("P8c", P, "Cancel the cheap order", "cancel-order {orderLow}", "Returns its collateral.", after = Seq("P8", "P8x")),

    tx("P9", P, "Lend to order 1", "lend-series {seriesP} --order {order1}",
      "The pool pays the borrower and takes the bond's unit into a slot. This wallet, as batcher, keeps the fill fee.",
      after = Seq("P3"), settled = Seq("P2"), binds = Seq(out("slot1", 0), out("bond1", 1), out("poolP", 3)), check = Check.PoolLoans("poolP", 1L)),
    tx("P10", P, "Deposit 0.3 ERG directly", "deposit-series {seriesP} --amount 0.3",
      "Enters while a loan is out. The price counts the cash and the loan's accrued value, quoted 8 blocks ahead so it stays valid until it confirms.",
      after = Seq("P9"), binds = Seq(out("poolP", 0)), check = Check.PoolLoans("poolP", 1L)),
    tx("P11", P, "Leave a 0.2 ERG deposit for a batcher", "deposit-series {seriesP} --amount 0.2 --queue --batcher-fee 0.002",
      "The offline way in: the order waits with a minimum number of units, and this wallet need not stay online.",
      settled = Seq("P2"), binds = Seq(out("rest1", 0))),
    tx("P12", P, "Fill the resting deposit (this wallet as batcher)", "fill-series-orders {seriesP} {rest1}",
      "Up to 12 orders share one transaction and one price; this fills one.", after = Seq("P10", "P11"), binds = Seq(out("poolP", 1))),
    tx("P13", P, "Lend to order 2", "lend-series {seriesP} --order {order2}", "The loan that will default with tokens in its collateral.",
      after = Seq("P12", "P4"), binds = Seq(out("slot2", 0), out("bond2", 1), out("poolP", 3)), check = Check.PoolLoans("poolP", 2L)),
    tx("P14", P, "Lend to window order 3 at the series' maturity", "lend-series {seriesP} --order {order3}",
      "The pool picks its own maturity M and pays what the borrower's curve asks there.", after = Seq("P13", "P5"),
      binds = Seq(out("slot3", 0), out("bond3", 1), out("poolP", 3)), check = Check.PoolLoans("poolP", 3L)),
    tx("P15", P, "Sell bond 4's unit for 0.1 ERG", "sell {order4} --amount 1 --price 0.1", "An ordinary ask; the seller does not name a buyer.",
      settled = Seq("P7"), binds = Seq(out("ask4", 0))),
    tx("P16", P, "The series buys the bond from the ask", "lend-series {seriesP} --ask {ask4}",
      "The secondary path: the pool checks where the bond came from, then its price and collateral like any new loan.",
      after = Seq("P14", "P15"), binds = Seq(out("slot4", 1), out("poolP", 2)), check = Check.PoolLoans("poolP", 4L)),
    read("P17", P, "The series lists its four loans", "series {seriesP}", "Terms, every loan with its cover, and resting orders.",
      Seq("4 loan(s) not swept", "{slot1}", "{slot4}", "live, cover"), after = Seq("P16")),
    refusal("P17x", P, "A new position cannot be refreshed", "refresh {slot2}", "The storage-rent refresh opens after about two years.",
      "can be refreshed from height", after = Seq("P13")),
    tx("P18", P, "Repay loan 1", "repay {bond1}", "The borrower repays the bond as usual; it does not matter who holds the unit.",
      after = Seq("P9", "P17")),
    tx("P19", P, "Sweep loan 1 straight from the bond vault", "sweep-series {seriesP} {slot1}",
      "Collects the repayment and closes the slot in one step. Anyone may; the batcher keeps the pull and sweep fees.",
      after = Seq("P18", "P16"), binds = Seq(out("poolP", 0)), check = Check.PoolLoans("poolP", 3L)),
    tx("P20", P, "Repay loan 4", "repay {bond4}", "The bond the series bought.", after = Seq("P7", "P17")),
    tx("P21", P, "Pull loan 4's repayment into its slot", "pull-slot {slot4}", "The two-step way, which defaults need: first the payout moves into the slot.",
      after = Seq("P20", "P16"), binds = Seq(out("slot4", 0)), check = Check.SlotState("slot4", 2)),
    tx("P22", P, "Sweep the cash slot", "sweep-series {seriesP} {slot4}", "Then the slot's cash returns to the pool.",
      after = Seq("P21", "P19"), binds = Seq(out("poolP", 0)), check = Check.PoolLoans("poolP", 2L)),

    // Orders that rest, expire and are taken back.
    tx("P23", P, "A resting deposit that expires in 10 blocks", "deposit-series {seriesP} --amount 0.05 --queue --batcher-fee 0.002 --expires-in 10",
      "Set up to be refunded.", settled = Seq("P2"), binds = Seq(out("rest2", 0))),
    refusal("P23x", P, "It cannot be refunded early", "refund-series-order {rest2}", "Until its expiry only its owner can take it back.",
      "it can be refunded from then on", after = Seq("P23"), gate = Unexpired(BoxKind.SeriesOrder, "rest2")),
    tx("P24", P, "Refund the expired deposit", "refund-series-order {rest2}", "Anyone returns it to its owner for the fee.",
      after = Seq("P23", "P23x"), gate = Expired(BoxKind.SeriesOrder, "rest2")),
    tx("P25", P, "A protected deposit", "deposit-series {seriesP} --amount 0.05 --protected",
      "Fills only in a block whose builder proves every loan was live a block before. No wallet can fill one, so it is listed and cancelled.",
      settled = Seq("P2"), binds = Seq(out("guard1", 0))),
    read("P26", P, "The protected deposit lists", "series {seriesP}", "Shows it among the series' resting orders.",
      Seq("{guard1}", "protected deposit"), after = Seq("P25")),
    tx("P27", P, "Cancel the protected deposit", "cancel-series-order {guard1}", "The owner takes it back at any time.", after = Seq("P25", "P26")),
    tx("P28", P, "A protected deposit, Lithos blocks only, expiring in 10 blocks", "deposit-series {seriesP} --amount 0.05 --protected --lithos-only --expires-in 10",
      "Set up to be refunded.", settled = Seq("P2"), binds = Seq(out("guard2", 0))),
    tx("P29", P, "Refund it in a pack", "pack {guard2}", "Series refunds share transactions with every other refund and liquidation.",
      after = Seq("P28"), gate = Expired(BoxKind.SeriesOrder, "guard2")),
    tx("P30", P, "Leave a redemption of 0.1 units, before maturity", "redeem-series {seriesP} --units 0.1 --queue --batcher-fee 0.002 --expires-in 2000",
      "A holder who will be offline at maturity. It fills once every loan is swept.", settled = Seq("P2"), binds = Seq(out("rest3", 0))),
    refusal("P31x", P, "Deposits stop at K", "deposit-series {seriesP} --amount 0.1", "Late money would share the losses with little time to earn.",
      "stopped taking deposits", settled = Seq("P2"), gate = Reached("K")),

    // Maturity.
    tx("P32", P, "Liquidate loans 2 and 3 at maturity", "liquidate {bond2} {bond3}", "Both borrowers defaulted. The standard's own liquidation; the series is not involved.",
      after = Seq("P14"), gate = Reached("M")),
    refusal("P33x", P, "Redeeming now needs --early", "redeem-series {seriesP} --units 0.1", "Two loans are still to be swept, and redeeming now gives them up.",
      "not swept yet", after = Seq("P22"), gate = Reached("M")),
    tx("P33", P, "Redeem 0.01 units early anyway", "redeem-series {seriesP} --units 0.01 --early", "Takes a share of the cash alone and leaves the unswept loans to those who stay.",
      after = Seq("P22", "P33x"), gate = Reached("M"), binds = Seq(out("poolP", 0)), check = Check.PoolLoans("poolP", 2L)),
    tx("P34", P, "Pull loan 2: its auction opens", "pull-slot {slot2}", "Its collateral holds test tokens, so the slot sells it for ERG.",
      after = Seq("P32"), binds = Seq(out("slot2", 0)), check = Check.SlotState("slot2", 1)),
    read("P35", P, "The auction lists with its price", "series {seriesP}", "Shows what a buyer pays now and gets.", Seq("auction:", "buy-slot"), after = Seq("P34")),
    refusal("P35x", P, "An open auction cannot be swept", "sweep-series {seriesP} {slot2}", "The pool takes back only its own currency.",
      "still selling its collateral", after = Seq("P34")),
    tx("P36", P, "Buy the collateral", "buy-slot {slot2}", "The series keeps the repayment and its 5% charge; the rest of the price goes to the borrower in its own output.",
      after = Seq("P34", "P35", "P35x"), binds = Seq(out("slot2", 0)), check = Check.SlotState("slot2", 2)),
    tx("P37", P, "Pull loan 3: all ERG, so it is split at once", "pull-slot {slot3}", "No auction is needed: the series keeps what it is owed, and the borrower gets the rest.",
      after = Seq("P32"), binds = Seq(out("slot3", 0)), check = Check.SlotState("slot3", 2)),
    tx("P38", P, "Sweep both loans together", "sweep-series {seriesP} {slot2} {slot3}", "The last positions return, so the pool holds only cash.",
      after = Seq("P33", "P36", "P37"), binds = Seq(out("poolP", 0)), check = Check.PoolLoans("poolP", 0L)),
    tx("P39", P, "Fill the resting redemption", "fill-series-orders {seriesP} {rest3}", "The order left before maturity pays out now that every loan is swept.",
      after = Seq("P38", "P30"), binds = Seq(out("poolP", 1))),
    tx("P40", P, "Redeem the rest and close the series", "redeem-series {seriesP}", "The last holder takes everything left, and every unit and slot token burns.",
      after = Seq("P39", "P12"), check = Check.TokenGone("seriesP")),

    // A series that opens to deposits first.
    tx("Q1", Q, "Post series Q: 0.3 ERG, lends from height L", s"create-series --capital 0.3 $Terms --auction-opening 300 --auction-floor 200 --lend-from {L}",
      "Collects deposits before any loan, so nobody enters beside a loan they could not price.", after = Seq("S1"), binds = Seq(out("seriesQ", 0))),
    tx("Q2", Q, "Mint series Q", "mint-series {seriesQ}", "Must land before L: a request whose lending height has passed can only be cancelled.",
      after = Seq("Q1"), gate = Before("L"), binds = Seq(out("poolQ", 1)), check = Check.PoolLoans("poolQ", 0L)),
    tx("Q3", Q, "Order 5 for series Q", s"create-order --principal 0.1 --repayment 0.12 --collateral-erg 0.2 $Rule", "An ordinary order.",
      after = Seq("S1"), binds = Seq(out("order5", 0))),
    refusal("Q3x", Q, "Series Q does not lend before L", "lend-series {seriesQ} --order {order5}", "The opening window is a term of the series, checked by its contract.",
      "the series lends from height", after = Seq("Q3"), settled = Seq("Q2"), gate = Before("L")),
    tx("Q4", Q, "Deposit 0.1 ERG", "deposit-series {seriesQ} --amount 0.1", "With no loans out, every unit costs what the first ones did.",
      settled = Seq("Q2"), binds = Seq(out("poolQ", 0))),
    tx("Q5", Q, "Lend from L", "lend-series {seriesQ} --order {order5}", "The first height it may.", after = Seq("Q4", "Q3"), gate = Reached("L"),
      binds = Seq(out("slot5", 0), out("bond5", 1), out("poolQ", 3)), check = Check.PoolLoans("poolQ", 1L)),
    tx("Q6", Q, "Repay loan 5", "repay {bond5}", "Early, at its full repayment.", after = Seq("Q5")),
    tx("Q7", Q, "Sweep without naming a slot", "sweep-series {seriesQ}", "With no ids it takes every loan that is ready.", after = Seq("Q6"),
      binds = Seq(out("poolQ", 0)), check = Check.PoolLoans("poolQ", 0L)),
    tx("Q8", Q, "Redeem and close series Q at M", "redeem-series {seriesQ}", "One holder has every unit, so this closes it.", after = Seq("Q7"),
      gate = Reached("M"), check = Check.TokenGone("seriesQ")),

    tx("X1", "X cancel", "Post a series request", s"create-series --capital 0.1 $Terms --auction-opening 300 --auction-floor 200", "Set up to be cancelled.",
      after = Seq("S1"), binds = Seq(out("seriesX", 0))),
    tx("X2", "X cancel", "Cancel it", "cancel-series {seriesX}", "The seed comes back and the slot token burns.", after = Seq("X1")))

  private val dollar = s"${Market.SigUsdId}"
  private val dollars = Seq(
    tx("U1", U, "Post series U: 10 SigUSD and 0.4 ERG for its loans", s"create-series --market SigUSD --capital 10 --erg-reserve 0.4 $UsdTerms",
      "A SigUSD series pays its loans' boxes, reserves and fees in ERG, so units claim a little of both.", after = Seq("S1"), binds = Seq(out("seriesU", 0))),
    tx("U2", U, "Mint series U", "mint-series {seriesU}", "As P2, on the SigUSD contracts.", after = Seq("U1"), binds = Seq(out("poolU", 1)), check = Check.PoolLoans("poolU", 0L)),
    tx("U3", U, "Order 6: borrow 1 SigUSD, repay 1.10, against 2 SigUSD", s"create-order --market SigUSD --principal 1 --repayment 1.10 --collateral-erg 0.01 --collateral-token $dollar:200 $Rule",
      "SigUSD as its own collateral keeps the test cheap.", after = Seq("S1"), binds = Seq(out("order6", 0))),
    tx("U4", U, "Order 7: the same, to default", s"create-order --market SigUSD --principal 1 --repayment 1.10 --collateral-erg 0.01 --collateral-token $dollar:200 --collateral-token {token}:500 $Rule",
      "With test tokens to auction.", after = Seq("U3"), binds = Seq(out("order7", 0))),
    tx("U5", U, "Lend to order 6", "lend-series {seriesU} --order {order6}", "Pays SigUSD to the borrower and ERG for the loan's boxes.", after = Seq("U3"), settled = Seq("U2"),
      binds = Seq(out("slot6", 0), out("bond6", 1), out("poolU", 3)), check = Check.PoolLoans("poolU", 1L)),
    tx("U6", U, "Deposit 2 SigUSD", "deposit-series {seriesU} --amount 2", "The deposit also brings its units' part of the pool's ERG.", after = Seq("U5"), binds = Seq(out("poolU", 0))),
    tx("U7", U, "Leave a 2 SigUSD deposit for a batcher", "deposit-series {seriesU} --amount 2 --queue --batcher-fee 0.002", "Carries spare ERG for its part; the rest returns with the units.",
      after = Seq("U6"), binds = Seq(out("rest6", 0))),
    tx("U8", U, "Fill it", "fill-series-orders {seriesU} {rest6}", "As P12, on the SigUSD contracts.", after = Seq("U7"), binds = Seq(out("poolU", 1))),
    tx("U9", U, "Lend to order 7", "lend-series {seriesU} --order {order7}", "The loan that will default.", after = Seq("U8", "U4"),
      binds = Seq(out("slot7", 0), out("bond7", 1), out("poolU", 3)), check = Check.PoolLoans("poolU", 2L)),
    tx("U9r", U, "Refill the series' ERG", "refill-series {seriesU}",
      "The series buys ERG while it holds under its 0.7 ERG target. This wallet sells it the difference, for SigUSD at the oracle price plus 2%.",
      after = Seq("U9"), binds = Seq(out("poolU", 0)), check = Check.PoolErg("poolU", 700000000L)),
    refusal("U9x", U, "A full series buys no more", "refill-series {seriesU}", "The target bounds how much SigUSD can turn into ERG.",
      "buys ERG only up to", settled = Seq("U9r"), gate = Before("K")),
    tx("U9g", U, "Give it 0.01 ERG", "refill-series {seriesU} --amount 0.01 --gift", "Anyone may top a series up for nothing, at any time.",
      after = Seq("U9x"), binds = Seq(out("poolU", 0)), check = Check.PoolErg("poolU", 710000000L)),
    tx("U10", U, "Repay loan 6", "repay {bond6}", "Ordinary repayment.", after = Seq("U5", "U9")),
    tx("U11", U, "Sweep loan 6", "sweep-series {seriesU} {slot6}", "SigUSD and the loan's ERG both return.", after = Seq("U10", "U9g"), binds = Seq(out("poolU", 0)), check = Check.PoolLoans("poolU", 1L)),
    tx("U12", U, "Liquidate loan 7 at maturity", "liquidate {bond7}", "The borrower defaulted.", after = Seq("U9"), gate = Reached("M")),
    tx("U13", U, "Pull it: the auction opens", "pull-slot {slot7}", "In a SigUSD series every default is auctioned, since its box always holds some ERG.", after = Seq("U12"),
      binds = Seq(out("slot7", 0)), check = Check.SlotState("slot7", 1)),
    tx("U14", U, "Buy the collateral", "buy-slot {slot7}", "Pays SigUSD for the test tokens and spare ERG; the borrower's surplus is SigUSD.", after = Seq("U13"),
      binds = Seq(out("slot7", 0)), check = Check.SlotState("slot7", 2)),
    tx("U15", U, "Sweep it", "sweep-series {seriesU}", "The last loan returns.", after = Seq("U14", "U11"), binds = Seq(out("poolU", 0)), check = Check.PoolLoans("poolU", 0L)),
    tx("U16", U, "Redeem and close series U", "redeem-series {seriesU}", "Takes the SigUSD and the ERG left.", after = Seq("U15"), check = Check.TokenGone("seriesU")))

  private val last = Seq(
    end("Z1", "no units of an open series", "series --mine", "0 open series"),
    end("Z2", "no open orders", "orders --mine", "No open orders."),
    end("Z3", "no bonds as a borrower", "bonds --mine", "No bonds."),
    end("Z4", "no asks", "asks --mine", "No asks."))

  val steps: Seq[Step] = basics ++ series ++ (if (sigUsd) dollars else Nil) ++ last
}

object SeriesLivePlan {
  /** Blocks from the setup to series Q's first lending height, and from the deposit cutoff to maturity. */
  val LendWait = 15
  val CutoffGap = 35
  private val OracleRule = "--liquidation oracle --ratio 150 --oracle-age 720"
  private val Rule = s"$OracleRule --maturity {M} --exact-maturity --expires-in 30"
  private val Common = "--maturity {M} --exact-maturity --cutoff {K} --rates 5:20:100 --collateral-floor 130 --min-blocks 30 --oracle-age 720 " +
    "--auction-length 10 --auction-expiry 20 --auction-fallback 10 --fill-fee 0.002 --pull-fee 0.002 --sweep-fee 0.002 --mint-fee 0.002 --fee-reserve 0.01"
  private val Terms = s"$Common --min-loan 0.05 --min-deposit 0.05"
  private val UsdTerms = s"$Common --min-loan 1 --min-deposit 1 --erg-target 0.7 --auction-opening 300 --auction-floor 190"
}
