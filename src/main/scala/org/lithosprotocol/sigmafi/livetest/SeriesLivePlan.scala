package org.lithosprotocol.sigmafi
package livetest

import org.lithosprotocol.sigmafi.standard.Market

/**
 * The live test of series pools alone, with this wallet as creator, depositor, borrower, seller, buyer and batcher.
 * Every transaction of one series spends its pool box, so each track is one chain; tracks run side by side:
 *
 *  - P: the whole life of an ERG series. Four loans: a plain order repaid and swept in one step; one defaulting with test
 *    tokens beside enough ERG; a window order filled at the series' maturity, defaulting in ERG alone; and a live bond bought
 *    from an ask, repaid, pulled and swept. Deposits direct, resting, protected, refunded and refused.
 *    After maturity an early redemption, the sweep, a resting redemption and the close.
 *  - Q: a series that collects deposits before its first lending height, then lends once and closes
 *  - O: units of a series with a loan out, sold through an ordinary ask to a lend offer once deposits have stopped
 *  - X: a series request cancelled before anyone mints it
 *  - C: a series its only holder closes before maturity
 *  - N (with `--renew`): a series that opens its withdrawal window, starts a second cycle and takes a deposit in it, about
 *    three days in all
 *  - U (with `--sigusd`): a SigUSD series, one loan repaid and one liquidated, both on SigUSD collateral;
 *    and the ERG its loans use up bought back
 *  - D (with `--sigusd`): an ERG series whose loan on SigUSD defaults. Little of it is bought, so once the price is down to
 *    110%, about three hours after M, the series sells the rest itself, in parts
 *  - S (with `--sigusd`): two SigUSD loans of this wallet's own, one put on sale early by the oracle and one at maturity,
 *    each bought in parts for SigUSD
 *
 * What it cannot show live: filling a protected order (a Lithos miner's chain, not a wallet's), and the two-year refresh, which
 * is only refused. Without `--sigusd` no slot auctions anything, since an ERG series takes nothing else as collateral.
 *
 * The setup binds `token`, `T0`, `L` (the first lending height of Q), `K` (the deposit cutoff) and `M` (every
 * series' maturity). The mint needs K at least 30 blocks before M, and pools stop lending 30 blocks before M, so everything
 * up to the cutoff has about 25 blocks; a step that comes too late says so, and its track can be skipped.
 */
class SeriesLivePlan(sigUsd: Boolean, renew: Boolean = false) extends LiveScript {
  import Gate._
  import Kind._
  import SeriesLivePlan._

  val name = "SigmaFi series pool live test"
  val defaultFile = "sigmafi-livetest-series"
  val defaultMaturityBlocks = 75
  val leastMaturityBlocks = 60
  val splitBoxes = 8
  val minimumBalance: String = if (sigUsd) "6" else "5"
  override val minimumToken: Option[(Market, Long)] = if (sigUsd) Some(Market.SigUsd -> 2500L) else None
  def heights(setup: Int, maturityBlocks: Int): Seq[(String, Int)] = Seq("T0" -> setup, "L" -> (setup + LendWait),
    "K" -> (setup + maturityBlocks - CutoffGap), "M" -> (setup + maturityBlocks)) ++
    (if (renew) Seq("NK" -> (setup + RenewLife - RenewGap), "NM" -> (setup + RenewLife), "NE" -> (setup + RenewLife + RenewWindow + RenewSlack)) else Nil)
  def briefing(transactions: Int, maturityBlocks: Int): String =
    s"""Loans are 0.1 ERG${if (sigUsd) " and 1 SigUSD" else ""}. At most about ${if (sigUsd) "5 ERG and 21 SigUSD" else "4.2 ERG"} sits in contracts at once, and
       |all of it comes back to this wallet; the cost is the miner fees, about ${transactions + 5} x 0.001 ERG.
       |
       |The series mature $maturityBlocks blocks after the setup and close about 15 blocks later: roughly
       |${((maturityBlocks + 15) * 2 + 30) / 60} hours. Keep it running (`auto`) for the first hour: loans and deposits must land before the
       |cutoff, ${maturityBlocks - CutoffGap} blocks after the setup. Later steps can wait as long as you like.""".stripMargin +
      (if (!sigUsd) "" else s"""
       |
       |Track D goes on for about 3 more hours, until the price of its loan's collateral is down to 110%.""".stripMargin) +
      (if (!renew) "" else s"""
       |
       |Track N takes about two and a half days: its series matures $RenewLife blocks after the setup, and its withdrawal window then stays
       |open for $RenewWindow more. You can `exit` in between and start again to finish.""".stripMargin)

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
  private val D = "D series auction"
  private val S = "S SigUSD sales"

  private val basics = Seq(
    read("R1", "basics", "Pinned series contracts, network and wallet", "info",
      "Prints the pinned contract addresses, the network and this wallet's address.", Seq("Series pool (ERG)", "MAINNET", "Wallet address")),
    read("R2", "basics", "Open series", "series", "Lists every open series on chain, anyone's, with cash, loans and unit price.", Seq("open series")),
    Step("S1", "setup", s"Mint ${LivePlan.TokenAmount} test tokens and split $splitBoxes boxes of ${LivePlan.SplitValue} ERG", Setup, "",
      about = "One wallet transaction: test tokens for collateral the oracle does not price, and separate ERG boxes so the tracks need not share one."))

  private val series = Seq(
    tx("P1", P, "Post series P: 0.8 ERG, matures at M, deposits stop at K",
      s"create-series --capital 0.8 $Terms",
      "Posts a mint request holding the seed and the whole supply of the slot token. What a defaulted loan's own sale leaves would be " +
        "auctioned from 110% to 80% of the repayment, the default.",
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
      "After a default its ERG covers the debt, so its tokens return to the borrower.", after = Seq("S1"), binds = Seq(out("order2", 0))),
    tx("P5", P, "Order 3: a window order, 30 to 1000 blocks, at a 100000% yield",
      s"create-order --principal 0.09 --repayment 0.12 --collateral-erg 0.2 --window 30:1000 --yield 100000 $OracleRule --expires-in 30",
      "The lender picks the maturity, so any series inside the window can fill it at its own.", after = Seq("S1"), binds = Seq(out("order3", 0))),
    tx("P6", P, "Order 4: filled by this wallet, whose bond the series will buy",
      s"create-order --principal 0.1 --repayment 0.12 --collateral-erg 0.2 $Rule", "It becomes an ordinary lender's bond first.",
      after = Seq("S1"), binds = Seq(out("order4", 0))),
    tx("P7", P, "Fill order 4 from the wallet", "fill-order {order4} --fee-reserve 0.005", "A lender who may want out before maturity.", after = Seq("P6"),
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
      "The offline way in: the order waits about an hour with a minimum number of units, and this wallet need not stay online.",
      after = Seq("P10"), settled = Seq("P2"), binds = Seq(out("rest1", 0))),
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
      "Fills only in a Lithos block whose miner proves every loan was live a block before. No wallet can fill one, so it is listed and cancelled.",
      settled = Seq("P2"), binds = Seq(out("guard1", 0))),
    read("P26", P, "The protected deposit lists", "series {seriesP}", "Shows it among the series' resting orders.",
      Seq("{guard1}", "protected deposit"), after = Seq("P25")),
    tx("P27", P, "Cancel the protected deposit", "cancel-series-order {guard1}", "The owner takes it back at any time.", after = Seq("P25", "P26")),
    tx("P28", P, "A protected deposit that expires in 10 blocks", "deposit-series {seriesP} --amount 0.05 --protected --expires-in 10",
      "Set up to be refunded.", settled = Seq("P2"), binds = Seq(out("guard2", 0))),
    tx("P29", P, "Refund it in a pack", "pack {guard2}", "Series refunds share transactions with every other refund and liquidation.",
      after = Seq("P28"), gate = Expired(BoxKind.SeriesOrder, "guard2")),
    tx("P30", P, "Leave a redemption of 0.1 units, before maturity", "redeem-series {seriesP} --units 0.1 --queue --batcher-fee 0.002 --expires-in 2000",
      "A holder who will be offline at maturity. It fills once every loan is swept.", settled = Seq("P2"), binds = Seq(out("rest3", 0))),
    refusal("P31x", P, "Deposits stop at K", "deposit-series {seriesP} --amount 0.1", "Late money would share the losses with little time to earn.",
      "stopped taking deposits", settled = Seq("P2"), gate = Reached("K")),

    // Maturity.
    tx("P32", P, "Liquidate loans 2 and 3 at maturity", "liquidate {bond2} {bond3}", "Both borrowers defaulted. Each bond holds enough ERG, so its own rule pays the series 110% and returns the rest.",
      after = Seq("P14"), gate = Reached("M")),
    refusal("P33x", P, "Redeeming now needs --early", "redeem-series {seriesP} --units 0.1", "Two loans are still to be swept, and redeeming now gives them up.",
      "not swept yet", after = Seq("P22"), gate = Reached("M")),
    tx("P33", P, "Redeem 0.01 units early anyway", "redeem-series {seriesP} --units 0.01 --early", "Takes a share of the cash alone and leaves the unswept loans to those who stay.",
      after = Seq("P22", "P33x"), gate = Reached("M"), binds = Seq(out("poolP", 0)), check = Check.PoolLoans("poolP", 2L)),
    tx("P34", P, "Pull loan 2: ERG alone, so it is cash at once", "pull-slot {slot2}", "The bond already returned the test tokens and the surplus, so the slot has nothing to sell.",
      after = Seq("P32"), binds = Seq(out("slot2", 0)), check = Check.SlotState("slot2", 2)),
    tx("P37", P, "Pull loan 3", "pull-slot {slot3}", "The same, for a loan whose collateral was ERG alone.",
      after = Seq("P32"), binds = Seq(out("slot3", 0)), check = Check.SlotState("slot3", 2)),
    tx("P38", P, "Sweep both loans together", "sweep-series {seriesP} {slot2} {slot3}", "The last positions return, so the pool holds only cash.",
      after = Seq("P33", "P34", "P37"), binds = Seq(out("poolP", 0)), check = Check.PoolLoans("poolP", 0L)),
    tx("P39", P, "Fill the resting redemption", "fill-series-orders {seriesP} {rest3}", "The order left before maturity pays out now that every loan is swept.",
      after = Seq("P38", "P30"), binds = Seq(out("poolP", 1))),
    tx("P40", P, "Redeem the rest and close the series", "redeem-series {seriesP}", "The last holder takes everything left, and every unit and slot token burns.",
      after = Seq("P39", "P12"), check = Check.TokenGone("seriesP")),

    // A series that opens to deposits first.
    tx("Q1", Q, "Post series Q: 0.3 ERG, lends from height L", s"create-series --capital 0.3 $Terms --lend-from {L}",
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

    tx("X1", "X cancel", "Post a series request", s"create-series --capital 0.1 $Terms", "Set up to be cancelled.",
      after = Seq("S1"), binds = Seq(out("seriesX", 0))),
    tx("X2", "X cancel", "Cancel it", "cancel-series {seriesX}", "The seed comes back and the slot token burns.", after = Seq("X1")))

  // Units sold to a lend offer, between the cutoff and maturity.
  private val O = "O units to an offer"
  private val offered = Seq(
    tx("O1", O, "Post series O: 0.3 ERG", s"create-series --capital 0.3 $Terms", "Its units will be sold like a bond. Offers ask for exactly these auction terms.",
      after = Seq("S1"), binds = Seq(out("seriesO", 0))),
    tx("O2", O, "Mint series O", "mint-series {seriesO}", "As P2.", after = Seq("O1"), binds = Seq(out("poolO", 1)), check = Check.PoolLoans("poolO", 0L)),
    tx("O3", O, "Order 8 for series O", s"create-order --principal 0.1 --repayment 0.12 --collateral-erg 0.2 $Rule", "An ordinary order.",
      after = Seq("S1"), binds = Seq(out("order8", 0))),
    tx("O4", O, "Lend to order 8", "lend-series {seriesO} --order {order8}", "So that the units claim a loan beside the cash.", after = Seq("O3"), settled = Seq("O2"),
      binds = Seq(out("slot8", 0), out("bond8", 1), out("poolO", 3)), check = Check.PoolLoans("poolO", 1L)),
    tx("O5", O, "Sell 0.2 units for 0.2 ERG", "sell {seriesO} --amount 200000000 --price 0.2", "The same ask a bond is sold with.",
      settled = Seq("O2"), binds = Seq(out("askO", 0))),
    tx("O6", O, "A lend offer of 0.3 ERG that takes pooled units", "create-offer --capital 0.3 --yield 1 --collateral-floor 130 --oracle-age 720 --fee-reserve 0.005 --batcher-fee 0.002",
      "Offers take them unless their lender says no.", after = Seq("S1"), binds = Seq(out("offerO", 0))),
    refusal("O7x", O, "It buys no units while deposits are open", "match-offer {offerO} --ask {askO}", "Until the cutoff a new deposit would share the interest of loans already made.",
      "from the deposit cutoff", after = Seq("O5", "O6"), settled = Seq("O4"), gate = Before("K")),
    tx("O7", O, "Match the offer with the ask, from K and before M", "match-offer {offerO} --ask {askO}",
      "The offer's contract proves the pool, its cash and its loan, and pays by its own yield. The units go to the offer's owner, this wallet.",
      after = Seq("O7x"), gate = Reached("K"), binds = Seq(out("offerO", 2))),
    tx("O8", O, "Cancel what is left of the offer", "cancel-offer {offerO}", "Returns the capital it did not spend.", after = Seq("O7")),
    tx("O9", O, "Repay loan 8", "repay {bond8}", "Before M.", after = Seq("O7", "O4")),
    tx("O10", O, "Sweep it", "sweep-series {seriesO}", "The pool holds only cash.", after = Seq("O9"), binds = Seq(out("poolO", 0)), check = Check.PoolLoans("poolO", 0L)),
    tx("O11", O, "Redeem and close series O at M", "redeem-series {seriesO}", "Units an offer bought redeem as any others.", after = Seq("O10"),
      gate = Reached("M"), check = Check.TokenGone("seriesO")))

  // A series ended by its only holder.
  private val C = "C close early"
  private val early = Seq(
    tx("C1", C, "Post series C", s"create-series --capital 0.1 $Terms", "A series nobody else will join.",
      after = Seq("S1"), binds = Seq(out("seriesC", 0))),
    tx("C2", C, "Mint series C", "mint-series {seriesC}", "As P2.", after = Seq("C1"), binds = Seq(out("poolC", 1)), check = Check.PoolLoans("poolC", 0L)),
    tx("C3", C, "Close it before maturity", "close-series {seriesC}", "Whoever holds every unit of a series with no loan out may end it at any height.",
      settled = Seq("C2"), check = Check.TokenGone("seriesC")))

  private val N = "N renewal"
  private val renewal = Seq(
    tx("N1", N, "Post series N, which renews", s"create-series --capital 0.1 $RenewTerms", "Its cycle is the shortest the mint allows with these terms.",
      after = Seq("S1"), binds = Seq(out("seriesN", 0))),
    tx("N2", N, "Mint series N", "mint-series {seriesN}", "As P2.", after = Seq("N1"), binds = Seq(out("poolN", 1)), check = Check.PoolLoans("poolN", 0L)),
    read("N3", N, "It says when holders can leave", "series {seriesN}", "The next date to leave, what staying means and the longest lock.",
      Seq("the next date to leave is height {NM}", "do nothing and your units stay in"), after = Seq("N2")),
    refusal("N4x", N, "It cannot renew before maturity", "renew-series {seriesN}", "Loans still have to mature.", "the series runs until height",
      settled = Seq("N2"), gate = Before("NM")),
    tx("N4", N, "Open the withdrawal window", "renew-series {seriesN}", "Anyone may, once every loan is settled. The series pays the sender its sweep fee.",
      after = Seq("N2", "N4x"), gate = Reached("NM"), binds = Seq(out("poolN", 0)), check = Check.PoolLoans("poolN", 0L)),
    refusal("N5x", N, "The next cycle waits for the window", "renew-series {seriesN}", "Holders get the whole window to leave.", "the withdrawal window is open until",
      after = Seq("N4"), gate = Before("NE")),
    tx("N5", N, "Start the next cycle", "renew-series {seriesN}", "Maturity and cutoff move one cycle on. The units stay the same.",
      after = Seq("N4", "N5x"), gate = Reached("NE"), binds = Seq(out("poolN", 0)), check = Check.PoolLoans("poolN", 0L)),
    tx("N6", N, "Deposit 0.1 ERG in the second cycle", "deposit-series {seriesN} --amount 0.1", "Deposits are open again.",
      settled = Seq("N5"), binds = Seq(out("poolN", 0)), check = Check.PoolLoans("poolN", 0L)),
    tx("N7", N, "Close it", "close-series {seriesN}", "This wallet holds every unit.", settled = Seq("N6"), check = Check.TokenGone("seriesN")))

  private val dollar = s"${Market.SigUsdId}"
  private val dollars = Seq(
    tx("U1", U, "Post series U: 10 SigUSD and 0.4 ERG for its loans", s"create-series --market SigUSD --capital 10 --erg-reserve 0.4 $UsdTerms",
      "A SigUSD series pays its loans' boxes, reserves and fees in ERG, so units claim a little of both.", after = Seq("S1"), binds = Seq(out("seriesU", 0))),
    tx("U2", U, "Mint series U", "mint-series {seriesU}", "As P2, on the SigUSD contracts.", after = Seq("U1"), binds = Seq(out("poolU", 1)), check = Check.PoolLoans("poolU", 0L)),
    tx("U3", U, "Order 6: borrow 1 SigUSD, repay 1.10, against 2 SigUSD", s"create-order --market SigUSD --principal 1 --repayment 1.10 --collateral-erg 0.01 --collateral-token $dollar:200 $Rule",
      "SigUSD as its own collateral keeps the test cheap.", after = Seq("S1"), binds = Seq(out("order6", 0))),
    tx("U4", U, "Order 7: the same, to default", s"create-order --market SigUSD --principal 1 --repayment 1.10 --collateral-erg 0.01 --collateral-token $dollar:200 --collateral-token {token}:500 $Rule",
      "With test tokens beside its SigUSD.", after = Seq("U3"), binds = Seq(out("order7", 0))),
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
    tx("U12", U, "Liquidate loan 7 at maturity", "liquidate {bond7}", "The borrower defaulted. The bond's SigUSD covers the debt, so the borrower gets the test tokens back.", after = Seq("U9"), gate = Reached("M")),
    refusal("U13x", U, "A default cannot be swept as a repayment", "sweep-series {seriesU} {slot7}", "A liquidated loan's payout is pulled into its slot first.",
      "pull it first", after = Seq("U12")),
    tx("U13", U, "Pull it: SigUSD alone, so it is cash at once", "pull-slot {slot7}", "The 0.001 ERG that carries the SigUSD is not worth an auction, so it goes to the series too.", after = Seq("U12", "U13x"),
      binds = Seq(out("slot7", 0)), check = Check.SlotState("slot7", 2)),
    tx("U15", U, "Sweep it", "sweep-series {seriesU}", "The last loan returns.", after = Seq("U13", "U11"), binds = Seq(out("poolU", 0)), check = Check.PoolLoans("poolU", 0L)),
    tx("U16", U, "Redeem and close series U", "redeem-series {seriesU}", "Takes the SigUSD and the ERG left.", after = Seq("U15"), check = Check.TokenGone("seriesU")))

  /** A default nobody buys, in an ERG series: the loan's own sale, then the series' auction. */
  private val unsold = Seq(
    tx("D1", D, "Post series D: 0.3 ERG", s"create-series --capital 0.3 $Terms", "Its one loan will default with collateral that is not ERG.", after = Seq("S1"), binds = Seq(out("seriesD", 0))),
    tx("D2", D, "Mint series D", "mint-series {seriesD}", "As P2.", after = Seq("D1"), binds = Seq(out("poolD", 1)), check = Check.PoolLoans("poolD", 0L)),
    tx("D3", D, "Order 9: borrow 0.1 ERG, repay 0.12, on 0.40 SigUSD", s"create-order --principal 0.1 --repayment 0.12 --collateral-erg 0.01 --collateral-token $dollar:40 $Rule --auction-opening 300",
      "Worth far more than the loan. The CLI warns that one buyer may take it all at the start price, and would set 600% by itself.", after = Seq("S1"), binds = Seq(out("order9", 0))),
    tx("D4", D, "Lend to order 9", "lend-series {seriesD} --order {order9}", "The loan that will default.", after = Seq("D3"), settled = Seq("D2"),
      binds = Seq(out("slot9", 0), out("bond9", 1), out("poolD", 3)), check = Check.PoolLoans("poolD", 1L)),
    tx("D5", D, "Put loan 9's collateral on sale at M", "liquidate {bond9}", "The same sale as for any other lender's loan. The borrower cannot tell that a series holds it.",
      after = Seq("D4"), gate = Reached("M"), binds = Seq(out("saleD", 0)), check = Check.BondVault("saleD", selling = true)),
    tx("D6", D, "Buy a tenth of it", "buy-lot {order9} --percent 10", "4 of the 40 cents, for a tenth of the price.", after = Seq("D5"),
      binds = Seq(out("saleD", 0)), check = Check.BondVault("saleD", selling = true)),
    refusal("D7x", D, "The series cannot pull it yet", "pull-slot {slot9}", "Buyers and the borrower have their turn until the price is down to 110%.", "is on sale", after = Seq("D6")),
    tx("D7", D, "Pull what was raised and what is left into the slot", "pull-slot {slot9}", "About 92 blocks after D5. The series now sells the rest itself, from 110% of the repayment, what was raised included.",
      after = Seq("D6", "D7x"), gate = Collectable("saleD"), binds = Seq(out("slot9", 0)), check = Check.SlotState("slot9", 1)),
    read("D8", D, "The auction lists", "sales", "Every loan, share vault and series that sells collateral now, anyone's.", Seq("Series position {slot9}", "free from height"), after = Seq("D7")),
    tx("D9", D, "Buy half of it", "buy-slot {slot9} --percent 50", "The slot stays on sale and counts what is left.", after = Seq("D8"),
      binds = Seq(out("slot9", 0)), check = Check.SlotState("slot9", 1)),
    tx("D10", D, "Buy the rest", "buy-slot {slot9}", "The slot then holds only ERG.", after = Seq("D9"), binds = Seq(out("slot9", 0)), check = Check.SlotState("slot9", 2)),
    tx("D11", D, "Sweep it", "sweep-series {seriesD}", "The series keeps all that its own auction made.", after = Seq("D10"), binds = Seq(out("poolD", 0)), check = Check.PoolLoans("poolD", 0L)),
    tx("D12", D, "Redeem and close series D", "redeem-series {seriesD}", "This wallet holds every unit.", after = Seq("D11"), check = Check.TokenGone("seriesD")))

  /** Loans in SigUSD that this wallet makes itself: one sold early by the oracle, one at maturity. */
  private val dollarSales = Seq(
    tx("S2", S, "Order 10: borrow 1 SigUSD, repay 1.10, on 0.3 ERG", s"create-order --market SigUSD --principal 1 --repayment 1.10 --collateral-erg 0.3 $OracleRule --term 400 --exact-maturity --expires-in 200 --no-fill-guard --allow-liquidatable",
      "Far under its ratio of 150% from the start, so that the oracle opens its sale at once.", after = Seq("S1"), binds = Seq(out("order10", 0))),
    tx("S3", S, "Fill it from the wallet", "fill-order {order10} --fee-reserve 0.005 --allow-liquidatable", "No series or offer would.", after = Seq("S2"), binds = Seq(out("bond10", 1))),
    tx("S4", S, "Put its collateral on sale early", "liquidate {bond10}", "The oracle price is a data input. It decides when the sale may start, never at what price: that is 1.2 times the ratio, 180%.",
      after = Seq("S3"), binds = Seq(out("sale10", 0)), check = Check.BondVault("sale10", selling = true)),
    tx("S5", S, "Buy 30% of it for SigUSD", "buy-lot {order10} --percent 30", "Pays about 0.59 SigUSD for 0.09 ERG.", after = Seq("S4"),
      binds = Seq(out("sale10", 0)), check = Check.BondVault("sale10", selling = true)),
    tx("S6", S, "Buy what ends the sale", "buy-lot {order10}", "The lender's vault keeps 1.21 SigUSD and the borrower gets the ERG that is left.", after = Seq("S5"),
      binds = Seq(out("sale10", 0)), check = Check.BondVault("sale10", selling = false)),
    tx("S7", S, "Claim it", "claim {order10}", "1.21 SigUSD.", after = Seq("S6"), check = Check.TokenGone("order10")),
    tx("S8", S, "Order 11: the same loan on the maturity rule", "create-order --market SigUSD --principal 1 --repayment 1.10 --collateral-erg 0.3 --maturity {M} --exact-maturity --expires-in 30",
      "Nothing can liquidate it before M.", after = Seq("S1"), binds = Seq(out("order11", 0))),
    tx("S9", S, "Fill it from the wallet", "fill-order {order11} --fee-reserve 0.005", "An ordinary fill.", after = Seq("S8"), binds = Seq(out("bond11", 1))),
    tx("S10", S, "Put its collateral on sale at M", "liquidate {bond11}", "From 300% of the repayment.", after = Seq("S9"), gate = Reached("M"),
      binds = Seq(out("sale11", 0)), check = Check.BondVault("sale11", selling = true)),
    tx("S11", S, "Buy 0.50 SigUSD worth of it", "buy-lot {order11} --pay 0.50", "Whatever share that pays for now.", after = Seq("S10"),
      binds = Seq(out("sale11", 0)), check = Check.BondVault("sale11", selling = true)),
    tx("S12", S, "Buy everything left", "buy-lot {order11} --all", "Costs the price of all that is left, more than the lender is owed. The borrower gets the difference in SigUSD.", after = Seq("S11"),
      binds = Seq(out("sale11", 0)), check = Check.BondVault("sale11", selling = false)),
    tx("S13", S, "Claim it", "claim {order11}", "1.21 SigUSD.", after = Seq("S12"), check = Check.TokenGone("order11")))

  private val last = Seq(
    end("Z1", "no units of an open series", "series --mine", "0 open series"),
    end("Z2", "no open orders", "orders --mine", "No open orders."),
    end("Z3", "no bonds as a borrower", "bonds --mine", "No bonds."),
    end("Z4", "no asks", "asks --mine", "No asks."),
    end("Z5", "no lend offers", "offers --mine", "No lend offers."))

  val steps: Seq[Step] = basics ++ series ++ offered ++ early ++ (if (renew) renewal else Nil) ++ (if (sigUsd) dollars ++ unsold ++ dollarSales else Nil) ++ last
}

object SeriesLivePlan {
  /** Blocks from the setup to series Q's first lending height, and from the deposit cutoff to maturity. */
  val LendWait = 15
  val CutoffGap = 35
  /** Track N: its first life, the gap from cutoff to maturity, the window, and spare blocks for opening it a little late. */
  val RenewLife = 935
  val RenewGap = 850
  val RenewWindow = 720
  val RenewSlack = 40
  private val OracleRule = "--liquidation oracle --ratio 150 --oracle-age 720"
  private val Rule = s"$OracleRule --maturity {M} --exact-maturity --expires-in 30"
  private val Common = "--maturity {M} --exact-maturity --cutoff {K} " + Rates
  private lazy val Rates = "--rates 5:20:100 --collateral-floor 130 --min-blocks 30 --oracle-age 720 " +
    "--fill-fee 0.002 --pull-fee 0.002 --sweep-fee 0.002 --mint-fee 0.002 --fee-reserve 0.005"
  private val Terms = s"$Common --min-loan 0.05 --min-deposit 0.05"
  private val RenewTerms = "--maturity {NM} --exact-maturity --cutoff {NK} " + Rates +
    s" --min-loan 0.05 --min-deposit 0.05 --renews 3380 --window $RenewWindow"
  private val UsdTerms = s"$Common --min-loan 1 --min-deposit 1 --erg-target 0.7"
}
