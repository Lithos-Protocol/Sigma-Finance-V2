package org.lithosprotocol.sigmafi
package specs.app

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.mutations.{Contract, Token}
import org.lithosprotocol.sigmafi.standard._
import org.scalatest.LoneElement._
import org.scalatest.propspec.AnyPropSpec

/**
 * Defaults as people meet them, from the order to the claim, through the CLI's own commands: a lender holding the unit,
 * share holders and a series, each in both markets, with every transaction signed.
 */
class StandardLiquidationAppSpec extends AnyPropSpec with SeriesAppSupport {
  private val Auction = StandardProtocol.AuctionBlocks.toInt

  /** 5 lent and 6 repaid in either market (500 and 600 SigUSD), maturing 1000 blocks on. */
  private case class Loan(m: Market) {
    val s: Scene = Scene(m)
    val face: Long = s.raw(6)
    val debt: Long = face * 105 / 100
    def order(w: SeriesWorld, collateral: String, extra: String): String =
      s"create-order --market $m --principal ${s.money(5)} --repayment ${s.money(6)} --maturity ${w.h + 1000} --exact-maturity " +
        s"$collateral $extra"
    /** Posted by the borrower and filled by the lender from the wallet. */
    def bond(w: SeriesWorld, collateral: String, extra: String = ""): StdBond = {
      val posted = w.cli(borrower(w.ctx), order(w, collateral, extra)).head
      protocol.asBond(w.cli(lender(w.ctx), s"fill-order ${posted.id} --allow-liquidatable")(1)).get
    }
    /** Collateral with too little of the loan's own currency to pay it: the other market's, and test tokens. */
    val foreign: String = if (s.erg) s"--collateral-erg 1 --collateral-token $SigUsd:2000 --collateral-token $collateralToken:50"
      else s"--collateral-erg 400 --collateral-token $collateralToken:50"
    /** Collateral with enough of it. */
    val own: String = if (s.erg) s"--collateral-erg 10 --collateral-token $collateralToken:50"
      else s"--collateral-erg 1 --collateral-token $SigUsd:100000 --collateral-token $collateralToken:50"
  }

  for (m <- Market.all) property(s"$m maturity: the collateral is sold for a falling price, the lender claims 105% and the borrower gets the rest") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(m)
      import loan.{debt, face}
      val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
      val bond = loan.bond(w, loan.foreign, "--auction-opening 400")
      val id = bond.box.id
      w.no(o, s"buy-lot $id") should include("nothing is for sale before that")
      w.no(e, s"liquidate $id") should include("can be liquidated from then on")

      w.at(bond.maturity.toInt)
      w.no(e, s"liquidate $id") should include("up for sale")
      w.works.exists(_.contains(id.toString)) shouldBe false // a sale takes the buyer's own money
      w.prints(e, "bonds --liquidatable") should include(s"its collateral sells for ${Units.amount(face * 4, m)} now (`buy-lot $id`)")

      w.at(bond.maturity.toInt + Auction / 2)
      // Halfway from 400% to 105%.
      val price = face * 2525 / 1000
      val (b0, o0, tokens) = (w.balance(b, m), w.balance(o, m), w.tokens(o)(collateralToken))
      w.notes(o, s"buy-lot $id").exists(_.contains(s"price now: ${Units.amount(price, m)}")) shouldBe true
      w.cli(o, s"buy-lot $id")
      w.balance(b, m) - b0 shouldBe price - debt
      w.tokens(o)(collateralToken) - tokens shouldBe 50L
      // The buyer pays the price out of the collateral's own currency first, and keeps the fee reserve.
      if (loan.s.erg) o0 - w.balance(o, m) shouldBe price - erg("1") - bond.feeReserve + Parameters.MinFee
      else o0 - w.balance(o, m) shouldBe price

      val l0 = w.balance(l, m)
      w.cli(l, s"claim ${bond.asset}")
      w.balance(l, m) - l0 should (be >= debt - Parameters.MinFee and be <= debt + MinBox)
      w.as(e).bonds() shouldBe empty
    }
  }

  for (m <- Market.all) property(s"$m maturity: unsold after 1440 blocks, a batcher sends all the collateral to the lender") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(m)
      val bond = loan.bond(w, loan.foreign)
      val end = bond.maturity.toInt + Auction
      w.at(end - 1)
      w.works.exists(_.contains(bond.box.id.toString)) shouldBe false
      w.at(end)
      w.works should contain(s"liquidate ${bond.box.id}")
      w.runBatch().map(_._2) shouldBe Seq(true)
      val settled = w.as(executor(ctx)).settlements().loneElement
      settled.box.value shouldBe bond.collateralErg
      settled.proceeds shouldBe bond.collateral
    }
  }

  for (m <- Market.all) property(s"$m maturity: collateral holding enough of the currency is split at once by a batcher") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(m)
      val (b, e) = (borrower(ctx), executor(ctx))
      val bond = loan.bond(w, loan.own)
      w.at(bond.maturity.toInt)
      w.no(other(ctx), s"buy-lot ${bond.box.id}") should include("not for sale")
      val (b0, t0) = (w.balance(b, m), w.tokens(b)(collateralToken))
      w.works should contain(s"liquidate ${bond.box.id}")
      w.runBatch().map(_._2) shouldBe Seq(true)
      w.balance(b, m) - b0 shouldBe (if (loan.s.erg) erg("10") else 100000L) - loan.debt
      w.tokens(b)(collateralToken) - t0 shouldBe 50L
      val settled = w.as(e).settlements().loneElement
      (if (loan.s.erg) settled.box.value else settled.proceeds.loneElement.amount) shouldBe loan.debt
    }
  }

  property("the borrower buys back at the price anyone pays, for a net cost of 105%") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(Market.Erg)
      val b = borrower(ctx)
      val bond = loan.bond(w, s"--collateral-erg 0.1 --collateral-token $collateralToken:50")
      w.at(bond.maturity.toInt)
      val before = w.nano(b)
      w.cli(b, s"buy-lot ${bond.box.id}")
      // Their own 0.1 ERG and the lender's reserve come back with the tokens.
      before - w.nano(b) shouldBe erg("6.3") - erg("0.1") - bond.feeReserve + Parameters.MinFee
      w.tokens(b)(collateralToken) shouldBe 4000L
    }
  }

  for (m <- Market.all) property(s"$m before maturity: the oracle splits the collateral between lender and borrower, in a batch") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(m)
      val b = borrower(ctx)
      // 150%: 1 ERG and $16 against 6 ERG, or 450 ERG against $600, at 0.5 ERG per USD.
      val collateral = if (loan.s.erg) s"--collateral-erg 1 --collateral-token $SigUsd:1600 --collateral-token $collateralToken:50"
        else s"--collateral-erg 450 --collateral-token $collateralToken:50"
      val bond = loan.bond(w, collateral, "--liquidation oracle --ratio 150 --oracle-age 60")
      w.works.exists(_.contains(bond.box.id.toString)) shouldBe false
      // The other currency loses a fifth.
      val moved = if (loan.s.erg) price * 4 / 5 else price * 5 / 4
      w.at(w.now + 5, moved)
      val t0 = w.tokens(b)
      val e0 = w.nano(b)
      w.works should contain(s"liquidate ${bond.box.id}")
      w.runBatch().map(_._2) shouldBe Seq(true)
      val settled = w.as(executor(ctx)).settlements().loneElement
      if (loan.s.erg) {
        // 6.3 owed: 1 ERG, and 5.3 ERG in SigUSD at 0.4 ERG per USD.
        settled.box.value shouldBe erg("1")
        settled.proceeds shouldBe Seq(Token(SigUsd, 1325L))
        w.tokens(b)(SigUsd) - t0(SigUsd) shouldBe 275L
      } else {
        // $630 at 0.625 ERG per USD.
        settled.box.value shouldBe erg("393.75")
        w.nano(b) - e0 shouldBe erg("56.25")
      }
      w.tokens(b)(collateralToken) - t0(collateralToken) shouldBe 50L
    }
  }

  // ═══ SHARE VAULTS ═════════════════════════════════════════════════════════

  for (m <- Market.all; vault <- Seq("selective", "dutch")) property(
    s"$m $vault shares of a bond whose sale paid the debt: a vault holding only currency") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(m)
      val (l, e, o) = (lender(ctx), executor(ctx), other(ctx))
      val bond = loan.bond(w, loan.foreign)
      val request = w.cli(l, s"fractionalize ${bond.asset} --vault $vault --auction-opening 120 --auction-floor 90 --auction-length 100 --auction-expiry 200").head
      w.cli(e, s"mint-shares ${request.id}")
      w.at(bond.maturity.toInt + 1000)
      w.cli(o, s"buy-lot ${bond.box.id}")
      def held: StdShareVault = w.as(e).shareVault(request.id).get
      w.cli(e, s"pull ${held.box.id}")
      w.as(e).currencyHeld(held) should be >= loan.debt
      val part = held.n / 4
      if (loan.s.erg || vault == "selective") {
        // ERG alone, or SigUSD beside an ERG box minimum that splits pro rata: nothing to auction, claims at once.
        held.state shouldBe Some(2.toByte)
      } else {
        // A Dutch vault in SigUSD sells every lot, and its spare 0.001 ERG is one: holders wait for it to end.
        held.excess shouldBe true
        w.no(l, s"claim-shares ${request.id} --amount $part") should include("excess auction runs until")
        w.at(held.claimableFrom.toInt)
      }
      val l0 = w.balance(l, m)
      w.cli(l, s"claim-shares ${request.id} --amount $part")
      w.balance(l, m) - l0 should be >= loan.debt / 4 - Parameters.MinFee
      w.cli(l, s"claim-shares ${request.id}")
      w.balance(l, m) - l0 should be >= loan.debt - 2 * Parameters.MinFee
      w.as(e).shareVaults() shouldBe empty
    }
  }

  property("shares of a bond split early hold the lender's mix of ERG and SigUSD, and a Dutch vault auctions the part that is not the currency") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(Market.Erg)
      val (l, e, o) = (lender(ctx), executor(ctx), other(ctx))
      val bond = loan.bond(w, s"--collateral-erg 1 --collateral-token $SigUsd:1600", "--liquidation oracle --ratio 150 --oracle-age 60")
      val request = w.cli(l, s"fractionalize ${bond.asset} --vault dutch --auction-opening 120 --auction-floor 90 --auction-length 100 --auction-expiry 200").head
      w.cli(e, s"mint-shares ${request.id}")
      w.at(w.now + 5, price * 4 / 5)
      w.cli(e, s"liquidate ${bond.box.id}")
      def held: StdShareVault = w.as(e).shareVault(request.id).get
      w.cli(e, s"pull ${held.box.id}")
      held.state shouldBe Some(1.toByte)
      held.assets shouldBe Seq(Token(SigUsd, 1325L))
      w.cli(o, s"buy-lot ${held.box.id}")
      w.as(e).currencyHeld(held) shouldBe erg("7.2")
    }
  }

  // ═══ LEND OFFERS AND SERIES ═══════════════════════════════════════════════

  for (m <- Market.all) property(s"$m a lend offer funds a loan on the new rules, and refuses one it could be drained through") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(m)
      val (b, e, o) = (borrower(ctx), executor(ctx), other(ctx))
      def offer(reserve: String, fees: Int = 2) = w.cli(o, s"create-offer --market $m --capital ${loan.s.money(20)} ${if (loan.s.erg) "" else s"--fees $fees"} " +
        s"--yield 0.01 --collateral-floor 130 --oracle-age 60 --max-blocks 5000 --fee-reserve $reserve").head
      val good = offer("0.05")
      def order(ratio: Int) = w.cli(b, loan.order(w, if (loan.s.erg) "--collateral-erg 9" else "--collateral-erg 450",
        s"--liquidation oracle --ratio $ratio --oracle-age 60 --no-fill-guard --allow-liquidatable")).head
      // At 160% of its own it could be liquidated in the block that makes it, for 105% at the oracle's price.
      w.no(e, s"match-offer ${good.id} --order ${order(160).id}") should include("under its own 160% ratio")
      // The other hole: a reserve over the 5% charge, which the liquidator keeps.
      val padded = offer(if (loan.s.erg) "0.31" else "16", fees = 100)
      w.no(e, s"match-offer ${padded.id} --order ${order(150).id}") should include("worth more than the 5% charge")
      w.cli(e, s"match-offer ${good.id} --order ${order(150).id}")
      w.as(e).bonds().loneElement.repayment shouldBe loan.face
    }
  }

  for (m <- Market.all) property(s"$m a series' loan sold at maturity settles for 105%, and the series is whole") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(m)
      val (b, e, o) = (borrower(ctx), executor(ctx), other(ctx))
      val id = open(w, s, "--auction-length 100 --auction-expiry 200 --auction-fallback 100")
      val before = w.pool(id).cash
      val back = Units.amount(s.raw(5) * 105 / 100, m).split(" ").head
      val order = w.cli(b, s.order(5, back, if (s.erg) 1 else 600, w.pool(id).terms.maturity,
        if (s.erg) s"--collateral-token $SigUsd:1700" else "")).head
      w.cli(e, s"lend-series $id --order ${order.id}")
      w.at(w.pool(id).terms.maturity.toInt + 700)
      val face = w.loans(id).head.slot.face
      w.cli(o, s"buy-lot ${w.loans(id).head.state.asInstanceOf[LivePosition].bond.box.id}")
      w.works.filter(_.startsWith("pull-slot")).loneElement
      w.cli(e, s"pull-slot ${w.loans(id).head.slot.box.id}")
      if (s.erg) w.loans(id).head.state shouldBe CashPosition
      else {
        // A SigUSD slot always has some ERG over, and offers it for a price that falls to nothing.
        w.loans(id).head.state shouldBe AuctionPosition
        w.at(w.now + 100)
        w.cli(o, s"buy-slot ${w.loans(id).head.slot.box.id}")
      }
      w.loans(id).head.slot.held should be >= face * 105 / 100 - (if (s.erg) MinBox else 0L)
      w.cli(e, s"sweep-series $id")
      w.pool(id).empty shouldBe true
      w.pool(id).cash should be > before
    }
  }
}
