package org.lithosprotocol.sigmafi
package specs.app

import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.standard._
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec

/** A series that renews, from the command line and as a batcher runs it, and one its only holder closes. */
class SeriesRenewAppSpec extends AnyPropSpec with SeriesAppSupport with Matchers {
  import SeriesProtocol._

  private val cycle = 9000L
  private def renewing(s: Scene, extra: String = ""): Scene = new Scene(s.m) {
    override val create: String = s.create.replace("--term 4000", "--term 9000") + s" --renews $cycle --window 720 $extra"
  }
  private def back(s: Scene, n: Int): String = Units.amount(s.raw(n) * 105 / 100, s.m).split(" ").head

  for (m <- Market.withOracle; lag <- Seq(0, 3)) property(s"$m a series renews: a slow default, the window, a queued exit, and lending again" +
    (if (lag == 0) "" else s" (each transaction lands $lag blocks late)")) {
    withCtx { ctx =>
      val w = funded(ctx, lag)
      val s = renewing(Scene(m))
      val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
      val id = open(w, s)
      val first = w.pool(id).terms
      (first.cycle, first.window, first.windowEnd, first.gap) shouldBe ((cycle, 720L, 0L, cycle / 2))
      w.cli(o, s"deposit-series $id --amount ${s.money(3)}")
      val order = w.cli(b, s.order(5, back(s, 5), if (s.erg) 1 else 600, first.maturity, if (s.erg) s"--collateral-token $SigUsd:1700" else "")).head
      w.cli(e, s"lend-series $id --order ${order.id}")
      // Someone who will not be there leaves an order in the first cycle.
      val leaving = w.cli(o, s"redeem-series $id --queue").head
      w.no(e, s"renew-series $id") should include("runs until height")

      // The slowest default a batcher keeps up with: nobody buys at either auction until the series' own has run out.
      w.at(first.maturity.toInt)
      w.no(e, s"renew-series $id") should include("not swept yet")
      w.works.exists(_.startsWith("renew-series")) shouldBe false
      w.runBatch().filter(_._1.startsWith("pack")).map(_._2) shouldBe Seq(true)
      w.unsold(order.id)
      w.runBatch().filter(_._1.startsWith("pull-slot")).map(_._2) shouldBe Seq(true)
      val lot = w.loans(id).head.slot
      w.at(lot.auctionEnd.toInt - 1)
      w.works.exists(_.startsWith("buy-slot")) shouldBe false
      // From here on the lot is free, and a batcher takes it so that the series can go on.
      w.at(lot.auctionEnd.toInt)
      w.no(e, s"buy-slot ${lot.box.id} --percent 50") should include("only goes whole")
      w.runBatch().filter(_._1.startsWith("buy-slot")).map(_._2) shouldBe Seq(true)
      w.cli(e, s"sweep-series $id")

      // The queued exit goes first, then the window opens.
      w.works.filter(_.contains(id.toString)) shouldBe Seq(s"fill-series-orders $id ${leaving.id}")
      w.cli(e, s"fill-series-orders $id")
      w.tokens(o).contains(id) shouldBe false
      val before = w.pool(id)
      w.works should contain(s"renew-series $id")
      w.cli(e, s"renew-series $id")
      val opened = w.pool(id)
      opened.terms.windowEnd shouldBe w.now + 720L + QuoteAhead
      (before.box.value - opened.box.value) shouldBe first.sweepFee
      if (!s.erg) opened.cash shouldBe before.cash
      w.no(e, s"renew-series $id") should include("window is open until")
      w.prints(o, s"series $id") should include(s"withdrawals are open at least until height ${opened.terms.windowEnd}")
      w.no(o, s"deposit-series $id --amount ${s.money(1)}") should include("once its next cycle starts")

      // A redemption left in the window is not overtaken by the next cycle.
      val half = formatUnits(opened.supply / 2, m)
      val late = w.cli(l, s"redeem-series $id --queue --units $half").head
      w.at(opened.terms.windowEnd.toInt)
      w.no(e, s"renew-series $id") should include("can be filled first")
      w.works should not contain s"renew-series $id"
      w.cli(e, s"fill-series-orders $id ${late.id}")
      w.works should contain(s"renew-series $id")
      w.cli(e, s"renew-series $id")

      // One cycle on, with the same units, and genuine by the same mint.
      val second = w.pool(id)
      second.terms.maturity shouldBe first.maturity + cycle
      second.terms.cutoff shouldBe first.cutoff + cycle
      (second.terms.lendFrom, second.terms.windowEnd) shouldBe ((0L, 0L))
      second.supply shouldBe opened.supply - opened.supply / 2
      w.as(e).seriesVerified(second) shouldBe true
      w.no(l, s"redeem-series $id") should include("pays out from its maturity")
      w.cli(o, s"deposit-series $id --amount ${s.money(3)}")
      val again = w.cli(b, s.order(4, back(s, 4), if (s.erg) 9 else 600, second.terms.maturity)).head
      w.cli(e, s"lend-series $id --order ${again.id}")
      w.pool(id).count shouldBe 1L
      w.cli(b, s"repay ${w.loans(id).head.state.asInstanceOf[LivePosition].bond.box.id}")
      w.cli(e, s"sweep-series $id")
      w.no(l, s"close-series $id") should include("only whoever holds every unit")
    }
  }

  property("a batcher alone takes a renewing series through two cycles, one if it is on time and more if it is late") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = renewing(Scene(Market.Erg))
      val (e, l) = (executor(ctx), lender(ctx))
      val id = open(w, s)
      val start = w.pool(id)
      def step(): Unit = w.runBatch().filter(_._1.startsWith("renew-series")).map(_._2) shouldBe Seq(true)
      w.runBatch()
      w.pool(id).box.id shouldBe start.box.id
      w.at(start.terms.maturity.toInt); step()
      w.at(w.pool(id).terms.windowEnd.toInt); step()
      w.pool(id).terms.maturity shouldBe start.terms.maturity + cycle
      // Nobody comes for most of the next cycle.
      w.at((start.terms.maturity + cycle).toInt); step()
      w.at((start.terms.cutoff + 2 * cycle - 719).toInt); step()
      val late = w.pool(id)
      late.terms.maturity shouldBe start.terms.maturity + 3 * cycle
      (late.terms.maturity - w.now) should be <= late.terms.longestLock
      late.terms.cutoff - w.now should be >= 720L
      // Four steps, four sweep fees, and nothing else left it.
      start.cash - late.cash shouldBe 4 * start.terms.sweepFee
      w.cli(l, s"close-series $id")
      w.as(e).seriesPools() shouldBe empty
    }
  }

  property("what a renewing series tells its holders, and its tokens name no date that will pass") {
    withCtx { ctx =>
      val w = funded(ctx)
      val (o, l) = (other(ctx), lender(ctx))
      for (m <- Market.withOracle) {
        val s = renewing(Scene(m))
        val posted = w.cli(l, s.create).head
        def text(box: org.lithosprotocol.sigmafi.mutations.InputUTXO) = (4 to 6).map(r => StandardMetadata.text(bytesReg(box, r).get))
        text(posted) shouldBe Seq("ZC Pooled Bond Series Slot", s"""{"zcs":1,"type":"series slot","market":"$m","renews":9000,"note":"Verify on chain."}""", "0")
        text(w.cli(executor(ctx), s"mint-series ${posted.id}").head) shouldBe Seq(s"ZC Pool Series #${posted.tokens.head.id.toString.take(6).toUpperCase}",
          s"""{"zcs":1,"type":"series unit","market":"$m","renews":9000,"note":"Verify on chain."}""", if (s.erg) "9" else "8")
        val id = posted.id
        val t = w.pool(id).terms
        val told = Seq(s"the next date to leave is height ${t.maturity}", "do nothing and your units stay in", s"up to ${9000 + 4500 + 720} blocks")
        for (said <- Seq(w.prints(o, s"series $id"), w.notes(o, s"deposit-series $id --amount ${s.money(1)}").mkString("\n"),
          w.notes(o, s"deposit-series $id --amount ${s.money(1)} --queue").mkString("\n")); part <- told) said should include(part)
        // A resting deposit never outlives the cutoff it was made for.
        w.no(o, s"deposit-series $id --amount ${s.money(1)} --queue --expires-in 4501") should include("must expire by the deposit cutoff")
        w.no(o, s"deposit-series $id --amount ${s.money(1)} --protected --expires-in 4501") should include("must expire by the deposit cutoff")
        // Any batcher may fill it before a loss is swept, so it rests an hour, and two at most. A protected one may wait.
        def expiries: Set[Long] = w.as(o).seriesIntents().filter(_.lpId == id).map(_.expiry).toSet
        w.no(o, s"deposit-series $id --amount ${s.money(1)} --queue --expires-in 61") should include("may rest at most 60 blocks")
        w.cli(o, s"deposit-series $id --amount ${s.money(1)} --queue --expires-in 60")
        w.cli(o, s"deposit-series $id --amount ${s.money(1)} --queue")
        expiries shouldBe Set(w.now + 60L, w.now + 30L)
        w.cli(o, s"deposit-series $id --amount ${s.money(1)} --protected")
        w.as(o).protectedOrders().filter(_.lpId == id).map(_.expiry) shouldBe Seq(t.cutoff)
      }
      val s = Scene(Market.Erg)
      w.prints(o, s"series ${open(w, s)}") should not include "renews"
      w.no(l, s"${s.create} --window 720") should include("add --renews")
      w.no(l, s"${s.create} --renews 0") should include("positive whole number")
      w.no(l, s"${s.create} --renews 3000 --window 720") should include("too short for a slow default")
      w.no(l, s"${renewing(s).create.replace("--window 720", "--window 719")}") should include("at least 720 blocks")
      w.no(l, s"${s.create} --renews 9000 --window 720 --cutoff ${w.h + 2100}") should include("over four times")
      w.no(l, s"${s.create} --auction-expiry 1801") should include("within 180 blocks")
    }
  }

  for (m <- Market.withOracle) property(s"$m the only holder closes a series before maturity, a renewing one too, but never past a loan or another holder") {
    withCtx { ctx =>
      for (s <- Seq(Scene(m), renewing(Scene(m)))) {
        val w = funded(ctx)
        val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
        val id = open(w, s)
        w.no(l, s"redeem-series $id") should include("close-series")
        w.no(o, s"close-series $id") should include("holds 0 of the series'")
        w.cli(o, s"deposit-series $id --amount ${s.money(1)}")
        w.no(l, s"close-series $id") should include("only whoever holds every unit")
        // The other holder sells out to the first through an ordinary ask.
        val ask = w.cli(o, s"sell $id --amount ${w.tokens(o)(id)} --price ${s.money(1)} --market $m").head
        w.cli(l, s"buy ${ask.id}")
        val order = w.cli(b, s.order(5, back(s, 5), if (s.erg) 9 else 600, w.pool(id).terms.maturity)).head
        w.cli(e, s"lend-series $id --order ${order.id}")
        w.no(l, s"close-series $id") should include("not swept yet")
        w.cli(b, s"repay ${w.loans(id).head.state.asInstanceOf[LivePosition].bond.box.id}")
        w.cli(e, s"sweep-series $id")
        val (had, pool) = (w.balance(l, m), w.pool(id))
        w.cli(l, s"close-series $id")
        if (s.erg) (w.balance(l, m) - had) should be >= pool.cash else (w.balance(l, m) - had) shouldBe pool.cash
        w.as(e).seriesPools() shouldBe empty
        w.chain.unspent.values.exists(_.additionalTokens.toArray.exists(_._1.toArray.sameElements(id.getBytes))) shouldBe false
      }
    }
  }

  private def counted(n: Long): Array[Byte] = java.nio.ByteBuffer.allocate(8).putLong(n).array

  for (m <- Market.withOracle) property(s"$m a cash lot sent to auction by an old vault stamp is closed and swept by the next batch") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(m)
      val (b, e, o) = (borrower(ctx), executor(ctx), other(ctx))
      val id = open(w, s)
      val order = w.cli(b, s.order(5, back(s, 5), if (s.erg) 9 else 600, w.pool(id).terms.maturity)).head
      w.cli(e, s"lend-series $id --order ${order.id}")
      w.at(w.pool(id).terms.maturity.toInt)
      val bond = w.loans(id).head.state.asInstanceOf[LivePosition].bond.box.id
      w.cli(o, s"liquidate $bond")
      if (!s.erg) w.cli(o, s"buy-lot ${order.id}")
      // What someone who pulls the lot into the auction leaves: the slot at auction with only currency in it.
      val held = w.loans(id).head
      val vault = held.state.asInstanceOf[SettledPosition].settlement.box
      w.chain.unspent.remove(held.slot.box.id.toString)
      w.chain.unspent.remove(vault.id.toString)
      val moved = w.seed(held.slot.box.toUTXO.setValue(held.slot.box.value - held.slot.pullFee + vault.value)
        .setTokens(held.slot.marker +: vault.tokens.drop(1): _*)
        .withRegNum(4, bytesValue(counted(SalePricing.Whole))).withRegNum(5, bytesValue(counted(if (s.erg) vault.value else vault.tokens(1).amount)))
        .withRegNum(6, bytesValue(Array.emptyByteArray))
        .withRegNum(8, longsValue(held.slot.terms.updated(9, w.now.toLong): _*)).withRegNum(9, org.ergoplatform.appkit.ErgoValue.of(Auctioning)))
      def raw(in: org.lithosprotocol.sigmafi.mutations.InputUTXO) = in.input.asInstanceOf[org.ergoplatform.appkit.impl.InputBoxImpl].getErgoBox
      w.chain.txs(moved.input.getTransactionId) = FakeTx(Seq(raw(held.slot.box), raw(vault)), Seq(raw(moved)))
      val lot = w.loans(id).head.slot
      // Its cash already reaches the opening, so nothing is asked for it.
      lot.price(w.now) shouldBe 0
      w.notes(e, s"buy-slot ${lot.box.id}").head should include("pay 0")
      w.works should contain(s"buy-slot ${lot.box.id}")
      w.runBatch().filter(_._1.startsWith("buy-slot")).map(_._2) shouldBe Seq(true)
      w.loans(id).head.state shouldBe CashPosition
      w.runBatch().filter(_._1.startsWith("sweep-series")).map(_._2) shouldBe Seq(true)
      w.pool(id).empty shouldBe true
    }
  }

  for (m <- Market.withOracle) property(s"$m renew-series and batch skip a pool with fewer units than the renewal minimum, and deposits refuse >1% rounding loss (SF-02)") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = renewing(Scene(m))
      val (e, o) = (executor(ctx), other(ctx))
      val id = open(w, s)
      val p0 = w.pool(id)
      // Shrink circulating supply to 1 raw unit while keeping full cash (as a zero-withdrawal burn would leave).
      def setSupply(units: Long): Unit = {
        val cur = w.pool(id)
        w.chain.unspent.remove(cur.box.id.toString)
        val toks = cur.box.tokens
        w.seed(cur.box.toUTXO.setTokens(org.lithosprotocol.sigmafi.mutations.Token(id, Issued - units) +: toks.tail: _*))
      }
      // Deposit rounding guard refuses depositing into an inflated 1-unit pool (both direct and queued):
      // 15 into 20 with 1 unit buys 0 units (too small); 30 buys 1 unit (33% rounding loss > 1%).
      setSupply(1L)
      w.no(o, s"deposit-series $id --amount ${s.money(15)}") should include("too small to buy a unit")
      w.no(o, s"deposit-series $id --amount ${s.money(30)}") should include("unit rounding")
      w.no(o, s"deposit-series $id --amount ${s.money(30)} --queue") should include("unit rounding")

      // At maturity, renew-series and batch skip a pool under minRenewalUnits, and accept exactly minRenewalUnits.
      w.at(p0.terms.maturity.toInt)
      setSupply(minRenewalUnits(m) - 1L)
      w.no(e, s"renew-series $id") should include("minimum to renew")
      w.works.exists(_.startsWith("renew-series")) shouldBe false
      w.prints(e, s"series") should include("too few units left to renew")

      setSupply(minRenewalUnits(m))
      w.works should contain(s"renew-series $id")
      w.cli(e, s"renew-series $id")
    }
  }
}
