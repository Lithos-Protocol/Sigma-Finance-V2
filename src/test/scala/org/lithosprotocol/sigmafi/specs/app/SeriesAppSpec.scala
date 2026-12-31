package org.lithosprotocol.sigmafi
package specs.app

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.app.AppSettings
import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard._
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec

class SeriesAppSpec extends AnyPropSpec with SeriesAppSupport with Matchers {
  import SeriesProtocol._

  for (m <- Market.withOracle; lag <- Seq(0, 3)) {
    val s = Scene(m)
    val timing = if (lag == 0) "" else s" (each transaction lands $lag blocks late)"

    property(s"$m series: mint, lend, enter, repay, sweep, mature and close, every step from the command line$timing") {
      withCtx { ctx =>
        val w = funded(ctx, lag)
        val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
        val id = open(w, s)
        val first = w.pool(id)
        first.cash shouldBe s.raw(20)
        first.supply shouldBe s.raw(20) * unitsPerRaw(m)
        first.terms.maturity shouldBe w.h + 4000L
        first.worth(first.supply, w.now) shouldBe (if (s.erg) first.value(w.now) else s.raw(20))
        w.tokens(l)(id) shouldBe first.supply

        // Primary: a borrower's order, filled by anyone from the pool.
        val back = Units.amount(s.raw(5) * 103 / 100, m).split(" ").head
        val order = w.cli(b, s.order(5, back, if (s.erg) 9 else 600, first.terms.maturity)).head
        w.works should contain(s"lend-series $id --order ${order.id}")
        val before = w.balance(b, m)
        w.cli(e, s"lend-series $id --order ${order.id}")
        (w.balance(b, m) - before) should be >= s.raw(5)
        val lent = w.pool(id)
        (lent.count, lent.face, lent.principal) shouldBe ((1L, s.raw(5) * 103 / 100, s.raw(5)))
        val Seq(position) = w.loans(id)
        position.state shouldBe a[LivePosition]

        // Entry: directly, and through a resting order a batcher fills, at one price.
        w.at(w.now + 100)
        w.cli(o, s"deposit-series $id --amount ${s.money(3)}")
        val direct = w.tokens(o)(id)
        val resting = w.cli(o, s"deposit-series $id --amount ${s.money(3)} --queue").head
        w.works should contain(s"fill-series-orders $id ${resting.id}")
        w.cli(e, s"fill-series-orders $id")
        val queued = w.tokens(o)(id) - direct
        // The same money a transaction later: only rounding, and in ERG nothing else, separates them.
        BigDecimal(queued - direct).abs should be <= BigDecimal(direct) / 1000000 + 1
        val grown = w.pool(id)
        grown.cash shouldBe lent.cash + s.raw(6)
        grown.worth(direct, w.now + 8) should (be <= s.raw(3) and be >= s.raw(3) * 9999 / 10000 - 1)

        // Secondary: a lender's whole bond, bought from an ordinary ask.
        val held = w.cli(b, s.order(2, Units.amount(s.raw(2) * 104 / 100, m).split(" ").head, if (s.erg) 4 else 300, first.terms.maturity)).head
        w.cli(l, s"fill-order ${held.id}")
        val ask = w.cli(l, s"sell ${held.id} --market $m --amount 1 --price ${s.money(2)}").head
        w.works should contain(s"lend-series $id --ask ${ask.id}")
        val paid = w.balance(l, m)
        w.cli(e, s"lend-series $id --ask ${ask.id}")
        if (s.erg) (w.balance(l, m) - paid) shouldBe s.raw(2) else (w.balance(l, m) - paid) shouldBe s.raw(2)
        w.pool(id).count shouldBe 2L

        // Early repayment, swept straight from the vault.
        w.at(w.now + 500)
        w.cli(b, s"repay ${w.loans(id).map(_.state).collect { case LivePosition(x) if x.asset == order.id => x.box.id }.head}")
        w.no(e, s"redeem-series $id") should include("pays out from its maturity")
        val sweep = w.works.find(_.startsWith(s"sweep-series $id")).get
        w.cli(e, sweep)
        val swept = w.pool(id)
        swept.count shouldBe 1L
        // Principal and slope of the other loan are untouched.
        (swept.principal, swept.face) shouldBe ((s.raw(2), s.raw(2) * 104 / 100))

        // Maturity: the last borrower repays just before it, and holders leave.
        w.at(first.terms.maturity.toInt - 6)
        w.cli(b, s"repay ${w.loans(id).head.state.asInstanceOf[LivePosition].bond.box.id}")
        w.at(first.terms.maturity.toInt)
        w.no(o, s"redeem-series $id") should include("not swept yet")
        w.no(o, s"redeem-series $id --queue --early") should include("--min")
        val leaving = w.cli(o, s"redeem-series $id --queue").head
        w.works.exists(_.startsWith("fill-series-orders")) shouldBe false
        w.cli(e, s"sweep-series $id")
        w.pool(id).empty shouldBe true
        val owed = w.pool(id).worth(direct + queued, w.now)
        val had = w.balance(o, m)
        w.cli(e, s"fill-series-orders $id ${leaving.id}")
        (w.balance(o, m) - had) should be >= owed
        val end = w.balance(l, m)
        w.cli(l, s"redeem-series $id")
        // The founder, there throughout, earns more than the seed net of the loans' ERG costs.
        if (!s.erg) (w.balance(l, m) - end) should be > s.raw(20)
        info(s"seed ${Units.amount(s.raw(20), m)} came back as ${Units.amount(w.balance(l, m) - end, m)}")
        w.as(e).seriesPools() shouldBe empty
        w.chain.unspent.values.exists(_.additionalTokens.toArray.exists(_._1.toArray.sameElements(id.getBytes))) shouldBe false
      }
    }

    property(s"$m default: nobody buys out the loan's sale, so the series sells the rest in parts and keeps all of it$timing") {
      withCtx { ctx =>
        val w = funded(ctx, lag)
        val (b, e, o) = (borrower(ctx), executor(ctx), other(ctx))
        val id = open(w, s)
        val back = Units.amount(s.raw(5) * 105 / 100, m).split(" ").head
        val order = w.cli(b, s.order(5, back, if (s.erg) 1 else 600, w.pool(id).terms.maturity,
          if (s.erg) s"--collateral-token $SigUsd:1700" else "")).head
        w.cli(e, s"lend-series $id --order ${order.id}")
        val maturity = w.pool(id).terms.maturity.toInt
        val live = w.loans(id).head
        w.at(maturity)
        w.no(e, s"pull-slot ${live.slot.box.id}") should include("not settled")
        w.cli(e, s"liquidate ${live.state.asInstanceOf[LivePosition].bond.box.id}")
        w.no(o, s"deposit-series $id --amount ${s.money(1)}") should include("stopped taking deposits")
        w.cli(o, s"buy-lot ${order.id} --percent 10")
        w.unsold(order.id, early = 1)
        w.works.exists(_.startsWith("pull-slot")) shouldBe false
        w.no(e, s"pull-slot ${live.slot.box.id}") should include("is on sale")
        w.unsold(order.id)
        w.works should contain(s"pull-slot ${live.slot.box.id}")
        w.no(e, s"sweep-series $id ${live.slot.box.id}") should include("pull it first")
        w.no(o, s"redeem-series $id --units 1") should include("units")
        val before = (w.nano(b), w.tokens(b))
        w.cli(e, s"pull-slot ${live.slot.box.id}")
        def auction = w.loans(id).head
        auction.state shouldBe AuctionPosition
        w.no(e, s"sweep-series $id ${auction.slot.box.id}") should include("still selling")
        val face = auction.slot.face
        val cash = auction.slot.held
        (auction.slot.left, auction.slot.heldAtStart) shouldBe ((SalePricing.Whole, cash + (if (s.erg) auction.slot.base - 2 * MinBox - auction.slot.sweepFee else 0L)))
        val missing = SalePricing.debt(face) - auction.slot.heldAtStart
        auction.slot.price(w.now) shouldBe missing
        w.prints(o, "sales") should include(s"buy-slot ${auction.slot.box.id}")
        // Half at 110%, then the rest at the floor, which is 80/110 of its share.
        w.cli(o, s"buy-slot ${auction.slot.box.id} --percent 50")
        auction.state shouldBe AuctionPosition
        BigInt(auction.slot.held - cash) * 2 should be >= missing
        w.at(w.now + 60)
        val half = auction.slot.held
        w.cli(o, s"buy-slot ${auction.slot.box.id}")
        auction.state shouldBe CashPosition
        BigInt(auction.slot.held - half) * 220 should be >= missing * 80
        BigInt(auction.slot.held - half) * 220 should be <= missing * 80 + 2 * 220
        // The borrower is no longer concerned.
        (w.nano(b), w.tokens(b)) shouldBe before
        val had = w.pool(id).cash
        val raised = auction.slot.held
        w.cli(e, s"sweep-series $id")
        (w.pool(id).cash - had) should be >= raised
        w.pool(id).empty shouldBe true
      }
    }
  }

  property("an all-ERG default in an ERG series is split by the bond, with no auction") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(Market.Erg)
      val (b, e) = (borrower(ctx), executor(ctx))
      val id = open(w, s)
      val order = w.cli(b, s.order(5, "5.2", 9, w.pool(id).terms.maturity)).head
      w.cli(e, s"lend-series $id --order ${order.id}")
      w.at(w.pool(id).terms.maturity.toInt)
      val before = w.nano(b)
      w.cli(e, s"liquidate ${w.loans(id).head.state.asInstanceOf[LivePosition].bond.box.id}")
      // The bond's rule pays the series 110% of the 5.2 ERG and the borrower the rest, so the slot has nothing to sell.
      (w.nano(b) - before) shouldBe erg("9") - erg("5.72")
      val slot = w.loans(id).head.slot
      w.cli(e, s"pull-slot ${slot.box.id}")
      (w.nano(b) - before) shouldBe erg("9") - erg("5.72")
      w.loans(id).head.state shouldBe CashPosition
      w.no(e, s"buy-slot ${w.loans(id).head.slot.box.id}") should include("no open auction")
      w.cli(e, s"sweep-series $id")
      w.pool(id).empty shouldBe true
    }
  }

  for (m <- Market.withOracle) property(s"$m a series refuses a bond whose liquidation reserve is under its own, by hand and in a batch") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(m)
      val (b, l, e) = (borrower(ctx), lender(ctx), executor(ctx))
      val id = open(w, s, "--fee-reserve 0.02")
      def ask(reserve: String) = {
        val held = w.cli(b, s.order(2, Units.amount(s.raw(2) * 104 / 100, m).split(" ").head, if (s.erg) 4 else 300, w.pool(id).terms.maturity)).head
        w.cli(l, s"fill-order ${held.id} --fee-reserve $reserve")
        w.cli(l, s"sell ${held.id} --market $m --amount 1 --price ${s.money(2)}").head.id
      }
      val thin = ask("0.019")
      w.no(e, s"lend-series $id --ask $thin") should include("under the series' 0.02 ERG")
      w.works.exists(_.startsWith(s"lend-series $id")) shouldBe false
      w.cli(e, s"lend-series $id --ask ${ask("0.02")}")
      w.pool(id).count shouldBe 1L
    }
  }

  for (charge <- Seq("10", "0")) property(s"a SigUSD default whose sale is bought out is cash at the pull, all of it the series', with a $charge% charge or not") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(Market.SigUsd)
      val (b, e, o) = (borrower(ctx), executor(ctx), other(ctx))
      val id = open(w, s, s"--liquidation-charge $charge --fee-reserve 0.005")
      val order = w.cli(b, s.order(5, "520", 600, w.pool(id).terms.maturity)).head
      w.cli(e, s"lend-series $id --order ${order.id}")
      w.at(w.pool(id).terms.maturity.toInt)
      w.cli(e, s"liquidate ${w.loans(id).head.state.asInstanceOf[LivePosition].bond.box.id}")
      // Someone buys what ends the sale, which leaves the series 572 SigUSD and 0.001 ERG.
      w.cli(o, s"buy-lot ${order.id}")
      val slot = w.loans(id).head.slot
      val before = (w.balance(b, Market.SigUsd), w.pool(id))
      w.works should contain(s"pull-slot ${slot.box.id}")
      w.cli(e, s"pull-slot ${slot.box.id}")
      w.loans(id).head.state shouldBe CashPosition
      w.balance(b, Market.SigUsd) shouldBe before._1
      w.cli(e, s"sweep-series $id")
      val after = w.pool(id)
      after.empty shouldBe true
      (after.cash - before._2.cash) shouldBe 57200L
      // The slot's two boxes come back, and the vault's.
      (after.ergReserve - before._2.ergReserve) shouldBe 3 * MinBox
    }
  }

  property("before maturity: an oracle liquidation blocks entry until it is swept, by hand or by a batcher") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(Market.SigUsd)
      val (b, e, o) = (borrower(ctx), executor(ctx), other(ctx))
      val id = open(w, s)
      val order = w.cli(b, s.order(5, "520", 500, w.pool(id).terms.maturity)).head
      w.cli(e, s"lend-series $id --order ${order.id}")
      val resting = w.cli(o, s"deposit-series $id --amount 100 --queue --expires-in 60").head
      // ERG falls: the loan is short of its ratio but not settled yet.
      w.at(w.now + 40, price * 2)
      w.notes(o, s"deposit-series $id --amount 100").exists(_.contains("less oracle-priced collateral")) shouldBe true
      w.cli(e, s"liquidate ${w.loans(id).head.state.asInstanceOf[LivePosition].bond.box.id}")
      w.no(o, s"deposit-series $id --amount 100") should include("could pay for a loss")
      // While the loan's own sale runs there is nothing for the series to do but wait.
      w.works.exists(_.startsWith("pull-slot")) shouldBe false
      w.works.exists(_.startsWith("fill-series-orders")) shouldBe false
      w.notes(o, s"deposit-series $id --amount 100 --allow-unswept").exists(_.contains("WARNING")) shouldBe true
      w.cli(o, s"buy-lot ${order.id}")
      w.runBatch().filter(_._1.startsWith("pull-slot")).map(_._2) shouldBe Seq(true)
      w.runBatch().filter(_._1.startsWith("sweep-series")).map(_._2) shouldBe Seq(true)
      w.pool(id).empty shouldBe true
      w.cli(e, s"fill-series-orders $id ${resting.id}")
      w.tokens(o).contains(id) shouldBe true
    }
  }

  property("resting orders: owners cancel, anyone refunds after expiry, minimums and the wrong series are refused") {
    withCtx { ctx =>
      val w = funded(ctx)
      val (e, o) = (executor(ctx), other(ctx))
      for (m <- Market.withOracle) {
        val s = Scene(m)
        val id = open(w, s)
        val second = open(w, s)
        val kept = w.cli(o, s"deposit-series $id --amount ${s.money(1)} --queue --expires-in 50").head
        val guarded = w.cli(o, s"deposit-series $id --amount ${s.money(1)} --protected --expires-in 50").head
        w.prints(o, s"series $id") should include("protected deposit")
        val greedy = w.cli(o, s"deposit-series $id --amount ${s.money(1)} --queue --min ${formatUnits(s.raw(2) * unitsPerRaw(m), m)}").head
        w.no(e, s"fill-series-orders $second ${kept.id}") should include("another series")
        w.no(e, s"fill-series-orders $id ${greedy.id}") should include("under its minimum")
        w.no(e, s"cancel-series-order ${kept.id}") should include("only the owner")
        w.no(e, s"refund-series-order ${kept.id}") should include("expires at height")
        w.cli(o, s"cancel-series-order ${greedy.id}")
        val cancelled = w.cli(o, s"deposit-series $id --amount ${s.money(1)} --protected").head
        w.cli(o, s"cancel-series-order ${cancelled.id}")
        w.at(w.now + 50)
        w.no(e, s"fill-series-orders $id ${kept.id}") should include("expired")
        val before = w.balance(o, m)
        w.cli(e, s"pack ${kept.id} ${guarded.id}")
        (w.balance(o, m) - before) should be >= s.raw(2)
        // Several deposits share one transaction and one price.
        val queue = Seq(3, 1, 1).map(n => w.cli(o, s"deposit-series $id --amount ${s.money(n)} --queue").head.id)
        val filled = w.cli(e, s"fill-series-orders $id ${queue.mkString(" ")}")
        val units = filled.take(3).map(_.tokens.head.amount)
        units(0) should (be >= units(1) * 3 and be <= units(1) * 3 + 2)
        units(1) shouldBe units(2)
      }
    }
  }

  property("early redemption takes only the cash held and leaves the unswept loans to those who stay") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(Market.SigUsd)
      val (b, l, e) = (borrower(ctx), lender(ctx), executor(ctx))
      val id = open(w, s)
      val order = w.cli(b, s.order(10, "1040", 1100, w.pool(id).terms.maturity)).head
      w.cli(e, s"lend-series $id --order ${order.id}")
      w.at(w.pool(id).terms.maturity.toInt)
      w.no(l, s"redeem-series $id --early") should include("someone must stay")
      val half = formatUnits(w.pool(id).supply / 2, Market.SigUsd)
      val before = w.balance(l, Market.SigUsd)
      w.cli(l, s"redeem-series $id --early --units $half")
      (w.balance(l, Market.SigUsd) - before) shouldBe 50000L
      val resting = w.cli(l, s"redeem-series $id --early --queue --units 100 --min 40").head
      w.cli(e, s"fill-series-orders $id ${resting.id}")
      w.pool(id).count shouldBe 1L
      w.pool(id).face shouldBe 104000L
    }
  }

  property("the pool refuses what its contracts would, and a pool nobody minted is not a series") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(Market.Erg)
      val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
      val id = open(w, s, s"--lend-from ${w.h + 100}")
      val at = w.pool(id).terms.maturity
      def reason(line: String): String = w.no(e, s"lend-series $id --order ${w.cli(b, line).head.id}")
      reason(s.order(5, "5.2", 9, at)) should include("lends from height")
      w.at(w.h + 100)
      reason(s.order(5, "5.01", 9, at)) should include("for a repayment of at least")
      reason(s.order(5, "5.2", 9, at + 1)) should include("not the series'")
      reason(s.order(5, "5.2", 9, at).replace("oracle --ratio 140", "maturity")) should include("oracle rule")
      reason(s.order(19, "25", 50, at)) should include("over 95%")
      reason(s.order(30, "45", 80, at)) should include("cannot cover")
      reason(s"create-order --market SigUSD --principal 5 --repayment 6 --collateral-erg 50 --maturity $at --exact-maturity " +
        "--liquidation oracle --ratio 140") should include("series lends ERG")
      w.no(o, s"deposit-series $id --amount 0.01") should include("at least 0.1 ERG")
      w.no(l, "create-series --capital 1 --term 4000 --exact-maturity --rates 4:10:50 --collateral-floor 130 --auction-opening 90 --auction-floor 100") should
        include("opens at or above its floor")
      w.no(l, "create-series --capital 1 --term 4000 --exact-maturity --rates 4:10:50 --collateral-floor 130 --auction-opening 250 --auction-floor 90 --fee-reserve 0.0049") should
        include("reserve must be 0.005 to 1 ERG")
      // The same box under the pool script, holding a majority of a token someone minted themselves.
      val real = w.pool(id)
      val fakeId = org.ergoplatform.sdk.ErgoId.create("fe" * 32)
      w.seed(real.box.toUTXO.setTokens(Token(fakeId, real.reserveUnits), real.box.tokens(1)))
      w.no(o, s"deposit-series $fakeId --amount 1") should include("not minted by the standard series mint")
      w.prints(o, "series") should include("were not minted by the series mint")
      w.at(real.terms.cutoff.toInt - 1)
      w.no(o, s"deposit-series $id --amount 1") should include("stopped taking deposits")
    }
  }

  property("genesis: a request can be cancelled, a stale one only cancelled, and a batcher finds the live one") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(Market.SigUsd)
      val (l, e) = (lender(ctx), executor(ctx))
      val request = w.cli(l, s.create).head
      w.works should contain(s"mint-series ${request.id}")
      w.prints(l, "series --mine") should include("waiting to be minted")
      w.no(e, s"cancel-series ${request.id}") should include("only the creator")
      w.at(w.now + 3000)
      w.no(e, s"mint-series ${request.id}") should include("only cancelled")
      val before = w.balance(l, Market.SigUsd)
      w.cli(l, s"cancel-series ${request.id}")
      (w.balance(l, Market.SigUsd) - before) shouldBe s.raw(20)
      w.tokens(l).values.max should be < Long.MaxValue / 2
    }
  }

  property("refresh: an old pool goes alone, an old position keeps its borrower's script disclosed") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(Market.Erg)
      val (b, e) = (borrower(ctx), executor(ctx))
      val id = open(w, s)
      w.cli(e, s"lend-series $id --order ${w.cli(b, s.order(5, "5.2", 9, w.pool(id).terms.maturity)).head.id}")
      val slot = w.loans(id).head.slot
      w.no(e, s"refresh ${slot.box.id}") should include("can be refreshed from height")
      w.at(w.now + 525700)
      val poolBox = w.pool(id).box
      val fresh = w.cli(e, s"refresh ${poolBox.id}").head
      (poolBox.value - fresh.value) shouldBe StandardProtocol.RefreshBounty
      w.cli(e, s"refresh ${slot.box.id}")
      val moved = w.loans(id).head
      moved.slot.borrowerHash.toSeq shouldBe slot.borrowerHash.toSeq
      moved.slot.box.value should be < slot.box.value
      moved.slot.box.value should be >= MinBox + slot.pullFee + slot.sweepFee
      info(s"slot refreshed for ${slot.box.value - moved.slot.box.value} nanoERG")
    }
  }

  property("a SigUSD series runs short of ERG, buys more for its SigUSD from anyone, and lends again") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(Market.SigUsd)
      val (b, e, o) = (borrower(ctx), executor(ctx), other(ctx))
      // Enough ERG for one loan, and a target of a few.
      val id = open(w, s, "--erg-reserve 0.1 --erg-target 0.4")
      val at = w.pool(id).terms.maturity
      val Seq(first, second) = Seq.fill(2)(w.cli(b, s.order(5, "520", 500, at)).head.id)
      w.cli(e, s"lend-series $id --order $first")
      val short = w.no(e, s"lend-series $id --order $second")
      short should include("cannot cover")
      short should include("refill-series")

      val before = w.pool(id)
      val gap = erg("0.4") - before.ergReserve
      w.no(o, s"refill-series $id --amount 0.4") should include("buys at most")
      w.no(o, s"refill-series $id --amount 0.005") should include("at least 0.01 ERG")
      w.no(o, s"refill-series ${open(w, Scene(Market.Erg))}") should include("only a SigUSD series")
      val had = w.balance(o, Market.SigUsd)
      w.cli(o, s"refill-series $id")
      val after = w.pool(id)
      after.ergReserve shouldBe erg("0.4")
      val paid = (BigInt(gap) * 100 * 10200 / (BigInt(price) * 10000)).toLong
      (w.balance(o, Market.SigUsd) - had) shouldBe paid
      (before.cash - after.cash) shouldBe paid
      after.state shouldBe before.state
      w.no(o, s"refill-series $id") should include("buys ERG only up to")
      w.cli(e, s"lend-series $id --order $second")

      // What that loan used is too little for the premium to pay a miner fee, so a batcher waits. A wider gap it sees,
      // and fills only when asked to use its own ERG.
      w.works should not contain s"refill-series $id"
      val wide = open(w, s, "--erg-reserve 0.1 --erg-target 2")
      w.works should contain(s"refill-series $wide")
      w.runBatch().exists(_._1.startsWith("refill-series")) shouldBe false
      w.as(e).runBatch(line => scala.util.Try(w.cli(e, line)).isSuccess, maxRounds = 1, refill = true) should
        contain(s"refill-series $wide" -> true)
      w.pool(wide).ergReserve shouldBe erg("2")

      // A gift has no limit, needs no price, and still works when the series buys no more.
      w.no(o, s"refill-series $id --gift") should include("--amount")
      val held = w.pool(id).ergReserve
      w.cli(o, s"refill-series $id --gift --amount 1")
      w.pool(id).ergReserve shouldBe held + erg("1")
      w.at(at.toInt - 30)
      w.no(o, s"refill-series $id") should include("until height")
      w.cli(o, s"refill-series $id --gift --amount 0.02")
    }
  }

  property("a series states what its curve earns, and one loan's repayment comes to that average") {
    withCtx { ctx =>
      val w = funded(ctx)
      val expected = Seq("4:10:50" -> Seq(588L, 700L, 844L, 984L), "4:16:60" -> Seq(775L, 1000L, 1189L, 1355L))
      for ((rates, averages) <- expected) {
        val id = w.cli(lender(ctx), Scene(Market.Erg).create.replace("4:10:50", rates).replace("--capital 20", "--capital 900")).head
        w.cli(executor(ctx), s"mint-series ${id.id}")
        val p = w.pool(id.id)
        Seq(5000L, 8000L, 9000L, 9500L).map(p.terms.averageRateBps) shouldBe averages
        w.prints(lender(ctx), s"series ${id.id}") should include(s"${Units.percent(averages(1))} on average with 80")
        for ((lent, average) <- Seq(5000L, 8000L, 9000L, 9500L).zip(averages)) {
          val price = p.cash / 10000 * lent
          val interest = p.minimumFace(price, w.now, primary = true, 0L) - price - p.fixedCharge(0L)
          val paid = BigDecimal(interest) * 262800 * 10000 / (BigDecimal(price) * (p.terms.maturity - w.now))
          // The pool first pays the fill's own costs, so on a large pool the loan uses a hair more of it than named.
          withClue(s"$rates at $lent: ")((paid - average).abs should be < BigDecimal(1))
        }
      }
    }
  }

  property("a loan too small for the liquidation reserve is refused, and a series that could never lend is not posted") {
    withCtx { ctx =>
      val w = funded(ctx)
      val (b, l, e) = (borrower(ctx), lender(ctx), executor(ctx))
      val id = open(w, Scene(Market.Erg))
      val line = s"create-order --principal 0.1 --repayment 0.13 --collateral-erg 0.3 --maturity ${w.pool(id).terms.maturity} " +
        "--exact-maturity --liquidation oracle --ratio 140"
      w.no(e, s"lend-series $id --order ${w.cli(b, line).head.id}") should include("too small for the series' 0.05 ERG liquidation reserve")
      w.no(l, "create-series --capital 1 --term 4000 --exact-maturity --rates 4:10:50 --collateral-floor 105 --auction-opening 250 --auction-floor 90") should
        include("could never lend")
    }
  }

  /** Reads names as a wallet does: from R4 to R6 of the first output that holds the new token. */
  for (m <- Market.withOracle) property(s"$m series: every token it issues has an EIP-4 name, description and decimals") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(m)
      def named(outputs: Seq[InputUTXO], id: ErgoId): Seq[String] = {
        val issuing = outputs.find(_.tokens.exists(_.id == id)).get
        (4 to 6).map(r => StandardMetadata.text(bytesReg(issuing, r).get))
      }
      val posted = w.cli(lender(ctx), s.create)
      val maturity = w.h + 4000L
      named(posted, posted.head.tokens.head.id) shouldBe Seq("ZC Pooled Bond Series Slot",
        s"""{"zcs":1,"type":"series slot","market":"$m","maturity":$maturity,"note":"Verify on chain."}""", "0")

      val minted = w.cli(executor(ctx), s"mint-series ${posted.head.id}")
      val id = posted.head.id
      named(minted, id) shouldBe StandardMetadata.series(m, w.pool(id).terms, w.pool(id).slotToken)
      // The code is the start of the slot token's id, which the pool holds: the unit's own id depends on its name.
      val code = w.pool(id).slotToken.toString.take(6).toUpperCase
      code should not be id.toString.take(6).toUpperCase
      named(minted, id).head shouldBe s"ZC Pool Series #$code"
      w.prints(lender(ctx), s"series $id") should include(s"pool code $code")

      val back = Units.amount(s.raw(5) * 103 / 100, m).split(" ").head
      val order = w.cli(borrower(ctx), s.order(5, back, if (s.erg) 9 else 600, maturity)).head
      val lent = w.cli(executor(ctx), s"lend-series $id --order ${order.id}")
      val bond = named(lent, order.id)
      bond.head shouldBe "ZC Bond Unit"
      bond(1) should include(s""""market":"$m"""")
      bond(2) shouldBe "0"
    }
  }

  property("storage-rent age: the client offers no old box as an owner's consent, and trusts no order spent that late") {
    withCtx { ctx =>
      val w = funded(ctx)
      val b = borrower(ctx)
      val s = Scene(Market.Erg)
      val made = w.h
      val end = made + 1100000L
      val order = w.cli(b, s.order(5, "5.2", 9, end)).head
      // Every wallet box was made by now: past the limit none of them can cancel, until a new one arrives.
      w.at(made + 1051200)
      w.no(b, s"cancel-order ${order.id}") should include("about four years old")
      w.chain.add(UTXO(scriptOf(b), erg("1")).setCreationHeight(w.now).toInput(ctx, ErgoId.create("77" * 32), 0.toShort)
        .input.asInstanceOf[org.ergoplatform.appkit.impl.InputBoxImpl].getErgoBox)
      w.cli(b, s"cancel-order ${order.id}")

      w.at(made)
      val filled = w.cli(b, s.order(5, "5.2", 9, end)).head
      val bond = protocol.asBond(w.cli(lender(ctx), s"fill-order ${filled.id} --allow-liquidatable")(1)).get
      w.now = made + 1060000
      /** The node's word for the height the order was spent at. */
      def verified(spentAt: Option[Int]): Boolean = new StandardApp(ctx, new FakeNode(w.chain, b) {
        override def transactionById(id: String) = super.transactionById(id).map(j => spentAt.fold(j)(h =>
          j.deepMerge(io.circe.Json.obj("inclusionHeight" -> io.circe.Json.fromInt(h)))))
      }, AppSettings(), _ => (), protocol) { override def height: Int = w.now }.originVerified(bond)
      verified(Some(made + 1051199)) shouldBe true
      verified(Some(made + 1051200)) shouldBe false
      verified(None) shouldBe false
    }
  }

  property("a series on rules this client does not know: it mints and is shown, but takes no money and lends none") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(Market.Erg)
      val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
      val standard = w.pool(open(w, s))
      w.prints(o, s"series ${standard.lpId}") should (include("pricing rule: average of the rate curve") and
        include("settlement rule: falling auction") and not include "does not know")
      val odd = Array.fill[Byte](32)(7)
      val r = standard.rules
      for ((rules, role) <- Seq(r.copy(policy = odd) -> "collateral policy", r.copy(pricing = odd) -> "pricing rule",
        r.copy(settlement = odd) -> "settlement rule")) withClue(s"$role: ") {
        val posted = w.cli(l, s.create).head
        w.chain.unspent.remove(posted.id.toString)
        val id = w.cli(l, s"mint-series ${w.seed(posted.toUTXO.withRegNum(7, bytesValue(hashOf(l.getAddress.getErgoAddress.script) ++ rules.bytes))).id}")(1).tokens.head.id
        w.pool(id).rules.same(rules) shouldBe true
        w.prints(o, s"series $id") should include(s"runs a $role this client does not know")
        w.prints(o, "series") should include(s"runs a $role this client does not know")
        w.no(o, s"deposit-series $id --amount 1") should include(role)
        w.no(o, s"deposit-series $id --amount 1 --queue") should include(role)
        val order = w.cli(b, s.order(5, "5.2", 9, w.pool(id).terms.maturity)).head.id
        w.no(e, s"lend-series $id --order $order") should include(role)
        w.works.exists(_.startsWith(s"lend-series $id")) shouldBe false
      }
    }
  }

  for (m <- Market.withOracle) property(s"$m a lot under an unknown settlement rule: not for sale here until the contract's last resort, then swept") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(m)
      val (b, e, o) = (borrower(ctx), executor(ctx), other(ctx))
      val id = open(w, s)
      val back = Units.amount(s.raw(5) * 105 / 100, m).split(" ").head
      val order = w.cli(b, s.order(5, back, if (s.erg) 9 else 600, w.pool(id).terms.maturity)).head
      w.cli(e, s"lend-series $id --order ${order.id}")
      w.at(w.pool(id).terms.maturity.toInt)
      w.cli(e, s"liquidate ${w.loans(id).head.state.asInstanceOf[LivePosition].bond.box.id}")
      w.unsold(order.id)
      // The same position as a series on another settlement rule would hold it.
      val slot = w.loans(id).head.slot
      w.chain.unspent.remove(slot.box.id.toString)
      w.seed(slot.box.toUTXO.withRegNum(7, bytesValue(slot.ids.take(64) ++ Array.fill[Byte](32)(7))))
      def held = w.loans(id).head.slot
      if (s.erg) {
        // All ERG: only the rule may divide it, or time move it on. The spec's chain stamps every output at one height,
        // which would make this vault as old as the loan, so it is stamped now, as a node wallet does.
        val vault = w.loans(id).head.state.asInstanceOf[SettledPosition].settlement.box
        w.chain.unspent.remove(vault.id.toString)
        w.seed(vault.toUTXO.setCreationHeight(w.now))
        w.no(e, s"pull-slot ${held.box.id}") should include("has not waited long enough")
        w.works.exists(_.startsWith("pull-slot")) shouldBe false
        w.at(w.now + 2200)
      }
      w.works should contain(s"pull-slot ${held.box.id}")
      w.cli(e, s"pull-slot ${held.box.id}")
      w.loans(id).head.state shouldBe AuctionPosition
      w.prints(o, s"series $id") should include("by a rule this client does not know until")
      w.no(o, s"buy-slot ${held.box.id}") should include("without it after height")
      w.at(held.auctionEnd.toInt)
      w.no(o, s"buy-slot ${held.box.id}") should include("without it after height")
      w.at(w.now + 1080)
      w.no(o, s"buy-slot ${held.box.id} --percent 50") should include("sells only whole")
      // Halfway down from 110% of the repayment, on top of what the lot already holds.
      val price = held.held + held.face * 55 / 100
      held.lastResort(w.now) shouldBe Some(price)
      w.cli(o, s"buy-slot ${held.box.id}")
      w.loans(id).head.state shouldBe CashPosition
      held.held shouldBe price
      w.cli(e, s"sweep-series $id")
      w.pool(id).empty shouldBe true
    }
  }
}
