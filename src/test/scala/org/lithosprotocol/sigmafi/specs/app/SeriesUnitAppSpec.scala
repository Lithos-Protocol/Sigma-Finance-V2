package org.lithosprotocol.sigmafi
package specs.app

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard._
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec

/** Units of a series sold to lend offers and to people, from the command line and by the batch scan. */
class SeriesUnitAppSpec extends AnyPropSpec with SeriesAppSupport with Matchers {
  import SeriesProtocol._

  private def text(m: Market, raw: Long): String = Units.amount(raw, m).split(" ").head

  /** A series with one loan for each ratio in `ratios`, all fresh, and its maturity. */
  private def lending(w: SeriesWorld, s: Scene, ratios: Seq[Int], extra: String = ""): ErgoId = {
    val id = open(w, s, extra)
    ratios.foreach { r =>
      val order = w.cli(borrower(w.ctx), s.order(5, text(s.m, s.raw(5) * 103 / 100), if (s.erg) 9 else 600, w.pool(id).terms.maturity, s"--ratio $r")).head
      w.cli(executor(w.ctx), s"lend-series $id --order ${order.id}")
    }
    id
  }
  private def offerLine(s: Scene, capital: Int, more: String = "", floor: Int = 130): String =
    s"create-offer --market ${s.m} --capital ${s.money(capital)} --yield 1 --collateral-floor $floor --expires-in 5000 $more"
  private def sellLine(s: Scene, id: ErgoId, units: Long, price: Int, more: String = ""): String =
    s"sell $id --market ${s.m} --amount $units --price ${s.money(price)} $more"

  for (m <- Market.withOracle; lag <- Seq(0, 3)) property(s"$m units: sold to a lend offer by the batch, then redeemed by its owner" +
    (if (lag == 0) "" else s" (each transaction lands $lag blocks late)")) {
    withCtx { ctx =>
      val s = Scene(m)
      val w = funded(ctx, lag)
      val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
      val id = lending(w, s, Seq(140, 140), if (s.erg) "" else "--erg-target 0")
      val pool = w.pool(id)
      val half = pool.supply / 2
      w.notes(l, sellLine(s, id, half, 10)).mkString(" ") should include("only from the deposit cutoff")
      val ask = w.cli(l, sellLine(s, id, half, 10, "--expires-in 5000")).head
      w.notes(o, offerLine(s, 30)).mkString(" ") should include("buys units of series pools")
      val offer = w.cli(o, offerLine(s, 30)).head
      w.at(pool.terms.cutoff.toInt - 6)
      w.no(e, s"match-offer ${offer.id} --ask ${ask.id}") should include("from the deposit cutoff")
      w.works.filter(_.startsWith("match-offer")) shouldBe empty

      w.at(pool.terms.cutoff.toInt)
      val command = s"match-offer ${offer.id} --ask ${ask.id}"
      w.works should contain(command)
      w.notes(e, command).mkString(" ") should include("redeem-series")
      val paid = w.balance(l, m)
      w.cli(e, command)
      w.tokens(o)(id) shouldBe half
      (w.balance(l, m) - paid) shouldBe s.raw(10)

      // The loans are repaid, and the offer's owner takes out more than the offer paid.
      w.at(w.now + 100)
      w.loans(id).map(_.state).collect { case LivePosition(x) => x.box.id }.foreach(x => w.cli(b, s"repay $x"))
      w.cli(e, s"sweep-series $id")
      w.at(pool.terms.maturity.toInt)
      val before = w.balance(o, m)
      w.cli(o, s"redeem-series $id")
      (w.balance(o, m) - before) should be > s.raw(10)
    }
  }

  for (m <- Market.withOracle) property(s"$m units: an offer counts only loans it would buy, and takes part of an ask it cannot afford whole") {
    withCtx { ctx =>
      val s = Scene(m)
      val w = funded(ctx)
      val (l, e, o) = (lender(ctx), executor(ctx), other(ctx))
      val id = lending(w, s, Seq(140, 160))
      val pool = w.pool(id)
      w.at(pool.terms.cutoff.toInt)
      val half = pool.supply / 2
      // Half the units claim about 10 with both loans, 7.5 with one.
      val dear = w.cli(l, sellLine(s, id, half, 10)).head
      // An offer that holds too little for the whole ask buys what it can.
      val small = w.cli(o, offerLine(s, 4)).head
      val part = w.works.find(_.startsWith(s"match-offer ${small.id} --ask ${dear.id} --amount ")).get
      val rest = w.cli(e, part).flatMap(protocol.asAsk).head.box
      val bought = w.tokens(o)(id)
      bought should be > 0L

      // One loan is repaid. Until it is swept its money is not in the pool, and it counts as nothing.
      w.cli(borrower(ctx), s"repay ${w.loans(id).map(_.state).collectFirst { case LivePosition(x) => x.box.id }.get}")
      val large = w.cli(o, offerLine(s, 30)).head
      val refusal = w.no(e, s"match-offer ${large.id} --ask ${rest.id}")
      refusal should include("1 loan(s) count as nothing")
      refusal should include("repaid, not swept yet")
      val fair = w.cli(l, sellLine(s, id, pool.supply / 4, 3)).head
      w.works should contain(s"match-offer ${large.id} --ask ${fair.id}")
      w.cli(e, s"match-offer ${large.id} --ask ${fair.id}")
      w.tokens(o)(id) shouldBe bought + pool.supply / 4
    }
  }

  for (m <- Market.withOracle) property(s"$m units: an offer refuses a series whose own terms are weaker than it asks") {
    withCtx { ctx =>
      val s = Scene(m)
      val w = funded(ctx)
      val (l, e, o) = (lender(ctx), executor(ctx), other(ctx))
      val id = open(w, s)
      val quick = "--auction-length 59"
      w.notes(l, s"${s.create} $quick").mkString(" ") should include("no lend offer will buy units of this series")
      w.notes(l, s.create).mkString(" ") should not include "no lend offer"
      // One that opens too high keeps every buyer out until its lots are free.
      w.notes(l, s"${s.create} --auction-opening 120").mkString(" ") should include("offers ask for exactly 110%")
      val weak = open(w, s, quick)
      w.notes(l, sellLine(s, weak, w.pool(weak).supply / 2, 9)).mkString(" ") should include("no lend offer buys units of this series")
      w.at(w.pool(id).terms.cutoff.toInt)
      val ask = w.cli(l, sellLine(s, id, w.pool(id).supply / 2, 9)).head
      val weakAsk = w.cli(l, sellLine(s, weak, w.pool(weak).supply / 2, 9)).head
      def refused(ask: InputUTXO, more: String = "", floor: Int = 130): String = {
        val offer = w.cli(o, offerLine(s, 30, more, floor)).head
        val why = w.no(e, s"match-offer ${offer.id} --ask ${ask.id}")
        w.works.filter(_.contains(s"${offer.id} --ask ${ask.id}")) shouldBe empty
        w.cli(o, s"cancel-offer ${offer.id}")
        why
      }
      refused(weakAsk) should include("its auction's price halves in 59 blocks")
      refused(ask, floor = 150) should include("under the offer's 150%")
      refused(ask, "--oracle-age 31") should include("under the offer's 31")
      refused(ask, "--fee-reserve 0.06") should include("liquidation reserve")
      val offer = w.cli(o, offerLine(s, 30)).head
      w.works should contain(s"match-offer ${offer.id} --ask ${ask.id}")
      w.cli(e, s"match-offer ${offer.id} --ask ${ask.id}")
    }
  }

  for (m <- Market.withOracle) property(s"$m units: a series that renews sells to an offer, less the fee its window may cost") {
    withCtx { ctx =>
      val s = Scene(m)
      val w = funded(ctx)
      val (l, e, o) = (lender(ctx), executor(ctx), other(ctx))
      val id = open(w, s, "--renews 8000 --window 720" + (if (s.erg) "" else " --erg-target 0"))
      val pool = w.pool(id)
      pool.repays(Nil, w.now, price) shouldBe BigInt(pool.cash) - (if (s.erg) pool.terms.sweepFee else 0L)
      w.at(pool.terms.cutoff.toInt)
      val ask = w.cli(l, sellLine(s, id, pool.supply / 2, 9)).head
      val offer = w.cli(o, offerLine(s, 30)).head
      // The command names the most it can claim, so the contract would refuse a unit more than this.
      w.cli(e, s"match-offer ${offer.id} --ask ${ask.id}")
      w.tokens(o)(id) shouldBe pool.supply / 2
    }
  }

  for (m <- Market.withOracle) property(s"$m units: an offer can leave them out, and says so") {
    withCtx { ctx =>
      val s = Scene(m)
      val w = funded(ctx)
      val (l, e, o) = (lender(ctx), executor(ctx), other(ctx))
      val id = lending(w, s, Seq(140))
      w.at(w.pool(id).terms.cutoff.toInt)
      val ask = w.cli(l, sellLine(s, id, w.pool(id).supply / 2, 9)).head
      w.notes(o, offerLine(s, 30, "--no-pooled-units")).mkString(" ") should include("buys no units of series pools")
      val offer = w.cli(o, offerLine(s, 30, "--no-pooled-units")).head
      protocol.asOffer(offer).get.unitRule shouldBe None
      w.no(e, s"match-offer ${offer.id} --ask ${ask.id}") should include("does not buy units of series pools")
      w.works.filter(_.startsWith("match-offer")) shouldBe empty
      w.prints(e, "offers") should include("buys no units of series pools")
      w.prints(e, "asks") should include("units of a series pool")
    }
  }

  for (m <- Market.withOracle) property(s"$m units: a person can sell and buy them, but never those of a pool no series mint made") {
    withCtx { ctx =>
      val s = Scene(m)
      val w = funded(ctx)
      val (l, o) = (lender(ctx), other(ctx))
      val id = lending(w, s, Seq(140))
      val pool = w.pool(id)
      w.no(l, s"sell $id --market $m --amount 1000 --yield 5") should include("fixed --price only")
      if (!s.erg) w.notes(l, s"sell $id --market $m --amount 5 --price 1").mkString(" ") should include("rounds to nothing")
      val ask = w.cli(l, sellLine(s, id, pool.supply / 2, 9)).head
      val notes = w.notes(o, s"buy ${ask.id}").mkString(" ")
      notes should include("if every loan is repaid")
      notes should include("you redeem them yourself")
      w.cli(o, s"buy ${ask.id}")
      w.tokens(o)(id) shouldBe pool.supply / 2

      // The same pool box around a token someone made themselves.
      val fake = ErgoId.create("fa" * 32)
      w.seed(pool.box.toUTXO.setTokens(Token(fake, pool.reserveUnits) +: pool.box.tokens.tail: _*))
      w.fund(l, erg("1"), Token(fake, 1000L))
      w.no(l, s"sell $fake --market $m --amount 1000 --price ${s.money(1)}") should include("did not mint it")
      val seller = bytesValue(hashOf(scriptOf(l).ergoTree))
      val planted = w.seedFrom(l, UTXO(protocol.loan(m).saleOrder, 3000000L, Seq(Token(fake, 1000L)),
        Seq(seller, longsValue(s.raw(1), 1000L, 1L, w.now + 4000L))))
      w.no(o, s"buy ${planted.id}") should include("did not mint it")
      w.cli(o, offerLine(s, 30))
      w.at(pool.terms.cutoff.toInt)
      w.works.filter(_.contains(planted.id.toString)) shouldBe empty
      w.prints(o, "asks") should include("did not mint it")
    }
  }
}
