package org.lithosprotocol.sigmafi
package specs.app

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.mutations._
import org.lithosprotocol.sigmafi.standard._
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec

import scala.util.Try

/**
 * Boxes nobody can serve must not stop a batcher serving the rest (fresh audit of 27 December 2026, F2). Their owner's
 * script is so long that the box it is paid in needs more ERG than it gets: a wallet signs that, and a node refuses it.
 */
class SeriesBatchStallSpec extends AnyPropSpec with SeriesAppSupport with Matchers {

  /** Runs a batch as a node would see it: a refused transaction leaves its inputs unspent, where FakeChain drops them. */
  private def batch(w: SeriesWorld, rounds: Int = 5, refuse: String => Boolean = _ => false): Seq[(String, Boolean)] = {
    val p = executor(w.ctx)
    w.as(p).runBatch(line => !refuse(line) && {
      val (unspent, spent) = (w.chain.unspent.toSeq, w.chain.spent.toMap)
      val done = Try(w.cli(p, line)).isSuccess
      if (!done) {
        w.chain.unspent.clear(); w.chain.unspent ++= unspent
        w.chain.spent.clear(); w.chain.spent ++= spent
      }
      done
    }, maxRounds = rounds)
  }

  /** About 2,800 bytes that the poster discloses. */
  private def long(ctx: BlockchainContext): Contract = Contract.fromErgoContract(ctx.compileContract(ConstantsBuilder.empty(),
    s"""{ sigmaProp(SELF.R4[Coll[Byte]].get == fromBase16("${"ab" * 2800}")) }"""))

  private def renewing(w: SeriesWorld, s: Scene): org.ergoplatform.sdk.ErgoId = {
    val request = w.cli(lender(w.ctx), s.create.replace("--term 4000", "--term 9000") + " --renews 9000 --window 720 --auction-expiry 360").head
    w.cli(executor(w.ctx), s"mint-series ${request.id}")
    request.id
  }

  property("a redemption its owner's script makes unpayable is passed over: the others fill and the series renews") {
    withCtx { ctx =>
      val (w, s) = (funded(ctx), Scene(Market.Erg))
      val (l, e, o) = (lender(ctx), executor(ctx), other(ctx))
      val id = renewing(w, s)
      w.cli(o, s"deposit-series $id --amount 5")
      val honest = w.cli(o, s"redeem-series $id --queue").head
      val script = long(ctx)
      val bad = w.seedDisclosing(l, UTXO(SeriesProtocol.pinned.market(Market.Erg).intent, MinBox + 6000000L, Seq(Token(id, 1000L)),
        Seq(bytesValue(hashOf(script.ergoTree)), bytesValue(id.getBytes), longsValue(1L, 0L, 6000000L, Int.MaxValue.toLong))), script)
      w.at(w.pool(id).terms.maturity.toInt)
      w.no(e, s"fill-series-orders $id ${bad.id}") should include("does not carry enough ERG for a box with its owner's script")
      batch(w).filterNot(_._2) shouldBe empty
      w.chain.unspent.contains(honest.id.toString) shouldBe false
      w.chain.unspent.contains(bad.id.toString) shouldBe true
      val opened = w.pool(id).terms
      opened.windowEnd should be > 0L
      w.at(opened.windowEnd.toInt)
      batch(w).filterNot(_._2) shouldBe empty
      w.pool(id).terms.maturity should be > opened.maturity
    }
  }

  property("orders that fail together are tried alone, and the rest go on without the one that fails") {
    withCtx { ctx =>
      val (w, s) = (funded(ctx), Scene(Market.Erg))
      val (e, o) = (executor(ctx), other(ctx))
      val id = open(w, s)
      val bad = w.cli(o, s"deposit-series $id --amount 1 --queue --batcher-fee 0.02").head
      val good = Seq("0.01", "0.009", "0.008").map(f => w.cli(o, s"deposit-series $id --amount 1 --queue --batcher-fee $f").head)
      // Refused by the node for a reason the client cannot see.
      val log = batch(w, refuse = _.contains(bad.id.toString)).map(_._1).filter(_.startsWith("fill-series-orders"))
      good.foreach(g => w.chain.unspent.contains(g.id.toString) shouldBe false)
      w.chain.unspent.contains(bad.id.toString) shouldBe true
      // Four together, the bad one, a good one, and the last two together.
      log.map(_.split(" ").length - 2) shouldBe Seq(4, 1, 1, 2)
      log.count(_.contains(bad.id.toString)) shouldBe 2
      w.works should contain(s"fill-series-orders $id ${bad.id}")
    }
  }

  property("an offer that cannot deliver to its owner's script leaves the order to the next offer") {
    withCtx { ctx =>
      val (w, s) = (funded(ctx), Scene(Market.Erg))
      val order = w.cli(borrower(ctx), s.order(5, "6", 12, w.h + 20000L)).head
      val honest = w.cli(other(ctx), "create-offer --market ERG --capital 20 --yield 1 --collateral-floor 130 --expires-in 5000").head
      val script = long(ctx)
      val terms = longsReg(honest, 5).get.toSeq.updated(3, 6000000L)
      val bad = w.seedDisclosing(lender(ctx), honest.toUTXO.withRegNum(4, bytesValue(hashOf(script.ergoTree))).withRegNum(5, longsValue(terms: _*)), script)
      w.no(executor(ctx), s"match-offer ${bad.id} --order ${order.id}") should include("a box of its size needs")
      w.works.filter(_.startsWith("match-offer")) shouldBe Seq(s"match-offer ${honest.id} --order ${order.id}")
      batch(w).filterNot(_._2) shouldBe empty
      w.chain.unspent.contains(order.id.toString) shouldBe false
    }
  }

  property("an ask that cannot be paid does not keep a series from its next best loan") {
    withCtx { ctx =>
      val (w, s) = (funded(ctx), Scene(Market.SigUsd))
      val (b, l, e) = (borrower(ctx), lender(ctx), executor(ctx))
      val id = open(w, s)
      val maturity = w.pool(id).terms.maturity
      // A bond whose unit sells for little, so that it is the best loan, but a SigUSD payout carries only 0.001 ERG.
      val filled = w.cli(l, s"fill-order ${w.cli(b, s.order(2, "300", 600, maturity)).head.id}")
      val bond = filled.flatMap(protocol.asBond).head
      val script = long(ctx)
      val ask = w.cli(l, s"sell ${bond.asset} --market SigUSD --amount 1 --price 100").head
      val bad = w.seedDisclosing(l, ask.toUTXO.withRegNum(4, bytesValue(hashOf(script.ergoTree))), script)
      w.chain.unspent.remove(ask.id.toString)
      val order = w.cli(b, s.order(5, "520", 600, maturity)).head
      w.no(e, s"lend-series $id --ask ${bad.id}") should include("a box of its size needs")
      w.works.filter(_.startsWith("lend-series")) shouldBe Seq(s"lend-series $id --order ${order.id}")
    }
  }
}
