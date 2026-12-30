package org.lithosprotocol.sigmafi
package specs.series

import org.lithosprotocol.sigmafi.mutations.{Contract, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}
import org.lithosprotocol.sigmafi.standard.{Market, SeriesContracts, SeriesRules}
import sigma.Coll
import sigma.ast.SCollection.SByteArray

class SeriesMintSpec extends SeriesSuite {
  import BondSpecBase._

  property("trees: version 3, one template per market pair, every counterparty pinned, everything below 4 KB") {
    withCtx { ctx =>
      val set = SeriesContracts.compile(ctx)
      val zc = ZcStandardSpecBase.compiled(ctx)
      def pins(holder: Contract, hash: Array[Byte], expected: Boolean = true): Unit =
        holder.ergoTree.constants.exists(c => c.tpe == SByteArray &&
          c.value.asInstanceOf[Coll[Byte]].toArray.sameElements(hash)) shouldBe expected
      set.entries.foreach { e =>
        withClue(e.label) {
          e.contract.ergoTree.version shouldBe 3
          e.contract.propBytes.length should be < 4000
          info(s"${e.label}: ${if (e.expression) e.contract.valueBytes.length else e.contract.propBytes.length} bytes")
        }
      }
      Market.withOracle.foreach { m =>
        val c = set.market(m)
        // The unit rule names SigUSD in both markets, which is also the SigUSD one's currency: one constant there, two in ERG's.
        // It is an expression, so nothing looks for its template.
        c.entries.zip(set.market(Market.Erg).entries).filterNot(_._1._1 == "UnitClaim").foreach { case ((_, a), (_, b)) =>
          a.ergoTree.template.toSeq shouldBe b.ergoTree.template.toSeq
        }
        Seq(c.guard, c.slot, c.intent).foreach(x => pins(c.mint, x.hashedPropBytes))
        Seq(c.mint, c.guard, zc.market(m).bond).foreach(x => pins(c.unitClaim, x.hashedPropBytes))
        pins(c.unitClaim, c.pins(SeriesRules.of(zc.market(m).policy, c.curvePricing, c.auctionSettlement)))
        pins(zc.market(m).offer, c.unitClaim.hashedValueBytes, expected = false)
        Seq(c.slot, c.intent, c.lithosOrder).foreach(pins(_, c.guard.hashedPropBytes))
        Seq(c.slot, c.sweepSlots, c.lithosOrder).foreach(pins(_, zc.vault.hashedPropBytes))
        Seq(c.fillPrimary, c.buySecondary).foreach { p =>
          val z = zc.market(m)
          Seq(z.order, z.pricedOrder, z.bond).foreach(x => pins(p, x.hashedPropBytes))
        }
        pins(c.lithosOrder, SeriesContracts.Lithos.gate.hashedPropBytes)
        val ops = c.guard.ergoTree.constants.find(_.tpe == sigma.ast.SCollection(SByteArray)).get
          .value.asInstanceOf[Coll[Coll[Byte]]].toArray.toSeq.map(_.toArray.toSeq)
        ops shouldBe Seq(c.fillPrimary, c.buySecondary, c.depositRedeem, c.sweepSlots, c.refresh, c.refillErg, c.renew).map(_.hashedValueBytes.toSeq)
      }
    }
  }

  property("pins: the shipped trees and the reference document match the sources") {
    withCtx(ctx => SeriesReference.check(ctx))
  }

  for (kind <- kinds) {
    property(s"$kind genesis: the request mints 2N+1 units and the first loan spends its pool") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val g = genesis(w)
        val mint = accepts(w.runner, g.tx())
        val pool = output(mint, 1)
        output(mint, 0).tokens.head.amount + pool.tokens.head.amount shouldBe issued
        pool.tokens(1).amount shouldBe Long.MaxValue
        w.state(pool) shouldBe Seq(0L, 0L, 0L, 0L, 0L)
        val p = w.lend(pool, w.basicPrice)
        p.slot.tokens(1) shouldBe Token(pool.tokens(1).id, 1L)
        p.pool.tokens(1).amount shouldBe Long.MaxValue - 1
        w.state(p.pool) shouldBe Seq(1L, p.face, p.price, w.slope(p.face, p.price, w.h), batchingFee)
        info(s"$kind bytes: pool ${pool.bytes.length}, slot ${p.slot.bytes.length}, first fill")
      }
    }

    property(s"$kind mint rejects counterfeit supply, diverted shares, altered state and a lost seed") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val g = genesis(w)
        accepts(w.runner, g.tx())
        rejectsAtSigning(w.runner, genesis(w, markers = Long.MaxValue - 1).tx())
        rejectsAtSigning(w.runner, g.tx(pool = g.initial.removeToken(g.input.id, 1)))
        rejectsAtSigning(w.runner, g.tx(extra = Seq(UTXO(otherTree(ctx), minBox, Seq(Token(g.input.id, 1))))))
        rejectsAtSigning(w.runner, g.tx(out = g.issue.setContract(otherTree(ctx))))
        Seq(4, 5, 6).foreach(r => rejectsAtSigning(w.runner, g.tx(out = g.issue.withRegNum(r, emptyBytes))))
        // Nothing of the request may stay with whoever mints: a unit of the reserve, a slot token or the seed.
        rejectsAtSigning(w.runner, g.tx(pool = g.initial.removeToken(g.input.id, 1), extra = Seq(UTXO(otherTree(ctx), minBox, Seq(Token(g.input.id, 1))))))
        rejectsAtSigning(w.runner, g.tx(pool = g.initial.setTokens(g.initial.tokens.updated(1, g.initial.tokens(1) - 1L): _*)))
        if (!w.erg) rejectsAtSigning(w.runner, g.tx(pool = g.initial.setTokens(g.initial.tokens.init :+ (g.initial.tokens.last - 1L): _*)))
        Seq(g.initial.subValue(1L), g.initial.withRegNum(4, longsValue(0, 0, 0)),
          g.initial.withRegNum(4, longsValue(0, 0, 0, 0, 1)), g.initial.withRegNum(5, longsValue(w.terms.updated(3, 6000000L): _*)),
          g.initial.withRegNum(6, bytesValue(w.zc.policy.hashedValueBytes)), g.initial.withRegNum(6, bytesValue(w.c.pins(
            org.lithosprotocol.sigmafi.standard.SeriesRules.of(w.zc.policy, w.settlement, w.pricing)))), g.initial.withRegNum(7, emptyBytes),
          g.initial.setContract(otherTree(ctx))).foreach(bad => rejectsAtSigning(w.runner, g.tx(pool = bad)))
        val minimum = if (w.erg) 100000000L else 1000L
        accepts(w.runner, genesis(w, seed = minimum).tx())
        rejectsAtSigning(w.runner, genesis(w, seed = minimum - 1).tx())
      }
    }

    property(s"$kind mint terms: each bound at its edge, and one step outside it") {
      withCtx { ctx =>
        val now = ctx.getHeight + 1L
        def mints(edit: Vector[Long] => Vector[Long]) = { val w = World(ctx, kind, edit); (w, genesis(w).tx()) }
        def ok(i: Int, v: Long): Unit = withClue(s"term $i = $v: ") {
          val (w, tx) = mints(_.updated(i, v)); accepts(w.runner, tx)
        }
        def no(i: Int, v: Long): Unit = withClue(s"term $i = $v: ") {
          val (w, tx) = mints(_.updated(i, v)); rejectsAtSigning(w.runner, tx)
        }
        ok(1, 30); no(1, 29)
        ok(6, now + 1); no(6, now)
        val latest = maturity - (maturity - now + 3) / 4 // a quarter of the life still to run
        ok(6, latest); no(6, latest + 1)
        ok(22, now + 1); no(22, now); no(22, -1)
        ok(22, World(ctx, kind).cutoff - 1L); no(22, World(ctx, kind).cutoff.toLong)
        no(0, -1); no(0, 1001); no(10, 5001); no(11, 1000001)
        no(9, 10000); no(9, 0); no(12, 10001); no(12, 7999)
        for (i <- Seq(3, 14, 15)) { ok(i, 2000000); no(i, 1999999); ok(i, 1000000000); no(i, 1000000001) }
        ok(4, 5000000); no(4, 4999999); no(4, 0); no(4, -1); ok(4, 1000000000); no(4, 1000000001); no(5, 0); no(7, 0); no(8, 0); no(13, 0)
        ok(21, 1); no(21, 0); no(21, 31)
        ok(23, 0); no(23, -1); no(23, 1000000000001L)
        ok(24, 0); ok(24, 5000); no(24, 5001); no(24, -1)
        if (kind == ErgBond) { no(25, 1); no(26, 1) }
        else { ok(25, 0); ok(25, 100000000000L); no(25, 100000000001L); no(25, -1); ok(26, 0); ok(26, 1000); no(26, 1001); no(26, -1) }
        no(17, 11001); no(17, -1); no(16, 1000001); ok(18, 1); no(18, 0); ok(18, 90); no(18, 91)
        // The auction and its fallback share one limit, six hours, which the specs' own pool is at.
        no(19, 91); ok(19, 60); no(19, 59); no(20, 91); ok(20, 1); no(20, 0)
        for ((expiry, good) <- Seq(179L -> true, 180L -> false)) {
          val (w, tx) = mints(_.updated(19, expiry).updated(20, 1L))
          if (good) accepts(w.runner, tx) else rejectsAtSigning(w.runner, tx)
        }
        no(27, 1); no(28, 1); no(29, 1); no(27, -1)
        val (w, short) = mints(_.dropRight(1)); rejectsAtSigning(w.runner, short)
        // Up to eight parameters may follow for the series' own rules, and nothing is assumed about them.
        for (extra <- Seq(Seq(0L), Seq(Long.MinValue), Seq.fill(8)(Long.MaxValue))) { val (v, tx) = mints(_ ++ extra); accepts(v.runner, tx) }
        val (v, long) = mints(_ ++ Seq.fill(9)(0L)); rejectsAtSigning(v.runner, long)
      }
    }

    property(s"$kind only the creator cancels, also once the schedule has passed or when the request is malformed") {
      withCtx { ctx =>
        for (edit <- Seq[Vector[Long] => Vector[Long]](identity, _.take(3))) {
          val w = World(ctx, kind, edit = t => t)
          val g = genesis(w)
          val in = inputAt(edit(w.terms) match {
            case t if t.size == w.terms.size => g.input.toUTXO
            case t => g.input.toUTXO.withRegNum(8, longsValue(t: _*))
          }, ctx, 0)
          def cancel(by: org.ergoplatform.appkit.ErgoProver) = buildAt(ctx, maturity, Seq(in, funding(ctx, by, 5)),
            Seq(UTXO(contractOf(by), in.value, in.tokens)), by.getAddress)
          accepts(lender(ctx), cancel(lender(ctx)))
          rejectsAtSigning(w.runner, cancel(w.runner))
        }
        val w = World(ctx, kind)
        rejectsAtSigning(w.runner, genesis(w).tx(height = w.cutoff))
      }
    }
  }
}
