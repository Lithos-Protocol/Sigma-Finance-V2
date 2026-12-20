package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{Contract, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{Market, SeriesPoolCompiler, SeriesPoolContracts}
import sigma.Coll
import sigma.ast.SCollection.SByteArray

class SeriesPoolMintSpec extends SeriesPoolMintChecks(SeriesPoolContracts)

abstract class SeriesPoolMintChecks(compiler: SeriesPoolCompiler) extends SeriesPoolSuite(compiler) {
  import BondSpecBase._

  property("v3 trees share market templates, pin all counterparties and agree with both registries") {
    withCtx { ctx =>
      val compiled = family.compile(ctx)
      def pins(holder: Contract, dependency: Contract): Unit =
        holder.ergoTree.constants.exists(c => c.tpe == SByteArray &&
          c.value.asInstanceOf[Coll[Byte]].toArray.sameElements(dependency.hashedPropBytes)) shouldBe true
      val zc = ZcStandardSpecBase.compiled(ctx)
      compiled.foreach { case (m, p) =>
        (p.trees ++ p.operations).foreach { case (name, c) =>
          withClue(s"$m $name") {
            c.ergoTree.version shouldBe 3
            (c.ergoTree.header & 8) shouldBe 8
            c.propBytes.length should be < 4096
          }
        }
        p.trees.zip(compiled(Market.Erg).trees).foreach { case ((_, c), (_, erg)) =>
          c.ergoTree.template.toSeq shouldBe erg.ergoTree.template.toSeq
        }
        Seq(p.guard, p.intent, p.slot).foreach(pins(p.mint, _))
        Seq(p.intent, p.slot).foreach(pins(_, p.guard))
        Seq(p.slot, p.sweep).foreach(pins(_, zc.vault))
        Seq(p.primary, p.secondary).foreach { op =>
          val market = zc.market(m)
          Seq(market.order, market.pricedOrder, market.bond).foreach(pins(op, _))
        }
        val hashes = p.guard.ergoTree.constants.find(_.tpe == sigma.ast.SCollection(SByteArray)).get
          .value.asInstanceOf[Coll[Coll[Byte]]].toArray.toSeq.map(_.toArray.toSeq)
        hashes shouldBe p.operations.map(_._2.hashedValueBytes.toSeq)
      }
      if (continuous) ContinuousSeriesPoolReference.check(ctx) else SeriesPoolReference.check(ctx)
      ZcStandardReference.check(ctx)
    }
  }

  for (kind <- kinds) {
    property(s"$kind genesis: full slot supply, 2N+1 LP units, fungible transfer and real guarded fill") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val g = genesis(w)
        val mint = accepts(w.runner, g.tx())
        val units = output(mint, 0)
        val pool = output(mint, 1)
        pool.tokens.head.amount + units.tokens.head.amount shouldBe issued
        pool.tokens(1).amount shouldBe Long.MaxValue
        val split = units.tokens.head.amount / 2
        val transfer = accepts(lender(ctx), buildAt(ctx, w.h - 1, Seq(units, funding(ctx, lender(ctx), 6)),
          Seq(UTXO(otherTree(ctx), minBox, Seq(Token(g.input.id, split)))), lender(ctx).getAddress))
        output(transfer, 0).tokens shouldBe Seq(Token(g.input.id, split))
        val early = w.fill(moveFill(w.order(), w.h - 1), pool)
        if (continuous) accepts(w.runner, early) else rejectsAtSigning(w.runner, early)
        val fill = accepts(w.runner, w.fill(w.order(), pool))
        output(fill, 0).tokens(1) shouldBe Token(pool.tokens(1).id, 1L)
        output(fill, 3).tokens(1).amount shouldBe Long.MaxValue - 1
      }
    }

    property(s"$kind mint: reject counterfeit supply, diverted shares, changed terms, tail and seed loss") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val g = genesis(w)
        accepts(w.runner, g.tx())
        rejectsAtSigning(w.runner, genesis(w, markers = Long.MaxValue - 1).tx())
        val lower = g.initial.removeToken(g.input.id, 1)
        rejectsAtSigning(w.runner, g.tx(pool = lower))
        rejectsAtSigning(w.runner, g.tx(extra = Seq(UTXO(otherTree(ctx), minBox, Seq(Token(g.input.id, 1))))))
        rejectsAtSigning(w.runner, g.tx(out = g.issue.setContract(otherTree(ctx))))
        rejectsAtSigning(w.runner, g.tx(out = g.issue.withRegNum(6, emptyBytes)))
        Seq(g.initial.subValue(1L), g.initial.withRegNum(4, longsValue(1, 0, 0)),
          g.initial.withRegNum(5, longsValue(w.basicTerms.updated(3, 6000000L): _*)),
          g.initial.withRegNum(6, bytesValue(w.zc.policy.hashedValueBytes)),
          g.initial.withRegNum(7, emptyBytes), g.initial.setContract(otherTree(ctx))).foreach { bad =>
          rejectsAtSigning(w.runner, g.tx(pool = bad))
        }
        val minimum = if (w.erg) 100000000L else 1000L
        accepts(w.runner, genesis(w, seed = minimum).tx())
        rejectsAtSigning(w.runner, genesis(w, seed = minimum - 1).tx())
      }
    }
  }

  property("mint terms, timing and owner-only cancellation including a malformed request") {
    withCtx { ctx =>
      val w = World(ctx, ErgBond)
      val g = genesis(w)
      val last = if (continuous) w.basicTerms(6).toInt else w.h
      accepts(w.runner, g.tx(atHeight = last - 1))
      rejectsAtSigning(w.runner, g.tx(atHeight = last))
      rejectsAtSigning(w.runner, genesis(w, _.dropRight(1)).tx())
      rejectsAtSigning(w.runner, genesis(w, _ :+ 0L).tx())
      if (!continuous) {
        rejectsAtSigning(w.runner, genesis(w, _.updated(22, w.basicTerms(6))).tx())
        accepts(w.runner, genesis(w, _.updated(22, w.basicTerms(6) - 1L)).tx())
        rejectsAtSigning(w.runner, genesis(w, _.updated(22, ctx.getHeight.toLong)).tx())
      }
      Seq(0 -> -1L, 1 -> 29L, 2 -> (maturity - 720L), 3 -> (minFee - 1), 4 -> -1L, 5 -> 0L,
        6 -> (maturity - 29L), 7 -> 0L, 8 -> 100001L, 9 -> 10000L, 10 -> 399L,
        11 -> 1000001L, 12 -> 7999L, 13 -> 0L, 14 -> 1999999L, 15 -> 1999999L,
        16 -> 8999L, 17 -> -1L, 18 -> 0L, 19 -> 99L, 20 -> 0L, 21 -> 31L).foreach { case (i, n) =>
        withClue(s"R5($i)") { rejectsAtSigning(w.runner, genesis(w, _.updated(i, n)).tx()) }
      }
      val malformed = inputAt(g.request.withRegNum(5, emptyBytes), ctx, 4)
      def cancel(by: ErgoProver) = build(ctx, Seq(malformed, funding(ctx, by, 5)),
        Seq(UTXO(contractOf(by), malformed.value, malformed.tokens)), by.getAddress)
      accepts(lender(ctx), cancel(lender(ctx)))
      rejectsAtSigning(w.runner, cancel(w.runner))
    }
  }
}
