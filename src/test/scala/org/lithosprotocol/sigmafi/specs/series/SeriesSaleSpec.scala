package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}
import org.lithosprotocol.sigmafi.standard.SalePricing

/**
 * A pool's defaulted loan from the live bond to the sweep, through the real liquidation rule, the vault's own sale and the
 * pool's. What the borrower gets is settled in the first sale, whoever holds the loan.
 */
class SeriesSaleSpec extends SeriesSuite {
  import BondSpecBase._
  import ZcStandardSpecBase.SigUSD

  /** A vault still on sale, with the rule that lets its units burn once its price is at 110%. */
  private def ruled(w: World, v: InputUTXO): InputUTXO = v.withCtxVar(8.toByte, liqVar(saleRule(w.ctx)))
  private def withWorld(kind: Kind, edit: Vector[Long] => Vector[Long] = identity)(f: World => Unit): Unit =
    withCtx(ctx => f(World(ctx, kind, edit)))

  /** A loan of the pool put on sale at maturity by its real rule. SigUSD backs an ERG loan and the other way round. */
  private def onSaleAt(w: World, p: Position, at: Int = maturity): OnSaleVault = {
    val tx = accepts(w.runner, settleTx(p.f, p.bond, at, sellingBox(p.f, p.bond, 30000L, at), None))
    onSale(p.f, output(tx, 0), 30000L, at, p.bond.id)
  }
  /** Almost all of an ERG loan's collateral is SigUSD, so that there is something to sell. */
  private def loan(w: World, in: InputUTXO): Position = {
    val price = w.basicPrice
    val face = w.minimumFace(in, price)
    val f = moveFill(w.order(price, face, collateral = Seq(Token(if (w.erg) SigUSD else collateralToken, if (w.erg) 3000L else 100000L)),
      collateralValue = if (w.erg) minBox else w.backing(face)), w.h)
    val signed = accepts(w.runner, w.fill(f, in))
    Position(f, output(signed, 0), output(signed, 1), output(signed, 3), price)
  }

  for (kind <- kinds) {
    property(s"$kind a sale that raises 110%: the borrower is paid, the pool takes cash at the pull and sweeps it") {
      withWorld(kind) { w =>
        val in = w.poolIn()
        val p = loan(w, in)
        val s0 = onSaleAt(w, p)
        // While it sells, neither a pull nor a sweep may take it.
        def pulling(v: InputUTXO, auction: Boolean, at: Int, rule: Boolean) =
          w.pull(p.slot, ruled(w, v), w.pulled(p.slot, v, auction, at), at, rule = if (rule) Some(w.settlement) else None)
        for (rule <- Seq(true, false); auction <- Seq(true, false)) rejectsAtSigning(w.runner, pulling(s0.in, auction, maturity + 50, rule))
        val s1 = s0.then(s0.ok(maturity + 60, Whole * 3 / 4, s0.next(maturity + 60, Whole * 3 / 4)), Whole * 3 / 4)
        val after = s1.left - (BigInt(s1.debt - s1.held) * Whole / (s1.price(maturity + 70) - s1.c)).toLong - 1L
        val done = s1.ok(maturity + 70, after, s1.sold(maturity + 70), Some(s1.back(maturity + 70, after)))
        val back = InputUTXO(done.getOutputsToSpend.get(1))
        back.input.getErgoTree shouldBe borrowerTree(w.ctx).ergoTree
        back.tokens.head.amount should be > 0L
        val vault = output(done, 0)
        // Cash alone: the pull settles it, with no auction of the pool's own.
        rejectsAtSigning(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = true, maturity + 71), maturity + 71))
        val slot = output(accepts(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = false, maturity + 71), maturity + 71, rule = Some(w.settlement))), 0)
        val swept = output(accepts(w.runner, w.sweep(p.pool, Seq(slot), Nil, slot.value - w.terms(15), if (w.erg) 0L else s1.debt, maturity + 72)), 0)
        w.state(swept) shouldBe Seq(0L, 0L, 0L, 0L, 0L)
        s1.debt shouldBe ceilDiv(BigInt(p.face) * 11, 10)
        w.cash(swept) - w.cash(p.pool) shouldBe s1.debt + (if (w.erg) 2 * minBox else 0L)
      }
    }

    property(s"$kind a sale that stalls: the pool takes it at 110%, sells the rest in parts, and is done within 12 hours of the first step") {
      // The slowest a mint allows: the auction holds as long as it can, and the borrower chose the highest start.
      withWorld(kind, _.updated(18, 90L)) { w =>
        accepts(w.runner, genesis(w).tx())
        val p = loan(w, w.poolIn())
        val s0 = onSaleAt(w, p)
        val s = s0.then(s0.ok(maturity + 85, Whole * 6 / 10, s0.next(maturity + 85, Whole * 6 / 10)), Whole * 6 / 10)
        def pull(at: Int, v: InputUTXO = ruled(w, s.in)) = w.pull(p.slot, v, w.pulled(p.slot, s.in, auction = true, at), at)
        rejectsAtSigning(w.runner, pull(maturity + 91))
        rejectsAtSigning(w.runner, pull(maturity + 92, s.in))
        val lot = output(accepts(w.runner, pull(maturity + 92)), 0)
        // What the loan's sale raised counts, and the rest starts at what is missing to 110%.
        w.proceeds(lot) shouldBe s.held
        w.lotCost(lot, maturity + 92) should be <= (s.debt - s.held)
        w.lotCost(lot, maturity + 92) should be >= (s.debt - s.held - 1L)
        val at = maturity + 92 + 40
        val rest = output(accepts(w.runner, w.buyPart(lot, at, w.parted(lot, at, Whole / 3))), 0)
        val total = w.proceeds(rest) + w.lotCost(rest, at + 40)
        val cash = output(accepts(w.runner, w.sale(rest, at + 40, total)), 0)
        total should be >= p.face * 8 / 10
        accepts(w.runner, w.sweep(p.pool, Seq(cash), Nil, cash.value - w.terms(15), if (w.erg) 0L else total, at + 41))
        // With no buyer anywhere: from 600% the loan's price is at 110% after 152 blocks, and the pool's is nothing 180 later.
        val slowest = SalePricing.MaxStart
        SalePricing.atDebt(p.face, slowest, 151) shouldBe false
        SalePricing.atDebt(p.face, slowest, 152) shouldBe true
        val free = maturity + 92 + (w.terms(19) + w.terms(20)).toInt
        accepts(w.runner, w.sale(lot, free, w.proceeds(lot)))
        152 + w.terms(19) + w.terms(20) should be <= 360L // 12 hours of two-minute blocks
      }
    }

    property(s"$kind one market: a request filled by a pool leaves the borrower what it would with a lend offer or a person") {
      withWorld(kind) { w =>
        val p = loan(w, w.poolIn())
        // The same request, filled by a person, who then sells nothing and claims by hand.
        val f = p.f
        val other = accepts(f.holder, standardFillTx(f))
        val bond = spendOutput(other, 1)
        bond.toUTXO shouldBe p.bond.toUTXO
        def outcome(b: InputUTXO, steps: Seq[(Int, Long)]): (UTXO, UTXO) = {
          var s = onSaleAt(w, p.copy(bond = b))
          for ((at, after) <- steps.init) s = s.then(s.ok(maturity + at, after, s.next(maturity + at, after)), after)
          val (at, after) = steps.last
          val done = s.ok(maturity + at, after, s.sold(maturity + at), Some(s.back(maturity + at, after)))
          val Seq(vault, back) = Seq(0, 1).map(i => InputUTXO(done.getOutputsToSpend.get(i)).toUTXO)
          (vault.withRegNum(4, emptyBytes), back.withRegNum(4, emptyBytes))
        }
        for (steps <- Seq(Seq(0 -> 0L), Seq(30 -> Whole * 7 / 10, 60 -> Whole / 5), Seq(91 -> 1L), Seq(400 -> 0L)))
          outcome(p.bond, steps) shouldBe outcome(bond, steps)
        // Nor does it matter to them that a pool sells what they lost: nothing of its sale names them.
        val s = onSaleAt(w, p)
        val lot = output(accepts(w.runner, w.pull(p.slot, ruled(w, s.in), w.pulled(p.slot, s.in, auction = true, maturity + 92), maturity + 92)), 0)
        accepts(w.runner, w.sale(lot, maturity + 92, w.proceeds(lot) + w.lotCost(lot, maturity + 92)))
      }
    }
  }
}
