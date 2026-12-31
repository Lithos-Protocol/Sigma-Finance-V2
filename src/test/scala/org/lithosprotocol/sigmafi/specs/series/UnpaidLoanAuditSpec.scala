package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}
import org.lithosprotocol.sigmafi.standard.SalePricing

/**
 * Audit of the rules for unpaid loans (30 December 2026): what a pool's creator and a pool's borrower can do.
 * F1 is fixed: offers refuse such a pool, and the second spec shows what it could do to whoever buys its units all the same.
 * F2 is what the contracts allow, and is for clients to limit.
 */
class UnpaidLoanAuditSpec extends SeriesSuite {
  import BondSpecBase._
  import ZcStandardSpecBase.{OracleNFT, SigUSD}

  /** A renewing or refilling pool has deductions that do not matter here. */
  private val plain: Vector[Long] => Vector[Long] = t => t.updated(25, 0L)

  /** An offer that buys every unit of a freshly minted pool with no loan out, by ZC_Series_UnitClaim alone. */
  private def offerBuys(w: World): Boolean = {
    import w.{ctx, zc, c, erg}
    val minting = genesis(w).input
    accepts(w.runner, genesis(w).tx())
    val (lp, marker, supply) = (minting.id, minting.tokens.head.id, w.seed * w.units)
    val pool = w.pool(w.seed, supply, id = lp, marker = marker)
    val now = w.cutoff
    val capital = 60000L
    val terms = Vector(0L, 1L, 1000000L, batchingFee, w.terms(4), 13000L, maturity + 10000L, 1L, 30L, 0L, 0L) ++
      (if (erg) Nil else Seq(capital, 10L * Parameters.OneErg - minBox - batchingFee, 100L, 1000000000L))
    val offer = UTXO(zc.offer, if (erg) 300L * Parameters.OneErg else 10L * Parameters.OneErg, if (erg) Nil else Seq(Token(SigUSD, capital)),
      Seq(bytesValue(hashOf(lenderTree(ctx))), longsValue(terms: _*), bytesValue(offerRules(zc.policy, c.unitClaim)), longsValue(),
        textsValue(), bytesValue(Array.emptyByteArray)))
    val cost = w.seed - (if (erg) batchingFee else 0L)
    val ask = inputAt(UTXO(zc.saleOrder, 3 * minBox, Seq(Token(lp, supply)), Seq(bytesValue(hashOf(otherTree(ctx))),
      longsValue(cost, supply, 1L, maturity + 10000L))), ctx, 2)
    val lent = inputAt(offer, ctx, 1)
    val fee = if (erg) batchingFee else (BigInt(terms(14)) * cost / terms(11)).toLong
    val spent = offerSuccessor(offer, lent.id).subValue(fee + minBox + (if (erg) cost else minBox))
    val left = if (erg) spent else spent.setTokens(Token(SigUSD, capital - cost))
    val spend = Seq(0 -> 2, 2 -> 0, 3 -> 0, 5 -> 1, 7 -> 0, 9 -> 0).foldLeft(lent) { case (b, (id, v)) => at(b, id, v) }
      .withCtxVar(1, liqVar(c.unitClaim)).withCtxVar(4, bytesValue(minting.bytes)).withCtxVar(8, longsValue(w.seed, supply, maturity.toLong))
    val paid = UTXO(otherTree(ctx), if (erg) cost else minBox, w.currency(cost), Seq(bytesValue(ask.id.getBytes), ErgoValue.of(supply)))
    val delivered = UTXO(lenderTree(ctx), minBox, Seq(Token(lp, supply)), Seq(emptyBytes, emptyBytes, emptyBytes, bytesValue(lent.id.getBytes)))
    val oracle = inputAt(UTXO(org.lithosprotocol.sigmafi.mutations.Contract.SIGMA_TRUE, minBox, Seq(Token(OracleNFT, 1L)),
      Seq(ErgoValue.of(w.rate), ErgoValue.of(1)), Some(now)), ctx, 20)
    val tx = buildAt(ctx, now, Seq(at(ask, 0, 0), spend, funding(ctx, w.runner, 9, slack, w.currency(5L))), Seq(paid, delivered, left),
      w.runner.getAddress, dataInputs = Seq(inputAt(pool, ctx, 50), oracle))
    scala.util.Try(w.runner.sign(tx)).isSuccess
  }

  /** The least the pool's rule takes for a whole lot at `t` blocks, found by asking the contract and not the model. */
  private def leastPaid(w: World, lot: InputUTXO, held: Long, t: Int): Long = {
    def passes(paid: Long) = scriptAllows(w.sale(lot, w.h + t, held + paid), 0)
    var (no, yes) = (-1L, 1L)
    val most = if (w.erg) 55000000000L else 39000L // what the buyer in `sale` can pay
    while (yes < most && !passes(yes)) { no = yes; yes = (yes * 2).min(most) }
    while (yes - no > 1L) { val mid = no + (yes - no) / 2; if (passes(mid)) yes = mid else no = mid }
    if (passes(0L)) 0L else yes
  }

  // ═══ A HOSTILE CREATOR'S AUCTION ══════════════════════════════════════════

  for (kind <- kinds) property(s"$kind F1: no offer buys units of a pool whose auction opens above 110%, or asks up to 100 times the loan until it is free") {
    withCtx { ctx =>
      val face = if (kind == ErgBond) 500000000L else 300L
      val times = Seq(0, 33, 90, 91, 135, 178, 179, 180)
      val rows = for ((name, opening, floor) <- Seq(("intended", 11000L, 8000L), ("high opening", 1000000L, 8000L), ("high floor", 1000000L, 1000000L),
        ("160% to 80%", 16000L, 8000L))) yield {
        val w = World(ctx, kind, t => plain(t).updated(16, opening).updated(17, floor))
        // The mint takes them all. A person may still buy such units, and can read the terms.
        accepts(w.runner, genesis(w).tx())
        withClue(s"$name: ")(offerBuys(w) shouldBe name == "intended")
        val lot = inputAt(w.settled(Auction, face, 0L, w.h, defaultCollateral), ctx, 1)
        val prices = times.map(t => leastPaid(w, lot, 0L, t))
        info(f"$name%-14s " + times.zip(prices).map { case (t, p) => s"$t:${(BigDecimal(p) * 100 / face).setScale(0, BigDecimal.RoundingMode.HALF_UP)}%" }.mkString(" "))
        name -> times.zip(prices).toMap
      }
      val by = rows.toMap
      // As documented, half of the six hours are at 80% or above, and at a price somebody may pay.
      by("intended")(90) shouldBe face * 8 / 10
      // With a floor as high as the mint allows nobody can pay before the last block, when it costs 111%. Then it is free.
      by("high floor")(178) should be > 2 * face
      by("high floor")(179) should be > face * 11 / 10
      by("high floor")(180) shouldBe 0L
      // With the opening alone, the three hours at 80% are gone: 3,750% at block 90, and 79% a block later.
      by("high opening")(90) should be > 30 * face
      by("high opening")(91) should be < face * 8 / 10
    }
  }

  for (kind <- kinds) property(s"$kind F1: why not: from such a pool a borrower takes the money, defaults, and has the collateral back for nothing") {
    withCtx { ctx =>
      val w = World(ctx, kind, t => plain(t).updated(16, 1000000L).updated(17, 1000000L))
      val pool = output(accepts(w.runner, genesis(w).tx()), 1)
      // The pool's whole lending power but its margin, by one loan with the collateral the policy asks for.
      val price = if (w.erg) 18000000000L else 1900L
      val face = w.minimumFace(pool, price)
      val ratio = 15000L
      val (nano, tokens) = if (w.erg) (minBox, Seq(Token(SigUSD, (BigInt(face) * ratio / 10000 * 100 / w.rate).toLong + 1L)))
        else ((BigInt(face) * w.rate / 100 * ratio / 10000).toLong + 1L, Nil)
      val f = moveFill(w.order(price, face, collateral = tokens, collateralValue = nano), w.h)
      val signed = accepts(w.runner, w.fill(f, pool))
      val p = Position(f, output(signed, 0), output(signed, 1), output(signed, 3), price)
      // At maturity: on sale from 300%, at 110% from block 92, and pulled in that block.
      val started = accepts(w.runner, settleTx(p.f, p.bond, maturity, sellingBox(p.f, p.bond, 30000L, maturity), None))
      val vault = output(started, 0).withCtxVar(8.toByte, liqVar(saleRule(ctx)))
      val at = maturity + 92
      val lot = output(accepts(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = true, at), at)), 0)
      val held = w.proceeds(lot)
      // Until the last block anybody would have to pay over 110% of the loan for it.
      for (t <- Seq(0, 90, 150, 178)) rejectsAtSigning(w.runner, w.sale(lot, at + t, held + p.face * 2))
      rejectsAtSigning(w.runner, w.sale(lot, at + 179, held + p.face * 11 / 10))
      // Then the borrower, or anyone, takes it all for nothing, and the sweep books the loss.
      val gone = output(accepts(w.runner, w.sale(lot, at + 180, held)), 0)
      val swept = output(accepts(w.runner, w.sweep(p.pool, Seq(gone), Nil, gone.value - w.terms(15), held, at + 181)), 0)
      w.state(swept) shouldBe Seq(0L, 0L, 0L, 0L, 0L)
      val left = BigDecimal(w.cash(swept)) * 100 / w.seed
      info(s"$kind: units backed by ${w.seed} at the purchase redeem for ${w.cash(swept)}, ${left.setScale(1, BigDecimal.RoundingMode.HALF_UP)}%. The lot was " +
        s"${lot.value} nanoERG and ${lot.tokens.tail}")
      left should be < BigDecimal(15)
    }
  }

  // ═══ A LARGE LOAN AGAINST LITTLE SIGUSD ═══════════════════════════════════

  property("F2: a SigUSD pool sells a large default for whatever SigUSD turns up, and the borrower holds the most of it") {
    withCtx { ctx =>
      // $50,000 in the pool, of which one borrower takes $38,000 against ERG worth 150% of the repayment. Default terms.
      val w = World(ctx, TokenBond, plain)
      val pool = w.poolIn(w.pool(5000000L, 5000000L * w.units))
      val price = 3800000L
      val face = w.minimumFace(pool, price)
      val f = moveFill(w.order(price, face, collateral = Nil, collateralValue = (BigInt(face) * w.rate / 100 * 3 / 2).toLong + 1L), w.h)
      val signed = accepts(w.runner, w.fill(f, pool))
      val p = Position(f, output(signed, 0), output(signed, 1), output(signed, 3), price)
      val sale = onSale(p.f, output(accepts(w.runner, settleTx(p.f, p.bond, maturity, sellingBox(p.f, p.bond, 30000L, maturity), None)), 0), 30000L, maturity, p.bond.id)
      // Rivals who sell the collateral into an AMM of 23,000 SigUSD, as in the record's simulation: 6% of it in the loan's sale,
      // and a quarter of the rest in the pool's.
      val at = maturity + 92
      val left = 937500000L
      val s = sale.then(sale.ok(at, left, sale.next(at, left)), left)
      var lot = output(accepts(w.runner, w.pull(p.slot, s.in.withCtxVar(8.toByte, liqVar(saleRule(ctx))), w.pulled(p.slot, s.in, auction = true, at), at)), 0)
      def bought(t: Int, next: UTXO, by: ErgoProver): InputUTXO = output(accepts(by, buildAt(ctx, at + t, Seq(at0(lot).withCtxVar(8, liqVar(w.settlement)),
        funding(ctx, by, 6, 3 * slack, w.currency(100000000L))), Seq(next), by.getAddress)), 0)
      for ((t, after) <- Seq(33 -> 920000000L, 90 -> 898000000L, 122 -> 750000000L)) lot = bought(t, w.parted(lot, at + t, after), w.runner)
      // The borrower still has the $38,000 and takes the rest at the price of that block.
      val cost = w.lotCost(lot, at + 122)
      val got = w.proceeds(lot) + cost
      val cash = bought(122, UTXO(w.c.slot, w.terms(15) + minBox, lot.tokens.head +: w.currency(got),
        Seq.fill(3)(emptyBytes) ++ lot.registers.slice(3, 5) :+ byteValue(Cash)), p.f.owner)
      val swept = output(accepts(w.runner, w.sweep(p.pool, Seq(cash), Nil, cash.value - w.terms(15), got, at + 123)), 0)
      val worth = BigDecimal(lot.value - w.terms(15) - minBox) * 100 / w.rate
      info(f"repayment $face, the pool got $got (${BigDecimal(got) * 100 / face}%.0f%%) and holds ${w.cash(swept)} of 5000000. The borrower paid $cost for ERG worth $worth%.0f")
      got should be < face * 65 / 100
      // Against repaying: the collateral others took and what the borrower paid come to less than the repayment.
      val lost = BigDecimal(face) * 3 / 2 - worth
      (lost + cost) should be < BigDecimal(face) * 85 / 100
    }
  }
  private def at0(in: InputUTXO): InputUTXO = at(in, 0, 0)
}
