package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit.UnsignedTransaction
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}

/** What a loan costs a series in ERG: who pays for it, how a SigUSD series buys it back, and that nobody can farm it. */
class SeriesRefillSpec extends SeriesSuite {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val target = 1000000000L
  private val least = 10000000L

  /** Sells `added` nanoERG to the pool for `paid` SigUSD. */
  private def refill(w: World, in: InputUTXO, added: Long, paid: Long, height: Int = -1, rate: Long = 500000000L,
                     epoch: Int = 1, age: Int = 0, nft: org.ergoplatform.sdk.ErgoId = OracleNFT, oracles: Int = 1,
                     edit: UTXO => UTXO = identity, extra: Seq[InputUTXO] = Nil): UnsignedTransaction = {
    val h = if (height < 0) w.h else height
    val f = w.order()
    val next = in.toUTXO.addValue(added).setTokens((Seq(in.tokens.head, in.tokens(1)) ++ w.currency(w.cash(in) - paid)): _*)
    val data = (1 to oracles).map(i => inputAt(oracleBox(f, rate, epoch = epoch, created = h - age, nft = nft).toUTXO.setCreationHeight(h - age), w.ctx, 30 + i))
    buildAt(w.ctx, h, Seq(at(op(in, w.c.refillErg), 4, 0), funding(w.ctx, w.runner, 9, added.max(0L) + slack, w.currency((-paid).max(0L)))) ++ extra,
      Seq(edit(next)), w.runner.getAddress, dataInputs = data)
  }

  property("a SigUSD pool buys ERG at the oracle price plus its premium, to the cent and up to its target") {
    withCtx { ctx =>
      val w = World(ctx, TokenBond)
      val in = w.poolIn()
      val held = in.value - minBox
      val gap = target - held
      // 0.501 ERG at 0.5 ERG a dollar is $1.002, and 2% more is $1.02204: 102 cents.
      gap shouldBe 501000000L
      val most = (BigInt(gap) * 100 * 10200 / (BigInt(500000000L) * 10000)).toLong
      most shouldBe 102L
      val done = output(accepts(w.runner, refill(w, in, gap, most)), 0)
      done.value - minBox shouldBe target
      w.cash(done) shouldBe w.seed - most
      rejectsAtSigning(w.runner, refill(w, in, gap, most + 1))
      rejectsAtSigning(w.runner, refill(w, in, gap + 1, most))
      accepts(w.runner, refill(w, in, least, 1L))
      rejectsAtSigning(w.runner, refill(w, in, least - 1, 1L))
      rejectsAtSigning(w.runner, refill(w, in, least, -1L))
      // A dearer dollar in ERG means the same ERG earns fewer cents.
      rejectsAtSigning(w.runner, refill(w, in, gap, most, rate = 1000000000L))
      accepts(w.runner, refill(w, in, gap, 51L, rate = 1000000000L))
      // Full: it buys no more, but still takes a gift.
      rejectsAtSigning(w.runner, refill(w, done, least, 1L))
      accepts(w.runner, refill(w, done, least, 0L, oracles = 0))
      rejectsAtSigning(w.runner, refill(w, done, least - 1, 0L))
    }
  }

  property("a paid refill needs one fresh genuine oracle and a series that can still lend; a gift needs neither") {
    withCtx { ctx =>
      val w = World(ctx, TokenBond)
      val in = w.poolIn()
      accepts(w.runner, refill(w, in, least * 5, 10L, age = 30))
      rejectsAtSigning(w.runner, refill(w, in, least * 5, 10L, age = 31))
      rejectsAtSigning(w.runner, refill(w, in, least * 5, 10L, age = -1))
      rejectsAtSigning(w.runner, refill(w, in, least * 5, 10L, nft = secondCollateral))
      rejectsAtSigning(w.runner, refill(w, in, least * 5, 10L, oracles = 2))
      rejectsAtSigning(w.runner, refill(w, in, least * 5, 10L, oracles = 0))
      rejectsAtSigning(w.runner, refill(w, in, least * 5, 10L, rate = 0L))
      rejectsAtSigning(w.runner, refill(w, in, least * 5, 10L, rate = -1L))
      accepts(w.runner, refill(w, in, least * 5, 10L, epoch = 0))
      rejectsAtSigning(w.runner, refill(w, in, least * 5, 10L, epoch = -1))
      val last = maturity - w.terms(1).toInt
      accepts(w.runner, refill(w, in, least * 5, 10L, height = last - 1))
      rejectsAtSigning(w.runner, refill(w, in, least * 5, 10L, height = last))
      accepts(w.runner, refill(w, in, least * 5, 0L, height = last, oracles = 0))
      val off = World(ctx, TokenBond, _.updated(25, 0L))
      rejectsAtSigning(off.runner, refill(off, off.poolIn(), least, 1L))
      accepts(off.runner, refill(off, off.poolIn(), least, 0L))
    }
  }

  property("a refill changes nothing else, joins no slot, intent or second pool, and an ERG pool has none") {
    withCtx { ctx =>
      val w = World(ctx, TokenBond)
      val in = w.lend(w.poolIn(), w.basicPrice).pool
      accepts(w.runner, refill(w, in, least, 1L))
      Seq[UTXO => UTXO](
        u => u.withRegNum(4, longsValue(w.state(in).updated(1, w.state(in)(1) + 1): _*)),
        u => u.withRegNum(5, longsValue(w.terms.updated(25, 5L): _*)),
        u => u.setTokens((Token(lpId, in.tokens.head.amount - 1) +: u.tokens.tail): _*),
        u => u.setTokens(u.tokens.take(2): _*),
        u => u.setContract(otherTree(ctx))
      ).foreach(edit => rejectsAtSigning(w.runner, refill(w, in, least, 1L, edit = edit)))
      rejectsAtSigning(w.runner, refill(w, in, least, 1L, extra = Seq(w.intent(0L, 5L, 2))))
      rejectsAtSigning(w.runner, refill(w, in, least, 1L, extra = Seq(at(inputAt(w.settled(Cash, 100, 100, price = 90), ctx, 3), 1, 0))))
      val e = World(ctx, ErgBond)
      val pool = e.poolIn()
      for (added <- Seq(least, target)) rejectsAtSigning(e.runner, buildAt(ctx, e.h, Seq(at(op(pool, e.c.refillErg), 4, 0),
        funding(ctx, e.runner, 9, added + slack)), Seq(pool.toUTXO.addValue(added)), e.runner.getAddress, dataInputs = Seq(oracleBox(e.order()))))
    }
  }

  property("a SigUSD loan pays its ERG fees at the oracle price it is made at, so refills cost holders nothing on them") {
    withCtx { ctx =>
      // A 1 ERG fill fee, so the price matters: with the pull, the sweep and the borrower's box 1.005 ERG.
      val w = World(ctx, TokenBond, _.updated(3, 1000000000L))
      val in = w.poolIn(w.pool(cash = 100000L, shares = 100000L * w.units, nano = 20000000000L))
      def loan(extra: Long, rate: Long, owedMore: Long = 0L) = {
        val base = w.minimumFace(in, 1000L) - w.inCurrency(1005000000L)
        def cents(nano: Long) = ceilDiv(BigInt(nano) * 100 * 10200, BigInt(rate) * 10000)
        val face = base + cents(1005000000L) + extra
        val f = w.order(price = 1000L, face = face, collateral = Seq(Token(SigUSD, 9000L)))
        // The debt the slot records prices the liquidation reserve the same way.
        w.fill(f, in, data = Seq(oracleBox(f, rate)), editSlot = s => s.withRegNum(8, longsValue(
          s.parseCollReg[Long](4).toArray.toSeq.updated(12, face + face / 10 + cents(w.terms(4)) + owedMore)
            .updated(13, w.terms(23) + cents(1005000000L)): _*)))
      }
      Seq(500000000L, 200000000L, 5000000000L).foreach { rate =>
        withClue(s"rate $rate: ") {
          accepts(w.runner, loan(0L, rate))
          rejectsAtSigning(w.runner, loan(-1L, rate))
          Seq(-1L, 1L).foreach(d => rejectsAtSigning(w.runner, loan(0L, rate, d)))
        }
      }
      val f = w.order(price = 1000L, face = 4000L, collateral = Seq(Token(SigUSD, 9000L)))
      rejectsAtSigning(w.runner, w.fill(f, in, data = Nil))
    }
  }

  for (kind <- kinds) {
    property(s"$kind liquidating your own loan never costs the series, and cannot be done the moment it is made") {
      withCtx { ctx =>
        // A 0.05 ERG reserve and the smallest loans it allows. The collateral is the other asset, so a price can move it.
        val w = World(ctx, kind, _.updated(4, 50000000L).updated(5, 15000L))
        val in = w.poolIn()
        def attempt(price: Long, ratio: Long = 15000L): (Long, UnsignedTransaction, Flow) = {
          val face = w.minimumFace(in, price)
          // Exactly 150% of the repayment at 0.5 ERG per USD, rounded up.
          val (nano, tokens) = if (w.erg) (minBox, Seq(Token(SigUSD, ceilDiv(BigInt(face) * 3 / 2 + 1 - minBox, w.rate / 100))))
            else (ceilDiv(BigInt(face) * 3 * w.rate, 200), Seq.empty[Token])
          val f = flow(ctx, kind, collateralValue = nano, collateral = tokens,
            principalValue = if (w.erg) price else minBox, principalAssets = w.currency(price), fixedMaturity = maturity,
            repayment = face, liq = w.oracleRule, extra = Seq(ratio, 60L, 0L), fee = w.terms(4))
          (face, w.fill(f, in), f)
        }
        // Whoever liquidates keeps the reserve, so it may be worth at most 5%, half of the charge the lender gets.
        def fits(price: Long): Boolean = {
          val face = w.minimumFace(in, price)
          if (w.erg) w.terms(4) * 20 <= face else BigInt(w.terms(4)) * 100 * 20 <= BigInt(w.rate) * face
        }
        val step = if (w.erg) 100000L else 1L
        val smallest = Iterator.iterate(if (w.erg) 900000000L else 150L)(_ + step).find(fits).get
        info(s"smallest loan with a 0.05 ERG reserve: $smallest raw")
        rejectsAtSigning(w.runner, attempt(smallest - step)._2)
        // Under its own ratio from the start, the borrower could liquidate it at once, at a price that may lag the market.
        rejectsAtSigning(w.runner, attempt(smallest, ratio = 15500L)._2)

        val (face, tx, f) = attempt(smallest)
        val made = accepts(w.runner, tx)
        val (bond, pool) = (output(made, 1), output(made, 3))
        // The collateral loses 1%: the bond is under its ratio, and the borrower puts it on sale to keep the reserve.
        val moved = if (w.erg) w.rate * 99 / 100 else w.rate * 101 / 100
        val sale = onSale(f, output(accepts(w.runner, settleTx(f, bond, w.h, sellingBox(f, bond, 18000L, w.h), None, Seq(oracleBox(f, moved)))), 0),
          18000L, w.h, bond.id)
        // They buy it back for 110%, which is the least that lets the collateral out before the series may take it all.
        val vault = output(accepts(w.runner, sale.tx(w.h, Whole, sale.sold(w.h), Some(sale.back(w.h, Whole, 0L)))), 0)
        val all = BigInt(sale.value) * 100 / moved + sale.tokens.map(t => BigInt(t.amount)).sum
        if (w.erg) {
          // Everything the loan took from the pool, but the two boxes that return with the slot.
          val spent = BigInt(in.value - pool.value - 2 * minBox)
          BigInt(vault.value) should be >= spent
          all * moved / 100 should be >= spent
        } else {
          val spent = BigInt(smallest + w.inCurrency(in.value - pool.value - 3 * minBox)) // two boxes return with the slot, one with the bond
          BigInt(vault.tokens(1).amount) should be >= spent
          all should be >= spent
        }
        w.owed(face) should be >= face + face / 10
      }
    }
  }
}
