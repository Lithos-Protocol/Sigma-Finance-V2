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
                     age: Int = 0, nft: org.ergoplatform.sdk.ErgoId = OracleNFT, oracles: Int = 1,
                     edit: UTXO => UTXO = identity, extra: Seq[InputUTXO] = Nil): UnsignedTransaction = {
    val h = if (height < 0) w.h else height
    val f = w.order()
    val next = in.toUTXO.addValue(added).setTokens((Seq(in.tokens.head, in.tokens(1)) ++ w.currency(w.cash(in) - paid)): _*)
    val data = (1 to oracles).map(i => inputAt(oracleBox(f, rate, created = h - age, nft = nft).toUTXO.setCreationHeight(h - age), w.ctx, 30 + i))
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
          s.parseCollReg[Long](4).toArray.toSeq.updated(12, face + face / 20 + cents(w.terms(4)) + owedMore)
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
    property(s"$kind liquidating your own loan the moment it is made never costs the series") {
      withCtx { ctx =>
        // A 0.05 ERG reserve and the smallest loans it allows, with collateral at the floor and under the order's own ratio.
        val w = World(ctx, kind, _.updated(4, 50000000L).updated(5, 15000L))
        val in = w.poolIn()
        def attempt(price: Long): (Long, UnsignedTransaction, Flow) = {
          val face = w.minimumFace(in, price)
          val backing = if (w.erg) face * 3 / 2 + 1 else minBox
          val f = flow(ctx, kind, collateralValue = backing, collateral = w.currency(face * 3 / 2 + 1),
            principalValue = if (w.erg) price else minBox, principalAssets = w.currency(price), fixedMaturity = maturity,
            repayment = face, liq = w.zc.oracleRule, extra = Seq(30000L, 60L, 16000L), fee = w.terms(4))
          (face, w.fill(f, in), f)
        }
        def fits(price: Long): Boolean = {
          val face = w.minimumFace(in, price)
          BigInt(w.owed(face)) * 10000 <= BigInt(face) * w.terms(5)
        }
        val smallest = Iterator.iterate(if (w.erg) 80000000L else 10L)(p => if (w.erg) p + 100000L else p + 1L).find(fits).get
        info(s"smallest loan with a 0.05 ERG reserve: $smallest raw")
        rejectsAtSigning(w.runner, attempt(smallest - (if (w.erg) 100000L else 1L))._2)

        val (face, tx, f) = attempt(smallest)
        val made = accepts(w.runner, tx)
        val (slot, bond, pool) = (output(made, 0), output(made, 1), output(made, 3))
        val vault = output(accepts(w.runner, standardLiquidationTx(f, liquidationInput(f, bond), Seq(oracleBox(f)),
          out = proceedsBox(f, bond).setCreationHeight(w.h), height = w.h)), 0)
        if (w.erg) {
          val surplus = vault.value - w.owed(face)
          surplus should be >= 0L
          val refund = surplus >= minBox
          val pulled = output(accepts(w.runner, w.pull(slot, vault, w.pulled(slot, vault, auction = false, w.h, if (refund) surplus else 0L), w.h,
            if (refund) Seq(tagged(borrowerTree(ctx), surplus, slot.id)) else Nil, if (refund) Some(1) else None, rule = Some(w.settlement))), 0)
          val end = output(accepts(w.runner, w.sweep(pool, Seq(pulled), Nil, pulled.value - w.terms(15), 0L, w.h)), 0)
          info(s"series cash ${w.cash(in)} -> ${w.cash(end)}")
          w.cash(end) should be >= w.cash(in)
        } else {
          // The auction asks for what is owed at least, and that is the whole of what the loan cost in both assets.
          val spent = w.inCurrency(in.value - pool.value - 3 * minBox) // two boxes return with the slot, one with the bond
          w.owed(face) should be >= smallest + spent
        }
      }
    }
  }
}
