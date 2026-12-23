package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}

/**
 * Early repayment in both markets: the accrued interest it owes, who may pay it and from what, the call protection R6(15)
 * and the exit a breach opens, and the heights a cure signs at. R is the repayment R6(0). Amounts are in the bond's repayment
 * asset, nanoERG or raw SigUSD, unless an asset is named. Every refusal has an accepted twin beside it.
 */
class FiStandardEarlyRepaymentSpec extends AnyPropSpec with FiStandardPricingSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardFormulas._

  private val OrderBound = "protection >= 0L && (protection == 0L || protection <= maturity - start - 720L) &&" -> "true &&"

  // ═══ ACCRUED INTEREST ═════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"early repayment: owes R and the accrued interest at both sides of every due height, grace end and maturity; the priced ask charges the same interest ($kind)") {
      withCtx { ctx =>
        val base = withTerm(world(ctx, kind), 12, 0L)
        val me = executor(ctx)
        var seen = 0
        for (offset <- Seq(70L, 200L, 1L, 0L); g <- Seq(30L, 200L)) {
          val w = withTerms(base, 9 -> offset, 11 -> g, 7 -> (if (base.erg) 100000003L else 19L))
          for (l <- (0L to 3L).scanLeft(born(w))((x, k) => paidUp(x, k)).tail) {
            val marks = Seq(w.start, w.maturity.toInt) ++ (0 until 3).flatMap(k => Seq(dueOf(w, k), dueOf(w, k) + g.toInt)) :+ (w.start + 333)
            val end = if (l.paid < 3L) dueOf(w, l.paid) + g.toInt else w.maturity.toInt
            for (h <- marks.flatMap(m => Seq(m - 1, m, m + 1)).filter(_ >= l.at).distinct.sorted) {
              if (h < end) {
                val a = accrued(w.start, w.terms, l.paid, h)
                owes(l, h, w.repayment + a)
                ok(me, buy(l, h, cleanOf(w) + l.waiting + a))
                refusal(me, buy(l, h, cleanOf(w) + l.waiting + a - 1L))
                seen += 1
              } else no(borrower(ctx), repayWith(l, h, w.repayment + 3L * w.coupon))
            }
          }
        }
        info(s"$kind (state, height) pairs: $seen")
        seen should be > 150
      }
    }
  }

  for (kind <- kinds) {
    property(s"early repayment, first coupon due after 10 blocks and then every 30: the first coupon accrues over 10 blocks, the others over 30, to one raw unit ($kind)") {
      withCtx { ctx =>
        // Coupon 20 raw SigUSD, or 100000000 nanoERG. (coupons paid, height after the start, blocks accrued, of how many)
        val w = withTerms(world(ctx, kind), 9 -> 10L, 10 -> 30L, 11 -> 30L, 12 -> 0L)
        ok(lender(ctx), fiFillTx(fillOf(w)))
        for ((paid, at, blocks, span) <- Seq((0L, 1, 1L, 10L), (0L, 5, 5L, 10L), (0L, 9, 9L, 10L), (0L, 10, 30L, 30L), (0L, 13, 33L, 30L),
          (1L, 10, 0L, 30L), (1L, 13, 3L, 30L), (1L, 39, 29L, 30L), (1L, 40, 30L, 30L), (2L, 69, 29L, 30L), (3L, 200, 0L, 30L))) {
          withClue(s"$paid paid, S+$at: ") {
            val b = fiIn(w, fiBox(w, paid = paid))
            val h = w.start + at
            val least = w.repayment + (w.coupon * blocks + span - 1L) / span
            def pay(amount: Long): Tx = fiRepayTx(w, b, h, settle = onTop(paying(w, b, amount), standingPot(w, b).toSeq))
            owedAt(b, h) shouldBe least
            ok(borrower(ctx), pay(least))
            refusal(borrower(ctx), pay(least - 1L))
          }
        }
      }
    }
  }

  for (kind <- kinds) {
    property(s"early repayment, 250 random schedules and heights: the bond takes R and exactly the interest a block-by-block count gives, not one raw unit less ($kind)") {
      withCtx { ctx =>
        val rnd = new scala.util.Random(20261222L)
        val base = world(ctx, kind)
        val s = base.start
        var seen = Map.empty[String, Int].withDefaultValue(0)
        (0 until 250).foreach { i =>
          def r(lo: Long, hi: Long): Long = if (hi <= lo) lo else lo + (rnd.nextDouble() * (hi - lo + 1)).toLong
          val p = Seq(15L, 30L, 31L, r(15, 700), r(15, 100000))(rnd.nextInt(5))
          val off = Seq(0L, 1L, 8L.min(p), p, r(0, p))(rnd.nextInt(5))
          val g = Seq(0L, p, r(0, p))(rnd.nextInt(3))
          val n = Seq(0L, 1L, 2L, r(1, 7))(rnd.nextInt(4))
          val c = if (kind == ErgBond) r(1, 90000000L) else r(1, 300)
          val m = s + off + math.max(0L, n - 1) * p + g + 1 + r(0, 2000)
          val prot = Seq(0L, 0L, r(0, m - s))(rnd.nextInt(3))
          val paid = r(0, n)
          // Live heights: the last coupon paid was payable, the next one not missed, before maturity.
          val lo = if (paid == 0) s.toLong else math.max(s.toLong, s + off + (paid - 2) * p)
          val hi = math.min(m - 1, if (paid < n) s + off + paid * p + g - 1 else m - 1)
          if (hi >= lo) {
            val edges = Seq(lo, hi, s + off + paid * p, s + off + paid * p - 1, s + off + (paid - 1) * p, s + off + (paid - 1) * p + 1, s + prot, s + prot - 1)
              .filter(x => x >= lo && x <= hi)
            val h = if (rnd.nextBoolean() && edges.nonEmpty) edges(rnd.nextInt(edges.size)) else r(lo, hi)
            val breach = rnd.nextInt(3) == 0
            val w = base.copy(maturity = m, terms = base.terms.updated(3, m).updated(7, c).updated(8, n).updated(9, off).updated(10, p).updated(11, g) :+ prot)
            val b = fiIn(w, fiBox(w, paid = paid, last = if (breach) 0L else -1L, deadline = if (breach) h + 5 else 0L))
            val early = h < s + prot
            // Independent: count blocks, coupon by coupon, from the last paid due height.
            val due0 = BigInt(s + off)
            val interest: BigInt = if (early) BigInt(c) * (n - paid)
              else if (n == paid) BigInt(0)
              else if (paid == 0 && h < due0) { val q = BigInt(c) * (h - s); (q + off - 1) / off }
              else {
                val from = due0 + (BigInt(paid) - 1) * p
                val whole = (0L until (n - paid)).map(j => (BigInt(h) - from - BigInt(j) * p).max(0).min(p)).sum
                (whole * c + p - 1) / p
              }
            val owes = (BigInt(w.repayment) + interest).toLong
            val pots = standingPot(w, b).toSeq
            def pay(a: Long): Tx = fiRepayTx(w, b, h.toInt, settle = onTop(paying(w, b, a), pots))
            withClue(s"#$i p=$p off=$off g=$g n=$n c=$c prot=$prot paid=$paid h=S+${h - s} M=S+${m - s} breach=$breach: ") {
              if (early && !breach) { no(borrower(ctx), pay(owes)); seen += "protected" -> (seen("protected") + 1) }
              else {
                owedAt(b, h.toInt) shouldBe owes
                ok(borrower(ctx), pay(owes)); no(borrower(ctx), pay(owes - 1L))
                val k = if (early) "exit" else if (interest == 0) "nothing accrued" else "accrued"
                seen += k -> (seen(k) + 1)
              }
            }
          }
        }
        seen("accrued") should be > 50
        seen("exit") should be > 5
      }
    }

    property(s"early repayment before any coupon is paid: signs at every height from the start to the block before the first coupon is missed, for R and the accrued interest ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val l = born(w)
        val miss = dueOf(w, 0) + grace
        (Seq(w.start, w.start + 1, miss - 1) ++ (w.start to miss - 1 by 7)).foreach { h =>
          withClue(s"S+${h - w.start}: ") {
            val s = ok(borrower(ctx), repayAccrued(l, h))
            if (w.erg) s.getOutputsToSpend.get(0).getValue shouldBe w.repayment + accruedOn(l.bond, h) + batchingFee
            else sigUsd(spendOutput(s, 0).tokens) shouldBe w.repayment + accruedOn(l.bond, h)
            refusal(borrower(ctx), fiRepayTx(w, l.bond, h, pots = Seq.empty, settle = paying(w, l.bond, w.repayment + accruedOn(l.bond, h) - 1L)))
          }
        }
        Seq(miss, miss + 1).foreach(h => no(borrower(ctx), repayAccrued(l, h)))
      }
    }

    property(s"early repayment in the last block before a coupon is missed: owes that whole coupon, also when it is the last one ($kind)") {
      withCtx { ctx =>
        val w = withTerm(world(ctx, kind), 8, 1L)
        val l = born(w)
        val miss = dueOf(w, 0) + grace
        val s = ok(borrower(ctx), repayAccrued(l, miss - 1))
        cashIn(l, s, lender(ctx), l.unit, miss) shouldBe (if (w.erg) (4100000000L + w.coupon, 0L) else (101000000L, 800L + w.coupon))
        s.getOutputsToSpend.get(1).getValue shouldBe w.collateralErg
        no(borrower(ctx), repayAccrued(l, miss))
        val w3 = world(ctx, kind)
        val two = paidUp(born(w3), 2L)
        val end = dueOf(w3, 2) + grace - 1
        ok(borrower(ctx), repayAccrued(two, end))
        refusal(borrower(ctx), fiRepayTx(w3, two.bond, end, pots = two.pot.toSeq, settle = onTop(paying(w3, two.bond, w3.repayment + w3.coupon - 1L), two.pot.toSeq)))
        no(borrower(ctx), repayAccrued(two, dueOf(w3, 2) + grace))
      }
    }

    property(s"early repayment of a bond with no coupons: owes R alone, also when its terms name a coupon amount ($kind)") {
      withCtx { ctx =>
        for (c <- Seq(0L, world(ctx, kind).coupon)) {
          val w = withTerms(world(ctx, kind), 7 -> c, 8 -> 0L, 12 -> 0L)
          val l = born(w)
          Seq(w.start, w.start + 199, w.start + 200, w.maturity.toInt - 1).foreach(h => owes(l, h, w.repayment))
        }
        // Also with a first offset above the period, which the order refuses with or without coupons.
        val odd = withTerms(world(ctx, kind), 8 -> 0L, 9 -> 400L, 12 -> 0L)
        refusal(lender(ctx), fiFillTx(fillOf(odd)))
        val loose = fillOf(odd, orderScript = contracts.order(ctx, odd.erg, "firstOffset <= period &&" -> "firstOffset <= 1000000000L &&"))
        val s = ok(lender(ctx), fiFillTx(loose))
        val l = Live(odd, loose.orderIn.bytes, spendOutput(s, 1), None, spendOutput(s, 0), loose.height)
        owes(l, odd.start + 300, odd.repayment)
        edge(l, odd.start + 300, cleanOf(odd))
      }
    }

    property(s"early repayment in the block of the fill: a start dated 8 blocks back already owes the interest of those blocks ($kind)") {
      withCtx { ctx =>
        val w = withTerms(world(ctx, kind), 9 -> 8L, 10 -> 30L, 11 -> 30L, 12 -> 0L)
        val f = fillOf(w, height = w.start + 8)
        val s = ok(lender(ctx), fiFillTx(f))
        val l = Live(w, f.orderIn.bytes, spendOutput(s, 1), None, spendOutput(s, 0), w.start + 8)
        owes(l, l.at, w.repayment + w.coupon)
        val usual = withTerms(world(ctx, kind), 12 -> 0L)
        val g = fillOf(usual, height = usual.start + 8)
        val t = ok(lender(ctx), fiFillTx(g))
        val m = Live(usual, g.orderIn.bytes, spendOutput(t, 1), None, spendOutput(t, 0), usual.start + 8)
        owes(m, m.at, usual.repayment + accrued(usual.start, usual.terms, 0L, m.at))
        accrued(usual.start, usual.terms, 0L, m.at) should be > 0L
      }
    }

    property(s"early repayment with coupons of 2^61 raw units: exact; past 2^63 owed it throws, and liquidation still signs ($kind)") {
      withCtx { ctx =>
        val w = withTerms(world(ctx, kind), 7 -> (1L << 61), 11 -> 200L, 12 -> 0L)
        val l = born(w)
        def a(h: Int): Long = accrued(w.start, w.terms, 0L, h)
        if (!w.erg) Seq(w.start + 1, dueOf(w, 0) - 1, dueOf(w, 0) + 100).foreach(h => owes(l, h, w.repayment + a(h)))
        ok(executor(ctx), liquidating(l, dueOf(w, 0) + 200))
        val huge = withTerm(w, 7, Long.MaxValue)
        val m = born(huge)
        throwing(borrower(ctx), repayWith(m, dueOf(w, 0), 1000L * (if (w.erg) 1000000000L else 1L))) should include("out of long range")
        ok(borrower(ctx), repayWith(m, w.start, w.repayment))
        ok(executor(ctx), liquidating(m, dueOf(w, 0) + 200))
      }
    }

    property(s"coupon and count at Long.MaxValue, protected or not: liquidation, Record and Recollateralize still sign ($kind)") {
      withCtx { ctx =>
        val b0 = world(ctx, kind)
        for (prot <- Seq(0L, 1000L, Long.MaxValue)) withClue(s"protection $prot: ") {
          val w = b0.copy(terms = b0.terms.updated(7, Long.MaxValue).updated(8, Long.MaxValue) :+ prot)
          ok(executor(ctx), fiLiquidateTx(w, fiIn(w, fiBox(w)), w.due(0) + grace))
          ok(executor(ctx), fiLiquidateTx(w, fiIn(w, fiBox(w)), w.maturity.toInt))
          ok(executor(ctx), recordTx(w, fiIn(w, fiBox(w)), w.due(0) + 2, 0L))
          ok(borrower(ctx), recollatTx(w, fiIn(w, fiBox(w)), w.start + 100))
        }
      }
    }

    property(s"a bond no order makes, one schedule or protection term at its largest or smallest: repayment is refused by the protection alone, and nothing throws ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val l = born(w)
        val h = w.due(0) - 10
        def odd(i: Int, v: Long): Live = {
          val x = withTerm(w.copy(terms = w.terms.padTo(16, 0L)), i, v)
          l.copy(w = x, bond = inputAt(l.bond.toUTXO.withRegNum(6, longsValue(x.terms: _*)).setCreationHeight(w.start), ctx, 0))
        }
        def pay(x: Live): Tx = repayWith(x, h, w.repayment + 2L * w.coupon)
        for (i <- Seq(8, 9, 10, 11, 13)) withClue(s"R6($i): ")(ok(borrower(ctx), pay(odd(i, Long.MaxValue))))
        for (i <- Seq(8, 15)) withClue(s"R6($i): ")(ok(borrower(ctx), pay(odd(i, Long.MinValue))))
        refusal(borrower(ctx), pay(odd(15, Long.MaxValue)))
        ok(executor(ctx), liquidating(odd(15, Long.MaxValue), w.maturity.toInt))
      }
    }
  }

  // ═══ WHO PAYS, AND WHO IS PAID ════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"early repayment by a third party returns all the collateral; the borrower may keep back R and the accrued interest from it, not a raw unit more ($kind)") {
      withCtx { ctx =>
        val rich = if (kind == ErgBond) world(ctx, kind, collateralErg = 10000000000L)
          else world(ctx, kind, collateral = Seq(Token(collateralToken, 100L), Token(SigUSD, 2000L)))
        val (b, me) = (borrower(ctx), executor(ctx))
        for (l <- Seq(born(rich), paidUp(born(rich), 1L)); h <- Seq(rich.due(0) - 1, rich.due(0) + 10)) {
          val w = l.w
          val due = w.repayment + accruedOn(l.bond, h)
          val whole = returned(w, l.bond)
          def less(n: Long): UTXO = if (w.erg) whole.subValue(n) else whole.setTokens(whole.tokens.map(t => if (t.id == SigUSD) Token(SigUSD, t.amount - n) else t): _*)
          withClue(s"paid=${l.paid} h=S+${h - w.start} due=$due: ") {
            ok(me, repayWith(l, h, due, payer = me))
            refusal(me, repayWith(l, h, due - 1L, payer = me))
            refusal(me, repayWith(l, h, due, back = less(1L), payer = me))
            ok(b, repayWith(l, h, due, back = less(due)))
            refusal(b, repayWith(l, h, due, back = less(due + 1L)))
            refusal(b, repayWith(l, h, due - 1L, back = less(due - 1L)))
            // Nothing from outside but fees: the settlement is paid out of the bond's own collateral.
            val spent = l.pot.toSeq
            ok(b, txAt(ctx, h, (vars(l.bond, Seq(1 -> int(0), 2 -> int(1))) +: spent) :+ wallet(ctx, b, 6, h, value = 10L * minBox),
              Seq(onTop(paying(w, l.bond, due), spent), less(due)), b.getAddress, burn = spent.map(_.tokens.head)))
          }
        }
      }
    }

    property(s"a buyer pays accrued interest and the borrower repays in the next block: the buyer gets R, the reserve and at least the interest it paid ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val l = born(w)
        for ((h, accruedNow) <- Seq((dueOf(w, 0) - 1, if (w.erg) 99583334L else 20L),
          (dueOf(w, 0) + grace - 2, if (w.erg) 199166667L else 40L))) {
          val price = priceAt(l, h)
          price - cleanOf(w) shouldBe accruedNow
          val s = ok(me, buy(l, h, price))
          val repaid = ok(borrower(ctx), repayAccrued(l, h + 1))
          val got = cashIn(l, repaid, me, spendOutput(s, 1), h + 2)
          val owedThen = accrued(w.start, w.terms, 0L, h + 1)
          owedThen should be >= accruedNow
          got shouldBe (if (w.erg) (4000000000L + 100000000L + owedThen, 0L) else (minBox + 100000000L, 800L + owedThen))
        }
      }
    }

    property(s"a unit sold and its bond repaid in one block: the buyer gets back the price and the accrued interest it paid ($kind)") {
      withCtx { ctx =>
        val big = if (kind == ErgBond) 10000000000L else 2000L
        val w = withTerms(world(ctx, kind), 7 -> big, 12 -> 0L)
        val l = born(w)
        val me = executor(ctx)
        val h = dueOf(w, 0) + 199
        val interest = big + (big * 199L + 239L) / 240L
        val price = priceAt(l, h, w.repayment)
        price - w.repayment shouldBe interest
        val s = ok(me, buy(l, h, price, box = askBox(l, w.repayment)))
        refusal(borrower(ctx), repayWith(l, h, w.repayment + interest - 1L))
        val got = cashIn(l, ok(borrower(ctx), repayWith(l, h, w.repayment + interest)), me, spendOutput(s, 1), h + 1)
        (if (w.erg) got._1 - batchingFee else got._2) shouldBe price
      }
    }

    property(s"a loan filled at the most the offer pays and repaid in the next block: the lender loses nothing, in nanoERG or raw SigUSD ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        def net(p: Long, offer: UTXO): (Long, Long) = {
          val s = ok(executor(ctx), lending(w, p)(x => offerFillTx(fillOf(x), offer)))
          val l = Live(w, Array.emptyByteArray, spendOutput(s, 1), None, spendOutput(s, 0), fillHeight(w))
          val next = spendOutput(s, 3)
          val (erg, usd) = cashIn(l, ok(borrower(ctx), repayAccrued(l, l.at + 1)), lender(ctx), l.unit, l.at + 2)
          (erg + minBox - (offer.value - next.value), usd - (sigUsd(offer.tokens) - sigUsd(next.tokens)))
        }
        // The fee was inside R, and one block of interest comes on top. A token batcher takes 4%: 770 + 30 = R.
        val t = OTerms(yieldBps = 1000L)
        if (w.erg) net(topOf(w), offerOf(w, t)) shouldBe ((416667L, 0L))
        else {
          net(770L, offerOf(w, t.copy(rewardBudget = 40L))) shouldBe ((0L, 1L))
          refusal(executor(ctx), lending(w, 771L)(x => offerFillTx(fillOf(x), offerOf(w, t.copy(rewardBudget = 40L)))))
        }
      }
    }
  }

  // ═══ CALL PROTECTION ══════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"call protection at its longest ends 720 blocks before maturity, on an order with a fixed start or none; past that bound a bond could never be repaid ($kind)") {
      withCtx { ctx =>
        val base = world(ctx, kind)
        val l = lender(ctx)
        val longest = base.maturity - base.start - 720L
        // On close, the same against the duration.
        val close = onClose(base, 2000L)
        ok(l, fiFillTx(fillOf(protectedFor(close, 1280L))))
        refusal(l, fiFillTx(fillOf(protectedFor(close, 1281L))))
        // A life under 720 blocks takes 0 or none.
        val short = withTerms(maturingAt(base, base.start + 700L), 8 -> 1L, 12 -> 0L)
        ok(l, fiFillTx(fillOf(short)))
        ok(l, fiFillTx(fillOf(protectedFor(short, 0L))))
        refusal(l, fiFillTx(fillOf(protectedFor(short, 1L))))
        // At the longest, the borrower repays from 720 blocks before maturity, every coupon paid.
        val done = paidUp(born(protectedFor(base, longest)), 3L)
        refusal(borrower(ctx), repayAccrued(done, base.maturity.toInt - 721))
        ok(borrower(ctx), repayAccrued(done, base.maturity.toInt - 720))
        ok(borrower(ctx), repayAccrued(done, base.maturity.toInt - 1))
        // Without the order's bound a bond fills that can never be repaid: the borrower loses the collateral at maturity.
        val trap = protectedFor(base, base.maturity - base.start)
        val f = fillOf(trap, orderScript = orderWith(base, OrderBound))
        val filled = ok(l, fiFillTx(f))
        val stuck = paidUp(Live(trap, f.orderIn.bytes, spendOutput(filled, 1), None, spendOutput(filled, 0), f.height), 3L)
        (base.start + 700 to base.maturity.toInt + 1 by 100).foreach(x => refusal(borrower(ctx), repayAccrued(stuck, x)))
        refusal(borrower(ctx), repayAccrued(stuck, base.maturity.toInt - 1))
        ok(executor(ctx), liquidating(stuck, base.maturity.toInt))
      }
    }

    property(s"call protection does not move liquidation: a missed coupon and maturity liquidate at the same heights as without it ($kind)") {
      withCtx { ctx =>
        val base = world(ctx, kind)
        for (l <- Seq(born(base), born(protectedFor(base, 1000L)))) {
          val miss = base.due(0) + grace
          refusal(executor(ctx), liquidating(l, miss - 1))
          ok(executor(ctx), liquidating(l, miss))
          val done = paidUp(l, 3L)
          refusal(executor(ctx), liquidating(done, base.maturity.toInt - 1))
          ok(executor(ctx), liquidating(done, base.maturity.toInt))
        }
      }
    }

    property(s"call protection with a breach open: the borrower cures, or leaves for R and every unpaid coupon; from the deadline the bond is only liquidated ($kind)") {
      withCtx { ctx =>
        val base = world(ctx, kind)
        def open(n: Long): Live = breach(paidUp(born(protectedFor(base, n)), 1L), base.due(0), 0L)
        val l = open(1000L)
        val d = r9(l.bond)(5).toInt
        val b = borrower(ctx)
        Seq(base.due(0) + 1, d - 1).foreach { h =>
          refusal(b, repayAccrued(l, h))
          owes(l, h, base.repayment + 2L * base.coupon)
        }
        ok(b, cureTx(l.w, l.bond, d - 1))
        refusal(b, cureTx(l.w, l.bond, d - 1, priced = d - 1 - maxAge - 1))
        refusal(executor(ctx), liquidating(l, d - 1))
        ok(executor(ctx), liquidating(l, d))
        refusal(b, repayAccrued(l, d))
        // Unprotected, or once the protection has run out, the borrower repays out of the breach until the deadline.
        ok(b, repayAccrued(open(0L), base.due(0) + 1))
        val ends = open(250L)
        refusal(b, repayAccrued(ends, base.start + 249))
        ok(b, repayAccrued(ends, base.start + 250))
        ok(b, repayAccrued(ends, d - 1))
      }
    }

    property(s"leaving through a breach: R and every unpaid coupon, to one raw unit, with no oracle, by anyone, until the deadline ($kind)") {
      withCtx { ctx =>
        val base = world(ctx, kind)
        val (b, me) = (borrower(ctx), executor(ctx))
        // A cure window longer than the grace of 240.
        val w = withTerm(protectedFor(base, 1000L), 13, 300L)
        for (k <- Seq(0L, 1L)) {
          val (whole, at) = (paidUp(born(w), k), base.due(0) + 1)
          val l = whole.copy(at = at, bond = spendOutput(ok(me, recordTx(w, whole.bond, at, 0L,
            next = recorded(w, whole.bond, at, 0L, deadline = at + 300L))), 0))
          val d = r9(l.bond)(5).toInt
          val least = w.repayment + (3L - k) * w.coupon
          // With no coupon paid the first one is missed before the deadline.
          val last = if (k == 0L) base.due(0) + grace - 1 else d - 1
          repayAccrued(l, last).unsigned.getDataInputs.size shouldBe 0
          Seq(base.due(0) + 1, base.due(0) + 2, last).foreach(h => owes(l, h, least))
          refusal(b, repayWith(l, last + 1, least))
          ok(me, liquidating(l, last + 1))
          // The clause does it: without it the same payment is refused.
            refusal(b, repayWith(under(l, bondWith(base, FiStandardContractSet.NoExit)), last, least))
          // Curing with an oracle box older than allowed is refused, so the exit is the only way out.
          if (k == 1L) refusal(b, cureTx(w, l.bond, d - 1, priced = d - 1 - maxAge - 1))
          // A third party may pay it too; the collateral goes to the borrower.
          ok(me, repayWith(l, last, least, payer = me))
        }
      }
    }

    property(s"call protection refuses any payment while no breach is open, before one and after its cure; once it ends the bond takes R and the accrued interest ($kind)") {
      withCtx { ctx =>
        val base = world(ctx, kind)
        val b = borrower(ctx)
        val all = base.repayment + 10L * base.coupon
        val l = paidUp(born(protectedFor(base, 1000L)), 1L)
        val h = base.due(0) + 1
        Seq(l.at, h).foreach(x => refusal(b, repayWith(l, x, all)))
        val open = breach(l, h, 0L)
        val done = cure(open, h + 5)
        Seq(h + 5, h + 50).foreach(x => refusal(b, repayWith(done, x, all)))
        val three = paidUp(done, 3L)
        refusal(b, repayWith(three, base.start + 999, all))
        owes(three, base.start + 1000, base.repayment + accruedOn(three.bond, base.start + 1000))
        // Unprotected, or past the end with the breach still open: R and accrued.
        val ends = breach(paidUp(born(protectedFor(base, 250L)), 1L), base.due(0), 0L)
        owes(ends, base.start + 249, base.repayment + 2L * base.coupon)
        owes(ends, base.start + 250, base.repayment + accruedOn(ends.bond, base.start + 250))
        val free = born(base)
        owes(free, base.start + 50, base.repayment + accruedOn(free.bond, base.start + 50))
      }
    }

    property(s"a borrower who records a breach to leave early pays at least what waiting costs at every height, and the unit holder receives it ($kind)") {
      withCtx { ctx =>
        val base = world(ctx, kind)
        val b = borrower(ctx)
        val w = protectedFor(base, 1000L)
        val l = paidUp(born(w), 1L)
        val h = base.due(0) + 1
        // The borrower records the breach itself, keeps the bounty, and leaves in the same block.
        val rec = ok(b, recordTx(w, l.bond, h, 0L, by = b, next = recorded(w, l.bond, h, 0L).subValue(FiStandardSpecBase.RecordBounty)))
        val open = l.copy(bond = spendOutput(rec, 0), at = h)
        val now = w.repayment + 2L * w.coupon
        owes(open, h, now)
        // Waiting: coupons paid when due, then R and accrued, at every height the protection allows.
        val waits = (w.start + 1000 until w.maturity.toInt).map { x =>
          val paid = (0L until 3L).count(k => dueOf(w, k) <= x).toLong
          (x - w.start, (paid - 1L) * w.coupon + w.repayment + accrued(w.start, w.terms, paid, x))
        }
        waits.foreach(_._2 should be <= now)
        // With a protection that ends inside the schedule waiting is cheaper.
        val inside = (base.start + 300 until w.maturity.toInt).map { x =>
          val paid = (0L until 3L).count(k => dueOf(w, k) <= x).toLong
          (paid - 1L) * w.coupon + w.repayment + accrued(w.start, w.terms, paid, x)
        }
        inside.foreach(_ should be <= now)
        val s = ok(b, repayWith(open, h, now))
        val pot = l.pot.map(uncollected(w, _)).get
        val got = cashIn(open, s, lender(ctx), l.unit, h + 1)
        if (w.erg) got._1 shouldBe now + batchingFee + l.pot.get.value else got._2 shouldBe now + pot
      }
    }

    property(s"a breach recorded 30 blocks before the protection ends, with 30 blocks to cure: the borrower can leave for R and every unpaid coupon until the deadline ($kind)") {
      withCtx { ctx =>
        val base = withTerms(world(ctx, kind), 9 -> 200L, 10 -> 540L, 13 -> 30L)
        val w = withTerm(base.copy(terms = base.terms.padTo(16, 0L)), 15, 1280L)
        // Coupons due at 200, 740, 1280: the last checkpoint is the protected height itself; the one used is 740, late in its grace.
        val x = withTerms(w, 11 -> 530L)
        val l = paidUp(born(x), 1L)
        val two = payAt(l, dueOf(x, 1))
        val h = x.start + 1250
        val r = spendOutput(ok(executor(ctx), recordTx(x, two.bond, h, 1L, next = recorded(x, two.bond, h, 1L, h + 30L))), 0)
        val held = two.copy(bond = r, at = h)
        Seq(h + 1, h + 15, h + 29).foreach(y => owes(held, y, x.repayment + x.coupon))
        Seq(h + 30, h + 31, x.maturity.toInt - 1).foreach(y => refusal(borrower(ctx), repayWith(held, y, x.repayment + 10L * x.coupon)))
        ok(borrower(ctx), cureTx(x, r, h + 29))
        refusal(borrower(ctx), cureTx(x, r, h + 29, priced = h + 29 - maxAge - 1))
        ok(executor(ctx), liquidating(held, h + 30))
      }
    }

    property(s"lend offer: asking for call protection, it does not buy a unit whose protection has run out; asking for none, it does ($kind)") {
      withCtx { ctx =>
        val base = world(ctx, kind)
        val me = executor(ctx)
        val top = base.repayment - (if (base.erg) 100000000L else 1L)
        val h = base.start + 260
        val late = paidUp(born(protectedFor(base, 100L)), 1L)
        ok(me, offerBuys(late, offerOf(late.w), h, top, Seq.empty))
        refusal(me, offerBuys(late, offerOf(late.w, OTerms(protection = 1L)), h, top, Seq.empty))
      }
    }
  }

  // ═══ CURE ═════════════════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"cure in the block of its Record, shown the oracle price from before it, is refused; the full top-up in nanoERG signs from the next block to the last of the window ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val b = borrower(ctx)
        val l = paidUp(born(w), 1L)
        val h = w.due(0) + 3
        val (old, now) = (oracle(ctx, w.calm, h - 10), oracle(ctx, w.slump, h - 1, index = 21))
        val honest = if (w.erg) 1500000000L else 700000000L
        def rec(deadline: Long): InputUTXO = spendOutput(ok(b, recordTx(w, l.bond, h, 0L, data = Seq(now), by = b,
          next = recorded(w, l.bond, h, 0L, deadline).subValue(FiStandardSpecBase.RecordBounty))), 0)
        def topped(x: InputUTXO, at: Int, more: Long): UTXO = succ(x, r9(x).updated(5, 0L), at).addValue(more)
        val r = rec(h + cureBlocks)
        refusal(b, cureTx(w, r, h, next = topped(r, h, 1L), data = Seq(old)))
        refusal(b, cureTx(w, r, h, next = topped(r, h, honest), data = Seq(now)))
        ok(b, cureTx(w, r, h + 1, next = topped(r, h + 1, honest), data = Seq(now)))
        refusal(b, cureTx(w, r, h + 1, next = topped(r, h + 1, 1L), data = Seq(now)))
        ok(b, cureTx(w, r, h + cureBlocks - 1, next = topped(r, h + cureBlocks - 1, honest)))
        // A recorder's 15 blocks of slack delay the first cure as much, and the last.
        val far = rec(h + cureBlocks + 15L)
        refusal(b, cureTx(w, far, h + 15, next = topped(far, h + 15, honest)))
        ok(b, cureTx(w, far, h + 16, next = topped(far, h + 16, honest)))
        // Without the clause the pair signs.
        val loose = bondWith(w, "&& height > deadline - borrower(13)" -> "")
        val r2 = inputAt(r.toUTXO.setContract(loose).setCreationHeight(h), ctx, 0)
        ok(b, cureTx(w, r2, h, next = topped(r2, h, 1L), data = Seq(old)))
      }
    }

    property(s"cure window: 99 of its 100 blocks sign, also when the recorder sets the latest deadline; the borrower can repay from the Record's own block ($kind)") {
      withCtx { ctx =>
        val w0 = world(ctx, kind)
        val w = w0.copy(terms = w0.terms :+ 1200L)
        val h = w.due(0) + 2
        for (late <- Seq(0, 15)) {
          val b = fiIn(w, fiBox(w, paid = 1L))
          val s = spendOutput(ok(executor(ctx), recordTx(w, b, h, 0L, next = recorded(w, b, h, 0L, h + 100L + late))), 0)
          val signs = (h to (h + 100 + late)).filter(x => scala.util.Try(ok(borrower(ctx), cureTx(w, s, x))).isSuccess)
          signs.head shouldBe h + late + 1; signs.last shouldBe h + 99 + late; signs.size shouldBe 99
          ok(borrower(ctx), fiRepayTx(w, s, h)); ok(borrower(ctx), fiRepayTx(w, s, h + 99 + late)); no(borrower(ctx), fiRepayTx(w, s, h + 100 + late))
        }
      }
    }
  }
}
