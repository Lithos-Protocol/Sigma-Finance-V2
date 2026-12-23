package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Token, UTXO}

import scala.util.Random

/**
 * What a lender or a buyer has received when the bond is repaid early: at least cost x (1 + yield x blocks held / year), in the
 * loan's asset, nanoERG or raw SigUSD. R is the repayment R6(0). What a repayment brings is taken from the bond itself: the
 * amount it signs, and refuses one raw unit under.
 *
 * The yield tested is the one a screen would show, the highest the yield line accepts at the price paid:
 * (owed - cost) / cost over the blocks left. It is never below the offer's required yield.
 */
class FiStandardYieldSpec extends AnyPropSpec with FiStandardPricingSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardFormulas._

  private case class Terms(w: W, t: OTerms)

  private def pick(r: Random, lo: Long, hi: Long): Long = if (hi <= lo) lo else lo + (r.nextDouble() * (hi - lo + 1L).toDouble).toLong.min(hi - lo)
  /** Spread over the orders of magnitude between `lo` and `hi`. */
  private def scale(r: Random, lo: Long, hi: Long): Long =
    math.exp(math.log(lo.toDouble) + r.nextDouble() * (math.log(hi.toDouble) - math.log(lo.toDouble))).toLong.max(lo).min(hi)

  /** A schedule the order takes, and an offer's yield terms. */
  private def draw(ctx: BlockchainContext, kind: Kind, r: Random): Terms = {
    val base = world(ctx, kind)
    val grace = if (r.nextInt(4) == 0) 30L else pick(r, 30L, 2000L)
    val period = if (r.nextInt(4) == 0) grace.max(30L) else grace.max(30L) + pick(r, 0L, 60000L)
    val least = math.max(0L, fillHeight(base) + 30L - base.start - grace).max(fillHeight(base).toLong - base.start)
    val offset = if (r.nextInt(3) == 0) least else if (r.nextInt(3) == 0) period else pick(r, least, period)
    val most = ((788400L - offset - grace - 1L) / period).max(0L).min(39L) + 1L
    val n = pick(r, 1L, most)
    val last = offset + (n - 1L) * period + grace
    val life = if (r.nextInt(3) == 0) last + 1L else pick(r, last + 1L, 788400L.min(last + 100000L))
    val repay = if (kind == ErgBond) scale(r, 1000000000L, 500000000000L) else scale(r, 10L, 1000000000L)
    val coupon = scale(r, 1L, repay.max(2L))
    val w = withTerms(maturingAt(base, base.start + life), 0 -> repay, 2 -> (if (kind == ErgBond) repay else minBox),
      7 -> coupon, 8 -> n, 9 -> offset, 10 -> period, 11 -> grace, 12 -> 0L)
    // Yields around what the bond can pay, so that the yield line binds about as often as the cap.
    val whole = (BigInt(coupon) * n * Year / (BigInt(repay) * life)).min(BigInt(1L) << 40).toLong.max(1L)
    val y = pick(r, 0L, 3L * whole)
    val curve = if (r.nextInt(3) == 0) Seq((pick(r, 0L, 3L * whole), life / 3L + 1L), (pick(r, 0L, 3L * whole), life + 500L)) else Seq.empty
    Terms(w, OTerms(yieldBps = if (curve.isEmpty) y else y / 4L, curve = curve, maxBlocks = 1000000000L,
      // A token batcher takes up to 6% of the price in raw SigUSD, and at least 1.
      rewardBudget = if (kind == ErgBond) OTerms().rewardBudget else ((repay % 7L) * repay / 100L).max(2L)))
  }

  /** The bond of `w` filled from its order, lending the specs' principal or, if that is less, the repayment. */
  private def lent(w: W): Live = lending(w, priceOf(w).min(w.repayment))(born)

  /** An offer able to pay for the whole loan: a token offer's capital is the repayment. */
  private def offerSized(w: W, t: OTerms): UTXO = {
    val o = offerOf(w, t, bounds = Bounds(0L, 1L, 1000000000L, 1000000000L, 1000000000L))
    if (w.erg) o else o.withRegNum(5, longsValue(offerTermsOf(o).updated(11, w.repayment): _*)).setTokens(Token(SigUSD, w.repayment))
  }
  private def fee(w: W, t: OTerms, p: Long): Long = if (w.erg) 100000000L else (BigInt(t.rewardBudget) * p / w.repayment).toLong
  private def topPrice(w: W, t: OTerms, paid: Long, left: Long): Long = {
    val (rate, span) = required(t.yieldBps, t.curve, left)
    val cost = mostCost(owed(w.repayment, w.coupon, w.terms(8), paid), rate, span, left).min(BigInt(w.repayment)).toLong
    if (w.erg) cost - fee(w, t, 0L)
    else {
      // The largest price that with its fee stays within `cost`.
      val near = (BigInt(cost) * w.repayment / (BigInt(w.repayment) + t.rewardBudget)).toLong
      Iterator.iterate(near)(_ + 1L).takeWhile(p => p + fee(w, t, p) <= cost).foldLeft(near)((_, p) => p)
    }
  }

  /** The yield of `cost` on `all`, held to maturity: (rate, span), exact. */
  private def shown(all: BigInt, cost: Long, left: Long): (BigInt, BigInt) = ((all - cost) * Year, BigInt(cost) * left)
  private def atLeast(t: OTerms, left: Long, rate: BigInt, span: BigInt): Unit = {
    val (r, s) = required(t.yieldBps, t.curve, left)
    (rate * s >= r * span) shouldBe true
  }

  /** The coupons a live bond can have paid at `h`: the fewest without a miss, the most the early-payment rule allows. */
  private def payable(w: W, h: Int, from: Long): (Long, Long) = {
    val n = w.terms(8)
    val fewest = (0L to n).find(k => k == n || dueOf(w, k) + w.terms(11) > h).get.max(from)
    val most = (n to 0L by -1L).find(k => k == 0L || dueOf(w, k - 1L) - w.terms(10) <= h).get.max(fewest)
    (fewest, most)
  }

  private def heights(r: Random, w: W, from: Int): Seq[Int] = {
    val n = w.terms(8).toInt
    val d = dueOf(w, r.nextInt(n).toLong)
    val end = w.maturity.toInt - 1
    Seq(from, end, d - 1, d, d + 1, d + w.terms(11).toInt - 1, pick(r, from, end).toInt, pick(r, from, end).toInt)
      .filter(h => h >= from && h <= end)
  }

  private class Tally {
    var points = 0; var capped = 0; var worst: Option[(BigInt, String)] = None; var blunt = 0
    /** `got` against cost x (1 + rate x held / (span x Year)), in raw units rounded against the lender. */
    def add(got: BigInt, bare: BigInt, cost: Long, rate: BigInt, span: BigInt, held: Long, clue: String): Unit = {
      val need = BigInt(cost) * (Year * span + rate * held)
      val spare = (got * Year * span - need) / (Year * span) - (if ((got * Year * span - need) % (Year * span) < 0) 1 else 0)
      points += 1
      if (worst.forall(_._1 > spare)) worst = Some((spare, clue))
      if (bare * Year * span < need) blunt += 1
    }
  }

  private def describe(x: Terms, cost: Long, k: Long, h: Int): String = {
    val w = x.w
    s"R=${w.repayment} c=${w.coupon} n=${w.terms(8)} offset=${w.terms(9)} period=${w.terms(10)} grace=${w.terms(11)} life=${w.maturity - w.start}" +
      s" cost=$cost yield=${x.t.yieldBps} curve=${x.t.curve} paid=$k H=S+${h - w.start}"
  }

  /** Loans filled at the most the offer pays, each repaid at up to four heights. */
  private def newLoans(ctx: BlockchainContext, kind: Kind, samples: Int): Unit = {
    val r = new Random(20261222L)
    val tally = new Tally
    var loans = 0; var refusedNext = 0
    while (loans < samples) {
      val x = draw(ctx, kind, r)
      val from = fillHeight(x.w)
      val left = x.w.maturity - from
      val p = topPrice(x.w, x.t, 0L, left)
      if (p > 0L && (x.w.erg || p * 2L >= x.w.repayment)) lending(x.w, p) { w =>
        loans += 1
        val f = fillOf(w)
        val offer = offerSized(w, x.t)
        val s = withClue(describe(x, p, 0L, from) + ": ")(ok(executor(ctx), offerFillTx(f, offer)))
        if (loans % 5 == 0 && (w.erg || p + 1L + fee(w, x.t, p + 1L) <= w.repayment)) {
          refusal(executor(ctx), lending(x.w, p + 1L)(y => offerFillTx(fillOf(y), offer))); refusedNext += 1
        }
        val l = Live(w, f.orderIn.bytes, spendOutput(s, 1), None, spendOutput(s, 0), from)
        val cost = p + fee(w, x.t, p)
        val (rate, span) = shown(owed(w.repayment, w.coupon, w.terms(8), 0L), cost, left)
        atLeast(x.t, left, rate, span)
        if (cost == w.repayment) tally.capped += 1
        for (h <- (from +: r.shuffle(heights(r, w, from)).take(3)).distinct) {
          val (a, b) = payable(w, h, 0L)
          val k = if (r.nextInt(3) > 0) a else pick(r, a, b)
          val least = w.repayment + accruedOn(stateAt(l, k).bond, h)
          owes(stateAt(l, k), h, least)
          tally.add(BigInt(w.coupon) * k + least, BigInt(w.coupon) * k + w.repayment, cost, rate, span, h - from, describe(x, cost, k, h))
        }
      }
    }
    println(s"FIYIELD|new loans $kind|loans=$loans, at the cap ${tally.capped}, one more refused $refusedNext, repayments=${tally.points}|least spare ${tally.worst.get}|short if the bond took R alone: ${tally.blunt}")
    tally.worst.get._1 should be >= BigInt(0)
    // The measure can fail: a bond that took R alone would leave the lender short.
    tally.blunt should be > samples / 15
  }

  /** Units bought at the most the offer pays, with any number of coupons due and paid, each bond then repaid at up to three later heights. */
  private def existingUnits(ctx: BlockchainContext, kind: Kind, samples: Int): Unit = {
    val r = new Random(1222L)
    val tally = new Tally
    var bought = 0; var ahead = 0
    while (bought < samples) {
      val x = draw(ctx, kind, r)
      val w = x.w
      // The loan itself costs whatever an order lends: only the purchase is the offer's.
      val at = pick(r, fillHeight(w), w.maturity - 2L).toInt
      val (a, b) = payable(w, at, 0L)
      val k = if (r.nextInt(3) > 0) a else pick(r, a, b)
      val left = w.maturity - at
      val p = topPrice(w, x.t, k, left)
      if (p > 0L && (w.erg || p * 2L >= w.repayment)) {
        val l = stateAt(lent(w), k)
        val offer = offerSized(w, x.t).withRegNum(5, longsValue(offerTermsOf(offerSized(w, x.t)).updated(6, Int.MaxValue.toLong): _*))
        if (k > 0L && at < dueOf(w, k - 1L)) { refusal(executor(ctx), offerBuys(l, offer, at, p, Seq.empty)); ahead += 1 }
        else {
          bought += 1
          withClue(describe(x, p, k, at) + ": ")(ok(executor(ctx), offerBuys(l, offer, at, p, Seq.empty)))
          val cost = p + fee(w, x.t, p)
          val (rate, span) = shown(owed(w.repayment, w.coupon, w.terms(8), k), cost, left)
          atLeast(x.t, left, rate, span)
          if (cost == w.repayment) tally.capped += 1
          for (h <- (at +: r.shuffle(heights(r, w, at)).take(2)).distinct) {
            val (a2, b2) = payable(w, h, k)
            val k2 = if (r.nextInt(3) > 0) a2 else pick(r, a2, b2)
            val then_ = stateAt(l.copy(bond = l.bond, pot = None), k2)
            val least = w.repayment + accruedOn(then_.bond, h)
            owes(then_, h, least)
            tally.add(BigInt(w.coupon) * (k2 - k) + least, BigInt(w.coupon) * (k2 - k) + w.repayment, cost, rate, span, h - at,
              describe(x, cost, k2, h) + s" bought at S+${at - w.start} with $k paid")
          }
        }
      }
    }
    println(s"FIYIELD|existing units $kind|bought=$bought, at the cap ${tally.capped}, refused for a coupon paid ahead $ahead, repayments=${tally.points}|least spare ${tally.worst.get}|short if the bond took R alone: ${tally.blunt}")
    tally.worst.get._1 should be >= BigInt(0)
    tally.blunt should be > samples / 12
  }

  /** Units bought from the priced ask at a clean price up to R, each bond then repaid at up to three later heights. */
  private def fromTheAsk(ctx: BlockchainContext, kind: Kind, samples: Int): Unit = {
    val r = new Random(2212L)
    val tally = new Tally
    val me = executor(ctx)
    var bought = 0; var above = 0
    while (bought < samples) {
      val x = draw(ctx, kind, r)
      val w = x.w
      val at = pick(r, fillHeight(w), w.maturity - 2L).toInt
      val (a, b) = payable(w, at, 0L)
      val k = if (r.nextInt(3) > 0) a else pick(r, a, b)
      // The seller may hold a unit whose early coupon it already collected: then only what is due counts as interest.
      val l = stateAt(lent(w), k, claimed = if (r.nextBoolean()) k else pick(r, 0L, k))
      val clean = if (r.nextInt(3) == 0) w.repayment else pick(r, w.repayment / 2L + 1L, w.repayment)
      val cost = priceAt(l, at, clean)
      val coupons = owed(w.repayment, w.coupon, w.terms(8), k) + l.waiting
      val left = w.maturity - at
      val funds = Seq(if (w.erg) wallet(ctx, me, 18, at - 1, value = 1000000L * Parameters.OneErg) else wallet(ctx, me, 18, at - 1, Seq(Token(SigUSD, 1L << 50))))
      if (coupons >= cost && (k == 0L || at >= dueOf(w, k - 1L))) {
        bought += 1
        withClue(describe(x, cost, k, at) + ": ")(ok(me, buy(l, at, cost, box = askBox(l, clean), extraIns = funds)))
        val (rate, span) = shown(coupons, cost, left)
        if (clean == w.repayment) tally.capped += 1
        for (h <- (at +: r.shuffle(heights(r, w, at)).take(2)).distinct) {
          val (a2, b2) = payable(w, h, k)
          val k2 = if (r.nextInt(3) > 0) a2 else pick(r, a2, b2)
          val then_ = stateAt(l.copy(pot = None), k2)
          val least = w.repayment + accruedOn(then_.bond, h)
          owes(then_, h, least)
          tally.add(BigInt(w.coupon) * (k2 - k) + l.waiting + least, BigInt(w.coupon) * (k2 - k) + l.waiting + w.repayment, cost, rate, span, h - at,
            describe(x, cost, k2, h) + s" clean=$clean bought at S+${at - w.start} with $k paid")
        }
        if (above < samples / 15) {
          // A clean price above the repayment by `more`, repaid in the same block: down by exactly `more`.
          val more = w.repayment / 10L + 1L
          ok(me, buy(l, at, cost - clean + w.repayment + more, box = askBox(l, w.repayment + more), extraIns = funds))
          owes(l, at, w.repayment + accruedOn(l.bond, at))
          cost - clean + w.repayment + more - (l.waiting + w.repayment + accruedOn(l.bond, at)) shouldBe more
          above += 1
        }
      }
    }
    println(s"FIYIELD|priced ask $kind|bought=$bought, clean at R ${tally.capped}, repayments=${tally.points}|least spare ${tally.worst.get}|short if the bond took R alone: ${tally.blunt}")
    // The purchase price holds the accrued interest rounded up: that rounding, under one raw unit, is all that can be missing.
    tally.worst.get._1 should be >= BigInt(-1)
    tally.blunt should be > samples / 6
  }

  for (kind <- kinds) {
    property(s"a loan filled at the most the offer pays and repaid at any height returns, in coupons, repayment and accrued interest, at least the offer's yield for the blocks it ran: 150 random loans ($kind)") {
      withCtx(newLoans(_, kind, 150))
    }

    property(s"an existing unit bought at the most the offer pays returns at least the offer's yield from the purchase to any later repayment: 60 random purchases ($kind)") {
      withCtx(existingUnits(_, kind, 60))
    }

    property(s"a unit bought from the priced ask at a clean price up to the repayment returns the yield it was shown, short of it by less than one raw unit; above the repayment the buyer can lose the difference: 45 random purchases ($kind)") {
      withCtx(fromTheAsk(_, kind, 45))
    }
  }

  property("yield floor by formula: 300000 random schedules, purchase and repayment heights by the builders' own formulas: a repayment never returns less than the simple yield at the price paid") {
    val rnd = new Random(7L)
    var worst = BigInt(Long.MaxValue)
    (1 to 300000).foreach { _ =>
      val n = 1 + rnd.nextInt(40); val p = 15L + rnd.nextInt(if (rnd.nextBoolean()) 60 else 5000)
      val first = (rnd.nextDouble() * (p + 1)).toLong.min(p); val g = rnd.nextInt(p.toInt + 1).toLong
      val m = first + (n - 1) * p + g + 1L + rnd.nextInt(3000)
      val r = 1L + rnd.nextInt(100000); val c = 1L + rnd.nextInt(if (rnd.nextBoolean()) 10 else 20000)
      val prot = if (rnd.nextInt(3) == 0 && m > 721) rnd.nextInt((m - 720).toInt).toLong else 0L
      val terms = Seq(r, 0L, 0L, m, 0L, 0L, 0L, c, n.toLong, first, p, g, 0L, 0L, 0L, prot)
      def due(k: Long): Long = first + k * p
      val h = (rnd.nextDouble() * m).toLong
      // Coupons paid: any number a live bond may have at h and the offer accepts: none missed, none ahead.
      val least = if (h < first + g) 0L else math.min(n.toLong, (h - first - g) / p + 1L)
      val top = if (h < first) 0L else math.min(n.toLong, (h - first) / p + 1L)
      val paid = least + (if (top > least) rnd.nextInt((top - least + 1).toInt) else 0)
      def st(k: Long): Seq[Long] = Seq(0L, 0L, m, k, -1L, 0L, 0L)
      val cost = FiStandardPricing.mostCost(terms, paid, rnd.nextInt(5000).toLong, m - h)
      if (cost > 0L) {
        val e = h + (rnd.nextDouble() * (m - h)).toLong
        val least2 = if (e < first + g) 0L else math.min(n.toLong, (e - first - g) / p + 1L)
        val ahead = if (e < first - p) 0L else math.min(n.toLong, (e - first + p) / p + 1L)
        val lo = least2.max(paid); val hi = ahead.max(lo)
        val k = lo + (if (hi > lo) rnd.nextInt((hi - lo + 1).toInt) else 0)
        val got = BigInt(c) * (k - paid) + r + (if (e >= prot) FiStandardPricing.accrued(terms, st(k), e) else FiStandardPricing.interest(terms, st(k), e))
        // got >= cost + (owed - cost) * (e - h) / (m - h)
        val spare = (got - cost) * (m - h) - (FiStandardPricing.owed(terms, paid) - cost) * (e - h)
        withClue(s"$terms h $h paid $paid cost $cost e $e k $k: ")(spare should be >= BigInt(0))
        if (spare < worst) worst = spare
      }
    }
  }
}
