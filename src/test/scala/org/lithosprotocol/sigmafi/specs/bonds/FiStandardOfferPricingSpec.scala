package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.app.Protocol
import org.ergoplatform.appkit._
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

import scala.util.Random

/**
 * What the lend offer pays and what it refuses: the yield line and the cap on a new loan and on an existing unit, the
 * batcher's fee, the minimum fill, the refund, and the checks to make before a token offer is posted. Prices are in the loan's
 * asset, nanoERG on the ERG market and raw SigUSD on the SigUSD market.
 */
class FiStandardOfferPricingSpec extends AnyPropSpec with FiStandardPricingSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardContractSet.{FeeMayBeZero, MinimumOnPrice, NoCap}
  import FiStandardFormulas._

  /** The batcher's fee: 100000000 nanoERG, or the 1 raw SigUSD a token offer pays by default on any price from 500 to 999. */
  private def fee(w: W): Long = if (w.erg) OTerms().batcherFee else 1L

  /** The most an offer of `t` pays for `owedAll` with `blocks` left: by the yield line, and by the cap on cost. */
  private def most(w: W, t: OTerms, owedAll: BigInt, blocks: Long): Long = {
    val (rate, span) = required(t.yieldBps, t.curve, blocks)
    math.min((mostCost(owedAll, rate, span, blocks) - fee(w)).toLong, topOf(w))
  }

  private def owedNew(w: W): BigInt = owed(w.repayment, w.terms(7), w.terms(8), 0L)

  private def fill(w: W, p: Long, t: OTerms, contract: Contract = null, bounds: Bounds = null, order: Contract = null): Tx =
    lending(w, p)(x => offerFillTx(fillOf(x, orderScript = order), offerOf(x, t, contract, bounds)))

  /** `p` fills and `p` + 1 does not. */
  private def exact(w: W, p: Long, t: OTerms, clue: String, contract: Contract = null, bounds: Bounds = null): Unit = withClue(s"$clue ${w.kind} p=$p: ") {
    ok(executor(w.ctx), fill(w, p, t, contract, bounds))
    refusal(executor(w.ctx), fill(w, p + 1L, t, contract, bounds))
  }

  /** What a pot holds beyond one coupon in the tests that show it full, in the repayment asset. */
  private def extraOf(w: W): Long = if (w.erg) 10000000000L else 150L

  private def both(title: String)(body: W => Unit): Unit =
    for (kind <- kinds) property(s"$title ($kind)")(withCtx(ctx => body(world(ctx, kind))))

  // ═══ THE MOST AN OFFER PAYS ═══════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"a loan that costs the offer exactly the repayment, fee included, fills at the yield its coupons give and not at 1 bps more ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val d = w.maturity - fillHeight(w)
        val cost = w.repayment
        val y = ((owedNew(w) - cost) * Year / (BigInt(cost) * d)).toLong
        y should be > 0L
        ok(executor(ctx), fill(w, topOf(w), OTerms(yieldBps = y)))
        refusal(executor(ctx), fill(w, topOf(w), OTerms(yieldBps = y + 1L)))
      }
    }

    property(s"the yield line, flat and curved, with 1 and 3 coupons: the offer pays its most and not one raw unit of the loan's asset more ($kind)") {
      withCtx { ctx =>
        for (n <- Seq(1L, 3L)) {
          val w = withTerm(world(ctx, kind), 8, n)
          val d = w.maturity - fillHeight(w)
          Seq(OTerms(yieldBps = 300000L), OTerms(yieldBps = 5L, curve = Seq((200000L, d - 701L), (450001L, d + 298L))),
            OTerms(curve = Seq((300000L, d))), OTerms(yieldBps = 5L, curve = Seq((900000L, d - 901L), (100001L, d + 98L)))).foreach { t =>
            val p = most(w, t, owedNew(w), d)
            p should be < topOf(w)
            exact(w, p, t, s"n=$n $t")
          }
        }
      }
    }

    property(s"at 0 bps the principal and the fee may cost the repayment and not one raw unit more; without the cap one more fills ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        exact(w, topOf(w), OTerms(), "cap")
        ok(executor(ctx), fill(w, topOf(w) + 1L, OTerms(), contract = offerWith(w, NoCap)))
      }
    }

    property(s"a bond with no coupons is refused by the least coupon count; without that rule the yield line counts the repayment alone, to one raw unit ($kind)") {
      withCtx { ctx =>
        val w = withTerms(world(ctx, kind), 7 -> 0L, 8 -> 0L, 12 -> 0L)
        val d = w.maturity - fillHeight(w)
        val b = Bounds(0L, 0L, 100000L, grace.toLong, 1000L)
        val t = OTerms(yieldBps = 300000L)
        val p = most(w, t, w.repayment, d)
        refusal(executor(ctx), fill(w, p, t, bounds = b))
        exact(w, p, t, "n=0", contract = offerWith(w, "bounds(1) >= 1L &&" -> "true &&"), bounds = b)
      }
    }

    property(s"coupon, count, repayment and yield curve at their largest: accepted or refused exactly, and never an exception ($kind)") {
      withCtx { ctx =>
        val s = ctx.getHeight + 10L
        val base = maturingAt(world(ctx, kind), s + 788400L)
        // No covenant, grace, period and first offset 15: the most coupons the order allows.
        val many = withTerms(base, 8 -> 52558L, 9 -> 15L, 10 -> 15L, 11 -> 15L, 12 -> 0L)
        ok(lender(ctx), fiFillTx(fillOf(many)))
        no(lender(ctx), fiFillTx(fillOf(withTerm(many, 8, 52559L))))
        val max = Long.MaxValue
        val b = Bounds(1L, 1L, 1000000000L, 15L, 1000000000L)
        var accepted = 0
        for (c <- Seq(1L, max); n <- Seq(1L, 52558L); r <- Seq(many.repayment, max);
             (y, curve) <- Seq((0L, Seq.empty), (max, Seq.empty), (0L, Seq((0L, 1L), (max, max))), (0L, Seq((max, 1L), (0L, max))),
               (max, Seq((max, 1L), (max, max))))) {
          val w = withTerms(many, 7 -> c, 8 -> n, 0 -> r, 2 -> (if (many.erg) r else minBox))
          val t = OTerms(yieldBps = y, curve = curve, maxBlocks = max)
          val p = if (w.erg) 3000000000L else 600L
          val truth = {
            val (rate, span) = required(y, curve, 788400L)
            owedNew(w) * Year * span >= BigInt(p + fee(w)) * (Year * span + rate * 788400L)
          }
          val tx = fill(w, p, t, bounds = b)
          withClue(s"c=$c n=$n r=$r y=$y curve=$curve truth=$truth: ") {
            if (truth) { ok(executor(ctx), tx); accepted += 1 } else refusal(executor(ctx), tx)
          }
        }
        accepted shouldBe (if (many.erg) 14 else 32)
      }
    }
  }

  both("25 random schedules, yields and discounts: the offer pays the most the formula gives and not one raw unit more") { w0 =>
    val ctx = w0.ctx
    val rnd = new Random(20260822L)
    var tried = 0
    while (tried < 25) {
      val coupons = 1 + rnd.nextInt(6)
      val per = 60 + rnd.nextInt(400)
      val first = rnd.nextInt(per + 1)
      val life = first + (coupons - 1) * per + 31L + 800L + rnd.nextInt(3000)
      val scale = if (w0.erg) 1000000L else 1L
      val rep = 3000L * scale + rnd.nextInt(1000) * scale
      val c = (1L + rnd.nextInt(300)) * scale + (if (w0.erg) rnd.nextInt(1000) else 0)
      val disc = rnd.nextInt(300).toLong
      val base = withTerms(maturingAt(w0, w0.start + life), 0 -> rep, 2 -> (if (w0.erg) rep else minBox), 7 -> c, 8 -> coupons.toLong, 9 -> first.toLong, 10 -> per.toLong, 11 -> 30L, 12 -> 0L)
      val rate = rnd.nextInt(30000).toLong
      val most = FiStandardPricing.mostCost(base.terms, 0L, rate, life, disc)
      // R5(11) = 10000 raw SigUSD, budget 20: the fee is price / 500.
      def fee(p: Long): Long = if (w0.erg) 100000000L else p * 20L / 10000L
      val price = Iterator.iterate(most)(_ - 1L).find(p => p + fee(p) <= most).orElse(Some(0L)).map(p => if (w0.erg) most - 100000000L else p).get
      def tx(p: Long): Tx = {
        val x = if (w0.erg) withTerm(base, 1, p) else base
        val t = OTerms(yieldBps = rate, discount = disc)
        val o = if (w0.erg) fiOffer(x, t) else {
          val u = fiOffer(x, t)
          u.setTokens(Token(SigUSD, 10000L)).withRegNum(5, longsValue(offerTerms(ctx, TokenBond, t).updated(11, 10000L).updated(12, 900000000L).updated(14, 20L): _*))
        }
        val f0 = fillOf(x)
        if (w0.erg) offerFillTx(f0, o) else {
          val order = f0.order.withRegNum(5, Protocol.tokensValue(Seq(Token(SigUSD, p))))
          val in = inputAt(order, ctx, 0)
          val oin = offerIn(o, ctx, null, 3)
          val left = 10000L - p - fee(p)
          txAt(ctx, f0.height, Seq(in, oin) ++ gas(x), Seq(offerDelivery(f0.unit.setTokens(Token(in.id, 1L)), oin.id),
            f0.bond.setTokens(Token(in.id, 2L) +: x.collateral: _*).withRegNum(4, bytesValue(in.id.getBytes)).withRegNum(7, Protocol.tokensValue(Seq(Token(SigUSD, p)))),
            f0.principal.setTokens(Token(SigUSD, p)).withRegNum(4, bytesValue(in.id.getBytes)),
            offerSuccessor(o.setValue(o.value - ergOutOf(x, o, p, primary = true)), oin.id).setTokens(Token(SigUSD, left))), executor(ctx).getAddress)
        }
      }
      if (price > 0L) withClue(s"$coupons x $c per $per first $first life $life R $rep rate $rate disc $disc price $price: ") {
        ok(executor(ctx), tx(price))
        no(executor(ctx), tx(price + 1L))
        tried += 1
      }
    }
  }

  /** R 1 ERG, 10 coupons of 10 ERG, principal 50 ERG; or R 100, 10 coupons of 50, principal 400 raw SigUSD. 1.5 ERG of collateral. */
  private def overpaidWorld(ctx: BlockchainContext, kind: Kind): (W, Long) = {
    val base = world(ctx, kind, life = 3000L, collateralErg = 1500000000L, collateral = Seq.empty)
    if (kind == ErgBond) (withTerms(base, 0 -> 1000000000L, 2 -> 1000000000L, 7 -> 10000000000L, 8 -> 10L), 50000000000L)
    else (withTerms(base, 0 -> 100L, 7 -> 50L, 8 -> 10L), 400L)
  }

  /** The loan behind an order without its own cap: the real order makes no bond of a principal above the repayment. */
  private def overpaid(w: W, p: Long, edits: (String, String)*): (Tx, UTXO) = lending(w, p) { x =>
    val uncapped = orderWith(x, FiStandardContractSet.NoPrincipalCap)
    val policy = fiMarket(x).policy
    // On a token offer 3 raw SigUSD per 1000: a fee of 1 on 400.
    val t = if (x.erg) OTerms(yieldBps = 1000L) else OTerms(yieldBps = 1000L, rewardBudget = 3L)
    val offer = offerOf(x, t, contracts.offerBehind(x.ctx, x.erg, uncapped, edits: _*), policy = policy)
    (offerFillTx(fillOf(x, orderScript = uncapped), offer, policy = policy, data = Seq(oracle(x.ctx, 500000000L, fillHeight(x)))), offer)
  }

  for (kind <- kinds) {
    property(s"a principal above the repayment, covered by coupons that may never be paid, is refused by the offer's cap, and by the order's; without them the lender loses whether the borrower defaults or repays ($kind)") {
      withCtx { ctx =>
        val (w, p) = overpaidWorld(ctx, kind)
        val me = executor(ctx)
        val b = borrower(ctx)
        // Refused with the cap; at principal = R the same bond fills with it, so the policy is not what refuses.
        refusal(me, overpaid(w, p)._1)
        if (w.erg) ok(me, overpaid(w, topOf(w))._1)
        lending(w, p)(x => refusal(lender(ctx), fiFillTx(fillOf(x))))
        val (tx, offer) = overpaid(w, p, NoCap)
        val fill = ok(me, tx)

        val next = fill.getOutputsToSpend.get(3)
        val outErg = offer.value - next.getValue
        val outUsd = sigUsd(offer.tokens) - sigUsd(spendOutput(fill, 3).tokens)
        val l = Live(w, Array.emptyByteArray, spendOutput(fill, 1), None, spendOutput(fill, 0), fillHeight(w))
        // The borrower has the principal, the offer paid it with the fee, the reserve and the delivery box.
        if (w.erg) { outErg shouldBe p + 100000000L + batchingFee + minBox; outUsd shouldBe 0L }
        else { outUsd shouldBe p + 1L; outErg shouldBe batchingFee + 2L * minBox }

        // Exit 1: the borrower never pays; a stranger liquidates at coupon 0's miss and the lender burns the units.
        val miss = dueOf(w, 0) + grace
        refusal(me, liquidating(l, miss - 1))
        val (e1, u1) = cashIn(l, ok(me, liquidating(l, miss)), lender(ctx), l.unit, miss + 1)
        (e1, u1) shouldBe ((1500000000L, 0L))
        // Exit 2: the borrower repays R and one block of accrued interest in the block after the fill.
        val repaid = ok(b, repayAccrued(l, l.at + 1))
        repaid.getOutputsToSpend.get(1).getValue shouldBe 1500000000L
        val (e2, u2) = cashIn(l, repaid, lender(ctx), l.unit, l.at + 2)
        (e2, u2) shouldBe (if (w.erg) (1141666667L, 0L) else (minBox + batchingFee, 101L))
        // The lender's net, delivery box included.
        if (w.erg) {
          e1 + minBox - outErg shouldBe -48700000000L
          e2 + minBox - outErg shouldBe -49058333333L
        } else {
          (e1 + minBox - outErg, u1 - outUsd) shouldBe ((1399000000L, -401L))
          (e2 + minBox - outErg, u2 - outUsd) shouldBe ((0L, -300L))
        }
      }
    }
  }

  // ═══ AN EXISTING UNIT ═════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"an existing unit with 0, 1 and 3 coupons paid: the offer counts the unpaid ones only, whatever pot is shown, to one raw unit ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val foreign = potIn(w, potBox(w, nft = otherNft, asset = otherBondAsset), w.start, index = 15)
        val zero = born(w)
        for (l <- Seq(zero, paidUp(zero, 1L), paidUp(zero, 3L))) {
          // The last paid coupon must be due: an offer refuses a coupon paid ahead.
          val h = math.max(l.at, if (l.paid == 0L) 0 else dueOf(w, l.paid - 1L)) + 5
          val d = w.maturity - h
          def side(t: OTerms, p: Long, data: Seq[InputUTXO], clue: String): Unit = withClue(s"paid=${l.paid} $clue $t p=$p: ") {
            ok(me, offerBuys(l, offerOf(w, t), h, p, data))
            refusal(me, offerBuys(l, offerOf(w, t), h, p + 1L, data))
          }
          for (t <- Seq(OTerms(), OTerms(yieldBps = 400000L), OTerms(curve = Seq((300000L, d - 100L), (500001L, d + 233L))))) {
            val all = owed(w.repayment, w.coupon, 3L, l.paid)
            val p = most(w, t, all, d)
            side(t, p, l.pot.toSeq, "own pot")
            side(t, p, Seq.empty, "pot left out")
            side(t, p, Seq(foreign), "another bond's pot")
            side(t, p, l.pot.toSeq :+ foreign, "own pot and another bond's")
            if (l.paid > 0L) side(t, p, collect(l, h).pot.toSeq, "own pot, emptied")
          }
          most(w, OTerms(yieldBps = 400000L), owed(w.repayment, w.coupon, 3L, l.paid), d) should be < topOf(w)
        }
      }
    }

    property(s"a pot shown twice changes nothing for the offer; the priced ask refuses the pot or the bond shown twice ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val l = paidUp(born(w), 1L)
        val h = dueOf(w, 0) + 20
        val pot = l.pot.get
        for (pots <- Seq(Seq.empty, Seq(pot), Seq(pot, pot))) {
          ok(me, offerBuys(l, offerOf(w), h, topOf(w), pots))
          refusal(me, offerBuys(l, offerOf(w), h, topOf(w) + 1L, pots))
        }
        val price = priceAt(l, h)
        ok(me, buy(l, h, price))
        refusal(me, buy(l, h, price + 1000L, data = l.data :+ pot))
        refusal(me, buy(l, h, price + 1000L, data = l.bond +: l.data))
      }
    }

    property(s"a full pot: the offer pays the same with it shown, left out, emptied before the purchase or inside it; the ask listed before that pot charges for it once ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val (seller, me) = (other(ctx), executor(ctx))
        val l = payAt(born(w), dueOf(w, 0) - 100, more = extraOf(w))
        val h = dueOf(w, 0) + 5
        val pot = l.pot.get
        l.waiting shouldBe w.coupon + extraOf(w)
        def same(p: Long): Tx = offerBuys(l, offerOf(w), h, p, Seq(pot), sale = keySale(l, l.at), extraIns = Seq(pot), extraOuts = Seq(claimedPot(pot, 1L)))
        ok(seller, same(topOf(w))); refusal(seller, same(topOf(w) + 1L))
        for (data <- Seq(Seq(pot), Seq.empty[InputUTXO], collect(l, h).pot.toSeq)) {
          ok(me, offerBuys(l, offerOf(w), h, topOf(w), data))
          refusal(me, offerBuys(l, offerOf(w), h, topOf(w) + 1L, data))
        }
        // The ask counts the pot when it was listed before that pot, and refuses it when listed in the pot's block or later: a
        // seller who collected in this block has a unit stamped no lower than the pot it spent.
        val c = collect(l, h)
        def ask(stamp: Int): UTXO = askBox(l).setCreationHeight(stamp)
        ok(me, buy(l, h, priceAt(l, h), box = ask(l.at - 1)))
        Seq(l.at, h - 16, h).foreach(s => refusal(me, buy(l, h, priceAt(l, h), box = ask(s))))
        refusal(me, buy(c.copy(unit = l.unit), h, priceAt(c, h) - 1L))
        ok(me, buy(c, h, priceAt(c, h)))
        uncollected(w, c.pot.get) shouldBe 0L
      }
    }

    property(s"a loan smaller than the lender's minimum price is refused, however much its pot holds ($kind)") {
      withCtx { ctx =>
        val small = if (kind == ErgBond) 200000000L else 10L
        val w = withTerms(world(ctx, kind), 0 -> small, 2 -> (if (kind == ErgBond) small else minBox), 1 -> (if (kind == ErgBond) small else minBox))
        val l = payAt(lending(w, small)(born), dueOf(w, 0) - 100, more = extraOf(w))
        val h = dueOf(w, 0) + 5
        val least = if (w.erg) 5000000000L else 100L
        for (p <- Seq(least, l.waiting, topOf(w))) refusal(executor(ctx), offerBuys(l, offerOf(w, OTerms(minFill = least, rewardBudget = if (w.erg) OTerms().rewardBudget else 200L)), h, p, l.pot.toSeq))
      }
    }

    property(s"the offer buys from a priced ask with a coupon in the pot, and its owner then collects that coupon ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val l = paidUp(born(w), 1L)
        val h = dueOf(w, 0) + 60
        val price = priceAt(l, h)
        price shouldBe cleanOf(w) + w.coupon + (BigInt(w.coupon) * 60 + 239) / 240
        val sale = askBox(l)
        val bought = ok(me, offerBuys(l, offerOf(w), h, price, l.pot.toSeq, sale = sale))
        // One raw unit less to the seller, or the pot left out: the ask refuses.
        refusal(me, offerBuys(l, offerOf(w), h, price - 1L, l.pot.toSeq, sale = sale))
        refusal(me, offerBuys(l, offerOf(w), h, price, Seq.empty, sale = sale))
        val mine = l.copy(unit = spendOutput(bought, 1))
        mine.unit.contract shouldBe lenderTree(ctx)
        val s = ok(lender(ctx), potClaimTx(w, l.pot.get, Seq(l.bond), h + 1, home = mine.unit, extraIns = Seq(wallet(ctx, lender(ctx), 9, h))))
        uncollected(w, spendOutput(s, 0)) shouldBe 0L
        val (erg, usd) = atKey(s, lender(ctx))
        if (w.erg) erg shouldBe mine.unit.value + slack + w.coupon - Parameters.MinFee else usd shouldBe w.coupon
        // A claim beside the purchase, the unit's home being the ask: refused by the pot.
        val pot = l.pot.get
        def beside(from: UTXO, contract: Contract): Tx = offerBuys(l, offerOf(w, contract = contract), h, topOf(w), Seq(pot), sale = from,
          extraIns = Seq(pot), extraOuts = Seq(claimedPot(pot, 1L)))
        refusal(me, beside(sale, null))
        // The unit's home being the seller's own key box, the pot allows it: signs, the bond counting that coupon as paid; without the claim wait the offer's clause refuses it.
        val key = UTXO(otherTree(ctx), minBox, Seq(Token(l.asset, 1L)), Seq(bytesValue(hashOf(otherTree(ctx)))), Some(w.start))
        ok(other(ctx), beside(key, null))
      }
    }
  }

  for (kind <- kinds) {
    property(s"the offer buys from a priced ask under the real collateral policy, shown the bond, its pot and an oracle; without the oracle it refuses ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val l = paidUp(born(w), 1L)
        val h = dueOf(w, 0) + 60
        val policy = fiMarket(w).policy
        def buys(data: Seq[InputUTXO]): Tx = offerBuys(l, offerOf(w, policy = policy), h, priceAt(l, h), data, sale = askBox(l), policy = policy)
        ok(executor(ctx), buys(l.pot.toSeq :+ oracle(ctx, w.calm, h - 5)))
        refusal(executor(ctx), buys(l.pot.toSeq :+ oracle(ctx, w.slump, h - 5)))
        refusal(executor(ctx), buys(l.pot.toSeq))
      }
    }
  }

  for (kind <- kinds) {
    property(s"the offer refuses the unit of a bond with a missed coupon or a lapsed breach, and still buys inside the cure window ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val l = born(w)
        val miss = dueOf(w, 0) + grace
        ok(executor(ctx), offerBuys(l, offerOf(w), miss - 1, unitPrice(w), Seq.empty))
        refusal(executor(ctx), offerBuys(l, offerOf(w), miss, unitPrice(w), Seq.empty))
        val open = breach(paidUp(l, 1L), dueOf(w, 0), 0L)
        val lapse = r9(open.bond)(5).toInt
        ok(executor(ctx), offerBuys(open, offerOf(w), lapse - 1, unitPrice(w), open.pot.toSeq))
        refusal(executor(ctx), offerBuys(open, offerOf(w), lapse, unitPrice(w), open.pot.toSeq))
      }
    }
  }

  // ═══ THE FEE, THE MINIMUM FILL AND THE REFUND ═════════════════════════════

  for (kind <- kinds) {
    property(s"a borrower who runs the batcher, fills at the most the offer pays and repays in the same block loses nanoERG each round and gains no raw SigUSD ($kind)") {
      withCtx { ctx =>
        val base = world(ctx, kind)
        val b = borrower(ctx)
        val me = executor(ctx)
        // (nanoERG, raw SigUSD) the keys of borrower and batcher end with, above what they put in; miner fees are paid out of it.
        def round(w: W, offer: UTXO, p: Long): (Long, Long, UTXO) = lending(w, p) { x =>
          val f = fillOf(x)
          val s = ok(me, offerFillTx(f, offer))
          val l = Live(x, Array.emptyByteArray, spendOutput(s, 1), None, spendOutput(s, 0), fillHeight(x))
          val r = ok(b, repayAccrued(l, l.at))
          val (e1, u1) = atKey(s, me); val (e2, u2) = atKey(s, b); val (e3, u3) = atKey(r, b)
          (e1 + e2 + e3 - f.order.value - slack - (if (x.erg) 0L else slack), u1 + u2 + u3 - sigUsd(f.order.tokens) - sigUsd(borrowerFunds), spendOutput(s, 3).toUTXO)
        }
        // `budget` is R5(14), on a token offer raw SigUSD per 1000 of capital.
        def rounds(p: Long, budget: Long = OTerms().rewardBudget): Seq[(Long, Long)] = {
          val w1 = if (base.erg) base else withTerm(base, 0, 400L)
          val w2 = withTerm(w1, 4, w1.terms(4) + 1L)
          val offer = offerOf(base, OTerms(yieldBps = 1000L, rewardBudget = budget))
          refusal(me, lending(w1, p + 1L)(x => offerFillTx(fillOf(x), offer)))
          val (e1, u1, next) = round(w1, offer, p)
          val (e2, u2, _) = round(w2, next.copy(creationHeight = None), p)
          Seq((e1, u1), (e2, u2))
        }
        // R 400 raw SigUSD, 4% to the batcher: 385 + 15.
        val own = if (base.erg) rounds(topOf(base)) else rounds(385L, budget = 40L)
        own.foreach { case (e, u) => e should be < 0L; u should be <= 0L }
      }
    }
  }

  property("token offer: its batcher is paid 15 raw SigUSD on 385 lent, within the repayment of 400, and not a raw unit or a nanoERG more") {
    withCtx { ctx =>
      val base = withTerm(world(ctx, TokenBond), 0, 400L)
      val (b, me) = (borrower(ctx), executor(ctx))
      // 40 raw SigUSD of fees for 1000 of capital: 4%.
      val offer = offerOf(base, OTerms(yieldBps = 1000L, rewardBudget = 40L))
      // The batcher brings the nanoERG of the miner fee itself.
      def tx(p: Long): (Tx, FiFill) = lending(base, p) { w =>
        val f = fillOf(w)
        (offerFillTx(f, offer), f)
      }
      val (t, f) = tx(385L)
      val s = ok(me, t)
      val l = Live(f.w, Array.emptyByteArray, spendOutput(s, 1), None, spendOutput(s, 0), fillHeight(f.w))
      val r = ok(b, repayAccrued(l, l.at))
      val (e1, u1) = atKey(s, me); val (e2, u2) = atKey(s, b); val (e3, u3) = atKey(r, b)
      val gain = (e1 + e2 + e3 - f.order.value - 2L * slack, u1 + u2 + u3 - sigUsd(f.order.tokens) - sigUsd(borrowerFunds))
      gain shouldBe ((-2L * Parameters.MinFee, 0L))
      refusal(me, tx(386L)._1)
      // The batcher that is not the borrower: 15 raw SigUSD for 385 lent, and it brings the miner fee.
      val pay = atKey(s, me)
      (pay._1 - slack, pay._2) shouldBe ((-Parameters.MinFee, 15L))
      // One raw SigUSD more to the batcher, or a nanoERG out of the offer for it: refused.
      def take(erg: Long, usd: Long): Tx = lending(base, 385L) { w =>
        val g = fillOf(w)
        offerFillTx(g, offer, next = {
            val n = continuationOf(w, offer, offerIn(offer, ctx, null, 3).id, ergOutOf(w, offer, 385L, primary = true) + erg, 385L)
            n.setTokens(Token(SigUSD, sigUsd(n.tokens) - usd))
          })
      }
      ok(me, take(0L, 0L))
      refusal(me, take(1L, 0L))
      refusal(me, take(0L, 1L))
      // The discount R5(9) still works on top, for a lender who wants one.
      ok(me, lending(base, 377L)(w => offerFillTx(fillOf(w), offerOf(base, OTerms(yieldBps = 1000L, rewardBudget = 40L, discount = 200L)))))
      refusal(me, lending(base, 378L)(w => offerFillTx(fillOf(w), offerOf(base, OTerms(yieldBps = 1000L, rewardBudget = 40L, discount = 200L)))))
    }
  }

  property("token offer with a minimum fill of all or half its raw SigUSD: the price and the fee together meet it; a fee under 1 raw SigUSD is refused") {
    withCtx { ctx =>
      val base = withTerm(world(ctx, TokenBond), 0, 2000L)
      val me = executor(ctx)
      def tx(p: Long, bps: Long, c: Contract = null, budget: Long = 40L): Tx = lending(base, p)(w => offerFillTx(fillOf(w), offerOf(w, OTerms(minFillBps = bps, rewardBudget = budget), c)))
      // 1000 raw SigUSD, 40 of them for batchers: 962 and a fee of 38 is the whole capital.
      spendOutput(ok(me, tx(962L, 10000L)), 3).tokens shouldBe empty
      refusal(me, tx(961L, 10000L))
      // On the price alone, nothing fills at 100%, whatever the price.
      val onPrice = offerWith(base, MinimumOnPrice)
      (900L to 962L).foreach(p => refusal(me, tx(p, 10000L, onPrice)))
      ok(me, tx(962L, 9620L, onPrice))
      refusal(me, tx(962L, 9621L, onPrice))
      // Halves: 481 and a fee of 19, twice, the second out of the first one's continuation.
      def half(w0: W, p: Long, o: UTXO): Tx = lending(w0, p)(w => offerFillTx(fillOf(w), o))
      val whole = offerOf(base, OTerms(minFillBps = 5000L, rewardBudget = 40L))
      refusal(me, half(base, 480L, whole))
      val left = spendOutput(ok(me, half(base, 481L, whole)), 3).toUTXO.copy(creationHeight = None)
      sigUsd(left.tokens) shouldBe 500L
      val again = withTerm(base, 4, base.terms(4) + 1L)
      refusal(me, half(again, 480L, left))
      spendOutput(ok(me, half(again, 481L, left)), 3).tokens shouldBe empty
      // A budget can make 100% unreachable: with 90 raw SigUSD, 917 costs 999 and 918 costs 1000; with 100, 909 costs 999 and 910 costs 1001.
      ok(me, tx(918L, 10000L, budget = 90L))
      refusal(me, tx(909L, 10000L, budget = 100L))
      // 910 and 91 pass what is there; a continuation that keeps nothing is the most a filler could leave.
      refusal(me, lending(base, 910L) { w =>
        val o = offerOf(w, OTerms(minFillBps = 10000L, rewardBudget = 100L))
        offerFillTx(fillOf(w), o, next = offerSuccessor(o.setValue(o.value - minBox - batchingFee - w.terms(1)), offerIn(o, ctx, null, 3).id).setTokens(),
          extra = Seq(wallet(ctx, me, 25, w.start, Seq(Token(SigUSD, 1000L)))))
      })
      ok(me, tx(909L, 9900L, budget = 100L))
      // 4 raw SigUSD of fees for 1000: 250 pays its batcher 1, and 249 would pay 0.
      atKey(ok(me, tx(250L, 100L, budget = 4L)), me)._2 shouldBe 1L
      refusal(me, tx(249L, 100L, budget = 4L))
      atKey(ok(me, tx(249L, 100L, offerWith(base, FeeMayBeZero), budget = 4L)), me)._2 shouldBe 0L
    }
  }

  for (kind <- kinds) {
    property(s"an expired offer whose fee in nanoERG is 0, above its value, negative or at Long.MinValue: the lender gets all of it back or no refund signs, and can always cancel ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val expiry = ctx.getHeight + 50
        val value = 500000000L
        def refund(f: Long, back: Long): Tx = {
          val offer = offerOf(w, OTerms(expiry = expiry, batcherFee = f)).setValue(value)
          val in = inputAt(offer, ctx, 1).withCtxVar(0.toByte, ErgoValue.of(0))
          txAt(ctx, expiry, Seq(in, wallet(ctx, me, 9, created(w))), Seq(tagged(lenderTree(ctx), back, in.id, offer.tokens)), me.getAddress)
        }
        Seq(value, value + 1L, 10L * value, Long.MaxValue).foreach { f =>
          ok(me, refund(f, value))
          refusal(me, refund(f, value - 1L))
        }
        // A zero fee and a negative one.
        ok(me, refund(0L, value))
        refusal(me, refund(0L, value - 1L))
        refusal(me, refund(-1L, value + 1L))
        // Long.MinValue: the bound comes first, so nothing overflows.
        refusal(me, refund(Long.MinValue, value))
        // The owner cancels a box with a negative fee.
        val box = offerOf(w, OTerms(expiry = expiry, batcherFee = -1L)).setValue(value)
        ok(lender(ctx), cancelTx(ctx, inputAt(box, ctx, 1), lender(ctx), expiry))
      }
    }
  }

  both("the lender cancels an offer with R5, R6 or R7 malformed or missing; from expiry anyone returns one with R6 or R7 malformed, less the fee in nanoERG") { w =>
    val ctx = w.ctx
    val expiry = ctx.getHeight + 50
    val o = fiOffer(w, OTerms(expiry = expiry))
    val broken = Seq("whole" -> o, "R5" -> o.withRegNum(5, utf8("x")), "R5 empty" -> o.withRegNum(5, longsValue()), "R6" -> o.withRegNum(6, longsValue(1L)),
      "R7" -> o.withRegNum(7, utf8("x")), "only R4" -> o.setRegs(o.registers.take(1): _*))
    broken.foreach { case (n, u) => withClue(n)(ok(lender(ctx), cancelTx(ctx, inputAt(u, ctx, 1), lender(ctx), fillHeight(w)))) }
    (broken.filterNot(b => b._1.startsWith("R5") || b._1 == "only R4") :+ ("only R4, R5" -> o.setRegs(o.registers.take(2): _*))).foreach { case (n, u) =>
      val in = inputAt(u, ctx, 1).withCtxVar(0.toByte, ErgoValue.of(0))
      withClue(n)(ok(executor(ctx), txAt(ctx, expiry, Seq(in, wallet(ctx, executor(ctx), 9, created(w))),
        Seq(tagged(lenderTree(ctx), u.value - OTerms().batcherFee, in.id, u.tokens)), executor(ctx).getAddress)))
    }
  }

  // ═══ BEFORE A TOKEN OFFER IS POSTED ═══════════════════════════════════════
  property("before posting a token offer: a good one has no problem and fills at 600 raw SigUSD; each term the contract never fills at is named, and refused") {
    withCtx { ctx =>
      val w = world(ctx, TokenBond)
      val f = fillOf(w)
      val o = fiOffer(w)
      val ergOut = ergOutOf(w, o, 600L, primary = true)
      val good = offerTerms(ctx, TokenBond, OTerms(minFillBps = 6010L)).updated(12, FiStandardPricing.budgetFor(ergOut, 600L, tokenCapital))
      // The least value: 1000000 nanoERG and the refund fee stay behind after one fill.
      val least = ergOut + minBox + good(3)
      def problems(r5: Seq[Long], value: Long = least): Seq[String] = FiStandardPricing.tokenOfferProblems(r5, ergOut, value)
      def fills(r5: Seq[Long], value: Long = least): Tx = offerFillTx(f, o.setValue(value).withRegNum(5, longsValue(r5: _*)))
      problems(good) shouldBe empty
      ok(executor(ctx), fills(good))
      problems(good, least - 1L).mkString should include("nanoERG left after a fill")
      refusal(executor(ctx), fills(good, least - 1L))
      // A minimum of 99 bps, with budgets that would cover a fill that small.
      val small = good.updated(12, ergOut * 1000L).updated(14, 100L)
      problems(small.updated(13, 100L)) shouldBe empty
      ok(executor(ctx), fills(small.updated(13, 100L)))
      Seq("yield R5(0)" -> good.updated(0, -1L), "refund fee R5(3)" -> good.updated(3, 99999999L), "least price R5(7)" -> good.updated(7, 1001L),
        "discount R5(9)" -> good.updated(9, -1L), "discount R5(9)" -> good.updated(9, 10000L), "discount R5(9)" -> good.updated(9, 10001L),
        "nanoERG budget R5(12)" -> good.updated(12, 0L), "minimum fill R5(13)" -> small.updated(13, 99L), "minimum fill R5(13)" -> good.updated(13, 10001L),
        "reward budget R5(14)" -> good.updated(14, 0L)).foreach { case (named, r5) =>
        withClue(s"$named, $r5: ") {
          problems(r5).mkString("; ") should include(named)
          refusal(executor(ctx), fills(r5))
        }
      }
      problems(good.updated(11, 0L)).mkString should include("capital R5(11)")
      // The least price is within the capital, but its fee is not.
      problems(good.updated(7, 999L)) shouldBe empty
      problems(good.updated(7, 999L).updated(14, 3L)).mkString should include("least price R5(7)")
    }
  }
}
