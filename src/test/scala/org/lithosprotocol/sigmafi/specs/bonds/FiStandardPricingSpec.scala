package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.app.Protocol
import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.ergoplatform.appkit._
import org.scalatest.propspec.AnyPropSpec
import sigma.Colls
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

/**
 * Pricing and early repayment, one rule per test, in both markets: the accrued interest and the call protection of a
 * repayment, the claim wait and its window, the cure's first block, the size bounds, the order's rules on the first
 * offset and the protection, the priced order and its yield expression, the lend offer's price limits and token fee, and
 * the ask priced at clean + accrued + uncollected.
 *
 * Each refusal has a twin one block, one basis point or one raw unit away that is accepted, and, where the rule is one
 * clause, the contract compiled without that clause accepts what was refused. Amounts are in the bond's repayment asset:
 * nanoERG for the ERG bond, raw SigUSD for the SigUSD bond.
 */
class FiStandardPricingSpec extends AnyPropSpec with FiStandardMarketSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardPricing._

  private val kinds = Seq[Kind](TokenBond, ErgBond)

  private def both(title: String)(body: W => Unit): Unit =
    for (kind <- kinds) property(s"$title ($kind)")(withCtx(ctx => body(world(ctx, kind))))

  private def at(w: W, paid: Long = 0L, last: Long = -1L, deadline: Long = 0L): InputUTXO =
    fiIn(w, fiBox(w, paid = paid, last = last, deadline = deadline))

  /** `b` at the bond script compiled with `edits`, pinning the real pot. */
  private def bondWithout(w: W, b: InputUTXO, edits: (String, String)*): InputUTXO =
    fiIn(w, b.toUTXO.setContract(FiStandardSpecBase.bondVariant(w.ctx, repaymentBytes(w), fi(w.ctx).couponVault, edits: _*))
      .setCreationHeight(b.input.getCreationHeight))

  private def with15(w: W, protection: Long): W = w.copy(terms = w.terms.take(15) :+ protection)

  // ═══ THE CLAIM WAIT ═══════════════════════════════════════════════════════

  both("claim wait: a pot stamped 15 blocks back pays nothing, 16 blocks back it pays") { w =>
    val stamp = w.due(0) - 10
    def claim(h: Int, c: Contract = null): Tx =
      potClaimTx(w, potIn(w, potBox(w, contract = c), stamp), Seq(at(w, paid = 1L)), h, home = unit(w.ctx, w.start))
    Seq(stamp, stamp + 15).foreach(h => no(lender(w.ctx), claim(h)))
    ok(lender(w.ctx), claim(stamp + 16))
    ok(lender(w.ctx), claim(stamp + 15, FiStandardSpecBase.potVariant(w.ctx, "SELF.creationInfo._1 < HEIGHT - 15 &&" -> "true &&")))
  }

  both("claim window: between two Pays at the last height allowed a claim is open for the period less 15 blocks and the quiet zone") { w =>
    val stamp = w.due(0) + grace - 1
    def claim(h: Int): Tx = potClaimTx(w, potIn(w, potBox(w), stamp), Seq(at(w, paid = 1L)), h, home = unit(w.ctx, w.start))
    val first = stamp + 16
    val last = first + claimWindow(w.terms).toInt - 1
    Seq(first, last).foreach(h => withClue(h - stamp)(ok(lender(w.ctx), claim(h))))
    Seq(first - 1, last + 1).foreach(h => withClue(h - stamp)(no(lender(w.ctx), claim(h))))
    claimWindow(w.terms) shouldBe 105L
  }

  // ═══ REPAYMENT ════════════════════════════════════════════════════════════

  both("accrued interest: a repayment owes the running coupon's part, rounded up, to one raw unit") { w =>
    // Coupon 20 raw SigUSD, or 0.1 ERG, over 240 blocks: (coupons paid, height, blocks accrued).
    val s = w.start
    Seq((0L, s, 0L), (0L, s + 1, 1L), (0L, s + 100, 100L), (0L, s + 101, 101L), (0L, w.due(0), 240L), (0L, w.due(0) + 29, 269L),
      (1L, w.due(0) - 1, 0L), (1L, w.due(0), 0L), (1L, w.due(0) + 7, 7L), (1L, w.due(1) + 29, 269L), (2L, w.due(2) + 29, 240L),
      (3L, w.due(2) + 100, 0L)).foreach { case (paid, h, blocks) =>
      withClue(s"$paid paid, S+${h - s}: ") {
        val b = at(w, paid = paid)
        val owes = w.repayment + (w.coupon * blocks + 239L) / 240L
        owedAt(b, h) shouldBe owes
        def pay(amount: Long): Tx = fiRepayTx(w, b, h, settle = onTop(paying(w, b, amount), standingPot(w, b).toSeq))
        ok(borrower(w.ctx), pay(owes))
        no(borrower(w.ctx), pay(owes - 1L))
      }
    }
    val free = bondWithout(w, at(w), "(borrower(0).toBigInt + interest).toLong" -> "borrower(0)")
    ok(borrower(w.ctx), fiRepayTx(w, free, s + 100, settle = paying(w, free, w.repayment)))
  }

  both("call protection: no repayment before start + R6(15); at it the usual one") { base =>
    val w = with15(base, 300L)
    val b = at(w, paid = 1L)
    val end = w.start + 300
    ok(borrower(w.ctx), fiRepayTx(w, b, end))
    // Refused a block earlier whatever is paid: the accrued interest, or every coupon still to come.
    val pot = standingPot(w, b).toSeq
    Seq(w.repayment + accrued(r6(b), r9(b), end - 1L), w.repayment + 2L * w.coupon).foreach { amount =>
      no(borrower(w.ctx), fiRepayTx(w, b, end - 1, settle = onTop(paying(w, b, amount), pot)))
    }
    val open = bondWithout(w, b, "(!early || deadline > 0L) &&" -> "true &&")
    ok(borrower(w.ctx), fiRepayTx(w, open, end - 1))
    // Absent and 0 are no protection.
    Seq(base, with15(base, 0L)).foreach(x => ok(borrower(w.ctx), fiRepayTx(x, at(x), x.start + 1)))
  }

  both("call protection, breach open: the bond can be repaid at R and every unpaid coupon, not a raw unit less") { base =>
    val w = with15(base, 1000L)
    val h = w.due(0) + 5
    val b = at(w, paid = 1L, last = 0L, deadline = h + 50L)
    val pot = standingPot(w, b).toSeq
    def pay(amount: Long): Tx = fiRepayTx(w, b, h, settle = onTop(paying(w, b, amount), pot))
    ok(borrower(w.ctx), pay(w.repayment + 2L * w.coupon))
    no(borrower(w.ctx), pay(w.repayment + 2L * w.coupon - 1L))
    // Without a breach the same payment is refused; without the protection the accrued interest is enough.
    val calm = at(w, paid = 1L)
    no(borrower(w.ctx), fiRepayTx(w, calm, h, settle = onTop(paying(w, calm, w.repayment + 2L * w.coupon), pot)))
    val free = at(base, paid = 1L, last = 0L, deadline = h + 50L)
    ok(borrower(w.ctx), fiRepayTx(base, free, h))
    owedAt(free, h) should be < w.repayment + 2L * w.coupon
  }

  // ═══ CURE AND TOP-UP ══════════════════════════════════════════════════════

  both("cure: refused in the block that recorded the breach, signed in the next") { w =>
    val h = w.due(0) + 5
    val breached = spendOutput(ok(executor(w.ctx), recordTx(w, at(w, paid = 1L), h, 0L)), 0)
    no(borrower(w.ctx), cureTx(w, breached, h))
    ok(borrower(w.ctx), cureTx(w, breached, h + 1))
    ok(borrower(w.ctx), cureTx(w, bondWithout(w, breached, "height > deadline - borrower(13)" -> "deadline > 0L"), h))
  }

  /**
   * `w` with collateral tokens and a payload that make its bond, just filled, exactly `size` bytes without its transaction
   * id and index. A payload value takes 1 to 10 bytes; R6(15) stays 0.
   */
  private def sized(w: W, size: Int): W = {
    def value(bytes: Int): Long = if (bytes == 1) 0L else 1L << (7 * (bytes - 1) - 1)
    def make(tokens: Int, extra: Int): W = {
      val widths = (0 until 48).map(i => 1 + math.min(9, math.max(0, extra - 9 * i)))
      val more = (0 until tokens).map(i => Token(org.ergoplatform.sdk.ErgoId.create("%064x".format(7000 + i)), 1L))
      w.copy(terms = (w.terms.take(15) :+ 0L) ++ widths.map(value), collateral = w.collateral ++ more)
    }
    def bytes(x: W): Int = bareBytes(w.ctx, fiBox(x))
    val tokens = Iterator.from(0).takeWhile(n => bytes(make(n, 0)) <= size).toSeq.last
    val out = make(tokens, size - bytes(make(tokens, 0)))
    bytes(out) shouldBe size
    out
  }

  both("top-up size: a Cure or a Recollateralize may leave the bond at 4053 bytes without its reference, not at 4054") { base =>
    val h = base.due(0) + 5
    Seq(MaxTopUpBytes -> true, (MaxTopUpBytes + 1) -> false).foreach { case (size, signs) =>
      withClue(s"$size bytes: ") {
        // Both move R9 between the fill and the top-up, so the size is set on the box each one leaves.
        def fitted(state: W => InputUTXO, next: (W, InputUTXO) => UTXO): (W, InputUTXO) = {
          def left(x: W): Int = bareBytes(x.ctx, next(x, state(x)))
          val near = sized(base, size - 20)
          val x = sized(base, size - 20 + size - left(near))
          left(x) shouldBe size
          (x, state(x))
        }
        val (r, rb) = fitted(x => at(x), (x, b) => regrown(x, b, h))
        val (c, cb) = fitted(x => at(x, last = 0L, deadline = h + cureBlocks - 1L), (x, b) => cured(x, b, h))
        val txs = Seq("recollateralize" -> (recollatTx(r, _: InputUTXO, h)) -> rb, "cure" -> (cureTx(c, _: InputUTXO, h)) -> cb)
        txs.foreach { case ((name, tx), b) => withClue(s"$name: ") {
          if (signs) ok(borrower(base.ctx), tx(b))
          else {
            no(borrower(base.ctx), tx(b))
            ok(borrower(base.ctx), tx(bondWithout(base, b, " && next.bytesWithoutRef.size <= 4053 &&" -> " &&")))
          }
        } }
      }
    }
  }

  // ═══ THE TWO ORDERS ═══════════════════════════════════════════════════════

  private def policies(pricing: Contract, guard: Contract): ErgoValue[_] =
    ErgoValue.of(Colls.fromArray(Array(pricing.hashedValueBytes, if (guard == null) Array.emptyByteArray else guard.hashedValueBytes)
      .map(Colls.fromArray(_)))(sigma.collRType(sigma.ByteType)), ErgoType.collType(org.ergoplatform.appkit.scalaapi.scalaByteType))

  /**
   * A fill of the priced order of `w`, whose terms hold the borrower's least principal, lending `amount` (default that
   * least). `ran` is what the filler puts in var 2 in place of `pricing`.
   */
  private def pricedFill(w: W, amount: Long = -1L, payload: Seq[Long] = anyPrice, pricing: Contract = null, ran: Contract = null,
                         unguarded: Boolean = false, script: Contract = null): FiFill = {
    val ctx = w.ctx
    val lent = if (amount < 0L) priceOf(w) else amount
    val expr = if (pricing == null) fiMarket(w).yieldOrder else pricing
    val base = fillOf(w, unguarded = unguarded)
    val box = base.order.setRegs(base.order.registers.take(4): _*)
      .setContract(if (script != null) script else fiMarket(w).pricedOrder)
      .withRegNum(8, policies(expr, base.guard)).withRegNum(9, longsValue(payload: _*))
    val raw = inputAt(box, ctx, 0)
    val in = (if (base.guard != null) raw.withCtxVar(1.toByte, liqVar(base.guard)) else raw)
      .withCtxVar(2.toByte, liqVar(if (ran == null) expr else ran))
    val terms = if (w.erg) w.terms.updated(1, lent) else w.terms
    val tokens = if (w.erg) Seq.empty else Seq(Token(SigUSD, lent))
    base.copy(order = box, orderIn = in, guard = null, fund = wallet(ctx, lender(ctx), 1, created(w), tokens, terms(1) + batchingFee + slack),
      unit = base.unit.setTokens(Token(in.id, 1L)),
      bond = base.bond.setTokens(Token(in.id, 2L) +: w.collateral: _*).withRegNum(4, bytesValue(in.id.getBytes))
        .withRegNum(6, longsValue(terms: _*)).withRegNum(7, Protocol.tokensValue(tokens)),
      principal = base.principal.setValue(terms(1) + w.terms(5)).setTokens(tokens: _*).withRegNum(4, bytesValue(in.id.getBytes)))
  }

  /** A fill of `w` from the plain order, and one from the priced order, each compiled with `edits`. */
  private def fills(w: W, edits: (String, String)*): Seq[(String, Tx)] = {
    val (plain, priced) = if (edits.isEmpty) (null, null) else (
      FiStandardMarketSpecBase.orderFor(w.ctx, w.bond, repaymentBytes(w), edits: _*),
      FiStandardMarketSpecBase.pricedOrderFor(w.ctx, w.bond, repaymentBytes(w), edits: _*))
    Seq("order" -> fiFillTx(fillOf(w, orderScript = plain)), "priced order" -> fiFillTx(pricedFill(w, script = priced)))
  }
  private def filled(w: W, edits: (String, String)*): Unit =
    fills(w, edits: _*).foreach { case (n, t) => withClue(s"$n: ")(ok(lender(w.ctx), t)) }
  private def refused(w: W): Unit = fills(w).foreach { case (n, t) => withClue(s"$n: ")(no(lender(w.ctx), t)) }

  both("orders, first offset: at most the period") { w =>
    filled(withTerm(w, 9, period.toLong))
    val longer = withTerm(w, 9, period + 1L)
    refused(longer)
    filled(longer, "firstOffset <= period &&" -> "true &&")
  }

  both("orders, call protection: 0, or ending 720 or more blocks before maturity; never negative") { w =>
    Seq(0L, 1L, 1280L).foreach(p => filled(with15(w, p)))
    Seq(-1L, 1281L, Long.MaxValue).foreach(p => refused(with15(w, p)))
    filled(with15(w, 1281L), "protection <= maturity - start - 720L" -> "true")
    filled(with15(w, -1L), "protection >= 0L && (protection == 0L || " -> "(protection <= 0L || ")
  }

  both("orders, size: a bond of 4040 bytes without its reference is filled, one of 4041 is not") { w =>
    filled(sized(w, MaxFillBytes))
    val widest = sized(w, MaxFillBytes)
    println(s"FIPRICE|size|${w.kind}|order of the widest bond=${fillOf(widest).orderIn.bytes.length}|" +
      s"priced order=${inputAt(pricedFill(widest).order, w.ctx, 0).bytes.length}|bond=${outBytes(ok(lender(w.ctx), fiFillTx(fillOf(widest))), 1)}")
    val large = sized(w, MaxFillBytes + 1)
    refused(large)
    filled(large, " && bond.bytesWithoutRef.size <= 4040 &&" -> " &&")
  }

  both("priced order: the least principal of a yield line fills, one raw unit less does not; the bond records what was lent") { w =>
    val h = fillHeight(w).toLong
    val expr = fiMarket(w).yieldOrder
    // Before the line, on it halfway from 1000% to 3000%, and after it: (payload, yield in bps). Under about 985% the line
    // would ask for more than the repayment, which no order takes.
    Seq(Seq(h + 10L, 100000L, h + 110L, 300000L) -> 100000L, Seq(h - 50L, 100000L, h + 50L, 300000L) -> 200000L,
      Seq(h - 110L, 100000L, h - 10L, 300000L) -> 300000L)
      .foreach { case (payload, bps) => withClue(s"$bps bps: ") {
        val least = leastPrincipal(w.terms, BigInt(bps) * 100, 100, w.maturity - h)
        least should be > priceOf(w)
        val s = ok(lender(w.ctx), fiFillTx(pricedFill(w, least, payload, expr)))
        val bond = spendOutput(s, 1)
        if (w.erg) r6(bond)(1) shouldBe least
        else bond.registers(3) shouldBe Protocol.tokensValue(Seq(Token(SigUSD, least)))
        no(lender(w.ctx), fiFillTx(pricedFill(w, least - 1L, payload, expr)))
        // The bond naming a principal the borrower did not get.
        val f = pricedFill(w, least, payload, expr)
        val short = if (w.erg) f.principal.subValue(1L) else f.principal.setTokens(Token(SigUSD, least - 1L))
        no(lender(w.ctx), fiFillTx(f, principal = short))
      } }
  }

  both("priced order: the borrower's own minimum holds under any expression, and both expressions are the ones R8 names") { w =>
    ok(lender(w.ctx), fiFillTx(pricedFill(w)))
    no(lender(w.ctx), fiFillTx(pricedFill(w, priceOf(w) - 1L)))
    no(lender(w.ctx), fiFillTx(pricedFill(w, pricing = neverTrue(w.ctx))))
    no(lender(w.ctx), fiFillTx(pricedFill(w, pricing = neverTrue(w.ctx), ran = alwaysTrue(w.ctx))))
    // The same on an order that takes any pricing expression, so that no other rule refuses first.
    val anyExpr = FiStandardMarketSpecBase.pricedOrderFor(w.ctx, w.bond, repaymentBytes(w), FiStandardContractSet.AnyPricing)
    ok(lender(w.ctx), fiFillTx(pricedFill(w, pricing = alwaysTrue(w.ctx), script = anyExpr)))
    no(lender(w.ctx), fiFillTx(pricedFill(w, priceOf(w) - 1L, pricing = alwaysTrue(w.ctx), script = anyExpr)))
    no(lender(w.ctx), fiFillTx(pricedFill(w, pricing = neverTrue(w.ctx), script = anyExpr)))
    no(lender(w.ctx), fiFillTx(pricedFill(w, pricing = neverTrue(w.ctx), ran = alwaysTrue(w.ctx), script = anyExpr)))
    // A covenant order without a guard is refused; without a covenant it needs none.
    no(lender(w.ctx), fiFillTx(pricedFill(w, unguarded = true)))
    ok(lender(w.ctx), fiFillTx(pricedFill(withTerm(w, 12, 0L), unguarded = true)))
  }

  // ═══ THE LEND OFFER ═══════════════════════════════════════════════════════

  private def buys(f: FiFill, t: OTerms, script: Contract = null): Tx = {
    val offer = fiOffer(f.w, t)
    offerFillTx(f, if (script == null) offer else offer.setContract(script), principal = f.principal)
  }
  private def offerWithout(w: W, edits: (String, String)*): Contract =
    FiStandardMarketSpecBase.offerFor(w.ctx, repaymentBytes(w), fiMarket(w).order, w.bond, edits: _*)

  both("offer, discount R5(9): the cost, fee included, is at most the repayment less the discount, to one basis point") { w =>
    val f = fillOf(w)
    val cost = BigInt(costOf(w, fiOffer(w), priceOf(w)))
    val most = (BigInt(10000) - (cost * 10000 + w.repayment - 1) / w.repayment).toLong
    most should be > 0L
    ok(executor(w.ctx), buys(f, OTerms(discount = most)))
    no(executor(w.ctx), buys(f, OTerms(discount = most + 1L)))
    ok(executor(w.ctx), buys(f, OTerms(discount = most + 1L),
      offerWithout(w, "borrower(0).toBigInt * (10000L.toBigInt - terms(9).toBigInt) &&" -> "cost.toBigInt * 10000L.toBigInt &&")))
    no(executor(w.ctx), buys(f, OTerms(discount = -1L)))
  }

  /** The unit of the bond `f` made, bought from a sale order `age` blocks after the fill; `state` replaces the bond shown. */
  private def resale(f: FiFill, t: OTerms, h: Int, state: InputUTXO => InputUTXO = identity, script: Contract = null): Tx = {
    val bond = spendOutput(ok(lender(f.ctx), fiFillTx(f)), 1)
    val offer = fiOffer(f.w, t)
    buyTx(f.w, f.orderIn.bytes, state(bond), if (script == null) offer else offer.setContract(script), unitPrice(f.w), h)
  }

  both("offer, protection R5(10): counts the call protection still to run, on a new bond and on an existing one") { base =>
    val w = with15(base, 500L)
    val f = fillOf(w)
    val me = executor(w.ctx)
    val blind = offerWithout(w, "(terms(10) == 0L || lender(1) + borrower.getOrElse(15, 0L) >= HEIGHT.toLong + terms(10))" -> "true")
    ok(me, buys(f, OTerms(protection = 500L)))
    no(me, buys(f, OTerms(protection = 501L)))
    ok(me, buys(f, OTerms(protection = 501L), blind))
    val h = f.height + 50
    ok(me, resale(f, OTerms(protection = 450L), h))
    no(me, resale(f, OTerms(protection = 451L), h))
    ok(me, resale(f, OTerms(protection = 451L), h, script = blind))
    // A bond without the term has none, and an offer asking for 0 takes it.
    no(me, buys(fillOf(base), OTerms(protection = 1L)))
    ok(me, buys(fillOf(base), OTerms(protection = 0L)))
  }

  both("offer, coupon paid ahead: the unit is bought from that coupon's due height on, not a block before") { w =>
    val f = fillOf(w)
    val h = w.due(0)
    def after(b: InputUTXO): InputUTXO = spendOutput(ok(borrower(w.ctx), payTx(w, b, h - 100)), 0)
    no(executor(w.ctx), resale(f, OTerms(), h - 1, after))
    ok(executor(w.ctx), resale(f, OTerms(), h, after))
    ok(executor(w.ctx), resale(f, OTerms(), h - 1, after, offerWithout(w, "HEIGHT.toLong >= firstDue + (lender(3) - 1L) * period &&" -> "true &&")))
  }

  both("offer, priced order: it fills one, and buys the unit of a bond one made; an order of any other script does neither") { w =>
    val me = executor(w.ctx)
    val f = pricedFill(w)
    ok(me, buys(f, OTerms()))
    ok(me, resale(f, OTerms(), f.height + 50))
    val third = pricedFill(w, script = FiStandardMarketSpecBase.pricedOrderFor(w.ctx, w.bond, repaymentBytes(w), "borrower.size > 64" -> "borrower.size > 63"))
    ok(lender(w.ctx), fiFillTx(third))
    no(me, buys(third, OTerms()))
    no(me, resale(third, OTerms(), f.height + 50))
  }

  both("offer, expired: a refund fee R5(3) of up to its nanoERG less 1000000 is kept; above that everything returns, and a negative one refuses") { w =>
    val ctx = w.ctx
    val expiry = ctx.getHeight + 50
    def refund(fee: Long, back: UTXO => Long): Tx = {
      val offer = fiOffer(w, OTerms(batcherFee = fee, expiry = expiry))
      val in = inputAt(offer, ctx, 1).withCtxVar(0.toByte, ErgoValue.of(0))
      txAt(ctx, expiry, Seq(in, wallet(ctx, executor(ctx), 9, created(w))), Seq(tagged(lenderTree(ctx), back(offer), in.id, offer.tokens)),
        executor(ctx).getAddress)
    }
    val most = fiOffer(w).value - 1000000L
    ok(executor(ctx), refund(most, _ => 1000000L))
    no(executor(ctx), refund(most + 1L, _ => 1000000L))
    no(executor(ctx), refund(most + 1L, _.value - 1L))
    ok(executor(ctx), refund(most + 1L, _.value))
    no(executor(ctx), refund(-1L, _.value + 1L))
  }

  property("offer, token fee: the batcher is paid at least 1 raw SigUSD out of the capital; a budget that rounds to 0 refuses the fill") {
    withCtx { ctx =>
      val w = world(ctx, TokenBond)
      val f = fillOf(w)
      // 600 raw SigUSD out of 1000: a budget of 2 pays 1, a budget of 1 pays 0.
      Seq(2L -> 1L, 1L -> 0L).foreach { case (budget, fee) => tokenFee(offerTerms(ctx, TokenBond, OTerms(rewardBudget = budget)), 600L) shouldBe fee }
      ok(executor(ctx), buys(f, OTerms(rewardBudget = 2L)))
      no(executor(ctx), buys(f, OTerms(rewardBudget = 1L)))
      ok(executor(ctx), buys(f, OTerms(rewardBudget = 1L), offerWithout(w, "else batcherFee >= 1L)" -> "else batcherFee >= 0L)")))
      // One raw unit more than the fee does not leave the offer.
      val offer = fiOffer(w)
      val next = continuationOf(w, offer, inputAt(offer, ctx, 1).id, ergOutOf(w, offer, 600L, primary = true), 600L)
      ok(executor(ctx), offerFillTx(f, offer, next = next))
      no(executor(ctx), offerFillTx(f, offer, next = next.setTokens(Token(SigUSD, 398L))))
    }
  }

  property("offer, minimum fill R5(13): measured on the price and the token fee together") {
    withCtx { ctx =>
      val w = world(ctx, TokenBond)
      val f = fillOf(w)
      // 600 lent + 1 for the batcher is 60.1% of 1000 raw SigUSD.
      ok(executor(ctx), buys(f, OTerms(minFillBps = 6010L)))
      no(executor(ctx), buys(f, OTerms(minFillBps = 6011L)))
      no(executor(ctx), buys(f, OTerms(minFillBps = 6010L),
        offerWithout(w, "cost.toBigInt * 10000L.toBigInt >= original.toBigInt" -> "price.toBigInt * 10000L.toBigInt >= original.toBigInt")))
    }
  }

  property("offer, before posting: the checks on a token offer's R5 name a fee of 0, an unmeetable minimum fill and a nanoERG budget too small") {
    withCtx { ctx =>
      val w = world(ctx, TokenBond)
      def r5(t: OTerms): Seq[Long] = offerTerms(ctx, TokenBond, t)
      val ergOut = ergOutOf(w, fiOffer(w), 600L, primary = true)
      val good = r5(OTerms(minFillBps = 6010L)).updated(12, budgetFor(ergOut, 600L, tokenCapital))
      leastFill(good) shouldBe Some(600L)
      tokenOfferProblems(good, ergOut, fiOffer(w).value) shouldBe empty
      tokenOfferProblems(good.updated(14, 1L), ergOut, fiOffer(w).value).mkString should include("batcher fee is 0")
      tokenOfferProblems(good.updated(12, good(12) - 1L), ergOut, fiOffer(w).value).mkString should include("nanoERG budget")
      leastFill(good.updated(13, 10001L)) shouldBe None
      tokenOfferProblems(good.updated(13, 10001L), ergOut, fiOffer(w).value).mkString should include("minimum fill")
      // A capital of price + fee, with the budget worked out from them, pays exactly that fee.
      Seq((600L, 1L), (4L, 1L), (123456L, 77L)).foreach { case (price, fee) =>
        val exact = good.updated(11, price + fee).updated(14, rewardFor(price, fee))
        tokenFee(exact, price) shouldBe fee
      }
    }
  }

  // ═══ THE PRICED ASK ═══════════════════════════════════════════════════════

  private val clean: W => Long = w => if (w.erg) 3500000000L else 650L

  private def askWithout(w: W, edits: (String, String)*): Contract =
    FiStandardSpecBase.variant(w.ctx, s"accrued ask|${w.erg}", FiStandardSpecBase.edited(ScriptGenerator.mkScript(FiStandardMarketSpecBase.AccruedAskPath), edits),
      "CONST_REPAYMENT_TOKEN" -> Colls.fromArray(repaymentBytes(w)), "CONST_BOND_HASH" -> Colls.fromArray(w.bond.hashedPropBytes),
      "CONST_COUPON_VAULT_HASH" -> Colls.fromArray(fi(w.ctx).couponVault.hashedPropBytes))

  /** `other`'s ask for one unit at the clean price, stamped `listed`, bought by a stranger for `price` with `data` shown. */
  private def askTx(w: W, h: Int, price: Long, data: Seq[InputUTXO], listed: Int = -1, pricing: Contract = null, maturity: Long = -1L): Tx = {
    val ctx = w.ctx
    val expr = if (pricing == null) fiMarket(w).accruedAsk else pricing
    val box = UTXO(marketOf(ctx, w.kind).pricedAsk, minBox, Seq(Token(bondAsset, 1L)), Seq(bytesValue(hashOf(otherTree(ctx))),
      longsValue(clean(w), 1L, 1L, w.maturity + 1000L, if (maturity < 0L) w.maturity else maturity), bytesValue(expr.hashedValueBytes),
      bytesValue(Array.emptyByteArray)), Some(if (listed < 0) w.start else listed))
    val in = inputAt(box, ctx, 2).withCtxVar(0.toByte, ErgoValue.of(0)).withCtxVar(2.toByte, liqVar(expr))
    val me = executor(ctx)
    txAt(ctx, h, Seq(in, wallet(ctx, me, 7, w.start, if (w.erg) Seq.empty else Seq(Token(SigUSD, 100000L)), 100L * Parameters.OneErg)),
      Seq(payoutBox(w, in.id, price), UTXO(contractOf(me), minBox, box.tokens)), me.getAddress, data)
  }

  both("priced ask: clean + accrued + uncollected coupons, to one raw unit; the accrued part is what the bond asks at that height") { w =>
    val stamp = w.due(0) - 10
    def pot(claimed: Long, coupons: Long): InputUTXO = potIn(w, potBox(w, claimed = claimed, coupons = coupons * w.coupon), stamp)
    val h = w.due(0) + 50
    Seq(("no coupon paid", w.start + 100, at(w), Nil, 0L), ("one in the pot", h, at(w, paid = 1L), Seq(pot(0L, 1L)), 1L),
      ("collected", h, at(w, paid = 1L), Seq(pot(1L, 0L)), 0L), ("three paid, two of them in the pot", w.due(2) + 50, at(w, paid = 3L), Seq(pot(1L, 2L)), 2L))
      .foreach { case (name, height, bond, pots, waiting) => withClue(s"$name: ") {
        val price = clean(w) + (owedAt(bond, height) - w.repayment) + waiting * w.coupon
        ok(executor(w.ctx), askTx(w, height, price, bond +: pots))
        no(executor(w.ctx), askTx(w, height, price - 1L, bond +: pots))
        // In any order, and beside another bond and its pot.
        val others = Seq(inputAt(fiBox(w, paid = 1L, tokens = Token(otherBondAsset, 2L) +: w.collateral, nft = otherBondAsset), w.ctx, 15),
          potIn(w, potBox(w, nft = otherBondAsset, asset = otherBondAsset), stamp, index = 16))
        ok(executor(w.ctx), askTx(w, height, price, others ++ pots :+ bond))
      } }
  }

  both("priced ask: refused at any price with a breach open, a coupon missed, the pot left out, or another maturity") { w =>
    val h = w.due(0) + 20
    val pot = potIn(w, potBox(w), w.due(0) - 10)
    val high = clean(w) * 2L
    val me = executor(w.ctx)
    ok(me, askTx(w, h, high, Seq(at(w, paid = 1L), pot)))
    no(me, askTx(w, h, high, Seq(at(w, paid = 1L, last = 0L, deadline = h + 50L), pot)))
    ok(me, askTx(w, h, high, Seq(at(w, paid = 1L, last = 0L, deadline = h + 50L), pot), pricing = askWithout(w, "lender(5) == 0L &&" -> "true &&")))
    no(me, askTx(w, h, high, Seq(at(w, paid = 1L))))
    no(me, askTx(w, h, high, Seq(pot)))
    no(me, askTx(w, h, high, Seq(at(w, paid = 1L), pot), maturity = w.maturity + 1L))
    // Coupon 0 unpaid: sold to the last block before its miss.
    ok(me, askTx(w, w.due(0) + grace - 1, high, Seq(at(w))))
    no(me, askTx(w, w.due(0) + grace, high, Seq(at(w))))
  }

  both("priced ask: with a coupon in the pot the listing must be older than the pot shown; with none its age does not matter") { w =>
    val stamp = w.due(0) - 10
    val h = w.due(0) + 50
    val bond = at(w, paid = 1L)
    val full = Seq(bond, potIn(w, potBox(w), stamp))
    val empty = Seq(bond, potIn(w, potBox(w, claimed = 1L, coupons = 0L), stamp))
    val me = executor(w.ctx)
    ok(me, askTx(w, h, clean(w) * 2L, full, listed = stamp - 1))
    no(me, askTx(w, h, clean(w) * 2L, full, listed = stamp))
    ok(me, askTx(w, h, clean(w) * 2L, full, listed = stamp, pricing = askWithout(w,
      "(uncollected == 0L.toBigInt || pots.forall { (b: Box) => SELF.creationInfo._1 < b.creationInfo._1 }) &&" -> "true &&")))
    ok(me, askTx(w, h, clean(w) * 2L, empty, listed = stamp + 20))
  }

  // ═══ SIZES ════════════════════════════════════════════════════════════════

  property("sizes: each new contract, and the widest offer, compiled in both markets") {
    withCtx { ctx =>
      kinds.foreach { kind =>
        val w = world(ctx, kind)
        val m = fiMarket(w)
        println(s"FIPRICE|size|$kind|priced order=${m.pricedOrder.propBytes.length}|ask expression=${m.accruedAsk.valueBytes.length}|" +
          s"yield expression=${m.yieldOrder.valueBytes.length}|order=${m.order.propBytes.length}|offer=${m.offer.propBytes.length}|bond=${w.bond.propBytes.length}")
        // Twenty curve points and every value at its longest.
        val wide = fiOffer(w).withRegNum(5, longsValue(Seq.fill(if (w.erg) 51 else 55)(Long.MaxValue): _*))
          .withRegNum(6, bytesValue(Array.fill(64)(1.toByte))).withRegNum(7, longsValue(Seq.fill(5)(Long.MaxValue): _*))
          .setValue(Long.MaxValue / 2L)
        val box = if (w.erg) wide else wide.setTokens(Token(SigUSD, Long.MaxValue))
        val size = inputAt(box.setCreationHeight(2000000), ctx, 1).bytes.length
        println(s"FIPRICE|size|$kind|widest offer box=$size")
        size should be <= MaxBox
      }
    }
  }
}
