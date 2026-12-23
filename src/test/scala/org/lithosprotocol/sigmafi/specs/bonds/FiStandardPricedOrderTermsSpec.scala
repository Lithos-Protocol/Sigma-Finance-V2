package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.ergoplatform.appkit._
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, Token, UTXO}

/**
 * The rules only the priced order has: the principal its yield line asks for, the pricing expression and the guard its R8
 * names, and what a filler may not change while both pass. `FiStandardPricedOrderSpec` runs the plain order's tests on it.
 */
class FiStandardPricedOrderTermsSpec extends AnyPropSpec with FiStandardPricingSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardContractSet.NoAhead
  import FiStandardFormulas._

  private def owedNew(w: W): BigInt = owed(w.repayment, w.terms(7), w.terms(8), 0L)
  /** A fill of the priced order of `w` lending `amount`, whose least principal is `floor`: by default 1, below every price tried. */
  private def priced(w: W, amount: Long, payload: Seq[Long], floor: Long = 1L, pricing: Contract = null, guard: Contract = null,
                     order: Contract = null, noGuard: Boolean = false, ran: Contract = null, noVar: Boolean = false): FiFill =
    lending(w, floor)(x => pricedFill(x, amount, payload, pricing, guard, order, noGuard, ran, noVar))
  /** A yield line of `y` bps at every height near `h`. */
  private def flat(y: Long, h: Long): Seq[Long] = Seq(h - 100L, y, h + 100L, y)

  /** (rate, span) of a two-point line at `h`, clamped at both ends. */
  private def line(p: Seq[Long], h: Long): (BigInt, BigInt) = {
    val at = math.max(p(0), math.min(p(2), h))
    val span = BigInt(p(2)) - p(0)
    (BigInt(p(1)) * span + (BigInt(p(3)) - p(1)) * (at - p(0)), span)
  }

  private def both(title: String)(body: W => Unit): Unit =
    for (kind <- kinds) property(s"$title ($kind)")(withCtx(ctx => body(world(ctx, kind))))
  /** The priced order of `w`, its yield line one any principal meets and its guard always true. */
  private def pricedBox(w: W): UTXO = {
    val o = fillOf(w).order
    o.setRegs(o.registers.take(4): _*).setContract(pricedOrderWith(w))
      .withRegNum(8, policiesValue(yieldLine(w).hashedValueBytes, alwaysTrue(w.ctx).hashedValueBytes)).withRegNum(9, longsValue(anyPrice: _*))
  }

  // ═══ THE YIELD LINE ═══════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"priced order: the least principal fills and one raw unit of the loan's asset less does not, before, on and after the yield line; malformed lines are refused ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = fillHeight(w).toLong
        val d = w.maturity - h
        val l = lender(ctx)
        Seq(Seq(h + 5L, 200000L, h + 777L, 500000L), Seq(h, 200001L, h + 777L, 500000L), Seq(h - 300L, 200000L, h + 477L, 500000L),
          Seq(h - 300L, 500000L, h + 477L, 0L), Seq(h - 777L, 200000L, h, 500003L), Seq(h - 800L, 200000L, h - 1L, 500000L), flat(110000L, h)).foreach { payload =>
          val (rate, span) = line(payload, h)
          val p = leastPrincipal(owedNew(w), rate, span, d).toLong
          withClue(s"$payload p=$p: ") {
            val s = ok(l, fiFillTx(priced(w, p, payload)))
            refusal(l, fiFillTx(priced(w, p - 1L, payload)))
            // The bond is the FI bond at the principal lent, everything else as ordered.
            val b = spendOutput(s, 1)
            b.contract shouldBe w.bond
            r6(b).updated(1, 0L) shouldBe w.terms.updated(1, 0L)
            if (w.erg) r6(b)(1) shouldBe p
            r9(b) shouldBe bornState(w)
            // More principal is allowed.
            ok(l, fiFillTx(priced(w, p + 1L, payload)))
          }
        }
        // At 0% the least principal is the whole of what is owed, above R: such an order never fills.
        leastPrincipal(owedNew(w), 0, 1, d) shouldBe owedNew(w)
        owedNew(w) should be > BigInt(w.repayment)
        refusal(l, fiFillTx(priced(w, owedNew(w).toLong, flat(0L, h))))
        // Malformed lines, at the repayment, which a line of 300000 bps fills at.
        val y = 300000L
        ok(l, fiFillTx(priced(w, w.repayment, Seq(h, y, h + 9L, y))))
        Seq(Seq(h, y), Seq(h, y, h + 1L, y, 0L), Seq(h - 8L, -1L, h + 1L, y), Seq(h, y, h + 9L, -1L), Seq(h, y, h, y), Seq(h + 9L, y, h, y))
          .foreach(bad => withClue(bad)(refusal(l, fiFillTx(priced(w, w.repayment, bad)))))
      }
    }

    property(s"priced order starting at its fill: the yield counts the whole duration; the least principal fills, one raw unit less does not ($kind)") {
      withCtx { ctx =>
        val w = onClose(world(ctx, kind), 2000L)
        val h = fillHeight(w).toLong
        val p = leastPrincipal(owedNew(w), 300000L, 1, 2000L).toLong
        ok(lender(ctx), fiFillTx(priced(w, p, flat(300000L, h))))
        refusal(lender(ctx), fiFillTx(priced(w, p - 1L, flat(300000L, h))))
      }
    }

    property(s"one yield, two sides: the most a lend offer pays and the least a priced order takes differ by the batcher's fee, to one raw unit ($kind)") {
      withCtx { ctx =>
        val me = executor(ctx)
        val rnd = new scala.util.Random(20261222L)
        var tried = 0
        while (tried < 12) {
          val base = world(ctx, kind)
          val unit = if (base.erg) 10000000L else 1L
          val w = withTerms(base, 0 -> (500L + rnd.nextInt(400)) * unit, 2 -> (if (base.erg) 400L * unit else minBox),
            7 -> ((1L + rnd.nextInt(40)) * unit + (if (base.erg) rnd.nextInt(999).toLong else 0L)), 8 -> (1L + rnd.nextInt(6)))
          val h = fillHeight(w).toLong
          val d = w.maturity - h
          val y = 200000L + rnd.nextInt(600000)
          val fee = if (w.erg) OTerms().batcherFee else 1L
          val all = owedNew(w)
          val top = (mostCost(all, y, 1, d) - fee).toLong
          val low = leastPrincipal(all, y, 1, d).toLong
          // A token batcher takes 1 raw SigUSD at the most the offer pays and one above it.
          val terms = OTerms(yieldBps = y, rewardBudget = if (w.erg) OTerms().rewardBudget else tokenCapital / top + 1L)
          if (top <= w.repayment - fee && low > 1L) {
            tried += 1
            withClue(s"$w y=$y top=$top low=$low: ") {
              def offered(p: Long): Tx = lending(w, p)(x => offerFillTx(fillOf(x), offerOf(x, terms)))
              ok(me, offered(top))
              refusal(me, offered(top + 1L))
              ok(lender(ctx), fiFillTx(priced(w, low, flat(y, h))))
              refusal(lender(ctx), fiFillTx(priced(w, low - 1L, flat(y, h))))
              // Before the fee the two meet: the same number, or the order one above.
              (low - (top + fee)) should (be >= 0L and be <= 1L)
              // At one yield an offer cannot fill the order: the fee is inside its test.
              def met: Tx = {
                val f = priced(w, low, flat(y, h))
                lending(w, low)(x => offerFillTx(f.copy(w = x), offerOf(x, terms), order = f.orderIn))
              }
              low should be > top
              refusal(me, met)
            }
          }
        }
      }
    }
  }

  property("the amount owed is written the same way in the lend offer and in the yield expression") {
    val line = "val owed = borrower(0).toBigInt + borrower(7).toBigInt * (borrower(8) - lender(3)).toBigInt"
    Seq(FiStandardMarketSpecBase.OfferPath, FiStandardMarketSpecBase.YieldOrderPath).foreach { p =>
      ScriptGenerator.mkScript(p).split("\n").count(_.trim == line) shouldBe 1
    }
  }

  // ═══ WHAT THE FILLER MAY NOT CHANGE ═══════════════════════════════════════

  for (kind <- kinds) {
    property(s"priced order: every other change to the bond, and a bond naming a principal the borrower did not get, is refused under a yield line any principal meets ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind, payload = Seq(7L, 8L))
        val l = lender(ctx)
        val h = fillHeight(w).toLong
        val f = priced(w, if (w.erg) 3000000000L else 600L, anyPrice)
        ok(l, fiFillTx(f))
        val terms = f.bond.parseCollReg[Long](2).toSeq
        for (i <- terms.indices; step <- Seq(1L, -1L)) withClue(s"R6($i) $step: ") {
          refusal(l, fiFillTx(f, bond = f.bond.withRegNum(6, longsValue(terms.updated(i, terms(i) + step): _*))))
        }
        refusal(l, fiFillTx(f, bond = f.bond.withRegNum(6, longsValue(terms :+ 0L: _*))))
        refusal(l, fiFillTx(f, bond = f.bond.withRegNum(6, longsValue(terms.dropRight(1): _*))))
        bornState(w).indices.foreach { i => withClue(s"R9($i): ") {
          refusal(l, fiFillTx(f, bond = f.bond.withRegNum(9, longsValue(bornState(w).updated(i, bornState(w)(i) + 1L): _*)))) } }
        refusal(l, fiFillTx(f, bond = f.bond.withRegNum(8, bytesValue(alwaysTrue(ctx).hashedValueBytes))))
        refusal(l, fiFillTx(f, bond = f.bond.withRegNum(5, bytesValue(hashOf(otherTree(ctx))))))
        // The record and the payment agree: a bond recording more, or less, than the borrower got is refused.
        val p = f.principal
        if (w.erg) Seq(p.subValue(1L), p.addValue(1L)).foreach(x => refusal(l, fiFillTx(f, principal = x)))
        else {
          refusal(l, fiFillTx(f, principal = p.setTokens(Token(SigUSD, 599L))))
          refusal(l, fiFillTx(f, principal = p.addValue(1L)))
          refusal(l, fiFillTx(f, bond = f.bond.withRegNum(7, org.lithosprotocol.sigmafi.app.Protocol.tokensValue(Seq(Token(SigUSD, 599L))))))
          // With no loan token the yield expression throws; with an always-true one the order alone refuses.
          def none(g: FiFill): Tx = fiFillTx(g, bond = g.bond.withRegNum(7, org.lithosprotocol.sigmafi.app.Protocol.tokensValue(Seq.empty)))
          throwing(l, none(f))
          refusal(l, none(priced(w, 600L, anyPrice, pricing = alwaysTrue(ctx), order = pricedOrderWith(w, FiStandardContractSet.AnyPricing))))
        }
      }
    }
  }

  both("priced order: collateral kept, a wrong borrower, a loan paid to the filler, a raised coupon and an open breach are refused, and sign without the one clause") { w =>
    val ctx = w.ctx
    def fill(edits: Seq[(String, String)], bond: UTXO => UTXO = identity, principal: UTXO => UTXO = identity): Tx = {
      val script = if (edits.isEmpty) pricedOrderWith(w) else pricedOrderWith(w, edits: _*)
      val f = fillOf(w)
      val raw = inputAt(pricedBox(w).setContract(script), ctx, 0)
      val in = raw.withCtxVar(1.toByte, liqVar(alwaysTrue(ctx))).withCtxVar(2.toByte, liqVar(yieldLine(w)))
      val id = bytesValue(in.id.getBytes)
      txAt(ctx, f.height, Seq(in, f.fund), Seq(f.unit.setTokens(Token(in.id, 1L)),
        bond(f.bond.setTokens(Token(in.id, 2L) +: w.collateral: _*).withRegNum(4, id)), principal(f.principal.withRegNum(4, id))), lender(ctx).getAddress)
    }
    ok(lender(ctx), fill(Nil))
    val same: UTXO => UTXO = identity
    Seq[(String, (String, String), UTXO => UTXO, UTXO => UTXO)](
      ("the filler keeps the collateral tokens", "bond.tokens.slice(1, bond.tokens.size) == SELF.tokens &&" -> "true &&", u => u.setTokens(u.tokens.head), same),
      ("the filler is the bond's borrower", "bond.R5[Coll[Byte]].get == borrowerHash &&" -> "true &&", _.withRegNum(5, bytesValue(hashOf(lenderTree(ctx)))), same),
      ("the principal goes to the filler", "blake2b256(principal.propositionBytes) == borrowerHash &&" -> "true &&", same, _.setContract(lenderTree(ctx))),
      ("the coupon is raised", "resolved.slice(2, resolved.size) == borrower.slice(2, borrower.size) &&" -> "true &&",
        _.withRegNum(6, longsValue(w.terms.updated(7, w.coupon * 5L): _*)), same),
      ("the bond is born with a breach open", "lender.slice(3, 7) == Coll(0L, -1L, 0L, start)" -> "true",
        _.withRegNum(9, longsValue(bornState(w).updated(5, w.start + 1L): _*)), same)
    ).foreach { case (n, edit, bond, principal) => withClue(s"$n: ") {
      no(lender(ctx), fill(Nil, bond, principal))
      ok(lender(ctx), fill(Seq(edit), bond, principal))
    } }
  }

  for (kind <- kinds) {
    property(s"priced order: a covenant needs a guard; the guard and the pricing expression are the ones R8 names, each by a 32-byte hash; an order for a window of starts is refused ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val l = lender(ctx)
        val h = fillHeight(w).toLong
        val p = w.repayment
        val line = flat(100000L, h)
        ok(l, fiFillTx(priced(w, p, line)))
        refusal(l, fiFillTx(priced(w, p, line, noGuard = true)))
        val free = withTerm(w, 12, 0L)
        ok(l, fiFillTx(priced(free, p, line, noGuard = true)))
        ok(l, fiFillTx(priced(free, p, line, guard = alwaysTrue(ctx))))
        refusal(l, fiFillTx(priced(w, p, line, guard = neverTrue(ctx))))
        // The real fill guard (175% cover at the calm price) through the same slot.
        def guarded(price: Long): Tx = {
          val f = priced(w, p, line, guard = fiMarket(w).guard)
          fiFillTx(f, data = Seq(oracle(ctx, price, f.height)))
        }
        ok(l, guarded(w.calm))
        refusal(l, guarded(w.slump))
        // Wrong pricing expression, none, and a hash of the wrong length.
        refusal(l, fiFillTx(priced(w, p, line, ran = alwaysTrue(ctx))))
        throwing(l, fiFillTx(priced(w, p, line, noVar = true)))
        val f = priced(w, p, line)
        def policies(v: ErgoValue[_]): Tx = {
          val box = f.order.withRegNum(8, v)
          val in = inputAt(box, ctx, 0).withCtxVar(1.toByte, liqVar(alwaysTrue(ctx))).withCtxVar(2.toByte, liqVar(yieldLine(w)))
          val id = bytesValue(in.id.getBytes)
          txAt(ctx, f.height, Seq(in, f.fund), Seq(f.unit.setTokens(Token(in.id, 1L)),
            f.bond.setTokens(Token(in.id, 2L) +: w.collateral: _*).withRegNum(4, id), f.principal.withRegNum(4, id)), l.getAddress)
        }
        ok(l, policies(policiesValue(yieldLine(w).hashedValueBytes, alwaysTrue(ctx).hashedValueBytes)))
        refusal(l, policies(policiesValue(Array.emptyByteArray, alwaysTrue(ctx).hashedValueBytes)))
        refusal(l, policies(policiesValue(yieldLine(w).hashedValueBytes, alwaysTrue(ctx).hashedValueBytes.take(31))))
        // Window orders are out.
        refusal(l, fiFillTx(priced(withTerms(w, 6 -> 2L, 3 -> 30L), p, line)))
      }
    }
  }

  // ═══ CANCEL AND REFUND ════════════════════════════════════════════════════

  both("priced order: the borrower alone cancels it with R4, R8 or R9 malformed or missing; from expiry anyone returns it whole, less the fee in nanoERG") { w =>
    val ctx = w.ctx
    val box = pricedBox(w)
    def cancel(o: UTXO, by: ErgoProver = null): Tx =
      cancelTx(ctx, inputAt(o, ctx, 0), if (by == null) borrower(ctx) else by, fillHeight(w))
    val broken = Seq("whole" -> box, "R4" -> box.withRegNum(4, utf8("x")), "R4 empty" -> box.withRegNum(4, longsValue()), "R8 bytes" -> box.withRegNum(8, utf8("x")),
      "R9 bytes" -> box.withRegNum(9, utf8("x")), "R8 and R9 bytes" -> box.withRegNum(8, utf8("x")).withRegNum(9, utf8("x")), "no R8, R9" -> box.setRegs(box.registers.take(4): _*))
    broken.foreach { case (n, o) => withClue(n)(ok(borrower(ctx), cancel(o))) }
    no(executor(ctx), cancel(box, executor(ctx)))
    val h = w.terms(4).toInt
    def refund(o: UTXO, at: Int, g: UTXO => UTXO = identity): Tx = {
      val in = inputAt(o, ctx, 0).withCtxVar(0.toByte, ErgoValue.of(0))
      txAt(ctx, at, Seq(in, wallet(ctx, executor(ctx), 9, created(w), o.tokens)), Seq(g(tagged(borrowerTree(ctx), o.value - w.terms(5), in.id, o.tokens))), executor(ctx).getAddress)
    }
    broken.filterNot(_._1.startsWith("R4")).foreach { case (n, o) => withClue(n)(ok(executor(ctx), refund(o, h))) }
    no(executor(ctx), refund(box, h - 1))
    Seq[UTXO => UTXO](_.subValue(1L), _.setTokens(), _.setContract(otherTree(ctx))).foreach(g => no(executor(ctx), refund(box, h, g)))
  }

  // ═══ THE OFFER AND BOTH ORDERS ════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"lend offer: it fills the plain and the priced order and buys units of both origins; it refuses both with any other order script ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val l = lender(ctx)
        val h = fillHeight(w).toLong
        val d = w.maturity - h
        val offer = lending(w, if (w.erg) 1000L else 600L)(x => offerOf(x))
        // The priced order asks for less than R here, so the cap leaves room.
        val y = 300000L
        val p = leastPrincipal(owedNew(w), y, 1, d).toLong
        p should be < w.repayment - 100000000L * (if (w.erg) 1L else 0L)
        def through(order: Contract, amount: Long): Tx = {
          val f = priced(w, amount, flat(y, h), order = order)
          lending(w, amount)(x => offerFillTx(f.copy(w = x), offer, order = f.orderIn))
        }
        ok(me, through(null, p))
        refusal(me, through(null, p - 1L))
        ok(me, lending(w, p)(x => offerFillTx(fillOf(x), offer)))
        // Third scripts: each order with one clause taken out, so another hash; each fills on its own.
        val thirdPriced = pricedOrderWith(w, "lenderOut.creationInfo._1 > HEIGHT - 1000 &&" -> "true &&")
        val thirdPlain = contracts.order(ctx, w.erg, "lenderOut.creationInfo._1 > HEIGHT - 1000 &&" -> "true &&")
        ok(l, fiFillTx(priced(w, p, flat(y, h), order = thirdPriced)))
        refusal(me, through(thirdPriced, p))
        ok(l, lending(w, p)(x => fiFillTx(fillOf(x, orderScript = thirdPlain))))
        refusal(me, lending(w, p)(x => offerFillTx(fillOf(x, orderScript = thirdPlain), offer)))
        // Existing units, by origin.
        def bought(origin: Array[Byte], s: SignedTransaction): Tx =
          offerBuys(Live(w, origin, spendOutput(s, 1), None, spendOutput(s, 0), h.toInt), offer, h.toInt + 20, unitPrice(w), Seq.empty)
        val byPriced = priced(w, p, flat(y, h))
        ok(me, bought(byPriced.orderIn.bytes, ok(l, fiFillTx(byPriced))))
        val plain = fillOf(w)
        ok(me, bought(plain.orderIn.bytes, ok(l, fiFillTx(plain))))
        val third = priced(w, p, flat(y, h), order = thirdPriced)
        refusal(me, bought(third.orderIn.bytes, ok(l, fiFillTx(third))))
        // An order at 0% asks for all that is owed, above R: neither a wallet nor the offer fills it.
        val all = owedNew(w).toLong
        refusal(l, fiFillTx(priced(w, all, flat(0L, h))))
        refusal(me, { val f = priced(w, all, flat(0L, h)); lending(w, all)(x => offerFillTx(f.copy(w = x), offer, order = f.orderIn)) })
      }
    }

    property(s"a first coupon due later than one period is refused by both orders and by the offer; without the rule 259970 blocks accrue one coupon of twenty ($kind)") {
      withCtx { ctx =>
        val loose = "firstOffset <= period &&" -> "firstOffset <= 1000000000L &&"
        val s0 = ctx.getHeight + 10L
        val w = withTerms(maturingAt(world(ctx, kind), s0 + 262800L), 8 -> 20L, 9 -> 260000L, 10 -> 30L, 11 -> 30L, 12 -> 0L,
          7 -> (if (kind == ErgBond) 30000000L else 5L))
        val t = OTerms(yieldBps = 1000L, maxBlocks = 300000L)
        val (len, me) = (lender(ctx), executor(ctx))
        val h = fillHeight(w).toLong
        val payload = flat(2000L, h)
        val principal = leastPrincipal(owedNew(w), 2000, 1, w.maturity - h).toLong
        principal should be <= w.repayment
        def priced(x: W, script: Contract): Tx = lending(x, if (x.erg) 1000L else 1L)(y => fiFillTx(pricedFill(y, principal, payload, order = script)))
        refusal(len, fiFillTx(fillOf(w)))
        ok(len, fiFillTx(fillOf(w, orderScript = contracts.order(ctx, w.erg, loose))))
        refusal(len, priced(w, null))
        ok(len, priced(w, pricedOrderWith(w, loose)))
        // One block above the period is already refused, the period itself accepted.
        val near = withTerms(world(ctx, kind), 9 -> 241L, 12 -> 0L)
        refusal(len, fiFillTx(fillOf(near)))
        ok(len, fiFillTx(fillOf(withTerm(near, 9, 240L))))
        // The offer's own rule, behind an order that lacks it.
        val order = contracts.order(ctx, w.erg, loose)
        def lend(x: W, edits: (String, String)*): Tx = lending(x, topOf(x))(y =>
          offerFillTx(fillOf(y, orderScript = order), offerOf(y, t, contracts.offerBehind(ctx, y.erg, order, edits: _*))))
        val wide = "borrower(9) <= period && period <= bounds(2)" -> "borrower(9) <= bounds(2) && period <= bounds(2)"
        refusal(me, lend(w))
        // On a new loan either of the offer's two rules refuses it alone.
        refusal(me, lend(w, wide))
        refusal(me, lend(w, NoAhead))
        val s = ok(me, lend(w, wide, NoAhead))
        ok(me, lend(withTerm(w, 9, 30L)))
        val l = Live(w, Array.emptyByteArray, spendOutput(s, 1), None, spendOutput(s, 0), fillHeight(w))
        val quiet = dueOf(w, 0) - 30
        val a = accruedOn(l.bond, quiet)
        a should be <= w.coupon
        owes(l, quiet, w.repayment + a)
        // Coupons and repayment by then against the 10% the offer asked for.
        val cost = BigInt(w.repayment)
        ((cost + a) * Year < cost * (Year + BigInt(1000L) * (quiet - l.at))) shouldBe true
      }
    }
  }
}
