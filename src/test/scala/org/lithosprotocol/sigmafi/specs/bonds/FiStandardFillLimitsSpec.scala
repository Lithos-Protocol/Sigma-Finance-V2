package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.ergoplatform.appkit._
import org.scalatest.propspec.AnyPropSpec
import sigma.Colls
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{Market => StdMarket}

/**
 * What a new loan and a purchase must hold to: the principal at most the repayment, the least grace and oracle age, the fill
 * guard's distance to the first checkpoint, the pricing expression of the order's own asset, a delivery and a seller that are
 * not the offer's owner's own business. Each refusal is a pair: one step inside the rule signs, and the refused transaction
 * signs under the same contract without that one clause.
 */
class FiStandardFillLimitsSpec extends AnyPropSpec with FiStandardPricingSpecBase with FiStandardSharesSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardContractSet.{AnyPricing, NoPrincipalCap}

  private val notOwn = "sale.R4[Coll[Byte]].get != ownerHash &&" -> "true &&"
  private val anyDelivery = "(primary || unit.R4[Coll[Byte]].get.size == 0) &&" -> "true &&"

  private def both(title: String)(body: W => Unit): Unit =
    for (kind <- kinds) property(s"$title ($kind)")(withCtx(ctx => body(world(ctx, kind))))

  // ═══ BOTH ORDERS ══════════════════════════════════════════════════════════

  /** A fill of the plain or the priced order of `w` lending `p`, the yield line one any principal meets. */
  private def lend(priced: Boolean, w: W, p: Long, edits: (String, String)*): Tx = lending(w, p) { x =>
    if (!priced) fiFillTx(fillOf(x, orderScript = orderWith(x, edits: _*)))
    else fiFillTx(pricedFill(x, p, anyPrice, order = pricedOrderWith(x, edits: _*)))
  }

  for (priced <- Seq(false, true)) {
    val name = if (priced) "priced order" else "order"

    both(s"$name: a principal equal to the repayment fills, one nanoERG or raw SigUSD more does not") { w =>
      val l = lender(w.ctx)
      ok(l, lend(priced, w, w.repayment))
      refusal(l, lend(priced, w, w.repayment + 1L))
      ok(l, lend(priced, w, w.repayment + 1L, NoPrincipalCap))
      if (priced) {
        // The filler raises the principal above what the borrower asked for, up to the same bound.
        def raised(p: Long): Tx = lending(w, w.repayment - 10L)(x => fiFillTx(pricedFill(x, p, anyPrice)))
        ok(l, raised(w.repayment))
        refusal(l, raised(w.repayment + 1L))
      }
    }

    both(s"$name: without a covenant a coupon's grace is at least 30 blocks, or the whole of a shorter period; without coupons it is free") { base =>
      val l = lender(base.ctx)
      val p = priceOf(base)
      val anyGrace = "(count == 0L || grace >= min(30L, period)) &&" -> "true &&"
      val plain = withTerm(base, 12, 0L)
      // Period 20: due at 20, so even a grace of 10 is missed 30 blocks after the fill.
      val brief = withTerms(plain, 9 -> 20L, 10 -> 20L)
      for ((w, least) <- Seq((plain, 30L), (withTerm(plain, 8, 1L), 30L), (withTerms(plain, 9 -> 30L, 10 -> 30L), 30L), (brief, 20L)))
        withClue(s"period ${w.terms(10)}, count ${w.terms(8)}: ") {
          ok(l, lend(priced, withTerm(w, 11, least), p))
          refusal(l, lend(priced, withTerm(w, 11, least - 1L), p))
          ok(l, lend(priced, withTerm(w, 11, least - 1L), p, anyGrace))
        }
      ok(l, lend(priced, withTerms(plain, 8 -> 0L, 11 -> 0L), p))
    }

    both(s"$name: with a covenant the grace is at least 240 blocks and the oracle age at least 60") { w =>
      val l = lender(w.ctx)
      val p = priceOf(w)
      for ((i, least, edit) <- Seq((11, 240L, "borrower(11) >= 240L &&" -> "borrower(11) >= 30L &&"),
        (14, 60L, "borrower(14) >= 60L &&" -> "borrower(14) >= 1L &&"))) withClue(s"R4($i): ") {
        ok(l, lend(priced, withTerm(w, i, least), p))
        refusal(l, lend(priced, withTerm(w, i, least - 1L), p))
        ok(l, lend(priced, withTerm(w, i, least - 1L), p, edit))
        // Ratio 0: neither is asked for.
        ok(l, lend(priced, withTerms(w, 12 -> 0L, i -> (least - 1L)), p))
      }
    }
  }

  // ═══ THE PRICING EXPRESSIONS ══════════════════════════════════════════════

  private def yieldOrderFor(ctx: BlockchainContext, erg: Boolean, edits: (String, String)*): Contract =
    FiStandardMarketSpecBase.yieldOrderFor(ctx, if (erg) Array.emptyByteArray else SigUSD.getBytes, edits: _*)

  both("priced order: the yield expression of the other repayment asset refuses every fill, its own fills") { w =>
    val ctx = w.ctx
    val l = lender(ctx)
    val h = fillHeight(w).toLong
    val line = Seq(h - 100L, 100000L, h + 100L, 100000L)
    val (own, other) = (yieldOrderFor(ctx, w.erg), yieldOrderFor(ctx, !w.erg))
    own.hashedValueBytes.toSeq shouldBe yieldLine(w).hashedValueBytes.toSeq
    // On the order as it is, and on one that takes any expression, where the expression refuses by itself.
    val anyExpr = pricedOrderWith(w, AnyPricing)
    def fill(p: Long, expr: Contract, order: Contract = anyExpr): Tx = lending(w, 1L)(x => fiFillTx(pricedFill(x, p, line, pricing = expr, order = order)))
    ok(l, fill(w.repayment, own, order = null))
    ok(l, fill(w.repayment, own))
    for (order <- Seq(null, anyExpr); p <- Seq(1L, w.repayment)) no(l, fill(p, other, order))
    val loose = yieldOrderFor(ctx, !w.erg, "assetMatches &&" -> "true &&")
    // The ERG expression reads a SigUSD order's nanoERG beside the loan as the loan: 1 raw SigUSD would do.
    if (!w.erg) { refusal(l, fill(1L, other)); ok(l, fill(1L, loose)); refusal(l, fill(1L, own)) }
    // The SigUSD expression finds no loan in an ERG order's token list, with the clause or without.
    else no(l, fill(w.repayment, loose))
  }

  both("priced order: only the FI yield expression of its own market prices it; both ZC expressions and the other market's are refused, and fill an order without that rule") { w =>
    val ctx = w.ctx
    val l = lender(ctx)
    val h = fillHeight(w).toLong
    val set = ZcStandardSpecBase.compiled(ctx)
    val (own, other) = if (w.erg) (set.market(StdMarket.Erg), set.market(StdMarket.SigUsd)) else (set.market(StdMarket.SigUsd), set.market(StdMarket.Erg))
    val line = Seq(h - 100L, 100000L, h + 100L, 100000L)
    val anyExpr = pricedOrderWith(w, AnyPricing)
    def fill(expr: Contract, order: Contract = null): Tx = lending(w, 1L)(x => fiFillTx(pricedFill(x, w.repayment, line, pricing = expr, order = order)))
    ok(l, fill(yieldLine(w)))
    for ((n, expr) <- Seq("ZC yield" -> own.yieldOrderPricing, "ZC curve" -> own.curveOrderPricing)) withClue(s"$n: ") {
      no(l, fill(expr))
      ok(l, fill(expr, anyExpr))
    }
    no(l, fill(yieldOrderFor(ctx, !w.erg)))
    no(l, fill(other.yieldOrderPricing))
    no(l, fill(alwaysTrue(ctx)))
    ok(l, fill(alwaysTrue(ctx), anyExpr))
  }

  property("priced order: a SigUSD order naming the ZC yield expression of the ERG market is refused at 1 raw SigUSD; without the rule 1 raw SigUSD fills a loan repaying 800") {
    withCtx { ctx =>
      // 1000000 nanoERG beside the loan, which that expression reads as the principal, and a least principal of 1 raw SigUSD.
      val w = withTerm(world(ctx, TokenBond), 1, 1000000L)
      w.repayment shouldBe 800L
      val h = fillHeight(w).toLong
      val zcErg = ZcStandardSpecBase.compiled(ctx).market(StdMarket.Erg).yieldOrderPricing
      def fill(order: Contract): Tx = lending(w, 1L)(x => fiFillTx(pricedFill(x, 1L, Seq(h - 100L, 1000L, h + 100L, 1000L), pricing = zcErg, order = order)))
      no(lender(ctx), fill(null))
      val bond = spendOutput(ok(lender(ctx), fill(pricedOrderWith(w, AnyPricing))), 1)
      bond.registers(3) shouldBe org.lithosprotocol.sigmafi.app.Protocol.tokensValue(Seq(Token(SigUSD, 1L)))
      r6(bond).head shouldBe 800L
    }
  }

  both("priced ask: the seller's payout is stamped within 999 blocks of HEIGHT") { base =>
    val ctx = base.ctx
    // One coupon, due 2000 blocks after the start, so that the sale 1010 blocks after it is an ordinary one.
    val w = withTerms(maturingAt(base, base.start + 4000L), 8 -> 1L, 9 -> 2000L, 10 -> 2000L)
    val l = born(w)
    val me = executor(ctx)
    val h = w.start + 1010
    def sold(stamp: Int, edits: (String, String)*): Tx = {
      val pricing = askWith(w, edits: _*)
      val in = askInput(l, askBox(l, pricing = pricing), pricing)
      val money = wallet(ctx, me, 7, w.start, if (w.erg) Seq.empty else Seq(Token(SigUSD, 100000L)), 100L * Parameters.OneErg)
      txAt(ctx, h, Seq(in, money), Seq(payoutBox(w, in.id, priceAt(l, h)).setCreationHeight(stamp), UTXO(contractOf(me), minBox, Seq(Token(l.asset, 1L)))),
        me.getAddress, l.data)
    }
    ok(me, sold(h - 999))
    refusal(me, sold(h - 1000))
    ok(me, sold(h - 1000, "payout.creationInfo._1 > HEIGHT - 1000 &&" -> "true &&"))
  }

  // ═══ THE FILL GUARD AND THE COLLATERAL POLICY ═════════════════════════════

  private val anyDistance = "lender(1) + terms(9) >= HEIGHT.toLong + 120L &&" -> "true &&"
  private def guardWith(ctx: BlockchainContext, edits: (String, String)*): Contract = FiStandardSpecBase.variant(ctx, "fill guard",
    FiStandardSpecBase.edited(ScriptGenerator.mkScript(FiStandardMarketSpecBase.GuardPath), edits))
  private def guarded(w: W, price: Long, edits: (String, String)*): Tx =
    fiFillTx(fillOf(w, guard = guardWith(w.ctx, edits: _*)), data = Seq(oracle(w.ctx, price, fillHeight(w))))

  both("fill guard: the first checkpoint 120 blocks after the fill passes, 119 does not, wherever the start lies") { w =>
    val l = lender(w.ctx)
    for (back <- Seq(0, 8)) withClue(s"started $back blocks back: ") {
      val at = startedAt(w, w.start - back)
      ok(l, guarded(withTerm(at, 9, 120L + back), w.calm))
      refusal(l, guarded(withTerm(at, 9, 119L + back), w.calm))
      ok(l, guarded(withTerm(at, 9, 119L + back), w.calm, anyDistance))
    }
    // No covenant, no distance.
    ok(l, guarded(withTerms(w, 9 -> 0L, 12 -> 0L), w.calm))
  }

  both("fill guard: filled at the oracle price of the block, a bond whose first checkpoint is near is recorded in breach at the next price; the guard refuses that fill") { base =>
    val ctx = base.ctx
    val w = withTerm(base, 9, 1L)
    val h = fillHeight(w)
    refusal(lender(ctx), guarded(w, w.calm))
    // Without the clause: the calm price fills it, and one block on, at the next price, anyone records and keeps 0.5 ERG.
    val bond = spendOutput(ok(lender(ctx), guarded(w, w.calm, anyDistance)), 1)
    def record(b: InputUTXO, x: W, at: Int): Tx = recordTx(x, b, at, 0L, data = Seq(oracle(ctx, w.slump, h + 1, index = 21)),
      next = recorded(x, b, at, 0L).subValue(FiStandardSpecBase.RecordBounty))
    ok(executor(ctx), record(bond, w, h + 1))
    // At the least distance the borrower has from start + 60 to the checkpoint to add collateral before a Record can land.
    val far = withTerm(base, 9, 120L)
    val safe = spendOutput(ok(lender(ctx), guarded(far, w.calm)), 1)
    no(executor(ctx), record(safe, far, h + 1))
    no(executor(ctx), record(safe, far, h + 119))
    ok(borrower(ctx), recollatTx(far, safe, h + 60))
  }

  both("collateral policy: a bond's oracle age may be 10 times the lender's own and not a block more") { base =>
    val ctx = base.ctx
    val me = executor(ctx)
    def fill(w: W, age: Long, edits: (String, String)*): Tx = {
      val policy = FiStandardSpecBase.synchronized(cached(s"${w.erg}|${edits.mkString}")(FiStandardMarketSpecBase.policyFor(ctx, repaymentBytes(w), edits: _*)))
      offerFillTx(fillOf(w), fiOffer(w, OTerms(floorBps = 15000L, maxAge = age), policy = policy), policy = policy, data = Seq(oracle(ctx, w.calm, fillHeight(w))))
    }
    for ((bond, age) <- Seq((60L, 6L), (300L, 30L))) withClue(s"the lender's age $age: ") {
      ok(me, fill(withTerm(base, 14, bond), age))
      refusal(me, fill(withTerm(base, 14, bond + 1L), age))
      ok(me, fill(withTerm(base, 14, bond + 1L), age, "borrower(14) <= maxAge * 10L" -> "true"))
    }
  }

  private val policies = scala.collection.mutable.Map.empty[String, Contract]
  private def cached(key: String)(make: => Contract): Contract = policies.getOrElseUpdate(key, make)

  // ═══ A PURCHASE BY THE LEND OFFER ═════════════════════════════════════════

  /** An ask of the prover `seller` for `t` at `price`, in the fixed-price or the priced ZC ask (its pricing always true). */
  private def askOf(w: W, seller: Contract, t: Token, price: Long, expiry: Long, pricedAsk: Boolean): UTXO = {
    val regs = Seq(bytesValue(hashOf(seller)), longsValue(price, 1L, 1L, expiry))
    val m = marketOf(w.ctx, w.kind)
    if (!pricedAsk) UTXO(m.saleOrder, minBox, Seq(t), regs)
    else UTXO(m.pricedAsk, minBox, Seq(t), regs ++ Seq(bytesValue(alwaysTrue(w.ctx).hashedValueBytes), bytesValue(Array.emptyByteArray)))
  }
  private def spentAsk(w: W, u: UTXO, index: Int, payout: Int): InputUTXO = {
    val in = inputAt(u.setCreationHeight(w.start - 5), w.ctx, index).withCtxVar(0.toByte, int(payout))
    if (u.registers.size > 2) in.withCtxVar(2.toByte, liqVar(alwaysTrue(w.ctx))) else in
  }

  /**
   * The offer buys the unit of `l` from `sale`, paying `seller`. Outputs: 0 the seller's payout, 1 the delivery, its R4 the id
   * of `tag` when given and its R5 one unit then, 2 the continuation. `more` are asks beside it.
   */
  private def purchase(l: Live, contract: Contract, sale: InputUTXO, seller: Contract, h: Int, tag: InputUTXO = null,
                       more: Seq[InputUTXO] = Nil, extraOuts: Seq[UTXO] = Nil): Tx = {
    val (w, ctx) = (l.w, l.w.ctx)
    val bid = offerOf(w, contract = contract)
    val in = offerIn(bid, ctx, null, 2).withCtxVar(2.toByte, int(0)).withCtxVar(3.toByte, int(0)).withCtxVar(4.toByte, bytesValue(l.origin))
      .withCtxVar(5.toByte, int(1)).withCtxVar(7.toByte, int(0))
    val paid = topOf(w)
    val honest = offerDelivery(UTXO(lenderTree(ctx), minBox, Seq(Token(l.asset, 1L))), in.id)
    val delivery = if (tag == null) honest else honest.withRegNum(4, bytesValue(tag.id.getBytes)).withRegNum(5, ErgoValue.of(1L))
    txAt(ctx, h, Seq(sale, in) ++ more ++ gas(w), Seq(payoutBox(w, sale.id, paid).setContract(seller), delivery,
      continuationOf(w, bid, in.id, ergOutOf(w, bid, paid, primary = false), paid)) ++ extraOuts, executor(ctx).getAddress, l.data)
  }

  for (kind <- kinds; pricedAsk <- Seq(false, true)) {
    val shell = if (pricedAsk) "priced ask" else "sale order"

    property(s"lend offer: its purchase cannot run on the owner's own expired $shell, whose refund would be the delivery; without the two rules the batcher is paid its fee for nothing ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val l = born(w)
        val me = executor(ctx)
        val h = l.at + 20
        val mine = lenderTree(ctx)
        val ask = askOf(w, mine, Token(l.asset, 1L), topOf(w), l.at + 10L, pricedAsk)
        val sale = spentAsk(w, ask, 2, payout = 1)
        // The refund by itself signs: anyone returns the unit of an expired ask.
        ok(me, txAt(ctx, h, Seq(spentAsk(w, ask, 2, payout = 0), wallet(ctx, me, 9, l.at)), Seq(tagged(mine, minBox, sale.id, Seq(Token(l.asset, 1L)))), me.getAddress))
        def tried(edits: (String, String)*): Tx = purchase(l, offerWith(w, edits: _*), sale, mine, h, tag = sale)
        refusal(me, tried())
        // Either rule refuses it alone.
        refusal(me, tried(notOwn))
        refusal(me, tried(anyDelivery))
        val s = ok(me, tried(notOwn, anyDelivery))
        // The lender has the unit it had, the price back, and an offer the poorer by the batcher's fee and more.
        val (fee, back) = (batcherFeeOf(w, offerOf(w), topOf(w)), spendOutput(s, 0))
        fee should be > 0L
        (if (w.erg) back.value else sigUsd(back.tokens)) shouldBe topOf(w)
        // Without its owner, the same purchase from another seller's open ask signs under the offer as it is.
        val other_ = spentAsk(w, askOf(w, otherTree(ctx), Token(l.asset, 1L), topOf(w), h + 100L, pricedAsk), 2, payout = 0)
        ok(me, purchase(l, offerWith(w), other_, otherTree(ctx), h))
      }
    }

    property(s"lend offer: its delivery is not also the payout of the owner's own open $shell for another token; without the empty R4 it is ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val l = born(w)
        val me = executor(ctx)
        val h = l.at + 20
        val sale = spentAsk(w, askOf(w, otherTree(ctx), Token(l.asset, 1L), topOf(w), h + 100L, pricedAsk), 2, payout = 0)
        // The owner sells one other token for 1000000 nanoERG, the value of a delivery, in the ERG market's ask.
        val erg = world(ctx, ErgBond)
        val cheapAsk = askOf(erg, lenderTree(ctx), Token(junkId(9), 1L), minBox, h + 100L, pricedAsk)
        val cheap = spentAsk(erg, cheapAsk, 4, payout = 1)
        val taken = UTXO(contractOf(me), minBox, Seq(Token(junkId(9), 1L)))
        def tried(edits: (String, String)*): Tx = purchase(l, offerWith(w, edits: _*), sale, otherTree(ctx), h, tag = cheap, more = Seq(cheap), extraOuts = Seq(taken))
        refusal(me, tried())
        ok(me, tried(anyDelivery))
        // Paid in an output of its own, the owner's ask sells beside the purchase.
        ok(me, purchase(l, offerWith(w), sale, otherTree(ctx), h, more = Seq(spentAsk(erg, cheapAsk, 4, payout = 4)),
          extraOuts = Seq(taken, UTXO(lenderTree(ctx), minBox, Seq.empty[Token], Seq(bytesValue(cheap.id.getBytes), ErgoValue.of(1L))))))
      }
    }

    property(s"lend offer: it does not buy from its own owner's open $shell, and buys the same unit at the same price from another seller ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val l = born(w)
        val me = executor(ctx)
        val h = l.at + 20
        def from(seller: Contract, edits: (String, String)*): Tx =
          purchase(l, offerWith(w, edits: _*), spentAsk(w, askOf(w, seller, Token(l.asset, 1L), topOf(w), h + 100L, pricedAsk), 2, payout = 0), seller, h)
        refusal(me, from(lenderTree(ctx)))
        ok(me, from(lenderTree(ctx), notOwn))
        ok(me, from(otherTree(ctx)))
      }
    }
  }

  // ═══ BEFORE A BOX IS POSTED ═══════════════════════════════════════════════

  both("before posting a priced order: the pricing expression is the yield expression of its own repayment asset, and any other is named as a problem") { w =>
    val ctx = w.ctx
    val own = yieldLine(w).hashedValueBytes
    FiStandardPricing.pricingProblems(own, own) shouldBe empty
    Seq(yieldOrderFor(ctx, !w.erg), alwaysTrue(ctx), askWith(w)).foreach(c => FiStandardPricing.pricingProblems(c.hashedValueBytes, own) should have size 1)
    FiStandardPricing.pricingProblems(own.take(31), own) should have size 1
  }

  both("before posting an offer or a share mint request: an owner hash missing, mistyped, of another length or of another script is named, and so is a fee no mint takes") { w =>
    val ctx = w.ctx
    val (l, owner) = (lender(ctx), hashOf(lenderTree(ctx)))
    val o = fiOffer(w)
    def offerSays(u: UTXO): String = FiStandardPricing.offerOwnerProblems(u.registers, owner).mkString("; ")
    offerSays(o) shouldBe ""
    ok(l, cancelTx(ctx, inputAt(o, ctx, 1), l, fillHeight(w)))
    for ((u, says) <- Seq(o.setRegs() -> "missing", o.withRegNum(4, longsValue(1L)) -> "not a Coll[Byte]", o.withRegNum(4, bytesValue(owner.take(31))) -> "31 bytes",
      o.withRegNum(4, bytesValue(hashOf(otherTree(ctx)))) -> "not the hash of the owner's script")) withClue(s"$says: ") {
      offerSays(u) should include(says)
      no(l, cancelTx(ctx, inputAt(u, ctx, 1), l, fillHeight(w)))
    }

    val r = requestBox(w)
    def mintSays(u: UTXO): String = FiStandardPricing.mintRequestProblems(u.registers, u.value, owner).mkString("; ")
    def minted_(u: UTXO, fee: Long = pullFee, tip: Long = mintFee): Tx = {
      val in = inputAt(u, ctx, 40)
      txAt(ctx, fillHeight(w), Seq(in, wallet(ctx, executor(ctx), 7, created(w))), Seq(shareBox(w, in.id),
        freshVault(w, in, fee = fee).setValue(minBox + fee)), executor(ctx).getAddress)
    }
    mintSays(r) shouldBe ""
    ok(executor(ctx), minted_(r))
    for ((u, says) <- Seq(r.withRegNum(7, longsValue(1L)) -> "not a Coll[Byte]", r.withRegNum(7, bytesValue(owner.take(31))) -> "31 bytes",
      r.withRegNum(7, bytesValue(hashOf(otherTree(ctx)))) -> "not the hash of the owner's script")) withClue(s"$says: ") {
      mintSays(u) should include(says)
      no(l, cancelTx(ctx, inputAt(u, ctx, 3), l, fillHeight(w)))
      no(executor(ctx), minted_(u))
    }
    val low = r.withRegNum(8, longsValue(N, pullFee - 1L, mintFee))
    mintSays(low) should include("pull fee R8(1)")
    refusal(executor(ctx), minted_(low, fee = pullFee - 1L))
    val cheap = r.withRegNum(8, longsValue(N, pullFee, 1999999L))
    mintSays(cheap) should include("mint fee R8(2)")
    refusal(executor(ctx), minted_(cheap))
    // Short of its fees by 1 nanoERG it mints only if the batcher makes up the difference.
    mintSays(r.subValue(1L)) should include("do not cover")
    mintSays(r.withRegNum(8, longsValue(N, pullFee))) should include("R8 does not hold")
    mintSays(r.withRegNum(8, utf8("x"))) should include("R8 is not a Coll[Long]")
  }

  both("before posting an order of fixed maturity or on close: a first offset under 8 blocks is a warning, since a fill then has fewer blocks to be mined in") { w =>
    val l = lender(w.ctx)
    FiStandardPricing.orderWarnings(withTerm(w, 9, 8L).terms) shouldBe empty
    FiStandardPricing.orderWarnings(withTerm(w, 9, 7L).terms) should have size 1
    FiStandardPricing.orderWarnings(withTerms(w, 8 -> 0L, 9 -> 0L, 12 -> 0L).terms) shouldBe empty
    val close = onClose(w, 2000L)
    FiStandardPricing.orderWarnings(withTerm(close, 9, 8L).terms) shouldBe empty
    FiStandardPricing.orderWarnings(withTerm(close, 9, 7L).terms) should have size 1
    FiStandardPricing.orderWarnings(withTerm(close, 9, 0L).terms) should have size 1
    // A short period shortens it too: offset 12, period and grace 20 leave a fill 2 blocks after its start.
    FiStandardPricing.startSlack(withTerms(close, 9 -> 12L, 10 -> 20L, 11 -> 20L, 12 -> 0L).terms) shouldBe 2L
    // Built to start at one height and mined 8 blocks later: 8 still fills, 7 does not, though 7 blocks later it does.
    for (x <- Seq(w, close)) {
      def mined(offset: Long, late: Int): Tx = fiFillTx(fillOf(startedAt(withTerm(x, 9, offset), x.start), height = x.start + late))
      ok(l, mined(8L, 8))
      refusal(l, mined(7L, 8))
      ok(l, mined(7L, 7))
      def brief(late: Int): Tx = fiFillTx(fillOf(withTerms(x, 9 -> 12L, 10 -> 20L, 11 -> 20L, 12 -> 0L), height = x.start + late))
      ok(l, brief(2))
      refusal(l, brief(3))
    }
  }

  // ─── an order's own terms ─────────────────────────────────────────────────

  private def orderSays(order: UTXO, priced: Boolean, script: Contract, w: W): String =
    FiStandardPricing.orderProblems(order, script.propBytes, priced, fiMarket(w).guard.hashedValueBytes, yieldLine(w).hashedValueBytes).mkString("; ")
  /** The plain and the priced order box of `w`, naming `guard`. */
  private def orders(w: W, guard: Contract = null): Seq[(Boolean, UTXO)] =
    Seq(false -> orderBox(w, guard), true -> pricedFill(w, priceOf(w), anyPrice, guard = guard).order)

  both("before posting an order, plain or priced: R6 must be the hash of the borrower's script, 32 bytes long") { w =>
    val ctx = w.ctx
    val b = borrowerTree(ctx)
    for ((priced, o) <- orders(w)) withClue(s"priced $priced: ") {
      orderSays(o, priced, b, w) shouldBe ""
      ok(borrower(ctx), cancelTx(ctx, inputAt(o, ctx, 0), borrower(ctx), fillHeight(w)))
      for ((r6, says) <- Seq[(ErgoValue[_], String)](bytesValue(hashOf(b).take(31)) -> "31 bytes", bytesValue(hashOf(b) :+ 0.toByte) -> "33 bytes",
        longsValue(1L) -> "not a Coll[Byte]", bytesValue(hashOf(otherTree(ctx))) -> "not the hash")) withClue(s"$says: ") {
        orderSays(o.withRegNum(6, r6), priced, b, w) should include(says)
        no(borrower(ctx), cancelTx(ctx, inputAt(o.withRegNum(6, r6), ctx, 0), borrower(ctx), fillHeight(w)))
      }
    }
  }

  both("before posting a priced order: R8 must hold two hashes, the first of its own market's yield expression, and R9 a yield line of 4 values; no other order fills") { w =>
    val ctx = w.ctx
    val l = lender(ctx)
    def of(line: Seq[Long] = anyPrice, pricing: Contract = null): FiFill = pricedFill(w, priceOf(w), line, pricing = pricing)
    def says(o: UTXO): String = orderSays(o, priced = true, borrowerTree(ctx), w)
    says(of().order) shouldBe ""
    ok(l, fiFillTx(of()))
    for (c <- Seq(yieldOrderFor(ctx, !w.erg), alwaysTrue(ctx), askWith(w))) {
      says(of(pricing = c).order) should include("the pricing expression is not FI_Standard_YieldOrder_Pricing")
      no(l, fiFillTx(of(pricing = c)))
    }
    for (line <- Seq(Seq.empty[Long], anyPrice.take(3), anyPrice :+ 0L, Seq(1L, 0L, 1L, 0L), Seq(0L, -1L, 1L, 0L), Seq(0L, 0L, 1L, -1L))) withClue(s"R9 $line: ") {
      says(of(line).order) should include("R9 is not a yield line")
      no(l, fiFillTx(of(line)))
    }
    val (own, guard) = (yieldLine(w).hashedValueBytes, alwaysTrue(ctx).hashedValueBytes)
    def hashes(h: Array[Byte]*): ErgoValue[_] = ErgoValue.of(Colls.fromArray(h.toArray.map(Colls.fromArray(_)))(sigma.collRType(sigma.ByteType)),
      ErgoType.collType(org.ergoplatform.appkit.scalaapi.scalaByteType))
    says(of().order.withRegNum(8, hashes(own, guard))) shouldBe ""
    for (r8 <- Seq(hashes(), hashes(own), hashes(own, guard, guard), bytesValue(own), longsValue(1L)))
      says(of().order.withRegNum(8, r8)) should include("R8 does not hold exactly two hashes")
    says(of().order.withRegNum(9, utf8("x"))) should include("R9 is not a yield line")
    says(of().order.setRegs(of().order.registers.take(4): _*)) should (include("R8 does not hold") and include("R9 is not a yield line"))
    // The plain order has neither.
    orderSays(orderBox(w), priced = false, borrowerTree(ctx), w) shouldBe ""
  }

  both("before posting an order, plain or priced: with coupons a period under 15 is refused, since no height fills it; 15 fills in the block of its start") { w =>
    val l = lender(w.ctx)
    def of(p: Long): W = withTerms(w, 9 -> p, 10 -> p, 11 -> p, 12 -> 0L)
    for ((priced, o) <- orders(of(14L))) orderSays(o, priced, borrowerTree(w.ctx), w) should include("a period under 15 never fills")
    for ((priced, o) <- orders(of(15L))) orderSays(o, priced, borrowerTree(w.ctx), w) shouldBe ""
    // Without coupons the period is not read.
    orderSays(orderBox(withTerm(of(14L), 8, 0L)), priced = false, borrowerTree(w.ctx), w) shouldBe ""
    (0 to 8).foreach(late => refusal(l, fiFillTx(fillOf(of(14L), height = w.start + late))))
    ok(l, fiFillTx(fillOf(of(15L))))
    refusal(l, fiFillTx(fillOf(of(15L), height = w.start + 1)))
    ok(l, lend(priced = true, of(15L), priceOf(w)))
    refusal(l, lend(priced = true, of(14L), priceOf(w)))
  }

  both("before posting a covenant order that names the standard fill guard: a first coupon under 128 blocks after the start is refused; 128 fills 8 blocks late, 127 does not") { w =>
    val ctx = w.ctx
    val guard = fiMarket(w).guard
    for ((priced, o) <- orders(withTerm(w, 9, 127L), guard)) orderSays(o, priced, borrowerTree(ctx), w) should include("write 128 or more")
    for ((priced, o) <- orders(withTerm(w, 9, 128L), guard)) orderSays(o, priced, borrowerTree(ctx), w) shouldBe ""
    // Another guard, or no covenant: no such distance.
    for ((priced, o) <- orders(withTerm(w, 9, 127L))) orderSays(o, priced, borrowerTree(ctx), w) shouldBe ""
    for ((priced, o) <- orders(withTerms(w, 9 -> 127L, 12 -> 0L), guard)) orderSays(o, priced, borrowerTree(ctx), w) shouldBe ""
    def late(offset: Long): Tx = {
      val h = w.start + 8
      fiFillTx(fillOf(withTerm(w, 9, offset), height = h, guard = guard), data = Seq(oracle(ctx, w.calm, h)))
    }
    ok(lender(ctx), late(128L))
    refusal(lender(ctx), late(127L))
  }

  /** A script of `n` bytes that anyone may spend, as a borrower's. */
  private def scriptOf(ctx: BlockchainContext, n: Int): Contract = {
    def made(pad: Int): Contract = FiStandardSpecBase.variant(ctx, s"script of a size|$pad", "{ sigmaProp(CONST_PAD.exists { (b: Byte) => b == OUTPUTS(0).R4[Coll[Byte]].getOrElse(CONST_PAD)(0) || b == 7.toByte }) }",
      "CONST_PAD" -> Colls.fromArray(Array.fill(pad)(7.toByte)))
    val c = made(n - (made(n).propBytes.length - n))
    c.propBytes.length shouldBe n
    c
  }

  both("before posting an order, plain or priced: the box that returns it, and the one that returns the bond's collateral, must be at most 4096 bytes") { base =>
    val ctx = base.ctx
    val w = withTerm(base, 12, 0L)
    val script = scriptOf(ctx, 3000)
    val me = executor(ctx)
    val hash = bytesValue(hashOf(script))
    // Heights that take 4 bytes, as the check assumes.
    def bytesAt(u: UTXO): Int = inputAt(u.setCreationHeight(2200000), ctx, 0).bytes.length
    var sized = Seq.empty[Boolean]
    for (n <- Seq(30, 31)) withClue(s"$n collateral tokens: ") {
      val x = w.copy(collateral = junkTokens(w.kind, n))
      val o = orderBox(x).withRegNum(6, hash)
      val in = inputAt(o, ctx, 0)
      in.bytes.length should be <= FiStandardPricing.MaxBoxBytes
      val back = tagged(script, o.value, in.id, o.tokens)
      FiStandardPricing.returnBytes(script.propBytes, o.value, o.tokens) shouldBe bytesAt(back)
      val fits = bytesAt(back) <= FiStandardPricing.MaxBoxBytes
      sized :+= fits
      orderSays(o, priced = false, script, x) should (if (fits) be("") else include("no cancel and no refund"))
      orderSays(pricedFill(x, priceOf(x), anyPrice).order.withRegNum(6, hash), priced = true, script, x) should
        (if (fits) be("") else include("the loan could never be repaid"))
      // The order fills either way; only the box coming back is too big for a node. The contracts sign it.
      val f = fillOf(x)
      val id = bytesValue(in.id.getBytes)
      ok(lender(ctx), txAt(ctx, f.height, Seq(in, f.fund), Seq(f.unit.setTokens(Token(in.id, 1L)),
        f.bond.setTokens(Token(in.id, 2L) +: x.collateral: _*).withRegNum(4, id).withRegNum(5, hash),
        f.principal.setContract(script).withRegNum(4, id)), lender(ctx).getAddress))
      val own = inputAt(UTXO(script, slack, Seq.empty, Seq.empty, Some(created(w))), ctx, 9)
      val cancel = txAt(ctx, fillHeight(w), Seq(in.withCtxVar(0.toByte, int(0)), own), Seq(back), me.getAddress)
      if (fits) ok(me, cancel) else broken(me, cancel).mkString should include("over 4096")
    }
    sized shouldBe Seq(true, false)
  }

  // ─── a priced order at the repayment ──────────────────────────────────────

  both("before posting a priced order quoted exactly at the repayment: the warning names the last height it fills at, by its yield, its schedule or its expiry") { base =>
    val ctx = base.ctx
    val l = lender(ctx)
    val unit = if (base.erg) 1000000L else 1L
    // Repayment 10000, ten coupons of 100, 26000 blocks apart: 10% a year over 262800 blocks.
    val w = withTerms(maturingAt(base, base.start + 262800L), 0 -> 10000L * unit, 2 -> minBox, 7 -> 100L * unit, 8 -> 10L, 9 -> 26000L, 10 -> 26000L,
      11 -> 720L, 12 -> 0L)
    val h = fillHeight(w).toLong
    def flat(y: Long): Seq[Long] = Seq(h, y, h + 1L, y)
    val open = withTerm(w, 4, h + 1000000L)
    def last(x: W, y: Long, now: Long = h): Option[(Long, Long)] = FiStandardPricing.lastFill(x.terms, flat(y), now)
    /** A fill at the repayment with `left` blocks to maturity, started `back` blocks before it. */
    def fill(x: W, y: Long, left: Long, back: Int = 0): Tx = {
      val at = maturingAt(startedAt(x, x.start - back), h + left)
      lending(at, x.repayment)(z => fiFillTx(pricedFill(z, x.repayment, flat(y))))
    }
    // The yield's limit: 1 height at 1000 basis points, 263 at 1001, 721 when the maturity is 720 blocks later.
    last(open, 1000L).map(_._1 - h + 1L) shouldBe Some(1L)
    last(open, 1001L).map(_._1 - h + 1L) shouldBe Some(263L)
    last(maturingAt(open, w.maturity + 720L), 1000L).map(_._1 - h + 1L) shouldBe Some(721L)
    ok(l, fill(open, 1000L, 262800L))
    refusal(l, fill(open, 1000L, 262799L))
    ok(l, fill(open, 1001L, 262538L))
    refusal(l, fill(open, 1001L, 262537L))
    // The schedule's: 260713 blocks left, started 8 blocks back, whatever the yield.
    last(open, 5000L).map(_._1 - h) shouldBe Some(262800L - 260713L)
    ok(l, fill(open, 5000L, 260713L, back = 8))
    refusal(l, fill(open, 5000L, 260712L, back = 8))
    // The expiry's.
    last(withTerm(w, 4, h + 50L), 1001L).map(_._1) shouldBe Some(h + 49L)
    // Written on close, a fill is good only in the block of its start, or 8 blocks longer with 1 basis point more.
    val close = onClose(open, 262800L)
    last(close, 1000L).map(_._2) shouldBe Some(0L)
    last(close, 1001L).map(_._2) shouldBe Some(8L)
    def closed(y: Long, back: Int): Tx = lending(startedAt(close, close.start - back), w.repayment)(z => fiFillTx(pricedFill(z, w.repayment, flat(y))))
    ok(l, closed(1000L, 0))
    refusal(l, closed(1000L, 1))
    ok(l, closed(1001L, 8))

    def says(x: W, least: Long, y: Long): String = FiStandardPricing.parWarnings(x.terms, least, flat(y), h).mkString("; ")
    says(open, w.repayment, 1001L) should include(s"the last height it can fill at is ${h + 262L}")
    // By its yield alone, with a least principal of 1.
    says(open, 1L, 1000L) should include(s"the last height it can fill at is $h")
    says(close, w.repayment, 1000L) should include("at most 0 blocks after its start")
    says(open, w.repayment, 999L) should include("no height is left")
    // Quoted under the repayment: nothing to say.
    says(open, w.repayment - unit * 100L, 2000L) shouldBe ""
  }

  // ─── an offer's own terms, and the owner's other quotes ───────────────────

  both("before posting a lend offer under the standard collateral policy: terms no bond can meet are refused, one step inside each the least bond fills") { base =>
    val ctx = base.ctx
    val me = executor(ctx)
    // The least bond a covenant order makes with the standard guard, filled in the block of its start.
    val w = protectedFor(withTerms(maturingAt(base, base.start + 1081L), 8 -> 1L, 9 -> 120L, 10 -> 240L, 11 -> 240L, 13 -> 30L, 14 -> 60L), 361L)
    val m = fiMarket(w)
    val t = OTerms(maxBlocks = 1081L, maxAge = 6L, floorBps = 13000L, protection = 361L)
    val b = Bounds(w.coupon, 1L, 961L, 240L, 30L)
    def problems(x: OTerms, y: Bounds, newBonds: Boolean = true, guarded: Boolean = true): Seq[String] =
      FiStandardPricing.leastTermProblems(offerTerms(ctx, w.kind, x), y.values, newBonds, guarded)
    def fill(x: OTerms, y: Bounds): Tx = {
      val at = Seq(oracle(ctx, w.calm, fillHeight(w)))
      offerFillTx(fillOf(w, guard = m.guard), fiOffer(w, x, y, policy = m.policy), policy = m.policy, data = at)
    }
    problems(t, b) shouldBe empty
    ok(me, fill(t, b))
    for ((says, x, y) <- Seq(("R5(8)", t.copy(maxAge = 5L), b), ("R7(2)", t, b.copy(maxGap = 960L)), ("R7(3)", t, b.copy(maxGrace = 239L)),
      ("R7(4)", t, b.copy(maxCure = 29L)), ("R5(2) is under 1081", t.copy(maxBlocks = 1080L, protection = 0L), b))) withClue(s"$says: ") {
      problems(x, y) should have size 1
      problems(x, y).head should include(says)
      refusal(me, fill(x, y))
    }
    problems(t.copy(protection = 362L), b).head should include("R5(10)")
    refusal(me, fill(t.copy(protection = 362L), b))
    // Neither can the order give one more block of protection.
    refusal(lender(ctx), fiFillTx(fillOf(protectedFor(w, 362L))))
    // From five coupons on the schedule asks for more.
    problems(t.copy(maxBlocks = 1320L), b.copy(minCount = 5L)).head should include("under 1321")
    problems(t.copy(maxBlocks = 1321L), b.copy(minCount = 5L)) shouldBe empty
    problems(t.copy(maxBlocks = 961L, protection = 0L), b, guarded = false) shouldBe empty
    problems(t.copy(maxBlocks = 960L, protection = 0L), b, guarded = false) should have size 1
    // So it does under another guard: 961 blocks up to four coupons, 1201 with five.
    def other(count: Long, blocks: Long): Seq[String] =
      problems(t.copy(maxBlocks = blocks, protection = 0L), b.copy(minCount = count), guarded = false)
    other(4L, 961L) shouldBe empty
    for (blocks <- Seq(1000L, 1200L)) other(5L, blocks).mkString("; ") should include("under 1201")
    other(5L, 1201L) shouldBe empty
    // The least such bond of five coupons has 1201 blocks left; with one block less the order does not fill.
    def five(blocks: Long): Tx =
      fiFillTx(fillOf(withTerms(maturingAt(base, base.start + blocks), 8 -> 5L, 9 -> 0L, 10 -> 240L, 11 -> 240L, 13 -> 30L, 14 -> 60L)))
    ok(lender(ctx), five(1201L))
    refusal(lender(ctx), five(1200L))
    // An existing bond may have any time left.
    problems(t.copy(maxBlocks = 100L, protection = 0L), b, newBonds = false) shouldBe empty
  }

  both("before posting an ask or a lend offer: quotes of one owner that cross at any height before the first expiry are refused; crossed, a stranger buys from the ask and sells to the offer") { w =>
    val ctx = w.ctx
    val l = born(w)
    val me = executor(ctx)
    val expiry = l.at + 100L
    val now = l.at.toLong
    val state = r9(l.bond)
    val y = 400000L
    def limit(h: Long, r5: Seq[Long]): Long = FiStandardPricing.mostCostAt(w.terms, 0L, r5, w.erg, w.maturity - h)
    def crossing(r5: Seq[Long], price: Long, askExpiry: Long = expiry): Seq[String] =
      FiStandardPricing.crossingProblems(w.terms, state, r5, w.erg, _ => price, askExpiry, now)
    val r5 = offerTerms(ctx, w.kind, OTerms(yieldBps = y))
    // The offer pays more as the maturity nears: the last height decides.
    val top = limit(expiry - 1L, r5)
    crossing(r5, top) shouldBe empty
    crossing(r5, top - 1L) should have size 1
    limit(now, r5) should be < top
    // The first expiry of the two counts, on either side.
    crossing(r5, top - 1L, askExpiry = now + 1L) shouldBe empty
    crossing(offerTerms(ctx, w.kind, OTerms(yieldBps = y, expiry = now + 1L)), top - 1L) shouldBe empty
    // With a curve the highest point can lie between the ends.
    val left = w.maturity - now
    val curve = offerTerms(ctx, w.kind, OTerms(curve = Seq(900000L -> (left - 90L), 300000L -> (left - 50L), 900000L -> (left - 10L))))
    val mid = limit(now + 50L, curve)
    mid should (be > limit(now, curve) and be > limit(expiry - 1L, curve))
    crossing(curve, mid) shouldBe empty
    crossing(curve, mid - 1L).head should include(s"at height ${now + 50L} ")
    // The same figures as the second statement of the formula, which the contract is tested against.
    for (h <- Seq(now, now + 30L, now + 50L, now + 95L)) {
      val points = curve.drop(if (w.erg) 11 else 15).grouped(2).map(p => p(0) -> p(1)).toSeq
      val (rate, span) = FiStandardFormulas.required(0L, points, w.maturity - h)
      limit(h, curve) shouldBe FiStandardFormulas.mostCost(FiStandardFormulas.owed(w.terms.head, w.terms(7), w.terms(8), 0L), rate, span, w.maturity - h).min(w.repayment).toLong
    }
    // A priced ask: its price at each height.
    FiStandardPricing.crossingProblems(w.terms, state, r5, w.erg, h => top + (expiry - 1L - h), expiry, now) shouldBe empty
    FiStandardPricing.crossingProblems(w.terms, state, r5, w.erg, h => top + (expiry - 2L - h), expiry, now) should have size 1
    // Crossed quotes in practice: the unit bought at the ask, then sold to the offer at a higher price, by someone else.
    val h = l.at + 20
    val offer = offerOf(w, OTerms(yieldBps = y))
    val most = limit(h, offerTermsOf(offer))
    val paid = if (w.erg) most - 100000000L else (1L to most).filter(p => p + FiStandardPricing.tokenFee(offerTermsOf(offer), p) <= most).last
    ok(me, offerBuys(l, offer, h, paid))
    refusal(me, offerBuys(l, offer, h, paid + 1L))
    costOf(w, offer, paid) shouldBe most
  }

  property("before posting a share mint request: an owner that is a public key passes, any other script is a warning") {
    withCtx { ctx =>
      FiStandardPricing.ownerWarnings(lenderTree(ctx).propBytes) shouldBe empty
      for (c <- Seq(alwaysTrue(ctx), scriptOf(ctx, 60), shares(ctx).mint)) FiStandardPricing.ownerWarnings(c.propBytes) should have size 1
    }
  }
}
