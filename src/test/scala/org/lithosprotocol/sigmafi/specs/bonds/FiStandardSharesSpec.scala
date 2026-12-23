package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

import scala.collection.JavaConverters._
import scala.util.Try

/**
 * FI_Standard_FractionalVault through its whole life: shares of an FI unit, coupons taken from the bond's pot into the
 * vault, the settlement with what was left in the pot, the pull and the pro-rata claims; then the layout of a pulled
 * vault, the refresh, the share mint, and sizes. FiStandardShareVaultSpec holds the rules of Absorb and Pull one by one.
 *
 * A refusal is paired with the one-field change that makes the same transaction sign, or with a mutant vault (compiled
 * from the file with one clause removed) that signs it, so the named clause refused it.
 */
class FiStandardSharesSpec extends AnyPropSpec with FiStandardSharesSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardSpecBase.PotFloor

  private val kinds = Seq[Kind](TokenBond, ErgBond)

  private val cache = scala.collection.mutable.Map.empty[String, Contract]
  private def once(key: String)(c: => Contract): Contract = cache.getOrElseUpdate(key, c)

  private def usd(ts: Seq[Token]): Long = sumOf(ts, SigUSD)

  /** The unit's vault holding (share, N+1), the unit and `coupons`, at `value`, created at `created`. */
  private def holdingVault(ctx: BlockchainContext, created: Int, value: Long = minBox + pullFee,
                           coupons: Seq[Token] = Seq.empty, c: Contract = null): InputUTXO =
    vaultBox(ctx, value, Seq(Token(handShare, N + 1L), Token(bondAsset, 1L)) ++ coupons, created, c = c)

  // ═══ FULL LIFE ════════════════════════════════════════════════════════════

  /** What one signed transaction paid to `to` in all of its outputs, change included. */
  private def received(s: SignedTransaction, to: Contract): (Long, Long) = {
    val outs = s.getOutputsToSpend.asScala.filter(_.getErgoTree == to.ergoTree)
    (outs.map(_.getValue.longValue).sum, outs.flatMap(_.getTokens.asScala).filter(_.getId == SigUSD).map(_.getValue.longValue).sum)
  }

  /** How a bond ends: repaid with all three coupons paid, or liquidated with two. */
  private sealed trait End
  private case object Repaid extends End
  private case object Liquidated extends End
  /** Liquidated 1000000 blocks after the start height, its pot left out. */
  private case object LeftOut extends End

  /**
   * Shares minted on the unit at the start. With `absorbs`, every coupon but the last is taken into the vault 16 blocks
   * after it is paid; without, the vault takes in none. The bond ends as `end` says, its settlement holding what is left
   * in the pot. The pull is in the settlement's own block. Then the shares split three ways, two partial claims and the
   * final claim. Every amount is stated here from the terms, by asset, to the nanoERG and the raw SigUSD unit: a coupon
   * is 0.1 ERG, or 1000 raw SigUSD.
   */
  private def life(ctx: BlockchainContext, kind: Kind, end: End, absorbs: Boolean, collateral: Seq[Token] = null): Unit = {
    val base = world(ctx, kind, collateral = collateral)
    val w = if (base.erg) base else base.copy(terms = base.terms.updated(7, 1000L))
    val name = s"$kind, $end, ${if (absorbs) "absorbing" else "never absorbing"}"
    val m = minted(w, w.start, w.start + 1)
    m.vault.tokens shouldBe Seq(Token(m.shareId, N + 1L), Token(bondAsset, 1L))
    m.vault.value shouldBe minBox + pullFee

    val count = if (end == Repaid) 3 else 2
    var (bond, pot, vault) = (fiIn(w, fiBox(w)), Option.empty[InputUTXO], m.vault)
    // Coupons, in the bond's asset: left in the pot, and taken into the vault.
    var (inPot, inVault) = (0L, 0L)
    for (k <- 0 until count) {
      val h = w.due(k) - 10
      val pay = ok(borrower(ctx), payTx(w, bond, h, pots = pot.toSeq))
      bond = spendOutput(pay, 0); pot = Some(spendOutput(pay, 1)); inPot += w.coupon
      uncollected(w, pot.get) shouldBe inPot
      if (absorbs && k < count - 1) {
        val s = ok(executor(ctx), absorbTx(w, vault, pot.get, Seq(bond), claimableAt(pot.get)))
        vault = spendOutput(s, 0); pot = Some(spendOutput(s, 1)); inVault += inPot; inPot = 0L
        uncollected(w, pot.get) shouldBe 0L
        vault.value shouldBe m.vault.value + (if (w.erg) inVault else 0L)
        vault.tokens shouldBe m.vault.tokens ++ (if (w.erg) Nil else Seq(Token(SigUSD, inVault)))
        // The sender brought 20 ERG and paid the miner fee; nothing is over.
        received(s, contractOf(executor(ctx))) shouldBe ((slack - Parameters.MinFee, 0L))
        println(s"FICOST|absorb $name, coupon $k=${s.getCost}|vault bytes=${outBytes(s, 0)}")
      }
    }
    val (settle, h) = end match {
      case Repaid => (ok(borrower(ctx), fiRepayTx(w, bond, w.due(2) + 5, pots = pot.toSeq)), w.due(2) + 5)
      case Liquidated => (ok(executor(ctx), fiLiquidateTx(w, bond, w.due(2) + grace, pots = pot.toSeq)), w.due(2) + grace)
      case LeftOut => (ok(executor(ctx), fiLiquidateTx(w, bond, w.start + 1000000, pots = Nil)), w.start + 1000000)
    }
    val source = spendOutput(settle, 0)
    val swept = if (end == LeftOut) 0L else inPot
    val floor = if (end == LeftOut) 0L else PotFloor
    // The settlement without the coupons: the debt and the fee reserve, or the collateral; and the pot's floor.
    val owedErg = floor + (if (end == Repaid) batchingFee + (if (w.erg) w.repayment else minBox) else w.collateralErg)
    val owedUsd = if (end == Repaid) (if (w.erg) 0L else w.repayment) else usd(w.collateral)
    source.value shouldBe owedErg + (if (w.erg) swept else 0L)
    usd(source.tokens) shouldBe owedUsd + (if (w.erg) 0L else swept)

    val pull = ok(other(ctx), pullTx(w, vault, source, h, by = other(ctx)))
    val pv = spendOutput(pull, 0)
    pv.registers(2) shouldBe ErgoValue.of((if (end == Repaid) 0 else 1).toByte)
    pv.value shouldBe vault.value + source.value - pullFee
    pv.tokens shouldBe pulledTokens(vault, source)
    pv.tokens.map(_.id).distinct.size shouldBe pv.tokens.size
    received(pull, otherTree(ctx)) shouldBe ((pullFee - Parameters.MinFee, 0L))
    println(s"FICOST|pull $name=${pull.getCost}|vault bytes=${outBytes(pull, 0)}")

    // The shares split: 300 to `other`, 200 to `third`, 500 kept by the lender.
    val split = ok(lender(ctx), splitTx(w, m.held, Seq(other(ctx) -> 300L, third(ctx) -> 200L, lender(ctx) -> 500L), h + 1))
    val c1 = ok(other(ctx), partialTx(w, pv, spendOutput(split, 0), 300L, other(ctx), h + 2))
    val pv1 = spendOutput(c1, 1)
    val c2 = ok(third(ctx), partialTx(w, pv1, spendOutput(split, 1), 200L, third(ctx), h + 3))
    val pv2 = spendOutput(c2, 1)
    outstandingOf(pv2) shouldBe 500L
    val c3 = ok(lender(ctx), finalTx(w, pv2, spendOutput(split, 2), lender(ctx), h + 4))
    println(s"FICOST|claims $name: partial=${c1.getCost}|final=${c3.getCost}")

    val got = Seq(paidTo(c1, 1, otherTree(ctx)), paidTo(c2, 1, contractOf(third(ctx))), paidTo(c3, 1, lenderTree(ctx)))
    // Each partial is the floor of its pro-rata part of the vault it spent.
    got(0)._1 shouldBe part(pv.value, 300L, 1000L)
    got(1)._1 shouldBe part(pv1.value, 200L, 700L)
    got(2)._1 shouldBe pv2.value
    val owedTokens = pv.tokens.drop(1)
    owedTokens.foreach { t =>
      got(0)._2.getOrElse(t.id, 0L) shouldBe part(t.amount, 300L, 1000L)
      got(1)._2.getOrElse(t.id, 0L) shouldBe part(sumOf(pv1.tokens, t.id), 200L, 700L)
      got.map(_._2.getOrElse(t.id, 0L)).sum shouldBe t.amount
    }
    got.flatMap(_._2.keys).toSet shouldBe owedTokens.map(_.id).toSet

    // The coupons paid are the holders', but for what a pot left out holds.
    val stranded = inPot - swept
    inVault + swept + stranded shouldBe count * w.coupon
    val (allErg, allUsd) = (got.map(_._1).sum, got.map(_._2.getOrElse(SigUSD, 0L)).sum)
    allErg shouldBe minBox + owedErg + (if (w.erg) inVault + swept else 0L)
    allUsd shouldBe owedUsd + (if (w.erg) 0L else inVault + swept)
    if (stranded > 0L) {
      val p = pot.get
      no(executor(ctx), absorbTx(w, vault, p, Seq(source), h, potOuts = Seq(claimedPot(p, 2L))))
      Seq(borrower(ctx), other(ctx), lender(ctx)).foreach(who => poolRefuses(who, w, p)(q => takeTx(w, q, h + 5, by = who)))
    }
    val unitName = if (w.erg) "nanoERG" else "raw SigUSD"
    println(s"FILIFE|$name|coupons paid ${count * w.coupon} $unitName: absorbed into the vault $inVault, swept $swept, stranded $stranded" +
      s"|holders got $allErg nanoERG and $allUsd raw SigUSD|300 shares ${got(0)._1} and ${got(0)._2.getOrElse(SigUSD, 0L)}|200 shares ${got(1)._1} and " +
      s"${got(1)._2.getOrElse(SigUSD, 0L)}|500 shares ${got(2)._1} and ${got(2)._2.getOrElse(SigUSD, 0L)}")
  }

  for (kind <- kinds) {
    property(s"share life ($kind), repaid: two coupons absorbed, the third in the settlement; every unit accounted for") {
      withCtx(ctx => life(ctx, kind, Repaid, absorbs = true))
    }
    property(s"share life ($kind), liquidated: one coupon absorbed, the second in the settlement, the third missed; every unit accounted for") {
      withCtx(ctx => life(ctx, kind, Liquidated, absorbs = true))
    }
    property(s"share life ($kind), repaid, the vault never absorbing: every coupon arrives in the settlement, whole") {
      withCtx(ctx => life(ctx, kind, Repaid, absorbs = false))
    }
    property(s"share life ($kind), liquidated, the vault never absorbing: every coupon arrives in the settlement, whole") {
      withCtx(ctx => life(ctx, kind, Liquidated, absorbs = false))
    }
    property(s"share life ($kind), liquidated 1000000 blocks after the start with the pot left out: the holders get the collateral and what was absorbed; the coupon in the pot reaches nobody") {
      withCtx(ctx => life(ctx, kind, LeftOut, absorbs = true))
    }
  }

  property("share life (TokenBond), liquidated with SigUSD in the collateral: the coupons' SigUSD and the collateral's are one entry") {
    withCtx { ctx =>
      Seq(true, false).foreach(a => life(ctx, TokenBond, Liquidated, absorbs = a, collateral = Seq(Token(collateralToken, 100L), Token(SigUSD, 50L))))
    }
  }

  property("running example: token bond, 3 coupons of 500 raw SigUSD; two absorbed, the third in the settlement; who keeps what") {
    withCtx { ctx =>
      val base = world(ctx)
      val w = base.copy(terms = base.terms.updated(7, 500L))
      val m = minted(w, w.start, w.start + 1)
      val pay0 = ok(borrower(ctx), payTx(w, fiIn(w, fiBox(w)), w.due(0) - 10))
      val a0 = ok(executor(ctx), absorbTx(w, m.vault, spendOutput(pay0, 1), Seq(spendOutput(pay0, 0)), claimableAt(spendOutput(pay0, 1))))
      val pay1 = ok(borrower(ctx), payTx(w, spendOutput(pay0, 0), w.due(1) - 10, pots = Seq(spendOutput(a0, 1))))
      val a1 = ok(executor(ctx), absorbTx(w, spendOutput(a0, 0), spendOutput(pay1, 1), Seq(spendOutput(pay1, 0)), claimableAt(spendOutput(pay1, 1))))
      val pay2 = ok(borrower(ctx), payTx(w, spendOutput(pay1, 0), w.due(2) - 10, pots = Seq(spendOutput(a1, 1))))
      // One pot for all three: 1000000 nanoERG beside the uncollected SigUSD, put in once, at the first Pay.
      Seq(pay0, pay1, pay2).map(spendOutput(_, 1)).foreach { p => p.value shouldBe PotFloor; usd(p.tokens) shouldBe 500L }
      val r = w.due(2) - 5
      val src = spendOutput(ok(borrower(ctx), fiRepayTx(w, spendOutput(pay2, 0), r, pots = Seq(spendOutput(pay2, 1)))), 0)
      val v = spendOutput(a1, 0)
      v.value shouldBe m.vault.value
      val pv = spendOutput(ok(executor(ctx), pullTx(w, v, src, r)), 0)
      // All three coupons, whole, and the repayment.
      usd(v.tokens) shouldBe 2L * 500L
      usd(pv.tokens) shouldBe 3L * 500L + w.repayment
      pv.value shouldBe v.value + src.value - pullFee
    }
  }

  // ═══ PULL ═════════════════════════════════════════════════════════════════

  property("pull: with coupons held, the repayment token merges into the coupon entry; any other layout is refused") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = ctx.getHeight + 100
      val v = holdingVault(ctx, h - 50, value = 4L * minBox + pullFee, coupons = Seq(Token(SigUSD, 60L)))
      val src = settledIn(ctx, h - 20, Seq(Token(SigUSD, 800L)), 6000000L, 0.toByte)
      val e = pulledBox(v, src)
      e.tokens shouldBe Seq(Token(handShare, N + 1L), Token(SigUSD, 860L))
      ok(executor(ctx), pullTx(w, v, src, h))
      Seq(
        "SigUSD - 1" -> e.setTokens(Token(handShare, N + 1L), Token(SigUSD, 859L)),
        "value - 1" -> e.subValue(1L),
        "R6 wrong" -> e.withRegNum(6, ErgoValue.of(1.toByte)),
        "R5 changed" -> e.withRegNum(5, longsValue(N, N - 1L, pullFee))
      ).foreach { case (name, bad) => withClue(name)(no(executor(ctx), pullTx(w, v, src, h, out = bad))) }
      // Pull fee kept by the puller, no more.
      ok(executor(ctx), pullTx(w, v, src, h, out = pulledBox(v, src, keep = pullFee)))
      no(executor(ctx), pullTx(w, v, src, h, out = pulledBox(v, src, keep = pullFee + 1L)))
    }
  }

  property("pull: the coupon entry first, then the proceeds' other tokens in order; the ERG vault keeps the proceeds' order") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = ctx.getHeight + 100
      val r = Token(handShare, N + 1L)
      val coll = Token(collateralToken, 100L)
      val v = holdingVault(ctx, h - 50, value = 4L * minBox + pullFee, coupons = Seq(Token(SigUSD, 40L)))
      val src = settledIn(ctx, h - 20, Seq(coll, Token(SigUSD, 50L)), 6000000L, 1.toByte)
      val e = pulledBox(v, src)
      e.tokens shouldBe Seq(r, Token(SigUSD, 90L), coll)
      ok(executor(ctx), pullTx(w, v, src, h))
      Seq(
        "proceeds first" -> e.setTokens(r, coll, Token(SigUSD, 90L)),
        "two SigUSD entries" -> e.setTokens(r, Token(SigUSD, 40L), coll, Token(SigUSD, 50L)),
        "SigUSD coupon dropped" -> e.setTokens(r, Token(SigUSD, 50L), coll),
        "collateral dropped" -> e.setTokens(r, Token(SigUSD, 90L))
      ).foreach { case (name, bad) => withClue(name)(no(executor(ctx), pullTx(w, v, src, h, out = bad))) }
      // No coupon absorbed: the proceeds' SigUSD still comes first.
      val v0 = holdingVault(ctx, h - 50, value = 4L * minBox + pullFee)
      pulledBox(v0, src).tokens shouldBe Seq(r, Token(SigUSD, 50L), coll)
      ok(executor(ctx), pullTx(w, v0, src, h))
      no(executor(ctx), pullTx(w, v0, src, h, out = pulledBox(v0, src).setTokens(r, coll, Token(SigUSD, 50L))))
      // The ERG vault merges nothing: the proceeds keep their order, SigUSD collateral included.
      val ew = world(ctx, ErgBond)
      val ev = holdingVault(ctx, h - 50, value = 4L * minBox + pullFee, c = fvOf(ew))
      pulledBox(ev, src).tokens shouldBe Seq(r, coll, Token(SigUSD, 50L))
      ok(executor(ctx), pullTx(ew, ev, src, h))
      no(executor(ctx), pullTx(ew, ev, src, h, out = pulledBox(ev, src).setTokens(r, Token(SigUSD, 50L), coll)))
    }
  }

  // ═══ CLAIMS BEFORE THE PULL  // ═══ CLAIMS BEFORE THE PULL ═══════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"final claim before the pull ($kind): every share takes back the unit and every absorbed coupon") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val m = minted(w, w.start, w.start + 1)
        val pay0 = ok(borrower(ctx), payTx(w, fiIn(w, fiBox(w)), w.due(0) - 10))
        val absorb = ok(executor(ctx), absorbTx(w, m.vault, spendOutput(pay0, 1), Seq(spendOutput(pay0, 0)), claimableAt(spendOutput(pay0, 1))))
        val v1 = spendOutput(absorb, 0)
        val h = claimableAt(spendOutput(pay0, 1)) + 1
        val s = ok(lender(ctx), finalTx(w, v1, m.held, lender(ctx), h))
        val out = s.getOutputsToSpend.get(0)
        out.getValue shouldBe v1.value
        out.getTokens.asScala.map(t => Token(t.getId, t.getValue)) shouldBe v1.tokens.drop(1)
        if (!w.erg) usd(v1.tokens) shouldBe w.coupon
        // The coupon left out of the payout, or a nanoERG short: refused.
        if (!w.erg) no(lender(ctx), finalTx(w, v1, m.held, lender(ctx), h,
          payout = tagged(lenderTree(ctx), v1.value, v1.id, Seq(Token(bondAsset, 1L)))))
        no(lender(ctx), finalTx(w, v1, m.held, lender(ctx), h,
          payout = tagged(lenderTree(ctx), v1.value - 1L, v1.id, v1.tokens.drop(1))))
        // No partial claim while the unit is held, coupons or not.
        no(lender(ctx), partialTx(w, v1, m.held, 250L, lender(ctx), h))
        // The unit is key-held again: its holder collects the next coupon and claims the settlement.
        val unitBox = spendOutput(s, 0)
        val pay1 = ok(borrower(ctx), payTx(w, spendOutput(pay0, 0), w.due(1) - 10, pots = Seq(spendOutput(absorb, 1))))
        ok(lender(ctx), potClaimTx(w, spendOutput(pay1, 1), Seq(spendOutput(pay1, 0)), claimableAt(spendOutput(pay1, 1)), home = unitBox))
      }
    }
  }

  // ═══ REFRESH ══════════════════════════════════════════════════════════════

  private def refreshTxOf(w: W, v: InputUTXO, h: Int, next: UTXO, extraIns: Seq[InputUTXO] = Seq.empty): Tx =
    txAt(w.ctx, h, (v.withCtxVar(9.toByte, int(0)) +: extraIns) :+ wallet(w.ctx, executor(w.ctx), 7, h - 2000),
      Seq(next), executor(w.ctx).getAddress)

  property("refresh: a vault holding the unit and coupons, or pulled with merged proceeds, renews as before") {
    withCtx { ctx =>
      val w = world(ctx)
      val c = ctx.getHeight
      val h = c + RefreshAge + 1
      val v = holdingVault(ctx, c, value = 200000000L, coupons = Seq(Token(SigUSD, 40L)))
      val next = v.toUTXO.subValue(Bounty).setCreationHeight(h - 1)
      ok(executor(ctx), refreshTxOf(w, v, h, next))
      no(executor(ctx), refreshTxOf(w, v, h, next.subValue(1L)))
      no(executor(ctx), refreshTxOf(w, v, h, next.setTokens(next.tokens.init :+ Token(SigUSD, 39L): _*)))
      no(executor(ctx), refreshTxOf(w, v, h - 1, next.setCreationHeight(h - 2)))
      // The floor is the box minimum plus the pull fee while the unit is held.
      val thin = holdingVault(ctx, c, value = minBox + pullFee + 4000000L, coupons = Seq(Token(SigUSD, 40L)))
      ok(executor(ctx), refreshTxOf(w, thin, h, thin.toUTXO.setValue(minBox + pullFee).setCreationHeight(h)))
      no(executor(ctx), refreshTxOf(w, thin, h, thin.toUTXO.setValue(minBox + pullFee - 1L).setCreationHeight(h)))
      val pulledV = vaultBox(ctx, 50000000L, Seq(Token(handShare, N + 1L), Token(SigUSD, 860L)), c, outstanding = 700L,
        path = Some(0.toByte))
      ok(executor(ctx), refreshTxOf(w, pulledV, h, pulledV.toUTXO.subValue(Bounty).setCreationHeight(h)))
      no(executor(ctx), refreshTxOf(w, pulledV, h, pulledV.toUTXO.subValue(Bounty).withRegNum(6, ErgoValue.of(1.toByte)).setCreationHeight(h)))
    }
  }

  property("refresh: beside the bond's pot a token vault is refused either way; an ERG pot's coupons go into the successor whole, the refresher keeping nothing") {
    withCtx { ctx =>
      for (kind <- kinds) withClue(s"$kind: ") {
        // Every coupon paid, more than two years before maturity: the bond's claims are open.
        val w = world(ctx, kind, life = 700000L)
        val h = w.start + RefreshAge + 1
        val b = inputAt(fiBox(w, paid = 3L), ctx, 3)
        val p = potIn(w, potBox(w, coupons = 3L * w.coupon), w.start)
        val v = holdingVault(ctx, w.start, value = 200000000L, coupons = if (w.erg) Nil else Seq(Token(SigUSD, 40L)), c = fvOf(w))
        def tx(next: UTXO, beside: Boolean = true): Tx = txAt(ctx, h, Seq(v.withCtxVar(9.toByte, int(0))) ++ (if (beside) Seq(p) else Nil) :+
          wallet(ctx, executor(ctx), 7, w.start), next.setCreationHeight(h) +: (if (beside) Seq(claimedPot(p, 3L)) else Nil), executor(ctx).getAddress, Seq(b))
        ok(executor(ctx), tx(v.toUTXO.subValue(Bounty), beside = false))
        no(executor(ctx), tx(v.toUTXO.subValue(Bounty)))
        if (w.erg) {
          val whole = 3L * w.coupon
          ok(executor(ctx), tx(v.toUTXO.addValue(whole)))
          no(executor(ctx), tx(v.toUTXO.addValue(whole - 1L)))
        } else {
          no(executor(ctx), tx(v.toUTXO))
          no(executor(ctx), tx(v.toUTXO.setTokens(v.tokens.init :+ Token(SigUSD, 40L + 3L * w.coupon): _*)))
        }
      }
    }
  }

  // ═══ MINT AND SHARE VERIFICATION ══════════════════════════════════════════

  property("mint: the FI mint bound to the FI vault creates only an FI vault; the ZC-bound mint only a ZC vault") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = ctx.getHeight + 20
      val req = requestIn(w, h - 10)
      val s = ok(executor(ctx), mintTx(w, req, h))
      // The share's state box: the one box holding N+1 of the share id; its R4 names the bond asset.
      val state = spendOutput(s, 1)
      state.contract shouldBe fv(ctx)
      state.tokens.head shouldBe Token(req.id, N + 1L)
      state.registers.head shouldBe bytesValue(bondAsset.getBytes)
      no(executor(ctx), mintTx(w, req, h, vault = freshVault(w, req, vault = scripts(ctx).fractionalVault)))
      val zcReq = requestIn(w, h - 10, mint = scripts(ctx).fractionalMint)
      no(executor(ctx), mintTx(w, zcReq, h, vault = freshVault(w, zcReq)))
      ok(executor(ctx), mintTx(w, zcReq, h, vault = freshVault(w, zcReq, vault = scripts(ctx).fractionalVault)))
      shares(ctx).mint.ergoTree should not be scripts(ctx).fractionalMint.ergoTree
    }
  }

  property("mint: FI_Standard_FractionalMint asks a pull fee of at least 0.1 ERG; ZC's mint bound to the FI vault, a different script, still mints one the FI vault runs") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = ctx.getHeight + 20
      val min = 100000000L
      pullFee shouldBe min
      ok(executor(ctx), mintTx(w, requestIn(w, h - 10, fee = min), h))
      // One nanoERG under the minimum: refused by the FI mint, and accepted by the ZC mint compiled from its own
      // source with the FI vault's hash (ZC's minimum is 0.002 ERG). The two mints are different scripts.
      val low = requestIn(w, h - 10, fee = min - 1L)
      no(executor(ctx), mintTx(w, low, h, vault = freshVault(w, low, fee = min - 1L)))
      val zcOnFi = FiStandardSharesSpecBase.zcMintFor(ctx, fv(ctx))
      zcOnFi.ergoTree should not be shares(ctx).mint.ergoTree
      zcOnFi.ergoTree should not be scripts(ctx).fractionalMint.ergoTree
      val zlow = requestIn(w, h - 10, mint = zcOnFi, fee = 2000000L)
      val made = ok(executor(ctx), mintTx(w, zlow, h, vault = freshVault(w, zlow, fee = 2000000L)))
      // The FI vault minted with the smaller fee is not locked: it absorbs, and the pull keeps that fee.
      val v = spendOutput(made, 1)
      val a = spendOutput(ok(executor(ctx), absorbTx(w, v, potIn(w, potBox(w), h - 15), Seq(inputAt(fiBox(w, paid = 1L), ctx, 3)), h + 1)), 0)
      val src = settledIn(ctx, h + 2, Seq(Token(SigUSD, 800L)), 6000000L, 0.toByte)
      ok(executor(ctx), pullTx(w, a, src, h + 2, out = pulledBox(a, src, keep = 2000000L)))
      no(executor(ctx), pullTx(w, a, src, h + 2, out = pulledBox(a, src, keep = 2000001L)))
      println(s"FISIZE|FI mint tree=${shares(ctx).mint.ergoTree.bytes.length}|ZC mint on FI vault tree=${zcOnFi.ergoTree.bytes.length}")
    }
  }

  // ═══ SIZES AND CAPACITY ═══════════════════════════════════════════════════

  property("size: trees and boxes; the ERG and SigUSD vaults share a template; the largest settlement a pull still fits") {
    withCtx { ctx =>
      val w = world(ctx)
      val sh = shares(ctx)
      println(s"FISIZE|FI FractionalVault SigUSD tree=${sh.vault.ergoTree.bytes.length}|ERG tree=${sh.ergVault.ergoTree.bytes.length}" +
        s"|ZC FractionalVault tree=${scripts(ctx).fractionalVault.ergoTree.bytes.length}" +
        s"|FI mint tree=${sh.mint.ergoTree.bytes.length}|ZC mint tree=${scripts(ctx).fractionalMint.ergoTree.bytes.length}" +
        s"|pot tree=${fi(ctx).couponVault.ergoTree.bytes.length}")
      sh.vault.ergoTree.template shouldBe sh.ergVault.ergoTree.template
      sh.vault.ergoTree.bytes should not be sh.ergVault.ergoTree.bytes
      val h = ctx.getHeight + 100
      val m = minted(w, w.start, w.start + 1)
      // The largest box before the pull: the reserve, the unit and the coupon entry, amounts at their widest.
      val widest = holdingVault(ctx, h - 50, value = Long.MaxValue / 4, coupons = Seq(Token(SigUSD, Long.MaxValue)))
      println(s"FISIZE|fresh vault box=${outBytes(m.tx, 1)}|widest holding vault box=${widest.bytes.length}")
      // A settlement holding k collateral ids at the widest amounts (and SigUSD), into a vault holding coupons:
      // the most k a pull fits, against the most k a bond box with realistic terms holds.
      def ids(k: Int): Seq[Token] = junk(k, amount = Long.MaxValue / 2, salt = 1)
      def pulls(k: Int): Boolean = Try {
        val v = holdingVault(ctx, h - 50, value = 4L * minBox + pullFee, coupons = Seq(Token(SigUSD, 60L)))
        ok(executor(ctx), pullTx(w, v, settledIn(ctx, h - 20, ids(k) :+ Token(SigUSD, 800L), 6000000L, 1.toByte), h))
      }.isSuccess
      def bondFits(k: Int): Boolean = fiIn(w, fiBox(w, tokens = Token(bondAsset, 2L) +: (ids(k) :+ Token(SigUSD, 800L)))).bytes.length <= MaxBox
      val maxPull = (0 to 120).takeWhile(pulls).lastOption.getOrElse(-1)
      val maxBond = (0 to 120).takeWhile(bondFits).lastOption.getOrElse(-1)
      println(s"FISIZE|pull fits a settlement of at most $maxPull collateral ids beside SigUSD|a bond box holds at most $maxBond")
      maxPull should be >= maxBond
      val v = holdingVault(ctx, h - 50, value = 4L * minBox + pullFee, coupons = Seq(Token(SigUSD, 60L)))
      val pull = ok(executor(ctx), pullTx(w, v, settledIn(ctx, h - 20, Seq(Token(SigUSD, 800L)), 6000000L, 0.toByte), h))
      println(s"FISIZE|pulled box (repaid token bond, coupons merged)=${outBytes(pull, 0)}")
    }
  }


  // ═══ AUDIT FIXES ══════════════════════════════════════════════════════════

  /** The FI vault (SigUSD) compiled with `edits`: a mutant, to show which clause refuses. */
  private def vaultMutant(ctx: BlockchainContext, edits: (String, String)*): Contract =
    FiStandardSharesSpecBase.vaultFor(ctx, erg = false, edits = edits)
  private val noSuccessorStamp = "next.creationInfo._1 > HEIGHT - 1000 &&" -> "true &&"
  private val noSuccessorR7 = "next.R7[Coll[Byte]].isDefined == false &&" -> "true &&"

  /** The FI mint (SigUSD) compiled with `edits`, bound to the real FI vault. */
  private def mintMutant(ctx: BlockchainContext, edits: (String, String)*): Contract = once(s"mint|${edits.mkString}") {
    FiStandardSpecBase.synchronized {
      Contract.fromErgoContract(ctx.compileContract(ConstantsBuilder.create()
        .item("CONST_FRACTIONAL_VAULT_HASH", sigma.Colls.fromArray(fv(ctx).hashedPropBytes)).build(),
        FiStandardSpecBase.edited(org.lithosprotocol.sigmafi.client.ScriptGenerator.mkScript(FiStandardSharesSpecBase.MintPath), edits)))
    }
  }

  property("pull: the successor is stamped within 999 blocks of HEIGHT and carries no R7 padding") {
    withCtx { ctx =>
      val w = world(ctx)
      val c = ctx.getHeight
      val h = c + 1010
      def run(next: UTXO => UTXO, c0: Contract = null): Tx = {
        val v = holdingVault(ctx, c, c = c0)
        val src = settledIn(ctx, c, Seq(Token(SigUSD, 800L)), 6000000L, 0.toByte)
        pullTx(w, v, src, h, out = next(pulledBox(v, src)))
      }
      ok(executor(ctx), run(_.setCreationHeight(h - 999)))
      no(executor(ctx), run(_.setCreationHeight(h - 1000)))
      ok(executor(ctx), run(_.setCreationHeight(h - 1000), vaultMutant(ctx, noSuccessorStamp)))
      val padded: UTXO => UTXO = u => u.setRegs(u.registers :+ bytesValue(Array.fill(1000)(7.toByte)): _*)
      no(executor(ctx), run(padded))
      ok(executor(ctx), run(padded, vaultMutant(ctx, noSuccessorR7)))
    }
  }

  property("partial claim: the continuation is stamped within 999 blocks of HEIGHT and carries no R7 padding") {
    withCtx { ctx =>
      val w = world(ctx)
      val c = ctx.getHeight
      val h = c + 1010
      def run(next: UTXO => UTXO, c0: Contract = null): Tx = {
        val pv = vaultBox(ctx, 50000000L, Seq(Token(handShare, N + 1L), Token(SigUSD, 860L)), c, path = Some(0.toByte), c = c0)
        val held = wallet(ctx, other(ctx), 8, c, Seq(Token(handShare, 300L)))
        // The continuation partialTx builds: the vault less the pro-rata part of 300 of N shares.
        val kept = pv.tokens.drop(1).map(t => Token(t.id, t.amount - part(t.amount, 300L, N))).filter(_.amount > 0L)
        val cont = UTXO(pv.contract, pv.value - part(pv.value, 300L, N), pv.tokens.head +: kept,
          Seq(pv.registers.head, longsValue(N, N - 300L, pullFee)) ++ pv.registers.drop(2))
        partialTx(w, pv, held, 300L, other(ctx), h, next = next(cont), walletCreated = c)
      }
      ok(other(ctx), run(_.setCreationHeight(h - 999)))
      no(other(ctx), run(_.setCreationHeight(h - 1000)))
      ok(other(ctx), run(_.setCreationHeight(h - 1000), vaultMutant(ctx, noSuccessorStamp)))
      val padded: UTXO => UTXO = u => u.setRegs(u.registers :+ bytesValue(Array.fill(1000)(7.toByte)): _*)
      no(other(ctx), run(padded))
      ok(other(ctx), run(padded, vaultMutant(ctx, noSuccessorR7)))
    }
  }

  property("refresh: a refresh that burns shares is refused; without the burn it renews") {
    withCtx { ctx =>
      val w = world(ctx)
      val c = ctx.getHeight
      val h = c + RefreshAge + 1
      def run(c0: Contract = null, burn: Long = 1L): Tx = {
        val pv = vaultBox(ctx, 50000000L, Seq(Token(handShare, N + 1L), Token(SigUSD, 860L)), c, path = Some(0.toByte), c = c0)
        val held = wallet(ctx, executor(ctx), 8, c, Seq(Token(handShare, 300L)))
        txAt(ctx, h, Seq(pv.withCtxVar(9.toByte, int(0)), held, wallet(ctx, executor(ctx), 7, h - 2000)),
          Seq(pv.toUTXO.subValue(Bounty).setCreationHeight(h)), executor(ctx).getAddress,
          burn = if (burn > 0L) Seq(Token(handShare, burn)) else Seq.empty)
      }
      ok(executor(ctx), run(burn = 0L))
      no(executor(ctx), run())
      ok(executor(ctx), run(vaultMutant(ctx, "burned == 0L &&\n                    SELF.creationInfo._1 < HEIGHT - 525600" ->
        "SELF.creationInfo._1 < HEIGHT - 525600")))
    }
  }

  property("mint: the vault and the share box are stamped within 1000 blocks of HEIGHT") {
    withCtx { ctx =>
      val w = world(ctx)
      val c = ctx.getHeight
      val h = c + 1010
      def run(share: Int, vault: Int, mint: Contract = null): Tx = {
        val req = requestIn(w, c, mint = mint)
        txAt(ctx, h, Seq(req), Seq(shareBox(w, req.id).setCreationHeight(share), freshVault(w, req).setCreationHeight(vault)),
          executor(ctx).getAddress)
      }
      ok(executor(ctx), run(h - 1000, h - 1000))
      no(executor(ctx), run(h - 1001, h))
      no(executor(ctx), run(h, h - 1001))
      ok(executor(ctx), run(h - 1001, h - 1001, mintMutant(ctx,
        " &&\n                shareOut.creationInfo._1 >= HEIGHT - 1000L" -> "",
        " &&\n                vault.creationInfo._1 >= HEIGHT - 1000L" -> "")))
    }
  }

  property("mint: the vault holds exactly the pull fee plus 1000000 nanoERG; every spare nanoERG goes to the share box") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = ctx.getHeight + 20
      def run(toVault: Long, toShares: Long, mint: Contract = null): Tx = {
        val req = requestIn(w, h - 10, mint = mint)
        txAt(ctx, h, Seq(req, wallet(ctx, executor(ctx), 7, h - 10)),
          Seq(shareBox(w, req.id).addValue(toShares), freshVault(w, req).addValue(toVault)), executor(ctx).getAddress)
      }
      freshVault(w, requestIn(w, h - 10)).value shouldBe pullFee + 1000000L
      ok(executor(ctx), run(0L, 0L))
      ok(executor(ctx), run(0L, 5000000L))
      no(executor(ctx), run(1L, 0L))
      no(executor(ctx), run(5000000L, 0L))
      ok(executor(ctx), run(5000000L, 0L, mintMutant(ctx, "vault.value - pullFee <= 1000000L &&\n                " -> "")))
    }
  }

  property("mint cancel: an owner box 1051200 or more blocks old (open to storage rent) releases nothing; one block younger cancels") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = 1200000
      def cancel(boxAge: Int, mint: Contract = null): Tx =
        cancelTx(ctx, requestIn(w, ctx.getHeight, mint = mint), lender(ctx), h, h - boxAge)
      ok(lender(ctx), cancel(1051199))
      no(lender(ctx), cancel(1051200))
      ok(lender(ctx), cancel(1051200, mintMutant(ctx, " &&\n            b.creationInfo._1 > HEIGHT - 1051200" -> "")))
    }
  }
}
