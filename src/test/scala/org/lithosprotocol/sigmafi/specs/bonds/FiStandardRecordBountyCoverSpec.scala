package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

/**
 * Driven through the real contracts: the Record bounty counted outside the policy's cover (by a price move
 * or a Refresh), and the first coupon's fill-time floor.
 */
class FiStandardRecordBountyCoverSpec extends AnyPropSpec with FiStandardMarketSpecBase with FiStandardSharesSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  /** A SigUSD loan of repayment R < 800 raw lends R - 10 raw; otherwise the specs' 600. */
  override protected def loanTokens(w: W): Seq[Token] =
    if (w.erg) Seq.empty else Seq(Token(SigUSD, if (w.terms(0) < 800L) w.terms(0) - 10L else 600L))

  private val Bounty500: Long = FiStandardSpecBase.RecordBounty

  // ─── worlds ───────────────────────────────────────────────────────────────

  /**
   * ERG market: repayment 1 ERG, principal 0.9 ERG (so 0.9 + the 0.1 ERG fee clears a 0 bps offer), first
   * checkpoint 120 blocks after the start (the standard guard's least), grace 240, ratio `ratio`; `erg` nanoERG and `usd` raw SigUSD of collateral.
   */
  private def ergWorld(ctx: BlockchainContext, erg: Long, usd: Long, ratio: Long, life: Long = 2000L): W =
    withTerms(world(ctx, ErgBond, life = life, collateralErg = erg, collateral = if (usd > 0L) Seq(Token(SigUSD, usd)) else Seq.empty),
      0 -> 1000000000L, 1 -> 900000000L, 2 -> 1000000000L, 9 -> 120L, 12 -> ratio)

  /** SigUSD market: repayment 200 raw ($2), principal 190 raw, `erg` nanoERG of collateral, no token collateral. */
  private def usdWorld(ctx: BlockchainContext, erg: Long, ratio: Long): W =
    withTerms(world(ctx, TokenBond, collateralErg = erg, collateral = Seq.empty), 0 -> 200L, 9 -> 120L, 12 -> ratio)

  /** The lender's offer at a 130% floor under `policy`; a SigUSD offer's fee (1 raw SigUSD) and nanoERG budget fit a 190-unit fill. */
  private def offerOf(w: W, policy: Contract, maxBlocks: Long = 100000L): UTXO = {
    val t = OTerms(floorBps = 13000L, maxBlocks = maxBlocks, rewardBudget = FiStandardPricing.rewardFor(190L, 1L).max(6L))
    val o = fiOffer(w, t, policy = policy)
    if (w.erg) o else o.withRegNum(5, longsValue(offerTerms(w.ctx, TokenBond, t).updated(12, 2000000000L): _*))
  }

  /** What the offer gave up in a fill, in nanoERG at `price` (raw SigUSD counted at that price). */
  private def outlay(w: W, offer: UTXO, fill: SignedTransaction, next: Int, price: Long): Long = {
    val cont = fill.getOutputsToSpend.get(next)
    val erg = offer.value - cont.getValue
    val usdIn = offer.tokens.filter(_.id == SigUSD).map(_.amount).sum
    val usdOut = (0 until cont.getTokens.size).map(cont.getTokens.get(_)).filter(_.getId == SigUSD).map(_.getValue.longValue).sum
    erg + (usdIn - usdOut) * price / 100L
  }

  private def worth(u: InputUTXO, price: Long): Long =
    u.value + u.tokens.filter(_.id == SigUSD).map(_.amount).sum * price / 100L

  // ─── mutants: each takes out one term ─────────────────────────────────────

  private val cache = scala.collection.mutable.Map.empty[String, Contract]
  private def once(key: String)(c: => Contract): Contract = cache.getOrElseUpdate(key, c)

  /** The policy without the Record allowance (`takeable`) in its cover test. */
  private def noTakeable(w: W): Contract = once(s"policy|${w.erg}")(FiStandardMarketSpecBase.policyFor(w.ctx, repaymentBytes(w),
    "(if (getVar[Int](2).isDefined) takeable else lender(0) + takeable)" -> "(if (getVar[Int](2).isDefined) 0L else lender(0))"))

  private def bondWithout(w: W, edit: (String, String)): Contract = once(s"bond|${w.erg}|${edit._1}")(
    FiStandardSpecBase.bondVariant(w.ctx, repaymentBytes(w), fi(w.ctx).couponVault, edit))
  // ═══ THE RECORD BOUNTY OUTSIDE THE COVER ══════════════════════════════════

  /** A new-bond fill of `w` from the 130% offer under `policy`, the standard guard, one oracle box at `price`. */
  private def floorFill(w: W, policy: Contract, price: Long, maxBlocks: Long = 100000L): Tx = {
    val f = fillOf(w, guard = fiMarket(w).guard)
    offerFillTx(f, offerOf(w, policy, maxBlocks), policy = policy, data = Seq(oracle(w.ctx, price, f.height)))
  }

  /**
   * The price route: the borrower (also the batcher) fills the offer at zero margin with the standard guard,
   * a new oracle box moves the price against the bond, records checkpoint 0 keeping 0.5 ERG, and
   * liquidates at coupon 0's miss, keeping the reserve. Returns (outlay, recovery) in nanoERG at the new price.
   */
  private def priceRoute(w: W, pFill: Long, pRecord: Long, policy: Contract): (Long, Long) = {
    val ctx = w.ctx
    val f = fillOf(w, guard = fiMarket(w).guard)
    val offer = offerOf(w, policy)
    val fill = ok(executor(ctx), offerFillTx(f, offer, policy = policy, data = Seq(oracle(ctx, pFill, f.height))))
    val bond = spendOutput(fill, 1)
    val h = w.start + 120
    val rec = ok(executor(ctx), recordTx(w, bond, h, 0L, next = recorded(w, bond, h, 0L).subValue(Bounty500),
      data = Seq(oracle(ctx, pRecord, h))))
    val liq = ok(executor(ctx), fiLiquidateTx(w, spendOutput(rec, 0), w.start + 120 + grace))
    val paid = outlay(w, offer, fill, 3, pRecord)
    val got = worth(spendOutput(liq, 0), pRecord)
    println(s"RECORDBOUNTY price|${w.kind}|ratio=${w.terms(12)}|fill price=$pFill|record price=$pRecord|lender outlay=$paid|" +
      s"lender recovers=$got|lender net=${got + minBox - paid}")
    (paid, got)
  }

  // Without the allowance all three sign every step:
  // ratio 13000: outlay 1.101 ERG, recovery 0.8 ERG; ratio 14000: 0.9 ERG; SigUSD mirror: outlay 1.166, recovery 0.9.
  property("price route: a zero-margin bond whose cover moves with the price is refused; without the allowance the attack signs") {
    withCtx { ctx =>
      // Ratio = floor 13000: the reserve leaves 0.1 ERG of margin, so the fall must wipe 0.1 ERG of cover
      // (12.5% of the 0.8 ERG of SigUSD here). Ratio 14000 = floor x R + reserve: one tick suffices.
      val routes = Seq((ergWorld(ctx, 600000000L, 200L, 13000L), 400000000L, 349999999L),
        (ergWorld(ctx, 600000000L, 200L, 14000L), 400000000L, 399999999L),
        (usdWorld(ctx, 1400000000L, 14000L), 500000000L, 500000001L))
      for ((w, pFill, pRecord) <- routes) {
        withClue(s"${w.kind} ratio ${w.terms(12)}: ")(no(executor(ctx), floorFill(w, fiMarket(w).policy, pFill)))
        val (paid, got) = priceRoute(w, pFill, pRecord, noTakeable(w))
        got should be < paid
      }
    }
  }

  /** ERG-only, life 600000, one coupon due at start + 525700. */
  private def refreshWorld(ctx: BlockchainContext, erg: Long, ratio: Long = 14000L): W =
    withTerms(ergWorld(ctx, erg, 0L, ratio, life = 600000L), 8 -> 1L, 9 -> 525700L, 10 -> 525700L)

  /** A mutant of the bond whose Refresh takes its bounty (10000000 nanoERG) at any height. */
  private def anyHeightRefresh(w: W): Contract = bondWithout(w,
    "(if (refresh) (if (height >= maturity) 10000000L else 0L) else CONST_RECORD_BOUNTY)" -> "(if (refresh) 10000000L else CONST_RECORD_BOUNTY)")

  // The Bond closes this route: no Refresh takes nanoERG before maturity, so the policy needs no allowance for a
  // long bond and accepts the fill. With a bounty at any height the route signs: outlay 1.101 ERG, recovery 0.89 ERG.
  property("Refresh route: the zero-margin fill of a long ERG-only bond is accepted, and no pre-maturity Refresh can tip it") {
    withCtx { ctx =>
      val w = refreshWorld(ctx, 1400000000L)
      val policy = fiMarket(w).policy
      val f = fillOf(w, guard = fiMarket(w).guard)
      val offer = offerOf(w, policy, maxBlocks = 1000000L)
      val fill = ok(executor(ctx), offerFillTx(f, offer, policy = policy, data = Seq(oracle(ctx, w.calm, f.height))))
      val bond = spendOutput(fill, 1)
      val due = w.start + 525700
      // At zero margin it is not recordable. The 0.01 ERG refresh bounty that tipped it is refused before maturity;
      // the value-preserving Refresh signs and leaves it unrecordable.
      no(executor(ctx), recordTx(w, bond, due, 0L))
      val rh = w.start + 525601
      no(executor(ctx), refreshTx(w, bond, rh, next = bond.toUTXO.subValue(Bounty).setCreationHeight(rh - 60)))
      val kept = spendOutput(ok(executor(ctx), refreshTx(w, bond, rh)), 0)
      kept.value shouldBe bond.value
      no(executor(ctx), recordTx(w, kept, due, 0L))
      // Under the mutant bond (the bounty at any height) the chain still signs, at the lender's cost.
      val loose = inputAt(bond.toUTXO.setContract(anyHeightRefresh(w)), ctx, 0, "cd" * 32)
      val refreshed = spendOutput(ok(executor(ctx), refreshTx(w, loose, rh, next = loose.toUTXO.subValue(Bounty).setCreationHeight(rh - 60))), 0)
      val rec = ok(executor(ctx), recordTx(w, refreshed, due, 0L, next = recorded(w, refreshed, due, 0L).subValue(Bounty500)))
      val liq = ok(executor(ctx), fiLiquidateTx(w, spendOutput(rec, 0), due + grace))
      val paid = outlay(w, offer, fill, 3, w.calm)
      val got = spendOutput(liq, 0).value
      println(s"RECORDBOUNTY refresh|lender outlay=$paid|lender recovers=$got")
      got should be < paid
    }
  }

  property("Record allowance: who needs it and how much, at one nanoERG either side, in both markets") {
    withCtx { ctx =>
      def fills(w: W, price: Long, maxBlocks: Long = 100000L): Unit = {
        val s = ok(executor(ctx), floorFill(w, fiMarket(w).policy, price, maxBlocks))
        println(s"RECORDBOUNTY cost|${w.kind}|offer fill under the real policy and guard=${s.getCost}")
      }
      def refuses(w: W, price: Long, maxBlocks: Long = 100000L): Unit = no(executor(ctx), floorFill(w, fiMarket(w).policy, price, maxBlocks))
      // Nothing to take: nanoERG at the 0.001 ERG minimum beside SigUSD (takeable 0) fills at floor x R + reserve.
      fills(ergWorld(ctx, 1000000L, 350L, 13000L), 400000000L)
      // An ERG-for-ERG bond of 2000 blocks can never be recorded: floor x R + reserve exactly fills, a nanoERG less does not.
      fills(ergWorld(ctx, 1400000000L, 0L, 13000L), 600000000L)
      refuses(ergWorld(ctx, 1399999999L, 0L, 13000L), 600000000L)
      // The same bond living 600000 blocks: no pre-maturity Refresh can tip it, so it needs no allowance
      // either: floor x R + reserve exactly fills, a nanoERG less does not.
      fills(refreshWorld(ctx, 1400000000L, 13000L), 600000000L, 1000000L)
      refuses(refreshWorld(ctx, 1399999999L, 13000L), 600000000L, 1000000L)
      // ERG bond holding SigUSD: 0.5 ERG more. 200 raw SigUSD at 0.4 ERG/USD and 1.1 ERG cover 130% + 0.1 + 0.5.
      fills(ergWorld(ctx, 1100000000L, 200L, 13000L), 400000000L)
      refuses(ergWorld(ctx, 1099999999L, 200L, 13000L), 400000000L)
      // SigUSD bond with ERG collateral: $2 at 0.5 ERG/USD is 1 ERG; 1.3 + 0.1 + 0.5 = 1.9 ERG.
      fills(usdWorld(ctx, 1900000000L, 13000L), 500000000L)
      refuses(usdWorld(ctx, 1899999999L, 13000L), 500000000L)
      ok(executor(ctx), floorFill(usdWorld(ctx, 1400000000L, 13000L), noTakeable(usdWorld(ctx, 1400000000L, 13000L)), 500000000L))
    }
  }

  property("Record allowance, existing bond: the offer buys a price-dependent unit only above floor x R + 500000000 nanoERG") {
    withCtx { ctx =>
      def buy(erg: Long, policy: W => Contract): Tx = {
        val w = ergWorld(ctx, erg, 200L, 13000L)
        val f = fillOf(w, guard = fiMarket(w).guard)
        val state = spendOutput(ok(lender(ctx), fiFillTx(f, data = Seq(oracle(ctx, 400000000L, f.height)))), 1)
        val h = f.height + 1
        val p = policy(w)
        buyTx(w, f.orderIn.bytes, state, offerOf(w, p), 850000000L, h, policy = p, data = Seq(oracle(ctx, 400000000L, h)))
      }
      // No reserve on this path: 1.3 ERG + 0.5 ERG of cover, 1 ERG of nanoERG beside the $2 of SigUSD.
      ok(executor(ctx), buy(1000000000L, w => fiMarket(w).policy))
      no(executor(ctx), buy(999999999L, w => fiMarket(w).policy))
      no(executor(ctx), buy(600000000L, w => fiMarket(w).policy))
      ok(executor(ctx), buy(600000000L, noTakeable))
    }
  }

  // ═══ THE FIRST COUPON'S FILL-TIME FLOOR ═══════════════════════════════════

  // Without the floor this signs: a coupon order with first offset 8, started 8 back and missed 2 blocks after it falls
  // due, filled and liquidated 2 blocks later. The grace of a coupon bond is now at least 30 blocks, or the whole of a
  // shorter period: here first offset, period and grace are 8, missed 8 blocks after the fill.
  property("first coupon: an order whose first coupon is missed under 30 blocks from the fill is refused; without the 30-block floor it fills") {
    withCtx { ctx =>
      val h = fillHeight(world(ctx))
      val w = withTerms(startedAt(world(ctx), h - 8), 12 -> 0L, 9 -> 8L, 10 -> 8L, 11 -> 8L)
      no(lender(ctx), fiFillTx(fillOf(w)))
      val loose = FiStandardMarketSpecBase.orderFor(ctx, w.bond, repaymentBytes(w),
        "firstMissed >= HEIGHT.toLong + 30L" -> "firstMissed > HEIGHT.toLong + 1L")
      val bond = spendOutput(ok(lender(ctx), fiFillTx(fillOf(w, orderScript = loose))), 1)
      // What the floor prevents: that bond is liquidatable 8 blocks after its fill.
      no(executor(ctx), fiLiquidateTx(w, bond, h + 7))
      ok(executor(ctx), fiLiquidateTx(w, bond, h + 8))
      // The honest boundary: missed 30 blocks after the fill.
      val short = withTerms(w, 10 -> 20L, 11 -> 20L)
      ok(lender(ctx), fiFillTx(fillOf(withTerm(short, 9, 18L))))
      no(lender(ctx), fiFillTx(fillOf(withTerm(short, 9, 17L))))
    }
  }
}
