package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import sigma.Colls
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

import scala.collection.JavaConverters._

/**
 * What coupons are worth to the contracts that price and sell a bond unit: the lend offer's price limit on a new bond,
 * the purchase of a unit whose pot holds an uncollected coupon (from a ZC sale order and from a ZC priced ask), and
 * the ZC yield pricing expression on an FI unit. Also what becomes of a listing that a purchase re-creates in the
 * seller's name with the coupon.
 */
class FiStandardCouponsOnSaleSpec extends AnyPropSpec with FiStandardMarketSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val kinds = Seq[Kind](TokenBond, ErgBond)

  // ═══ THE LEND OFFER'S PRICE LIMIT ══════════════════════════════════════════

  property("lend offer at 0 bps: a new ERG bond with coupons fills up to a cost, fee included, of its repayment; at par it does not, whatever the coupons") {
    withCtx { ctx =>
      // Repays 4 ERG, lends 3 ERG, 3 coupons of 0.1 ERG.
      val base = world(ctx, ErgBond)
      val fee = OTerms().batcherFee
      ok(executor(ctx), offerFillTx(fillOf(base), fiOffer(base)))
      // The most the offer pays is the repayment less its batcher fee, to the nanoERG (R5(9), the discount, is 0).
      val edge = withTerm(base, 1, base.terms(0) - fee)
      ok(executor(ctx), offerFillTx(fillOf(edge), fiOffer(edge)))
      val over = withTerm(base, 1, base.terms(0) - fee + 1L)
      no(executor(ctx), offerFillTx(fillOf(over), fiOffer(over)))
      // At par (lends 4 ERG, repays 4 ERG, all interest in the coupons) it is refused, and ten times the coupon
      // (3 x 1 ERG) moves neither refusal.
      val par = withTerm(base, 1, base.terms(0))
      no(executor(ctx), offerFillTx(fillOf(par), fiOffer(par)))
      val rich = withTerm(par, 7, 1000000000L)
      no(executor(ctx), offerFillTx(fillOf(rich), fiOffer(rich)))
      val richOver = withTerm(over, 7, 1000000000L)
      no(executor(ctx), offerFillTx(fillOf(richOver), fiOffer(richOver)))
      // The price limit alone refuses: the yield test counts the coupons, 0.3 ERG here, and without the limit the same
      // offer fills the par bond, its cost of 4.1 ERG under the 4.3 ERG the bond pays.
      val unlimited = FiStandardMarketSpecBase.offerFor(ctx, Array.emptyByteArray, fiMarket(par).order, fi(ctx).ergBond,
        "borrower(0).toBigInt * (10000L.toBigInt - terms(9).toBigInt) &&" -> "cost.toBigInt * 10000L.toBigInt &&")
      ok(executor(ctx), offerFillTx(fillOf(par), fiOffer(par).setContract(unlimited)))
      // Without coupons that offer refuses it: the yield test is then the repayment's alone.
      val few = withTerm(par, 7, 1L)
      no(executor(ctx), offerFillTx(fillOf(few), fiOffer(few).setContract(unlimited)))
    }
  }

  // ═══ A UNIT SOLD WHILE ITS POT HOLDS A COUPON ═════════════════════════════

  /** The ZC yield pricing expression compiled with the FI bond of `w` in place of the ZC bond. */
  private def fiYield(w: W): Contract = FiStandardSpecBase.synchronized {
    Contract.fromErgoContract(w.ctx.compileContract(ConstantsBuilder.create()
      .item("CONST_REPAYMENT_TOKEN", Colls.fromArray(repaymentBytes(w)))
      .item("CONST_BOND_HASH", Colls.fromArray(w.bond.hashedPropBytes)).build(),
      ScriptGenerator.mkScript("bonds/policies/ZC_Standard_YieldAsk_Pricing")))
  }

  /** A flat 20% line from `from` to `from` + 200 on a ZC priced ask of one unit, sold by `other`. */
  private def pricedBox(w: W, asset: org.ergoplatform.sdk.ErgoId, pricing: Contract, from: Int): UTXO =
    UTXO(marketOf(w.ctx, w.kind).pricedAsk, minBox, Seq(Token(asset, 1L)),
      Seq(bytesValue(hashOf(otherTree(w.ctx))),
        longsValue(1L, 1000000000L, 1L, w.maturity + 100L, 1L, from.toLong, 2000L, from + 200L, 2000L),
        bytesValue(pricing.hashedValueBytes), bytesValue(asset.getBytes)), Some(from + 80))

  /** What that line asks at `h`, on the repayment of `w` alone. */
  private def yieldPrice(w: W, h: Int): Long = {
    val year = BigInt(2628000000L)
    val span = BigInt(200)
    val num = BigInt(w.repayment) * year * span
    val den = year * span + BigInt(2000L) * span * (w.maturity - h)
    ((num + den - 1) / den).toLong
  }

  /** A listing of the unit by `other`: its input, the price it asks, and the data inputs a purchase shows it. */
  private case class Listing(box: UTXO, ask: InputUTXO, price: Long, data: Seq[InputUTXO])

  private def saleOrder(w: W, bond: InputUTXO, h: Int): Listing = {
    val price = unitPrice(w)
    val box = saleBox(w, bondAsset, price).setCreationHeight(h - 20)
    Listing(box, inputAt(box, w.ctx, 2).withCtxVar(0.toByte, ErgoValue.of(0)), price, Seq.empty)
  }

  private def pricedAsk(w: W, bond: InputUTXO, h: Int): Listing = {
    val pricing = fiYield(w)
    val box = pricedBox(w, bondAsset, pricing, h - 100)
    val in = inputAt(box, w.ctx, 2).withCtxVar(0.toByte, ErgoValue.of(0))
      .withCtxVar(2.toByte, liqVar(pricing)).withCtxVar(3.toByte, ErgoValue.of(0))
    Listing(box, in, yieldPrice(w, h), Seq(bond))
  }

  private def paidIn(w: W, out: org.ergoplatform.appkit.InputBox): Long =
    if (w.erg) out.getValue else out.getTokens.get(0).getValue

  for (kind <- kinds; (name, list) <- Seq[(String, (W, InputUTXO, Int) => Listing)](
    "ZC sale order" -> saleOrder _, "ZC priced ask" -> pricedAsk _)) {
    property(s"$name ($kind): a purchase cannot take the pot's uncollected coupon; the buyer claims it afterwards with the unit, and the seller gets the price alone") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        // Coupon 0 (0.1 ERG, or 20 raw SigUSD) is paid into the pot and not yet claimed.
        val paidTx = ok(borrower(ctx), payTx(w, fiIn(w, fiBox(w)), w.due(0) - 10))
        val bond = spendOutput(paidTx, 0)
        val pot = spendOutput(paidTx, 1)
        uncollected(w, pot) shouldBe w.coupon
        val h = w.due(0) + 50
        val l = list(w, bond, h)
        val pay = payoutBox(w, l.ask.id, l.price)
        val unitToKey = UTXO(contractOf(me), minBox, Seq(Token(bondAsset, 1L)))
        def funds = wallet(ctx, me, 7, h - 5, if (w.erg) Seq.empty else Seq(Token(SigUSD, 5000L)), 10L * Parameters.OneErg)

        // The purchase to the buyer's key signs without the pot; the seller is paid the price.
        val bought = ok(me, txAt(ctx, h, Seq(l.ask, funds), Seq(pay, unitToKey), me.getAddress, l.data))
        paidIn(w, bought.getOutputsToSpend.get(0)) shouldBe l.price
        // One raw unit less to the seller is refused.
        no(me, txAt(ctx, h, Seq(l.ask, funds), Seq(payoutBox(w, l.ask.id, l.price - 1L), unitToKey), me.getAddress, l.data))

        // The same purchase claiming the pot beside it: the unit's home is the listing, and nothing at its script
        // holds the unit afterwards.
        poolRefuses(me, w, pot)(p => txAt(ctx, h, Seq(l.ask, p, funds), Seq(pay, unitToKey, claimedPot(p, 1L)),
          me.getAddress, Seq(bond)))

        // Nor can the buyer re-list the unit to itself in the purchase, with the coupon: the home's R4 must be kept,
        // and the listing's is the seller.
        def relisted(owner: Contract) = l.box.copy(creationHeight = None)
          .setValue(l.box.value + payoutErg(pot))
          .setTokens(Token(bondAsset, 1L) +: (if (w.erg) Seq.empty
            else Seq(Token(SigUSD, w.coupon))): _*)
          .withRegNum(4, bytesValue(hashOf(owner)))
        def relisting(owner: Contract)(p: InputUTXO): Tx = txAt(ctx, h, Seq(l.ask, p, funds),
          Seq(pay, relisted(owner), claimedPot(p, 1L)), me.getAddress, Seq(bond))
        poolRefuses(me, w, pot)(relisting(contractOf(me)))
        // Re-listed in the seller's name it signs: the sender has paid the price and holds no unit, and the whole
        // coupon sits in a listing of the seller's.
        ok(me, relisting(otherTree(ctx))(pot))

        // Afterwards the buyer's key box holds the unit and claims the whole coupon from the pot.
        val mine = spendOutput(bought, 1)
        val claim = ok(me, potClaimTx(w, pot, Seq(bond), h + 1, home = mine, by = me,
          extraIns = Seq(wallet(ctx, me, 9, h)),
          outs = Seq(UTXO(contractOf(me), minBox, mine.tokens),
            UTXO(contractOf(me), if (w.erg) w.coupon else minBox,
              if (w.erg) Seq.empty else Seq(Token(SigUSD, w.coupon))))))
        paidIn(w, claim.getOutputsToSpend.get(2)) shouldBe w.coupon
        uncollected(w, spendOutput(claim, 0)) shouldBe 0L
      }
    }
  }

  private def payoutErg(pot: InputUTXO): Long = pot.value - math.min(pot.value, FiStandardSpecBase.PotFloor)

  // ═══ RE-LISTED IN THE SELLER'S NAME ═══════════════════════════════════════

  /** What the outputs of `s` at the key of `p` hold in all, change included. */
  private case class Held(erg: Long, usd: Long, units: Long)
  private def held(s: SignedTransaction, p: ErgoProver): Held = {
    val outs = s.getOutputsToSpend.asScala.filter(_.getErgoTree == contractOf(p).ergoTree)
    def sum(id: ErgoId): Long = outs.flatMap(_.getTokens.asScala).filter(_.getId == id).map(_.getValue.longValue).sum
    Held(outs.map(_.getValue.longValue).sum, sum(SigUSD), sum(bondAsset))
  }

  /**
   * `other`'s listing of the unit, bought by a stranger (`executor`) who puts the unit back into a listing with the same
   * terms, `other`'s hash in R4 included, and claims coupon 0 into it. `first` is the listing before the purchase, `again`
   * the one after it.
   */
  private case class Relisted(w: W, priced: Boolean, bond: InputUTXO, first: InputUTXO, again: InputUTXO, h: Int) {
    val ctx: BlockchainContext = w.ctx
    val expiry: Int = again.parseCollReg[Long](1)(3).toInt
    /** The whole coupon: the nanoERG, or the raw SigUSD, that the second listing holds and the first did not. */
    val coupon: Long = w.coupon

    private def armed(b: InputUTXO): InputUTXO = {
      val a = b.withCtxVar(0.toByte, ErgoValue.of(0))
      if (priced) a.withCtxVar(2.toByte, liqVar(fiYield(w))).withCtxVar(3.toByte, ErgoValue.of(0)) else a
    }
    private def price(at: Int): Long = if (priced) yieldPrice(w, at) else unitPrice(w)
    private def funds(p: ErgoProver, at: Int): InputUTXO =
      wallet(ctx, p, 8, at - 5, if (w.erg) Seq.empty else Seq(Token(SigUSD, 5000L)), 10L * Parameters.OneErg)

    /** `by` pays the price and takes the unit; whatever else the listing holds is `by`'s change. */
    def fill(b: InputUTXO, by: ErgoProver, at: Int): Tx = txAt(ctx, at, Seq(armed(b), funds(by, at)),
      Seq(payoutBox(w, b.id, price(at)), UTXO(contractOf(by), minBox, Seq(Token(bondAsset, 1L)))), by.getAddress,
      if (priced) Seq(bond) else Seq.empty)
    /** `by` returns the listing's tokens to the seller with 1000000 nanoERG; the rest of its nanoERG is `by`'s change. */
    def refund(b: InputUTXO, by: ErgoProver, at: Int): Tx = txAt(ctx, at,
      Seq(b.withCtxVar(0.toByte, ErgoValue.of(0)), funds(by, at)),
      Seq(UTXO(otherTree(ctx), minBox, b.tokens, Seq(bytesValue(b.id.getBytes)))), by.getAddress)
    /** `by` spends the listing beside a key box of its own and takes all of it. */
    def take(b: InputUTXO, by: ErgoProver, at: Int): Tx = txAt(ctx, at,
      Seq(b.withCtxVar(0.toByte, ErgoValue.of(0)), wallet(ctx, by, 9, at - 5)),
      Seq(UTXO(contractOf(by), b.value, b.tokens)), by.getAddress)
  }

  private def relist(ctx: BlockchainContext, kind: Kind, priced: Boolean): Relisted = {
    val w = world(ctx, kind)
    val stranger = executor(ctx)
    val paidTx = ok(borrower(ctx), payTx(w, fiIn(w, fiBox(w)), w.due(0) - 10))
    def only(s: SignedTransaction, c: Contract): InputUTXO = {
      val at = s.getOutputsToSpend.asScala.indices.filter(i => s.getOutputsToSpend.get(i).getErgoTree == c.ergoTree)
      at.size shouldBe 1
      spendOutput(s, at.head)
    }
    val bond = only(paidTx, w.bond)
    val pot = only(paidTx, fi(ctx).couponVault)
    val h = w.due(0) + 50
    val l = if (priced) pricedAsk(w, bond, h) else saleOrder(w, bond, h)
    val next = l.box.copy(creationHeight = None).setValue(l.box.value + payoutErg(pot))
      .setTokens(Token(bondAsset, 1L) +: (if (w.erg) Seq.empty else Seq(Token(SigUSD, w.coupon))): _*)
    val funds = wallet(ctx, stranger, 7, h - 5, if (w.erg) Seq.empty else Seq(Token(SigUSD, 5000L)), 10L * Parameters.OneErg)
    val s = ok(stranger, txAt(ctx, h, Seq(l.ask, pot, funds), Seq(payoutBox(w, l.ask.id, l.price), next, claimedPot(pot, 1L)),
      stranger.getAddress, Seq(bond)))
    // The seller has the price, and the stranger is out of pocket by all of it and the miner fee, with no unit.
    val (sold, left) = (held(s, other(ctx)), held(s, stranger))
    (if (w.erg) sold.erg else sold.usd) shouldBe l.price
    left.units shouldBe 0L
    if (w.erg) left.erg shouldBe funds.value - l.price - Parameters.MinFee
    else left.usd shouldBe 5000L - l.price
    val again = only(s, l.box.contract)
    again.value shouldBe l.box.value + (if (w.erg) w.coupon else 0L)
    Relisted(w, priced, bond, l.ask.setCtxVars(), again, h)
  }

  for (kind <- kinds; priced <- Seq(false, true)) {
    val lead = s"${if (priced) "ZC priced ask" else "ZC sale order"} ($kind): a stranger who pays the price and re-lists in the " +
      "seller's name with the coupon loses the price: "

    property(lead + (if (kind == ErgBond) "a later buyer at the price gets the unit and the coupon"
      else "no later buyer can fill the listing, which now holds two tokens")) {
      withCtx { ctx =>
        val r = relist(ctx, kind, priced)
        val later = lender(ctx)
        // The listing as it was before the purchase fills at the same height.
        val plain = held(ok(later, r.fill(r.first, later, r.h + 5)), later)
        if (r.w.erg) {
          val got = held(ok(later, r.fill(r.again, later, r.h + 5)), later)
          got.units shouldBe 1L
          got.erg - plain.erg shouldBe r.coupon
        } else no(later, r.fill(r.again, later, r.h + 5))
      }
    }

    property(lead + (if (kind == ErgBond) "whoever refunds the expired listing keeps the coupon's nanoERG, and the seller gets the unit"
      else "the expired listing, holding two tokens, can be refunded by nobody")) {
      withCtx { ctx =>
        val r = relist(ctx, kind, priced)
        val later = lender(ctx)
        // The listing as it was before the purchase is refunded at the same height.
        val plain = held(ok(later, r.refund(r.first, later, r.expiry)), later)
        if (r.w.erg) {
          val s = ok(later, r.refund(r.again, later, r.expiry))
          held(s, later).erg - plain.erg shouldBe r.coupon
          held(s, other(ctx)) shouldBe Held(minBox, 0L, 1L)
        } else no(later, r.refund(r.again, later, r.expiry))
      }
    }

    property(lead + "the seller cancels it, before or after expiry, and gets the unit and the whole coupon") {
      withCtx { ctx =>
        val r = relist(ctx, kind, priced)
        Seq(r.h + 5, r.expiry + 1).foreach { at =>
          held(ok(other(ctx), r.take(r.again, other(ctx), at)), other(ctx)) shouldBe
            Held(r.first.value + (if (r.w.erg) r.coupon else 0L) + slack - Parameters.MinFee, if (r.w.erg) 0L else r.coupon, 1L)
        }
      }
    }

    property(lead + "a third party cannot take the listing; the same transaction signs for the seller") {
      withCtx { ctx =>
        val r = relist(ctx, kind, priced)
        no(lender(ctx), r.take(r.again, lender(ctx), r.h + 5))
        ok(other(ctx), r.take(r.again, other(ctx), r.h + 5))
      }
    }
  }

  // ═══ THE ZC YIELD PRICING EXPRESSION ══════════════════════════════════════

  for (kind <- kinds) property(s"ZC yield pricing ($kind): compiled against the FI bond it prices a unit on the repayment alone, coupons unpaid or waiting in the pot; the stock expression refuses the FI bond") {
    withCtx { ctx =>
      val w = world(ctx, kind)
      val unpaid = fiIn(w, fiBox(w))
      val paidTx = ok(borrower(ctx), payTx(w, unpaid, w.due(0) - 10))
      val paid = spendOutput(paidTx, 0)
      val h = w.due(0) + 50
      val compiled = fiYield(w)
      val owed = yieldPrice(w, h)
      owed should be < w.repayment
      def buy(pricing: Contract, state: InputUTXO, price: Long): Tx = {
        val in = inputAt(pricedBox(w, bondAsset, pricing, h - 100), ctx, 2).withCtxVar(0.toByte, ErgoValue.of(0))
          .withCtxVar(2.toByte, liqVar(pricing)).withCtxVar(3.toByte, ErgoValue.of(0))
        val funds = wallet(ctx, executor(ctx), 7, h - 5, if (w.erg) Seq.empty else Seq(Token(SigUSD, 5000L)),
          10L * Parameters.OneErg)
        txAt(ctx, h, Seq(in, funds), Seq(payoutBox(w, in.id, price),
          UTXO(contractOf(executor(ctx)), minBox, Seq(Token(bondAsset, 1L)))), executor(ctx).getAddress, Seq(state))
      }
      // No coupon paid, then one paid and unclaimed: the same price, to the raw unit.
      Seq(unpaid, paid).foreach { state =>
        ok(executor(ctx), buy(compiled, state, owed))
        no(executor(ctx), buy(compiled, state, owed - 1L))
      }
      // The stock expression pins the ZC bond, so it refuses the FI bond, here at twice the repayment.
      val stock = marketOf(ctx, kind).yieldPricing
      no(executor(ctx), buy(stock, paid, w.repayment * 2L))
    }
  }
}
