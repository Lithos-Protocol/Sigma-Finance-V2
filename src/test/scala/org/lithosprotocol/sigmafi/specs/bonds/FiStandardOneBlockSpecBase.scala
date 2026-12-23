package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

import scala.util.Try

/**
 * Several transactions in one block. A data input shows a box as it was at the start of the block or as a transaction of the
 * block made it, also when it was spent since, so a purchase or a claim may be shown an older state of a bond or a pot. The
 * harness, like the node, does not check that a data input is unspent.
 *
 * `blocks` gives every sequence of up to `depth` transactions on one bond, its pot and its unit inside one block. `offerCells`
 * and `askCells` then try a purchase of the unit with every bond and pot state of that block shown, and measure each accepted
 * one against what the unit really holds afterwards.
 */
trait FiStandardOneBlockSpecBase extends FiStandardPricingSpecBase with FiStandardSharesSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  /** One block at `h`: the state it began with, the bonds and pots seen in it, the state now, and the settlement if any. */
  protected case class Block(first: Live, now: Live, bonds: Seq[InputUTXO], pots: Seq[InputUTXO], settled: Option[InputUTXO], done: Seq[String], h: Int,
                             least: Long = -1L) {
    /** The least the unit held above the repayment since it last moved: what a listing of it must fetch. */
    def floor: Long = if (least < 0L) worth(this) else least
    def since(claimed: Boolean): Block = copy(least = if (claimed) worth(this) else math.min(least, worth(this)))
  }
  protected def open(l: Live, h: Int): Block = Block(l, l, Seq(l.bond), l.pot.toSeq, None, Nil, h).since(claimed = true)

  protected def signed(p: ErgoProver, t: => Tx): Option[SignedTransaction] = Try(ok(p, t)).toOption

  /** Every output a borrower or a seller can backdate is stamped as low as the scripts and the node allow. */
  protected def steps(b: Block): Seq[Block] = if (b.settled.nonEmpty) Nil else {
    val (l, w, ctx, h) = (b.now, b.now.w, b.now.w.ctx, b.h)
    def low(ins: Seq[InputUTXO]): Int = math.max(w.start, ins.map(stampOf).max)
    def moved(name: String, bond: InputUTXO, pot: Option[InputUTXO]): Block =
      b.copy(now = l.copy(bond = bond, pot = pot, at = h), bonds = b.bonds :+ bond, pots = b.pots ++ pot.filterNot(p => l.pot.exists(_.id == p.id)), done = b.done :+ name).since(claimed = false)
    def rec(k: Long): Option[Block] = {
      val next = recorded(w, l.bond, h, k).subValue(FiStandardSpecBase.RecordBounty).setCreationHeight(low(Seq(l.bond)))
      signed(executor(ctx), txAt(ctx, h, Seq(vars(l.bond, Seq(6 -> int(0), 8 -> covVar(w.covenant))), wallet(ctx, executor(ctx), 7, w.start)),
        Seq(next), executor(ctx).getAddress, Seq(oracle(ctx, w.slump, h - 5)))).map(s => moved("Record", spendOutput(s, 0), l.pot))
    }
    val pay = {
      val at = math.max(h - 15, low(l.bond +: l.pot.toSeq))
      val pot = l.pot.map(p => potNext(w, p, w.coupon)).getOrElse(potBox(w, nft = l.bond.id, asset = l.asset)).setCreationHeight(at)
      signed(borrower(ctx), payTx(w, l.bond, h, next = paid(w, l.bond, h).setCreationHeight(at), pot = pot, payerCreated = w.start, pots = l.pot.toSeq))
        .map(s => moved("Pay", spendOutput(s, 0), Some(spendOutput(s, 1))))
    }
    val cured1 = signed(borrower(ctx), txAt(ctx, h, Seq(vars(l.bond, Seq(7 -> int(0), 8 -> covVar(w.covenant))), wallet(ctx, borrower(ctx), 6, w.start, borrowerFunds)),
      Seq(cured(w, l.bond, h).setCreationHeight(low(Seq(l.bond)))), borrower(ctx).getAddress, Seq(oracle(ctx, w.slump, h - 5))))
      .map(s => moved("Cure", spendOutput(s, 0), l.pot))
    val grown = signed(borrower(ctx), recollatTx(w, l.bond, h, next = regrown(w, l.bond, h).setCreationHeight(low(Seq(l.bond))), payerCreated = w.start))
      .map(s => moved("Recollateralize", spendOutput(s, 0), l.pot))
    // The claim, shown each state of the bond in turn; the unit comes out stamped as low as the pot allows.
    val claims = l.pot.toSeq.flatMap(p => b.bonds.flatMap { shown =>
      signed(lender(ctx), potClaimTx(w, p, Seq(shown), h, home = l.unit, potOut = claimedPot(p, r9(shown)(3)).setCreationHeight(math.max(h - 15, low(Seq(p, l.unit)))),
        outs = Seq(UTXO(contractOf(lender(ctx)), minBox, l.unit.tokens).setCreationHeight(low(Seq(p, l.unit)))), extraIns = Seq(wallet(ctx, lender(ctx), 9, w.start))))
        .map { s =>
          val q = spendOutput(s, 0)
          b.copy(now = l.copy(pot = Some(q), unit = spendOutput(s, 1), at = h), pots = b.pots :+ q,
            done = b.done :+ (if (shown.id == l.bond.id) "Claim" else s"Claim shown paid=${r9(shown)(3)}")).since(claimed = true)
        }
    })
    val gone = signed(borrower(ctx), fiRepayTx(w, l.bond, h, pots = l.pot.toSeq, payerCreated = w.start))
      .map(s => b.copy(settled = Some(spendOutput(s, 0)), done = b.done :+ "Repay").since(claimed = false))
    pay.toSeq ++ (0L until 3L).flatMap(rec) ++ cured1 ++ grown ++ claims ++ gone
  }

  protected def heldIn(l: Live): Long = l.pot.map(uncollected(l.w, _)).getOrElse(0L)
  protected def owedIn(l: Live, s: InputUTXO): Long = if (l.w.erg) s.value - batchingFee else sigUsd(s.tokens)

  /** Coupons, in raw coin, the buyer of the unit still gets after `b`: in the pot, and unpaid; or the settlement above the repayment. */
  protected def couponsLeft(b: Block): Long = b.settled match {
    case Some(s) => owedIn(b.now, s) - b.now.w.repayment
    case None => heldIn(b.now) + b.now.w.coupon * (b.now.w.terms(8) - b.now.paid)
  }
  /** What the unit holds above the repayment at `b.h`: collectable coupons and accrued interest. */
  protected def worth(b: Block): Long = b.settled match {
    case Some(s) => owedIn(b.now, s) - b.now.w.repayment
    case None => heldIn(b.now) + accruedOn(b.now.bond, b.h)
  }

  protected case class Tally(var refused: Int = 0, var fine: Int = 0, var bad: Seq[String] = Nil)

  /** Every purchase by the offer: each bond state shown, no pot spent, and each claim of the pot inside it. */
  protected def offerCells(b: Block, contract: Contract, t: Tally): Unit = {
    val (l, w, ctx) = (b.now, b.now.w, b.now.w.ctx)
    val sale = keySale(l, stampOf(l.unit))
    val offer = offerOf(w, contract = contract)
    val all = b.bonds.distinct
    for (shown <- all) {
      val x = l.copy(bond = shown)
      def tryOne(inside: Option[(InputUTXO, Seq[InputUTXO], Long)]): Unit = {
        val tx = inside match {
          case None => offerBuys(x, offer, b.h, topOf(w), Nil, sale = sale)
          case Some((p, data, n)) => offerBuys(x, offer, b.h, topOf(w), data, sale = sale, extraIns = Seq(p), extraOuts = Seq(claimedPot(p, n)))
        }
        if (signed(other(ctx), tx).isEmpty) t.refused += 1
        else {
          val after = inside.map { case (p, _, n) => b.copy(now = l.copy(pot = Some(inputAt(claimedPot(p, n).setCreationHeight(b.h), ctx, 13)))) }.getOrElse(b)
          val counted = w.coupon * (w.terms(8) - r9(shown)(3))
          val short = counted - couponsLeft(after)
          // After a settlement only the interest to date is left; the cap makes the buyer whole, so compare the whole amounts there.
          val harmed = if (b.settled.nonEmpty) owedIn(l, b.settled.get) < w.repayment else short > 0L
          if (harmed) t.bad :+= s"${b.done.mkString(", ")}|shown paid=${r9(shown)(3)}${if (inside.nonEmpty) ", pot claimed inside" else ""}|counted $counted, left ${couponsLeft(after)}"
          else t.fine += 1
        }
      }
      tryOne(None)
      if (b.settled.isEmpty) l.pot.foreach { p =>
        if (r9(shown)(3) > 0L) tryOne(Some((p, Nil, r9(shown)(3))))
        else all.filter(r9(_)(3) > 0L).foreach(d => tryOne(Some((p, Seq(d), r9(d)(3)))))
      }
    }
  }

  /** Every purchase from the priced ask: each bond state with each pot state, at the least price it takes for them. */
  protected def askCells(b: Block, pricing: Contract, t: Tally): Unit = {
    val (l, w, ctx) = (b.now, b.now.w, b.now.w.ctx)
    val clean = cleanOf(w)
    val box = askBox(l, clean, pricing = pricing).setCreationHeight(stampOf(l.unit))
    val floor = b.floor
    for (shown <- b.bonds.distinct; pot <- (if (r9(shown)(3) == 0L) Seq(None) else b.pots.distinct.map(Option(_)))) {
      val part = accruedOn(shown, b.h) + pot.map(p => w.coupon * math.max(0L, r9(shown)(3) - claimedOf(p))).getOrElse(0L)
      def at(p: Long): Boolean = signed(executor(ctx), buy(l, b.h, p, data = shown +: pot.toSeq, box = box, pricing = pricing)).nonEmpty
      // An ask that priced the pot by what it holds would take another price, so both are tried.
      val byHeld = accruedOn(shown, b.h) + pot.map(p => if (claimedOf(p) < r9(shown)(3)) uncollected(w, p) else 0L).getOrElse(0L)
      Seq(byHeld, part).distinct.sorted.find(x => at(clean + x)) match {
        case None => t.refused += 1
        case Some(charged) =>
          val who = s"${b.done.mkString(", ")}|bond paid=${r9(shown)(3)}, pot ${pot.map(p => s"claimed=${claimedOf(p)} holds ${uncollected(w, p)}").getOrElse("none")}|charged $charged above clean, worth ${worth(b)}"
          if (charged > worth(b)) t.bad :+= s"$who|buyer loses ${charged - worth(b)}"
          else if (charged < floor) t.bad :+= s"$who|seller loses ${floor - charged}"
          else t.fine += 1
      }
    }
  }

  /** Borrower, holder, seller and batcher at once: whoever a transaction joining two flows needs. */
  protected def all(ctx: BlockchainContext): ErgoProver = Seq(1001L, 2002L, 3003L, 4004L)
    .foldLeft(ctx.newProverBuilder())((b, k) => b.withDLogSecret(java.math.BigInteger.valueOf(k))).build()

  /** One transaction: `ins` and `outs` of another flow in front, the offer's purchase behind, showing `shown` first. */
  protected def joinOffer(l: Live, h: Int, shown: InputUTXO, ins: Seq[InputUTXO], outs: Seq[UTXO], data: Seq[InputUTXO] = Nil,
                          burn: Seq[Token] = Nil, contract: Contract = null, stamp: Int = -1): Tx = {
    val (w, ctx, paid, n) = (l.w, l.w.ctx, topOf(l.w), outs.size)
    val offer = offerOf(w, contract = contract)
    val saleIn = inputAt(keySale(l, if (stamp < 0) w.start else stamp), ctx, 2)
    val in = offerIn(offer, ctx, null, n + 2).withCtxVar(2.toByte, int(ins.size)).withCtxVar(3.toByte, int(0)).withCtxVar(4.toByte, bytesValue(l.origin))
      .withCtxVar(5.toByte, int(n + 1)).withCtxVar(7.toByte, int(n))
    txAt(ctx, h, ins ++ Seq(saleIn, in) ++ gas(w), outs ++ Seq(payoutBox(w, saleIn.id, paid),
      offerDelivery(UTXO(lenderTree(ctx), minBox, Seq(Token(l.asset, 1L))), in.id), continuationOf(w, offer, in.id, ergOutOf(w, offer, paid, primary = false), paid)),
      executor(ctx).getAddress, shown +: data, burn)
  }
  /** The same in front of a purchase from the priced ask, at `price`. */
  protected def joinAsk(l: Live, h: Int, price: Long, ins: Seq[InputUTXO], outs: Seq[UTXO], data: Seq[InputUTXO], burn: Seq[Token] = Nil): Tx = {
    val (w, ctx, n) = (l.w, l.w.ctx, outs.size)
    val in = askInput(l, askBox(l).setCreationHeight(w.start), payout = n)
    txAt(ctx, h, ins ++ Seq(in, purse(w, executor(ctx), h)), outs ++ Seq(payoutBox(w, in.id, price), UTXO(contractOf(executor(ctx)), minBox, Seq(Token(l.asset, 1L)))),
      executor(ctx).getAddress, data, burn)
  }
  /** The parts of a path of the bond, to put in front of a purchase: inputs, outputs, burned tokens. */
  protected case class Part(name: String, ins: Seq[InputUTXO], outs: Seq[UTXO], burn: Seq[Token] = Nil, data: Seq[InputUTXO] = Nil)
  protected def payPart(l: Live, h: Int): Part = Part("Pay",
    Seq(vars(l.bond, Seq(4 -> int(0)))) ++ l.pot ++ Seq(wallet(l.w.ctx, borrower(l.w.ctx), 6, l.w.start, borrowerFunds)),
    Seq(paid(l.w, l.bond, h), l.pot.map(p => potNext(l.w, p, l.w.coupon)).getOrElse(potBox(l.w, nft = l.bond.id, asset = l.asset))))
  protected def repayPart(l: Live, h: Int, interest: Long = -1L): Part = Part("Repay",
    Seq(vars(l.bond, Seq(1 -> int(0), 2 -> int(1)))) ++ l.pot ++ Seq(wallet(l.w.ctx, borrower(l.w.ctx), 6, l.w.start, borrowerFunds)),
    Seq(onTop(paying(l.w, l.bond, l.w.repayment + (if (interest < 0L) accruedOn(l.bond, h) else interest)), l.pot.toSeq), returned(l.w, l.bond)), l.pot.map(_.tokens.head).toSeq)
  protected def growPart(l: Live, h: Int): Part = Part("Recollateralize",
    Seq(vars(l.bond, Seq(3 -> int(0))), wallet(l.w.ctx, borrower(l.w.ctx), 6, l.w.start, borrowerFunds)), Seq(regrown(l.w, l.bond, h)))
  protected def recordPart(l: Live, h: Int, k: Long): Part = Part("Record",
    Seq(vars(l.bond, Seq(6 -> int(0), 8 -> covVar(l.w.covenant))), wallet(l.w.ctx, executor(l.w.ctx), 7, l.w.start)),
    Seq(recorded(l.w, l.bond, h, k).subValue(FiStandardSpecBase.RecordBounty)), Nil, Seq(oracle(l.w.ctx, l.w.slump, h - 5)))
  protected def curePart(l: Live, h: Int): Part = Part("Cure",
    Seq(vars(l.bond, Seq(7 -> int(0), 8 -> covVar(l.w.covenant))), wallet(l.w.ctx, borrower(l.w.ctx), 6, l.w.start, borrowerFunds)),
    Seq(cured(l.w, l.bond, h)), Nil, Seq(oracle(l.w.ctx, l.w.slump, h - 5)))
  protected def liquidatePart(l: Live, h: Int): Part = Part("Liquidate",
    Seq(vars(l.bond, Seq(0 -> liqVar(fi(l.w.ctx).payout), 1 -> int(0)))) ++ l.pot, Seq(onTop(proceeds(l.w, l.bond), l.pot.toSeq)), l.pot.map(_.tokens.head).toSeq)

  protected def blocks(from: Block, depth: Int): Seq[Block] =
    from +: (if (depth == 0) Nil else steps(from).flatMap(blocks(_, depth - 1)))

  /** The states a block can begin with. */
  protected def starts(ctx: BlockchainContext, kind: Kind): Seq[(String, Block)] = {
    val w = world(ctx, kind)
    val fresh = born(w)
    val (d0, d1) = (dueOf(w, 0), dueOf(w, 1))
    val one = payAt(fresh, d0 - 100)
    val got = collect(one, d0 - 70)
    val long = withTerms(w, 11 -> w.terms(10), 12 -> 0L)
    val late = born(long)
    Seq("nothing paid, before the first due height" -> open(fresh, d0 - 80),
      "nothing paid, coupon 0 due" -> open(fresh, d0 + 5),
      "coupon 0 in the pot, coupon 1 payable ahead" -> open(one, d0 + 5),
      "coupon 0 in the pot, coupon 1 due" -> open(one, d1 + 5),
      "coupon 0 collected, coupon 1 due" -> open(got, d1 + 5),
      "breach open since 40 blocks, coupon 0 in the pot" -> open(breach(one, d0 + 5, 0L), d0 + 45),
      "grace of a whole period, nothing paid, coupons 0 and 1 payable" -> open(late, d0 + 5),
      "grace of a whole period, coupon 0 in the pot" -> open(payAt(late, d0 - 100), d1 + 5))
  }

  /** The state after a claim beside a Pay of the same block, shown the bond from before it, if one signs: the pot counts one coupon too few. */
  protected def undercounted(ctx: BlockchainContext, kind: Kind): (W, Live, Option[Block]) = {
    val w = withTerms(world(ctx, kind), 12 -> 0L)
    val one = payAt(born(w), dueOf(w, 0) - 100)
    val b = open(one, dueOf(w, 0) + 5)
    val done = steps(b).find(_.done == Seq("Pay")).toSeq.flatMap(steps).find(_.done == Seq("Pay", "Claim shown paid=1"))
    (w, one, done)
  }
}
