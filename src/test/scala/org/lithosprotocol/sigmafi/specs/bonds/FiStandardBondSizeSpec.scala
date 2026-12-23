package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}

/**
 * The bond's size over its life. The orders fill a bond of at most 4040 bytes and a Cure or a Recollateralize leaves at most
 * 4053, both without the box's 33-byte reference; the node allows 4096 with it. Collateral tokens here are 1 unit of tokens
 * anyone can mint, except the ERG bond's SigUSD.
 */
class FiStandardBondSizeSpec extends AnyPropSpec with FiStandardPricingSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardContractSet.{NoSizeBound, NoTopUpBound}

  /** Bytes of `v` in a Long register, and of a creation height. */
  private def r9Bytes(v: Long): Int = (1 to 10).find(n => BigInt(v) * 2 < (BigInt(1) << (7 * n))).get
  private def uBytes(v: Int): Int = (1 to 5).find(n => v.toLong < (1L << (7 * n))).get
  /** Bytes of the bond of `w` as it is filled, reference included. */
  private def bytesOf(w: W): Int = fiIn(w, fiBox(w)).bytes.length

  for (kind <- kinds) {
    property(s"size: Pay, Record, Cure and Recollateralize add at most 10 bytes to a bond's counters in its whole life; one filled at 4040 bytes signs them at their longest ($kind)") {
      withCtx { ctx =>
        // The longest schedule a covenant order takes, its grace and period 240: 3283 coupons, a cure window of 10^9 blocks.
        def mkW(ts: Seq[Token], p: Seq[Long]): W =
          withTerms(world(ctx, kind, life = 788400L, collateral = ts, payload = p), 8 -> 3283L, 13 -> 1000000000L)
        val w = tuned(kind, AtFill)(mkW)(bytesOf)
        ok(lender(ctx), fiFillTx(fillOf(w)))
        val h = dueOf(w, 3280L)
        val b = fiIn(w, fiBox(w, paid = 3280L, last = 3279L, clock = h - 60L, stamp = h - 100))
        val pots = standingPot(w, b).toSeq
        def grown(s: SignedTransaction): Int = outBytes(s, 0) - AtFill
        val paidOne = ok(borrower(ctx), payTx(w, b, h, pots = pots))
        val b1 = spendOutput(paidOne, 0)
        val rec = ok(executor(ctx), recordTx(w, b1, h, 3280L, next = recorded(w, b1, h, 3280L, h + 1000000015L)))
        val b2 = spendOutput(rec, 0)
        val re = ok(borrower(ctx), recollatTx(w, b2, h + 1))
        val cured_ = ok(borrower(ctx), cureTx(w, spendOutput(re, 0), h + 16))
        // By arithmetic: every counter at the longest an order allows, clock and stamp one encoding step longer than at the fill.
        val born = fiState(w)
        def size(r: Seq[Long], stamp: Int): Int = fiIn(w, fiBox(w, r9 = r, stamp = stamp)).bytes.length
        val base = size(born, w.start)
        base shouldBe AtFill
        val rows = Seq("paid count" -> size(born.updated(3, 3283L), w.start), "checkpoint" -> size(born.updated(4, 3282L), w.start),
          "deadline" -> size(born.updated(5, Int.MaxValue.toLong), w.start), "clock" -> size(born.updated(6, longOf(r9Bytes(w.start) + 1)), w.start),
          "stamp" -> size(born, 1 << (7 * uBytes(w.start)))).map { case (n, s) => n -> (s - base) }
        val all = rows.map(_._2).sum
        all shouldBe 8
        // With no covenant only the paid count, up to 52558, the clock and the stamp grow.
        (size(born.updated(3, 52558L), w.start) - base) + rows.takeRight(2).map(_._2).sum shouldBe 4
        AtFill + 10 should be <= MaxBox
      }
    }

    property(s"size: topped up to the 4053-byte bound with worthless tokens, a bond still takes Record and Pay; one byte more is refused, and one filled at 4040 bytes can be cured ($kind)") {
      withCtx { ctx =>
        def mkW(ts: Seq[Token], p: Seq[Long]): W = world(ctx, kind, collateral = ts, payload = p)
        val b = borrower(ctx)
        val rich = wallet(ctx, b, 18, ctx.getHeight, (2 to 10).map(i => Token(junkId(i), Long.MaxValue / 2L)))
        /** The bond with `more` bytes of token amounts added, at `h`. */
        def fatter(l: Live, h: Int, more: Int): Tx = {
          val parts = Seq.fill(more / 8)(8) :+ (more % 8)
          val u = regrown(l.w, l.bond, h)
          val ts = u.tokens.zipWithIndex.map { case (t, i) => if (i >= 2 && i - 2 < parts.size && parts(i - 2) > 0) Token(t.id, 1L << (7 * parts(i - 2))) else t }
          recollatTx(l.w, l.bond, h, next = u.setTokens(ts: _*), extraIns = Seq(rich))
        }
        val l = born(tuned(kind, AtFill)(mkW)(bytesOf))
        val w = l.w
        val h = w.due(0) + 1
        ok(executor(ctx), recordTx(w, l.bond, h, 0L))
        refusal(b, fatter(l, w.start + 60, MaxBox - AtFill))
        l.bond.bytes.length shouldBe AtFill
        val most = 4053 + 33 - AtFill
        val held = spendOutput(ok(b, fatter(l, w.start + 60, most)), 0)
        held.bytes.length shouldBe 4086
        refusal(b, fatter(l, w.start + 60, most + 1))
        val r = spendOutput(ok(executor(ctx), recordTx(w, held, h, 0L)), 0)
        ok(b, payTx(w, r, h + 1))
        // An honest cure of a bond filled at the bound, its counters grown, still signs.
        val y = spendOutput(ok(b, payTx(w, l.bond, w.due(0) - 100)), 0)
        val z = spendOutput(ok(executor(ctx), recordTx(w, y, h, 0L)), 0)
        ok(b, cureTx(w, z, h + 1))
      }
    }

    property(s"size: a bond topped up to the 4053-byte bound can no longer be cured once two of its counters have grown; without the bound, or filled at 4040 bytes, it can ($kind)") {
      withCtx { ctx =>
        def mkW(ts: Seq[Token], p: Seq[Long]): W =
          withTerms(world(ctx, kind, life = 40000L, collateral = ts, payload = p), 8 -> 100L)
        val unbounded = bondWith(world(ctx, kind), NoTopUpBound)
        for ((target, cures) <- Seq((FiStandardPricing.MaxTopUpBytes + RefBytes, false), (AtFill, true))) {
          val w = tuned(kind, target)(mkW)(bytesOf)
          val h = dueOf(w, 65) + 1
          val b = fiIn(w, fiBox(w, paid = 65L, last = 64L, deadline = h - 1L + 50L))
          val t = cureTx(w, b, h + 1)
          if (cures) ok(borrower(ctx), t) else refusal(borrower(ctx), t)
          ok(borrower(ctx), cureTx(w, fiIn(w, fiBox(w, paid = 65L, last = 64L, deadline = h - 1L + 50L).setContract(unbounded)), h + 1))
        }
      }
    }
  }

  property("size: topped up to 4053 bytes, 8192 coupons on and past height 2097152, a Pay that raises the bond to 4400 ERG makes the next Record 4097 bytes, over the node's 4096") {
    withCtx { ctx =>
      // The bond by itself, built by hand: an order now takes a covenant's grace from 240 blocks, so at most 3284 coupons.
      val base = world(ctx, ErgBond, life = 700000L)
      val s = 1970000
      val R = 100000L * Parameters.OneErg
      val t0 = base.terms.updated(0, R).updated(2, R).updated(3, s + 700000L).updated(8, 20000L).updated(9, 30L).updated(10, 30L).updated(11, 30L)
      val small = 150000000L
      def value(bytes: Int): Long = if (bytes == 1) 0L else 1L << (7 * (bytes - 1) - 1)
      def make(extra: Int, tokens: Int): W = {
        val widths = (0 until 48).map(i => 1 + math.min(9, math.max(0, extra - 9 * i)))
        base.copy(start = s, maturity = s + 700000L, terms = (t0 :+ 0L) ++ widths.map(value), collateralErg = small - batchingFee,
          collateral = Token(SigUSD, 1000L) +: (0 until tokens).map(i => Token(ErgoId.create("%064x".format(7000 + i)), 1L)))
      }
      val h0 = s + 70
      def topped(w: W): UTXO = regrown(w, fiIn(w, fiBox(w, paid = 2L)), h0)
      val n = Iterator.from(0).takeWhile(k => bareBytes(ctx, topped(make(0, k))) <= 4053).toSeq.last
      val w = make(4053 - bareBytes(ctx, topped(make(0, n))), n)
      bareBytes(ctx, topped(w)) shouldBe 4053
      ok(borrower(ctx), recollatTx(w, fiIn(w, fiBox(w, paid = 2L)), h0))
      // The same box when 8192 coupons are paid; the borrower's next Pay also puts nanoERG in, up to `v`.
      val k = 8192L
      val h = (s + 30L + k * 30L).toInt - 10
      h should be > 2097152
      def later(last: Long): InputUTXO = fiIn(w, topped(w).withRegNum(9, longsValue(Seq(batchingFee, s.toLong, w.maturity, k, last, 0L, h0.toLong): _*)))
      def pay(b: InputUTXO, v: Long): SignedTransaction = {
        val pot = potIn(w, potBox(w, coupons = w.coupon), h - 100)
        ok(borrower(ctx), payTx(w, b, h, next = paid(w, b, h).setValue(v), pots = Seq(pot),
          extraIns = Seq(wallet(ctx, borrower(ctx), 17, h, Nil, 5000L * Parameters.OneErg))))
      }
      // No breach was recorded before this one, so R9(4) is still -1 in 1 byte.
      for ((v, size, fits) <- Seq((small + 1L, 4094, true), (4400L * Parameters.OneErg, 4097, false))) withClue(s"$v nanoERG: ") {
        val b = spendOutput(pay(later(-1L), v), 0)
        val at = (s + 30L + k * 30L).toInt + 2
        val signed = accepts(executor(ctx), recordTx(w, b, at, k).unsigned)
        outBytes(signed, 0) shouldBe size
        (outBytes(signed, 0) <= MaxBox) shouldBe fits
      }
    }
  }

  for (kind <- kinds) {
    property(s"size: a bond created at 4096 bytes could never have a breach recorded; both orders and the offer refuse to make one ($kind)") {
      withCtx { ctx =>
        def mkW(ts: Seq[Token], p: Seq[Long]): W = world(ctx, kind, collateral = ts, payload = p)
        val order = contracts.order(ctx, kind == ErgBond, NoSizeBound)
        def f(x: W): FiFill = fillOf(x, orderScript = order)
        val w = tuned(kind, MaxBox)(mkW)(x => spendOutput(accepts(lender(ctx), fiFillTx(f(x)).unsigned), 1).bytes.length)
        val s = ok(lender(ctx), fiFillTx(f(w)))
        val l = Live(w, f(w).orderIn.bytes, spendOutput(s, 1), None, spendOutput(s, 0), fillHeight(w))
        l.bond.bytes.length shouldBe MaxBox
        val h = w.due(0) + 1
        val rec = broken(executor(ctx), recordTx(w, l.bond, h, 0L))
        rec.mkString should include("over 4096")
        // An offer behind an order without the bound lends on it; behind the real order it cannot.
        lending(w, topOf(w))(y => ok(executor(ctx), offerFillTx(f(y), offerOf(y, contract = contracts.offerBehind(ctx, y.erg, order)))))
        lending(w, topOf(w))(y => refusal(executor(ctx), offerFillTx(fillOf(y), offerOf(y))))
        refusal(lender(ctx), fiFillTx(fillOf(w)))
        ok(lender(ctx), fiFillTx(fillOf(world(ctx, kind))))
      }
    }

    property(s"size: a bond that reaches 4096 bytes cannot pay its 64th coupon; protected it is then liquidated, unprotected the borrower repays ($kind)") {
      withCtx { ctx =>
        def mkW(prot: Long)(ts: Seq[Token], p: Seq[Long]): W =
          withTerms(world(ctx, kind, life = 5000L, collateral = ts, payload = prot +: p.tail), 8 -> 70L, 9 -> 30L, 10 -> 30L, 11 -> 30L, 12 -> 0L)
        def state(x: W): InputUTXO = fiIn(x, fiBox(x, paid = 63L))
        def go(prot: Long): (W, InputUTXO) = { val x = tuned(kind, MaxBox, prot)(mkW(prot))(y => state(y).bytes.length); (x, state(x)) }
        val (w, b) = go(3000L)
        val h = dueOf(w, 63)
        val rows = broken(borrower(ctx), payTx(w, b, h))
        rows.mkString should include("over 4096")
        refusal(borrower(ctx), fiRepayTx(w, b, h, pots = standingPot(w, b).toSeq))
        ok(executor(ctx), fiLiquidateTx(w, b, h + 30))
        // Without the protection the borrower leaves by repaying.
        val (w0, b0) = go(0L)
        broken(borrower(ctx), payTx(w0, b0, dueOf(w0, 63))).mkString should include("over 4096")
        ok(borrower(ctx), fiRepayTx(w0, b0, dueOf(w0, 63), pots = standingPot(w0, b0).toSeq))
      }
    }

    property(s"size: the settlement of a bond of 4096 bytes, liquidated or repaid with its pot on top, is smaller than the bond ($kind)") {
      withCtx { ctx =>
        val base = world(ctx, kind)
        def toks(n: Int, a: Long): Seq[Token] = (1 to n).map(i => if (base.erg && i == 1) Token(SigUSD, 1000L) else Token(junkId(i), a))
        def mkW(n: Int, a: Long): W = world(ctx, kind, collateral = toks(n, a))
        def size(x: W): Int = fiIn(x, fiBox(x, paid = 1L, last = 0L, deadline = x.due(0) + 100L)).bytes.length
        // 15 terms and as many tokens as a box of 4096 bytes holds: the widest token list.
        val n = Iterator.from(1).takeWhile(k => size(mkW(k, Long.MaxValue / 4L)) <= MaxBox).toSeq.last
        val w = mkW(n, Long.MaxValue / 4L)
        val b = fiIn(w, fiBox(w, paid = 1L, last = 0L, deadline = w.due(0) + 100L))
        val pots = standingPot(w, b).toSeq
        val liq = ok(executor(ctx), fiLiquidateTx(w, b, w.due(0) + 100, pots = pots))
        val rep = ok(borrower(ctx), fiRepayTx(w, b, w.due(0) + 50, pots = pots))
        outBytes(liq, 0) should be < b.bytes.length
      }
    }
  }
}
