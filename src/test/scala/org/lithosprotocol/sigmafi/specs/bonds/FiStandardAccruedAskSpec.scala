package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

/**
 * The priced ask: one unit for clean + accrued interest + coupons waiting in the pot, in the bond's repayment asset, nanoERG or
 * raw SigUSD. The price to one raw unit, the heights it refuses at, and the boxes a buyer may not show in place of the bond, its
 * pot or the payout. A refusal here is the expression's own, not an exception, unless the title says so.
 */
class FiStandardAccruedAskSpec extends AnyPropSpec with FiStandardPricingSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardContractSet.PricedByBalance

  /** First offset 1000, period 1000, 3 coupons, grace 100, coupon 30 (raw SigUSD or nanoERG), life 3500, no covenant. */
  private def example(ctx: BlockchainContext, kind: Kind): W =
    withTerms(maturingAt(world(ctx, kind), ctx.getHeight + 10L + 3500L), 7 -> 30L, 8 -> 3L, 9 -> 1000L, 10 -> 1000L, 11 -> 100L, 12 -> 0L)

  /** What a full pot holds beyond its coupons, in the repayment asset. */
  private def extraOf(w: W): Long = if (w.erg) 10000000000L else 150L

  private def both(title: String)(body: W => Unit): Unit =
    for (kind <- kinds) property(s"$title ($kind)")(withCtx(ctx => body(world(ctx, kind))))

  /** A clean price under what the default offer pays. */
  private def clean(w: W): Long = if (w.erg) 3300000000L else 600L
  private def askFor(w: W, asset: ErgoId, cleanPrice: Long, listed: Int): UTXO =
    UTXO(marketOf(w.ctx, w.kind).pricedAsk, minBox, Seq(Token(asset, 1L)), Seq(bytesValue(hashOf(otherTree(w.ctx))),
      longsValue(cleanPrice, 1L, 1L, w.maturity + 1000L, w.maturity), bytesValue(fiMarket(w).accruedAsk.hashedValueBytes), bytesValue(Array.emptyByteArray)), Some(listed))

  /** The offer buys through the accrued ask; bond at data input 0, `data` after it. */
  private def offerBuysAsk(w: W, origin: Array[Byte], bond: InputUTXO, data: Seq[InputUTXO], paid: Long, h: Int, listed: Int, offer: UTXO, sold: ErgoId = null): Tx = {
    val ctx = w.ctx
    val asset = if (sold == null) bond.tokens.head.id else sold
    val askIn = inputAt(askFor(w, asset, clean(w), listed), ctx, 2).withCtxVar(0.toByte, ErgoValue.of(0)).withCtxVar(2.toByte, liqVar(fiMarket(w).accruedAsk))
    val in = offerIn(offer, ctx, null, 2).withCtxVar(2.toByte, ErgoValue.of(0)).withCtxVar(3.toByte, ErgoValue.of(0))
      .withCtxVar(4.toByte, bytesValue(origin)).withCtxVar(5.toByte, ErgoValue.of(1)).withCtxVar(7.toByte, ErgoValue.of(0))
    txAt(ctx, h, Seq(askIn, in) ++ gas(w), Seq(payoutBox(w, askIn.id, paid), offerDelivery(UTXO(lenderTree(ctx), minBox, Seq(Token(asset, 1L))), in.id),
      continuationOf(w, offer, in.id, ergOutOf(w, offer, paid, primary = false), paid)), executor(ctx).getAddress, bond +: data)
  }

  // ═══ THE PRICE ════════════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"priced ask: coupons of 30 raw units of the bond's asset every 1000 blocks: clean, plus 8 after 250 blocks and 33 after 1099, plus 30 for each coupon in the pot, to one raw unit ($kind)") {
      withCtx { ctx =>
        val w = example(ctx, kind)
        val c = cleanOf(w)
        val s = w.start
        val b = born(w)
        // H = S: 0. H = S + 250: 7.5, so 8. Overdue inside the grace, H = S + 1099: 32.97, so 33.
        edge(b, s, c)
        edge(b, s + 250, c + 8L)
        edge(b, s + 1099, c + 33L)
        shut(b, s + 1100)
        // Coupon 0 paid early, H = S + 250: 0 accrued and 30 in the pot.
        val one = payAt(b, s + 200)
        edge(one, s + 250, c + 30L)
        // Final coupon overdue, inside its grace: 30 accrued, 60 in the pot.
        val two = paidUp(one, 2L)
        edge(two, s + 3099, c + 60L + 30L)
        shut(two, s + 3100)
        // All paid: 0 accrued, 90 in the pot, up to the block before maturity.
        val three = paidUp(two, 3L)
        edge(three, s + 3200, c + 90L)
        edge(three, s + 3499, c + 90L)
        shut(three, s + 3500)
      }
    }

    property(s"priced ask: the price at both sides of every due height, grace end and maturity, with the first coupon due after 70, 200, 1 and 0 blocks ($kind)") {
      withCtx { ctx =>
        val base = world(ctx, kind)
        for (offset <- Seq(70L, 200L, 1L, 0L)) {
          val w = withTerm(base, 9, offset)
          val states = (0L to w.terms(8)).scanLeft(born(w))((l, k) => paidUp(l, k)).tail
          for (l <- states) {
            val marks = Seq(w.start, dueOf(w, 0) - period, w.maturity.toInt) ++
              (0 until 3).flatMap(k => Seq(dueOf(w, k), dueOf(w, k) + grace))
            val heights = marks.flatMap(m => Seq(m - 1, m, m + 1)).filter(h => h >= l.at && h >= w.start).distinct.sorted
            val missAt = if (l.paid < 3L) dueOf(w, l.paid) + grace else w.maturity.toInt
            for (h <- heights) if (h < missAt) edge(l, h, priceAt(l, h), s"offset $offset") else shut(l, h, s"offset $offset")
          }
        }
      }
    }

    property(s"priced ask: a first coupon due at the start: the bond asks that whole coupon in its first block ($kind)") {
      withCtx { ctx =>
        val w = withTerm(world(ctx, kind), 9, 0L)
        edge(born(w), w.start, cleanOf(w) + w.coupon)
      }
    }

    property(s"priced ask: a bond with no coupons sells at the clean price, also when its terms name a coupon amount ($kind)") {
      withCtx { ctx =>
        for (c <- Seq(0L, world(ctx, kind).coupon)) {
          val w = withTerms(world(ctx, kind), 7 -> c, 8 -> 0L, 12 -> 0L)
          val l = born(w)
          Seq(w.start, w.start + 199, w.start + 200, w.start + 700, w.maturity.toInt - 1).foreach(h => edge(l, h, cleanOf(w)))
          shut(l, w.maturity.toInt)
        }
      }
    }

    property(s"priced ask: a coupon paid late leaves the price where it was; one paid early raises it to the whole coupon ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val b = born(w)
        val late = dueOf(w, 0) + 10
        val after = payAt(b, late)
        priceAt(after, late) shouldBe priceAt(b, late)
        edge(b, late, priceAt(b, late))
        edge(after, late, priceAt(b, late))
        val early = dueOf(w, 0) - 180
        val paid = payAt(b, early)
        edge(b, early, cleanOf(w) + w.coupon / 4L)
        edge(paid, early, cleanOf(w) + w.coupon)
      }
    }

    property(s"priced ask: a unit does not sell from the recorded breach until its cure, and then at the usual price ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val l = paidUp(born(w), 1L)
        val d0 = dueOf(w, 0)
        edge(l, d0, priceAt(l, d0))
        val open = breach(l, d0, 0L)
        Seq(d0, d0 + 1, r9(open.bond)(5).toInt - 1, r9(open.bond)(5).toInt).foreach(h => shut(open, h))
        val cured = cure(open, d0 + 20)
        cured.w.terms shouldBe w.terms
        Seq(d0 + 20, d0 + 21, dueOf(w, 1), dueOf(w, 1) + grace - 1).foreach(h => edge(cured, h, priceAt(cured, h)))
        shut(cured, dueOf(w, 1) + grace)
      }
    }
  }

  property("priced ask: a coupon of 2^61 raw SigUSD is priced to one raw unit and nothing throws") {
    withCtx { ctx =>
      val w = withTerm(world(ctx, TokenBond), 7, 1L << 61)
      val l = born(w)
      val me = executor(ctx)
      for (h <- Seq(w.start + 1, dueOf(w, 0) - 1, dueOf(w, 0) + grace - 1)) {
        val price = priceAt(l, h)
        def pay(p: Long): Tx = {
          val in = askInput(l, askBox(l))
          txAt(ctx, h, Seq(in, wallet(ctx, me, 7, h - 5, Seq(Token(SigUSD, Long.MaxValue)), 100L * Parameters.OneErg)),
            Seq(payoutBox(w, in.id, p), UTXO(contractOf(me), minBox, Seq(Token(l.asset, 1L)))), me.getAddress, l.data)
        }
        ok(me, pay(price))
        refusal(me, pay(price - 1L))
      }
    }
  }

  // ═══ WHEN IT REFUSES ══════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"priced ask: with no breach open the ask refuses in exactly the 1692 blocks compared where the bond can be liquidated, and sells in the others ($kind)") {
      withCtx { ctx =>
        val base = world(ctx, kind, life = 1700L)
        val me = executor(ctx)
        // (count, first offset, period, grace, covenant ratio)
        val worlds = Seq((3L, 240L, 240L, 240L, 15000L), (3L, 70L, 240L, 240L, 15000L), (3L, 150L, 240L, 240L, 15000L), (3L, 0L, 200L, 200L, 0L),
          (4L, 40L, 40L, 30L, 0L), (4L, 15L, 15L, 15L, 0L), (1L, 60L, 60L, 45L, 0L), (0L, 60L, 60L, 45L, 0L))
        var compared = 0
        val differ = for {
          (n, offset, p, g, ratio) <- worlds
          w = withTerms(base, 8 -> n, 9 -> offset, 10 -> p, 11 -> g, 12 -> ratio)
          l <- (0L to n).scanLeft(born(w))((x, k) => paidUp(x, k)).tail
          marks = Seq(w.start.toLong, w.maturity) ++ (0L to n).flatMap(k => Seq(dueOf(w, k).toLong, dueOf(w, k) + g))
          h <- (marks.flatMap(m => (m - 2 to m + 2).map(_.toInt)) ++ (w.start to w.maturity.toInt + 40 by 61)).distinct.sorted
          if h >= l.at
          liquidates = signs(me, liquidating(l, h))
          sells = signs(me, buy(l, h, priceAt(l, h)))
          _ = compared += 1
          if liquidates == sells
        } yield (n, offset, p, g, l.paid, h - w.start, liquidates)
        withClue(s"blocks compared $compared: ")(differ shouldBe empty)
        compared shouldBe 1692
      }
    }

    property(s"priced ask: with a breach open the ask refuses before the deadline too, where the bond cannot be liquidated yet ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val open = breach(paidUp(born(w), 1L), dueOf(w, 0), 0L)
        val d = r9(open.bond)(5).toInt
        d shouldBe dueOf(w, 0) + cureBlocks
        Seq(dueOf(w, 0) + 1, d - 1).foreach { h => refusal(executor(ctx), liquidating(open, h)); shut(open, h) }
        ok(executor(ctx), liquidating(open, d))
        shut(open, d)
      }
    }
  }

  property("priced ask: the seller cancels the listing of a liquidatable bond at once, and from its expiry anyone sends the unit back") {
    withCtx { ctx =>
      val w = world(ctx, ErgBond)
      val l = born(w)
      val h = dueOf(w, 0) + grace
      shut(l, h)
      val o = other(ctx)
      ok(o, txAt(ctx, h, Seq(askInput(l, askBox(l)), wallet(ctx, o, 9, h - 5)), Seq(UTXO(contractOf(o), minBox, Seq(Token(l.asset, 1L)))), o.getAddress))
      val r5 = Seq(cleanOf(w), 1L, 1L, h.toLong, w.maturity)
      val in = askInput(l, askBox(l, terms = r5))
      ok(executor(ctx), txAt(ctx, h, Seq(in, purse(w, executor(ctx), h)), Seq(UTXO(contractOf(o), minBox, Seq(Token(l.asset, 1L)),
        Seq(bytesValue(in.id.getBytes)))), executor(ctx).getAddress))
    }
  }

  both("priced ask: a unit listed after the last coupon was paid, in the last 720 blocks, does not sell at any price and its coupons cannot be collected; a fixed-price sale works") { w0 =>
    // Life 1000, coupons at 200, 400, 600, no covenant: claims are shut from start + 280.
    val w = withTerm(maturingAt(w0, w0.start + 1000L), 12, 0L)
    val ctx = w.ctx
    val f = fillOf(w)
    var b = spendOutput(ok(lender(ctx), fiFillTx(f)), 1)
    var pots = Seq.empty[InputUTXO]
    (0 to 2).foreach { k => val t = ok(borrower(ctx), payTx(w, b, w.due(k), pots = pots)); b = spendOutput(t, 0); pots = Seq(spendOutput(t, 1)) }
    val listed = w.due(2) + 1
    val offer = fiOffer(w)
    val price = clean(w) + 3L * w.coupon
    val rich = if (w.erg) 3800000000L else 790L
    val u = unit(ctx, w.start, holder = other(ctx), asset = f.asset)
    Seq(listed + 1, listed + 16, listed + 200, w.maturity.toInt - 1).foreach { h => withClue(s"S+${h - w.start}: ") {
      Seq(price, rich).foreach(p => no(executor(ctx), offerBuysAsk(w, f.orderIn.bytes, b, pots, p, h, listed, offer)))
      no(other(ctx), potClaimTx(w, pots.head, Seq(b), h, home = u, by = other(ctx)))
      ok(executor(ctx), buyTx(w, f.orderIn.bytes, b, offer, price, h))
    } }
    // Listed before that Pay it sells.
    ok(executor(ctx), offerBuysAsk(w, f.orderIn.bytes, b, pots, price, listed + 1, w.due(2) - 1, offer))
    ok(other(ctx), potClaimTx(w, pots.head, Seq(b), w.maturity.toInt, home = u, by = other(ctx)))
  }

  // ═══ THE POT ══════════════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"priced ask: the pot left out or replaced by another bond's is refused; an emptied pot counts 0; nanoERG added to a pot is not charged for ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val b = born(w)
        val one = paidUp(b, 1L)
        val h = dueOf(w, 0) + 20
        val price = priceAt(one, h)
        edge(one, h, price)
        // Withheld, at the honest price and far above it.
        Seq(price, price + 1000L).foreach(p => refusal(me, buy(one, h, p, data = Seq(one.bond))))
        val foreign = potIn(w, potBox(w, nft = otherNft, asset = otherBondAsset), w.start, index = 15)
        refusal(me, buy(one, h, price + 1000L, data = Seq(one.bond, foreign)))
        // Beside its own pot, and beside a bond with no pot, another bond's pot changes nothing.
        ok(me, buy(one, h, price, data = one.data :+ foreign))
        refusal(me, buy(one, h, price - 1L, data = one.data :+ foreign))
        ok(me, buy(b, h, priceAt(b, h), data = Seq(b.bond, foreign)))
        refusal(me, buy(b, h, priceAt(b, h) - 1L, data = Seq(b.bond, foreign)))
        // A box at the pot script holding X, with nothing paid: refused. (No unit of X is free to build it.)
        val parked = potIn(w, potBox(w, nft = b.asset, asset = b.asset), w.start, index = 16)
        refusal(me, buy(b, h, priceAt(b, h) + 1000L, data = Seq(b.bond, parked)))
        // Collected: the emptied pot must still be shown, and counts 0.
        val empty = collect(one, h)
        empty.waiting shouldBe 0L
        edge(empty, h, cleanOf(w) + FiStandardFormulas.accrued(w.start, w.terms, 1L, h))
        refusal(me, buy(empty, h, price + 1000L, data = Seq(empty.bond)))
        // 3 ERG added to the pot by the payer: not charged for in either market, since the pot is priced by the coupons the bond
        // counts. The buyer collects it.
        val gift = 3L * Parameters.OneErg
        val rich = payAt(b, one.at, extra = gift)
        rich.pot.get.value - one.pot.get.value shouldBe gift
        edge(rich, h, price)
      }
    }

    property(s"priced ask: a balance no claim can take is not charged for; priced by what the pot holds, the buyer would pay for it ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val done = paidUp(born(w), 3L)
        val c = collect(done, done.at + 1)
        val h = dueOf(w, 2) + 60
        val fat = potNext(w, c.pot.get, extraOf(w))
        val s = ok(borrower(ctx), recollatTx(w, c.bond, h, extraIns = Seq(c.pot.get), extraOuts = Seq(fat)))
        val l = c.copy(bond = spendOutput(s, 0), pot = Some(spendOutput(s, 1)), at = h)
        uncollected(w, l.pot.get) shouldBe extraOf(w)
        l.waiting shouldBe 0L
        edge(l, h + 1, cleanOf(w))
        // The buyer still gets it, with the settlement.
        val mine = spendOutput(ok(me, buy(l, h + 1, cleanOf(w))), 1)
        val (e, u) = cashIn(l, ok(borrower(ctx), repayAccrued(l, w.maturity.toInt - 1)), me, mine, w.maturity.toInt)
        (if (w.erg) e else u) should be >= w.repayment + extraOf(w)
        // Pricing the pot by what it holds, with no regard to its count, the ask charges for it.
        val loose = askWith(w, PricedByBalance._1 -> PricedByBalance._2.replace("if (b.R5[Long].get >= paid) 0L else held", "held"))
        refusal(me, buy(l, h + 1, cleanOf(w), box = askBox(l, pricing = loose), pricing = loose))
        ok(me, buy(l, h + 1, cleanOf(w) + extraOf(w), box = askBox(l, pricing = loose), pricing = loose))
      }
    }

    property(s"priced ask: the bond from after a Pay beside the pot from before it is refused or costs the usual price; priced by the pot's balance the seller lost a coupon or the buyer paid one twice ($kind)") {
      withCtx { ctx =>
        val w = withTerms(world(ctx, kind), 12 -> 0L)
        val me = executor(ctx)
        // The seller collects coupon 0 and lists. Coupon 1 is paid at its due height.
        val x = collect(payAt(born(w), dueOf(w, 0) - 100), dueOf(w, 0) - 99)
        val h = dueOf(w, 1)
        val after = payAt(x, h)
        val clean = cleanOf(w)
        val now = askWith(w)
        val byBalance = askWith(w, PricedByBalance)
        def asks(p: Contract): UTXO = askBox(x, clean, pricing = p).setCreationHeight(x.at)
        // With coupon 0 still in the pot.
        val y = payAt(born(w), dueOf(w, 0) - 100)
        val yy = payAt(y, h)
        def listed(p: Contract): UTXO = askBox(y, clean, pricing = p).setCreationHeight(y.at - 1)
        val (one, two) = (clean + w.coupon, clean + 2L * w.coupon)
        (priceAt(x, h), priceAt(after, h), priceAt(y, h), priceAt(yy, h)) shouldBe ((one, one, two, two))
        // The accepted twins: either matching pair costs the same, to one raw unit, either way.
        for (p <- Seq(now, byBalance); (l, b, price) <- Seq((x, asks(p), one), (after, asks(p), one), (y, listed(p), two), (yy, listed(p), two))) {
          ok(me, buy(l, h, price, box = b, pricing = p))
          refusal(me, buy(l, h, price - 1L, box = b, pricing = p))
        }
        // The bond from after the Pay and the pot from before it: refused, whatever is paid.
        val mixed = Seq(after.bond, x.pot.get)
        val mixedFull = Seq(yy.bond, y.pot.get)
        Seq(clean, one, clean + 100L * w.coupon).foreach(p => refusal(me, buy(x, h, p, data = mixed, box = asks(now), pricing = now)))
        // Priced by the bond's count: what both coupons cost, and both are in the pot the buyer gets.
        ok(me, buy(y, h, two, data = mixedFull, box = listed(now), pricing = now))
        refusal(me, buy(y, h, two - 1L, data = mixedFull, box = listed(now), pricing = now))
        uncollected(w, yy.pot.get) shouldBe 2L * w.coupon
        // The mirror pair, the bond from before the Pay and the pot from after it: the honest price.
        val mirror = Seq(y.bond, yy.pot.get)
        ok(me, buy(y, h, two, data = mirror, box = listed(now), pricing = now))
        refusal(me, buy(y, h, two - 1L, data = mirror, box = listed(now), pricing = now))
        // Priced by the balance, the mixed pair costs one coupon less, which the buyer then collects; the mirror pair one more.
        val s = ok(me, buy(x, h, clean, data = mixed, box = asks(byBalance), pricing = byBalance))
        ok(me, potClaimTx(w, after.pot.get, Seq(after.bond), h + 16, home = spendOutput(s, 1), by = me, extraIns = Seq(wallet(ctx, me, 9, h))))
        ok(me, buy(y, h, one, data = mixedFull, box = listed(byBalance), pricing = byBalance))
        ok(me, buy(y, h, two + w.coupon, data = mirror, box = listed(byBalance), pricing = byBalance))
        refusal(me, buy(y, h, two + w.coupon - 1L, data = mirror, box = listed(byBalance), pricing = byBalance))
        // A count too low cannot arise: no claim beside the Pay, with either bond shown.
        claimWaits(yy, h, y.bond)
      }
    }

    property(s"priced ask: a listing up to 15 blocks older than a Pay does not sell while that coupon waits, when the Pay stamps the pot below the listing ($kind)") {
      withCtx { ctx =>
        val w = withTerms(world(ctx, kind), 12 -> 0L)
        val me = executor(ctx)
        val l = born(w)
        val h0 = dueOf(w, 0) - 100
        def payStamped(stamp: Int): Live = {
          val s = ok(borrower(ctx), payTx(w, l.bond, h0, pots = Nil, payerCreated = w.start, pot = potBox(w, nft = l.bond.id, asset = l.asset).setCreationHeight(stamp)))
          l.copy(bond = spendOutput(s, 0), pot = Some(spendOutput(s, 1)), at = h0)
        }
        val (back, level) = (payStamped(h0 - 15), payStamped(h0))
        def at(x: Live): Tx = buy(x, h0 + 60, priceAt(x, h0 + 60), box = askBox(x).setCreationHeight(h0 - 10))
        refusal(me, at(back))
        ok(me, at(level))
      }
    }
  }

  both("priced ask: a claim, a Pay, a repayment and purchases in one block: every state shown costs clean, accrued and waiting coupons, and a coupon already taken is never charged") { w =>
    val ctx = w.ctx
    val f = fillOf(w)
    val b0 = spendOutput(ok(lender(ctx), fiFillTx(f)), 1)
    val origin = f.orderIn.bytes
    val h0 = w.due(0)
    val p0 = ok(borrower(ctx), payTx(w, b0, h0))
    val (b1, pot1) = (spendOutput(p0, 0), spendOutput(p0, 1))
    val h = w.due(1)
    val unit1 = unit(ctx, w.start, holder = other(ctx), asset = f.asset)
    def claim(pot: InputUTXO, b: InputUTXO): Tx = potClaimTx(w, pot, Seq(b), h, home = unit1, by = other(ctx))
    // Claim, then Pay on the emptied pot, in one block at h.
    val c = ok(other(ctx), claim(pot1, b1))
    val pot1e = spendOutput(c, 0)
    val p1 = ok(borrower(ctx), payTx(w, b1, h, pots = Seq(pot1e)))
    val (b2, pot2) = (spendOutput(p1, 0), spendOutput(p1, 1))
    // The coupon just paid cannot be claimed, whichever bond is shown.
    Seq(b1, b2).foreach(b => no(other(ctx), claim(pot2, b)))
    // Pay first, then claim: the claim's pot is spent, and its successor is stamped now.
    val p1x = ok(borrower(ctx), payTx(w, b1, h, pots = Seq(pot1)))
    Seq(b1, b2, spendOutput(p1x, 0)).foreach(b => no(other(ctx), claim(spendOutput(p1x, 1), b)))
    val offer = fiOffer(w)
    val listedAfterClaim = h
    def price(b: InputUTXO, waiting: Long): Long = clean(w) + FiStandardPricing.accrued(r6(b), r9(b), h.toLong) + waiting * w.coupon
    // Listed after the claim: the pot from before it, and the one holding the new coupon, are refused at any price.
    Seq(b1 -> pot1, b2 -> pot1, b1 -> pot2, b2 -> pot2).foreach { case (b, p) =>
      val fresh = r9(b)(3) - p.registers(1).getValue.asInstanceOf[Long]
      val t = offerBuysAsk(w, origin, b, Seq(p), price(b, 3), h, listedAfterClaim, offer)
      if (fresh > 0L) no(executor(ctx), t) else ok(executor(ctx), t)
    }
    // b1 with the emptied pot: honest price, not a unit less.
    ok(executor(ctx), offerBuysAsk(w, origin, b1, Seq(pot1e), price(b1, 0), h, listedAfterClaim, offer))
    no(executor(ctx), offerBuysAsk(w, origin, b1, Seq(pot1e), price(b1, 0) - 1L, h, listedAfterClaim, offer))
    // Listed long before: every pair of states sells at its own price.
    Seq((b1, pot1, 1L), (b1, spendOutput(p1x, 1), 1L), (spendOutput(p1x, 0), pot1, 2L), (spendOutput(p1x, 0), spendOutput(p1x, 1), 2L)).foreach { case (b, p, n) =>
      ok(executor(ctx), offerBuysAsk(w, origin, b, Seq(p), price(b, n), h, w.start, offer))
      no(executor(ctx), offerBuysAsk(w, origin, b, Seq(p), price(b, n) - 1L, h, w.start, offer))
    }
    // A repayment in the block: what the settlement and the pot hold is never under what the offer paid, fee included.
    val most = FiStandardPricing.mostCost(w.terms, 1L, 0L, w.maturity - h)
    owedAt(b1, h) should be >= most
  }

  // ═══ BOXES THAT ARE NOT THE BOND, THE POT OR THE PAYOUT ════════════════════

  for (kind <- kinds) {
    property(s"priced ask: a bond of the wrong script, unit count, asset or maturity is refused in place of the genuine one, and a second matching bond beside it ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val l = paidUp(born(w), 1L)
        val h = dueOf(w, 0) + 20
        val price = priceAt(l, h)
        val rest = l.bond.tokens.drop(1)
        def like(u: UTXO, index: Int = 17): InputUTXO = inputAt(u.setCreationHeight(w.start), ctx, index, "cd" * 32)
        val real = l.bond.toUTXO
        def at(tokens: Token*): UTXO = real.setTokens(tokens ++ rest: _*)
        val settled = spendOutput(ok(borrower(ctx), repayAccrued(l, h)), 0)
        val y = otherBondAsset
        val free = r9(l.bond).updated(3, 0L)
        val fakes = Seq(
          "1 unit at the bond script" -> like(at(Token(l.asset, 1L))),
          "3 units at the bond script" -> like(at(Token(l.asset, 3L))),
          "2 units of another asset at the bond script" -> like(at(Token(y, 2L))),
          "2 units of another asset, X beside them" -> like(at(Token(y, 2L), Token(l.asset, 2L))),
          "2 units at another script" -> like(real.setContract(Contract.SIGMA_TRUE)),
          "2 units at the other market's bond script" -> like(real.setContract(if (w.erg) fi(ctx).tokenBond else fi(ctx).ergBond)),
          "the settled vault box" -> settled,
          "a look-alike asset, forged maturity and coupon 0" -> like(at(Token(y, 2L)).withRegNum(4, bytesValue(y.getBytes))
            .withRegNum(6, longsValue(w.terms.updated(7, 0L): _*)).withRegNum(9, longsValue(free.updated(2, w.maturity + 1L): _*))),
          "a look-alike asset, the ask's maturity and coupon 0" -> like(at(Token(y, 2L)).withRegNum(4, bytesValue(y.getBytes))
            .withRegNum(6, longsValue(w.terms.updated(7, 0L): _*)).withRegNum(9, longsValue(free: _*))),
          "X itself, another maturity and coupon 0" -> like(real.withRegNum(4, bytesValue(l.asset.getBytes))
            .withRegNum(6, longsValue(w.terms.updated(7, 0L): _*)).withRegNum(9, longsValue(free.updated(2, w.maturity + 1L): _*))))
        ok(me, buy(l, h, price))
        fakes.foreach { case (name, f) =>
          withClue(name)(refusal(me, buy(l, h, price + 1000L, data = Seq(f) ++ l.pot)))
          withClue(name)(refusal(me, buy(l, h, price + 1000L, data = Seq(f))))
        }
        // The genuine bond plus a second matching box.
        refusal(me, buy(l, h, price + 1000L, data = l.data :+ like(real)))
      }
    }

    property(s"priced ask: without the maturity rule a hand-made bond with another maturity sells the unit at the clean price; without the pot rule a pot left out is not charged for ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val l = paidUp(born(w), 1L)
        val h = dueOf(w, 0) + 20
        val forged = inputAt(l.bond.toUTXO.withRegNum(4, bytesValue(l.asset.getBytes)).withRegNum(6, longsValue(w.terms.updated(7, 0L): _*))
          .withRegNum(9, longsValue(r9(l.bond).updated(3, 0L).updated(2, w.maturity + 1L): _*)).setCreationHeight(w.start), ctx, 17, "cd" * 32)
        val noMaturity = askWith(w, "maturity == terms(4) && height" -> "height")
        ok(me, buy(l, h, cleanOf(w), data = Seq(forged), box = askBox(l, pricing = noMaturity), pricing = noMaturity))
        refusal(me, buy(l, h, cleanOf(w), data = Seq(forged)))
        val noPot = askWith(w, "sound && potShown &&" -> "sound &&")
        val less = priceAt(l, h) - l.waiting
        ok(me, buy(l, h, less, data = Seq(l.bond), box = askBox(l, pricing = noPot), pricing = noPot))
        refusal(me, buy(l, h, less, data = Seq(l.bond)))
      }
    }

    property(s"priced ask: 2 units of the bond's own asset at the bond script, with its maturity and no coupon, are priced as the bond; the bond never lets go of those units ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val l = paidUp(born(w), 1L)
        val h = dueOf(w, 0) + 20
        // Building it takes X's 2 locked units, which the harness hands out and the bond does not.
        val forged = inputAt(l.bond.toUTXO.withRegNum(4, bytesValue(l.asset.getBytes)).withRegNum(6, longsValue(w.terms.updated(7, 0L): _*))
          .withRegNum(9, longsValue(r9(l.bond).updated(3, 0L): _*)).setCreationHeight(w.start), ctx, 17, "cd" * 32)
        ok(executor(ctx), buy(l, h, cleanOf(w), data = Seq(forged)))
        priceAt(l, h) - cleanOf(w) should be > 0L
      }
    }

    property(s"priced ask: a pot with another NFT, script or token order, and a payout to another script, tag, unit count or asset, are refused ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val l = paidUp(born(w), 1L)
        val h = dueOf(w, 0) + 20
        val price = priceAt(l, h)
        val pot = l.pot.get
        def like(u: UTXO, index: Int = 17): InputUTXO = inputAt(u.setCreationHeight(w.start), ctx, index, "cd" * 32)
        val u = pot.toUTXO
        val nft = u.tokens.head
        Seq("another bond's pot" -> like(potBox(w, nft = otherNft, asset = otherBondAsset)),
          "a second pot naming this asset" -> like(potBox(w, nft = otherNft, asset = l.asset)),
          "the NFT at another script" -> like(u.setContract(Contract.SIGMA_TRUE)),
          "a pot-script box with no token" -> like(u.setTokens()),
          "a pot-script box holding only SigUSD" -> like(u.setTokens(Token(SigUSD, 5L))),
          "the NFT not first" -> like(u.setTokens(Token(collateralToken, 1L), nft))).foreach { case (name, f) =>
          withClue(name)(refusal(me, buy(l, h, price + 1000L, data = Seq(l.bond, f))))
        }
        // Two distinct pot-script boxes with the NFT.
        refusal(me, buy(l, h, price + 1000L, data = l.data :+ like(u)))
        // Payouts. The purchase pays `other` at output 0; each bad one has the honest twin above it.
        ok(me, buy(l, h, price))
        val asIs = (in: InputUTXO) => payoutBox(w, in.id, price)
        val wrongAsset: InputUTXO => UTXO = in => asIs(in).setValue(minBox).setTokens(Token(SigUSD, 5000L))
        Seq[(String, InputUTXO => UTXO)]("another script" -> (in => asIs(in).setContract(contractOf(me))),
          "another ask's tag" -> (in => asIs(in).withRegNum(4, bytesValue(originOrderId))),
          "units 2" -> (in => asIs(in).withRegNum(5, ErgoValue.of(2L)))).foreach { case (name, f) =>
          withClue(name)(refusal(me, buy(l, h, price, payout = f)))
        }
        if (w.erg) refusal(me, buy(l, h, price, payout = wrongAsset, extraIns = Seq(wallet(ctx, me, 18, h - 5, Seq(Token(SigUSD, 5000L))))))
        else {
          // nanoERG instead of SigUSD, no token at all; then SigUSD behind another token.
          refusal(me, buy(l, h, price, payout = in => asIs(in).setTokens().setValue(50L * Parameters.OneErg)))
          val junk = Token(collateralToken, 1L)
          refusal(me, buy(l, h, price, payout = in => asIs(in).setTokens(junk, Token(SigUSD, price)),
            extraIns = Seq(wallet(ctx, me, 18, h - 5, Seq(junk)))))
        }
        // Var 0 naming the buyer's own output: the shell's checks refuse it.
        val in = askInput(l, askBox(l), payout = 1)
        refusal(me, txAt(ctx, h, Seq(in, purse(w, me, h)), Seq(payoutBox(w, in.id, price), UTXO(contractOf(me), minBox, Seq(Token(l.asset, 1L)))),
          me.getAddress, l.data))
      }
    }

    property(s"priced ask: one payout cannot pay two asks ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val l = born(w)
        val h = w.start + 100
        val price = priceAt(l, h)
        // A second ask for a unit of the same asset: supply forbids it on chain, and it is refused even so.
        def two(outs: (InputUTXO, InputUTXO) => Seq[UTXO], second: Int): Tx = {
          val a = askInput(l, askBox(l))
          val b = askInput(l, askBox(l), payout = second, index = 3)
          txAt(ctx, h, Seq(a, b, purse(w, me, h)), outs(a, b) :+ UTXO(contractOf(me), minBox, Seq(Token(l.asset, 2L))), me.getAddress, l.data)
        }
        ok(me, two((a, b) => Seq(payoutBox(w, a.id, price), payoutBox(w, b.id, price)), 1))
        refusal(me, two((a, _) => Seq(payoutBox(w, a.id, price)), 0))
      }
    }
  }

  both("the offer buying from the ask: another bond or pot, or a hand-made one with the right tokens, is refused in place of the genuine box and changes nothing beside it") { w =>
    val ctx = w.ctx
    val f = fillOf(w)
    val b0 = spendOutput(ok(lender(ctx), fiFillTx(f)), 1)
    val origin = f.orderIn.bytes
    val h0 = w.due(0)
    val p0 = ok(borrower(ctx), payTx(w, b0, h0))
    val (b, pot) = (spendOutput(p0, 0), spendOutput(p0, 1))
    val h = h0 + 40
    val x = f.asset
    val offer = fiOffer(w)
    val price = clean(w) + FiStandardPricing.accrued(r6(b), r9(b), h.toLong) + w.coupon
    def buy(bond: InputUTXO, data: InputUTXO*): Tx = offerBuysAsk(w, origin, bond, data, price, h, w.start, offer, sold = x)
    ok(executor(ctx), buy(b, pot))
    def in(u: UTXO, i: Int): InputUTXO = potIn(w, u, w.start + 5, index = i)
    val other2 = in(fiBox(w, paid = 1L, tokens = Token(otherBondAsset, 2L) +: w.collateral, nft = b.id), 15)
    val one = in(b.toUTXO.setTokens(Token(x, 1L) +: w.collateral: _*), 15)
    val wrongScript = in(b.toUTXO.setContract(Contract.SIGMA_TRUE), 15)
    val otherMarket = in(b.toUTXO.setContract(if (w.erg) fi(ctx).tokenBond else fi(ctx).ergBond), 15)
    val second = in(b.toUTXO.setTokens(Token(ErgoId.create("77" * 32), 1L), Token(x, 2L)), 15)
    Seq(other2, one, wrongScript, otherMarket, second).foreach { s => no(executor(ctx), buy(s, pot)); no(executor(ctx), buy(s, pot, b)) }
    val badPots = Seq(potBox(w, nft = otherNft, asset = x), potBox(w, nft = b0.id, asset = x, contract = Contract.SIGMA_TRUE), potBox(w, nft = x, asset = x),
      potBox(w, nft = otherNft, asset = x).setTokens(Token(otherNft, 1L), Token(b0.id, 1L)))
    badPots.foreach(p => no(executor(ctx), buy(b, in(p, 16))))
    // A foreign box beside the genuine ones changes nothing.
    badPots.foreach(p => ok(executor(ctx), buy(b, pot, in(p, 16))))
    // Another order's bytes as the origin.
    no(executor(ctx), offerBuysAsk(w, fillOf(withTerm(w, 4, w.terms(4) + 1L)).orderIn.bytes, b, Seq(pot), price, h, w.start, offer))
  }

  for (kind <- kinds) {
    property(s"priced ask: no data inputs, only an oracle, a listing of 4 or 6 terms, 2 units or another maturity: each is refused without an exception ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val h = w.start + 100
        for (l <- Seq(born(w), paidUp(born(w), 1L))) {
          val price = priceAt(l, h)
          val feed = oracle(ctx, w.calm, w.start)
          ok(me, buy(l, h, price, data = l.data :+ feed))
          ok(me, buy(l, h, price, data = feed +: l.data.reverse))
          for (shell <- Seq(marketOf(ctx, kind).pricedAsk, contracts.bare(ctx))) {
            val box = askBox(l, shell = shell)
            refusal(me, buy(l, h, price + 1000L, data = Seq.empty, box = box))
            refusal(me, buy(l, h, price + 1000L, data = Seq(feed), box = box))
            val r5 = Seq(cleanOf(w), 1L, 1L, w.maturity + 100000L, w.maturity)
            Seq(r5.take(4), r5 :+ 0L).foreach(t => refusal(me, buy(l, h, price + 1000L, box = askBox(l, terms = t, shell = shell))))
            refusal(me, buy(l, h, 2L * price + 1000L, box = askBox(l, units = 2L, shell = shell)))
            refusal(me, buy(l, h, price + 1000L, box = askBox(l, terms = r5.updated(4, w.maturity + 1L), shell = shell)))
          }
        }
      }
    }

    property(s"priced ask: a payout index outside the outputs is refused by the ask box; run without that box the expression throws ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val l = born(w)
        val h = w.start + 100
        def at(shell: Contract): Tx = {
          val in = askInput(l, askBox(l, shell = shell), payout = 99)
          txAt(ctx, h, Seq(in, purse(w, me, h)), Seq(payoutBox(w, in.id, priceAt(l, h)), UTXO(contractOf(me), minBox, Seq(Token(l.asset, 1L)))),
            me.getAddress, l.data)
        }
        refusal(me, at(marketOf(ctx, kind).pricedAsk))
        throwing(me, at(contracts.bare(ctx))) should not be empty
      }
    }
  }

  property("priced ask: the other market's expression refuses the bond; the ERG ask box around the SigUSD expression asks the clean price in nanoERG as well") {
    withCtx { ctx =>
      val me = executor(ctx)
      for (kind <- kinds) {
        val w = world(ctx, kind)
        val l = born(w)
        val wrong = contracts.ask(ctx, !w.erg)
        refusal(me, buy(l, w.start + 100, priceAt(l, w.start + 100) + 1000L, box = askBox(l, pricing = wrong), pricing = wrong))
      }
      val w = world(ctx, TokenBond)
      val l = born(w)
      val h = w.start + 100
      val clean = 2000000L
      val price = priceAt(l, h, clean)
      val box = askBox(l, clean, shell = marketOf(ctx, ErgBond).pricedAsk)
      def pay(erg: Long, usd: Long): Tx = {
        val in = askInput(l, box)
        txAt(ctx, h, Seq(in, wallet(ctx, me, 7, h - 5, Seq(Token(SigUSD, 10000000L)), 100L * Parameters.OneErg)),
          Seq(payoutBox(w, in.id, usd).setValue(erg), UTXO(contractOf(me), minBox, Seq(Token(l.asset, 1L)))), me.getAddress, l.data)
      }
      ok(me, pay(clean, price))
      refusal(me, pay(clean, price - 1L))
      refusal(me, pay(clean - 1L, price))
    }
  }

  // ═══ THE SELLER'S SIDE ════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"priced ask: coupons claimed inside the purchase go to the seller's listing only, never to the buyer; the buyer's unit then claims the coupon it paid for ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val l = paidUp(born(w), 1L)
        val pot = l.pot.get
        val h = dueOf(w, 0) + 50
        val price = priceAt(l, h)
        val s = ok(me, buy(l, h, price))
        // A claim beside the purchase, the unit to the buyer's key.
        poolRefuses(me, w, pot)(p => buy(l, h, price, data = Seq(l.bond, pot), extraIns = Seq(p), extraOuts = Seq(claimedPot(p, 1L))))
        def relisting(owner: Contract)(p: InputUTXO): Tx = {
          val in = askInput(l, askBox(l))
          val held = askBox(l).copy(creationHeight = None).addValue(pot.value - FiStandardSpecBase.PotFloor)
            .setTokens(Token(l.asset, 1L) +: (if (w.erg) Seq.empty else Seq(Token(SigUSD, w.coupon))): _*).withRegNum(4, bytesValue(hashOf(owner)))
          txAt(ctx, h, Seq(in, p, purse(w, me, h)), Seq(payoutBox(w, in.id, price), held, claimedPot(p, 1L)), me.getAddress, l.data)
        }
        poolRefuses(me, w, pot)(relisting(contractOf(me)))
        // The pot is an input and a data input of the same transaction here.
        ok(me, relisting(otherTree(ctx))(pot))
        // The pot spent and not shown as a data input: the expression refuses.
        val in = askInput(l, askBox(l))
        refusal(me, txAt(ctx, h, Seq(in, opened(w, pot), purse(w, me, h)), Seq(payoutBox(w, in.id, price),
          UTXO(contractOf(me), minBox, Seq(Token(l.asset, 1L)))), me.getAddress, Seq(l.bond), burn = Seq(Token(pot.tokens.head.id, 1L))))
        // Afterwards the buyer's unit claims the whole coupon.
        val claim = ok(me, potClaimTx(w, pot, Seq(l.bond), h + 1, home = spendOutput(s, 1), by = me, extraIns = Seq(wallet(ctx, me, 9, h)),
          outs = Seq(UTXO(contractOf(me), minBox, Seq(Token(l.asset, 1L))),
            UTXO(contractOf(me), if (w.erg) w.coupon else minBox, if (w.erg) Seq.empty else Seq(Token(SigUSD, w.coupon))))))
        uncollected(w, spendOutput(claim, 0)) shouldBe 0L
      }
    }
  }

  property("priced ask: a box at the seller's script old enough for storage rent still cancels the ask; an order refuses the same box from its borrower") {
    withCtx { ctx =>
      val w = world(ctx, ErgBond)
      val l = born(w)
      val made = w.start
      val h = made + 1051200
      val old = wallet(ctx, other(ctx), 9, made)
      ok(other(ctx), txAt(ctx, h, Seq(askInput(l, askBox(l)), old), Seq(UTXO(contractOf(executor(ctx)), minBox, Seq(Token(l.asset, 1L)))), other(ctx).getAddress))
      // Not expired at h, where the same output would be the expiry refund anyone may make.
      val f = fillOf(withTerm(w, 4, h + 500L))
      def cancel(created: Int): Tx = cancelTx(ctx, f.orderIn, borrower(ctx), h, created)
      ok(borrower(ctx), cancel(made + 1))
      no(borrower(ctx), cancel(made))
    }
  }
}
