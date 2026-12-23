package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

import scala.collection.JavaConverters._

/**
 * The claim wait: a pot pays only when it was stamped 16 or more blocks earlier. What it closes, each beside an accepted twin
 * and, where it says so, signing on the same contracts without the wait: a coupon paid, collected and sold in one block, and a
 * pot that counts one claim too few. Coupons and prices are in the bond's repayment asset, nanoERG or raw SigUSD.
 */
class FiStandardClaimWaitSpec extends AnyPropSpec with FiStandardOneBlockSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardContractSet.NoAskBeforePot
  import FiStandardFormulas._

  private case class At(bond: InputUTXO, pot: InputUTXO)
  /** A Pay at `h`, its pot stamped `back` blocks earlier. */
  private def pay(w: W, b: InputUTXO, pots: Seq[InputUTXO], h: Int, back: Int = 0): At = {
    val next = (if (pots.isEmpty) potBox(w, nft = b.id, asset = b.tokens.head.id) else potNext(w, pots.head, w.coupon)).setCreationHeight(h - back)
    val s = ok(borrower(w.ctx), payTx(w, b, h, pots = pots, pot = next, payerCreated = w.start))
    At(spendOutput(s, 0), spendOutput(s, 1))
  }

  /** The oracle's own update, as a transaction: the old pool box in, a pool box at `price` nanoERG per USD out. */
  private def oracleUpdate(w: W, old: InputUTXO, price: Long, h: Int): InputUTXO = {
    val ctx = w.ctx
    spendOutput(ok(executor(ctx), txAt(ctx, h, Seq(old, wallet(ctx, executor(ctx), 24, h - 5)),
      Seq(UTXO(Contract.SIGMA_TRUE, minBox, old.tokens, Seq(ErgoValue.of(price), ErgoValue.of(2)), Some(h))),
      executor(ctx).getAddress)), 0)
  }

  // ═══ THE WAIT ═════════════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"claim wait after a Pay, a top-up or a stranger's Record: a pot stamped 15 blocks back pays nothing in that block, to its holder or a share vault, whichever bond is shown ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = w.due(0) + 2
        val old = fiIn(w, fiBox(w, paid = 1L))
        val pot = potIn(w, potBox(w, nft = potNft), w.start)
        val stampedBack = potNext(w, pot).setCreationHeight(h - 15)
        def carried(u: UTXO) = Seq(u)
        // Wallet boxes are older than the stamp, so the node's monotonic rule leaves the stamp free.
        def carry(stamp: Int): Seq[(String, Tx)] = {
          val p = potNext(w, pot).setCreationHeight(stamp)
          Seq("top-up" -> recollatTx(w, old, h, extraIns = carried2(pot), extraOuts = Seq(p), payerCreated = w.start),
            "pay" -> payTx(w, old, h, pot = potNext(w, pot, w.coupon).setCreationHeight(stamp), pots = Seq(pot), payerCreated = w.start))
        }
        def carried2(p: InputUTXO) = Seq(p)
        carry(h - 15).foreach { case (n, t) => withClue(n) {
          val s = ok(borrower(ctx), t)
          val (nb, np) = (spendOutput(s, 0), spendOutput(s, 1))
          Seq(old, nb).foreach(d => no(lender(ctx), potClaimTx(w, np, Seq(d), h, home = unit(ctx, w.start))))
          ok(lender(ctx), potClaimTx(w, np, Seq(nb), h + 1, home = unit(ctx, w.start)))
        } }
        carry(h - 16).foreach { case (n, t) => withClue(s"$n one older")(no(borrower(ctx), t)) }
        // A stranger's Record may carry the pot too, once per checkpoint.
        val rec = ok(executor(ctx), recordTx(w, old, h, 0L, extraIns = Seq(pot), extraOuts = Seq(potNext(w, pot))))
        no(lender(ctx), potClaimTx(w, spendOutput(rec, 1), Seq(spendOutput(rec, 0)), h + 15, home = unit(ctx, w.start)))
        ok(lender(ctx), potClaimTx(w, spendOutput(rec, 1), Seq(spendOutput(rec, 0)), h + 16, home = unit(ctx, w.start)))
        // A share vault absorb: same wait, whichever bond is shown.
        val paidTx = ok(borrower(ctx), carry(h - 15)(1)._2)
        val np = spendOutput(paidTx, 1)
        val vb = vaultBox(ctx, minBox + pullFee, Seq(Token(handShare, N + 1L), Token(bondAsset, 1L)), w.start, c = fvOf(w))
        Seq(old, spendOutput(paidTx, 0)).foreach(d => no(executor(ctx), absorbTx(w, vb, np, Seq(d), h)))
        ok(executor(ctx), absorbTx(w, vb, np, Seq(spendOutput(paidTx, 0)), h + 1))
      }
    }

    property(s"claim beside a Pay: refused whichever bond is shown; 16 blocks later it takes both coupons. Without the wait the pot counts one coupon too few ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val one = paidUp(born(w), 1L)
        val h = w.due(0) + 5
        val two = payAt(one, h)
        two.waiting shouldBe 2L * w.coupon
        claimWaits(two, h, one.bond)
        val got = collect(two, h)
        (got.at, uncollected(w, got.pot.get), claimedOf(got.pot.get)) shouldBe ((h + 16, 0L, 2L))
        // Nothing paid since: refused at any age.
        refusal(lender(ctx), claimOf(got, got.at + 100))
        val done = collect(payAt(got, w.due(1) + 1), w.due(1) + 17)
        claimedOf(done.pot.get) shouldBe 3L
        // Without the rule the claim shown the old bond signs and records one, and an empty claim signs after it.
        withoutClaimWait {
          val a = paidUp(born(w), 1L)
          val b = payAt(a, h)
          val low = collect(b.copy(bond = a.bond), h)
          (uncollected(w, low.pot.get), claimedOf(low.pot.get)) shouldBe ((0L, 1L))
          ok(lender(ctx), claimOf(b.copy(pot = low.pot, unit = low.unit), w.due(1) + 1))
        }
      }
    }

    property(s"the coupon count: collected 16 blocks after a Pay it is right, and a later buyer pays the same price for the unit whichever bond and pot of the block are shown ($kind)") {
      withCtx { ctx =>
        val (w, one, beside) = undercounted(ctx, kind)
        val me = executor(ctx)
        // The candidate: no claim in the block of a Pay, whichever bond is shown, so the state cannot arise.
        beside shouldBe empty
        val b = steps(open(one, dueOf(w, 0) + 5)).find(_.done == Seq("Pay")).get
        steps(b).map(_.done.last).filter(_.startsWith("Claim")) shouldBe empty
        claimWaits(b.now, b.h, one.bond)
        // The accepted twin: collected 16 blocks later, both coupons counted. The mixed pair of boxes that overcharged costs the honest price.
        val x = collect(b.now, b.h + 16)
        (x.paid, claimedOf(x.pot.get), heldIn(x)) shouldBe ((2L, 2L, 0L))
        val h = dueOf(w, 2)
        val clean = cleanOf(w)
        val after = payAt(x, h)
        val listing = askBox(x, clean).setCreationHeight(stampOf(x.unit))
        for (d <- Seq(x.data, after.data, Seq(x.bond, after.pot.get))) withClue(s"paid ${r9(d.head)(3)}, claimed ${claimedOf(d(1))}: ") {
          ok(me, buy(x, h, clean + w.coupon, data = d, box = listing))
          refusal(me, buy(x, h, clean + w.coupon - 1L, data = d, box = listing))
        }
        heldIn(after) shouldBe w.coupon
        // Without the rule the state arises.
        withoutClaimWait(undercounted(ctx, kind)._3 should not be empty)
      }
    }

    property(s"the last coupon: not collected beside its Pay, so the count stays right and the unit sells through the priced ask until maturity ($kind)") {
      withCtx { ctx =>
        val w = withTerms(world(ctx, kind), 8 -> 2L, 12 -> 0L)
        val me = executor(ctx)
        val one = payAt(born(w), dueOf(w, 0) - 100)
        val b = steps(open(one, dueOf(w, 0) + 5)).find(_.done == Seq("Pay")).get
        val claim = steps(b).find(_.done.last == "Claim shown paid=1")
        claim shouldBe empty
        claimWaits(b.now, b.h, one.bond)
        val x = collect(b.now, b.h + 16)
        (x.paid, claimedOf(x.pot.get)) shouldBe ((2L, 2L))
        for (h <- Seq(x.at, dueOf(w, 1), dueOf(w, 1) + 200, w.maturity.toInt - 1)) {
          ok(me, buy(x, h, cleanOf(w), box = askBox(x).setCreationHeight(stampOf(x.unit))))
          refusal(me, buy(x, h, cleanOf(w) - 1L, box = askBox(x, cleanOf(w)).setCreationHeight(stampOf(x.unit))))
          if (h < w.maturity.toInt - 1) ok(me, offerBuys(x, offerOf(w), math.max(h, dueOf(w, 1)), topOf(w), Nil, sale = saleBox(w, x.asset, 1L).setCreationHeight(h)))
        }
      }
    }

    property(s"share vault: a stranger's absorb waits 16 blocks after a Pay too, then takes both coupons, and the unit leaves the vault sellable ($kind)") {
      withCtx { ctx =>
        val w = withTerms(world(ctx, kind), 12 -> 0L)
        val me = executor(ctx)
        val l = born(w)
        val req = requestIn(w, w.start, l.asset)
        val mintedTx = ok(me, mintTx(w, req, w.start + 1, vault = freshVault(w, req, l.asset)))
        val m = Minted(req.id, spendOutput(mintedTx, 1), spendOutput(mintedTx, 0), mintedTx)
        val one = payAt(l, dueOf(w, 0) - 100)
        val h = dueOf(w, 0) + 5
        val two = payAt(one, h)
        val absorb = absorbTx(w, m.vault, two.pot.get, Seq(one.bond), h)
        refusal(executor(ctx), absorb)
        refusal(executor(ctx), absorbTx(w, m.vault, two.pot.get, Seq(two.bond), h + 15))
        val s = ok(executor(ctx), absorbTx(w, m.vault, two.pot.get, Seq(two.bond), h + 16))
        claimedOf(spendOutput(s, 1)) shouldBe 2L
        val (v, p) = (spendOutput(s, 0), spendOutput(s, 1))
        uncollected(w, p) shouldBe 0L
        val at = h + 17
        val freed = spendOutput(ok(lender(ctx), finalTx(w, v, m.held, lender(ctx), at)), 0)
        val x = two.copy(pot = Some(p), unit = freed)
        val price = priceAt(x, at)
        ok(executor(ctx), buy(x, at, price, box = askBox(x).setCreationHeight(at)))
        refusal(executor(ctx), buy(x, at, price - 1L, box = askBox(x).setCreationHeight(at)))
      }
    }

    property(s"the borrower can restamp the pot once in 45 blocks and shut claims for 16 of them; a repayment still hands over every coupon ($kind)") {
      withCtx { ctx =>
        val w = withTerms(world(ctx, kind), 12 -> 0L)
        val l = lender(ctx)
        val h = dueOf(w, 0) - 100
        val one = payAt(born(w), h)
        def claim(x: Live, at: Int): Tx = potClaimTx(w, x.pot.get, Seq(x.bond), at, home = x.unit, extraIns = Seq(wallet(ctx, l, 9, at)))
        refusal(l, claim(one, h + 15))
        ok(l, claim(one, h + 16))
        // The borrower adds 1 nanoERG of collateral with the pot carried and restamped; the clock may be set 15 blocks back.
        def carry(x: Live, at: Int): Option[Live] = signed(borrower(ctx), recollatTx(w, x.bond, at, next = regrown(w, x.bond, at, clock = at - 15L),
          extraIns = x.pot.toSeq, extraOuts = Seq(potNext(w, x.pot.get)))).map(s => x.copy(bond = spendOutput(s, 0), pot = Some(spendOutput(s, 1)), at = at))
        val a = carry(one, h + 1).get
        refusal(l, claim(a, h + 16)); ok(l, claim(a, h + 17)); ok(l, claim(a, h + 45))
        carry(a, h + 45) shouldBe empty
        carry(a, h + 46) should not be empty
        val s = ok(borrower(ctx), repayAccrued(one, h + 1))
        owedIn(one, spendOutput(s, 0)) - heldIn(one) - (if (w.erg) FiStandardSpecBase.PotFloor else 0L) shouldBe w.repayment
      }
    }

    property(s"claims between two Pays are open for the period less 15 blocks and the quiet zone, none in the shortest schedule; the settlement holds every coupon ($kind)") {
      withCtx { ctx =>
        for ((p, g) <- Seq((15L, 15L), (30L, 30L), (45L, 45L), (60L, 30L))) withClue(s"period $p, grace $g: ") {
          val w = withTerms(world(ctx, kind), 8 -> 3L, 9 -> p, 10 -> p, 11 -> g, 12 -> 0L)
          val l0 = born(w)
          val zone = math.max(2L, g / 2L)
          def miss(k: Long): Int = dueOf(w, k) + g.toInt
          val end = (0L until 3L).foldLeft(l0) { (l, k) =>
            val paid_ = payAt(l, miss(k) - 1)
            if (k < 2L) {
              val open = (miss(k) - 1 until miss(k + 1)).count(h => signs(lender(ctx), claimOf(paid_, h)))
              open shouldBe math.max(0L, p - 15L - zone)
            }
            paid_
          }
          val h = end.at + 1
          val s = spendOutput(ok(borrower(ctx), repayAccrued(end, h)), 0)
          owedIn(end, s) - (if (w.erg) FiStandardSpecBase.PotFloor else 0L) shouldBe w.repayment + 3L * w.coupon
        }
        // One block less and no order fills it.
        refusal(lender(ctx), fiFillTx(fillOf(withTerms(world(ctx, kind), 8 -> 3L, 9 -> 14L, 10 -> 14L, 11 -> 14L, 12 -> 0L))))
      }
    }

    property(s"quiet zones: neither the bond from before a Pay in its zone, nor a bond whose breach nears its deadline, opens a claim; once cured it does ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val miss = w.due(1) + grace
        val a1 = pay(w, fiIn(w, fiBox(w)), Seq.empty, w.due(0) - 30)
        // Pay of coupon 1 in its quiet zone, the pot stamped 15 blocks back, claimed in the next block: the bond from before the Pay keeps
        // the claim shut, the one after it opens it.
        for (h <- Seq(miss - 15, miss - 2)) {
          val a2 = pay(w, a1.bond, Seq(a1.pot), h, back = 15)
          no(lender(ctx), potClaimTx(w, a2.pot, Seq(a1.bond), h + 1))
          ok(lender(ctx), potClaimTx(w, a2.pot, Seq(a2.bond), h + 1))
        }
        // Cure in the last half of the cure window: the breached bond keeps the claim shut.
        val rec = w.due(0)
        val b1 = spendOutput(ok(executor(ctx), recordTx(w, a1.bond, rec, 0L)), 0)
        // The claim in the Record's block signs on either state: no zone is near.
        ok(lender(ctx), potClaimTx(w, a1.pot, Seq(a1.bond), rec))
        ok(lender(ctx), potClaimTx(w, a1.pot, Seq(b1), rec))
        val d = r9(b1)(5).toInt
        for (h <- Seq(d - 50, d - 1)) {
          val b2 = spendOutput(ok(borrower(ctx), cureTx(w, b1, h)), 0)
          no(lender(ctx), potClaimTx(w, a1.pot, Seq(b1), h))
          ok(lender(ctx), potClaimTx(w, a1.pot, Seq(b2), h))
        }
      }
    }
  }

  // ═══ A SALE IN THE BLOCK OF A PAY ═════════════════════════════════════════

  for (kind <- kinds) {
    property(s"a coupon paid and the unit sold to the offer in one block: the coupon cannot be collected first, so it goes with the unit. Without the wait the buyer is left with none ($kind)") {
      withCtx { ctx =>
        val w = oneCoupon(ctx, kind)
        val me = executor(ctx)
        val l = born(w)
        val h = l.at
        val policy = fiMarket(w).policy
        val t = OTerms(yieldBps = 1000L, maxBlocks = 300000L)
        def buys(x: Live, o: UTXO, at: Int, sale: UTXO): Tx = offerBuys(x, o, at, topOf(w), Seq(oracle(ctx, w.calm, at - 5)), sale = sale, policy = policy)
        val paid_ = payAt(l, h)
        // The attack stops at its second step: the coupon cannot be collected in the block that paid it.
        claimWaits(paid_, h, l.bond)
        // The twin: the unit alone, listed in that block, sells on the bond from before the Pay, and its new owner collects the coupon counted.
        val s = ok(me, buys(l, offerOf(w, t, policy = policy), h, listed(l, h)))
        val got = ok(lender(ctx), claimOf(paid_.copy(unit = spendOutput(s, 1)), h + 16))
        uncollected(w, spendOutput(got, 0)) shouldBe 0L
        val (e, u) = atKey(got, lender(ctx))
        (if (w.erg) e - spendOutput(s, 1).value - slack + Parameters.MinFee else u) shouldBe w.coupon
        // Collected when it may be, the unit does not sell: the bond now shows the coupon as paid.
        val c = collect(paid_, h + 16)
        refusal(me, buys(c, offerOf(w, t, policy = policy), c.at, listed(c, c.at)))
        // Without the rule: paid, collected and sold in one block, and nothing but the repayment ever comes back.
        withoutClaimWait {
          val x = born(oneCoupon(ctx, kind))
          val gone = collect(payAt(x, h), h)
          ok(me, buys(x, offerOf(x.w, t, policy = policy), h, listed(x, h)))
          Seq(h, w.start + 131400, dueOf(w, 0), w.maturity.toInt - 1).foreach(y => owes(gone, y, w.repayment))
        }
      }
    }

    property(s"two coupons paid and the unit sold to the offer in one block: neither can be collected first; without the wait both are, and the unit still sells ($kind)") {
      withCtx { ctx =>
        val b = world(ctx, kind)
        val w = withTerms(b, 7 -> b.repayment / 5L, 11 -> 200L, 12 -> 0L)
        val me = executor(ctx)
        val l = born(w)
        val h = dueOf(w, 0)
        val left = w.maturity - h
        val y = ((BigInt(w.coupon) * 2L) * Year / (BigInt(w.repayment) * left)).toLong
        def buys(x: Live, stamp: Int): Tx = offerBuys(x, offerOf(x.w, OTerms(yieldBps = y)), h, topOf(w), Seq.empty, sale = listed(x, stamp))
        val one = payAt(l, h)
        val two = payAt(one, h)
        two.paid shouldBe 2L
        claimWaits(two, h, l.bond, one.bond)
        refusal(lender(ctx), claimOf(one, h, l.bond))
        // The twin: sold on the bond from before both, with both coupons still in the pot for the buyer.
        ok(me, buys(l, h))
        uncollected(w, two.pot.get) shouldBe 2L * w.coupon
        withoutClaimWait {
          val x = born(w)
          val gone = collect(payAt(payAt(x, h), h), h)
          refusal(me, buys(gone, h))
          ok(me, buys(x, h))
          owes(gone, dueOf(w, 1), w.repayment)
        }
      }
    }

    property(s"a pot of the same block cannot be claimed before or inside the purchase, however far back it is stamped; an older one can, and needs no wait after listing ($kind)") {
      withCtx { ctx =>
        val w = oneCoupon(ctx, kind)
        val (me, seller) = (executor(ctx), other(ctx))
        val l = born(w)
        val h = l.at + 100
        val t = OTerms(yieldBps = 1000L, maxBlocks = 300000L)
        // Route 1: the lowest stamp a Pay may give the pot is HEIGHT - 15, one too high for a claim in its block.
        def pay(x: Live, stamp: Int): Tx = txAt(ctx, h, Seq(vars(x.bond, Seq(4 -> int(0))), wallet(ctx, borrower(ctx), 6, w.start, borrowerFunds)),
          Seq(this.paid(w, x.bond, h), potBox(w, nft = x.bond.id, asset = x.asset).setCreationHeight(stamp)), borrower(ctx).getAddress)
        refusal(borrower(ctx), pay(l, h - 16))
        def low(x: Live): Live = { val s = ok(borrower(ctx), pay(x, h - 15)); x.copy(bond = spendOutput(s, 0), pot = Some(spendOutput(s, 1)), at = h) }
        val back = low(l)
        Seq(l.bond, back.bond).foreach(b => refusal(lender(ctx), claimOf(back, h, b)))
        ok(lender(ctx), claimOf(back, h + 1))
        // Route 2: the pot of this block claimed inside the purchase.
        def inside(x: Live, now: Live): Tx = offerBuys(x, offerOf(x.w, t), h, topOf(w), Seq(now.bond), sale = keySale(x, w.start),
          extraIns = now.pot.toSeq, extraOuts = Seq(claimedPot(now.pot.get, 1L)))
        refusal(seller, inside(l, back))
        refusal(seller, inside(l, payAt(l, h)))
        withoutClaimWait {
          val x = born(w)
          ok(seller, inside(x, low(x)))
          ok(lender(ctx), claimOf(low(x), h))
        }
        // An older pot may be claimed inside the purchase: the bond shown counts its coupon as paid, so the price does not hold it.
        val c1 = withTerms(world(ctx, kind), 12 -> 0L)
        val one = payAt(born(c1), c1.due(0) - 100)
        val at = c1.due(0) + 5
        ok(seller, offerBuys(one, offerOf(c1), at, topOf(c1), Seq.empty, sale = keySale(one, one.at), extraIns = one.pot.toSeq, extraOuts = Seq(claimedPot(one.pot.get, 1L))))
        // No wait after listing: collected, listed and sold in one block.
        ok(me, offerBuys(l, offerOf(w, t), h, topOf(w), Seq.empty, sale = listed(l, h)))
        val c = collect(one, at)
        ok(me, offerBuys(c, offerOf(c1), at, topOf(c1), Seq.empty, sale = listed(c, at)))
      }
    }

    property(s"a bond moved before its first Pay mints its pot under another id: neither pot can be claimed inside a purchase in that block; without the wait both can ($kind)") {
      withCtx { ctx =>
        val w = oneCoupon(ctx, kind)
        val seller = other(ctx)
        val l = born(w)
        val h = l.at + 100
        // One block: 1 nanoERG of collateral added, the first Pay on the new bond box, the purchase showing the bond from before both.
        val moved = l.copy(bond = spendOutput(ok(borrower(ctx), recollatTx(w, l.bond, h)), 0), at = h)
        val paid = payAt(moved, h)
        val pot = paid.pot.get
        paid.bond.registers.head shouldBe bytesValue(moved.bond.id.getBytes)
        moved.bond.id should not be l.bond.id
        val plain = payAt(l, h)
        val policy = fiMarket(w).policy
        val prices = Seq(oracle(ctx, w.calm, h - 5))
        val t = OTerms(yieldBps = 1000L, maxBlocks = 300000L)
        def inside(o: UTXO, p: InputUTXO, data: Seq[InputUTXO]): Tx = offerBuys(l, o, h, topOf(w), data, sale = keySale(l, w.start),
          policy = policy, extraIns = Seq(p), extraOuts = Seq(claimedPot(p, 1L)))
        val offer = offerOf(w, t, policy = policy)
        refusal(seller, inside(offer, pot, paid.bond +: prices))
        refusal(seller, inside(offer, plain.pot.get, plain.bond +: prices))
        // No pot of any bond may be claimed there.
        val foreign = potIn(w, potBox(w, nft = otherNft, asset = otherBondAsset), w.start, index = 15)
        refusal(seller, offerBuys(l, offer, h, topOf(w), prices, sale = keySale(l, w.start), policy = policy, extraIns = Seq(foreign),
          extraOuts = Seq(claimedPot(foreign, 1L))))
        // The accepted twins: the same purchase with no pot in it, from the key box and from an honest listing 16 blocks old.
        ok(seller, offerBuys(l, offer, h, topOf(w), prices, sale = keySale(l, w.start), policy = policy))
        ok(executor(ctx), offerBuys(l, offer, h, topOf(w), prices, sale = saleBox(w, l.asset, 1L).setCreationHeight(h - 16), policy = policy))
        withoutClaimWait {
          val x = born(w)
          val m = x.copy(bond = spendOutput(ok(borrower(ctx), recollatTx(w, x.bond, h)), 0), at = h)
          val pol = fiMarket(w).policy
          for (y <- Seq(payAt(m, h), payAt(x, h)))
            ok(seller, offerBuys(x, offerOf(w, t, policy = pol), h, topOf(w), y.bond +: prices, sale = keySale(x, w.start), policy = pol, extraIns = y.pot.toSeq, extraOuts = Seq(claimedPot(y.pot.get, 1L))))
        }
      }
    }

    property(s"priced ask: accrued interest already collected cannot be sold again, in the block of the Pay or with the pot from before a claim; without the two rules it can ($kind)") {
      withCtx { ctx =>
        val w = withTerms(world(ctx, kind), 7 -> (if (kind == ErgBond) 10000000000L else 2000L), 11 -> 200L, 12 -> 0L)
        val me = executor(ctx)
        val l = born(w)
        val h = dueOf(w, 0) + 199
        def at(x: Live, stamp: Int, when: Int, p: Contract = null): Tx =
          buy(x, when, priceAt(x, when, w.repayment), box = askBox(x, w.repayment, pricing = p).setCreationHeight(stamp), pricing = p)
        val two = payAt(payAt(l, h), h)
        claimWaits(two, h, l.bond)
        // The twin: listed in that block and sold on the bond from before both Pays, the unit still holds more than was paid for.
        ok(me, at(l, h, h))
        uncollected(w, two.pot.get) should be >= priceAt(l, h, w.repayment) - w.repayment
        withoutClaimWait {
          val x = born(w)
          val gone = collect(payAt(payAt(x, h), h), h)
          ok(me, at(x, h, h))
          owes(gone, h, w.repayment)
        }
        // An older pot is claimed, the unit listed, and the pot from before the claim is shown. The clause that stays refuses it.
        val one = payAt(l, dueOf(w, 0) - 100)
        val when = one.at + 60
        val stale = askWith(w, NoAskBeforePot)
        ok(me, at(one, one.at, when, stale))
        refusal(me, at(one, one.at, when))
        ok(me, at(one, one.at - 1, when))
        // Collected, listed and sold in one block.
        val c = collect(one, when)
        ok(me, at(c, when, when))
      }
    }

    property(s"collecting, listing and selling in one block signs, to the offer or a buyer, and so does collecting inside the purchase; a coupon paid in that block stays with the unit ($kind)") {
      withCtx { ctx =>
        val w = withTerms(world(ctx, kind), 12 -> 0L)
        val me = executor(ctx)
        val one = payAt(born(w), dueOf(w, 0) - 100)
        val h = dueOf(w, 0) + 5
        val got = collect(one, h)
        ok(me, offerBuys(got, offerOf(w), h, topOf(w), Nil, sale = saleBox(w, one.asset, 1L).setCreationHeight(h)))
        ok(me, buy(got, h, priceAt(got, h), box = askBox(got).setCreationHeight(h)))
        refusal(me, buy(got, h, priceAt(got, h) - 1L, box = askBox(got).setCreationHeight(h)))
        // The pot from before the claim is refused beside a listing made after it.
        refusal(me, buy(got, h, priceAt(one, h) + 100L * w.coupon, data = one.data, box = askBox(got).setCreationHeight(h)))
        def inside(x: Live, shown: InputUTXO): Tx = offerBuys(x.copy(bond = shown), offerOf(w), h, topOf(w), Nil, sale = keySale(x, x.at), extraIns = x.pot.toSeq,
          extraOuts = Seq(claimedPot(x.pot.get, r9(shown)(3))))
        ok(other(ctx), inside(one, one.bond))
        val two = payAt(one, h)
        refusal(other(ctx), inside(two, two.bond))
        refusal(other(ctx), inside(two, one.bond))
      }
    }

    property(s"priced ask: shown the bond and pot from before a Pay of the block, it sells at the price of the start of the block, and the coupon paid ahead goes with the unit ($kind)") {
      withCtx { ctx =>
        val w = withTerms(world(ctx, kind), 12 -> 0L)
        val me = executor(ctx)
        val x = collect(payAt(born(w), dueOf(w, 0) - 100), dueOf(w, 0) - 80)
        val h = dueOf(w, 0) + 1
        val after = payAt(x, h)
        val (before, now) = (priceAt(x, h), priceAt(after, h))
        val box = askBox(x).setCreationHeight(stampOf(x.unit))
        ok(me, buy(x, h, before, box = box))
        now should be > before
      }
    }

    property(s"lend offer: it buys the unit of a bond repaid or breached earlier in the block for less than the repayment, and never one that was liquidated ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val f = fillOf(w)
        val b = spendOutput(ok(lender(ctx), fiFillTx(f)), 1)
        val origin = f.orderIn.bytes
        val policy = fiMarket(w).policy
        val price = unitPrice(w)
        val h = w.due(0)
        val o0 = oracle(ctx, w.calm, h - 10)
        def buy(shown: InputUTXO, o: InputUTXO, at: Int): Tx =
          buyTx(w, origin, shown, fiOffer(w, OTerms(yieldBps = 100L), policy = policy), price, at, policy = policy, data = Seq(o))
        // Repaid first, then bought, shown the bond the repayment spent.
        val vault = spendOutput(ok(borrower(ctx), fiRepayTx(w, b, h)), 0)
        no(executor(ctx), buy(vault, o0, h))
        ok(executor(ctx), buy(b, o0, h))
        val owed = if (w.erg) vault.value else sigUsd(vault.tokens)
        owed should be > price
        // Breached first (0.5 ERG gone, breach open), then bought at the old state and price.
        val o1 = oracleUpdate(w, o0, w.slump, h)
        val b1 = spendOutput(ok(executor(ctx), recordTx(w, b, h, 0L, data = Seq(o1),
          next = recorded(w, b, h, 0L).subValue(FiStandardSpecBase.RecordBounty))), 0)
        ok(executor(ctx), buy(b, o0, h))
        no(executor(ctx), buy(b, o1, h))
        no(executor(ctx), buy(b1, o1, h))
        // Liquidated in the block it was missed: the bond before it is as liquidatable, so it is refused.
        val miss = w.due(0) + grace
        ok(executor(ctx), fiLiquidateTx(w, b, miss))
        no(executor(ctx), buy(b, oracle(ctx, w.calm, miss - 5), miss))
        ok(executor(ctx), buy(b, oracle(ctx, w.calm, miss - 6), miss - 1))
        info(s"the offer paid $price and the settlement holds $owed")
      }
    }
  }

  // ═══ TWO PATHS IN ONE TRANSACTION ═════════════════════════════════════════

  for (kind <- kinds) {
    property(s"a purchase behind a Pay, a repayment, a top-up, a Record or a Cure of the same bond in one transaction: signs at the full price, behind a liquidation never ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val p = all(ctx)
        val (fresh, h0) = (born(w), dueOf(w, 0) + 5)
        val one = payAt(fresh, dueOf(w, 0) - 100)
        val h1 = dueOf(w, 1) + 5
        val broke = breach(one, h0, 0L)
        val old = fresh.copy(bond = spendOutput(ok(borrower(ctx), recollatTx(w, fresh.bond, h0)), 0))
        def cell(name: String, l: Live, shown: InputUTXO, h: Int, part: Part, offer: Boolean, ask: Boolean): Unit = {
          def o = joinOffer(l, h, shown, part.ins, part.outs, part.data, part.burn)
          val x = l.copy(bond = shown)
          val price = cleanOf(w) + accruedOn(shown, h) + (if (r9(shown)(3) == 0L) 0L else x.waiting)
          def a(q: Long) = joinAsk(l, h, q, part.ins, part.outs, Seq(shown) ++ (if (r9(shown)(3) == 0L) Nil else l.pot) ++ part.data, part.burn)
          withClue(s"$name, offer: ")(if (offer) ok(p, o) else refusal(p, o))
          withClue(s"$name, ask: ")(if (ask) { ok(p, a(price)); refusal(p, a(price - 1L)) } else refusal(p, a(price + 100L * w.coupon)))
        }
        cell("first Pay, the bond it spends", fresh, fresh.bond, h0, payPart(fresh, h0), offer = true, ask = true)
        cell("first Pay after a Recollateralize, the bond from before both", old, fresh.bond, h0, payPart(old, h0), offer = true, ask = true)
        cell("later Pay, the bond and pot it spends", one, one.bond, h1, payPart(one, h1), offer = true, ask = true)
        cell("Repay, no pot", fresh, fresh.bond, h0, repayPart(fresh, h0), offer = true, ask = true)
        cell("Repay with the pot swept", one, one.bond, h1, repayPart(one, h1), offer = true, ask = true)
        cell("Recollateralize", one, one.bond, h1, growPart(one, h1), offer = true, ask = true)
        cell("Record", one, one.bond, h1, recordPart(one, h1, 1L), offer = true, ask = true)
        cell("Cure", broke, broke.bond, h0 + 5, curePart(broke, h0 + 5), offer = true, ask = false)
        val miss = dueOf(w, 1) + w.terms(11).toInt
        ok(p, fiLiquidateTx(w, one.bond, miss, pots = one.pot.toSeq))
        // At the miss height the state shown is liquidatable itself.
        refusal(p, joinOffer(one, miss, one.bond, liquidatePart(fresh.copy(bond = one.bond), miss).ins, Seq(proceeds(w, one.bond))))
        refusal(p, joinAsk(one, miss, cleanOf(w) + 100L * w.coupon, liquidatePart(one, miss).ins, liquidatePart(one, miss).outs, one.data, liquidatePart(one, miss).burn))
      }
    }

    property(s"a purchase beside a liquidation, a refresh, a breach exit, an oracle update, or another bond's Pay, claim or settlement ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val one = payAt(born(w), dueOf(w, 0) - 100)
        // Liquidation: possible, and the state from before it refused by both at that height; the settled box is not a bond.
        val miss = dueOf(w, 1) + w.terms(11).toInt
        val gone = spendOutput(ok(me, liquidating(one, miss)), 0)
        val key = keySale(one, one.at)
        refusal(me, buy(one, miss, cleanOf(w) + 100L * w.coupon))
        refusal(other(ctx), offerBuys(one, offerOf(w), miss, topOf(w), Nil, sale = key))
        ok(other(ctx), offerBuys(one, offerOf(w), miss - 1, topOf(w), Nil, sale = key))
        no(other(ctx), offerBuys(one.copy(bond = gone), offerOf(w), miss - 1, topOf(w), Nil, sale = key))
        refusal(me, buy(one, miss - 1, cleanOf(w) + 100L * w.coupon, data = Seq(gone) ++ one.pot))
        // Refresh before maturity takes nothing: old and new state show the same value, coupons and terms.
        val far = withTerms(maturingAt(w, w.start + 780000L), 7 -> w.coupon, 8 -> 1L, 9 -> 779000L, 10 -> 779000L, 12 -> 0L)
        val l = born(far)
        val at = w.start + 525700
        val new_ = spendOutput(ok(me, refreshTx(far, l.bond, at)), 0)
        (new_.value, new_.tokens, new_.registers.map(_.toHex)) shouldBe ((l.bond.value, l.bond.tokens, l.bond.registers.map(_.toHex)))
        val long = OTerms(maxBlocks = 800000L)
        for (b <- Seq(l.bond, new_)) {
          val x = l.copy(bond = b)
          ok(me, buy(x, at, priceAt(x, at), box = askBox(x).setCreationHeight(w.start)))
          val o = offerOf(far, long.copy(expiry = at + 1000L), bounds = Bounds(1L, 1L, 800000L, 800000L, 800000L))
          ok(other(ctx), offerBuys(x, o, at, topOf(w), Nil, sale = keySale(x, w.start)))
        }
        // The exit under protection: the settlement holds R and every unpaid coupon, never less than either purchase paid.
        val prot = protectedFor(w, 1000L)
        val open_ = breach(payAt(born(prot), dueOf(w, 0) - 100), dueOf(w, 0) + 5, 0L)
        val hx = dueOf(w, 0) + 20
        val all_ = w.repayment + 2L * w.coupon
        val s = spendOutput(ok(borrower(ctx), repayWith(open_, hx, all_)), 0)
        owedIn(open_, s) - heldIn(open_) - (if (w.erg) FiStandardSpecBase.PotFloor else 0L) shouldBe all_
        ok(other(ctx), offerBuys(open_, offerOf(prot), hx, topOf(w), Nil, sale = keySale(open_, w.start)))
        refusal(me, buy(open_, hx, cleanOf(w) + 100L * w.coupon, box = askBox(open_).setCreationHeight(w.start)))
        // The oracle: the policy takes the price an update of this block replaced, as if the purchase came first; not the new one.
        val policy = fiMarket(w).policy
        val (calm, slump) = (oracle(ctx, w.calm, dueOf(w, 0) - 5), oracle(ctx, w.slump, dueOf(w, 0)))
        def priced(o: InputUTXO): Tx = offerBuys(one, offerOf(w, policy = policy), dueOf(w, 0), topOf(w), Seq(o), sale = key, policy = policy)
        ok(other(ctx), priced(calm)); refusal(other(ctx), priced(slump))
        // Another bond's Pay in the same transaction.
        val w2 = withTerm(w, 4, w.terms(4) + 1L)
        val two = payAt(born(w2), dueOf(w, 0) - 100)
        two.asset should not be one.asset
        val h1 = dueOf(w, 1) + 5
        def batch = joinOffer(one, h1, one.bond, payPart(two, h1).ins, payPart(two, h1).outs)
        ok(all(ctx), batch)
        // Another bond's claim, and another bond's settlement with its pot, in the purchase.
        // The other unit is not held by the offer's owner: a box of the owner among the inputs cancels the offer, whatever else is true.
        val held = inputAt(keySale(two, w.start), ctx, 21)
        def claims = joinOffer(one, h1, one.bond, Seq(two.pot.get, held), Seq(claimedPot(two.pot.get, 1L), UTXO(otherTree(ctx), minBox, held.tokens)), data = Seq(two.bond))
        def settles = { val r = repayPart(two, h1); joinOffer(one, h1, one.bond, r.ins, r.outs, burn = r.burn) }
        for ((name, t) <- Seq[(String, () => Tx)](("claim", () => claims), ("settlement", () => settles))) withClue(s"another bond's $name in the purchase: ")(ok(all(ctx), t()))
        val first = born(w2)
        ok(all(ctx), joinOffer(one, h1 - 200, one.bond, payPart(first, h1 - 200).ins, payPart(first, h1 - 200).outs))
      }
    }

    property(s"the bond or the pot as input and data input at once: the pot is carried whole and never claimed; repaying a bond and buying its unit in one transaction signs ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val a1 = pay(w, fiIn(w, fiBox(w)), Seq.empty, w.due(0) - 10)
        val h = w.due(0) + 10
        val home = unit(ctx, h - 20)
        val back = UTXO(lenderTree(ctx), minBox, home.tokens)
        // A Pay with the bond as data input too: whole, it signs; with the pot emptied to the unit's holder, refused.
        ok(borrower(ctx), payTx(w, a1.bond, h, pots = Seq(a1.pot), data = Seq(a1.bond, a1.pot)))
        val both = all(ctx)
        ok(both, payTx(w, a1.bond, h, pots = Seq(a1.pot), data = Seq(a1.bond), extraIns = Seq(home), extraOuts = Seq(back)))
        no(both, payTx(w, a1.bond, h, pots = Seq(a1.pot), data = Seq(a1.bond), extraIns = Seq(home), extraOuts = Seq(back),
          pot = claimedPot(a1.pot, 1L)))
        // The pot as a data input of its own claim changes nothing.
        ok(lender(ctx), potClaimTx(w, a1.pot, Seq(a1.bond, a1.pot), h))
        no(lender(ctx), potClaimTx(w, a1.pot, Seq(a1.pot), h, potOut = claimedPot(a1.pot, 1L)))
        // The oracle pool updated in the transaction that reads it: the script sees the old price.
        val b = fiIn(w, fiBox(w))
        val o = oracle(ctx, w.slump, w.due(0) - 10)
        ok(executor(ctx), recordTx(w, b, w.due(0), 0L, data = Seq(o), extraIns = Seq(o),
          extraOuts = Seq(UTXO(Contract.SIGMA_TRUE, minBox, o.tokens, Seq(ErgoValue.of(w.calm), ErgoValue.of(2))))))
        // The offer's purchase and the bond's repayment in one transaction.
        val f = fillOf(w)
        val g = spendOutput(ok(lender(ctx), fiFillTx(f)), 1)
        val at = w.due(0) - 20
        val price = unitPrice(w)
        val offer = fiOffer(w)
        val asset = g.tokens.head.id
        val ask = inputAt(saleBox(w, asset, price), ctx, 2).withCtxVar(0.toByte, int(0))
        val in = vars(offerIn(offer, ctx, null, 2), Seq(2 -> int(0), 3 -> int(0), 4 -> bytesValue(f.orderIn.bytes), 5 -> int(1), 7 -> int(0)))
        ok(borrower(ctx), txAt(ctx, at, Seq(ask, in, vars(g, Seq(1 -> int(3), 2 -> int(4))), wallet(ctx, borrower(ctx), 6, at, borrowerFunds)) ++ gas(w),
          Seq(payoutBox(w, ask.id, price), offerDelivery(UTXO(lenderTree(ctx), minBox, Seq(Token(asset, 1L))), in.id),
            continuationOf(w, offer, in.id, ergOutOf(w, offer, price, primary = false), price), repaid(w, g, at), returned(w, g)), borrower(ctx).getAddress, Seq(g)))
      }
    }
  }

  // ═══ WHICH BOX IS TRUSTED ═════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"look-alikes: no bond with 1 unit, another script or another NFT opens a pot, and no decoy pot settles a repayment ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = w.due(0) + 2
        val bond = fiIn(w, fiBox(w, paid = 1L))
        val pot = potIn(w, potBox(w), h - 16)
        def claim(d: Seq[InputUTXO]): Tx = potClaimTx(w, pot, d, h, home = unit(ctx, w.start))
        ok(lender(ctx), claim(Seq(bond)))
        val b = bond.toUTXO
        Seq("1 unit" -> b.setTokens(Token(bondAsset, 1L) +: w.collateral: _*), "settled" -> b.setContract(scripts(ctx).vault),
          "other NFT" -> b.withRegNum(4, bytesValue(otherNft.getBytes)), "other asset" -> b.setTokens(Token(otherBondAsset, 2L) +: w.collateral: _*),
          "units second" -> b.setTokens(w.collateral ++ Seq(Token(bondAsset, 2L)): _*)).foreach { case (n, u) =>
          withClue(n)(no(lender(ctx), claim(Seq(inputAt(u.setCreationHeight(w.start), ctx, 3)))))
        }
        no(lender(ctx), claim(Nil)); no(lender(ctx), claim(Seq(bond, inputAt(b, ctx, 4))))
        // Repaying with a decoy in place of the pot, for both contract and always-true decoys.
        val real = standingPot(w, bond).get
        notThePot(w, fi(ctx).couponVault).foreach { case (n, d) => withClue(n)(no(borrower(ctx), fiRepayTx(w, bond, h, pots = Seq(d), burnNft = false,
          settle = repaid(w, bond, h)))) }
        no(borrower(ctx), fiRepayTx(w, bond, h, pots = Nil))
        ok(borrower(ctx), fiRepayTx(w, bond, h, pots = Seq(real)))
        // The pot's coupon is not counted toward the interest.
        no(borrower(ctx), fiRepayTx(w, bond, h, pots = Seq(real), settle = repaid(w, bond, h)))
      }
    }

    property(s"a settlement burns the pot, so no claim follows it; a pot left out 1000000 blocks after the start can still be claimed in that block ($kind)") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val a1 = pay(w, fiIn(w, fiBox(w)), Seq.empty, w.due(0) - 10)
        val h = w.due(0)
        no(borrower(ctx), fiRepayTx(w, a1.bond, h, pots = Seq.empty))
        val rep = ok(borrower(ctx), fiRepayTx(w, a1.bond, h, pots = Seq(a1.pot)))
        rep.getOutputsToSpend.asScala.exists(_.getTokens.asScala.exists(_.getId == a1.pot.tokens.head.id)) shouldBe false
        // 1000000 blocks after the start the liquidation may leave the pot out. The claim beside it, shown the spent bond.
        val late = w.start + 1000000
        val vault = spendOutput(ok(executor(ctx), fiLiquidateTx(w, a1.bond, late, pots = Seq.empty)), 0)
        val home = unit(ctx, late - 5)
        no(lender(ctx), potClaimTx(w, a1.pot, Seq(vault), late, home = home, potOut = claimedPot(a1.pot, 1L)))
        val q = ok(lender(ctx), potClaimTx(w, a1.pot, Seq(a1.bond), late, home = home))
        uncollected(w, spendOutput(q, 0)) shouldBe 0L
      }
    }
  }
}
