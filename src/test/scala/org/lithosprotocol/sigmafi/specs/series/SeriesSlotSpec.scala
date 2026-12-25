package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}

class SeriesSlotSpec extends SeriesSuite {
  import BondSpecBase._
  import ZcStandardSpecBase.{SigUSD, scripts}

  private val dust = 1000000L

  for (kind <- kinds) {
    property(s"$kind mint to close: one repaid loan, and the creator redeems everything") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val g = genesis(w)
        val mint = accepts(w.runner, g.tx())
        val p = w.lend(output(mint, 1), w.basicPrice)
        val swept = w.collect(p.pool, p, w.repay(p, maturity - 1), maturity - 1)
        w.state(swept) shouldBe Seq(0L, 0L, 0L, 0L, 0L)
        swept.tokens(1) shouldBe Token(g.input.tokens.head.id, Long.MaxValue)
        w.cash(swept) shouldBe w.seed + p.face - p.price - (if (w.erg) w.terms(3) + 2 * minFee else 0L)
        val owner = lender(ctx)
        val close = buildAt(ctx, maturity, Seq(op(swept, w.c.depositRedeem), output(mint, 0), funding(ctx, owner, 8)),
          Seq(UTXO(lenderTree(ctx), swept.value, swept.tokens.drop(2))), owner.getAddress,
          burn = Seq(Token(g.input.id, issued), swept.tokens(1)))
        accepts(owner, close)
      }
    }

    property(s"$kind a repayment credits the same through a direct sweep and through a pull") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val p = w.lend(w.poolIn(), w.basicPrice)
        val vault = w.repay(p, maturity - 1)
        val direct = w.collect(p.pool, p, vault, maturity)
        val ready = w.pulled(p.slot, vault, auction = false, maturity)
        val cash = output(accepts(w.runner, w.pull(p.slot, vault, ready, maturity)), 0)
        val nano = cash.value - w.terms(15)
        val tokens = if (w.erg) 0L else p.face
        def async(n: Long = nano, t: Long = tokens, edit: UTXO => UTXO = identity) =
          w.sweep(p.pool, Seq(cash), Nil, n, t, maturity, edit)
        val swept = output(accepts(w.runner, async()), 0)
        swept.value shouldBe direct.value
        swept.tokens shouldBe direct.tokens
        rejectsAtSigning(w.runner, async(n = nano - 1))
        if (!w.erg) rejectsAtSigning(w.runner, async(t = tokens - 1))
        for (i <- 1 to 4) rejectsAtSigning(w.runner, async(edit = u => {
          val s = u.parseCollReg[Long](0).toArray.toSeq
          u.withRegNum(4, longsValue(s.updated(i, 1L): _*))
        }))
        Seq[UTXO => UTXO](_.subValue(1L), _.withRegNum(4, bytesValue(lpId.getBytes)), _.withRegNum(9, byteValue(Auction)),
          _.withRegNum(7, w.slotIds(borrower = otherTree(ctx)))).foreach { e =>
          rejectsAtSigning(w.runner, w.pull(p.slot, vault, e(ready), maturity))
        }
        rejectsAtSigning(w.runner, w.pull(p.slot, vault, ready, maturity, burn = 2L))
        // A repayment is the series' in full: nothing may be sent to the borrower.
        val back = tagged(borrowerTree(ctx), if (w.erg) 2 * minBox else minBox, p.slot.id, w.currency(1))
        val less = if (w.erg) ready.subValue(2 * minBox) else ready.removeToken(SigUSD, 1)
        Seq(None, Some(w.settlement)).foreach(r =>
          rejectsAtSigning(w.runner, w.pull(p.slot, vault, less, maturity, Seq(back), Some(1), rule = r)))
      }
    }

    property(s"$kind neither Extinguish nor a two-unit look-alike replaces the pinned vault") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val p = w.lend(w.poolIn(), w.basicPrice, collateral = Nil)
        val vault = w.repay(p, maturity - 1)
        val ready = w.pulled(p.slot, vault, auction = false, maturity)
        accepts(w.runner, w.pull(p.slot, vault, ready, maturity))
        val fake = inputAt(vault.toUTXO.setContract(Contract.SIGMA_TRUE), ctx, 5)
        rejectsAtSigning(w.runner, w.pull(p.slot, fake, ready, maturity))
        val nano = p.slot.value - 2 * minFee + vault.value
        rejectsAtSigning(w.runner, w.sweep(p.pool, Seq(p.slot), Seq(fake), nano, if (w.erg) 0L else p.face, maturity))
        // The borrower's own burn of all three units, with the slot's unit pulled in beside it.
        val owner = funding(ctx, p.f.owner, 8, slack, repaymentAssets(p.f))
        rejectsAtSigning(p.f.owner, buildAt(ctx, maturity, Seq(at(p.slot, 0, 0), p.bond, owner), Seq(ready),
          p.f.owner.getAddress, burn = Seq(Token(p.f.asset, 3L))))
      }
    }

    property(s"$kind auction prices: opening, fall, floor, fallback, and only the excess for a lot rich in currency") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        // Prices are checked below what is owed, so the borrower's part stays out of the way.
        val rich = World(ctx, kind, _.updated(24, 5000L))
        val face = if (w.erg) 1000000000L else 1000L
        def lot(held: Long) = inputAt(rich.settled(Auction, face, held, w.h, defaultCollateral), ctx, 1)
        val held = face / 10
        Seq(0 -> 12000, 50 -> 10500, 100 -> 9000, 150 -> 9000, 200 -> 9000, 250 -> 4500).foreach { case (t, bps) =>
          val total = face * bps / 10000
          withClue(s"$t blocks: ") {
            accepts(w.runner, rich.sale(lot(held), w.h + t, total))
            rejectsAtSigning(w.runner, rich.sale(lot(held), w.h + t, total - 1))
          }
        }
        accepts(w.runner, rich.sale(lot(held), w.h + 300, held + 1))
        rejectsAtSigning(w.runner, rich.sale(lot(held), w.h + 300, held))
        accepts(w.runner, rich.sale(lot(held), w.h + 301, held))
        rejectsAtSigning(w.runner, rich.sale(lot(held), w.h + 301, held - 1))
        rejectsAtSigning(w.runner, rich.sale(lot(held), w.h + 301, held, editNext = _.addToken(defaultCollateral.head)))
        // A lot already holding the floor sells only what is left: 60% of face halfway down.
        val most = face * 9 / 10
        accepts(w.runner, rich.sale(lot(most), w.h + 50, most + face * 6 / 10))
        rejectsAtSigning(w.runner, rich.sale(lot(most), w.h + 50, most + face * 6 / 10 - 1))
      }
    }

    property(s"$kind auction surplus: the series keeps what is owed and the borrower gets the rest") {
      withCtx { ctx =>
        val w = World(ctx, kind, _.updated(16, 25000L))
        val face = if (w.erg) 1000000000L else 1000L
        val owed = w.owed(face)
        val held = face / 10
        val lot = inputAt(w.settled(Auction, face, held, w.h, defaultCollateral), ctx, 1)
        val step = if (w.erg) dust else 1L
        val total = face * 17 / 10 // 250% falls to 90% over 100 blocks: 170% halfway
        def half(kept: Long, refund: Option[Long], editRefund: UTXO => UTXO = identity, point: Boolean = true) =
          w.sale(lot, w.h + 50, kept, refund, editRefund = editRefund, point = point)
        accepts(w.runner, half(owed, Some(total - owed)))
        // The buyer cannot shave the price, the series cannot keep the surplus, nor lose what it is owed.
        rejectsAtSigning(w.runner, half(owed, Some(total - owed - 1)))
        rejectsAtSigning(w.runner, half(total, None))
        rejectsAtSigning(w.runner, half(owed + step, Some(total - owed - step)))
        rejectsAtSigning(w.runner, half(owed - 1, Some(total - owed + 1)))
        rejectsAtSigning(w.runner, half(owed, None))
        rejectsAtSigning(w.runner, half(owed, Some(total - owed), point = false))
        Seq[UTXO => UTXO](_.setContract(otherTree(ctx)), _.withRegNum(4, bytesValue(lpId.getBytes)),
          u => if (w.erg) u.subValue(1L) else u.removeToken(SigUSD, 1L)).foreach { e =>
          rejectsAtSigning(w.runner, half(owed, Some(total - owed), editRefund = e))
        }
        if (!w.erg) rejectsAtSigning(w.runner, half(owed, Some(total - owed), editRefund = _.addToken(defaultCollateral.head)))
        // Under water there is no refund, whatever the buyer offers.
        accepts(w.runner, w.sale(lot, w.h + 100, face * 9 / 10))
        rejectsAtSigning(w.runner, w.sale(lot, w.h + 100, face * 9 / 10, Some(if (w.erg) 5 * minBox else 5L)))
        // A lot holding more than is owed must still return the difference when it goes for nothing.
        val more = 2 * face
        val full = inputAt(w.settled(Auction, face, more, w.h, defaultCollateral), ctx, 1)
        rejectsAtSigning(w.runner, w.sale(full, w.h + 5300, more))
        accepts(w.runner, w.sale(full, w.h + 5300, owed, Some(more - owed)))
        rejectsAtSigning(w.runner, w.sale(full, w.h + 5300, owed, Some(more - owed - 1)))
      }
    }

    property(s"$kind a cash slot returns only to its own series, which gives up no unit for it, and surplus is paid in the currency") {
      withCtx { ctx =>
        val w = World(ctx, kind, _.updated(16, 25000L))
        val face = if (w.erg) 1000000000L else 1000L
        val slot = inputAt(w.settled(Cash, face, face), ctx, 2)
        val t = slot.parseCollReg[Long](4).toArray.toSeq
        def pool(id: ErgoId = lpId, shares: Long = w.seed * w.units) = w.poolIn(w.pool(state = Seq(1L, t.head, t(1), t(10), t(11)), id = id, shares = shares))
        def tx(in: InputUTXO, edit: UTXO => UTXO = identity) =
          w.sweep(in, Seq(slot), Nil, slot.value - w.terms(15), if (w.erg) 0L else face, w.h, editPool = edit)
        accepts(w.runner, tx(pool()))
        // The pool is input 0 and the slot input 1, each judged alone.
        scriptAllows(tx(pool(), u => u.setTokens((u.tokens.head - 1L) +: u.tokens.tail: _*)), 0) shouldBe false
        scriptAllows(tx(pool()), 1) shouldBe true
        scriptAllows(tx(pool(id = otherBondAsset)), 1) shouldBe false
        scriptAllows(tx(pool(shares = issued / 2 + 1L)), 1) shouldBe false
        scriptAllows(tx(inputAt(pool().toUTXO.setContract(otherTree(ctx)), ctx, 1)), 1) shouldBe false
        if (!w.erg) {
          val owed = w.owed(face)
          val lot = inputAt(w.settled(Auction, face, face / 10, w.h, Seq(Token(collateralToken, 5000L))), ctx, 1)
          val due = face * 17 / 10 - owed
          accepts(w.runner, w.sale(lot, w.h + 50, owed, Some(due)))
          rejectsAtSigning(w.runner, w.sale(lot, w.h + 50, owed, Some(due), editRefund = _.setTokens(Token(collateralToken, due))))
        }
      }
    }

    property(s"$kind a defaulted loan from the live bond: the settlement's surplus reaches the borrower") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val p = w.lend(w.poolIn(), w.basicPrice, collateral = Nil)
        val vault = w.liquidate(p)
        val owed = w.owed(p.face)
        if (w.erg) {
          // All ERG, 14 against a face near 6: no auction, and the pull itself divides the proceeds.
          val surplus = vault.value - owed
          surplus should be > 7000000000L
          def split(refund: Long, less: Long, edit: UTXO => UTXO = identity, point: Option[Int] = Some(1)) =
            w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = false, maturity, less), maturity,
              Seq(edit(tagged(borrowerTree(ctx), refund, p.slot.id))), point, rule = Some(w.settlement))
          val done = accepts(w.runner, split(surplus, surplus))
          Seq(None, Some(w.settlement)).foreach(r =>
            rejectsAtSigning(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = false, maturity), maturity, rule = r)))
          rejectsAtSigning(w.runner, split(surplus - 1, surplus))
          rejectsAtSigning(w.runner, split(surplus + 1, surplus + 1))
          rejectsAtSigning(w.runner, split(surplus - dust, surplus - dust))
          accepts(w.runner, split(surplus - dust + 1, surplus - dust + 1))
          rejectsAtSigning(w.runner, split(surplus, surplus, edit = _.setContract(otherTree(ctx))))
          rejectsAtSigning(w.runner, split(surplus, surplus, edit = _.withRegNum(4, bytesValue(p.bond.id.getBytes))))
          rejectsAtSigning(w.runner, split(surplus, surplus, point = None))
          // An ERG-only lot needs no auction, and cannot be sent to one.
          rejectsAtSigning(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = true, maturity), maturity))
          val slot = output(done, 0)
          val swept = output(accepts(w.runner, w.sweep(p.pool, Seq(slot), Nil, slot.value - w.terms(15), 0L, maturity)), 0)
          w.cash(swept) shouldBe w.seed - p.price - w.terms(3) - w.terms(4) - 2 * minFee + owed
        } else {
          // SigUSD loans secured by ERG always go to auction.
          Seq(None, Some(w.settlement)).foreach(r =>
            rejectsAtSigning(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = false, maturity), maturity, rule = r)))
          val lot = output(accepts(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = true, maturity), maturity)), 0)
          val price = ceilDiv(BigInt(p.face) * 12000, 10000)
          val sold = output(accepts(w.runner, w.sale(lot, maturity, owed, Some(price - owed))), 0)
          sold.tokens(1).amount shouldBe owed
        }
        // Neither a liquidated vault nor a running auction can be swept as a repayment.
        rejectsAtSigning(w.runner, w.sweep(p.pool, Seq(p.slot), Seq(vault), vault.value, 0L, maturity))
      }
    }

    property(s"$kind a lot already in the lending currency is divided at the pull, and nobody can auction it") {
      withCtx { ctx =>
        // Without a liquidation charge the 105% a bond pays is more than the series is owed.
        for (charge <- Seq(500L, 0L)) withClue(s"charge $charge: ") {
          val w = World(ctx, kind, _.updated(24, charge).updated(17, 11000L))
          val p = w.lend(w.poolIn(), w.basicPrice)
          val paid = ceilDiv(BigInt(p.face) * 105, 100)
          def settled(nano: Long, tail: Seq[Token] = Nil): InputUTXO = inputAt(w.liquidate(p).toUTXO
            .setValue(if (w.erg) paid else nano).setTokens((Token(p.f.asset, 2L) +: w.currency(paid)) ++ tail: _*).setCreationHeight(maturity), ctx, 40)
          val surplus = paid - w.owed(p.face)
          val due = if (surplus >= (if (w.erg) minBox else 1L)) surplus else 0L
          due > 0L shouldBe charge == 0L && w.owed(p.face) < paid
          def divide(vault: InputUTXO, back: Long = due, less: Long = due, shave: Long = 0L, edit: UTXO => UTXO = identity,
                     rule: Option[Contract] = Some(w.settlement)): UnsignedTransaction = {
            // The refund's own box minimum comes out of the ERG the vault brought.
            val nano = if (w.erg) less else if (back > 0L) minBox else 0L
            val next = w.pulled(p.slot, vault, auction = false, maturity, nano + shave)
            val refund = if (back > 0L) Seq(edit(tagged(borrowerTree(ctx), if (w.erg) back else minBox, p.slot.id, w.currency(back)))) else Nil
            w.pull(p.slot, vault, if (w.erg) next else next.setTokens(next.tokens.head +: w.currency(vault.tokens(1).amount - less): _*),
              maturity, refund, if (back > 0L) Some(1) else None, rule = rule)
          }
          def auction(vault: InputUTXO, height: Int = maturity) =
            w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = true, height), height)

          val vault = settled(minBox)
          val slot = output(accepts(w.runner, divide(vault)), 0)
          rejectsAtSigning(w.runner, auction(vault))
          rejectsAtSigning(w.runner, divide(vault, rule = None))
          rejectsAtSigning(w.runner, divide(vault, shave = 1L))
          if (due > 0L) {
            rejectsAtSigning(w.runner, divide(vault, back = 0L, less = 0L))
            rejectsAtSigning(w.runner, divide(vault, back = due - 1L))
            rejectsAtSigning(w.runner, divide(vault, edit = _.setContract(otherTree(ctx))))
            rejectsAtSigning(w.runner, divide(vault, edit = _.withRegNum(4, bytesValue(p.bond.id.getBytes))))
          } else rejectsAtSigning(w.runner, divide(vault, back = if (w.erg) minBox else 1L, less = if (w.erg) minBox else 1L))
          // Currency can go neither to the puller nor, unasked, to a refund.
          rejectsAtSigning(w.runner, divide(vault, less = due + 1L))
          accepts(w.runner, w.sweep(p.pool, Seq(slot), Nil, slot.value - w.terms(15), if (w.erg) 0L else paid - due, maturity))

          // Any other token still has to be sold.
          val mixed = settled(minBox, defaultCollateral)
          accepts(w.runner, auction(mixed))
          rejectsAtSigning(w.runner, divide(mixed))
          // Not even for more currency than the lot has tokens: a division is no sale.
          if (!w.erg) rejectsAtSigning(w.runner, w.snatch(p.slot, mixed, maturity))
          def opened(v: InputUTXO): InputUTXO = output(accepts(w.runner, auction(v)), 0)
          rejectsAtSigning(w.runner, w.sale(opened(mixed), maturity, paid - due, if (due > 0L) Some(due) else None))
          if (!w.erg) {
            // So has ERG worth selling, over 0.01.
            accepts(w.runner, divide(settled(10000000L)))
            rejectsAtSigning(w.runner, auction(settled(10000000L)))
            rejectsAtSigning(w.runner, w.sale(opened(settled(10000001L)), maturity, paid - due, if (due > 0L) Some(due) else None))
            rejectsAtSigning(w.runner, divide(settled(10000001L)))
          }
          // Left for 21,600 blocks, it may take the auction's path instead, where it is still only divided, at once.
          rejectsAtSigning(w.runner, auction(vault, maturity + 21600))
          val late = maturity + 21601
          val held = output(accepts(w.runner, auction(vault, late)), 0)
          accepts(w.runner, w.sale(held, late, paid - due, if (due > 0L) Some(due) else None))
          rejectsAtSigning(w.runner, w.sale(held, late, paid - due - 1L, if (due > 0L) Some(due) else None))
        }
      }
    }

    property(s"$kind thirty collateral tokens still fit every box from purchase to sale") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val many = (1 to 30).map(i => Token(ErgoId.create(f"$i%02x" * 32), Long.MaxValue))
        val p = w.lend(w.poolIn(), w.basicPrice, collateral = many)
        val vault = w.liquidate(p)
        def started(clock: Int) = {
          val u = w.pulled(p.slot, vault, auction = true, maturity)
          u.withRegNum(8, longsValue(u.parseCollReg[Long](4).toArray.toSeq.updated(9, clock.toLong): _*))
        }
        val lot = output(accepts(w.runner, w.pull(p.slot, vault, started(maturity), maturity)), 0)
        Seq(p.slot, p.bond, p.pool, vault, lot).foreach { b =>
          b.bytes.length should be <= 4096
          b.value should be >= 360L * b.bytes.length
        }
        info(s"$kind bytes with 30 tokens: slot ${p.slot.bytes.length}, bond ${p.bond.bytes.length}, lot ${lot.bytes.length}")
        accepts(w.runner, w.pull(p.slot, vault, started(maturity), maturity + 8))
        rejectsAtSigning(w.runner, w.pull(p.slot, vault, started(maturity), maturity + 9))
        rejectsAtSigning(w.runner, w.pull(p.slot, vault, started(maturity + 1), maturity))
        rejectsAtSigning(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = true, maturity).removeToken(many.head.id, 1L), maturity))
        rejectsAtSigning(w.runner, w.sweep(p.pool, Seq(lot), Nil, lot.value - w.terms(15), 0L, maturity))
      }
    }

    property(s"$kind twelve positions sweep at once, direct and pulled together, and nothing foreign joins") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val face = if (w.erg) 100000000L else 100L
        val price = face * 9 / 10
        val one = Seq(1L, face, price, w.slope(face, price, w.h), w.terms(4))
        def pool(n: Int) = inputAt(w.pool(state = one.map(_ * n)), ctx, 0)
        val value = w.terms(4) + (if (w.erg) face else minBox)
        val net = value + 2 * minBox
        def batch(direct: Int, n: Int = 12, short: Long = 0L, tokens: Long = 0L) = {
          val assets = (1 to direct).map(i => ErgoId.create(f"$i%02x" * 32))
          val holding = assets.zipWithIndex.map { case (id, i) =>
            inputAt(w.settled(Holding, face, 0L, price = price).setValue(fundingSlot)
              .setTokens(Token(id, 1L), Token(markerId, 1L)), ctx, i + 1)
          }
          val ready = (direct + 1 to n).map(i =>
            inputAt(w.settled(Cash, face, face, price = price).setValue(net + w.terms(15)), ctx, i))
          val vaults = assets.zipWithIndex.map { case (id, i) => inputAt(UTXO(scripts(ctx).vault, value,
            Token(id, 2L) +: w.currency(face), Seq(bytesValue(id.getBytes), byteValue(0))), ctx, 20 + i) }
          w.sweep(pool(n), holding ++ ready, vaults, n * net - short, if (w.erg) 0L else n * face - tokens, maturity)
        }
        accepts(w.runner, batch(12))
        accepts(w.runner, batch(6))
        accepts(w.runner, batch(0))
        rejectsAtSigning(w.runner, batch(0, n = 13))
        rejectsAtSigning(w.runner, batch(12, short = 1L))
        if (!w.erg) rejectsAtSigning(w.runner, batch(6, tokens = 1L))
        def single(s: UTXO, extras: Seq[InputUTXO] = Nil) =
          w.sweep(pool(1), Seq(inputAt(s, ctx, 2)), Nil, s.value - w.terms(15), if (w.erg) 0L else face, maturity, extras = extras)
        val good = w.settled(Cash, face, face, price = price)
        accepts(w.runner, single(good))
        rejectsAtSigning(w.runner, single(good.withRegNum(7, w.slotIds(id = secondCollateral))))
        rejectsAtSigning(w.runner, single(w.settled(Cash, face, face, price = price, marker = secondCollateral),
          Seq(funding(ctx, w.runner, 4, slack, Seq(Token(markerId, 1L))))))
      }
    }

    property(s"$kind two sales in one transaction need two successors and two refunds") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val face = if (w.erg) 1000000000L else 1000L
        val owed = w.owed(face)
        val more = 2 * face
        val lots = (0 to 1).map(i => inputAt(w.settled(Auction, face, more, w.h, defaultCollateral), ctx, i))
        val cash = UTXO(w.c.slot, w.terms(15) + (if (w.erg) 2 * minBox + owed else minBox),
          lots.head.tokens.head +: w.currency(owed), lots.head.registers.take(5) :+ byteValue(Cash))
        def refund(l: InputUTXO) = tagged(borrowerTree(ctx), if (w.erg) more - owed else minBox, l.id, w.currency(more - owed))
        def ruled(l: InputUTXO) = l.withCtxVar(8, liqVar(w.settlement))
        def two(successor: Int, back: Int) = buildAt(ctx, w.h + 5300, Seq(at(at(ruled(lots.head), 0, 0), 2, 2),
          at(at(ruled(lots(1)), 0, successor), 2, back), funding(ctx, w.runner, 6)),
          Seq(cash, cash) ++ lots.map(refund), w.runner.getAddress)
        accepts(w.runner, two(1, 3))
        rejectsAtSigning(w.runner, two(0, 3))
        rejectsAtSigning(w.runner, two(1, 2))
      }
    }
  }
}
