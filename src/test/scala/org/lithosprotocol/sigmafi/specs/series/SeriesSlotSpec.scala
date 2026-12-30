package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}

class SeriesSlotSpec extends SeriesSuite {
  import BondSpecBase._
  import ZcStandardSpecBase.{SigUSD, scripts}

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

    property(s"$kind auction prices: what is missing to 110% halves every 60 blocks to its share of the floor, holds to block 90, and is nothing at 180") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val face = if (w.erg) 1000000000L else 1000L
        val unit = face / 1000
        // A tenth of the face is there already, so all of the face is missing to 110%.
        val held = face / 10
        val lot = inputAt(w.settled(Auction, face, held, w.h, defaultCollateral), ctx, 1)
        // In thousandths: 1000, 750 after 30 blocks, 8/11 of 1000 from block 33 to 90, then down by a ninetieth a block.
        Seq(0 -> 1000.0, 30 -> 750.0, 32 -> 2200.0 / 3, 33 -> 8000.0 / 11, 60 -> 8000.0 / 11, 90 -> 8000.0 / 11, 91 -> 8000.0 * 89 / 990, 135 -> 4000.0 / 11,
          179 -> 8000.0 / 990, 180 -> 0.0, 181 -> 0.0, 5000 -> 0.0).foreach { case (t, thousandths) =>
          val price = w.lotCost(lot, w.h + t)
          withClue(s"$t blocks, $price: ") {
            math.abs(price - thousandths * unit) should be <= 1.0
            BigDecimal(price) should be >= BigDecimal(thousandths * unit) - BigDecimal("0.001")
            accepts(w.runner, w.sale(lot, w.h + t, held + price))
            rejectsAtSigning(w.runner, w.sale(lot, w.h + t, held + price - 1))
          }
        }
        rejectsAtSigning(w.runner, w.sale(lot, w.h + 180, held, editNext = _.addToken(defaultCollateral.head)))
        // 77% raised before: 33% is missing. It keeps 8/11 of that, 24%, and not the 3% by which the cash is short of 80%.
        val most = inputAt(w.settled(Auction, face, 770 * unit, w.h, defaultCollateral), ctx, 1)
        w.lotCost(most, w.h) shouldBe 330 * unit
        w.lotCost(most, w.h + 60) shouldBe 240 * unit
        accepts(w.runner, w.sale(most, w.h + 60, 1010 * unit))
        rejectsAtSigning(w.runner, w.sale(most, w.h + 60, 1010 * unit - 1))
        // The same for a lot that already held the floor: 90% there, 20% missing.
        w.lotCost(inputAt(w.settled(Auction, face, 900 * unit, w.h, defaultCollateral), ctx, 1), w.h + 60) shouldBe ceilDiv(BigInt(200 * unit) * 8, 11)
      }
    }

    property(s"$kind auction: the series keeps all it raises, and naming the borrower changes nothing") {
      withCtx { ctx =>
        val w = World(ctx, kind, _.updated(16, 25000L))
        val face = if (w.erg) 1000000000L else 1000L
        val lot = inputAt(w.settled(Auction, face, face / 10, w.h, defaultCollateral), ctx, 1)
        val total = face / 10 + w.lotCost(lot, w.h)
        total shouldBe face * 5 / 2
        accepts(w.runner, w.sale(lot, w.h, total))
        // Over what a loan owes, and still none of it leaves.
        val part = if (w.erg) minBox else 1L
        rejectsAtSigning(w.runner, w.sale(lot, w.h, total - part, Some(part)))
        rejectsAtSigning(w.runner, w.sale(lot, w.h, w.owed(face), Some(total - w.owed(face))))
        // A lot that holds the opening in cash is free, but its cash stays.
        val full = inputAt(w.settled(Auction, face, 3 * face, w.h, defaultCollateral), ctx, 1)
        accepts(w.runner, w.sale(full, w.h, 3 * face))
        rejectsAtSigning(w.runner, w.sale(full, w.h, 3 * face - 1))
        rejectsAtSigning(w.runner, w.buyPart(full, w.h, w.parted(full, w.h, Whole / 2)))
      }
    }

    property(s"$kind auction in parts: each pays its share, the count and the lot stay exact, and the last part is no bargain") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val random = new scala.util.Random(20261230L)
        val face = if (w.erg) 1000000000L else 1000L
        val nft = Token(secondCollateral, 1L)
        for (i <- 1 to 5) withClue(s"case $i: ") {
          val held = face * random.nextInt(100) / 100
          val first = inputAt(w.settled(Auction, face, held, w.h, Seq(Token(collateralToken, 500L + random.nextInt(500)), nft),
            nano = 2 * minBox + random.nextInt(2000000000)), ctx, 1)
          var lot = first
          var at = w.h
          for (_ <- 1 to 3) {
            at += random.nextInt(30)
            val after = w.countOf(lot) - 100000L - random.nextInt((w.countOf(lot) / 2).toInt)
            val next = w.parted(lot, at, after)
            rejectsAtSigning(w.runner, w.buyPart(lot, at, w.parted(lot, at, after, w.lotCost(lot, at, after) - 1L)))
            rejectsAtSigning(w.runner, w.buyPart(lot, at, next.setTokens(next.tokens.map(t => if (t.id == collateralToken) t - 1L else t): _*)))
            rejectsAtSigning(w.runner, w.buyPart(lot, at, next.setTokens(next.tokens.init: _*)))
            if (!w.erg) rejectsAtSigning(w.runner, w.buyPart(lot, at, next.subValue(1L)))
            lot = output(accepts(w.runner, w.buyPart(lot, at, next)), 0)
            lot.tokens.last shouldBe nft
          }
          at += random.nextInt(math.max(1, w.h + 90 - at))
          val cost = w.lotCost(lot, at)
          BigInt(cost) * Whole should be >= BigInt(w.lotCost(first, w.h + 90)) * w.countOf(lot)
          val total = w.proceeds(lot) + cost
          total should be >= face * 8 / 10
          rejectsAtSigning(w.runner, w.sale(lot, at, total - 1L))
          accepts(w.runner, w.sale(lot, at, total))
        }
      }
    }

    property(s"$kind auction in parts: at least 0.01% a time, nothing joins the lot, and terms, clock and owner never change") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val face = if (w.erg) 1000000000L else 1000L
        val held = face / 10
        val lot = inputAt(w.settled(Auction, face, held, w.h, Seq(Token(collateralToken, 100000L), Token(stableToken, 9L)), nano = 20 * minBox), ctx, 1)
        val now = w.h + 10
        def ok(next: UTXO, at: Int = now): Unit = accepts(w.runner, w.buyPart(lot, at, next))
        def no(next: UTXO, at: Int = now): Unit = rejectsAtSigning(w.runner, w.buyPart(lot, at, next))
        val half = w.parted(lot, now, Whole / 2)
        ok(half)
        ok(w.parted(lot, now, Whole - 100000L))
        no(w.parted(lot, now, Whole - 99999L))
        no(w.parted(lot, now, Whole, 5L))
        // Another count than the one paid for, nothing or less left, and bytes after it.
        no(half.withRegNum(4, w.count(Whole / 2 - 1000000L)))
        Seq(0L, -1L, Long.MinValue).foreach(n => no(w.parted(lot, now, Whole / 2, w.lotCost(lot, now) * 2).withRegNum(4, w.count(n))))
        no(half.withRegNum(4, bytesValue(half.parseCollReg[Byte](0).toArray :+ 0.toByte)))
        no(half.withRegNum(4, emptyBytes))
        no(half.withRegNum(5, w.count(held + 1L)))
        no(half.withRegNum(6, bytesValue(Array[Byte](1))))
        val t = lot.parseCollReg[Long](4).toArray.toSeq
        for (i <- t.indices) no(half.withRegNum(8, longsValue(t.updated(i, t(i) + 1L): _*)))
        no(half.withRegNum(7, w.slotIds(borrower = otherTree(ctx))))
        Seq[Byte](Holding, Cash, 3).foreach(s => no(half.withRegNum(9, byteValue(s))))
        no(half.setContract(otherTree(ctx)))
        no(half.setTokens(half.tokens.tail :+ half.tokens.head: _*))
        // More may stay than must, in the lot's order and with no newcomer.
        ok(half.setTokens(half.tokens.map(x => if (x.id == collateralToken) x + 5L else x): _*))
        no(half.setTokens(half.tokens.dropRight(2) ++ half.tokens.takeRight(2).reverse: _*))
        val spare = funding(ctx, w.runner, 8, slack, Seq(Token(otherBondAsset, 1L)))
        val joined = buildAt(ctx, now, Seq(at(lot, 0, 0).withCtxVar(8, liqVar(w.settlement)), spare, funding(ctx, w.runner, 6, 3 * slack, w.currency(20 * w.seed))),
          Seq(half.setTokens(half.tokens :+ Token(otherBondAsset, 1L): _*)), w.runner.getAddress)
        rejectsAtSigning(w.runner, joined)
        // A token swapped for as much of a worthless one, and the currency over two entries, which only the script can be asked about.
        def judged(next: UTXO): Boolean = scriptAllows(buildAt(ctx, now, Seq(at(lot, 0, 0).withCtxVar(8, liqVar(w.settlement)),
          funding(ctx, w.runner, 6, 3 * slack, w.currency(20 * w.seed) :+ Token(otherBondAsset, 100000L))), Seq(next), w.runner.getAddress), 0)
        judged(half) shouldBe true
        judged(half.setTokens(half.tokens.map(x => if (x.id == collateralToken) Token(otherBondAsset, x.amount) else x): _*)) shouldBe false
        if (!w.erg) {
          val i = half.tokens.indexWhere(_.id == SigUSD)
          judged(half.setTokens(half.tokens.updated(i, half.tokens(i) - 1L) :+ Token(SigUSD, 1L): _*)) shouldBe false
        }
        // No part without the rule, and none once the price is nothing: that would only move the slot.
        rejectsAtSigning(w.runner, w.buyPart(lot, now, half, rule = None))
        ok(w.parted(lot, w.h + 179, Whole / 2), w.h + 179)
        no(w.parted(lot, w.h + 180, Whole / 2), w.h + 180)
        no(w.parted(lot, w.h + 180, Whole / 2, 100L), w.h + 180)
        // A slot still on sale cannot be swept.
        val left = output(accepts(w.runner, w.buyPart(lot, now, half)), 0)
        val one = Seq(1L, face, face / 2, w.slope(face, face / 2, w.h), w.terms(4))
        rejectsAtSigning(w.runner, w.sweep(inputAt(w.pool(state = one), ctx, 0), Seq(left), Nil, left.value - w.terms(15), w.proceeds(left), now))
      }
    }

    property(s"$kind a cash slot returns only to its own series, which gives up no unit for it") {
      withCtx { ctx =>
        val w = World(ctx, kind)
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
          // A buyer pays in SigUSD, and nothing else will do.
          val lot = inputAt(w.settled(Auction, face, face / 10, w.h, Seq(Token(collateralToken, 5000L))), ctx, 1)
          val total = face / 10 + w.lotCost(lot, w.h + 50)
          accepts(w.runner, w.sale(lot, w.h + 50, total))
          rejectsAtSigning(w.runner, w.sale(lot, w.h + 50, total, editNext = u => u.setTokens(u.tokens.head, Token(collateralToken, total))))
        }
      }
    }

    property(s"$kind a defaulted loan from the live bond, handed over whole: cash comes in at the pull, anything else goes on sale") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val p = w.lend(w.poolIn(), w.basicPrice, collateral = Nil)
        val vault = w.liquidate(p)
        if (w.erg) {
          // All ERG, 14 against a face near 6. A rule that hands all of it over leaves all of it with the series.
          def pull(less: Long, others: Seq[UTXO] = Nil) = w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = false, maturity, less), maturity, others,
            rule = Some(w.settlement))
          val slot = output(accepts(w.runner, pull(0L)), 0)
          rejectsAtSigning(w.runner, pull(1L))
          rejectsAtSigning(w.runner, pull(5 * minBox, Seq(tagged(borrowerTree(ctx), 5 * minBox, p.slot.id))))
          rejectsAtSigning(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = false, maturity), maturity))
          // An ERG-only lot needs no auction, and cannot be sent to one.
          rejectsAtSigning(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = true, maturity), maturity))
          val swept = output(accepts(w.runner, w.sweep(p.pool, Seq(slot), Nil, slot.value - w.terms(15), 0L, maturity)), 0)
          w.cash(swept) shouldBe w.seed - p.price - w.terms(3) - w.terms(4) - 2 * minFee + vault.value
        } else {
          // SigUSD loans secured by ERG always go to auction.
          Seq(None, Some(w.settlement)).foreach(r =>
            rejectsAtSigning(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = false, maturity), maturity, rule = r)))
          val lot = output(accepts(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = true, maturity), maturity)), 0)
          val price = ceilDiv(BigInt(p.face) * 11, 10)
          w.lotCost(lot, maturity) shouldBe price
          output(accepts(w.runner, w.sale(lot, maturity, price)), 0).tokens(1).amount shouldBe price
          // ERG alone, with no token beside it, is a lot like any other: never free, and sold in parts.
          rejectsAtSigning(w.runner, w.sale(lot, maturity, price - 1L))
          rejectsAtSigning(w.runner, w.sale(lot, maturity, 0L))
          val half = w.parted(lot, maturity, Whole / 2)
          accepts(w.runner, w.buyPart(lot, maturity, half))
          rejectsAtSigning(w.runner, w.buyPart(lot, maturity, half.subValue(1L)))
          rejectsAtSigning(w.runner, w.buyPart(lot, maturity, w.parted(lot, maturity, Whole / 2, w.lotCost(lot, maturity, Whole / 2) - 1L)))
        }
        // Neither a liquidated vault nor a running auction can be swept as a repayment.
        rejectsAtSigning(w.runner, w.sweep(p.pool, Seq(p.slot), Seq(vault), vault.value, 0L, maturity))
      }
    }

    property(s"$kind the slot writes the count: a whole lot, and the lending currency it came with") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val p = w.lend(w.poolIn(), w.basicPrice)
        val held = if (w.erg) 5000000000L else 321L
        val vault = inputAt(w.liquidate(p).toUTXO.setValue(if (w.erg) held else 3 * minBox)
          .setTokens(Seq(Token(p.f.asset, 2L), defaultCollateral.head) ++ w.currency(held): _*), ctx, 40)
        val good = w.pulled(p.slot, vault, auction = true, maturity)
        def pull(next: UTXO) = w.pull(p.slot, vault, next, maturity)
        val lot = output(accepts(w.runner, pull(good)), 0)
        (w.countOf(lot), w.countOf(lot, 5), w.proceeds(lot)) shouldBe ((Whole, held, held))
        for (by <- Seq(-1L, 1L)) {
          rejectsAtSigning(w.runner, pull(good.withRegNum(4, w.count(Whole + by))))
          rejectsAtSigning(w.runner, pull(good.withRegNum(5, w.count(held + by))))
        }
        for (r <- 4 to 5) rejectsAtSigning(w.runner, pull(good.withRegNum(r, emptyBytes)))
        rejectsAtSigning(w.runner, pull(good.withRegNum(6, w.count(0L))))
        // A repayment carries no count.
        val paid = w.repay(p, maturity - 1)
        val ready = w.pulled(p.slot, paid, auction = false, maturity)
        accepts(w.runner, w.pull(p.slot, paid, ready, maturity))
        for (r <- 4 to 6) rejectsAtSigning(w.runner, w.pull(p.slot, paid, ready.withRegNum(r, w.count(Whole)), maturity))
        val terms = ready.parseCollReg[Long](4).toArray.toSeq
        rejectsAtSigning(w.runner, w.pull(p.slot, paid, ready.withRegNum(8, longsValue(terms.updated(9, maturity.toLong): _*)), maturity))
      }
    }

    property(s"$kind a lot already in the lending currency comes in whole at the pull, and nobody can auction it") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val p = w.lend(w.poolIn(), w.basicPrice)
        val paid = ceilDiv(BigInt(p.face) * 110, 100)
        def settled(nano: Long, tail: Seq[Token] = Nil): InputUTXO = inputAt(w.liquidate(p).toUTXO
          .setValue(if (w.erg) paid else nano).setTokens((Token(p.f.asset, 2L) +: w.currency(paid)) ++ tail: _*).setCreationHeight(maturity), ctx, 40)
        def take(vault: InputUTXO, less: Long = 0L, shave: Long = 0L, rule: Option[Contract] = Some(w.settlement)): UnsignedTransaction = {
          val next = w.pulled(p.slot, vault, auction = false, maturity, (if (w.erg) less else 0L) + shave)
          w.pull(p.slot, vault, if (w.erg) next else next.setTokens(next.tokens.head +: w.currency(vault.tokens(1).amount - less): _*), maturity, rule = rule)
        }
        def auction(vault: InputUTXO, height: Int = maturity) =
          w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = true, height), height)

        val vault = settled(minBox)
        val slot = output(accepts(w.runner, take(vault)), 0)
        rejectsAtSigning(w.runner, auction(vault))
        rejectsAtSigning(w.runner, take(vault, rule = None))
        rejectsAtSigning(w.runner, take(vault, shave = 1L))
        rejectsAtSigning(w.runner, take(vault, less = 1L))
        // Not into the auction state by way of the rule either, whose count would then be the unit's name.
        def edited(edit: UTXO => UTXO) = w.pull(p.slot, vault, edit(w.pulled(p.slot, vault, auction = false, maturity)), maturity, rule = Some(w.settlement))
        accepts(w.runner, edited(identity))
        rejectsAtSigning(w.runner, edited(_.withRegNum(4, p.slot.registers.head).withRegNum(5, p.slot.registers(1)).withRegNum(9, byteValue(Auction))))
        for (r <- 4 to 6) rejectsAtSigning(w.runner, edited(_.withRegNum(r, w.count(1L))))
        accepts(w.runner, w.sweep(p.pool, Seq(slot), Nil, slot.value - w.terms(15), if (w.erg) 0L else paid, maturity))

        // Any other token still has to be sold.
        val mixed = settled(minBox, defaultCollateral)
        accepts(w.runner, auction(mixed))
        rejectsAtSigning(w.runner, take(mixed))
        // Not even for more currency than the lot has tokens: taking cash in is no sale.
        if (!w.erg) rejectsAtSigning(w.runner, w.snatch(p.slot, mixed, maturity))
        if (!w.erg) {
          // So has ERG worth selling, over 0.01.
          accepts(w.runner, take(settled(10000000L)))
          rejectsAtSigning(w.runner, auction(settled(10000000L)))
          accepts(w.runner, auction(settled(10000001L)))
          rejectsAtSigning(w.runner, take(settled(10000001L)))
        }
        // Left for 2,160 blocks, it may take the auction's path instead, where it is still only taken as it is, at once.
        rejectsAtSigning(w.runner, auction(vault, maturity + 2160))
        val late = maturity + 2161
        val held = output(accepts(w.runner, auction(vault, late)), 0)
        accepts(w.runner, w.sale(held, late, paid))
        rejectsAtSigning(w.runner, w.sale(held, late, paid - 1L))
      }
    }

    property(s"$kind thirty collateral tokens still fit every box from purchase to sale") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val many = (1 to 30).map(i => Token(ErgoId.create(f"$i%02x" * 32), Long.MaxValue))
        val p = w.lend(w.poolIn(), w.basicPrice, collateral = many)
        // An ERG lot with less than 110% in ERG, or there would be nothing left to ask for the tokens.
        val vault = if (w.erg) inputAt(w.liquidate(p).toUTXO.setValue(Parameters.OneErg), ctx, 40) else w.liquidate(p)
        def started(clock: Int) = {
          val u = w.pulled(p.slot, vault, auction = true, maturity)
          u.withRegNum(8, longsValue(u.parseCollReg[Long](4).toArray.toSeq.updated(9, clock.toLong): _*))
        }
        val lot = output(accepts(w.runner, w.pull(p.slot, vault, started(maturity), maturity)), 0)
        // A SigUSD lot gains an entry for its currency with the first part.
        val part = output(accepts(w.runner, w.buyPart(lot, maturity + 5, w.parted(lot, maturity + 5, Whole * 3 / 4))), 0)
        Seq(p.slot, p.bond, p.pool, vault, lot, part).foreach { b =>
          b.bytes.length should be <= 4096
          b.value should be >= 360L * b.bytes.length
        }
        info(s"$kind bytes with 30 tokens: slot ${p.slot.bytes.length}, bond ${p.bond.bytes.length}, lot ${lot.bytes.length}, after a part ${part.bytes.length}")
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

    property(s"$kind two sales in one transaction need two successors") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val face = if (w.erg) 1000000000L else 1000L
        val lots = (0 to 1).map(i => inputAt(w.settled(Auction, face, face / 10, w.h, Seq(Token(collateralToken, 1000L))), ctx, i))
        val now = w.h + 20
        val all = w.sale(lots.head, now, face / 10 + w.lotCost(lots.head, now)).getOutputs.get(0)
        val sold = InputUTXO(all.convertToInputWith(dummyTxId, 0)).toUTXO
        val part = w.parted(lots.head, now, Whole / 2)
        def two(outs: Seq[UTXO], successor: Int) = {
          def ruled(l: InputUTXO, i: Int) = at(l, 0, i).withCtxVar(8, liqVar(w.settlement))
          buildAt(ctx, now, Seq(ruled(lots.head, 0), ruled(lots(1), successor), funding(ctx, w.runner, 6, 3 * slack, w.currency(20 * w.seed))), outs, w.runner.getAddress)
        }
        for (next <- Seq(sold, part)) {
          accepts(w.runner, two(Seq(next, next), 1))
          rejectsAtSigning(w.runner, two(Seq(next, next), 0))
        }
        accepts(w.runner, two(Seq(sold, part), 1))
      }
    }
  }
}
