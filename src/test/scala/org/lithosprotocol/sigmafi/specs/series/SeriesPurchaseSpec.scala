package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}

class SeriesPurchaseSpec extends SeriesSuite {
  import BondSpecBase._
  import ZcStandardSpecBase.{SigUSD, scripts}

  for (kind <- kinds) {
    property(s"$kind average rate: exact to one raw unit below, across and above the kink, up to the cap") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val base = if (w.erg) 9000000000L else 1000L
        val cash = base + (if (w.erg) w.terms(3) + w.terms(4) + fundingSlot else 0L)
        val pool = w.poolIn(w.pool(cash))
        Seq(10, 80, 90, 98).foreach { u =>
          val price = base * u / 100
          val face = w.minimumFace(pool, price)
          withClue(s"$u%: ") {
            accepts(w.runner, w.fill(w.order(price, face), pool))
            rejectsAtSigning(w.runner, w.fill(w.order(price, face - 1L), pool))
          }
        }
        // A repayment the collateral covers, so only the lending cap separates these two.
        accepts(w.runner, w.fill(w.order(base * 98 / 100, base * 98 / 100 * 6 / 5), pool))
        rejectsAtSigning(w.runner, w.fill(w.order(base * 98 / 100 + 1, base * 98 / 100 * 6 / 5), pool))
        // Hand-worked: 80% at the kink averages (4% + 10%) / 2 = 7% a year.
        val price = base * 8 / 10
        val interest = BigInt(price) * 700 * (maturity - w.h) / yearBps
        BigInt(w.minimumFace(pool, price) - price - w.fixed) should (be >= interest and be <= interest + 1)
      }
    }

    property(s"$kind splitting a loan at one height never lowers its interest, and each part pays the loan charge") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val unit = if (w.erg) 10000000L else 1L
        val start = w.poolIn(w.pool(1000 * unit, 1000 * unit * w.units))
        val paid = Seq(1, 2, 4).map { parts =>
          (1 to parts).foldLeft((start, 0L)) { case ((in, sum), _) =>
            val p = w.lend(in, 920 * unit / parts)
            (p.pool, sum + p.face - p.price)
          }._2
        }
        info(s"$kind interest and charges on 920 units in 1, 2 and 4 loans: ${paid.mkString(", ")}")
        (paid(1) - paid.head) should be >= w.fixed
        (paid(2) - paid(1)) should be >= 2 * w.fixed
      }
    }

    property(s"$kind a purchase signed at one height is still valid when a later block includes it") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val pool = w.poolIn()
        // Signed for `w.h` at the smallest repayment; the bytes do not change while the chain moves on.
        val f = w.order(face = w.minimumFace(pool, w.basicPrice))
        (0 to 8).foreach(d => withClue(s"+$d: ")(accepts(w.runner, w.fill(f, pool, height = w.h + d))))
        rejectsAtSigning(w.runner, w.fill(f, pool, height = w.h + 9))
        // The pool enforces the window itself: the bond keeps its own valid start in both of these.
        def stamped(start: Int) = w.fill(w.order(face = w.minimumFace(pool, w.basicPrice, start)), pool, start = start)
        accepts(w.runner, stamped(w.h - 8))
        rejectsAtSigning(w.runner, stamped(w.h - 9))
        rejectsAtSigning(w.runner, stamped(w.h + 1))
        // An older stamp charges for more blocks, never fewer.
        w.minimumFace(pool, w.basicPrice, w.h - 8) should be >= w.minimumFace(pool, w.basicPrice)
        rejectsAtSigning(w.runner, w.fill(f, pool, start = w.h, editSlot = _.setCreationHeight(w.h - 8)))
      }
    }

    property(s"$kind lending waits for its first height and stops at the minimum term") {
      withCtx { ctx =>
        val later = World(ctx, kind, _.updated(22, ctx.getHeight + 11L))
        val f = later.order()
        rejectsAtSigning(later.runner, later.fill(f, later.poolIn()))
        accepts(later.runner, later.fill(moveFill(f, later.h + 1), later.poolIn()))
        val short = World(ctx, kind, _.updated(1, maturity - ctx.getHeight - 10L))
        accepts(short.runner, short.fill(short.order(), short.poolIn()))
        rejectsAtSigning(short.runner, short.fill(moveFill(short.order(), short.h + 1), short.poolIn()))
        // The slot's older stamp cannot stand in for the real remaining term.
        rejectsAtSigning(short.runner, short.fill(short.order(), short.poolIn(), height = short.h + 1))
      }
    }

    property(s"$kind the slot and the pool must record slope, reserve, debt, series and borrower exactly") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val pool = w.poolIn()
        val f = w.order()
        val (price, face) = (w.basicPrice, f.data.head)
        accepts(w.runner, w.fill(f, pool))
        val s = Seq(1L, face, price, w.slope(face, price, w.h), w.terms(4))
        for (i <- s.indices; d <- Seq(-1L, 1L)) withClue(s"pool R4($i) $d: ") {
          rejectsAtSigning(w.runner, w.fill(f, pool, editPool = _.withRegNum(4, longsValue(s.updated(i, s(i) + d): _*))))
        }
        val t = w.slotFor(f, pool, price, w.h, primary = true).parseCollReg[Long](4).toArray.toSeq
        for (i <- t.indices) withClue(s"slot R8($i): ") {
          rejectsAtSigning(w.runner, w.fill(f, pool, editSlot = _.withRegNum(8, longsValue(t.updated(i, t(i) + 1): _*))))
        }
        Seq[UTXO => UTXO](_.withRegNum(7, w.slotIds(borrower = otherTree(ctx))), _.withRegNum(7, w.slotIds(id = markerId)),
          _.withRegNum(7, bytesValue(lpId.getBytes)), _.withRegNum(9, byteValue(Cash)), _.subValue(1L),
          _.setContract(otherTree(ctx)), _.removeToken(markerId, 1)).foreach { e =>
          rejectsAtSigning(w.runner, w.fill(f, pool, editSlot = e))
        }
        (Seq[UTXO => UTXO](_.subValue(1L), _.setContract(otherTree(ctx)), _.withRegNum(7, emptyBytes),
          _.withRegNum(5, longsValue(w.terms.updated(3, 2000000L): _*)), _.withRegNum(6, emptyBytes),
          _.removeToken(lpId, 1)) ++ (if (w.erg) Nil else Seq((u: UTXO) => u.removeToken(SigUSD, 1L)))).foreach { e =>
          rejectsAtSigning(w.runner, w.fill(f, pool, editPool = e))
        }
      }
    }

    property(s"$kind the collateral policy, operation, maturity and loan limits are each enforced") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val pool = w.poolIn()
        val f = w.order()
        rejectsAtSigning(w.runner, w.fill(w.order(end = maturity + 1), pool))
        rejectsAtSigning(w.runner, w.fill(f, pool, data = Seq(oracleBox(f, created = w.h - 31))))
        rejectsAtSigning(w.runner, w.fill(f, pool, data = Nil))
        rejectsAtSigning(w.runner, w.fill(f, pool, policy = alwaysTrue(ctx)))
        rejectsAtSigning(w.runner, w.fill(f, w.poolIn(w.pool(policy = neverTrue(ctx))), policy = neverTrue(ctx)))
        def running(s: org.lithosprotocol.sigmafi.mutations.Contract)(b: InputUTXO) = at(w.purchase(pool, s), 4, 3)
        accepts(w.runner, w.fill(f, pool, witness = running(w.c.fillPrimary)))
        rejectsAtSigning(w.runner, w.fill(f, pool, witness = running(w.c.sweepSlots)))
        rejectsAtSigning(w.runner, w.fill(f, pool, witness = running(alwaysTrue(ctx))))
        rejectsAtSigning(w.runner, w.fill(f, pool, witness = b => at(b, 2, 0)))
        for ((i, v) <- Seq(7 -> (w.basicPrice + 1), 4 -> (batchingFee + 1), 5 -> 21000L)) withClue(s"term $i: ") {
          val v2 = World(ctx, kind, _.updated(i, v))
          rejectsAtSigning(v2.runner, v2.fill(v2.order(), v2.poolIn()))
        }
        val one = World(ctx, kind, _.updated(21, 1L))
        accepts(one.runner, one.fill(one.order(), one.poolIn()))
        rejectsAtSigning(one.runner, one.fill(one.order(collateral = defaultCollateral :+ Token(secondCollateral, 1L)), one.poolIn()))
      }
    }

    property(s"$kind secondary: any genuine unit at the price paid, with at least the pool's own reserve and counting no more") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val same = Listing(w, w.terms(4))
        import same.{buy, f, payout}
        accepts(w.runner, buy())
        (1 to 8).foreach(d => accepts(w.runner, buy(height = w.h + d)))
        rejectsAtSigning(w.runner, buy(height = w.h + 9))
        rejectsAtSigning(w.runner, buy(origin = w.order(face = f.data.head + 1).orderIn.bytes))
        rejectsAtSigning(w.runner, buy(state = inputAt(f.bond.setContract(scripts(ctx).vault), ctx, 7)))
        rejectsAtSigning(w.runner, buy(oracle = oracleBox(f, created = w.h - 31)))
        rejectsAtSigning(w.runner, buy(paid = payout.withRegNum(5, ErgoValue.of(2L))))
        rejectsAtSigning(w.runner, buy(paid = payout.withRegNum(4, emptyBytes)))
        rejectsAtSigning(w.runner, buy(editSlot = _.withRegNum(4, bytesValue(lpId.getBytes))))
        rejectsAtSigning(w.runner, buy(editSlot = _.withRegNum(7, w.slotIds(borrower = otherTree(ctx)))))
        rejectsAtSigning(w.runner, buy(editPool = _.subValue(1L)))
        val waiting = World(ctx, kind, _.updated(22, w.h + 1L))
        rejectsAtSigning(w.runner, buy(in = waiting.poolIn()))

        // A bond its seller made with a larger reserve must not raise the price later entrants pay.
        val large = if (w.erg) 300000000L else 150000000L
        val padded = Listing(w, large)
        accepts(w.runner, padded.buy())
        rejectsAtSigning(w.runner, padded.buy(reserve = large))
        // Over 5% of the repayment the policy refuses the bond whatever is counted.
        rejectsAtSigning(w.runner, Listing(w, Parameters.OneErg).buy())
        rejectsAtSigning(w.runner, padded.buy(reserve = w.terms(4) + 1))
        // Under the pool's own term nobody might be paid enough to liquidate it, whatever the slot records.
        for (less <- Seq(0L, minFee, w.terms(4) - 1L)) withClue(s"reserve $less: ") {
          val thin = Listing(w, less)
          rejectsAtSigning(w.runner, thin.buy())
          rejectsAtSigning(w.runner, thin.buy(reserve = w.terms(4)))
        }
      }
    }

    property(s"$kind secondary: each link from the ask to the order, the slot and the books is the pool's own check") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val same = Listing(w, w.terms(4))
        import same.{bond, buy, f, payout}
        // The pool is input 0. Its script is run alone, so the ask cannot refuse in its place.
        def no(why: String, tx: UnsignedTransaction): Unit = withClue(s"$why: ")(scriptAllows(tx, 0) shouldBe false)
        def state(box: UTXO): InputUTXO = inputAt(box, ctx, 31)
        scriptAllows(buy(), 0) shouldBe true
        no("paid to another script", buy(paid = payout.setContract(contractOf(w.runner))))
        no("another ask's tag", buy(paid = payout.withRegNum(4, bytesValue(lpId.getBytes))))
        no("two units named", buy(paid = payout.withRegNum(5, ErgoValue.of(2L))))
        no("a settled bond", buy(state = state(f.bond.setContract(scripts(ctx).vault))))
        no("a look-alike", buy(state = state(f.bond.setContract(otherTree(ctx)))))
        no("one unit", buy(state = state(f.bond.setTokens(Token(f.asset, 1L) +: f.collateral: _*))))
        no("a bond of another maturity", buy(state = state(f.bond.withRegNum(9, longsValue(f.fee, f.start, maturity + 1L)))))
        no("another order's bytes", buy(origin = inputAt(f.order.addValue(1L), ctx, 0).bytes))
        no("a free oracle", buy(oracle = oracleBox(f, price = 0L)))
        no("another NFT", buy(oracle = oracleBox(f, nft = otherBondAsset)))
        no("an oracle from the future", buy(oracle = oracleBox(f, created = w.h + 1)))
        // The slot: what it holds, and every value a sweep or a sale later trusts.
        no("a slot under another script", buy(editSlot = _.setContract(otherTree(ctx))))
        no("an underfunded slot", buy(editSlot = _.subValue(1L)))
        no("the marker left out", buy(editSlot = b => b.setTokens(b.tokens.head)))
        no("a slot already sold", buy(editSlot = _.withRegNum(9, ErgoValue.of(2.toByte))))
        val slot = w.slotFor(f, w.poolIn(), w.basicPrice, w.h, primary = false).parseCollReg[Long](4).toSeq
        slot.indices.foreach(i => no(s"slot R8($i)", buy(editSlot = _.withRegNum(8, longsValue(slot.updated(i, slot(i) + 1L): _*)))))
        Seq(4, 5, 6).foreach(r => no(s"slot R$r", buy(editSlot = _.withRegNum(r, bytesValue(lpId.getBytes)))))
        // The books: every total moves by exactly this loan, and the reserve of units does not move.
        (0 to 4).foreach(i => no(s"pool R4($i)", buy(editPool = b => { val s = b.parseCollReg[Long](0).toSeq
          b.withRegNum(4, longsValue(s.updated(i, s(i) + 1L): _*)) })))
        no("units taken from the reserve", buy(editPool = b => b.setTokens((b.tokens.head - 1L) +: b.tokens.tail: _*)))
        // Limits of this series.
        def under(term: Int, v: Long): UnsignedTransaction = { val x = World(ctx, kind, _.updated(term, v)); Listing(x, x.terms(4)).buy() }
        scriptAllows(under(7, w.basicPrice), 0) shouldBe true
        no("under the smallest loan", under(7, w.basicPrice + 1L))
        no("more tokens than the series takes", { val x = World(ctx, kind, _.updated(21, 1L)); val l = Listing(x, x.terms(4))
          l.buy(state = state(l.f.bond.setTokens(l.bond.tokens :+ Token(stableToken, 1L): _*))) })
        bond.tokens.size shouldBe 2
      }
    }

    property(s"$kind a priced order with a fill guard fills beside the pool's own policy") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val f = w.order()
        val duration = maturity - w.h
        def priced(max: Long, ratio: Long): Flow = {
          val data = f.data.updated(3, 30L).updated(6, 2L).updated(9, ratio)
          val hashes = ErgoValue.of(sigma.Colls.fromArray(Array(w.zc.curveOrderPricing, w.zc.fillGuard)
            .map(c => sigma.Colls.fromArray(c.hashedValueBytes)))(sigma.collRType(sigma.ByteType)),
            ErgoType.collType(org.ergoplatform.appkit.scalaapi.scalaByteType))
          val order = f.order.setContract(w.zc.pricedOrder).withRegNum(4, longsValue(data: _*))
            .withRegNum(8, hashes).withRegNum(9, longsValue(max, 20000L, 18000L, 30L, 20000L, duration))
          val in = inputAt(order, ctx, 0).withCtxVar(1, liqVar(w.zc.fillGuard)).withCtxVar(2, liqVar(w.zc.curveOrderPricing))
          f.copy(order = order, orderIn = in, data = data,
            bond = f.bond.withRegNum(4, bytesValue(in.id.getBytes)).withRegNum(6, longsValue(data: _*))
              .setTokens((Token(in.id, 2L) +: f.collateral): _*),
            principal = f.principal.withRegNum(4, bytesValue(in.id.getBytes)))
        }
        accepts(w.runner, w.fill(priced(duration, 16000L), w.poolIn()))
        rejectsAtSigning(w.runner, w.fill(priced(duration - 1L, 16000L), w.poolIn()))
        rejectsAtSigning(w.runner, w.fill(priced(duration, 50000L), w.poolIn()))
      }
    }
  }
}
