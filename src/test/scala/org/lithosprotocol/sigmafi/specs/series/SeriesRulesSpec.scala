package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}
import org.lithosprotocol.sigmafi.standard.SeriesContracts

/**
 * The two expressions a series chooses beside its collateral policy. A second rule of each kind runs a loan from
 * purchase to sweep. Then rules that allow everything, refuse everything or belong to another series meet the
 * contracts around them, which must hold whatever a rule says.
 */
class SeriesRulesSpec extends SeriesSuite {
  import BondSpecBase._
  import ZcStandardSpecBase.SigUSD

  private val flatBps = 900L
  private val discountBps = 300L
  private val maxAge = 40L
  private val lastBlocks = 2160L

  private object Compiled {
    private val cache = scala.collection.mutable.Map.empty[(String, Kind), Contract]
    def apply(ctx: BlockchainContext, name: String, kind: Kind): Contract = synchronized(cache.getOrElseUpdate(name -> kind,
      SeriesContracts.compileRule(ctx, name, if (kind == ErgBond) org.lithosprotocol.sigmafi.standard.Market.Erg
        else org.lithosprotocol.sigmafi.standard.Market.SigUsd)))
  }
  /** Flat pricing reads the first extra term, oracle settlement the last two. */
  private def experimental(ctx: BlockchainContext, kind: Kind, edit: Vector[Long] => Vector[Long] = identity): World =
    World(ctx, kind, t => edit(t ++ Vector(flatBps, discountBps, maxAge)),
      Some(Compiled(ctx, "EXP_Series_FlatRatePricing", kind)), Some(Compiled(ctx, "EXP_Series_OracleSettlement", kind)))

  private def flatFace(w: World, price: Long, start: Int): Long =
    price + w.fixed + ceilDiv(BigInt(price) * flatBps * (maturity - start), yearBps)

  /** What the slot's last resort asks on top of the currency held, `late` blocks after the auction ran out. */
  private def extra(w: World, face: Long, late: Long): Long =
    ceilDiv(BigInt(face) * w.terms(16) * (lastBlocks - late).max(0L), BigInt(10000L) * lastBlocks)
  private def end(w: World): Int = (w.terms(19) + w.terms(20)).toInt

  for (kind <- kinds) {
    property(s"$kind a flat-rate series: both purchase paths price to the raw unit, at any utilization") {
      withCtx { ctx =>
        val w = experimental(ctx, kind)
        val base = if (w.erg) 9000000000L else 1000L
        val pool = w.poolIn(w.pool(base + (if (w.erg) w.terms(3) + w.terms(4) + fundingSlot else 0L)))
        Seq(10, 80, 98).foreach { u =>
          val price = base * u / 100
          val face = flatFace(w, price, w.h)
          withClue(s"$u%: ") {
            accepts(w.runner, w.fill(w.order(price, face), pool))
            rejectsAtSigning(w.runner, w.fill(w.order(price, face - 1L), pool))
          }
        }
        // The lending cap is the operation's own, not the rule's.
        accepts(w.runner, w.fill(w.order(base * 98 / 100, base * 98 / 100 * 6 / 5), pool))
        rejectsAtSigning(w.runner, w.fill(w.order(base * 98 / 100 + 1, base * 98 / 100 * 6 / 5), pool))
        val face = flatFace(w, w.basicPrice, w.h)
        accepts(w.runner, Listing(w, w.terms(4), face).buy())
        rejectsAtSigning(w.runner, Listing(w, w.terms(4), face - 1).buy())
        // Without its parameter the rule refuses everything, and a negative rate is no discount.
        val bare = World(ctx, kind, identity, Some(w.pricing))
        rejectsAtSigning(bare.runner, bare.fill(bare.order(), bare.poolIn()))
        val negative = World(ctx, kind, _ :+ -1L, Some(w.pricing))
        rejectsAtSigning(negative.runner, negative.fill(negative.order(), negative.poolIn()))
      }
    }

    property(s"$kind an oracle-priced settlement, from the loan to the sweep, with a second pricing rule beside it") {
      withCtx { ctx =>
        val w = experimental(ctx, kind)
        val g = genesis(w)
        val pool = output(accepts(w.runner, g.tx()), 1)
        val price = w.basicPrice
        val collateral = if (w.erg) Seq(Token(SigUSD, 1500L)) else Nil
        val f = w.order(price, flatFace(w, price, w.h), collateral = collateral)
        val filled = accepts(w.runner, w.fill(f, pool))
        val p = Position(f, output(filled, 0), output(filled, 1), output(filled, 3), price)
        val vault = w.liquidate(p)
        val lot = output(accepts(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = true, maturity), maturity)), 0)

        val held = if (w.erg) lot.value - w.terms(15) - 2 * minBox else 0L
        val sold = if (w.erg) ceilDiv(BigInt(1500L) * w.rate * (10000 - discountBps), 1000000)
          else ceilDiv(BigInt(lot.value - w.terms(15) - minBox) * 100 * (10000 - discountBps), BigInt(w.rate) * 10000)
        val owed = w.owed(p.face)
        val surplus = held + sold - owed
        surplus should be > 0L
        val at = maturity + 5
        def oracle(rate: Long = w.rate, age: Int = 0) = Seq(oracleBox(f, rate, created = at - age))
        def buy(refund: Long = surplus, data: Seq[InputUTXO] = oracle(), kept: Long = owed, rule: Option[Contract] = Some(w.settlement)) =
          w.sale(lot, at, kept, Some(refund), data = data, rule = rule)
        rejectsAtSigning(w.runner, buy(surplus - 1))
        rejectsAtSigning(w.runner, buy(surplus + 1, kept = owed - 1))
        accepts(w.runner, buy(data = oracle(age = maxAge.toInt)))
        rejectsAtSigning(w.runner, buy(data = oracle(age = maxAge.toInt + 1)))
        rejectsAtSigning(w.runner, buy(data = Nil))
        // The rule a default series would run is not this series' rule.
        rejectsAtSigning(w.runner, buy(rule = Some(w.c.auctionSettlement)))
        val done = output(accepts(w.runner, buy()), 0)
        val swept = output(accepts(w.runner,
          w.sweep(p.pool, Seq(done), Nil, done.value - w.terms(15), if (w.erg) 0L else owed, maturity + 6)), 0)
        w.state(swept) shouldBe Seq(0L, 0L, 0L, 0L, 0L)
        w.cash(swept) - w.cash(p.pool) shouldBe owed + (if (w.erg) 2 * minBox else 0L)
      }
    }

    property(s"$kind an oracle-priced settlement divides a lot already in the lending currency at the pull") {
      withCtx { ctx =>
        val w = experimental(ctx, kind, _.updated(24, 0L))
        val price = w.basicPrice
        val f = w.order(price, flatFace(w, price, w.h))
        val signed = accepts(w.runner, w.fill(f, w.poolIn()))
        val p = Position(f, output(signed, 0), output(signed, 1), output(signed, 3), price)
        val paid = 2 * p.face
        val surplus = paid - w.owed(p.face)
        def vault(nano: Long = minBox, tail: Seq[Token] = Nil) = inputAt(w.liquidate(p).toUTXO.setValue(if (w.erg) paid else nano)
          .setTokens((Token(p.f.asset, 2L) +: w.currency(paid)) ++ tail: _*).setCreationHeight(maturity), ctx, 40)
        def divide(v: InputUTXO, back: Long = surplus, less: Long = surplus, shave: Long = 0L): UnsignedTransaction = {
          val next = w.pulled(p.slot, v, auction = false, maturity, (if (w.erg) less else minBox) + shave)
          w.pull(p.slot, v, next.setTokens(next.tokens.head +: w.currency(paid - less): _*), maturity,
            Seq(tagged(borrowerTree(ctx), if (w.erg) back else minBox, p.slot.id, w.currency(back))), Some(1), rule = Some(w.settlement))
        }
        accepts(w.runner, divide(vault()))
        rejectsAtSigning(w.runner, divide(vault(), back = surplus - 1L))
        rejectsAtSigning(w.runner, divide(vault(), shave = 1L))
        rejectsAtSigning(w.runner, divide(vault(tail = defaultCollateral)))
        if (!w.erg) {
          rejectsAtSigning(w.runner, w.snatch(p.slot, vault(tail = defaultCollateral), maturity))
          accepts(w.runner, divide(vault(10000000L)))
          rejectsAtSigning(w.runner, divide(vault(10000001L)))
        }
      }
    }

    property(s"$kind a lot its rule cannot price is trapped only until the last resort, which pays the series alone") {
      withCtx { ctx =>
        val face = if (kind == ErgBond) 1000000000L else 1000L
        val held = face / 10
        for (w <- Seq(experimental(ctx, kind), World(ctx, kind, identity, None, Some(neverTrue(ctx))))) {
          val lot = inputAt(w.settled(Auction, face, held, w.h, defaultCollateral), ctx, 1)
          val fee = Seq(oracleBox(w.order(), created = w.h + 10))
          rejectsAtSigning(w.runner, w.sale(lot, w.h + 10, 5 * face, data = fee))
          // Not one block before the auction has run out, at any price.
          rejectsAtSigning(w.runner, w.sale(lot, w.h + end(w), 5 * face, rule = None))
          for (late <- Seq(1L, lastBlocks / 2, lastBlocks - 1)) withClue(s"$late late: ") {
            val least = held + extra(w, face, late)
            accepts(w.runner, w.sale(lot, w.h + end(w) + late.toInt, least, rule = None))
            rejectsAtSigning(w.runner, w.sale(lot, w.h + end(w) + late.toInt, least - 1, rule = None))
          }
          val free = w.h + end(w) + lastBlocks.toInt
          val sold = output(accepts(w.runner, w.sale(lot, free, held, rule = None)), 0)
          rejectsAtSigning(w.runner, w.sale(lot, free, held - 1, rule = None))
          rejectsAtSigning(w.runner, w.sale(lot, free, held, rule = None, editNext = _.addToken(defaultCollateral.head)))
          rejectsAtSigning(w.runner, w.sale(lot, free, held, rule = None, editNext = _.withRegNum(9, byteValue(Auction))))
          // The lot is gone and the final sweep is open.
          val one = Seq(1L, face, face / 2, w.slope(face, face / 2, w.h), w.terms(4))
          accepts(w.runner, w.sweep(inputAt(w.pool(state = one), ctx, 0), Seq(sold), Nil, sold.value - w.terms(15),
            if (w.erg) 0L else held, free))
        }
      }
    }

    property(s"$kind the last resort is no way around the default rule: it opens later, costs more, and takes a lot sold in part too") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val face = if (w.erg) 1000000000L else 1000L
        val held = face / 10
        val whole = inputAt(w.settled(Auction, face, held, w.h, Seq(Token(collateralToken, 1000L))), ctx, 1)
        val half = output(accepts(w.runner, w.buyPart(whole, w.h + 40, w.parted(whole, w.h + 40, Whole / 2))), 0)
        for (lot <- Seq(whole, half)) withClue(s"${w.countOf(lot)} left: ") {
          val cash = w.proceeds(lot)
          val now = w.h + end(w) + 1
          // By the rule it is free by now, but never its cash.
          accepts(w.runner, w.sale(lot, now, cash))
          rejectsAtSigning(w.runner, w.sale(lot, now, cash - 1))
          rejectsAtSigning(w.runner, w.sale(lot, now, cash, rule = None))
          rejectsAtSigning(w.runner, w.sale(lot, now, cash + extra(w, face, 1L) - 1, rule = None))
          accepts(w.runner, w.sale(lot, now, cash + extra(w, face, 1L), rule = None))
        }
      }
    }

    property(s"$kind a pricing rule that allows everything still cannot lend under cost, over the cap or off the books") {
      withCtx { ctx =>
        val w = World(ctx, kind, identity, Some(alwaysTrue(ctx)))
        val pool = w.poolIn()
        val cost = w.basicPrice + w.fixed
        // At cost the repayment covers nothing but the price and the loan's own costs, on both paths.
        accepts(w.runner, w.fill(w.order(face = cost), pool))
        rejectsAtSigning(w.runner, w.fill(w.order(face = cost - 1), pool))
        accepts(w.runner, Listing(w, w.terms(4), cost).buy())
        rejectsAtSigning(w.runner, Listing(w, w.terms(4), cost - 1).buy())
        val f = w.order()
        accepts(w.runner, w.fill(f, pool))
        val s = Seq(1L, f.data.head, w.basicPrice, w.slope(f.data.head, w.basicPrice, w.h), w.terms(4))
        for (i <- s.indices) withClue(s"pool R4($i): ") {
          rejectsAtSigning(w.runner, w.fill(f, pool, editPool = _.withRegNum(4, longsValue(s.updated(i, s(i) + 1): _*))))
        }
        val t = w.slotFor(f, pool, w.basicPrice, w.h, primary = true).parseCollReg[Long](4).toArray.toSeq
        for (i <- t.indices) withClue(s"slot R8($i): ") {
          rejectsAtSigning(w.runner, w.fill(f, pool, editSlot = _.withRegNum(8, longsValue(t.updated(i, t(i) + 1): _*))))
        }
        rejectsAtSigning(w.runner, w.fill(f, pool, editSlot = _.withRegNum(8, longsValue(t :+ 0L: _*))))
        rejectsAtSigning(w.runner, w.fill(f, pool, editPool = _.subValue(1L)))
        rejectsAtSigning(w.runner, w.fill(f, pool, data = Seq(oracleBox(f, created = w.h - 31)))) // the policy still runs
        val base = if (w.erg) 9000000000L else 1000L
        val tight = w.poolIn(w.pool(base + (if (w.erg) w.terms(3) + w.terms(4) + fundingSlot else 0L)))
        accepts(w.runner, w.fill(w.order(base * 98 / 100, base * 98 / 100 * 6 / 5), tight))
        rejectsAtSigning(w.runner, w.fill(w.order(base * 98 / 100 + 1, base * 98 / 100 * 6 / 5), tight))
      }
    }

    property(s"$kind purchases run the series' own rules and no others, and a slot carries its settlement rule and parameters") {
      withCtx { ctx =>
        val w = experimental(ctx, kind)
        val pool = w.poolIn()
        val f = w.order()
        accepts(w.runner, w.fill(f, pool))
        for (other <- Seq(alwaysTrue(ctx), w.c.curvePricing, w.settlement, w.zc.policy))
          rejectsAtSigning(w.runner, w.fill(f, pool, rule = other))
        rejectsAtSigning(w.runner, w.fill(f, pool, policy = w.pricing))
        // Naming no pricing rule at all is no way past it.
        rejectsAtSigning(w.runner, w.fill(f, pool, witness = _ => at(op(pool, w.c.fillPrimary).withCtxVar(1, liqVar(w.zc.policy)), 4, 3)))
        rejectsAtSigning(w.runner, Listing(w, w.terms(4)).buy(rule = alwaysTrue(ctx)))
        def named(s: Contract) = bytesValue(lpId.getBytes ++ hashOf(borrowerTree(ctx)) ++ s.hashedValueBytes)
        for (e <- Seq[UTXO => UTXO](_.withRegNum(7, named(alwaysTrue(ctx))), _.withRegNum(7, named(w.c.auctionSettlement)),
          _.withRegNum(7, bytesValue(lpId.getBytes ++ hashOf(borrowerTree(ctx))))))  {
          rejectsAtSigning(w.runner, w.fill(f, pool, editSlot = e))
          rejectsAtSigning(w.runner, Listing(w, w.terms(4)).buy(editSlot = e))
        }
        val t = w.slotFor(f, pool, w.basicPrice, w.h, primary = true).parseCollReg[Long](4).toArray.toSeq
        t.takeRight(3) shouldBe Seq(flatBps, discountBps, maxAge)
        for (bad <- Seq(t.dropRight(1), t.dropRight(3), t :+ 1L, t.updated(15, 0L)))
          rejectsAtSigning(w.runner, w.fill(f, pool, editSlot = _.withRegNum(8, longsValue(bad: _*))))

        // A rule that refuses everything stops lending, and nothing else.
        val closed = World(ctx, kind, identity, Some(neverTrue(ctx)))
        rejectsAtSigning(closed.runner, closed.fill(closed.order(), closed.poolIn()))
        val amount = if (closed.erg) 1000000000L else 100L
        accepts(closed.runner, closed.deposit(closed.poolIn(), amount, closed.sharesFor(closed.poolIn(), amount, closed.h), closed.h))
      }
    }

    property(s"$kind a settlement rule that allows everything can give a lot away, and touch nothing around it") {
      withCtx { ctx =>
        val w = World(ctx, kind, identity, None, Some(alwaysTrue(ctx)))
        val face = if (w.erg) 1000000000L else 1000L
        val lot = inputAt(w.settled(Auction, face, face / 10, w.h, defaultCollateral), ctx, 1)
        // The documented worst case: the whole lot for nothing.
        val gone = output(accepts(w.runner, w.sale(lot, w.h + 1, 0L)), 0)
        val one = Seq(1L, face, face / 2, w.slope(face, face / 2, w.h), w.terms(4))
        accepts(w.runner, w.sweep(inputAt(w.pool(state = one), ctx, 0), Seq(gone), Nil, gone.value - w.terms(15), 0L, w.h + 2))
        val t = lot.parseCollReg[Long](4).toArray.toSeq
        val ids = lot.parseCollReg[Byte](3).toArray
        (Seq[UTXO => UTXO](_.withRegNum(9, byteValue(Auction)), _.withRegNum(9, byteValue(Holding)),
          _.withRegNum(7, bytesValue(secondCollateral.getBytes ++ ids.drop(32))),
          _.withRegNum(7, bytesValue(ids.take(64) ++ w.c.auctionSettlement.hashedValueBytes)),
          _.withRegNum(4, bytesValue(lpId.getBytes)), _.setContract(otherTree(ctx)), _.setTokens(), _.setValue(w.terms(15) + minBox - 1),
          // A sweep credits tokens(1) as cash, so nothing else may sit there.
          _.addToken(defaultCollateral.head)) ++
          t.indices.map(i => (u: UTXO) => u.withRegNum(8, longsValue(t.updated(i, t(i) + 1): _*)))).zipWithIndex.foreach { case (e, i) =>
          withClue(s"edit $i: ")(rejectsAtSigning(w.runner, w.sale(lot, w.h + 1, 0L, editNext = e)))
        }
        // Such a rule may also leave a slot on sale with whatever it likes in it. What the pool relies on still holds.
        val open = w.parted(lot, w.h + 1, 7L, 0L).setTokens(lot.tokens.head)
        val stays = w.buyPart(lot, w.h + 1, _: UTXO)
        accepts(w.runner, stays(open))
        (Seq[UTXO => UTXO](_.withRegNum(9, byteValue(Holding)), _.withRegNum(9, byteValue(Cash)), _.withRegNum(5, w.count(1L)), _.withRegNum(6, w.count(1L)),
          _.withRegNum(7, bytesValue(secondCollateral.getBytes ++ ids.drop(32))), _.setContract(otherTree(ctx)), _.setTokens(),
          _.setValue(w.terms(15) + minBox - 1)) ++ t.indices.map(i => (u: UTXO) => u.withRegNum(8, longsValue(t.updated(i, t(i) + 1): _*)))).zipWithIndex
          .foreach { case (e, i) => withClue(s"open, edit $i: ")(rejectsAtSigning(w.runner, stays(e(open)))) }
        for (other <- Seq(w.c.auctionSettlement, neverTrue(ctx), w.pricing))
          rejectsAtSigning(w.runner, w.sale(lot, w.h + 1, 5 * face, rule = Some(other)))
        rejectsAtSigning(w.runner, w.sale(lot, w.h + 1, 5 * face, rule = None))
        // A slot already in cash leaves only through a sweep.
        val cash = inputAt(w.settled(Cash, face, face), ctx, 1)
        rejectsAtSigning(w.runner, w.sale(cash, w.h + 1, face))

        // Two lots at once each need their own successor, though the rule asks for nothing.
        val lots = (0 to 1).map(i => inputAt(lot.toUTXO, ctx, i))
        val next = UTXO(w.c.slot, w.terms(15) + 2 * minBox, Seq(lot.tokens.head), Seq.fill(3)(emptyBytes) ++ lot.registers.slice(3, 5) :+ byteValue(Cash))
        def two(successor: Int, rule: Option[Contract], height: Int) = {
          def ruled(l: InputUTXO, i: Int) = rule.foldLeft(at(l, 0, i))((b, r) => b.withCtxVar(8, liqVar(r)))
          val each = if (w.erg) next.addValue(face / 10) else next.addToken(Token(SigUSD, face / 10))
          buildAt(ctx, height, Seq(ruled(lots.head, 0), ruled(lots(1), successor), funding(ctx, w.runner, 6)),
            Seq(each, each), w.runner.getAddress)
        }
        val free = w.h + end(w) + lastBlocks.toInt
        for ((rule, height) <- Seq(Some(w.settlement) -> (w.h + 1), None -> free)) {
          accepts(w.runner, two(1, rule, height))
          rejectsAtSigning(w.runner, two(0, rule, height))
        }
      }
    }

    property(s"$kind no settlement rule touches a repayment, a live loan or a refresh") {
      withCtx { ctx =>
        val w = World(ctx, kind, identity, None, Some(alwaysTrue(ctx)))
        val p = w.lend(w.poolIn(), w.basicPrice)
        val any = Some(w.settlement)
        def emptied(slot: InputUTXO) = UTXO(w.c.slot, w.terms(15) + 2 * minBox, Seq(slot.tokens(1)),
          Seq(emptyBytes, emptyBytes, emptyBytes, slot.registers(3), slot.registers(4), byteValue(Cash)))
        val repaid = w.repay(p, maturity - 1)
        accepts(w.runner, w.pull(p.slot, repaid, w.pulled(p.slot, repaid, auction = false, maturity), maturity))
        rejectsAtSigning(w.runner, w.pull(p.slot, repaid, emptied(p.slot), maturity, rule = any))
        rejectsAtSigning(w.runner, w.pull(p.slot, repaid, emptied(p.slot), maturity))
        // The live bond is no vault, so its slot has nothing to pull.
        rejectsAtSigning(w.runner, buildAt(ctx, maturity - 1, Seq(at(p.slot, 0, 0).withCtxVar(8, liqVar(w.settlement)),
          funding(ctx, w.runner, 12)), Seq(emptied(p.slot)), w.runner.getAddress, burn = Seq(Token(p.f.asset, 1L))))
        // A liquidated bond may skip the auction under such a rule, but only into a clean cash slot.
        val vault = w.liquidate(p)
        accepts(w.runner, w.pull(p.slot, vault, emptied(p.slot), maturity, rule = any))
        rejectsAtSigning(w.runner, w.pull(p.slot, vault, emptied(p.slot), maturity))
        rejectsAtSigning(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = false, maturity), maturity, rule = any))
        rejectsAtSigning(w.runner, w.pull(p.slot, vault, emptied(p.slot), maturity, rule = any, burn = 2L))
        // A refresh ignores a rule beside it and still keeps everything.
        val now = ctx.getHeight + 525601
        val lot = w.settled(Auction, if (w.erg) 1000000000L else 1000L, 5L, w.h, defaultCollateral)
        def renew(out: UTXO) = buildAt(ctx, now, Seq(at(inputAt(lot, ctx, 0), 9, 0).withCtxVar(8, liqVar(w.settlement)),
          funding(ctx, w.runner, 4)), Seq(out.setCreationHeight(now)), w.runner.getAddress)
        accepts(w.runner, renew(lot))
        rejectsAtSigning(w.runner, renew(lot.removeToken(defaultCollateral.head.id, 1L)))
      }
    }
  }

  property("an all-ERG lot whose rule fails waits 2160 blocks for the auction state, where the default rule takes it as it is") {
    withCtx { ctx =>
      for (w <- Seq(World(ctx, ErgBond, identity, None, Some(neverTrue(ctx))), World(ctx, ErgBond))) {
        val p = w.lend(w.poolIn(), w.basicPrice, collateral = Nil)
        val vault = w.liquidate(p)
        val ready = maturity + lastBlocks.toInt + 1
        def lot(height: Int) = w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = true, height), height)
        rejectsAtSigning(w.runner, lot(ready - 1))
        val held = output(accepts(w.runner, lot(ready)), 0)
        // It still cannot turn to cash without a rule.
        rejectsAtSigning(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = false, ready), ready))
        if (w.settlement == w.c.auctionSettlement) {
          accepts(w.runner, w.sale(held, ready + 1, vault.value))
          rejectsAtSigning(w.runner, w.sale(held, ready + 1, vault.value - 1))
        } else {
          rejectsAtSigning(w.runner, w.sale(held, ready + 1, vault.value))
          val free = ready + end(w) + lastBlocks.toInt
          accepts(w.runner, w.sale(held, free, vault.value, rule = None))
          rejectsAtSigning(w.runner, w.sale(held, free, vault.value - 1, rule = None))
        }
      }
    }
  }
}
