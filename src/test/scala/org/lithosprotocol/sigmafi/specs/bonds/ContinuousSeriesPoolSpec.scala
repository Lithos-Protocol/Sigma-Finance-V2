package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token}
import org.lithosprotocol.sigmafi.standard.{ContinuousSeriesPoolContracts, SeriesPoolContracts}

/** Run the common signed paths with the original 22-term contracts and independent pins. */
class ContinuousSeriesPoolExchangeSpec extends SeriesPoolExchangeChecks(ContinuousSeriesPoolContracts)
class ContinuousSeriesPoolRefreshSpec extends SeriesPoolRefreshChecks(ContinuousSeriesPoolContracts)
class ContinuousSeriesPoolPurchaseSpec extends SeriesPoolPurchaseChecks(ContinuousSeriesPoolContracts)
class ContinuousSeriesPoolSlotSpec extends SeriesPoolSlotChecks(ContinuousSeriesPoolContracts) {
  for (kind <- kinds) {
    property(s"$kind original NAV can issue different amounts depending on sweep order") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val h = w.h + 253
        val supply = w.seed * w.scale
        val amount = w.seed / 10
        // A flat 10% curve isolates settlement timing from changes in utilization.
        val request = genesis(w, _.updated(0, 1000L).updated(11, 1000L))
        val minted = accepts(w.runner, request.tx())
        val f = if (w.erg) w.order(collateral = Seq(Token(ZcStandardSpecBase.SigUSD, 2500L)),
          collateralValue = org.ergoplatform.appkit.Parameters.OneErg) else w.order()
        val fill = accepts(w.runner, w.fill(f, output(minted, 1)))
        val slot = output(fill, 0)
        val bond = output(fill, 1)
        val pool = output(fill, 3)
        val pos = Position(w, f, slot, bond, pool)
        // Alternative settlements of the same live bond. Neither touches the pool.
        val paid = pos.repay(h - 1)
        val sold = pos.sellHalfway(pos.startEarlyAuction(w.h + 1))
        val face = pos.face
        val b = BigInt(2628000000L)
        val q = b + 1000L * (maturity - h)
        def cash(in: InputUTXO) = if (w.erg) in.value - minBox else in.tokens(2).amount
        val modeled = (amount * q * supply / (cash(pool) * q + face * b)).toLong

        // Two alternative signed transaction chains at one height, with the same settlement.
        def settle(current: InputUTXO, direct: Boolean): InputUTXO = {
          val recovered = if (direct) face else face * 45 / 100
          val net = if (direct) slot.value + paid.value - 2 * minFee else sold.value - minFee
          val source = if (direct) slot else sold
          val next = w.credit(current, net, recovered, -1, -face, -pos.price).setCreationHeight(h)
          output(accepts(w.runner, w.sweep(current, Seq(source), next, if (direct) Seq(paid) else Nil, height = h)), 0)
        }
        def subscribe(current: InputUTXO, units: Long) =
          output(accepts(w.runner, w.deposit(current, amount, units, h)), 0)

        rejectsAtSigning(w.runner, w.deposit(pool, amount, modeled + 1, h))
        for (direct <- Seq(true, false)) {
          val depositFirst = settle(subscribe(pool, modeled), direct)
          val realized = settle(pool, direct)
          val actual = (BigInt(amount) * supply / cash(realized)).toLong
          val sweepFirst = subscribe(realized, actual)
          rejectsAtSigning(w.runner, w.deposit(realized, amount, actual + 1, h))
          cash(depositFirst) shouldBe cash(sweepFirst)
          depositFirst.tokens(1) shouldBe sweepFirst.tokens(1)
          depositFirst.tokens.head.amount shouldBe issued - supply - modeled
          sweepFirst.tokens.head.amount shouldBe issued - supply - actual
          if (direct) modeled should be > actual else modeled should be < actual
          info(s"$kind repayment=$direct, raw shares before sweep $modeled, after sweep $actual")
        }
      }
    }
  }
}

class ContinuousSeriesPoolMintSpec extends SeriesPoolMintChecks(ContinuousSeriesPoolContracts) {
  for (kind <- kinds) {
    property(s"$kind continuous genesis can lend immediately and rejects hybrid counterparties") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val hybrid = SeriesPoolContracts.compile(ctx)(w.market)
        val g = genesis(w)
        val mint = accepts(w.runner, g.tx(atHeight = w.h))
        val pool = output(mint, 1)
        pool.parseCollReg[Long](1).length shouldBe 22
        rejectsAtSigning(w.runner, g.tx(pool = g.initial.setContract(hybrid.guard)))
        rejectsAtSigning(w.runner, g.tx(pool = g.initial.withRegNum(6, bytesValue(hybrid.pins(w.zc.policy)))))
        rejectsAtSigning(w.runner, genesis(w, _ :+ w.h.toLong).tx())

        val f = w.order()
        val fill = accepts(w.runner, w.fill(f, pool))
        val slot = output(fill, 0).toUTXO
        rejectsAtSigning(w.runner, w.fill(f, pool, slot = slot.setContract(hybrid.slot)))
        val deposit = w.deposit(pool, w.seed / 10, w.seed * w.scale / 10, w.h)
        accepts(w.runner, deposit)
        w.p.trees.zip(hybrid.trees).foreach { case ((name, a), (_, b)) =>
          withClue(name) { a.hashedPropBytesHex should not equal b.hashedPropBytesHex }
        }
      }
    }
  }
}

class ContinuousSeriesPoolLiquiditySpec extends SeriesPoolLiquidityChecks(ContinuousSeriesPoolContracts) {
  import BondSpecBase._

  for (kind <- kinds) {
    property(s"$kind continuous deposits at and above the kink, minimum size and zero NAV") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val unit = if (w.erg) 10000000L else 1L
        val amount = 100 * unit
        val supply = w.seed * w.scale
        val cash = 100 * unit
        val b = BigInt(2628000000L)
        for ((p, rate) <- Seq((800L, 1000L), (1800L, 3000L))) {
          // 80% and 90% post-deposit utilization, against the 80% kink.
          val face = p * unit * 11 / 10
          val in = inputAt(w.pool(cash, supply, 1L, face, p * unit), ctx, 0)
          val q = b + rate * (maturity - w.h)
          val max = (amount * q * supply / (cash * q + face * b)).toLong
          accepts(w.runner, w.deposit(in, amount, max, w.h))
          rejectsAtSigning(w.runner, w.deposit(in, amount, max + 1, w.h))
        }
        val lost = inputAt(w.pool(0L, supply), ctx, 0)
        rejectsAtSigning(w.runner, w.deposit(lost, amount, 1L, w.h))
        val largeOnly = inputAt(w.pool(terms = w.basicTerms.updated(13, amount + 1)), ctx, 0)
        rejectsAtSigning(w.runner, w.deposit(largeOnly, amount, amount * w.scale, w.h))
      }
    }

    property(s"$kind continuous NAV uses post-deposit utilization and a one-unit share bound") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val unit = if (w.erg) 10000000L else 1L
        val supply = 1000000000L
        val cash = 200 * unit
        val before = w.pool(cash, supply, 1, 880 * unit, 800 * unit)
        val pool = inputAt(before, ctx, 0)
        // Post-deposit U = 2/3. The 400-to-1000 segment requires exactly 900 bps.
        val b = BigInt(2628000000L)
        val q = b + 900L * (maturity - w.h)
        val bound = (cash * q * supply / (cash * q + 880 * unit * b)).toLong
        def deposit(n: Long, h: Int = w.h, extra: Long = 0L) = w.deposit(pool, cash, n, h, extra)
        accepts(w.runner, deposit(bound))
        accepts(w.runner, deposit(bound - 1))
        rejectsAtSigning(w.runner, deposit(bound + 1))
        rejectsAtSigning(w.runner, deposit(bound, h = w.h + 1))
        rejectsAtSigning(w.runner, deposit(1, h = w.basicTerms(6).toInt))
        accepts(w.runner, deposit(1, h = w.basicTerms(6).toInt - 1))
        if (!w.erg) {
          rejectsAtSigning(w.runner, deposit(bound, extra = -1))
          accepts(w.runner, deposit(bound, extra = batchingFee))
        }
        val nearCap = inputAt(w.pool(cash, maxShares - 1, 1, 880 * unit, 800 * unit), ctx, 0)
        accepts(w.runner, w.deposit(nearCap, cash, 1, w.h))
        rejectsAtSigning(w.runner, w.deposit(nearCap, cash, 2, w.h))

        // Each intent is floored separately using that same post-batch rate.
        val each = bound / 2
        val budget = if (w.erg) 0L else minBox
        def batch(move: Long = 0L, skim: Long = 0L) = {
          val ins = (1 to 2).map(i => intent(w, cash / 2, i, minimum = each, reserveBudget = budget))
          val outs = ins.zipWithIndex.map { case (in, i) =>
            tagged(lenderTree(ctx), minBox + budget - (if (i == 0) skim else 0L), in.id,
              Seq(Token(lpId, each + (if (i == 0) move else -move))))
          }
          val next = w.pool(2 * cash, supply + 2 * each, 1, 880 * unit, 800 * unit)
          lp(w, before, Some(next), ins, outs, w.h)
        }
        accepts(w.runner, batch())
        rejectsAtSigning(w.runner, batch(move = 1))
        if (!w.erg) rejectsAtSigning(w.runner, batch(skim = 1))
      }
    }

    property(s"$kind continuous deposits accept only their own liquidity expression and intent script") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val hybrid = SeriesPoolContracts.compile(ctx)(w.market)
        val amount = w.seed / 10
        val units = amount * w.scale
        val pool = inputAt(w.pool(), ctx, 0)
        val next = w.pool(w.seed + amount, w.seed * w.scale + units, nano = w.buffer + (w.buffer - minBox) / 10)
        val request = intent(w, amount, 1)
        val foreign = inputAt(request.toUTXO.setContract(hybrid.intent), ctx, 1)
        def execute(in: InputUTXO, operation: Contract) = {
          val payout = tagged(lenderTree(ctx), minBox, in.id, Seq(Token(lpId, units)))
          buildAt(ctx, w.h, Seq(at(op(pool, operation), 4, 1), in, funding(ctx, w.runner, 2)),
            Seq(payout, next), w.runner.getAddress)
        }
        accepts(w.runner, execute(request, w.p.depositRedeem))
        rejectsAtSigning(w.runner, execute(request, hybrid.depositRedeem))
        rejectsAtSigning(w.runner, execute(foreign, w.p.depositRedeem))
      }
    }
  }
}
