package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{SeriesPoolCompiler, SeriesPoolContracts}

class SeriesPoolRefreshSpec extends SeriesPoolRefreshChecks(SeriesPoolContracts)

abstract class SeriesPoolRefreshChecks(compiler: SeriesPoolCompiler) extends SeriesPoolSuite(compiler) {
  import BondSpecBase._

  private val bounty = 10000000L
  private val age = 525600

  for (kind <- kinds) {
    property(s"$kind pool refresh: age, stamp, bounty, floor and all immutable fields") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val now = ctx.getHeight + age + 1
        val before = w.pool()
        val after = before.subValue(bounty).setCreationHeight(now)
        def renew(out: UTXO = after, input: UTXO = before, h: Int = now) =
          buildAt(ctx, h, Seq(at(op(inputAt(input, ctx, 0), w.p.refresh), 4, 0), funding(ctx, w.runner, 2)),
            Seq(out), w.runner.getAddress)
        accepts(w.runner, renew())
        accepts(w.runner, renew(after.setCreationHeight(now - 999)))
        rejectsAtSigning(w.runner, renew(after.setCreationHeight(now - 1), h = now - 1))
        Seq(after.setCreationHeight(now - 1000), after.setCreationHeight(now + 1), after.subValue(1),
          after.withRegNum(4, longsValue(0, 1, 0)), after.withRegNum(5, longsValue(1L)),
          after.withRegNum(6, emptyBytes), after.withRegNum(7, emptyBytes),
          after.withRegNum(7, ErgoValue.of(7L)), after.setContract(otherTree(ctx)),
          after.removeToken(lpId, 1)).foreach { out => rejectsAtSigning(w.runner, renew(out)) }
        val floor = before.setValue(minBox)
        accepts(w.runner, renew(floor.setCreationHeight(now), floor))
      }
    }

    property(s"$kind slot refresh: every state, fee floors, untouched auction clock and distinct successors") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val now = ctx.getHeight + age + 1
        val slot = w.purchase(w.order(), inputAt(w.pool(), ctx, 3),
          if (w.erg) principalErg else 600L, primary = true)._1
        val ready = w.ready(30000000L, 100, 100, 90)
        val lot = w.ready(30000000L, 100, 100, 90, state = 1, start = w.h, tail = defaultCollateral)
        def renew(in: UTXO, out: UTXO, h: Int = now) =
          buildAt(ctx, h, Seq(at(inputAt(in, ctx, 0), 9, 0), funding(ctx, w.runner, 4)), Seq(out), w.runner.getAddress)
        Seq(slot.addValue(bounty), ready, lot).foreach { in =>
          val out = in.subValue(bounty).setCreationHeight(now)
          accepts(w.runner, renew(in, out))
          rejectsAtSigning(w.runner, renew(in, out.setCreationHeight(now - 1), now - 1))
          Seq(out.subValue(1), out.withRegNum(7, emptyBytes), out.withRegNum(8, longsValue(0)),
            out.setCreationHeight(now - 1000), out.setContract(otherTree(ctx)),
            out.withRegNum(9, ErgoValue.of(3.toByte))).foreach(bad => rejectsAtSigning(w.runner, renew(in, bad)))
        }
        val kept = slot.setValue(minBox + 2 * minFee).setCreationHeight(now)
        accepts(w.runner, renew(slot, kept))
        rejectsAtSigning(w.runner, renew(slot, kept.subValue(1)))
        val first = at(inputAt(ready, ctx, 0), 9, 0)
        val second = inputAt(ready, ctx, 1)
        val refreshed = ready.setCreationHeight(now).subValue(bounty)
        def two(i: Int) = buildAt(ctx, now, Seq(first, at(second, 9, i)), Seq(refreshed, refreshed), w.runner.getAddress)
        accepts(w.runner, two(1))
        rejectsAtSigning(w.runner, two(0))
      }
    }

    property(s"$kind guard isolation: neither a slot nor an intent can use a pool refresh as authorization") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val now = ctx.getHeight + age + 1
        val before = w.pool(count = 1L, face = 100L, principal = 90L)
        val restored = before.setCreationHeight(now).subValue(bounty)
        val pool = at(op(inputAt(before, ctx, 0), w.p.refresh), 4, 0)
        val ready = at(inputAt(w.ready(minBox + minFee, 100, 100, 90), ctx, 1), 1, 0)
        val intent = inputAt(UTXO(w.p.intent, minBox + minFee, Seq(Token(lpId, 5)),
          Seq(bytesValue(hashOf(lenderTree(ctx))), bytesValue(lpId.getBytes),
            longsValue(1, 1, minFee, now + 1))), ctx, 2)
        def refresh(extra: Seq[InputUTXO]) = buildAt(ctx, now, pool +: extra, Seq(restored), w.runner.getAddress)
        accepts(w.runner, refresh(Nil))
        rejectsAtSigning(w.runner, refresh(Seq(ready)))
        rejectsAtSigning(w.runner, refresh(Seq(intent)))
        val secondPool = w.pool(id = otherBondAsset, marker = secondCollateral)
        val second = at(op(inputAt(secondPool, ctx, 5), w.p.refresh), 4, 1)
        val secondOut = secondPool.subValue(bounty).setCreationHeight(now)
        rejectsAtSigning(w.runner, buildAt(ctx, now, Seq(pool, second), Seq(restored, secondOut), w.runner.getAddress))
      }
    }
  }
}
