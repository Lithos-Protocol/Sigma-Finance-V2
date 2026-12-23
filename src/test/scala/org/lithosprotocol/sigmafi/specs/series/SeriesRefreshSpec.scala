package org.lithosprotocol.sigmafi
package specs.series

import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.BondSpecBase

class SeriesRefreshSpec extends SeriesSuite {
  import BondSpecBase._

  private val bounty = 10000000L
  private val age = 525600

  for (kind <- kinds) {
    property(s"$kind pool refresh: age, stamp, bounty and every carried field") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val now = ctx.getHeight + age + 1
        val before = w.pool(state = Seq(2, 100, 90, 5, 7))
        val after = before.subValue(bounty).setCreationHeight(now)
        def renew(out: UTXO = after, in: UTXO = before, h: Int = now) = buildAt(ctx, h,
          Seq(at(op(inputAt(in, ctx, 0), w.c.refresh), 4, 0), funding(ctx, w.runner, 2)), Seq(out), w.runner.getAddress)
        accepts(w.runner, renew())
        accepts(w.runner, renew(after.setCreationHeight(now - 999)))
        rejectsAtSigning(w.runner, renew(after.setCreationHeight(now - 1), h = now - 1))
        Seq(after.setCreationHeight(now - 1000), after.setCreationHeight(now + 1), after.subValue(1),
          after.withRegNum(4, longsValue(2, 100, 90, 5, 8)), after.withRegNum(5, longsValue(1L)),
          after.withRegNum(6, emptyBytes), after.withRegNum(7, emptyBytes), after.setContract(otherTree(ctx)),
          after.removeToken(lpId, 1)).foreach(bad => rejectsAtSigning(w.runner, renew(bad)))
      }
    }

    property(s"$kind slot refresh: each state keeps its assets, clock and auction mode") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val now = ctx.getHeight + age + 1
        val face = if (w.erg) 1000000000L else 1000L
        val holding = w.settled(Holding, face, 0L).setValue(fundingSlot + bounty)
          .setTokens(Token(bondAsset, 1L), Token(markerId, 1L))
        val cash = w.settled(Cash, face, face, nano = 3 * bounty)
        val lot = w.settled(Auction, face, face / 2, w.h, defaultCollateral, nano = 3 * bounty)
        def renew(in: UTXO, out: UTXO, h: Int = now) = buildAt(ctx, h, Seq(at(inputAt(in, ctx, 0), 9, 0),
          funding(ctx, w.runner, 4)), Seq(out), w.runner.getAddress)
        Seq(holding, cash, lot).foreach { in =>
          val out = in.subValue(bounty).setCreationHeight(now)
          accepts(w.runner, renew(in, out))
          rejectsAtSigning(w.runner, renew(in, out.setCreationHeight(now - 1), now - 1))
          Seq(out.subValue(1), out.withRegNum(7, bytesValue(lpId.getBytes)), out.withRegNum(8, longsValue(0)),
            out.setCreationHeight(now - 1000), out.setContract(otherTree(ctx)), out.withRegNum(9, byteValue(3)))
            .foreach(bad => rejectsAtSigning(w.runner, renew(in, bad)))
        }
        if (w.erg) {
          // Taking the bounty must not drop a lot across the floor into the cheaper pricing rule.
          val edge = w.settled(Auction, face, face * 9 / 10, w.h, defaultCollateral)
          rejectsAtSigning(w.runner, renew(edge, edge.subValue(1).setCreationHeight(now)))
          accepts(w.runner, renew(edge, edge.setCreationHeight(now)))
        }
        def two(i: Int) = {
          val out = cash.subValue(bounty).setCreationHeight(now)
          buildAt(ctx, now, Seq(at(inputAt(cash, ctx, 0), 9, 0), at(inputAt(cash, ctx, 1), 9, i)), Seq(out, out), w.runner.getAddress)
        }
        accepts(w.runner, two(1))
        rejectsAtSigning(w.runner, two(0))
      }
    }

    property(s"$kind isolation: a refresh releases neither a slot nor an intent, and two pools never share one") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val now = ctx.getHeight + age + 1
        val before = w.pool(state = Seq(1, 100, 90, 0, 0))
        val restored = before.setCreationHeight(now).subValue(bounty)
        val pool = at(op(inputAt(before, ctx, 0), w.c.refresh), 4, 0)
        def refresh(extra: Seq[InputUTXO]) = buildAt(ctx, now, pool +: extra, Seq(restored), w.runner.getAddress)
        accepts(w.runner, refresh(Nil))
        rejectsAtSigning(w.runner, refresh(Seq(at(inputAt(w.settled(Cash, 100, 100, price = 90), ctx, 1), 1, 0))))
        rejectsAtSigning(w.runner, refresh(Seq(w.intent(1L, 5L, 2, expiry = now + 1L))))
        val other = w.pool(id = otherBondAsset, marker = secondCollateral)
        rejectsAtSigning(w.runner, buildAt(ctx, now, Seq(pool, at(op(inputAt(other, ctx, 5), w.c.refresh), 4, 1)),
          Seq(restored, other.subValue(bounty).setCreationHeight(now)), w.runner.getAddress))
      }
    }
  }
}
