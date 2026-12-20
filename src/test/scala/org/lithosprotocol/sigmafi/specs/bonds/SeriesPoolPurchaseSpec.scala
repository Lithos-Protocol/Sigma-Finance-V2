package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{SeriesPoolCompiler, SeriesPoolContracts}

class SeriesPoolPurchaseSpec extends SeriesPoolPurchaseChecks(SeriesPoolContracts)

abstract class SeriesPoolPurchaseChecks(compiler: SeriesPoolCompiler) extends SeriesPoolSuite(compiler) {
  import BondSpecBase._
  import ZcStandardSpecBase.{SigUSD, scripts}

  for (kind <- kinds) {
    property(s"$kind the deposit cutoff can be the last eligible lending block") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val g = genesis(w, terms => {
          val t = terms.updated(6, w.h.toLong).updated(1, maturity - w.h.toLong)
          if (continuous) t else t.updated(22, w.h - 1L)
        })
        val pool = output(accepts(w.runner, g.tx()), 1)
        def deposit(h: Int) = w.deposit(pool, w.seed / 10, w.seed * w.scale / 10, h, (w.buffer - minBox) / 10)
        accepts(w.runner, deposit(w.h - 1))
        rejectsAtSigning(w.runner, deposit(w.h))
        val order = w.order()
        accepts(w.runner, w.fill(moveFill(order, w.h - 1), pool))
        accepts(w.runner, w.fill(order, pool))
        rejectsAtSigning(w.runner, w.fill(moveFill(order, w.h + 1), pool))
      }
    }

    property(s"$kind primary: one-unit repayment boundaries below, at and above kink, and the hard cap") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val base = if (w.erg) 9000000000L else 1000L
        val cash = base + (if (w.erg) 2 * batchingFee + fundingSlot else 0L)
        // Independently known rates at 10%, 80%, 90% and 98%. Include the ERG batcher fee.
        Seq(10 -> 475, 80 -> 1000, 90 -> 3000, 98 -> 4600).foreach { case (u, y) =>
          val price = base * u / 100
          val cost = BigInt(price) + (if (w.erg) batchingFee else 0L)
          val face = ceilDiv(cost * (2628000000L + y.toLong * (maturity - w.h)), BigInt(2628000000L))
          val pool = inputAt(w.pool(cash), ctx, 1)
          withClue(s"$u%") {
            accepts(w.runner, w.fill(w.order(price, face), pool))
            rejectsAtSigning(w.runner, w.fill(w.order(price, face - 1L), pool))
          }
        }
        val large = w.order(base * 98 / 100 + 1, base + base / 10)
        rejectsAtSigning(w.runner, w.fill(large, inputAt(w.pool(cash), ctx, 1)))
        // At 100% utilization there is no token cash entry. ERG retains the box floor.
        val full = w.pool(cash, terms = w.basicTerms.updated(12, 10000L))
        val tx = accepts(w.runner, w.fill(w.order(base, base + base / 10), inputAt(full, ctx, 1)))
        output(tx, 3).tokens.size shouldBe 2
      }
    }

    property(s"$kind primary: real policy, dispatch, maturity, capital and custody are independent checks") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val f = w.order()
        val pool = inputAt(w.pool(), ctx, 1)
        val price = if (w.erg) principalErg else 600L
        val (slot, next) = w.purchase(f, pool, price, primary = true)
        accepts(w.runner, w.fill(f, pool))
        rejectsAtSigning(w.runner, w.fill(w.order(end = maturity + 1), pool))
        rejectsAtSigning(w.runner, w.fill(f, pool, data = Seq(oracleBox(f, created = w.h - 31))))
        rejectsAtSigning(w.runner, w.fill(f, pool, data = Nil))
        rejectsAtSigning(w.runner, w.fill(f, pool, policy = alwaysTrue(ctx)))
        rejectsAtSigning(w.runner, w.fill(f, inputAt(w.pool(policy = neverTrue(ctx)), ctx, 1),
          policy = neverTrue(ctx)))
        val opOnly = op(pool, w.p.primary)
        val witness = opOnly.withCtxVar(1, liqVar(w.zc.policy))
        Seq(pool, opOnly, op(pool, alwaysTrue(ctx)), pool.withCtxVar(0, emptyBytes),
          at(witness, 2, 0), at(witness, 3, 0)).foreach { bad =>
          rejectsAtSigning(w.runner, w.fill(f, pool, poolWitness = at(bad, 4, 3)))
        }
        Seq(7 -> (price + 1), 4 -> (batchingFee + 1), 5 -> 15001L, 1 -> (maturity - w.h + 1L))
          .foreach { case (i, v) =>
            rejectsAtSigning(w.runner, w.fill(f, inputAt(w.pool(terms = w.basicTerms.updated(i, v)), ctx, 1)))
          }
        val badNext = Seq(next.subValue(1), next.setContract(otherTree(ctx)),
          next.withRegNum(4, longsValue(1, f.data.head, price + 1)), next.withRegNum(7, emptyBytes),
          next.withRegNum(5, longsValue(w.basicTerms.updated(3, 1L): _*)), next.withRegNum(6, emptyBytes),
          next.removeToken(lpId, 1)) ++ (if (w.erg) Nil else Seq(next.removeToken(SigUSD, 1)))
        badNext.foreach(b => rejectsAtSigning(w.runner, w.fill(f, pool, next = b)))
        Seq(slot.subValue(1), slot.setContract(otherTree(ctx)), slot.removeToken(markerId, 1),
          slot.withRegNum(7, bytesValue(markerId.getBytes)), slot.withRegNum(9, ErgoValue.of(2.toByte)),
          slot.withRegNum(8, slotData(w.basicTerms, f.data.head, price + 1))).foreach { bad =>
          rejectsAtSigning(w.runner, w.fill(f, pool, slot = bad))
        }
      }
    }

    property(s"$kind mode 2: price and fill guard execute beside the pool policy at the chosen series height") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val f = w.order()
        val duration = maturity - w.h
        def window(max: Long, ratio: Long): Flow = {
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
        val pool = inputAt(w.pool(), ctx, 1)
        accepts(w.runner, w.fill(window(duration, 16000L), pool))
        rejectsAtSigning(w.runner, w.fill(window(duration - 1L, 16000L), pool))
        rejectsAtSigning(w.runner, w.fill(window(duration, 50000L), pool))
      }
    }

    for (priced <- Seq(false, true)) {
      property(s"$kind secondary (priced=$priced): verify the serialized origin, live unit, policy and paid price") {
        withCtx { ctx =>
          val w = World(ctx, kind)
          val f = w.order()
          val bond = output(filled(f), 1)
          val pool = inputAt(w.pool(), ctx, 1)
          val price = if (w.erg) principalErg else 600L
          val (slot, next) = w.purchase(f, pool, price, primary = false)
          val terms = Seq(1L, 1L, 1L, f.expiry) ++ (if (priced) Seq(1L, w.h.toLong, 20000L, f.expiry, 20000L) else Nil)
          val ask = UTXO(if (priced) w.zc.pricedAsk else w.zc.saleOrder, 3 * minBox, f.unit.tokens,
            Seq(bytesValue(hashOf(otherTree(ctx))), longsValue(terms: _*)) ++
              (if (priced) Seq(bytesValue(w.zc.yieldPricing.hashedValueBytes), bytesValue(f.asset.getBytes)) else Nil))
          val raw = at(inputAt(ask, ctx, 2), 0, 0)
          val sale = if (priced) at(raw.withCtxVar(2, liqVar(w.zc.yieldPricing)), 3, 0) else raw
          val payout = UTXO(otherTree(ctx), if (w.erg) price else minBox, w.currency(price),
            Seq(bytesValue(raw.id.getBytes), ErgoValue.of(1L)))
          def buy(origin: Array[Byte] = f.orderIn.bytes, state: InputUTXO = bond, paid: UTXO = payout,
                  out: UTXO = slot, successor: UTXO = next, source: InputUTXO = pool,
                  oracle: InputUTXO = oracleBox(f)): UnsignedTransaction = {
            val in = at(at(op(source, w.p.secondary).withCtxVar(1, liqVar(w.zc.policy)), 2, 1), 3, 0)
              .withCtxVar(4, bytesValue(origin))
            buildAt(ctx, w.h, Seq(at(at(at(in, 5, 1), 6, 2), 7, 0), sale),
              Seq(paid, out, successor), w.runner.getAddress, Seq(state, oracle))
          }
          accepts(w.runner, buy())
          if (!continuous) {
            val later = inputAt(w.pool(terms = w.basicTerms.updated(22, w.h + 1L)), ctx, 1)
            val laterNext = w.purchase(f, later, price, primary = false)._2
            rejectsAtSigning(w.runner, buy(source = later, successor = laterNext))
          }
          rejectsAtSigning(w.runner, buy(origin = w.order(face = f.data.head + 1).orderIn.bytes))
          rejectsAtSigning(w.runner, buy(state = inputAt(f.bond.setContract(scripts(ctx).vault), ctx, 7)))
          rejectsAtSigning(w.runner, buy(state = inputAt(f.bond.removeToken(f.asset, 1), ctx, 7)))
          rejectsAtSigning(w.runner, buy(oracle = oracleBox(f, created = w.h - 31)))
          rejectsAtSigning(w.runner, buy(paid = payout.withRegNum(5, ErgoValue.of(2L))))
          rejectsAtSigning(w.runner, buy(paid = payout.withRegNum(4, emptyBytes)))
          rejectsAtSigning(w.runner, buy(out = slot.withRegNum(7, emptyBytes)))
          rejectsAtSigning(w.runner, buy(successor = next.subValue(1L)))
          rejectsAtSigning(w.runner, buy(out = slot.withRegNum(8, slotData(w.basicTerms, f.data.head, price - 1))))
        }
      }
    }
  }
}
