package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{SeriesPoolCompiler, SeriesPoolContracts}

class SeriesPoolLiquiditySpec extends SeriesPoolLiquidityChecks(SeriesPoolContracts)

abstract class SeriesPoolLiquidityChecks(compiler: SeriesPoolCompiler) extends SeriesPoolSuite(compiler) {
  import BondSpecBase._
  import ZcStandardSpecBase.SigUSD

  protected def intent(w: World, amount: Long, i: Int, redeem: Boolean = false,
                     minimum: Long = 1, expiry: Long = maturity + 500L, id: ErgoId = lpId,
                     reserveBudget: Long = 0L): InputUTXO = {
    val assets = if (redeem) Seq(Token(id, amount)) else w.currency(amount)
    val value = minBox + minFee + reserveBudget + (if (w.erg && !redeem) amount else 0L)
    inputAt(UTXO(w.p.intent, value, assets, Seq(bytesValue(hashOf(lenderTree(w.ctx))), bytesValue(id.getBytes),
      longsValue(if (redeem) 1L else 0L, minimum, minFee, expiry))), w.ctx, i)
  }

  protected def lp(w: World, in: UTXO, next: Option[UTXO], inputs: Seq[InputUTXO], payouts: Seq[UTXO],
                 height: Int, burn: Seq[Token] = Nil): UnsignedTransaction = {
    val pool = op(inputAt(in, w.ctx, 0), w.p.depositRedeem)
    val spend = if (next.isDefined) at(pool, 4, payouts.size) else pool
    buildAt(w.ctx, height, spend +: inputs, payouts ++ next.toSeq, w.runner.getAddress, burn = burn)
  }

  for (kind <- kinds) {
    if (!continuous) property(s"$kind direct deposits use only settled cash, floor shares and respect both funding boundaries") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val amount = if (w.erg) 1000000000L else 1000L
        val supply = 1000000000L
        val pool = inputAt(w.pool(3 * amount, supply), ctx, 0)
        val shares = supply / 3
        val topUp = if (w.erg) 0L else ceilDiv(BigInt(w.buffer - minBox) * shares, supply)
        def deposit(n: Long = shares, h: Int = w.h, nano: Long = topUp) =
          w.deposit(pool, amount, n, h, nano)
        accepts(w.runner, deposit(h = w.h - 1))
        accepts(w.runner, deposit())
        accepts(w.runner, deposit(h = w.basicTerms(6).toInt - 1))
        rejectsAtSigning(w.runner, deposit(h = w.basicTerms(6).toInt))
        rejectsAtSigning(w.runner, deposit(n = shares + 1, nano = topUp + 1))
        rejectsAtSigning(w.runner, deposit(n = shares - 1))
        if (!w.erg) {
          rejectsAtSigning(w.runner, deposit(nano = topUp - 1))
          accepts(w.runner, deposit(nano = topUp + 1))
        }
        val lost = inputAt(w.pool(0L, supply), ctx, 0)
        rejectsAtSigning(w.runner, w.deposit(lost, amount, shares, w.h, topUp))
        val min = w.basicTerms.updated(13, amount + 1)
        val largeOnly = inputAt(w.pool(3 * amount, supply, terms = min), ctx, 0)
        rejectsAtSigning(w.runner, w.deposit(largeOnly, amount, shares, w.h, topUp))
        val nearCap = inputAt(w.pool(maxShares - 1, maxShares - 1, nano = minBox), ctx, 0)
        accepts(w.runner, w.deposit(nearCap, 1, 1, w.h))
        rejectsAtSigning(w.runner, w.deposit(nearCap, 2, 2, w.h))
      }
    }

    property(s"$kind batched deposits: exact individual entitlements, owner tags, slippage and 12-intent bound") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val d = if (w.erg) 100000000L else 10L
        val shares = d * w.scale
        val topUp = if (w.erg || continuous) 0L else ceilDiv(BigInt(w.buffer - minBox) * d, w.seed)
        def batch(n: Int, minimum: Long = 1L, move: Long = 0L, swap: Boolean = false,
                  redirect: Boolean = false, skim: Long = 0L, height: Int = w.h,
                  outstanding: Long = 0L) = {
          val ins = (1 to n).map(i => intent(w, d, i, minimum = minimum, reserveBudget = topUp))
          val outs = ins.zipWithIndex.map { case (b, i) =>
            val quantity = shares + (if (i == 0) move else if (i == 1) -move else 0L)
            val owner = if (redirect && i == 0) otherTree(ctx) else lenderTree(ctx)
            tagged(owner, minBox, if (swap) ins.head.id else b.id, Seq(Token(lpId, quantity)))
          }
          def pool(extra: Int) = w.pool(w.seed + extra * d - (if (extra > 0) skim else 0L),
            w.seed * w.scale + extra * shares, outstanding, outstanding * 100L, outstanding * 90L,
            nano = w.buffer + extra * topUp)
          lp(w, pool(0), Some(pool(n)), ins, outs, height)
        }
        accepts(w.runner, batch(1, height = w.h - 1))
        accepts(w.runner, batch(1, height = w.basicTerms(6).toInt - 1))
        rejectsAtSigning(w.runner, batch(1, height = w.basicTerms(6).toInt))
        rejectsAtSigning(w.runner, batch(2, outstanding = 1L))
        accepts(w.runner, batch(2, minimum = shares))
        accepts(w.runner, batch(12))
        rejectsAtSigning(w.runner, batch(13))
        rejectsAtSigning(w.runner, batch(2, minimum = shares + 1L))
        rejectsAtSigning(w.runner, batch(2, move = 1L))
        rejectsAtSigning(w.runner, batch(2, swap = true))
        rejectsAtSigning(w.runner, batch(2, redirect = true))
        rejectsAtSigning(w.runner, batch(2, skim = 1))
      }
    }

    if (!continuous) property(s"$kind a batch floors shares and rounds reserve costs per owner, returning every unused nanoERG") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val d = if (w.erg) 1000000000L else 1000L
        val supply = 1000000001L
        val shares = 333333333L // floor(S/3) for each entrant, one fewer in total than floor(2S/3)
        val buffer = 300000002L
        val cost = if (w.erg) 0L else 100000001L // ceil(buffer * shares / supply)
        val unused = if (w.erg) 0L else minBox
        val initial = w.pool(3 * d, supply, nano = minBox + buffer)
        def batch(extraShares: Long = 0L, divert: Long = 0L, withhold: Long = 0L,
                  budget: Long = cost + unused) = {
          val requests = (1 to 2).map(i => intent(w, d, i, reserveBudget = budget))
          val payouts = requests.zipWithIndex.map { case (b, i) =>
            val q = if (i == 0) shares + extraShares else shares
            val refund = math.max(0L, budget - cost) - (if (i == 0) divert else 0L)
            tagged(lenderTree(ctx), minBox + refund, b.id, Seq(Token(lpId, q)))
          }
          val next = w.pool(5 * d, supply + 2 * shares + extraShares,
            nano = minBox + buffer + 2 * cost - withhold)
          lp(w, initial, Some(next), requests, payouts, w.h)
        }
        accepts(w.runner, batch())
        rejectsAtSigning(w.runner, batch(extraShares = 1))
        if (!w.erg) {
          accepts(w.runner, batch(budget = cost))
          rejectsAtSigning(w.runner, batch(budget = cost - 1))
          rejectsAtSigning(w.runner, batch(divert = 1))
          rejectsAtSigning(w.runner, batch(withhold = 1))
        }
      }
    }

    property(s"$kind wind-down: direct partial return, no early cash, no live slots and terminal burn") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val shares = w.seed * w.scale
        val pool = w.pool()
        val remaining = w.pool(w.seed / 2, shares / 2, nano = w.buffer - (w.buffer - minBox) / 2)
        def direct(before: UTXO = pool, after: UTXO = remaining, h: Int = maturity) =
          lp(w, before, Some(after), Seq(funding(ctx, w.runner, 2, slack, Seq(Token(lpId, shares / 2)))), Nil, h)
        accepts(w.runner, direct())
        rejectsAtSigning(w.runner, direct(h = maturity - 1))
        rejectsAtSigning(w.runner, direct(after = remaining.subValue(1)))
        if (!w.erg) rejectsAtSigning(w.runner, direct(after = remaining.removeToken(SigUSD, 1)))
        def live(b: UTXO) = b.withRegNum(4, longsValue(1, 100, 90)).removeToken(markerId, 1)
        rejectsAtSigning(w.runner, direct(live(pool), live(remaining)))
        def close(missing: Long = 0L, leak: Long = 0L, height: Int = maturity) = {
          val input = funding(ctx, w.runner, 3, slack, Seq(Token(lpId, shares - missing)))
          lp(w, pool, None, Seq(input), Seq(UTXO(contractOf(w.runner), pool.value, w.currency(w.seed))),
            height, Seq(Token(lpId, issued - missing - leak), Token(markerId, Long.MaxValue)))
        }
        accepts(w.runner, close())
        rejectsAtSigning(w.runner, close(missing = 1L))
        rejectsAtSigning(w.runner, close(leak = 1L))
        rejectsAtSigning(w.runner, close(height = maturity - 1))
      }
    }

    property(s"$kind intent redemptions pay each owner net of fee and return all terminal residue") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val shares = w.seed * w.scale
        val pool = w.pool()
        def redeem(last: Boolean, divert: Long = 0L, min: Long = 1L, tokenLeak: Long = 0L) = {
          val n = if (last) 4 else 2
          val each = shares / 4
          val intents = (1 to n).map(i => intent(w, each, i, redeem = true, minimum = min))
          val payouts = intents.zipWithIndex.map { case (in, i) =>
            val value = (pool.value - minBox) / 4 + minBox + (if (last && i == n - 1) minBox else 0L)
            tagged(lenderTree(ctx), value - (if (i == 0) divert else 0L), in.id,
              w.currency(w.seed / 4 - (if (i == 0) tokenLeak else 0L)))
          }
          val next = if (last) None else Some(w.pool(w.seed / 2, shares / 2, nano = w.buffer - (w.buffer - minBox) / 2))
          val burn = if (last) Seq(Token(lpId, issued), Token(markerId, Long.MaxValue)) else Nil
          lp(w, pool, next, intents, payouts, maturity, burn)
        }
        Seq(true, false).foreach { last =>
          accepts(w.runner, redeem(last))
          rejectsAtSigning(w.runner, redeem(last, divert = 1))
          rejectsAtSigning(w.runner, redeem(last, min = w.seed / 4 + 1))
          if (!w.erg) rejectsAtSigning(w.runner, redeem(last, tokenLeak = 1))
        }
      }
    }

    property(s"$kind reserve authentication includes the input, even when the successor has N + 1 units") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val u = 1L
        val request = intent(w, u, 1, redeem = true, minimum = 0)
        val out = tagged(lenderTree(ctx), minBox, request.id)
        // Both transactions round the cash payout down to zero and leave a legal reserve.
        // Only the former starts with the authenticated majority.
        def returnOne(supply: Long) =
          lp(w, w.pool(shares = supply), Some(w.pool(shares = supply - u)), Seq(request), Seq(out), maturity)
        accepts(w.runner, returnOne(maxShares))
        rejectsAtSigning(w.runner, returnOne(maxShares + 1))
      }
    }

    property(s"$kind 12-way close accounts for indivisible currency, ERG dust and both burns") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val n = 12
        val before = w.pool(shares = 1200000000L)
        val ins = (1 to n).map(i => intent(w, 100000000L, i, redeem = true))
        val nano = before.value - minBox
        val payouts = ins.zipWithIndex.map { case (in, i) =>
          val last = i == n - 1
          val value = nano / n + (if (last) minBox + nano % n else 0L)
          val cash = w.seed / n + (if (last) w.seed % n else 0L)
          tagged(lenderTree(ctx), minBox + value, in.id, w.currency(cash))
        }
        def close(outs: Seq[UTXO], leaked: Long = 0L) = lp(w, before, None, ins, outs, maturity,
          Seq(Token(lpId, issued), Token(markerId, Long.MaxValue - leaked)))
        accepts(w.runner, close(payouts))
        rejectsAtSigning(w.runner, close(payouts, leaked = 1L))
        rejectsAtSigning(w.runner, close(payouts.updated(n - 1, payouts.last.subValue(1))))
        if (!w.erg) rejectsAtSigning(w.runner, close(payouts.updated(n - 1, payouts.last.removeToken(SigUSD, 1))))
      }
    }

    property(s"$kind both intents: owner can cancel, a stranger can only refund from expiry, once per tag") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val ins = Seq(intent(w, minBox, 1, expiry = maturity),
          intent(w, minBox, 2, redeem = true, expiry = maturity))
        val outs = ins.map(in => tagged(lenderTree(ctx), in.value - minFee, in.id, in.tokens))
        def refund(h: Int = maturity, to: Seq[UTXO] = outs) =
          buildAt(ctx, h, ins.zipWithIndex.map { case (in, i) => at(in, 0, i) }, to, w.runner.getAddress)
        accepts(w.runner, refund())
        rejectsAtSigning(w.runner, refund(maturity - 1))
        rejectsAtSigning(w.runner, refund(to = outs.updated(0, outs.head.withRegNum(4, bytesValue(ins.last.id.getBytes)))))
        rejectsAtSigning(w.runner, refund(to = outs.updated(1, outs.last.setContract(otherTree(ctx)))))
        def cancel(by: ErgoProver) = build(ctx, ins :+ funding(ctx, by, 3),
          Seq(UTXO(contractOf(by), minBox, ins.flatMap(_.tokens))), by.getAddress)
        accepts(lender(ctx), cancel(lender(ctx)))
        rejectsAtSigning(w.runner, cancel(w.runner))
      }
    }
  }
}
