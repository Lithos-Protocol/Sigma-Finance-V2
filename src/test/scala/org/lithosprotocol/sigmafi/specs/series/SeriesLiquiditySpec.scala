package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}

class SeriesLiquiditySpec extends SeriesSuite {
  import BondSpecBase._
  import ZcStandardSpecBase.SigUSD

  /** A pool lending two loans at different heights, so its price has moved off par. */
  private def lending(w: World): InputUTXO = {
    val one = w.lend(w.poolIn(), w.seed / 4, extra = w.seed / 40)
    w.lend(one.pool, w.seed / 5, extra = w.seed / 50, height = w.h + 300).pool
  }

  for (kind <- kinds) {
    property(s"$kind a deposit pays the line's price to one raw share, and a signed quote survives eight blocks") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val pool = lending(w)
        val amount = w.seed / 10
        val h = w.h + 5000
        val signed = w.sharesFor(pool, amount, h + 8)
        (0 to 8).foreach(d => accepts(w.runner, w.deposit(pool, amount, signed, h + d, quote = h + 8)))
        rejectsAtSigning(w.runner, w.deposit(pool, amount, signed, h + 9, quote = h + 8))
        rejectsAtSigning(w.runner, w.deposit(pool, amount, signed, h - 1, quote = h + 8))
        rejectsAtSigning(w.runner, w.deposit(pool, amount, signed + 1, h, quote = h + 8))
        val now = w.sharesFor(pool, amount, h)
        now should be >= signed
        accepts(w.runner, w.deposit(pool, amount, now, h))
        rejectsAtSigning(w.runner, w.deposit(pool, amount, now + 1, h))
        if (!w.erg) rejectsAtSigning(w.runner, w.deposit(pool, amount, now, h, short = 1L))
        info(s"$kind quoting 8 blocks ahead costs ${now - signed} of $now raw shares")
      }
    }

    property(s"$kind deposits stop at the cutoff, below the minimum, on a total loss and at the issue limit") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val amount = w.seed / 10
        val pool = w.poolIn()
        def direct(in: InputUTXO, h: Int, a: Long = amount) = w.deposit(in, a, w.sharesFor(in, a, h), h)
        accepts(w.runner, direct(pool, w.cutoff - 1))
        rejectsAtSigning(w.runner, direct(pool, w.cutoff))
        val large = World(ctx, kind, _.updated(13, amount + 1))
        rejectsAtSigning(large.runner, large.deposit(large.poolIn(), amount, amount * w.units, w.h))
        val lost = w.poolIn(w.pool(0L))
        rejectsAtSigning(w.runner, w.deposit(lost, amount, amount, w.h))
        val nearCap = w.poolIn(w.pool(maxShares - 1, maxShares - 1, nano = minBox))
        accepts(w.runner, w.deposit(nearCap, 1, 1, w.h))
        rejectsAtSigning(w.runner, w.deposit(nearCap, 2, 2, w.h))
        // A deposit cannot touch the book's totals.
        val book = lending(w)
        val n = w.sharesFor(book, amount, w.h + 400)
        accepts(w.runner, w.deposit(book, amount, n, w.h + 400))
        w.state(book).indices.foreach { i =>
          val s = w.state(book)
          rejectsAtSigning(w.runner, w.deposit(book, amount, n, w.h + 400,
            editPool = _.withRegNum(4, longsValue(s.updated(i, s(i) - 1): _*))))
        }
      }
    }

    property(s"$kind entering before or after a repayment is swept ends in the same pool cash") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val p = w.lend(w.poolIn(), w.seed * 3 / 10, extra = w.seed / 20)
        val h = w.h + 9000
        val amount = w.seed / 10
        val vault = w.repay(p, h)
        val entered = output(accepts(w.runner, w.deposit(p.pool, amount, w.sharesFor(p.pool, amount, h), h)), 0)
        val before = w.collect(entered, p, vault, h)
        val clean = w.collect(p.pool, p, vault, h)
        val after = output(accepts(w.runner, w.deposit(clean, amount, w.sharesFor(clean, amount, h), h)), 0)
        w.cash(before) shouldBe w.cash(after)
        w.state(before) shouldBe Seq(0L, 0L, 0L, 0L, 0L)
        // Repaid early at full face: the claim was worth less on its line than what it paid.
        w.sharesFor(p.pool, amount, h) should be > w.sharesFor(clean, amount, h)
      }
    }

    property(s"$kind batched deposits: twelve owners at the direct price, own refunds, minimums and tags") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val pool = lending(w)
        val h = w.h + 5000
        val q = h + 8
        val d = if (w.erg) 100000000L else 10L
        val each = w.sharesFor(pool, d, q)
        val cost = w.contribution(pool, each)
        val spare = cost + (if (w.erg) 0L else 777L)
        def batch(n: Int, minimum: Long = 1L, move: Long = 0L, swap: Boolean = false, redirect: Boolean = false,
                  skim: Long = 0L, withhold: Long = 0L, budget: Long = spare, height: Int = h, action: Long = 0L) = {
          val ins = (1 to n).map(i => w.intent(0L, d, i, minimum = minimum, spare = budget))
            .map(b => if (action == 0L) b else inputAt(b.toUTXO.withRegNum(6, longsValue(action, minimum, minFee, maturity)), ctx, 1))
          val outs = ins.zipWithIndex.map { case (b, i) =>
            val quantity = each + (if (i == 0) move else if (i == 1) -move else 0L)
            tagged(if (redirect && i == 0) otherTree(ctx) else lenderTree(ctx),
              minBox + math.max(0L, budget - cost) - (if (i == 0) withhold else 0L),
              if (swap) ins.head.id else b.id, Seq(Token(lpId, quantity)))
          }
          val next = pool.toUTXO.addValue(if (w.erg) n * d - skim else n * cost)
            .setTokens((Seq(pool.tokens.head - n * each, pool.tokens(1)) ++ w.currency(w.cash(pool) + n * d - skim)): _*)
          w.batch(pool, ins, outs, Some(next), height, quote = q)
        }
        accepts(w.runner, batch(1))
        accepts(w.runner, batch(2, minimum = each, height = h + 8))
        accepts(w.runner, batch(12))
        rejectsAtSigning(w.runner, batch(13))
        rejectsAtSigning(w.runner, batch(2, minimum = each + 1))
        rejectsAtSigning(w.runner, batch(2, move = 1L))
        rejectsAtSigning(w.runner, batch(2, swap = true))
        rejectsAtSigning(w.runner, batch(2, redirect = true))
        rejectsAtSigning(w.runner, batch(2, skim = 1L))
        rejectsAtSigning(w.runner, batch(1, action = 3L))
        if (!w.erg) {
          accepts(w.runner, batch(2, budget = cost))
          rejectsAtSigning(w.runner, batch(2, budget = cost - 1))
          rejectsAtSigning(w.runner, batch(2, withhold = 1L))
        }
      }
    }

    property(s"$kind early redemption: a share of cash from maturity, positions kept for those who stay") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val pool = lending(w)
        val units = w.supply(pool) / 4
        def left(u: Long, extra: Long = 0L, state: Seq[Long] = w.state(pool)): UTXO = {
          def part(x: Long) = (BigInt(x) * u / w.supply(pool)).toLong
          pool.toUTXO.subValue(part(pool.value - minBox) + (if (w.erg) extra else 0L))
            .setTokens((Seq(pool.tokens.head + u, pool.tokens(1)) ++
              (if (w.erg) Nil else w.currency(w.cash(pool) - part(w.cash(pool)) - extra))): _*)
            .withRegNum(4, longsValue(state: _*))
        }
        def direct(u: Long, next: UTXO, h: Int = maturity) = buildAt(ctx, h, Seq(at(op(pool, w.c.depositRedeem), 4, 0),
          funding(ctx, w.runner, 2, slack, Seq(Token(lpId, u)))), Seq(next), w.runner.getAddress)
        accepts(w.runner, direct(units, left(units)))
        rejectsAtSigning(w.runner, direct(units, left(units), maturity - 1))
        rejectsAtSigning(w.runner, direct(units, left(units, extra = 1L)))
        rejectsAtSigning(w.runner, direct(units, left(units, state = Seq(0, 0, 0, 0, 0))))
        val most = w.supply(pool) - 1
        accepts(w.runner, direct(most, left(most)))
        // The last units cannot leave while a claim remains, with or without a successor.
        rejectsAtSigning(w.runner, direct(w.supply(pool), left(w.supply(pool))))
        rejectsAtSigning(w.runner, buildAt(ctx, maturity, Seq(op(pool, w.c.depositRedeem),
          funding(ctx, w.runner, 2, slack, Seq(Token(lpId, w.supply(pool))))),
          Seq(UTXO(contractOf(w.runner), pool.value, pool.tokens.drop(2))), w.runner.getAddress,
          burn = Seq(Token(lpId, issued), pool.tokens(1))))

        def paid(actions: Seq[Long], minimum: Long = 1L) = {
          val ins = actions.zipWithIndex.map { case (a, i) => w.intent(a, units / 2, i + 1, minimum = minimum) }
          def part(x: Long) = (BigInt(x) * (units / 2) / w.supply(pool)).toLong
          val (v, t) = (part(pool.value - minBox), if (w.erg) 0L else part(w.cash(pool)))
          val outs = ins.map(b => tagged(lenderTree(ctx), minBox + v, b.id, w.currency(t)))
          val n = ins.size
          val next = pool.toUTXO.subValue(n * v).setTokens((Seq(pool.tokens.head + n * (units / 2), pool.tokens(1)) ++
            (if (w.erg) Nil else w.currency(w.cash(pool) - n * t))): _*)
          w.batch(pool, ins, outs, Some(next), maturity)
        }
        accepts(w.runner, paid(Seq(2L, 2L)))
        // Holders who asked to wait for every position are never paid out early, alone or beside others.
        rejectsAtSigning(w.runner, paid(Seq(1L)))
        rejectsAtSigning(w.runner, paid(Seq(2L, 1L)))
        rejectsAtSigning(w.runner, paid(Seq(2L), minimum = 0L))
        val worth = (BigInt(w.cash(pool)) * (units / 2) / w.supply(pool)).toLong
        accepts(w.runner, paid(Seq(2L), minimum = worth))
        rejectsAtSigning(w.runner, paid(Seq(2L), minimum = worth + 1))
      }
    }

    property(s"$kind wind-down: both redemption intents fill on an empty book, and the last one closes the pool") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val pool = w.poolIn()
        val shares = w.supply(pool)
        def redeem(last: Boolean, divert: Long = 0L, leak: Long = 0L, minimum: Long = 1L, height: Int = maturity) = {
          val n = if (last) 4 else 2
          val ins = (1 to n).map(i => w.intent(1L + i % 2, shares / 4, i, minimum = minimum))
          val part = (pool.value - minBox) / 4
          val outs = ins.zipWithIndex.map { case (b, i) =>
            tagged(lenderTree(ctx), part + minBox + (if (last && i == n - 1) minBox else 0L) - (if (i == 0) divert else 0L), b.id,
              w.currency(w.seed / 4))
          }
          val next = if (last) None else Some(pool.toUTXO.subValue(2 * part).setTokens(
            (Seq(pool.tokens.head + shares / 2, pool.tokens(1)) ++ (if (w.erg) Nil else w.currency(w.seed / 2))): _*))
          w.batch(pool, ins, outs, next, height,
            burn = if (last) Seq(Token(lpId, issued), Token(markerId, Long.MaxValue - leak)) else Nil)
        }
        Seq(true, false).foreach { last =>
          accepts(w.runner, redeem(last))
          rejectsAtSigning(w.runner, redeem(last, height = maturity - 1))
          rejectsAtSigning(w.runner, redeem(last, divert = 1L))
          rejectsAtSigning(w.runner, redeem(last, minimum = (if (w.erg) w.seed / 4 else w.seed / 4) + 1))
        }
        rejectsAtSigning(w.runner, redeem(last = true, leak = 1L))
      }
    }

    property(s"$kind a pool look-alike without the reserve majority cannot use a holder's intent") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        def one(supply: Long) = {
          val pool = w.poolIn(w.pool(shares = supply))
          val ask = w.intent(1L, 1L, 2, minimum = 0L)
          w.batch(pool, Seq(ask), Seq(tagged(lenderTree(ctx), minBox, ask.id)),
            Some(pool.toUTXO.addToken(Token(lpId, 1L))), maturity)
        }
        accepts(w.runner, one(maxShares))
        rejectsAtSigning(w.runner, one(maxShares + 1))
      }
    }

    property(s"$kind intents: the owner cancels at any time, and anyone refunds from expiry, once per tag") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val ins = Seq(0L, 1L, 2L).zipWithIndex.map { case (a, i) => w.intent(a, minBox, i + 1, expiry = maturity) }
        val outs = ins.map(b => tagged(lenderTree(ctx), b.value - minFee, b.id, b.tokens))
        def refund(h: Int = maturity, to: Seq[UTXO] = outs) =
          buildAt(ctx, h, ins.zipWithIndex.map { case (b, i) => at(b, 0, i) }, to, w.runner.getAddress)
        accepts(w.runner, refund())
        rejectsAtSigning(w.runner, refund(maturity - 1))
        rejectsAtSigning(w.runner, refund(to = outs.updated(0, outs.head.withRegNum(4, bytesValue(ins.last.id.getBytes)))))
        rejectsAtSigning(w.runner, refund(to = outs.updated(1, outs(1).setContract(otherTree(ctx)))))
        rejectsAtSigning(w.runner, refund(to = outs.updated(2, outs(2).subValue(1L))))
        def cancel(by: ErgoProver) = buildAt(ctx, w.h, ins :+ funding(ctx, by, 9),
          Seq(UTXO(contractOf(by), minBox, Token(lpId, 2 * minBox) +: w.currency(minBox))), by.getAddress)
        accepts(lender(ctx), cancel(lender(ctx)))
        rejectsAtSigning(w.runner, cancel(w.runner))
      }
    }
  }
}
