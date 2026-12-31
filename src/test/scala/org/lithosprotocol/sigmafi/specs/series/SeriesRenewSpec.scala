package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.BondSpecBase
import org.lithosprotocol.sigmafi.standard.SeriesTerms

/** Pools that renew, and closing one early. Dates here are worked out from the documented rules, not the contract's formula. */
class SeriesRenewSpec extends SeriesSuite {
  import BondSpecBase._

  private val window = 720L
  /** The specs' own terms with cycles twice the gap from cutoff to maturity. */
  private def cycling(edit: Vector[Long] => Vector[Long] = identity): Vector[Long] => Vector[Long] =
    t => edit(t.updated(27, 2 * (t(2) - t(6))).updated(28, window))
  private def dates(t: Vector[Long], changes: (Int, Long)*): Vector[Long] = changes.foldLeft(t) { case (v, (i, x)) => v.updated(i, x) }

  /** `in` renewed at `height` to `terms`, paying `fee` to the sender. */
  private def renew(w: World, in: UTXO, terms: Vector[Long], height: Int, fee: Long = 0L, edit: UTXO => UTXO = identity,
                    beside: Seq[InputUTXO] = Nil): UnsignedTransaction =
    buildAt(w.ctx, height, Seq(at(op(inputAt(in, w.ctx, 0), w.c.renew), 4, 0), funding(w.ctx, w.runner, 9, slack, Seq(Token(lpId, 5L)))) ++ beside,
      Seq(edit(in.subValue(fee).withRegNum(5, longsValue(terms: _*)))), w.runner.getAddress)

  for (kind <- kinds) property(s"$kind window: opens from maturity on an empty book, for the whole window, and changes nothing else") {
    withCtx { ctx =>
      val w = World(ctx, kind, cycling())
      val pool = w.pool()
      def open(end: Long, height: Int = maturity, fee: Long = 0L, in: UTXO = pool, edit: UTXO => UTXO = identity, beside: Seq[InputUTXO] = Nil) =
        renew(w, in, dates(w.terms, 29 -> end), height, fee, edit, beside)
      accepts(w.runner, open(maturity + window))
      accepts(w.runner, open(maturity + window + 8))
      accepts(w.runner, open(maturity + window + 8, height = maturity + 8))
      rejectsAtSigning(w.runner, open(maturity + window + 9))
      rejectsAtSigning(w.runner, open(maturity + window - 1))
      rejectsAtSigning(w.runner, open(maturity + window, height = maturity + 1))
      rejectsAtSigning(w.runner, open(maturity - 1 + window, height = maturity - 1))
      // The sender takes the sweep fee and no more, of ERG alone.
      accepts(w.runner, open(maturity + window, fee = w.terms(15)))
      rejectsAtSigning(w.runner, open(maturity + window, fee = w.terms(15) + 1L))
      for (i <- pool.tokens.indices) rejectsAtSigning(w.runner, open(maturity + window, edit = p => p.setTokens(p.tokens.updated(i, p.tokens(i) - 1L): _*)))
      rejectsAtSigning(w.runner, open(maturity + window, edit = p => p.setTokens(p.tokens.updated(0, p.tokens.head + 1L): _*)))
      // A loan still out keeps the pool where it is.
      val book = Seq(1L, 100L, 90L, 5L, 7L)
      rejectsAtSigning(w.runner, open(maturity + window, in = w.pool(state = book)))
      rejectsAtSigning(w.runner, open(maturity + window, edit = _.withRegNum(4, longsValue(0, 0, 0, 0))))
      // Every other term, the rules and the script stay.
      for (i <- w.terms.indices if i != 29) withClue(s"term $i: ")(rejectsAtSigning(w.runner,
        renew(w, pool, dates(w.terms, 29 -> (maturity + window), i -> (w.terms(i) + 1L)), maturity)))
      rejectsAtSigning(w.runner, renew(w, pool, dates(w.terms, 29 -> (maturity + window)) :+ 0L, maturity))
      Seq[UTXO => UTXO](_.withRegNum(6, emptyBytes), _.withRegNum(7, emptyBytes), _.setContract(otherTree(ctx)))
        .foreach(e => rejectsAtSigning(w.runner, open(maturity + window, edit = e)))
      // Nothing that waits on another operation rides along.
      rejectsAtSigning(w.runner, open(maturity + window, beside = Seq(w.intent(1L, 5L, 3))))
      rejectsAtSigning(w.runner, open(maturity + window, beside = Seq(at(inputAt(w.settled(Cash, 100, 100, price = 90, marker = stableToken), ctx, 4), 1, 0))))
      // The operation alone holds the totals too, without the guard.
      def alone(state: Long*) = scriptAllows(renew(w, pool.setContract(w.c.renew), dates(w.terms, 29 -> (maturity + window)), maturity,
        edit = _.withRegNum(4, longsValue(state: _*))), 0)
      alone(0, 0, 0, 0, 0) shouldBe true
      alone(0, 0, 0, 0, 1) shouldBe false
      // A series that does not renew has no window.
      val fixed = World(ctx, kind)
      rejectsAtSigning(fixed.runner, renew(fixed, fixed.pool(), dates(fixed.terms, 29 -> maturity.toLong), maturity))
      rejectsAtSigning(fixed.runner, renew(fixed, fixed.pool(), dates(fixed.terms, 29 -> (maturity + 8L)), maturity))
    }
  }

  for (kind <- kinds) property(s"$kind next cycle: from the window's end, by the fewest cycles that leave a window of deposits") {
    withCtx { ctx =>
      val base = World(ctx, kind, cycling())
      val end = maturity + window
      val w = World(ctx, kind, cycling(_.updated(29, end).updated(22, 5L)))
      val (length, cutoff) = (w.terms(27), w.terms(6))
      def next(cycles: Long) = dates(w.terms, 2 -> (maturity + cycles * length), 6 -> (cutoff + cycles * length), 22 -> 0L, 29 -> 0L)
      def start(cycles: Long, height: Int, fee: Long = 0L) = renew(w, w.pool(), next(cycles), height, fee)
      accepts(w.runner, start(1, end.toInt))
      accepts(w.runner, start(1, end.toInt, fee = w.terms(15)))
      rejectsAtSigning(w.runner, start(1, end.toInt, fee = w.terms(15) + 1L))
      rejectsAtSigning(w.runner, start(1, end.toInt - 1))
      Seq(0L, 2L).foreach(n => rejectsAtSigning(w.runner, start(n, end.toInt)))
      // The last height that leaves a whole window before the new cutoff, then one block later.
      val last = (cutoff + length - window).toInt
      accepts(w.runner, start(1, last))
      rejectsAtSigning(w.runner, start(2, last))
      accepts(w.runner, start(2, last + 1))
      Seq(1L, 3L).foreach(n => rejectsAtSigning(w.runner, start(n, last + 1)))
      accepts(w.runner, start(5, last + 1 + 3 * length.toInt))
      // Nobody but the contract chooses any term.
      for (i <- w.terms.indices) withClue(s"term $i: ")(rejectsAtSigning(w.runner, renew(w, w.pool(), dates(next(1), i -> (next(1)(i) + 1L)), end.toInt)))
      rejectsAtSigning(w.runner, renew(w, w.pool(), dates(w.terms, 29 -> (end + window)), end.toInt))
      rejectsAtSigning(w.runner, renew(w, w.pool(state = Seq(1L, 100L, 90L, 5L, 7L)), next(1), end.toInt))
      // The client works out the same dates.
      for (h <- Seq(end, last.toLong, last + 1L, last + 1L + 3 * length))
        accepts(w.runner, renew(w, w.pool(), SeriesTerms(w.terms).nextCycle(h).values.toVector, h.toInt))
      // Redemptions stay open in the window and close with it. Deposits and the other operations never move a date.
      val pool = w.poolIn()
      def leave(from: World, height: Int) = {
        val in = from.poolIn()
        val units = from.supply(in) / 4
        def part(x: Long) = (BigInt(x) * units / from.supply(in)).toLong
        val out = in.toUTXO.subValue(part(in.value - minBox)).setTokens((Seq(in.tokens.head + units, in.tokens(1)) ++
          (if (from.erg) Nil else from.currency(from.cash(in) - part(from.cash(in))))): _*)
        buildAt(ctx, height, Seq(at(op(in, from.c.depositRedeem), 4, 0), funding(ctx, from.runner, 2, slack, Seq(Token(lpId, units)))), Seq(out), from.runner.getAddress)
      }
      accepts(w.runner, leave(w, end.toInt - 1))
      accepts(w.runner, leave(w, end.toInt + 50))
      val renewed = World(ctx, kind, _ => next(1))
      rejectsAtSigning(renewed.runner, leave(renewed, end.toInt))
      val amount = w.seed / 10
      accepts(renewed.runner, renewed.deposit(renewed.poolIn(), amount, amount * w.units, end.toInt))
      rejectsAtSigning(w.runner, w.deposit(pool, amount, amount * w.units, end.toInt))
      rejectsAtSigning(renewed.runner, renewed.deposit(renewed.poolIn(), amount, amount * w.units, end.toInt,
        editPool = _.withRegNum(5, longsValue(renewed.terms.updated(6, renewed.terms(6) + 1L): _*))))
      base.terms(29) shouldBe 0L
    }
  }

  for (kind <- kinds) property(s"$kind renewal needs its smallest loan in cash, once the sender is paid") {
    withCtx { ctx =>
      val w = World(ctx, kind, cycling())
      val fee = w.terms(15)
      val kept = w.seed - (if (w.erg) fee else 0L)
      def both(least: Long): Seq[(World, UnsignedTransaction)] = {
        val a = World(ctx, kind, cycling(_.updated(7, least)))
        val end = maturity + window
        val b = World(ctx, kind, cycling(_.updated(7, least).updated(29, end)))
        Seq(a -> renew(a, a.pool(), dates(a.terms, 29 -> end), maturity, fee),
          b -> renew(b, b.pool(), SeriesTerms(b.terms).nextCycle(end).values.toVector, end.toInt, fee))
      }
      both(kept).foreach { case (v, tx) => accepts(v.runner, tx) }
      both(kept + 1L).foreach { case (v, tx) => rejectsAtSigning(v.runner, tx) }
      // A SigUSD pool with only ERG left holds no cash at all.
      if (!w.erg) rejectsAtSigning(w.runner, renew(w, w.pool(cash = 0L), dates(w.terms, 29 -> (maturity + window)), maturity))
    }
  }

  for (kind <- kinds) property(s"$kind renewal needs at least the mint's minimum circulating units at both steps (SF-02)") {
    withCtx { ctx =>
      val w = World(ctx, kind, cycling())
      val minUnits = if (w.erg) 100000000L else 1000000000L
      val end = maturity + window
      val openW = World(ctx, kind, cycling(_.updated(29, end)))
      def openTx(shares: Long) = renew(w, w.pool(shares = shares), dates(w.terms, 29 -> end), maturity)
      def nextTx(shares: Long) = renew(openW, openW.pool(shares = shares), SeriesTerms(openW.terms).nextCycle(end).values.toVector, end.toInt)

      accepts(w.runner, openTx(minUnits))
      rejectsAtSigning(w.runner, openTx(minUnits - 1L))
      accepts(openW.runner, nextTx(minUnits))
      rejectsAtSigning(openW.runner, nextTx(minUnits - 1L))

      // Attack reproduction: sole holder burns down to 1 raw unit while withdrawing 0 cash at maturity.
      def burnToOne(poolIn: InputUTXO, height: Int): InputUTXO = {
        val delta = w.supply(poolIn) - 1L
        val after = poolIn.toUTXO.setTokens((poolIn.tokens.head + delta) +: poolIn.tokens.tail: _*)
        val tx = buildAt(ctx, height, Seq(at(op(poolIn, w.c.depositRedeem), 4, 0),
          funding(ctx, w.runner, 2, slack, Seq(Token(lpId, delta)))), Seq(after), w.runner.getAddress)
        output(accepts(w.runner, tx), 0)
      }
      val shrunkBeforeOpen = burnToOne(w.poolIn(), maturity)
      w.supply(shrunkBeforeOpen) shouldBe 1L
      rejectsAtSigning(w.runner, renew(w, shrunkBeforeOpen.toUTXO, dates(w.terms, 29 -> end), maturity))

      val shrunkInWindow = burnToOne(openW.poolIn(), end.toInt)
      openW.supply(shrunkInWindow) shouldBe 1L
      rejectsAtSigning(openW.runner, renew(openW, shrunkInWindow.toUTXO, SeriesTerms(openW.terms).nextCycle(end).values.toVector, end.toInt))

      // Even after shrinking to 1 unit, the holder can still close the pool and withdraw everything.
      val closeTx = buildAt(ctx, end.toInt, Seq(op(shrunkInWindow, openW.c.depositRedeem),
        funding(ctx, openW.runner, 3, slack, Seq(Token(lpId, 1L)))),
        Seq(UTXO(contractOf(openW.runner), shrunkInWindow.value, shrunkInWindow.tokens.drop(2))), openW.runner.getAddress,
        burn = Seq(Token(lpId, issued), shrunkInWindow.tokens(1)))
      accepts(openW.runner, closeTx)
    }
  }

  for (kind <- kinds) property(s"$kind mint: a cycle fits a slow default and at most four times the gap, and starts with no window open") {
    withCtx { ctx =>
      def mints(edit: Vector[Long] => Vector[Long]) = { val w = World(ctx, kind, edit); (w, genesis(w).tx()) }
      def ok(what: String, edit: Vector[Long] => Vector[Long]): Unit = withClue(s"$what: ") { val (w, tx) = mints(edit); accepts(w.runner, tx) }
      def no(what: String, edit: Vector[Long] => Vector[Long]): Unit = withClue(s"$what: ") { val (w, tx) = mints(edit); rejectsAtSigning(w.runner, tx) }
      val gap = { val t = World(ctx, kind).terms; t(2) - t(6) }
      ok("renews", cycling())
      ok("four gaps", cycling(_.updated(27, 4 * gap)))
      no("one block more", cycling(_.updated(27, 4 * gap + 1)))
      // The gap, 180 blocks for a loan's own sale, this pool's 180 blocks of auction, a day to spare and two windows.
      val least = gap + 180 + 180 + 720 + 2 * window
      ok("the shortest cycle", cycling(_.updated(27, least)))
      no("one block less", cycling(_.updated(27, least - 1)))
      no("a longer window in it", cycling(_.updated(27, least + 1).updated(28, window + 1)))
      ok("which needs two blocks", cycling(_.updated(27, least + 2).updated(28, window + 1)))
      // Ten blocks less of auction need ten less, to the block.
      ok("a shorter auction", cycling(_.updated(27, least - 10).updated(20, 80L)))
      no("a longer auction in it", cycling(_.updated(27, least - 10).updated(20, 81L)))
      ok("a shorter floor", cycling(_.updated(27, least - 10).updated(19, 80L)))
      no("a longer floor in it", cycling(_.updated(27, least - 10).updated(19, 81L)))
      no("a window under a day", cycling(_.updated(28, window - 1)))
      no("a window already open", cycling(_.updated(29, 1L)))
      no("a window without cycles", cycling(_.updated(27, 0L)))
      no("a negative cycle", cycling(_.updated(27, -1L)))
      // The client gives the same verdict as the mint on each.
      val now = ctx.getHeight + 1L
      def problem(edit: Vector[Long] => Vector[Long]) = SeriesTerms(World(ctx, kind, cycling(edit)).terms).problem(now)
      Seq[Vector[Long] => Vector[Long]](identity, _.updated(27, 4 * gap), _.updated(27, least), _.updated(27, least + 2).updated(28, window + 1))
        .foreach(e => problem(e) shouldBe None)
      Seq[Vector[Long] => Vector[Long]](_.updated(27, 4 * gap + 1), _.updated(27, least - 1), _.updated(28, window - 1), _.updated(29, 1L),
        _.updated(27, 0L), _.updated(27, -1L), _.updated(27, least - 10).updated(20, 81L), _.updated(19, 91L)).foreach(e => problem(e) should not be None)
    }
  }

  for (kind <- kinds) property(s"$kind closing: whoever holds every unit ends an empty pool at any height, directly") {
    withCtx { ctx =>
      for (w <- Seq(World(ctx, kind), World(ctx, kind, cycling()))) {
        def close(height: Int, in: InputUTXO = w.poolIn(), held: Long = -1L, kept: Long = 0L) = {
          val units = if (held < 0L) w.supply(in) else held
          buildAt(ctx, height, Seq(op(in, w.c.depositRedeem), funding(ctx, w.runner, 2, slack, Seq(Token(lpId, units)))),
            Seq(UTXO(contractOf(w.runner), in.value, in.tokens.drop(2) ++ (if (kept > 0L) Seq(Token(lpId, kept)) else Nil))), w.runner.getAddress,
            burn = Seq(Token(lpId, in.tokens.head.amount + units - kept), in.tokens(1)))
        }
        Seq(w.h, w.cutoff, maturity - 1, maturity).foreach(h => accepts(w.runner, close(h)))
        // Someone else holds one unit, or one survives.
        Seq(w.h, maturity).foreach { h =>
          rejectsAtSigning(w.runner, close(h, held = w.supply(w.poolIn()) - 1L))
          rejectsAtSigning(w.runner, close(h, kept = 1L))
        }
        val lent = w.lend(w.poolIn(), w.basicPrice).pool
        Seq(w.h, maturity).foreach(h => rejectsAtSigning(w.runner, close(h, in = lent)))
        // A resting redemption of every unit still waits for maturity.
        val pool = w.poolIn()
        def resting(height: Int) = {
          val all = w.intent(1L, w.supply(pool), 1)
          w.batch(pool, Seq(all), Seq(tagged(lenderTree(ctx), pool.value + minBox, all.id, pool.tokens.drop(2))), None, height,
            burn = Seq(Token(lpId, issued), pool.tokens(1)))
        }
        accepts(w.runner, resting(maturity))
        rejectsAtSigning(w.runner, resting(maturity - 1))
      }
    }
  }
}
