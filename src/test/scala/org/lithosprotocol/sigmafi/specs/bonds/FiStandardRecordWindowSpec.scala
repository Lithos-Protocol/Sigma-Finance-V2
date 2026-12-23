package org.lithosprotocol.sigmafi
package specs.bonds

import org.scalatest.propspec.AnyPropSpec

/**
 * FI_Standard_Bond: when Record is open at a checkpoint's due height, for every paid count.
 */
class FiStandardRecordWindowSpec extends AnyPropSpec with FiStandardSharesSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  /** The bond's own schedule formulas for a model check. */
  private def model(start: Long, off: Long, step: Long, g: Long, count: Long) = new {
    val firstDue: Long = start + off
    def missed(h: Long): Long = if (h < firstDue + g) 0L else math.min(count, (h - firstDue - g) / step + 1L)
    def liquidatable(h: Long, paid: Long): Boolean = paid < missed(h)
    def quiet(h: Long, paid: Long): Boolean = {
      val miss = firstDue + paid * step + g
      paid < count && h < miss && h >= miss - math.min(720L, g / 2L)
    }
    def cp(k: Long): Long = firstDue + k * step
  }

  property("with grace <= period, every checkpoint's own due height is open to Record whatever the paid count, unless liquidatable") {
    // Model check over the contract's formulas, then the contract at the edges.
    var counter = 0
    for (g <- 0L to 30L; step <- 1L to 30L; off <- 0L to 3L; count <- 1L to 4L; j <- 0L until count; paid <- 0L to count) {
      val q = model(1000L, off, step, g, count)
      val h = q.cp(j)
      val open = q.liquidatable(h, paid) || !q.quiet(h, paid)
      if (g <= step) withClue(s"g=$g step=$step off=$off count=$count j=$j paid=$paid")(open shouldBe true)
      else if (!open) counter += 1
    }
    counter should be > 0 // grace > period does shut a checkpoint's due height for some paid count
    withCtx { ctx =>
      // grace == period == 6 (Q = 3), first-due offset 0, count 3, period far below 720.
      val base = world(ctx)
      val w = base.copy(terms = base.terms.updated(9, 0L).updated(10, 6L).updated(11, 6L))
      def cp(j: Int): Int = w.start + 6 * j
      for (j <- 0 until 3; p <- j to 3)
        withClue(s"j=$j paid=$p")(ok(executor(ctx), recordTx(w, fiIn(w, fiBox(w, paid = p.toLong)), cp(j), j.toLong)))
      // One coupon behind at a later checkpoint's due height: liquidatable instead (grace == period).
      for (j <- 1 until 3) ok(executor(ctx), fiLiquidateTx(w, fiIn(w, fiBox(w, paid = (j - 1).toLong)), cp(j)))
      // count 1, offset 0: the start height itself records.
      val one = w.copy(terms = w.terms.updated(8, 1L))
      ok(executor(ctx), recordTx(one, fiIn(one, fiBox(one)), one.start, 0L))
    }
  }
}
