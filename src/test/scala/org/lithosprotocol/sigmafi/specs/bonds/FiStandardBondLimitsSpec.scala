package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}

import scala.util.{Failure, Success, Try}

/** FI_Standard_Bond at its limits: extreme schedule terms, a stale oracle, the quiet zone, wrong var types. */
class FiStandardBondLimitsSpec extends AnyPropSpec with FiStandardSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private def at(w: W, paid: Long = 0L, last: Long = -1L, deadline: Long = 0L, clock: Long = -1L,
                 stamp: Int = -1): InputUTXO = fiIn(w, fiBox(w, paid, last, deadline, clock, stamp))

  /** Sign and report, without asserting. */
  private def observe(tag: String, p: ErgoProver, t: => Tx): Boolean = {
    val r = Try(prover(p, t))
    r match {
      case Success(_) => println(s"BONDLIMITS|$tag|ACCEPTED")
      case Failure(e) => println(s"BONDLIMITS|$tag|REJECTED|${String.valueOf(e.getMessage).take(160).replace('\n', ' ')}")
    }
    r.isSuccess
  }
  private def prover(p: ErgoProver, t: Tx): SignedTransaction = p.sign(t.unsigned)

  // ─── the schedule terms are clamped, so no Long in them can throw ──────────────────────────────

  property("schedule overflow: with Long.MaxValue in a schedule term, repayment before maturity signs; so do recollateralize and maturity liquidation") {
    withCtx { ctx =>
      for (kind <- Seq[Kind](TokenBond, ErgBond)) {
        val base = world(ctx, kind)
        val h = base.due(0) - 10
        // Sanity: the same tx on the default terms signs.
        ok(borrower(ctx), fiRepayTx(base, at(base), h))
        // 8 count, 9 first-due offset, 10 period, 11 grace, 13 cure window: each Long.MaxValue alone,
        // and 9 with count 0 (no coupons at all; the schedule is still evaluated).
        val cases = Seq(8, 9, 10, 11, 13).map(i => s"R6($i)=MaxValue" -> base.copy(terms = base.terms.updated(i, Long.MaxValue))) :+
          ("count=0, R6(9)=MaxValue" -> base.copy(terms = base.terms.updated(8, 0L).updated(9, Long.MaxValue)))
        cases.foreach { case (name, w) =>
          withClue(s"$kind $name: ") {
            ok(borrower(ctx), fiRepayTx(w, at(w), h))
            ok(borrower(ctx), fiRepayTx(w, at(w, paid = 1000000L), w.maturity.toInt - 1))
            ok(borrower(ctx), recollatTx(w, at(w), w.start + 60))
            ok(executor(ctx), fiLiquidateTx(w, at(w), w.maturity.toInt))
          }
        }
        // A grace of Long.MaxValue reads as 1000000000 blocks: no coupon liquidates before maturity.
        val g = base.copy(terms = base.terms.updated(11, Long.MaxValue))
        no(executor(ctx), fiLiquidateTx(g, at(g), g.maturity.toInt - 1))
        // Negative terms clamp to their lower bound: a first-due offset of Long.MinValue reads as 0, so
        // coupon 0 is due at the start height and missed from start + grace.
        val n = base.copy(terms = base.terms.updated(9, Long.MinValue))
        no(executor(ctx), fiLiquidateTx(n, at(n), n.start + grace - 1))
        ok(executor(ctx), fiLiquidateTx(n, at(n), n.start + grace))
        ok(borrower(ctx), fiRepayTx(n, at(n), n.start + grace - 1))
        no(borrower(ctx), fiRepayTx(n, at(n), n.start + grace))
      }
    }
  }

  // ─── known limit: an oracle outage during a cure window turns into liquidation. ────────────────
  // Pins current behaviour; the design question is the standard author's.

  property("oracle outage (known limit): with the oracle older than R6(14), Cure is impossible however much is added; Recollateralize does not clear; liquidation at the deadline") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = w.due(0) + 5
      val breached = spendOutput(ok(executor(ctx), recordTx(w, at(w, paid = 1L), h, 0L)), 0)
      val d = h + cureBlocks
      val stale = Seq(oracle(ctx, w.calm, d - 1 - maxAge - 1))
      // 10 ERG more than needed, at the calm price: still refused, the oracle is one block too old.
      val rich = succ(breached, r9(breached).updated(5, 0L), d - 1).addValue(10L * Parameters.OneErg)
      no(borrower(ctx), cureTx(w, breached, d - 1, next = rich, data = stale))
      // The same top-up through Recollateralize signs but leaves the deadline in place...
      val topped = spendOutput(ok(borrower(ctx), recollatTx(w, breached, d - 1,
        next = regrown(w, breached, d - 1).addValue(10L * Parameters.OneErg))), 0)
      r9(topped)(5) shouldBe d.toLong
      // ...so at the deadline anyone liquidates the over-collateralized bond.
      ok(executor(ctx), fiLiquidateTx(w, topped, d))
    }
  }

  // ─── the quiet zone: a keeper's Record breach cannot void the borrower's last-block Pay; one before
  // the zone re-creates the box, with blocks left to rebuild. ────────────────────────────────

  property("quiet zone: Record in the last grace / 2 blocks is refused; one just before the zone voids a Pay that is rebuilt in time") {
    withCtx { ctx =>
      val w = world(ctx)
      val b = at(w)
      val missed = w.due(0) + grace
      val zone = missed - grace / 2
      // The borrower's Pay at missed-1 against b is valid, and the lender's Record against the same b
      // at missed-1 (the bond is below ratio) is now refused, so it cannot void the Pay.
      ok(borrower(ctx), payTx(w, b, missed - 1))
      no(lender(ctx), recordTx(w, b, missed - 1, 0L, by = lender(ctx)))
      no(lender(ctx), recordTx(w, b, zone, 0L, by = lender(ctx)))
      // A Record the block before the zone re-creates the box under a Pay built on b...
      val s1 = spendOutput(ok(lender(ctx), recordTx(w, b, zone - 1, 0L, by = lender(ctx))), 0)
      // ...and the Pay rebuilt against s1 anywhere in the zone signs; nothing but the borrower can move s1 there.
      Seq(zone, missed - 1).foreach(h => ok(borrower(ctx), payTx(w, s1, h)))
      no(executor(ctx), fiLiquidateTx(w, s1, missed - 1))
      ok(executor(ctx), fiLiquidateTx(w, s1, missed))
    }
  }

  // ─── edge terms ──────────────────────────────────────────────────────────────────────────────

  property("R6 edges: period 0 reads as 1; count 0 never liquidates on coupons nor records; a cure window below 1 shuts Record") {
    withCtx { ctx =>
      val base = world(ctx)
      val p0 = base.copy(terms = base.terms.updated(10, 0L))
      // step 1: coupon k due at s+200+k; Pay of coupon 0 opens at due-1.
      ok(borrower(ctx), payTx(p0, at(p0), p0.due(0) - 1))
      no(borrower(ctx), payTx(p0, at(p0), p0.due(0) - 2))
      ok(executor(ctx), fiLiquidateTx(p0, at(p0, paid = 2L), p0.due(0) + grace + 2))
      val c0 = base.copy(terms = base.terms.updated(8, 0L))
      no(executor(ctx), fiLiquidateTx(c0, at(c0), c0.due(2) + grace))
      no(executor(ctx), recordTx(c0, at(c0), c0.due(0) + 5, 0L))
      no(borrower(ctx), payTx(c0, at(c0), c0.due(0) - 10))
      // Cure window 0 (the deadline would equal the Record height, born liquidatable): Record refused.
      val h = base.due(0) + 5
      Seq(0L, -1L).foreach { c =>
        val z = base.copy(terms = base.terms.updated(13, c))
        no(executor(ctx), recordTx(z, at(z, paid = 1L), h, 0L, next = recorded(z, at(z, paid = 1L), h, 0L, h.toLong + c)))
      }
      // Cure window 1 (no order fills a covenant with a window under 30; the bond itself takes 1): Record
      // signs. With the earliest deadline the breach is final in the next block, and no Cure signs in its own; one
      // block of window more, and that next block takes the Cure.
      val one = base.copy(terms = base.terms.updated(13, 1L))
      val s = spendOutput(ok(executor(ctx), recordTx(one, at(one, paid = 1L), h, 0L,
        next = recorded(one, at(one, paid = 1L), h, 0L, h + 1L))), 0)
      no(executor(ctx), fiLiquidateTx(one, s, h))
      no(borrower(ctx), cureTx(one, s, h))
      ok(executor(ctx), fiLiquidateTx(one, s, h + 1))
      val two = base.copy(terms = base.terms.updated(13, 2L))
      val t = spendOutput(ok(executor(ctx), recordTx(two, at(two, paid = 1L), h, 0L,
        next = recorded(two, at(two, paid = 1L), h, 0L, h + 2L))), 0)
      no(borrower(ctx), cureTx(two, t, h))
      ok(borrower(ctx), cureTx(two, t, h + 1))
      ok(executor(ctx), fiLiquidateTx(two, t, h + 2))
    }
  }

  // ─── var-type confusion: var 6 as Coll[Byte] beside a Cure ─────────────────────────────────────

  property("var types: a path var of the wrong type does not reach another path") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = w.due(0) + 5
      val open = at(w, last = 0L, deadline = h + 50L)
      val cov = 8 -> covVar(w.covenant)
      observe("cure + var6 Coll[Byte]", borrower(ctx), cureTx(w, open, h, vs = Seq(6 -> bytesValue(Array[Byte](1)), 7 -> int(0), cov))) shouldBe false
      observe("pay var4 Long", borrower(ctx), payTx(w, at(w), h - 15, vs = Seq(4 -> ErgoValue.of(0L), 5 -> int(1)))) shouldBe false
      // A Cure whose var 7 is a Long: neither the bond nor the covenant may read it as a path.
      observe("cure var7 Long", borrower(ctx), cureTx(w, open, h, vs = Seq(7 -> ErgoValue.of(0L), cov))) shouldBe false
    }
  }
}
