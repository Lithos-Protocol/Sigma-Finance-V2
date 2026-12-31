package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}

/** Signed experiments with straight-line accrual, face-value top-ups and average-rate loans.
 *  The world, issuers and settlements are the continuous family's. The pool scripts are
 *  AccrualPrototype's. Expected quantities come from the independent BigInt model below.
 */
class SeriesPoolAccrualSpec extends SeriesPoolAccrualSuite {
  import BondSpecBase._

  for (kind <- kinds) {
    property(s"$kind average rate: exact one-unit boundary and no saving from splitting") {
      withCtx { ctx =>
        val lab = Lab(ctx, kind, accrual = true)
        val unit = if (lab.w.erg) 10000000L else 1L
        val start = inputAt(lab.pool(1000 * unit, 1000 * unit * lab.w.scale), ctx, 1)
        val totals = Seq(1, 2, 4).map { parts =>
          val price = 920 * unit / parts
          val (_, interest) = (1 to parts).foldLeft((start, 0L)) { case ((in, sum), _) =>
            val face = lab.quote(in, price)
            val signed = accepts(lab.w.runner, lab.fill(in, price, face)._2)
            rejectsAtSigning(lab.w.runner, lab.fill(in, price, face - 1)._2)
            (output(signed, 3), sum + face - price)
          }
          interest
        }
        info(s"$kind interest and fees on 920 units in 1, 2 and 4 loans: ${totals.mkString(", ")} raw")
        totals shouldBe totals.sorted
        // The current post-fill rule has the opposite ordering.
        def current(parts: Int): BigInt = (1 to parts).map { i =>
          val (p, u) = (BigInt(920 * unit / parts), BigInt(9200 * i / parts))
          val bps = if (u <= 8000) 400 + 600 * u / 8000 else 1000 + 4000 * (u - 8000) / 2000
          p * bps * (maturity - lab.w.h) / year
        }.sum
        current(1) should be > current(4)
      }
    }

    property(s"$kind a fixed charge per loan is enforced to one raw unit") {
      withCtx { ctx =>
        val free = Lab(ctx, kind, accrual = true)
        val paid = Lab(ctx, kind, accrual = true, charge = 5L)
        def start(l: Lab) = inputAt(l.pool(l.w.seed, l.w.seed * l.w.scale), ctx, 1)
        val price = free.w.seed / 4
        val face = paid.quote(start(paid), price)
        face shouldBe free.quote(start(free), price) + 5
        accepts(paid.w.runner, paid.fill(start(paid), price, face)._2)
        rejectsAtSigning(paid.w.runner, paid.fill(start(paid), price, face - 1)._2)
      }
    }

    property(s"$kind purchases must record the slope and reserve in both the pool and the slot") {
      withCtx { ctx =>
        val lab = Lab(ctx, kind, accrual = true)
        val in = inputAt(lab.pool(lab.w.seed, lab.w.seed * lab.w.scale), ctx, 1)
        val price = lab.w.seed / 4
        val face = lab.quote(in, price) + price / 10
        accepts(lab.w.runner, lab.fill(in, price, face)._2)
        def bump(i: Int, d: Long)(u: UTXO): UTXO = {
          val s = Seq(1L, face, price, lab.slope(face, price, lab.w.h), batchingFee)
          u.withRegNum(4, longsValue(s.updated(i, s(i) + d): _*))
        }
        for (i <- 3 to 4; d <- Seq(-1L, 1L)) rejectsAtSigning(lab.w.runner, lab.fill(in, price, face, editPool = bump(i, d))._2)
        rejectsAtSigning(lab.w.runner, lab.fill(in, price, face,
          editSlot = _.withRegNum(8, lab.slotTerms(face + 1, price, lab.w.h)))._2)
      }
    }

    for (accrual <- Seq(false, true)) {
      val label = if (accrual) "accrual" else "face"
      property(s"$kind $label entry: one-unit bound, then the same cash whichever order deposit and sweep land") {
        withCtx { ctx =>
          val lab = Lab(ctx, kind, accrual)
          import lab.w
          val start = inputAt(lab.pool(w.seed, w.seed * w.scale), ctx, 1)
          val price = w.seed * 3 / 10
          val (f, slot, bond, pool) = lab.lend(start, price, extra = price / 6)
          val face = f.data.head
          val h = (w.h + (maturity - 720)) / 2
          val amount = w.seed / 10
          val quoted = lab.shares(pool, amount, h)
          val early = lab.shares(pool, amount, w.h)
          if (accrual) quoted should be < early else quoted shouldBe early

          val entered = output(accepts(w.runner, lab.deposit(pool, amount, quoted, h)), 0)
          rejectsAtSigning(w.runner, lab.deposit(pool, amount, quoted + 1, h))
          rejectsAtSigning(w.runner, lab.deposit(pool, amount, 1, maturity - 720))
          if (!w.erg) rejectsAtSigning(w.runner, lab.deposit(pool, amount, quoted, h, short = 1L))

          // Direct repayment.
          val vault = lab.repay(f, bond, h)
          val net = slot.value + vault.value - 2 * minFee
          def settle(in: InputUTXO) = output(accepts(w.runner,
            lab.sweep(in, slot, Some(vault), net, face, h)), 0)
          val clean = settle(pool)
          val realized = lab.shares(clean, amount, h)
          val after = output(accepts(w.runner, lab.deposit(clean, amount, realized, h)), 0)
          val before = settle(entered)
          lab.cash(before) shouldBe lab.cash(after)
          lab.state(after) shouldBe Seq(0L, 0L, 0L, 0L, 0L)
          rejectsAtSigning(w.runner, lab.sweep(pool, slot, Some(vault), net, face, h, drop = Seq(1L, 0L)))
          // Face plus reserves reproduces the settled price. Accrual shares unearned interest.
          if (accrual) quoted should be > realized
          else (quoted - realized).abs should be <= 1L

          // A slot already auctioned for 45% of face. Only its settlement is synthetic.
          val recovered = face * 45 / 100
          val lost = inputAt(UTXO(lab.a.slot, minFee + (if (w.erg) recovered else minBox),
            slot.tokens.last +: w.currency(recovered), Seq(emptyBytes, emptyBytes, emptyBytes,
              bytesValue(lpId.getBytes), lab.slotTerms(face, price, w.h, h - 250L), ErgoValue.of(2.toByte))), ctx, 5)
          val afterLoss = output(accepts(w.runner,
            lab.sweep(pool, lost, None, lost.value - minFee, recovered, h)), 0)
          val cheap = lab.shares(afterLoss, amount, h)
          cheap should be > quoted
          val overpaid = 100.0 * (1 - quoted.toDouble / cheap)
          info(f"$kind $label shares: live $quoted, after repayment $realized, after 45%% recovery $cheap " +
            f"(entering before the loss is swept costs $overpaid%.1f%% of the shares)")
        }
      }
    }

    property(s"$kind the straight line starts at or above cost, reaches face and matches each loan's own line") {
      withCtx { ctx =>
        val lab = Lab(ctx, kind, accrual = true)
        val start = inputAt(lab.pool(lab.w.seed, lab.w.seed * lab.w.scale), ctx, 1)
        val (f1, _, _, one) = lab.lend(start, lab.w.seed / 4)
        val h2 = lab.w.h + 400 // before the fixture order expires
        val p2 = lab.w.seed / 5
        val face2 = lab.quote(one, p2, h2)
        val two = output(accepts(lab.w.runner, lab.fill(one, p2, face2, h2)._2), 3)
        val s = lab.state(two)
        val (p1, r1) = (lab.w.seed / 4, f1.data.head)
        for (h <- Seq(h2, h2 + 7000, maturity - 721, maturity)) {
          val value = BigDecimal(s(1)) - BigDecimal(s(3)) * (maturity - h) / 1000000
          val separate = BigDecimal(p1) + BigDecimal(r1 - p1) * (h - lab.w.h) / (maturity - lab.w.h) +
            BigDecimal(p2) + BigDecimal(face2 - p2) * (h - h2) / (maturity - h2)
          value should be >= (separate - BigDecimal("0.000001"))
          (value - separate) should be < BigDecimal(1)
        }
      }
    }
  }
}
