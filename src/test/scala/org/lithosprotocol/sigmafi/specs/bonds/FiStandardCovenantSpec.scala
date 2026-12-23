package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.ergoplatform.appkit._
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, UTXO}

import scala.collection.JavaConverters._

/**
 * FI_Standard_ERG_SigUSD_Covenant: its bounds, extreme prices and path selection, plus the refusal of a
 * settlement vault spent alone.
 */
class FiStandardCovenantSpec extends AnyPropSpec with FiStandardSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  property("a settlement vault spent with only the lender's wallet box, paying its tokens to the lender, is refused by the BondVault itself") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = w.due(1) - 10
      val vault = spendOutput(ok(executor(ctx), fiLiquidateTx(w, fiIn(w, fiBox(w)), w.due(0) + grace)), 0)
      // No coupon box among the inputs: the vault's own script refuses.
      no(lender(ctx), txAt(ctx, h, Seq(vault, wallet(ctx, lender(ctx), 8, h)),
        Seq(UTXO(lenderTree(ctx), minBox, vault.tokens)), lender(ctx).getAddress))
    }
  }

  // ═══ COVENANT BOUNDS, PRICES AND PATHS ═════════════════════════════════════

  private def cureIn(w: W, h: Int): InputUTXO = fiIn(w, fiBox(w, last = 0L, deadline = h + 50L))

  property("covenant bounds -- ratio 0, maxAge 0 / 100001, repayment 0 fail both questions; edges pass") {
    withCtx { ctx =>
      val base = world(ctx)
      val h = base.due(0) + 5
      def t(i: Int, v: Long) = base.copy(terms = base.terms.updated(i, v))
      // ratio 0: no Record even far below
      no(executor(ctx), recordTx(t(12, 0L), fiIn(t(12, 0L), fiBox(t(12, 0L))), h, 0L))
      no(borrower(ctx), cureTx(t(12, 0L), cureIn(t(12, 0L), h), h))
      Seq(0L, 100001L).foreach { a =>
        no(executor(ctx), recordTx(t(14, a), fiIn(t(14, a), fiBox(t(14, a))), h, 0L, priced = h))
        no(borrower(ctx), cureTx(t(14, a), cureIn(t(14, a), h), h, priced = h))
      }
      Seq(1L, 100000L).foreach { a =>
        ok(executor(ctx), recordTx(t(14, a), fiIn(t(14, a), fiBox(t(14, a))), h, 0L, priced = h - 1))
        ok(borrower(ctx), cureTx(t(14, a), cureIn(t(14, a), h), h, priced = h - 1))
      }
      // repayment 0 would make Cure trivially "not below"; the guard refuses it. Repayment 1 cures.
      no(borrower(ctx), cureTx(t(0, 0L), cureIn(t(0, 0L), h), h))
      ok(borrower(ctx), cureTx(t(0, 1L), cureIn(t(0, 1L), h), h))
      // Cure freshness edge, signing and refused side
      ok(borrower(ctx), cureTx(base, cureIn(base, h), h, priced = h - maxAge))
      no(borrower(ctx), cureTx(base, cureIn(base, h), h, priced = h + 1))
      no(borrower(ctx), cureTx(base, cureIn(base, h), h,
        data = Seq(oracle(ctx, base.slump, h - 5), oracle(ctx, base.slump, h - 5, index = 22))))
      no(borrower(ctx), cureTx(base, cureIn(base, h), h, data = Seq(oracle(ctx, base.slump, h - 5, amount = 2L))))
    }
  }

  property("extreme price Long.MaxValue does not overflow (BigInt); ERG bond reads covered, SigUSD bond below") {
    withCtx { ctx =>
      val tw = world(ctx)
      val ew = world(ctx, ErgBond)
      val h = tw.due(0) + 5
      ok(executor(ctx), recordTx(tw, fiIn(tw, fiBox(tw)), h, 0L, price = Long.MaxValue))
      no(executor(ctx), recordTx(ew, fiIn(ew, fiBox(ew)), h, 0L, price = Long.MaxValue))
      ok(borrower(ctx), cureTx(ew, cureIn(ew, h), h, price = Long.MaxValue))
      no(borrower(ctx), cureTx(tw, cureIn(tw, h), h, price = Long.MaxValue))
      // ratio Long.MaxValue
      val big = tw.copy(terms = tw.terms.updated(12, Long.MaxValue))
      ok(executor(ctx), recordTx(big, fiIn(big, fiBox(big)), h, 0L, price = tw.calm))
    }
  }

  property("path selection -- Record with var 7 also set, or Cure with var 6 set, is refused by the bond") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = w.due(0) + 5
      no(executor(ctx), recordTx(w, fiIn(w, fiBox(w)), h, 0L, vs = Seq(6 -> int(0), 7 -> int(0), 8 -> covVar(w.covenant))))
      no(borrower(ctx), cureTx(w, cureIn(w, h), h, vs = Seq(6 -> int(0), 7 -> int(0), 8 -> covVar(w.covenant))))
      // Cure with var 6 of another type (Long): does the covenant see Record? (bond reads getVar[Int](6))
      val r = scala.util.Try(ok(borrower(ctx), cureTx(w, cureIn(w, h), h,
        vs = Seq(6 -> ErgoValue.of(0L), 7 -> int(0), 8 -> covVar(w.covenant)))))
      println(s"COVENANT|cure with var6:Long accepted=${r.isSuccess}")
    }
  }

  property("a covenant mutant that measures the Record successor instead of SELF passes the ordinary Record cases; a topped-up successor tells them apart") {
    withCtx { ctx =>
      val src = ScriptGenerator.mkScript(FiStandardSpecBase.CovenantPath)
        .replace("below(SELF)", "below(OUTPUTS(getVar[Int](6).get))")
      val asset = sigma.Colls.fromArray(SigUSD.getBytes)
      val mutCov = Contract.fromErgoContract(ctx.compileContract(
        ConstantsBuilder.create().item("CONST_REPAYMENT_TOKEN", asset).build(), src))
      val mutBond = Contract.fromErgoContract(ctx.compileContract(ConstantsBuilder.create()
        .item("CONST_VAULT_HASH", sigma.Colls.fromArray(scripts(ctx).vault.hashedPropBytes))
        .item("CONST_REPAYMENT_TOKEN", asset)
        .item("CONST_COUPON_VAULT_HASH", sigma.Colls.fromArray(fi(ctx).couponVault.hashedPropBytes))
        .item("CONST_COVENANT_HASH", sigma.Colls.fromArray(mutCov.hashedValueBytes))
        .item("CONST_RECORD_BOUNTY", FiStandardSpecBase.RecordBounty).build(),
        ScriptGenerator.mkScript(FiStandardSpecBase.BondPath)))
      val w = world(ctx)
      val h = w.due(0) + 5
      val b = fiIn(w, fiBox(w).setContract(mutBond))
      val vs = Seq(6 -> int(0), 8 -> covVar(mutCov))
      ok(executor(ctx), recordTx(w, b, h, 0L, vs = vs))
      ok(executor(ctx), recordTx(w, b, h, 0L, vs = vs, next = recorded(w, b, h, 0L).addValue(1L)))
      no(executor(ctx), recordTx(w, b, h, 0L, vs = vs, price = w.calm))
      // The distinguishing case: the real covenant records a breach on a below SELF
      // even when the recorder tops up the successor; the mutant refuses.
      val real = fiIn(w, fiBox(w))
      ok(executor(ctx), recordTx(w, real, h, 0L, next = recorded(w, real, h, 0L).addValue(5L * Parameters.OneErg)))
      no(executor(ctx), recordTx(w, b, h, 0L, vs = vs, next = recorded(w, b, h, 0L).addValue(5L * Parameters.OneErg)))
    }
  }
}
