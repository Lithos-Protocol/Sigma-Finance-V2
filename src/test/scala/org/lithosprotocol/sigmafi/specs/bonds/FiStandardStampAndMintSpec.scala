package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.ergoplatform.appkit._
import org.scalatest.propspec.AnyPropSpec
import sigma.Colls
import org.lithosprotocol.sigmafi.mutations.{Contract, Token}

/**
 * Settlement stamp, re-recording a date and the FI share mint. Every property signs the
 * transaction it names, so each passes while the behaviour it pins exists.
 *
 * - The settlement stamp pin against the node's monotonic rule and refreshes.
 * - The refusal of a second Record of one date, shown with a mutant that drops the clause.
 * - The FI mint compared byte for byte with ZC's mint.
 */
class FiStandardStampAndMintSpec extends AnyPropSpec with FiStandardSharesSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val cache = scala.collection.mutable.Map.empty[String, Contract]
  private def once(key: String)(c: => Contract): Contract = cache.getOrElseUpdate(key, c)

  // ═══ SETTLEMENT STAMP ═══════════════════════════════════════════════════════

  property("after a bond Refresh (successor stamped HEIGHT - 60) repay and liquidation still settle with a fresh fee box; the node's monotonic rule and HEIGHT - 15 never conflict") {
    withCtx { ctx =>
      // Repay: a long bond, every coupon paid, refreshed after 525600 blocks, repaid one block later.
      val w = world(ctx, life = 600000L)
      val b = fiIn(w, fiBox(w, paid = couponCount))
      val h = w.start + RefreshAge + 1
      val rb = spendOutput(ok(executor(ctx), refreshTx(w, b, h)), 0)
      rb.input.getCreationHeight shouldBe h - 60
      val rep = ok(borrower(ctx), fiRepayTx(w, rb, h + 1))
      val src = spendOutput(rep, 0)
      src.input.getCreationHeight shouldBe h + 1
      // The share vault pulls it in that block.
      val v = vaultBox(ctx, minBox + pullFee, Seq(Token(handShare, N + 1L), Token(bondAsset, 1L)), h - 50, c = fvOf(w))
      ok(executor(ctx), pullTx(w, v, src, h + 1))
      // Liquidation: a short bond refreshed after maturity, liquidated by a keeper whose fee box is from this block.
      val w2 = world(ctx)
      val b2 = fiIn(w2, fiBox(w2))
      val h2 = w2.start + RefreshAge + 1
      val rb2 = spendOutput(ok(executor(ctx), refreshTx(w2, b2, h2)), 0)
      ok(executor(ctx), txAt(ctx, h2 + 1, Seq(vars(rb2, Seq(0 -> liqVar(fi(ctx).payout), 1 -> int(0))),
        wallet(ctx, executor(ctx), 7, h2 + 1)), Seq(proceeds(w2, rb2)), executor(ctx).getAddress))
    }
  }

  // ═══ ONE RECORD PER DATE ══════════════════════════════════════════════════

  property("a date already recorded is refused by k > lastBreach: the bond without it signs the same re-record") {
    withCtx { ctx =>
      val w = world(ctx)
      val mut = once("noRise")(FiStandardSpecBase.bondVariant(ctx, SigUSD.getBytes, fi(ctx).couponVault,
        "k > lastBreach && " -> ""))
      val b = fiIn(w, fiBox(w, paid = 1L).setContract(mut))
      val h = w.due(0) + 5
      val breached = spendOutput(ok(borrower(ctx), recordTx(w, b, h, 0L, by = borrower(ctx),
        next = recorded(w, b, h, 0L).subValue(FiStandardSpecBase.RecordBounty))), 0)
      val cleared = spendOutput(ok(borrower(ctx), cureTx(w, breached, h + 1,
        next = cured(w, breached, h + 1).addValue(FiStandardSpecBase.RecordBounty))), 0)
      ok(executor(ctx), recordTx(w, cleared, h + 2, 0L, price = w.slump + 1L))
      ok(executor(ctx), recordTx(w, cleared, h + 2, 0L, price = w.slump + 1L,
        next = recorded(w, cleared, h + 2, 0L).subValue(FiStandardSpecBase.RecordBounty)))
    }
  }

  // ═══ MINT ═════════════════════════════════════════════════════════════════

  property("FI_Standard_FractionalMint with its minimum set back to 2000000 nanoERG and the creation-height bounds, the cap on the vault's spare nanoERG, the share output's token count, the pinned cancel refund and the default for a missing token taken out is byte-identical to ZC_Standard_FractionalMint bound to the FI vault") {
    withCtx { ctx =>
      val src = ScriptGenerator.mkScript(FiStandardSharesSpecBase.MintPath)
      val cancel = src.substring(src.indexOf("        if (ownerAuth) {"), src.lastIndexOf("    }\n}"))
      val back = FiStandardSpecBase.synchronized {
        Contract.fromErgoContract(ctx.compileContract(ConstantsBuilder.create()
          .item("CONST_FRACTIONAL_VAULT_HASH", Colls.fromArray(fv(ctx).hashedPropBytes)).build(),
          FiStandardSpecBase.edited(src,
            Seq(cancel -> "        sigmaProp(ownerAuth)\n",
              "SELF.tokens.getOrElse(0, (SELF.id, 0L))" -> "SELF.tokens(0)",
              "shareOut.tokens.size == 1 &&" -> "shareOut.tokens.size > 0 &&",
              "pullFee >= 100000000L" -> "pullFee >= 2000000L",
              " &&\n                shareOut.creationInfo._1 >= HEIGHT - 1000L" -> "",
              "vault.value - pullFee <= 1000000L &&\n                " -> "",
              " &&\n                vault.creationInfo._1 >= HEIGHT - 1000L" -> "",
              " &&\n            b.creationInfo._1 > HEIGHT - 1051200" -> ""))))
      }
      back.ergoTree.bytes.toSeq shouldBe FiStandardSharesSpecBase.zcMintFor(ctx, fv(ctx)).ergoTree.bytes.toSeq
      shares(ctx).mint.ergoTree.bytes.toSeq should not be back.ergoTree.bytes.toSeq
    }
  }
}
