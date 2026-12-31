package org.lithosprotocol.sigmafi
package specs.app

import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.livetest._
import org.lithosprotocol.sigmafi.standard.SalePricing
import org.ergoplatform.appkit.ErgoValue
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Token, UTXO}

/** Confirmation checks must survive chained successors rebinding and spending the checked box. */
class LiveChecksSpec extends AnyPropSpec with StandardSpecSupport {
  private def step(id: String): Step = LivePlan.steps.find(_.id == id).get

  property("C11 and C13 verify their own outputs after the auction is bought, partly claimed and closed") {
    withCtx { ctx =>
      val w = new World(ctx)
      val e = executor(ctx)
      val share = ErgoId.create("bb" * 32)
      val bond = ErgoId.create("cc" * 32)
      def vault(state: Byte, shares: Long) = w.seed(UTXO(protocol.contracts.dutchVault, MinBox,
        Seq(Token(share, 100000001L)), Seq(bytesValue(bond.getBytes), longsValue(100000000L, shares, 5000000L),
          ErgoValue.of(state), longsValue(120000000L, 30000L, 25000L, 20L, 30L, Long.MaxValue, w.h.toLong, SalePricing.Whole, 0L), bytesValue(Array.empty[Byte]))))
      val opened = vault(1, 100000000L)
      val sold = vault(2, 100000000L)
      val partial = vault(2, 70000000L)
      // These historical boxes are all already spent by the time confirmation is checked.
      Seq(opened, sold, partial).zipWithIndex.foreach { case (b, i) =>
        w.chain.spent(b.id.toString) = (w.chain.unspent.remove(b.id.toString).get, s"successor$i")
      }
      val state = LiveState.fresh(chain = true, maturityBlocks = 40)
        .bindAs("C11", Seq("vaultC" -> opened.id.toString))
        .bindAs("C13", Seq("vaultC" -> sold.id.toString))
        .bindAs("C14", Seq("vaultC" -> partial.id.toString))
      val node = new FakeNode(w.chain, e)
      LiveChecks.verify(step("C11"), state, node, protocol) shouldBe None
      LiveChecks.verify(step("C13"), state, node, protocol) shouldBe None
      // An incorrect state must still fail, rather than treating subsequent progress as a pass.
      LiveChecks.verify(step("C11").copy(check = Check.VaultState("vaultC", 0)), state, node, protocol).get should
        include("state is 1, not 0")
    }
  }
}
