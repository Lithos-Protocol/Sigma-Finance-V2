package org.lithosprotocol.sigmafi
package specs.app

import org.lithosprotocol.sigmafi.app._
import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.livetest._
import org.lithosprotocol.sigmafi.standard._
import org.ergoplatform.appkit.ErgoProver
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.Token

/** Execute the actual live-plan CLI commands over the offline chain, including their confirmation checks. */
class LivePricingSpec extends AnyPropSpec with StandardSpecSupport {
  private def step(id: String) = LivePlan.steps.find(_.id == id).get

  private class Run(val w: World, p: ErgoProver) {
    var state = LiveState.fresh(chain = true, maturityBlocks = 40).bind("token" -> collateralToken.toString,
      "T0" -> w.h.toString, "M" -> (w.h + 40).toString, "V" -> (w.h + LivePlan.WindowMaturityBlocks).toString)
    val node = new FakeNode(w.chain, p)
    var now: Int = w.h
    def exec(id: String): Unit = {
      val signed = run(LivePlan.fill(step(id).command, state.vars).right.get)
      state = state.bindAs(id, step(id).binds.map(b => b.name -> signed.getOutputsToSpend.get(b.output).getId.toString))
      withClue(s"$id: ")(LiveChecks.verify(step(id), state, node, protocol) shouldBe None)
    }
    def run(line: String): org.ergoplatform.appkit.SignedTransaction = {
      var captured: Option[Prepared] = None
      val app = new StandardApp(w.ctx, node, AppSettings(), _ => (), protocol) {
        override def height: Int = now
        override def submit(prepared: Prepared): Option[String] = { captured = Some(prepared); None }
      }
      StandardCommands.dispatch(app, node, Args.parse(Args.tokenize(line)), hasApiKey = true)
      withClue(s"> $line: ")(w.run(p, captured.get))
    }
  }

  property("the A and B live commands issue moving-yield and on-close yield bonds; A sells yield-priced shares before repaying") {
    withCtx { ctx =>
      val w = new World(ctx)
      val p = borrower(ctx)
      w.fund(p, erg("10"), Token(collateralToken, 10000L))
      val r = new Run(w, p)
      Seq("A1", "A2", "A3", "A5", "A6", "A8", "A9", "A10", "A11", "A12", "A13", "B1", "B2").foreach(r.exec)
      val original = r.state.checkVars("B2")("bondB")
      val bond = protocol.asBond(NodeJson.box(r.node.boxById(original).get)).get
      bond.principal should be > erg("0.1")
      bond.repayment shouldBe erg("0.11")
      bond.maturity - bond.start shouldBe 90L
      // The fill check must keep reading B2's historical output after B3 rebinds the live bond.
      r.state = r.state.bindAs("B3", Seq("bondB" -> "ff" * 32))
      LiveChecks.verify(step("B2"), r.state, r.node, protocol) shouldBe None
      val wrongPayout = w.fund(p, erg("1"))
      val wrong = r.state.bindAs("B2", Seq("principalB" -> wrongPayout.id.toString))
      LiveChecks.verify(step("B2"), wrong, r.node, protocol).get should include("actual borrower payment")
    }
  }

  property("the E live commands exercise a curve offer filling a priced order, yield resale and guarded yield-priced Dutch shares") {
    withCtx { ctx =>
      val w = new World(ctx)
      val p = borrower(ctx)
      w.fund(p, erg("10"), Token(collateralToken, 10000L))
      w.oracle(500000000L, w.h)
      val r = new Run(w, p)
      Seq("O1", "E1", "E2", "E4", "E6", "E7", "E8", "E9", "E10", "E11").foreach(r.exec)
      LiveChecks.verify(step("E2"), r.state, r.node, protocol) shouldBe None
      LiveChecks.verify(step("E4"), r.state, r.node, protocol) shouldBe None
      LiveChecks.verify(step("E9"), r.state, r.node, protocol) shouldBe None
      LiveChecks.verify(step("E9").copy(check = Check.AskPricing("askE", 1L, 1L)), r.state, r.node, protocol).get should
        include("yields differ")
    }
  }

  property("the V live commands fill a window order at maturity V from the wallet, and another from an offer at zcs1's choice") {
    withCtx { ctx =>
      val w = new World(ctx)
      val p = borrower(ctx)
      w.fund(p, erg("10"), Token(collateralToken, 10000L))
      w.oracle(500000000L, w.h)
      val r = new Run(w, p)
      Seq("V1", "V3").foreach(r.exec)
      val bondV = protocol.asBond(NodeJson.box(r.node.boxById(r.state.vars("bondV")).get)).get
      bondV.maturity shouldBe w.h + LivePlan.WindowMaturityBlocks
      bondV.principal should be > erg("0.1")
      bondV.repayment shouldBe erg("0.12")
      Seq("V4", "V5", "V6", "O4", "V7", "V8", "V9", "V10").foreach(r.exec)
    }
  }

  property("C's Dutch vault auctions a whole lot in parts, D's only the thin tokens, and a matured bond's collateral is sold or split") {
    withCtx { ctx =>
      val w = new World(ctx)
      val p = borrower(ctx)
      w.fund(p, erg("10"), Token(collateralToken, 10000L))
      val first = w.oracle(500000000L, w.h)
      val r = new Run(w, p)
      Seq("C1", "C2", "C4", "C5", "C9", "C10", "D1", "D2", "D3", "D4", "H1", "H2", "O1", "E1", "E2", "E7", "E8").foreach(r.exec)
      r.now = r.state.vars("M").toInt
      w.oracle(500000000L, r.now)
      w.chain.unspent.remove(first.id.toString)
      // C6 packs a refund beside this; here bond C goes alone.
      val sale = r.run(LivePlan.fill("liquidate {bondC}", r.state.vars).right.get).getOutputsToSpend.get(0).getId.toString
      r.state = r.state.bindAs("C6", Seq("saleC" -> sale))
      LiveChecks.verify(step("C6"), r.state, r.node, protocol) shouldBe None
      Seq("D9", "E13", "H3", "C7", "H4").foreach(r.exec)
      def vault(name: String) = protocol.asSettlement(NodeJson.box(r.node.boxById(r.state.vars(name)).get)).get
      vault("saleC").collectable(r.now) shouldBe false
      Seq("H4b", "H6", "E12", "E16").foreach(r.exec)
      r.now += 92
      Seq("saleC", "saleD").foreach(n => vault(n).collectable(r.now) shouldBe true)
      Seq("C11", "C12b", "C13", "C14", "D5", "D7", "D8").foreach(r.exec)
      w.tokens(p)(collateralToken) shouldBe 10000L
    }
  }

  property("D's Dutch request builds: its floor is under the ERG bond D holds, so a liquidation opens an excess auction") {
    withCtx { ctx =>
      val w = new World(ctx)
      val p = borrower(ctx)
      w.fund(p, erg("10"), Token(collateralToken, 10000L))
      val r = new Run(w, p)
      Seq("D1", "D2", "D3", "D4").foreach(r.exec)
      val vault = w.app(p).shareVaults().find(_.box.id.toString == r.state.vars("vaultD")).get
      vault.dutch shouldBe true
      vault.auction(2) shouldBe 1000L
    }
  }

  property("G's on-close yield order builds and signs the match that the live batch runner will execute") {
    withCtx { ctx =>
      val w = new World(ctx)
      val p = borrower(ctx)
      w.fund(p, erg("10"), Token(collateralToken, 10000L))
      w.oracle(500000000L, w.h)
      val r = new Run(w, p)
      Seq("G1", "O3").foreach(r.exec)
      val order = r.state.vars("orderG")
      val offer = r.state.vars("offer3")
      w.app(p).batchScan().work.exists(_.command == s"match-offer $offer --order $order") shouldBe true
      val signed = w.run(p, w.app(p).matchOrder(offer, order))
      r.state = r.state.bindAs("G3", Seq("bondG" -> signed.getOutputsToSpend.get(1).getId.toString,
        "principalG" -> signed.getOutputsToSpend.get(2).getId.toString))
      LiveChecks.verify(step("G3"), r.state, r.node, protocol) shouldBe None
    }
  }
}
