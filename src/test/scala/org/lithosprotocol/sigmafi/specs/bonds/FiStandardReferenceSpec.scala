package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.standard.{FiStandardContracts, FiStandardPins, Market}
import org.scalatest.propspec.AnyPropSpec
import specs.harness.ContractSpecBase
import org.lithosprotocol.sigmafi.mutations.Contract

/** The compile gate for the FI Standard set: tree version, the registry against the spec bases, and the pins. */
class FiStandardReferenceSpec extends AnyPropSpec with ContractSpecBase {

  private def same(a: Contract, b: Contract): Unit = {
    a.propBytes.toSeq shouldBe b.propBytes.toSeq
    a.hashedPropBytes.toSeq shouldBe b.hashedPropBytes.toSeq
  }
  private def sameExpression(a: Contract, b: Contract): Unit = {
    a.valueBytes.toSeq shouldBe b.valueBytes.toSeq
    a.hashedValueBytes.toSeq shouldBe b.hashedValueBytes.toSeq
  }

  property("the registry lists every FI contract once, per market where it is compiled per asset") {
    withCtx { ctx =>
      val labels = FiStandardReference.compiled(ctx).entries.map(_.label)
      labels.size shouldBe 24
      labels.distinct.size shouldBe 24
    }
  }

  property("every FI Standard script compiles at ErgoTree v3 with the size bit set") {
    withCtx { ctx =>
      FiStandardReference.compiled(ctx).entries.foreach { e =>
        withClue(s"${e.label}: ") {
          e.contract.ergoTree.version shouldBe 3
          (e.contract.ergoTree.header & 0x08).toByte should not be 0.toByte
        }
      }
    }
  }

  property("the registry compiles exactly what the FI spec bases compile, byte for byte") {
    withCtx { ctx =>
      val r = FiStandardReference.compiled(ctx)
      val f = FiStandardSpecBase.compiled(ctx)
      val m = FiStandardMarketSpecBase.compiled(ctx)
      val s = FiStandardSharesSpecBase.compiled(ctx)
      same(r.couponVault, f.couponVault)
      sameExpression(r.liquidation, f.payout)
      val erg = r.market(Market.Erg)
      val tok = r.market(Market.SigUsd)
      withClue("ERG: ") {
        same(erg.bond, f.ergBond); same(erg.order, m.erg.order); same(erg.pricedOrder, m.erg.pricedOrder); same(erg.offer, m.erg.offer)
        same(erg.fractionalVault, s.ergVault); same(erg.fractionalMint, s.ergMint)
        sameExpression(erg.covenant, f.ergCovenant); sameExpression(erg.fillGuard, m.erg.guard)
        sameExpression(erg.policy, m.erg.policy); sameExpression(erg.accruedAsk, m.erg.accruedAsk)
        sameExpression(erg.yieldOrder, m.erg.yieldOrder)
      }
      withClue("SigUSD: ") {
        same(tok.bond, f.tokenBond); same(tok.order, m.token.order); same(tok.pricedOrder, m.token.pricedOrder); same(tok.offer, m.token.offer)
        same(tok.fractionalVault, s.vault); same(tok.fractionalMint, s.mint)
        sameExpression(tok.covenant, f.tokenCovenant); sameExpression(tok.fillGuard, m.token.guard)
        sameExpression(tok.policy, m.token.policy); sameExpression(tok.accruedAsk, m.token.accruedAsk)
        sameExpression(tok.yieldOrder, m.token.yieldOrder)
      }
    }
  }

  property("the pinned trees and the reference document match the compiler") {
    withCtx(FiStandardReference.check)
  }

  property("the pins the client loads are the compiled trees, byte for byte, with the same expression hashes") {
    withCtx { ctx =>
      val compiled = FiStandardReference.compiled(ctx).entries
      val loaded = FiStandardPins.load.entries
      loaded.map(_.label) shouldBe compiled.map(_.label)
      loaded.zip(compiled).foreach { case (l, c) =>
        withClue(s"${c.label}: ") {
          l.contract.propBytes.toSeq shouldBe c.contract.propBytes.toSeq
          if (c.expression) l.contract.hashedValueBytes.toSeq shouldBe c.contract.hashedValueBytes.toSeq
        }
      }
    }
  }

  property("every box script shares one template across repayment assets") {
    withCtx { ctx =>
      val r = FiStandardReference.compiled(ctx)
      val (e, t) = (r.market(Market.Erg), r.market(Market.SigUsd))
      Seq("Bond" -> (e.bond, t.bond), "Order" -> (e.order, t.order), "PricedOrder" -> (e.pricedOrder, t.pricedOrder), "LendOffer" -> (e.offer, t.offer),
        "FractionalVault" -> (e.fractionalVault, t.fractionalVault),
        "FractionalMint" -> (e.fractionalMint, t.fractionalMint)).foreach { case (name, (a, b)) =>
        withClue(s"$name: ") { a.ergoTree.template.toSeq shouldBe b.ergoTree.template.toSeq }
      }
    }
  }

  property("the pinned FI bond commits to the ZC bond vault, the coupon pot and the covenant; the pot to the bond vault; the share vault to the bond vault, the pot and the bond; the offer to both orders, not to the pot; the ask pricing to the bond and the pot; the priced order to its yield expression") {
    withCtx { ctx =>
      import sigma.Coll
      import sigma.ast.SCollection.SByteArray
      val r = FiStandardReference.compiled(ctx)
      val zcVault = ZcStandardSpecBase.scripts(ctx).vault
      def pins(holder: Contract, hash: Array[Byte]): Boolean = holder.ergoTree.constants.exists { c =>
        c.tpe == SByteArray && c.value.asInstanceOf[Coll[Byte]].toArray.sameElements(hash)
      }
      pins(r.couponVault, zcVault.hashedPropBytes) shouldBe true
      Market.all.foreach { m =>
        val c = r.market(m)
        withClue(s"$m: ") {
          pins(c.fractionalVault, zcVault.hashedPropBytes) shouldBe true
          pins(c.fractionalVault, c.bond.hashedPropBytes) shouldBe true
          pins(c.bond, zcVault.hashedPropBytes) shouldBe true
          pins(c.bond, r.couponVault.hashedPropBytes) shouldBe true
          pins(c.bond, c.covenant.hashedValueBytes) shouldBe true
          pins(c.order, c.bond.hashedPropBytes) shouldBe true
          pins(c.order, r.liquidation.hashedValueBytes) shouldBe true
          pins(c.offer, c.order.hashedPropBytes) shouldBe true
          pins(c.offer, c.bond.hashedPropBytes) shouldBe true
          pins(c.offer, c.pricedOrder.hashedPropBytes) shouldBe true
          pins(c.offer, r.couponVault.hashedPropBytes) shouldBe false
          pins(c.pricedOrder, c.bond.hashedPropBytes) shouldBe true
          pins(c.pricedOrder, r.liquidation.hashedValueBytes) shouldBe true
          pins(c.pricedOrder, c.yieldOrder.hashedValueBytes) shouldBe true
          pins(c.order, c.yieldOrder.hashedValueBytes) shouldBe false
          pins(c.accruedAsk, c.bond.hashedPropBytes) shouldBe true
          pins(c.accruedAsk, r.couponVault.hashedPropBytes) shouldBe true
          pins(c.offer, c.fractionalMint.hashedPropBytes) shouldBe true
          pins(c.fractionalMint, c.fractionalVault.hashedPropBytes) shouldBe true
          pins(c.fractionalVault, r.couponVault.hashedPropBytes) shouldBe true
          pins(c.policy, r.liquidation.hashedValueBytes) shouldBe true
        }
      }
    }
  }
}
