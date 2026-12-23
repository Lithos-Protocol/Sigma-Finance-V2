package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.standard.Market
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.Contract

import scala.util.Random

/** What the pricing specs rest on: the contracts they run are the registry's, and their own formulas agree with the builders'. */
class FiStandardContractSetSpec extends AnyPropSpec with FiStandardPricingSpecBase {

  property("the pricing specs run the registry's contracts: pot, bond, both orders, offer and both expressions have its hashes in both markets") {
    withCtx { ctx =>
      def tree(a: Contract, b: Contract): Unit = a.hashedPropBytesHex shouldBe b.hashedPropBytesHex
      def expression(a: Contract, b: Contract): Unit = a.hashedValueBytes.toSeq shouldBe b.hashedValueBytes.toSeq
      val registry = FiStandardReference.compiled(ctx)
      val set = FiStandardContractSet
      tree(set.pot(ctx), registry.couponVault)
      Market.all.foreach { market =>
        val m = registry.market(market)
        val erg = market.tokenBytes.isEmpty
        tree(set.bond(ctx, erg), m.bond)
        tree(set.order(ctx, erg), m.order)
        tree(set.pricedOrder(ctx, erg), m.pricedOrder)
        tree(set.offer(ctx, erg), m.offer)
        expression(set.ask(ctx, erg), m.accruedAsk)
        expression(set.markets(ctx).token.yieldOrder, registry.market(Market.all.find(_.tokenBytes.nonEmpty).get).yieldOrder)
      }
      // With the claim wait taken out every contract that names the pot, directly or through the bond, is another one.
      withoutClaimWait {
        Seq(contracts.pot(ctx) -> set.pot(ctx), contracts.bond(ctx, erg = true) -> set.bond(ctx, erg = true),
          contracts.order(ctx, erg = true) -> set.order(ctx, erg = true), contracts.offer(ctx, erg = true) -> set.offer(ctx, erg = true),
          contracts.ask(ctx, erg = true) -> set.ask(ctx, erg = true)).foreach { case (a, b) => a.hashedPropBytesHex should not be b.hashedPropBytesHex }
      }
    }
  }

  property("the specs' formulas and the builders' agree on 100000 random schedules: accrued interest, the most an offer pays, the least principal, in raw units") {
    val r = new Random(41L)
    (1 to 100000).foreach { _ =>
      val period = 1L + r.nextInt(3000)
      val first = r.nextInt(period.toInt + 1).toLong
      val count = r.nextInt(12).toLong
      val terms = Seq(1L + r.nextInt(1000000), 0L, 0L, 0L, 0L, 0L, 0L, r.nextInt(50000).toLong, count, first, period, 0L, 0L, 0L, 0L)
      val paid = if (count == 0L) 0L else r.nextInt(count.toInt + 1).toLong
      val h = 500L + r.nextInt(((count + 2L) * period).toInt + 1)
      val (blocks, rate) = (1L + r.nextInt(500000), r.nextInt(90000).toLong)
      withClue(s"$terms paid=$paid h=$h blocks=$blocks rate=$rate: ") {
        FiStandardFormulas.accrued(500L, terms, paid, h) shouldBe FiStandardPricing.accrued(terms, Seq(0L, 500L, 0L, paid, -1L, 0L, 0L), h)
        val all = FiStandardFormulas.owed(terms.head, terms(7), count, paid)
        all shouldBe FiStandardPricing.owed(terms, paid)
        FiStandardFormulas.mostCost(all, rate, 1, blocks).min(BigInt(terms.head)) shouldBe BigInt(FiStandardPricing.mostCost(terms, paid, rate, blocks))
        FiStandardFormulas.leastPrincipal(FiStandardPricing.owed(terms), rate, 1, blocks) shouldBe BigInt(FiStandardPricing.leastPrincipal(terms, rate, 1, blocks))
      }
    }
  }
}
