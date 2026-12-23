package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.scalatest.propspec.AnyPropSpec

/**
 * A search of one block: every sequence of Pay, claim, Record, Cure, Recollateralize and repayment on one bond, then a
 * purchase of its unit by the lend offer and from the priced ask, shown every state the block gave the bond and the pot.
 */
class FiStandardOneBlockSearchSpec extends AnyPropSpec with FiStandardOneBlockSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  /**
   * The search from every state a block can begin with, `depth` transactions deep; `states` limits it to those starts. A purchase
   * is harmful when it charges the buyer for coupons or interest the unit no longer holds, or sells it under what it held.
   */
  private def search(ctx: BlockchainContext, kind: Kind, depth: Int, states: String => Boolean = _ => true): Unit = {
    var seen = 0
    val (offers, asks) = (Tally(), Tally())
    for ((name, first) <- starts(ctx, kind) if states(name); b <- blocks(first, depth)) {
      seen += 1
      offerCells(b, offerWith(b.now.w), offers)
      askCells(b, askWith(b.now.w), asks)
      // The pot always holds exactly the coupons paid and not counted as claimed, so no claim is ever empty.
      if (b.settled.isEmpty) withClue(s"$name, ${b.done}")(heldIn(b.now) shouldBe b.now.pot.map(p => b.now.w.coupon * (b.now.paid - claimedOf(p))).getOrElse(0L))
      // No claim signs in the block of a Pay.
      b.done.sliding(2).foreach(s => withClue(s"$name, ${b.done}")(s.headOption.contains("Pay") && s.last.startsWith("Claim") shouldBe false))
    }
    println(s"FIBLOCK|$kind|$depth transactions deep|$seen blocks|offer: ${offers.refused} refused, ${offers.fine} fine, ${offers.bad.size} harmful|" +
      s"ask: ${asks.refused} refused, ${asks.fine} fine, ${asks.bad.size} harmful")
    offers.fine should be > 10
    asks.fine should be > 10
    withClue(offers.bad.take(5).mkString("\n"))(offers.bad shouldBe empty)
    withClue(asks.bad.take(5).mkString("\n"))(asks.bad shouldBe empty)
  }

  for (kind <- kinds) {
    property(s"one block of up to two transactions, then a purchase shown any state of it: no lend offer and no priced ask charges for coupons the unit does not hold, or sells it under what it held ($kind)") {
      withCtx(search(_, kind, 2))
    }
  }

  /** What the search finds with the claim wait taken out of the pot. */
  private def found(ctx: BlockchainContext, kind: Kind, depth: Int): Unit = withoutClaimWait {
    val (o, a) = (Tally(), Tally())
    for ((_, first) <- starts(ctx, kind); b <- blocks(first, depth)) { offerCells(b, offerWith(b.now.w), o); askCells(b, askWith(b.now.w), a) }
    println(s"FIBLOCK|$kind|$depth transactions deep, no claim wait|offer: ${o.bad.size} harmful|ask: ${a.bad.size} harmful|${(o.bad ++ a.bad).headOption.getOrElse("")}")
    o.bad should not be empty
    a.bad should not be empty
  }

  for (kind <- kinds) {
    property(s"the same search of two transactions, with the claim wait taken out of the pot, finds harmful purchases by the lend offer and from the priced ask ($kind)") {
      withCtx(found(_, kind, 2))
    }
  }
}
