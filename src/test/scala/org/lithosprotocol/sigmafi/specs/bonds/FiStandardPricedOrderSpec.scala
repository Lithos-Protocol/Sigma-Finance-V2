package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.scalactic.source.Position
import org.scalatest.Tag
import sigma.Colls
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, UTXO}

/**
 * Every test of `FiStandardOrderSpec` again, on `FI_Standard_PricedOrder`. The priced order is a copy of the plain order kept
 * by hand, and it holds the same collateral. Its yield line here is one any principal meets, so whatever is refused is refused
 * by the order itself. The rules only the priced order has are in `FiStandardPricedOrderTermsSpec`.
 */
class FiStandardPricedOrderSpec extends FiStandardOrderSpec {
  import ZcStandardSpecBase._

  // Titles are told apart from the plain order's in a test report.
  override protected def property(name: String, tags: Tag*)(run: => Any)(implicit pos: Position): Unit =
    super.property(s"priced order: $name", tags: _*)(run)

  override protected def bareRegisters: Int = 6

  /** The rule that a covenant order names a guard, as each order states it. */
  private val guardRule = "sigmaProp(core && borrower(12) == 0L)"
  private val noGuard = "(guard.size == 32 || (guard.size == 0 && borrower(12) == 0L))" -> "(guard.size == 32 || guard.size == 0)"

  override protected def orderVariant(w: W, edits: (String, String)*): Contract =
    FiStandardMarketSpecBase.pricedOrderFor(w.ctx, w.bond, repaymentBytes(w),
      edits.map { case (a, b) => if (a == guardRule) noGuard else a -> b }: _*)

  override protected def mk(ctx: BlockchainContext): FiStandardMarketSpecBase.Markets = {
    val m = super.mk(ctx)
    m.copy(erg = m.erg.copy(order = m.erg.pricedOrder), token = m.token.copy(order = m.token.pricedOrder))
  }

  private def policiesOf(a: Array[Byte], b: Array[Byte]): ErgoValue[_] =
    ErgoValue.of(Colls.fromArray(Array(a, b).map(Colls.fromArray(_)))(sigma.collRType(sigma.ByteType)),
      ErgoType.collType(org.ergoplatform.appkit.scalaapi.scalaByteType))

  override protected def orderBox(w: W, guard: Contract, liq: Contract, contract: Contract, unguarded: Boolean): UTXO = {
    val named = namedGuard(w, guard, unguarded)
    val base = super.orderBox(w, guard, liq, contract, unguarded)
    base.setRegs(base.registers.take(4): _*)
      .withRegNum(8, policiesOf(fiMarket(w).yieldOrder.hashedValueBytes, if (named != null) named.hashedValueBytes else Array.emptyByteArray))
      .withRegNum(9, longsValue(anyPrice: _*))
  }

  override protected def orderInput(f: FiFill, ran: Contract): InputUTXO =
    super.orderInput(f, ran).withCtxVar(2.toByte, liqVar(fiMarket(f.w).yieldOrder))
}
