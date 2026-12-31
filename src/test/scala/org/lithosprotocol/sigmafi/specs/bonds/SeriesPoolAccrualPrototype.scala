package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit.{BlockchainContext, ConstantsBuilder}
import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.lithosprotocol.sigmafi.mutations.Contract
import org.lithosprotocol.sigmafi.standard.{Market, StandardContracts}
import sigma.Colls

import scala.io.Source

/** Test-only contracts for comparing entry prices. Nothing here is pinned or deployable.
 *  Shared scripts are derived from the committed sources by exact replacement, so a change
 *  upstream fails loudly instead of leaving a stale copy. Not covered: mint, secondary
 *  purchases and intents.
 */
case class AccrualPrototype(guard: Contract, slot: Contract, primary: Contract, lp: Contract, sweep: Contract) {
  def pins(policy: Contract): Array[Byte] =
    policy.hashedValueBytes ++ slot.hashedPropBytes ++ Array.fill[Byte](32)(1)
}

object AccrualPrototype {
  private var cache: Option[Map[(Market, Boolean), AccrualPrototype]] = None

  private def local(name: String): String = {
    val src = Source.fromFile("src/test/resources/series-pools/accrual/" + name)
    try src.mkString finally src.close()
  }
  private def shared(name: String): String =
    ScriptGenerator.mkScript("bonds/pools/" + name).replace("\r\n", "\n")
  private def edit(source: String, changes: (String, String)*): String = changes.foldLeft(source) {
    case (s, (from, to)) =>
      require(s.split(java.util.regex.Pattern.quote(from), -1).length == 2, s"expected exactly one: $from")
      s.replace(from, to)
  }

  private def primarySource: String = {
    val s = shared("EXP_Pool_FillPrimary")
    val cut = s.indexOf("    // Exact post-purchase utilization")
    require(cut > 0)
    edit(s.take(cut),
      "terms(18), terms(19), terms(20), 0L)" -> "terms(18), terms(19), terms(20), 0L, slope, fee)",
      "    val funding = " -> ("    val slope = ((face - price).toBigInt * 1000000L.toBigInt / blocks.toBigInt).toLong\n" +
        "    val funding = "),
      "Coll(state(0) + 1L, state(1) + face, principal)" ->
        "Coll(state(0) + 1L, state(1) + face, principal, state(3) + slope, state(4) + fee)") +
      local("average-yield.txt").replace("\r\n", "\n")
  }
  private def sweepSource: String = edit(shared("EXP_Pool_SweepSlots"),
    "        val n = slots.size.toLong\n" -> ("        val n = slots.size.toLong\n" +
      "        val slope = slots.fold(0L, { (a: Long, s: Box) => a + s.R8[Coll[Long]].get(10) })\n" +
      "        val reserves = slots.fold(0L, { (a: Long, s: Box) => a + s.R8[Coll[Long]].get(11) })\n"),
    "Coll(state(0) - n, state(1) - face, state(2) - principal)" ->
      "Coll(state(0) - n, state(1) - face, state(2) - principal, state(3) - slope, state(4) - reserves)")
  private def slotSource: String = edit(shared("EXP_PoolBondSlot"),
    "marker._2 == 1L && terms.size == 10" -> "marker._2 == 1L && terms.size == 12",
    "nextTerms.size == 10 && nextTerms.slice(0, 9) == terms.slice(0, 9)" ->
      "nextTerms.size == 12 && nextTerms.slice(0, 9) == terms.slice(0, 9) && nextTerms.slice(10, 12) == terms.slice(10, 12)")
  private def guardSource: String = edit(shared("continuous/EXP_ContinuousSeriesPoolGuard"),
    "state.size == 3" -> "state.size == 5 && state(3) >= 0L && state(4) >= 0L",
    "state(1) == 0L && state(2) == 0L" -> "state(1) == 0L && state(2) == 0L && state(3) == 0L && state(4) == 0L")

  def compile(ctx: BlockchainContext): Map[(Market, Boolean), AccrualPrototype] = synchronized {
    cache.getOrElse {
      val zc = StandardContracts.compile(ctx)
      def build(source: String, bindings: (String, Any)*): Contract = Contract.fromErgoContract(ctx.compileContract(
        bindings.foldLeft(ConstantsBuilder.create()) { case (b, (k, v)) => b.item(k, v) }.build(), source))
      def hash(c: Contract) = Colls.fromArray(c.hashedPropBytes)
      val vault = "CONST_VAULT_HASH" -> hash(zc.vault)
      val refresh = build(shared("EXP_Pool_Refresh"))
      val result = (for (market <- Market.withOracle; accrual <- Seq(false, true)) yield {
        val c = zc.market(market)
        val asset = "CONST_REPAYMENT_TOKEN" -> Colls.fromArray(market.tokenBytes)
        val primary = build(primarySource, asset, "CONST_ORDER_HASH" -> hash(c.order),
          "CONST_PRICED_ORDER_HASH" -> hash(c.pricedOrder), "CONST_BOND_HASH" -> hash(c.bond))
        val lp = build(local("DepositRedeem.ergo"), asset, "CONST_ACCRUAL" -> accrual)
        val sweep = build(sweepSource, asset, vault)
        // The zero hash disables secondary purchases.
        val ops = Array(primary.hashedValueBytes, Array.fill[Byte](32)(0), lp.hashedValueBytes,
          sweep.hashedValueBytes, refresh.hashedValueBytes).map(b => Colls.fromArray(b))
        val guard = build(guardSource, asset,
          "CONST_OP_HASHES" -> Colls.fromArray(ops)(sigma.collRType(sigma.ByteType)))
        val slot = build(slotSource, asset, "CONST_POOL_GUARD_HASH" -> hash(guard), vault)
        (market, accrual) -> AccrualPrototype(guard, slot, primary, lp, sweep)
      }).toMap
      cache = Some(result)
      result
    }
  }
}

/** The deposit order with a chained portfolio check. Lithos identities are test values. */
object LithosOrderPrototype {
  val configNft: Array[Byte] = Array.fill[Byte](32)(0x51)
  val collateralToken: Array[Byte] = Array.fill[Byte](32)(0x52)
  private var cache: Option[Map[Market, Contract]] = None

  def gate(ctx: BlockchainContext): Contract = script(ctx, "{ sigmaProp(HEIGHT > 5) }")
  def holding(ctx: BlockchainContext): Contract = script(ctx, "{ sigmaProp(HEIGHT > 6) }")
  private def script(ctx: BlockchainContext, body: String): Contract =
    Contract.fromErgoContract(ctx.compileContract(ConstantsBuilder.empty(), body))

  def compile(ctx: BlockchainContext): Map[Market, Contract] = synchronized {
    cache.getOrElse {
      val zc = StandardContracts.compile(ctx)
      val pools = AccrualPrototype.compile(ctx)
      val src = Source.fromFile("src/test/resources/series-pools/accrual/LithosOrder.ergo")
      val source = try src.mkString finally src.close()
      val result = Market.withOracle.map { market =>
        val constants = ConstantsBuilder.create()
          .item("CONST_REPAYMENT_TOKEN", Colls.fromArray(market.tokenBytes))
          .item("CONST_POOL_GUARD_HASH", Colls.fromArray(pools((market, true)).guard.hashedPropBytes))
          .item("CONST_BOND_HASH", Colls.fromArray(zc.market(market).bond.hashedPropBytes))
          .item("CONST_VAULT_HASH", Colls.fromArray(zc.vault.hashedPropBytes))
          .item("CONST_CONFIG_NFT", Colls.fromArray(configNft))
          .item("CONST_COLLAT_TOKEN", Colls.fromArray(collateralToken))
          .item("CONST_GATE_HASH", Colls.fromArray(gate(ctx).hashedPropBytes)).build()
        market -> Contract.fromErgoContract(ctx.compileContract(constants, source))
      }.toMap
      cache = Some(result)
      result
    }
  }
}
