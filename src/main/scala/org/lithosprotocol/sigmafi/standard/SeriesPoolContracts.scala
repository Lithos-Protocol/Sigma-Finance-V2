package org.lithosprotocol.sigmafi
package standard

import org.ergoplatform.appkit.{BlockchainContext, ConstantsBuilder}
import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.lithosprotocol.sigmafi.mutations.Contract
import sigma.Colls

/** Experimental contracts are deliberately separate from the deployed-client registry.
 *  Hash order is part of the protocol. The guard pins expressions, the slot and intent pin
 *  the guard, then the mint binds all three tree hashes into the initial state.
 */
case class SeriesPoolContracts(mint: Contract, guard: Contract, slot: Contract, intent: Contract,
                               primary: Contract, secondary: Contract, depositRedeem: Contract,
                               sweep: Contract, refresh: Contract) {
  def trees: Seq[(String, Contract)] = Seq("SeriesPoolMint" -> mint, "SeriesPoolGuard" -> guard,
    "PoolBondSlot" -> slot, "PoolIntent" -> intent)
  def operations: Seq[(String, Contract)] = Seq("Pool_FillPrimary" -> primary, "Pool_BuySecondary" -> secondary,
    "Pool_DepositRedeem" -> depositRedeem, "Pool_SweepSlots" -> sweep, "Pool_Refresh" -> refresh)
  def pins(policy: Contract): Array[Byte] =
    policy.hashedValueBytes ++ slot.hashedPropBytes ++ intent.hashedPropBytes
}

object SeriesPoolContracts extends SeriesPoolCompiler("", "EXP_")
object ContinuousSeriesPoolContracts extends SeriesPoolCompiler("continuous/", "EXP_Continuous")

/** The two products share purchase, settlement and refresh logic. They have separate
 *  compilers and caches. Binding the guard gives even the shared slot and intent
 *  sources different tree hashes, so the two products cannot authorize one another.
 */
sealed abstract class SeriesPoolCompiler(directory: String, prefix: String) {
  private var cache: Option[Map[Market, SeriesPoolContracts]] = None

  def scriptName(name: String): String =
    if (!name.startsWith("Pool_") || name == "Pool_DepositRedeem") prefix + name
    else "EXP_" + name

  def compile(ctx: BlockchainContext): Map[Market, SeriesPoolContracts] = synchronized {
    cache.getOrElse {
      val zc = StandardContracts.compile(ctx)
      def build(name: String, bindings: (String, Any)*): Contract = {
        val constants = bindings.foldLeft(ConstantsBuilder.create()) { case (b, (k, v)) => b.item(k, v) }.build()
        val source = name match {
          case "SeriesPoolMint" | "SeriesPoolGuard" | "Pool_DepositRedeem" => directory + scriptName(name)
          case _ => "EXP_" + name
        }
        Contract.fromErgoContract(ctx.compileContract(constants, ScriptGenerator.mkScript("bonds/pools/" + source)))
      }
      def hash(tree: Contract) = Colls.fromArray(tree.hashedPropBytes)
      val vault = "CONST_VAULT_HASH" -> hash(zc.vault)
      val refresh = build("Pool_Refresh")
      val result = Market.withOracle.map { market =>
        val c = zc.market(market)
        val asset = "CONST_REPAYMENT_TOKEN" -> Colls.fromArray(market.tokenBytes)
        def purchase(name: String) = build(name, asset, "CONST_ORDER_HASH" -> hash(c.order),
          "CONST_PRICED_ORDER_HASH" -> hash(c.pricedOrder), "CONST_BOND_HASH" -> hash(c.bond))
        val primary = purchase("Pool_FillPrimary")
        val secondary = purchase("Pool_BuySecondary")
        val lp = build("Pool_DepositRedeem", asset)
        val sweep = build("Pool_SweepSlots", asset, vault)
        val ops = Array(primary, secondary, lp, sweep, refresh).map(op => Colls.fromArray(op.hashedValueBytes))
        val guard = build("SeriesPoolGuard", asset, "CONST_OP_HASHES" -> Colls.fromArray(ops)(sigma.collRType(sigma.ByteType)))
        val guardPin = "CONST_POOL_GUARD_HASH" -> hash(guard)
        val slot = build("PoolBondSlot", asset, guardPin, vault)
        val intent = build("PoolIntent", asset, guardPin)
        val mint = build("SeriesPoolMint", asset, guardPin, "CONST_SLOT_HASH" -> hash(slot),
          "CONST_INTENT_HASH" -> hash(intent))
        market -> SeriesPoolContracts(mint, guard, slot, intent, primary, secondary, lp, sweep, refresh)
      }.toMap
      cache = Some(result)
      result
    }
  }
}
