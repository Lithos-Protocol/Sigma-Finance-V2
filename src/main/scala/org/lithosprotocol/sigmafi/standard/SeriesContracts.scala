package org.lithosprotocol.sigmafi
package standard

import org.ergoplatform.appkit.{BlockchainContext, ConstantsBuilder}
import org.lithosprotocol.sigmafi.app.NodeJson
import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.lithosprotocol.sigmafi.mutations.Contract
import scorex.util.encode.Base16
import sigma.Colls

import java.nio.charset.StandardCharsets.UTF_8

/** One market's accrual series pool. The last six are expressions a box commits to by `hashedValueBytes`. */
case class SeriesMarket(mint: Contract, guard: Contract, slot: Contract, intent: Contract, lithosOrder: Contract,
                        fillPrimary: Contract, buySecondary: Contract, depositRedeem: Contract,
                        sweepSlots: Contract, refresh: Contract, refillErg: Contract) {

  /** The pool's R6 for a collateral policy expression: the policy, slot and intent it trusts. */
  def pins(policy: Contract): Array[Byte] = policy.hashedValueBytes ++ slot.hashedPropBytes ++ intent.hashedPropBytes

  def entries: Seq[(String, Contract)] = Seq("PoolMint" -> mint, "PoolGuard" -> guard, "BondSlot" -> slot,
    "PoolIntent" -> intent, "LithosOrder" -> lithosOrder, "FillPrimary" -> fillPrimary,
    "BuySecondary" -> buySecondary, "DepositRedeem" -> depositRedeem, "SweepSlots" -> sweepSlots, "Refresh" -> refresh, "RefillErg" -> refillErg)
}

/**
 * The accrual series pools (contracts/bonds/series), built on the ZC Standard bonds. Hashes run one way:
 * the guard pins the six operations, the slot, intent and protected order pin the guard, and the mint writes the
 * slot and intent into a new pool's state.
 */
case class SeriesContracts(markets: Map[Market, SeriesMarket]) {
  def market(m: Market): SeriesMarket = markets(m)
  def entries: Seq[SeriesContracts.Entry] = Market.all.flatMap(m =>
    market(m).entries.map { case (name, c) => SeriesContracts.Entry(name, m, c) })
}

object SeriesContracts {
  case class Entry(name: String, market: Market, contract: Contract) {
    def expression: Boolean = Expressions.contains(name)
    def label: String = s"Series $name $market"
  }

  val Expressions: Set[String] = Set("FillPrimary", "BuySecondary", "DepositRedeem", "SweepSlots", "Refresh", "RefillErg")

  /**
   * What a Lithos block is recognized by on mainnet, used only by a protected order in producer mode: the
   * collateral token, the emission config NFT and the emission gate's tree (Lithos Client, LFSMHelpers and
   * CollateralContract.mkEmissionGateContract).
   */
  object Lithos {
    val CollateralToken = "a8a790e784e93ac0e68649181ae3d251e84fb5c741624100e7e945ae1e82dc98"
    val ConfigNft = "34a44f069c15ff92038803c6c21194f2c9a194f3a610c40ee1ef2773bdfc5c35"
    val GateTree = "1b3903040004000e201ddb641b785e9ac9baf455f64932295e48cbbf4aadc9645f74065d58d09cdc47d1938cb2db6308b2a4730000730100017302"
    def gate: Contract = Contract(NodeJson.tree(GateTree))
  }

  /** The Lithos identities a protected order compiles in. Specs substitute scripts they can satisfy. */
  case class LithosIds(collateralToken: Array[Byte], configNft: Array[Byte], gateHash: Array[Byte])
  lazy val mainnetLithos: LithosIds = LithosIds(Base16.decode(Lithos.CollateralToken).get,
    Base16.decode(Lithos.ConfigNft).get, Lithos.gate.hashedPropBytes)

  private def build(ctx: BlockchainContext, name: String, bindings: (String, Any)*): Contract = {
    val constants = bindings.foldLeft(ConstantsBuilder.create()) { case (b, (k, v)) => b.item(k, v) }.build()
    Contract.fromErgoContract(ctx.compileContract(constants, ScriptGenerator.mkScript("bonds/series/ZC_Series_" + name)))
  }
  private def hash(tree: Contract) = Colls.fromArray(tree.hashedPropBytes)

  def compileLithosOrder(ctx: BlockchainContext, m: Market, guard: Contract, ids: LithosIds): Contract = {
    val zc = StandardContracts.compile(ctx)
    build(ctx, "LithosOrder", "CONST_REPAYMENT_TOKEN" -> Colls.fromArray(m.tokenBytes),
      "CONST_POOL_GUARD_HASH" -> hash(guard), "CONST_BOND_HASH" -> hash(zc.market(m).bond),
      "CONST_VAULT_HASH" -> hash(zc.vault), "CONST_CONFIG_NFT" -> Colls.fromArray(ids.configNft),
      "CONST_COLLAT_TOKEN" -> Colls.fromArray(ids.collateralToken), "CONST_GATE_HASH" -> Colls.fromArray(ids.gateHash))
  }

  private var cache: Option[SeriesContracts] = None

  /** Compiles the set from source, once per JVM. The client loads `SeriesPins` instead; a spec keeps the two equal. */
  def compile(ctx: BlockchainContext): SeriesContracts = synchronized {
    cache.getOrElse {
      val zc = StandardContracts.compile(ctx)
      val vault = "CONST_VAULT_HASH" -> hash(zc.vault)
      val refresh = build(ctx, "Refresh")
      val refill = build(ctx, "RefillErg")
      val result = SeriesContracts(Market.all.map { m =>
        val c = zc.market(m)
        val asset = "CONST_REPAYMENT_TOKEN" -> Colls.fromArray(m.tokenBytes)
        def purchase(name: String) = build(ctx, name, asset, "CONST_ORDER_HASH" -> hash(c.order),
          "CONST_PRICED_ORDER_HASH" -> hash(c.pricedOrder), "CONST_BOND_HASH" -> hash(c.bond))
        val primary = purchase("FillPrimary")
        val secondary = purchase("BuySecondary")
        val lp = build(ctx, "DepositRedeem", asset)
        val sweep = build(ctx, "SweepSlots", asset, vault)
        val ops = Array(primary, secondary, lp, sweep, refresh, refill).map(op => Colls.fromArray(op.hashedValueBytes))
        val guard = build(ctx, "PoolGuard", asset,
          "CONST_OP_HASHES" -> Colls.fromArray(ops)(sigma.collRType(sigma.ByteType)))
        val guardPin = "CONST_POOL_GUARD_HASH" -> hash(guard)
        val slot = build(ctx, "BondSlot", asset, guardPin, vault)
        val intent = build(ctx, "PoolIntent", asset, guardPin)
        val mint = build(ctx, "PoolMint", asset, guardPin, "CONST_SLOT_HASH" -> hash(slot), "CONST_INTENT_HASH" -> hash(intent))
        m -> SeriesMarket(mint, guard, slot, intent, compileLithosOrder(ctx, m, guard, mainnetLithos),
          primary, secondary, lp, sweep, refresh, refill)
      }.toMap)
      cache = Some(result)
      result
    }
  }

  def fromEntries(entries: Seq[Entry]): SeriesContracts = SeriesContracts(Market.all.map { m =>
    def of(name: String): Contract = entries.find(e => e.name == name && e.market == m).map(_.contract)
      .getOrElse(throw new IllegalStateException(s"the pinned series set has no $name $m"))
    m -> SeriesMarket(of("PoolMint"), of("PoolGuard"), of("BondSlot"), of("PoolIntent"), of("LithosOrder"),
      of("FillPrimary"), of("BuySecondary"), of("DepositRedeem"), of("SweepSlots"), of("Refresh"), of("RefillErg"))
  }.toMap)
}

/**
 * The pinned series trees, one line per script: `name`, market and the serialized tree in hex. Generated, never edited:
 * `Test / runMain org.lithosprotocol.sigmafi.specs.series.SeriesReference --write` rewrites it, and a spec
 * fails when it no longer matches the compiler.
 */
object SeriesPins {
  val Resource = "zc-series/contracts.tsv"

  def render(set: SeriesContracts): String =
    ("# ZC Series pinned ErgoTrees. Generated by SeriesReference --write; do not edit." +:
      "# name\tmarket\tergoTree" +:
      set.entries.map(e => s"${e.name}\t${e.market.name}\t${e.contract.ergoTreeHex}")).mkString("", "\n", "\n")

  def parse(text: String): SeriesContracts = SeriesContracts.fromEntries(
    text.replace("\r\n", "\n").split("\n").toSeq.filter(l => l.nonEmpty && !l.startsWith("#")).map { line =>
      line.split("\t") match {
        case Array(name, market, hex) => SeriesContracts.Entry(name,
          Market.named(market).getOrElse(throw new IllegalStateException(s"unknown market $market")), Contract(NodeJson.tree(hex)))
        case _ => throw new IllegalStateException(s"malformed pinned line: ${line.take(80)}")
      }
    })

  /** The set this client builds with, read from the classpath. */
  lazy val load: SeriesContracts = {
    val in = Option(getClass.getClassLoader.getResourceAsStream(Resource))
      .getOrElse(throw new IllegalStateException(s"missing classpath resource $Resource"))
    try parse(new String(in.readAllBytes(), UTF_8)) finally in.close()
  }
}
