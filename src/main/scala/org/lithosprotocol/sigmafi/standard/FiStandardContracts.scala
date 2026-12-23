package org.lithosprotocol.sigmafi
package standard

import org.lithosprotocol.sigmafi.app.NodeJson
import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.ergoplatform.appkit.{BlockchainContext, ConstantsBuilder}
import sigma.Colls
import org.lithosprotocol.sigmafi.mutations.Contract

import java.nio.charset.StandardCharsets.UTF_8

/**
 * The contracts and expressions compiled for one repayment asset. The covenant and the fill guard read the
 * asset from the bond's R7, so they carry no constant and are the same script in every market.
 */
case class FiMarketContracts(bond: Contract, order: Contract, pricedOrder: Contract, offer: Contract,
                             fractionalVault: Contract, fractionalMint: Contract,
                             covenant: Contract, fillGuard: Contract, policy: Contract,
                             accruedAsk: Contract, yieldOrder: Contract)

/**
 * The whole FI Standard set, beside the ZC Standard set (`StandardContracts`). The FI bond pins the ZC
 * bond vault's tree hash, so it is taken from the ZC set. Expressions that run through `executeFromVar`
 * are held as Contracts as well: their `valueBytes` go in a context variable, and `hashedValueBytes` is
 * what a box commits to.
 */
case class FiStandardContracts(couponVault: Contract, liquidation: Contract,
                               markets: Map[Market, FiMarketContracts]) {

  def market(m: Market): FiMarketContracts = markets(m)

  /** Every entry under its pinned name, in a fixed order: the shared ones, then each market's. */
  def entries: Seq[FiStandardContracts.Entry] = {
    import FiStandardContracts.Entry
    Seq(Entry("CouponVault", None, couponVault), Entry("Liquidation", None, liquidation)) ++
      Market.all.flatMap { m =>
        val c = market(m)
        Seq("Bond" -> c.bond, "Order" -> c.order, "PricedOrder" -> c.pricedOrder, "LendOffer" -> c.offer,
          "FractionalVault" -> c.fractionalVault, "FractionalMint" -> c.fractionalMint,
          "ERG_SigUSD_Covenant" -> c.covenant, "ERG_SigUSD_FillGuard" -> c.fillGuard,
          "ERG_SigUSD_CollateralPolicy" -> c.policy,
          "AccruedAsk_Pricing" -> c.accruedAsk, "YieldOrder_Pricing" -> c.yieldOrder)
          .map { case (name, contract) => Entry(name, Some(m), contract) }
      }
  }
}

object FiStandardContracts {

  /** One pinned script. `market` is None for the contracts every market shares. */
  case class Entry(name: String, market: Option[Market], contract: Contract) {
    def expression: Boolean = Expressions.contains(name)
    def label: String = market.fold(name)(m => s"$name $m")
  }

  /** Entries run through `executeFromVar`: a box commits to their expression bytes, not their tree. */
  val Expressions: Set[String] =
    Set("Liquidation", "ERG_SigUSD_Covenant", "ERG_SigUSD_FillGuard", "ERG_SigUSD_CollateralPolicy",
      "AccruedAsk_Pricing", "YieldOrder_Pricing")

  private var cache: Option[FiStandardContracts] = None

  /**
   * Compiles every FI contract from `contracts/bonds/fi/`, with each constant bound from the contracts it
   * names, and the ZC bond vault from `StandardContracts.compile`. Cached once per JVM: the sigma compiler
   * mutates shared AST nodes, so a script compiles only once. The client never calls this: it loads the
   * pinned trees (`FiStandardPins`), which a spec keeps equal to this output.
   */
  def compile(ctx: BlockchainContext): FiStandardContracts = synchronized {
    cache.getOrElse {
      def build(path: String, terms: (String, Any)*): Contract = {
        val constants = terms.foldLeft(ConstantsBuilder.create()) { case (b, (k, v)) => b.item(k, v) }.build()
        Contract.fromErgoContract(ctx.compileContract(constants, ScriptGenerator.mkScript(path)))
      }
      def hash(c: Contract) = Colls.fromArray(c.hashedPropBytes)
      def exprHash(c: Contract) = Colls.fromArray(c.hashedValueBytes)

      val zcVault = StandardContracts.compile(ctx).vault
      val couponVault = build("bonds/fi/core/FI_Standard_CouponVault", "CONST_VAULT_HASH" -> hash(zcVault))
      val liquidation = build("bonds/fi/liquidations/FI_Standard_Liquidation")
      val covenant = build("bonds/fi/policies/FI_Standard_ERG_SigUSD_Covenant")
      val fillGuard = build("bonds/fi/policies/FI_Standard_ERG_SigUSD_FillGuard")

      val markets = Market.all.map { m =>
        // The ERG market's token is the empty byte array: the contracts compare against `SELF.id.slice(0, 0)`.
        val asset = Colls.fromArray(m.tokenBytes)
        val bond = build("bonds/fi/core/FI_Standard_Bond",
          "CONST_VAULT_HASH" -> hash(zcVault), "CONST_REPAYMENT_TOKEN" -> asset,
          "CONST_COUPON_VAULT_HASH" -> hash(couponVault), "CONST_COVENANT_HASH" -> exprHash(covenant),
          "CONST_RECORD_BOUNTY" -> RecordBounty)
        // Before the priced order, which pins its expression bytes. It pins only the asset itself.
        val yieldOrder = build("bonds/fi/policies/FI_Standard_YieldOrder_Pricing", "CONST_REPAYMENT_TOKEN" -> asset)
        def orderAt(path: String, more: (String, Any)*) = build(path, Seq[(String, Any)](
          "CONST_BOND_HASH" -> hash(bond), "CONST_REPAYMENT_TOKEN" -> asset,
          "CONST_LIQUIDATION_HASH" -> exprHash(liquidation)) ++ more: _*)
        val order = orderAt("bonds/fi/P2P/FI_Standard_Order")
        val pricedOrder = orderAt("bonds/fi/P2P/FI_Standard_PricedOrder", "CONST_PRICING_HASH" -> exprHash(yieldOrder))
        val vault = build("bonds/fi/lender-scripts/FI_Standard_FractionalVault",
          "CONST_VAULT_HASH" -> hash(zcVault), "CONST_COUPON_VAULT_HASH" -> hash(couponVault),
          "CONST_BOND_HASH" -> hash(bond), "CONST_REPAYMENT_TOKEN" -> asset)
        val mint = build("bonds/fi/lender-scripts/FI_Standard_FractionalMint",
          "CONST_FRACTIONAL_VAULT_HASH" -> hash(vault))
        m -> FiMarketContracts(
          bond = bond,
          order = order,
          pricedOrder = pricedOrder,
          offer = build("bonds/fi/P2P/FI_Standard_LendOffer",
            "CONST_REPAYMENT_TOKEN" -> asset, "CONST_ORDER_HASH" -> hash(order),
            "CONST_PRICED_ORDER_HASH" -> hash(pricedOrder), "CONST_BOND_HASH" -> hash(bond),
            "CONST_MINT_HASH" -> hash(mint)),
          fractionalVault = vault,
          fractionalMint = mint,
          covenant = covenant,
          fillGuard = fillGuard,
          policy = build("bonds/fi/policies/FI_Standard_ERG_SigUSD_CollateralPolicy",
            "CONST_REPAYMENT_TOKEN" -> asset, "CONST_LIQUIDATION_HASH" -> exprHash(liquidation)),
          accruedAsk = build("bonds/fi/policies/FI_Standard_AccruedAsk_Pricing",
            "CONST_REPAYMENT_TOKEN" -> asset, "CONST_BOND_HASH" -> hash(bond),
            "CONST_COUPON_VAULT_HASH" -> hash(couponVault)),
          yieldOrder = yieldOrder)
      }.toMap

      val set = FiStandardContracts(couponVault, liquidation, markets)
      cache = Some(set)
      set
    }
  }

  /** CONST_RECORD_BOUNTY of the standard markets: 0.5 ERG. */
  val RecordBounty: Long = 500000000L

  /** Reassembles a set from its entries, as `entries` lists them. */
  def fromEntries(entries: Seq[Entry]): FiStandardContracts = {
    def get(name: String, market: Option[Market]): Contract =
      entries.find(e => e.name == name && e.market == market).map(_.contract)
        .getOrElse(throw new IllegalStateException(s"the pinned set has no ${market.fold(name)(m => s"$name $m")}"))
    FiStandardContracts(get("CouponVault", None), get("Liquidation", None),
      Market.all.map { m =>
        def of(name: String) = get(name, Some(m))
        m -> FiMarketContracts(of("Bond"), of("Order"), of("PricedOrder"), of("LendOffer"), of("FractionalVault"),
          of("FractionalMint"), of("ERG_SigUSD_Covenant"), of("ERG_SigUSD_FillGuard"),
          of("ERG_SigUSD_CollateralPolicy"), of("AccruedAsk_Pricing"), of("YieldOrder_Pricing"))
      }.toMap)
  }
}

/**
 * The pinned FI ErgoTrees, one line per script: `name`, market (`-` when shared), and the serialized tree
 * in hex. Generated, never edited: `FiStandardReferenceSpec` fails when it no longer matches the compiler,
 * and `Test / runMain org.lithosprotocol.sigmafi.specs.bonds.FiStandardReference --write` rewrites it.
 */
object FiStandardPins {
  val Resource = "fi-standard/contracts.tsv"
  val SourcePath: String = "src/main/resources/" + Resource

  def render(set: FiStandardContracts): String =
    ("# FI Standard pinned ErgoTrees. Generated by FiStandardReference --write; do not edit." +:
      "# name\tmarket\tergoTree" +:
      set.entries.map(e => s"${e.name}\t${e.market.fold("-")(_.name)}\t${e.contract.ergoTreeHex}"))
      .mkString("", "\n", "\n")

  def parse(text: String): FiStandardContracts =
    FiStandardContracts.fromEntries(
      text.replace("\r\n", "\n").split("\n").toSeq
        .filter(l => l.nonEmpty && !l.startsWith("#"))
        .map { line =>
          line.split("\t") match {
            case Array(name, market, hex) =>
              val m = if (market == "-") None
                else Some(Market.named(market).getOrElse(throw new IllegalStateException(s"unknown market $market")))
              FiStandardContracts.Entry(name, m, Contract(NodeJson.tree(hex)))
            case _ => throw new IllegalStateException(s"malformed pinned line: ${line.take(80)}")
          }
        })

  private def readResource(resource: String): String = {
    val in = Option(getClass.getClassLoader.getResourceAsStream(resource))
      .getOrElse(throw new IllegalStateException(s"missing classpath resource $resource"))
    try new String(in.readAllBytes(), UTF_8) finally in.close()
  }

  /** The set this client builds with, read from the classpath. */
  lazy val load: FiStandardContracts = parse(readResource(Resource))
}
