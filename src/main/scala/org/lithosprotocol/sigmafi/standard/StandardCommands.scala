package org.lithosprotocol.sigmafi
package standard

import org.lithosprotocol.sigmafi.app.SigmaFiCli._
import org.lithosprotocol.sigmafi.app._
import scorex.util.encode.Base16

import scala.util.Try

/** The CLI's default commands: the ZC Standard contracts, built from the pinned trees. */
object StandardCommands {

  /** An order expires this many blocks after it is created unless --expires-in says otherwise: a week. */
  val DefaultExpiry = 5040L
  val DefaultExpiryFee = "0.005"
  val DefaultOracleAge = 60L

  /** `run` executes a follow-up command line in the same session (used by `batch --run`). */
  def dispatch(app: StandardApp, node: NodeApi, a: Args, hasApiKey: Boolean,
               run: String => Boolean = _ => false): Unit = a.command.get match {
    case c if ExchangeCommands.Commands.contains(c) => ExchangeCommands.dispatch(app, a, run)
    case c if SeriesCommands.Commands.contains(c) => SeriesCommands.dispatch(app, a)

    case "info" => info(app, node, hasApiKey)
    case "orders" => listOrders(app, node, a.flag("mine"))
    case "bonds" => listBonds(app, node, a.flag("mine"), a.flag("liquidatable"))
    case "claims" => listClaims(app, node)
    case "sales" => listSales(app, node, a.flag("mine"))

    case "create-order" => app.submit(app.createOrder(loan(a, app)))
    case "cancel-order" => app.submit(app.cancelOrder(one(a, "order box id")))
    case "refund-order" => app.submit(app.refundOrder(one(a, "order box id")))
    case "repay" => app.submit(app.repay(one(a, "bond box id"), a.flag("from-collateral")))
    case "recollateralize" =>
      app.submit(app.recollateralize(one(a, "bond box id"), a.opt("add-erg").map(parseErg).getOrElse(0L),
        a.opts("add-token").map(parseToken)))
    case "extinguish" => app.submit(app.extinguish(one(a, "bond box id")))

    case "fill-order" =>
      app.submit(app.fillOrder(one(a, "order box id"), reserve(a, "fee-reserve"), a.flag("allow-liquidatable"),
        a.opt("maturity").map(parseLong(_, "--maturity"))))
    case "claim" => app.submit(app.claim(one(a, "bond asset id")))

    case "liquidate" => app.submit(app.liquidate(a.positional))

    case other => throw CliError(s"unknown command $other; run help for the list")
  }

  // ═══ ARGUMENTS ════════════════════════════════════════════════════════════

  private def loan(a: Args, app: StandardApp): StdLoan = {
    if (a.opt("principal-token").isDefined)
      throw CliError("a ZC Standard loan is lent in its market's asset: use --market <name> --principal <amount>")
    val market = a.opt("market").map(n => Market.named(n).getOrElse(
      throw CliError(s"unknown market $n; known: ${Market.all.mkString(", ")}"))).getOrElse(Market.Erg)
    if (!market.hasOracle) {
      if (a.opt("liquidation").exists(_.toLowerCase != "maturity") ||
        Seq("ratio", "oracle-age", "fill-ratio").exists(a.opt(_).isDefined) || a.flag("no-fill-guard") || a.flag("allow-liquidatable"))
        throw CliError(s"no oracle prices $market, so a loan in it can only be liquidated from maturity: --liquidation oracle, " +
          "--ratio, --oracle-age, --fill-ratio, --no-fill-guard and --allow-liquidatable do not apply")
      if (Seq("yield", "curve", "window", "end-yield", "end-height", "end-in").exists(a.opt(_).isDefined))
        throw CliError(s"a loan in $market has a fixed principal and repayment: give --maturity, --term or --duration, and no " +
          "--yield, --curve, --window or --end-*")
    }
    // zcs1: a fixed maturity snaps to the 21,600-block grid unless --exact-maturity keeps it.
    val asked = SigmaFiCli.schedule(a, app.height)
    val schedule = asked match {
      case FixedMaturity(h) if !a.flag("exact-maturity") => FixedMaturity(StandardProtocol.snapMaturity(h, app.height.toLong))
      case other =>
        if (a.flag("exact-maturity") && !other.isInstanceOf[FixedMaturity])
          throw CliError("--exact-maturity needs --maturity or --term")
        other
    }
    val rule = a.opt("liquidation").getOrElse("maturity").toLowerCase match {
      case "maturity" =>
        if (a.opt("ratio").isDefined || a.opt("oracle-age").isDefined)
          throw CliError("--ratio and --oracle-age need --liquidation oracle")
        MaturityChoice
      case "oracle" =>
        val ratio = a.opt("ratio").map(percentToBps(_, "ratio")).getOrElse(throw CliError("--liquidation oracle needs --ratio <percent>"))
        OracleChoice(ratio, a.opt("oracle-age").map(parseLong(_, "--oracle-age")).getOrElse(DefaultOracleAge))
      case other => throw CliError(s"unknown liquidation $other; use maturity or oracle")
    }
    // An oracle order carries the standard fill guard unless --no-fill-guard: by default at its own ratio, so no
    // fill can start a bond already liquidatable; --fill-ratio asks for more room.
    val fillRatio = rule match {
      case OracleChoice(ratio, _) =>
        if (a.flag("no-fill-guard")) {
          if (a.opt("fill-ratio").isDefined) throw CliError("--fill-ratio and --no-fill-guard contradict each other")
          None
        } else Some(a.opt("fill-ratio").map(percentToBps(_, "fill-ratio")).getOrElse(ratio))
      case MaturityChoice =>
        if (a.opt("fill-ratio").isDefined || a.flag("no-fill-guard"))
          throw CliError("--fill-ratio and --no-fill-guard need --liquidation oracle")
        None
    }
    // zcs1: by default a fixed-maturity order expires within half its term, so a fill leaves at least half.
    val expiry = a.opt("expires-in").map(n => app.height.toLong + parseLong(n, "--expires-in")).getOrElse(
      StandardProtocol.defaultOrderExpiry(app.height.toLong, schedule match {
        case FixedMaturity(h) => Some(h)
        case OnClose(_) | MaturityWindow(_, _) => None
      }, DefaultExpiry))
    // A window order is priced by a curve: --yield is the most it pays, --curve the points under it. If only the
    // curve is given, its highest point is the cap.
    val windowPrice = schedule match {
      case MaturityWindow(_, _) =>
        if (Seq("end-yield", "end-height", "end-in").exists(a.opt(_).isDefined))
          throw CliError("a window order's yield does not move with time: give --yield and --curve, not --end-*")
        val points = ExchangeCommands.curve(a)
        val cap = a.opt("yield").map(ExchangeCommands.nonNegativeBps(_)).orElse(points.map(_._1).reduceOption(_ max _))
          .getOrElse(throw CliError("a window order needs --yield <the most you pay>, --curve <points>, or both"))
        Some(CurveOrderPrice(cap, points))
      case _ =>
        if (a.opt("curve").isDefined) throw CliError("--curve on an order needs --window <minimum>:<maximum>")
        None
    }
    StdLoan(market,
      principal = Units.parse(a.need("principal"), market, "--principal"),
      repayment = Units.parse(a.need("repayment"), market, "--repayment"),
      collateralErg = parseErg(a.need("collateral-erg")),
      collateralTokens = a.opts("collateral-token").map(parseToken),
      schedule = schedule, rule = rule, expiry = expiry,
      expiryFee = parseErg(a.opt("expiry-fee").getOrElse(DefaultExpiryFee)),
      requestedMaturity = asked match {
        case FixedMaturity(h) => Some(h)
        case OnClose(_) | MaturityWindow(_, _) => None
      },
      allowLiquidatable = a.flag("allow-liquidatable"),
      fillRatio = fillRatio,
      auctionOpening = a.opt("auction-opening").map(percentToBps(_, "auction-opening")),
      price = windowPrice.orElse {
        val (endBps, endHeight) = ExchangeCommands.yieldEnd(app, a)
        a.opt("yield").map(s => YieldOrderPrice(ExchangeCommands.nonNegativeBps(s), endBps, endHeight))
      })
  }

  /** "150" or "150.5" percent as basis points, for the option `key`. */
  private def percentToBps(s: String, key: String): Long = {
    val bps = Try(BigDecimal(s) * 100).getOrElse(throw CliError(s"--$key: $s is not a percentage"))
    if (!bps.isWhole || bps <= 0) throw CliError(s"--$key: $s must be positive, with at most 2 decimals")
    Try(bps.toLongExact).getOrElse(throw CliError(s"--$key: $s is too large"))
  }

  // ═══ LISTINGS ═════════════════════════════════════════════════════════════

  private def info(app: StandardApp, node: NodeApi, hasApiKey: Boolean): Unit = {
    val c = app.protocol.contracts
    val network = app.networkType
    println(s"ZC Standard, from pinned trees. Network: $network; height ${app.height}")
    indexStatus(node).foreach(println)
    def show(name: String, contract: org.lithosprotocol.sigmafi.mutations.Contract): Unit = {
      println(f"$name%-22s ${contract.address(network)}")
      println(s"  hash: ${contract.hashedPropBytesHex}")
    }
    show("BondVault", c.vault)
    Market.all.foreach { m =>
      show(s"Bond ($m)", c.loan(m).bond)
      show(s"Order ($m)", c.loan(m).order)
      if (m.hasOracle) show(s"PricedOrder ($m)", c.market(m).pricedOrder)
    }
    println(s"Bond template hash:  ${Base16.encode(app.protocol.bondTemplateHash)}")
    println(s"Order template hash: ${Base16.encode(app.protocol.orderTemplateHash)}")
    println(s"PricedOrder template hash: ${Base16.encode(app.protocol.pricedOrderTemplateHash)}")
    app.protocol.rules.foreach(r => println(s"Liquidation ${r.name}: ${Base16.encode(r.expression.hashedValueBytes)}"))
    println("Every pinned tree, with addresses: docs/ZC_STANDARD_REFERENCE.md")
    Market.withOracle.foreach { m =>
      show(s"Series pool ($m)", app.series.market(m).guard)
      show(s"Series mint ($m)", app.series.market(m).mint)
    }
    println(s"Series pool template hash: ${app.series.poolTemplate}; every series tree: docs/ZC_SERIES_POOLS_REFERENCE.md")
    if (hasApiKey) println(s"Wallet address: ${app.myAddress}")
  }

  private def listOrders(app: StandardApp, node: NodeApi, mine: Boolean): Unit = {
    indexStatus(node).foreach(System.err.println)
    val orders = app.orders().filter(o => !mine || app.isWalletHash(o.borrowerHash))
    if (orders.isEmpty) println("No open orders.")
    orders.foreach { o =>
      val m = o.market
      println(s"Order ${o.box.id}  ($m, ${if (o.window) "maturity window" else if (o.onClose) "on-close" else "fixed maturity"})")
      println(s"  borrow:      ${Units.amount(o.principal, m)}; repay ${Units.amount(o.repayment, m)}")
      if (o.priced) {
        val quote = Try(app.orderPrincipal(o, app.height.toLong + 3L, app.height.toLong))
          .map(p => Units.amount(p, m)).getOrElse("unavailable (unknown or invalid policy, or maturity too near)")
        val known = Try(app.protocol.orderPricingOf(o)).isSuccess
        val label = app.protocol.orderBorrowCurve(o).filter(_ => known).map(c => s"curve: at most ${c.describe}")
          .orElse(app.protocol.orderYieldLine(o).filter(_ => known).map { l =>
            s"${Units.percent(l.bpsAt(app.height.toLong))} simple yield now" +
              (if (l.fixed) "" else s", moving to ${Units.percent(l.endBps)} at height ${l.end}")
          }).getOrElse("UNKNOWN pricing")
        println(s"  PricedOrder: $label; the principal above is its floor; fill principal now: $quote" +
          (if (o.window) " (at zcs1's default maturity)" else ""))
      }
      println("  maturity:    " + (app.protocol.orderWindow(o) match {
        case Some((lo, hi)) => s"the lender's choice, $lo to $hi blocks after the fill" +
          Try(app.defaultWindowMaturity(o, app.height.toLong)).toOption.fold("")(d => s" (zcs1 default now: height $d)")
        case None if o.onClose => s"${o.terms(3)} blocks after the fill"
        case None => s"height ${o.terms(3)} (${o.terms(3) - app.height} blocks from now)"
      }))
      println(s"  collateral:  ${Fmt.contents(o.collateralErg, o.collateral)}")
      println(s"  liquidation: ${app.protocol.ruleOf(o.liqHash).fold(app.protocol.ruleName(o.liqHash))(app.describeRule(_, o.payload, m))}")
      o.guardHash.foreach { h =>
        println("  fill guard:  " + (if (!app.protocol.isFillGuard(h, m)) "UNKNOWN: this client cannot fill it"
          else o.fillRatio.fold("MALFORMED: no fill can pass it")(f => s"fills only at ${Units.percent(f)} cover or more")))
      }
      println(s"  expiry:      height ${o.expiry}; fee ${Fmt.erg(o.expiryFee)}" +
        (if (app.height.toLong >= o.expiry) " (EXPIRED: anyone may refund-order it for the fee)" else ""))
      if (app.isOwnHash(o.borrowerHash)) println("  (your order)")
    }
  }

  private def listBonds(app: StandardApp, node: NodeApi, mine: Boolean, liquidatable: Boolean): Unit = {
    indexStatus(node).foreach(System.err.println)
    val oracle = Try(app.oracle()).toOption.flatten
    // Paths open from a height count at the signing height; ones open before it, at the next block.
    val now = app.height.toLong
    val next = now + 1L
    def oracleBelow(b: StdBond): Boolean = (app.protocol.ruleOf(b.liqHash), oracle) match {
      case (Some(OracleRatio(_)), Some(o)) if b.payload.size >= 2 =>
        next - o.created <= b.payload(1) && app.protocol.belowOwnRatio(b, o.price)
      case _ => false
    }
    def canLiquidate(b: StdBond): Boolean = app.protocol.ruleOf(b.liqHash).isDefined && (now >= b.maturity || oracleBelow(b))
    val bonds = app.bonds()
      .filter(b => !liquidatable || canLiquidate(b))
      .filter(b => !mine || app.isWalletHash(b.borrowerHash) || app.walletHolds(b.asset))
    if (bonds.isEmpty) println("No bonds.")
    bonds.foreach { b =>
      val m = b.market
      println(s"Bond ${b.box.id}  bond asset ${b.asset}  ($m)")
      println(s"  repay:       ${Units.amount(b.repayment, m)} " +
        (if (now >= b.maturity) s"(matured at ${b.maturity}: ${maturedText(app, b, now)} with `liquidate ${b.box.id}`)"
        else s"before height ${b.maturity} (${b.maturity - app.height} blocks left)"))
      println(s"  principal:   ${Units.amount(b.principal, m)}; started at height ${b.start}")
      println(s"  collateral:  ${Fmt.contents(b.collateralErg, b.collateral)}; lender fee reserve ${Fmt.erg(b.feeReserve)}")
      val rule = app.protocol.ruleOf(b.liqHash)
      println(s"  liquidation: ${rule.fold(app.protocol.ruleName(b.liqHash))(app.describeRule(_, b.payload, m))}")
      (rule, oracle) match {
        case (Some(OracleRatio(_)), Some(o)) if m.hasOracle =>
          println(s"  ratio now:   ${app.protocol.ratioBps(b, o.price).fold("?")(Units.percent)} at the oracle price from " +
            s"height ${o.created}" + (if (oracleBelow(b)) " (BELOW its ratio: liquidatable)" else ""))
        case _ =>
      }
      if (next < b.maturity)
        println("  recollateralize: " + (if (now >= b.recollateralizableFrom) "open now"
          else s"from height ${b.recollateralizableFrom}"))
      if (!app.originVerified(b)) println("  WARNING: its asset was not minted by a standard order: this box proves nothing")
      else ExchangeCommands.metadataLine(app.bondMetadataIssues(b.asset))
      if (b.collateral.size > StandardProtocol.MaxCollateralTokens)
        println(s"  WARNING: carries ${b.collateral.size} distinct collateral tokens (over the ${StandardProtocol.MaxCollateralTokens}-token " +
          "cap for Dutch/Selective share vaults to pull under Ergo's 4,096-byte box limit)")
      if (app.isOwnHash(b.borrowerHash)) {
        println("  (you are its borrower)")
        borrowerWarnings(app, b, now, oracle).foreach(w => println(s"  $w"))
      }
      if (app.walletAvailable && app.walletHolds(b.asset)) println("  (you hold its bond asset)")
    }
  }

  /** What anyone may do with a matured bond. */
  private def maturedText(app: StandardApp, b: StdBond, now: Long): String = app.protocol.liquidationOf(b, now, None) match {
    case Right(s: StartSale) => s"anyone may put its collateral on sale from ${Units.percent(s.start)} of the repayment"
    case Right(_: SettleNow) => "anyone may settle it"
    case Left(why) => why
  }

  /** Blocks before maturity at which a borrower is reminded, about three days, and how near its ratio a loan is called close. */
  private val DueSoon = 2160L
  private val CloseBps = 1000L

  /** What a borrower should do about their loan now: there is no grace period, and a loan under its ratio can be sold at once. */
  private def borrowerWarnings(app: StandardApp, b: StdBond, now: Long, oracle: Option[OracleState]): Seq[String] = {
    val left = b.maturity - now
    val ratio = for { own <- app.protocol.ownRatio(b); o <- oracle; at <- app.protocol.ratioBps(b, o.price) } yield (own, at)
    (if (left <= 0L) Seq("WARNING: your loan is past due and your collateral can go on sale at any moment")
    else if (left <= DueSoon) Seq(s"WARNING: your loan is due at height ${b.maturity}, in about ${math.max(1L, left / 30L)} hour(s). Repay early: a slow block can make you late")
    else Seq.empty) ++
      ratio.toSeq.collect { case (own, at) if left > 0L && at < own + CloseBps =>
        s"WARNING: your collateral is close to ${Units.percent(own)}. Add more (`recollateralize`) or repay" }
  }

  private def listClaims(app: StandardApp, node: NodeApi): Unit = {
    indexStatus(node).foreach(System.err.println)
    val claimable = app.settlements().filter(s => app.walletHolds(s.asset))
    if (claimable.isEmpty) println("Nothing to claim.")
    claimable.foreach { s =>
      println(s"Bond asset ${s.asset}: ${Fmt.contents(s.box.value, s.proceeds)} (${if (s.liquidated) "liquidated" else "repaid"}). " +
        (if (!s.collectable(app.height.toLong)) app.waiting(s)
        else s.sale.fold("")(x => s"Not all of it is sold: ${app.raisedText(x)}. Collect it as it is, or leave it on sale. ") + s"Claim with: claim ${s.asset}"))
    }
  }

  /** Everything a default left for sale: loans' own sales, then Dutch vaults' and series' auctions. */
  private def listSales(app: StandardApp, node: NodeApi, mine: Boolean): Unit = {
    indexStatus(node).foreach(System.err.println)
    val now = app.height.toLong
    def cost(n: BigInt, m: Market) = if (n.isValidLong) Units.amount(n.toLong, m) else n.toString
    val loans = app.loanSales().filter { case (v, s) => !mine || app.isOwnHash(s.borrowerHash) || (app.walletAvailable && app.walletHolds(v.asset)) }
    val shares = app.shareVaults().filter(v => v.auctionOpen && v.auction.size == 9 && v.halving > 0L && (!mine || (app.walletAvailable && app.walletHolds(v.shareId))))
    val slots = if (mine) Nil else app.auctioningSlots()
    if (loans.isEmpty && shares.isEmpty && slots.isEmpty) println("Nothing is on sale.")
    loans.foreach { case (v, s) =>
      println(s"Bond ${v.asset}  (${s.market}, vault ${v.box.id})")
      println(s"  for sale: ${Fmt.contents(s.lotErg, s.lot)}, ${app.percentOf(s.left)} of the lot")
      println(s"  ${app.saleText(s)}")
      println(s"  buy with: buy-lot ${v.asset}" + (if (app.isOwnHash(s.borrowerHash)) s"   (you are its borrower: that buys everything back)" else ""))
      if (app.walletAvailable && app.walletHolds(v.asset)) println("  (you hold its bond asset)")
    }
    shares.foreach { v =>
      val m = Market.of(v.currencyToken)
      println(s"Shares ${v.shareId}  (${m.fold("unknown currency")(_.name)}, vault ${v.box.id})")
      println(s"  for sale: ${Fmt.contents(v.lotErg, v.lot)}" + (if (v.excess) ", of which only the thin items sell" else s", ${app.percentOf(v.left)} of the lot"))
      m.foreach(x => println(s"  on sale: all of it costs ${cost(SalePricing.cost(v.price(now), 0L, if (v.excess) SalePricing.Whole else v.left), x)} now; ends at height ${v.claimableFrom}"))
      println(s"  buy with: buy-lot ${v.shareId}")
    }
    slots.foreach { s =>
      println(s"Series position ${s.box.id}  (${s.market}, series ${s.lpId})")
      println(s"  for sale: ${Fmt.contents(s.lotErg, s.lot)}, ${app.percentOf(s.left)} of the lot")
      println("  on sale: " + app.salePrice(s).fold(s"by a rule this client does not know until ${s.auctionEnd}")(p =>
        s"all of it costs ${cost(p, s.market)} now; free from height ${s.auctionEnd}"))
      println(s"  buy with: buy-slot ${s.box.id}")
    }
  }
}
