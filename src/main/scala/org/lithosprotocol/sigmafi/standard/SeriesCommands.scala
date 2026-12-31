package org.lithosprotocol.sigmafi
package standard

import org.lithosprotocol.sigmafi.app.SigmaFiCli._
import org.lithosprotocol.sigmafi.app._

import scala.util.Try

/** The CLI's series pool commands. A series is named by its unit token id. */
object SeriesCommands {

  val Commands: Set[String] = Set("series", "create-series", "mint-series", "cancel-series", "deposit-series",
    "redeem-series", "lend-series", "sweep-series", "fill-series-orders", "cancel-series-order", "refund-series-order",
    "pull-slot", "buy-slot", "refill-series", "renew-series", "close-series")

  val Usage: String =
    s"""  Series pools (shared funds that lend at one maturity; docs/ZC_SERIES_POOLS.md). A series is named by the token
       |  id of its units:
       |  series [<series id>] [--mine]      open series and mint requests; with an id, its terms, loans and resting orders
       |  create-series --capital <amount> (--maturity <height> | --term <blocks>) [--exact-maturity] [--market ERG|SigUSD]
       |               --rates <percent>:<percent>:<percent> --collateral-floor <percent>
       |               [--auction-opening <percent>] [--auction-floor <percent>]
       |               [--cutoff <height>] [--lend-from <height>] [--kink <percent>] [--cap <percent>]
       |               [--min-blocks <n>] [--min-loan <amount>] [--min-deposit <amount>] [--max-tokens <n>]
       |               [--oracle-age <blocks>] [--loan-charge <amount>] [--liquidation-charge <percent>]
       |               [--auction-length <blocks>] [--auction-expiry <blocks>] [--auction-fallback <blocks>]
       |               [--renews <blocks> [--window <blocks>]]
       |               [--fee-reserve <ERG>] [--fill-fee <ERG>] [--pull-fee <ERG>] [--sweep-fee <ERG>]
       |               [--mint-fee <ERG>] [--erg-reserve <ERG>] [--erg-target <ERG>] [--refill-premium <percent>] (SigUSD)
       |      --rates is the curve of simple yields per 262800 blocks: with nothing lent, at the --kink (default 80%
       |      lent) and with all of it lent. A loan pays the curve's average over the part it uses, so 4:10:50 earns 7%
       |      on 80% lent; the summary prints yours. --cap (default 95%) stops lending above that. Deposits stop at --cutoff
       |      (default halfway to maturity). --lend-from opens it to deposits first and to loans at that height.
       |      --renews makes a series that starts again: every cycle is that many blocks long. Once the loans of one are
       |      settled, holders can leave for at least --window blocks (default 2160, about three days, at least 720), and whoever
       |      stays is in for the next. Without it the series ends after its maturity. The cutoff's distance to maturity stays
       |      the same in every cycle; by default it is half a cycle, or halfway to the first maturity if that is nearer.
       |      Prices are yours to choose; everything else has a default, and none of it can change after the mint.
       |      An unpaid loan's own sale raises 110% of its repayment and returns the rest to the borrower. Collateral nobody
       |      bought at that price is sold by the series, in parts, from --auction-opening percent (default 110), and the
       |      series keeps all of it. The collateral of every loan must cover the repayment, --liquidation-charge (default 10%)
       |      and --fee-reserve (default 0.05 ERG, at least 0.005), which pays whoever starts a sale. A default already
       |      in the lending currency (with at most 0.01 ERG beside SigUSD) is not auctioned.
       |      The auction's price halves every --auction-length blocks (default 60) down to --auction-floor (default 80), stays there until
       |      --auction-expiry (default 90), then falls to nothing over --auction-fallback (default 90). It lasts at most 180
       |      blocks in all.
       |      --erg-reserve (default 1 ERG) is what a SigUSD series pays its loans' boxes, reserves and fees from.
       |      It buys more from anyone while it holds under --erg-target (default the same), at the oracle price plus
       |      --refill-premium (default 2%); --erg-target 0 turns that off.
       |  mint-series <request box id>       anyone: mint a posted series; keeps the mint fee
       |  cancel-series <request box id>
       |  deposit-series <series id> --amount <amount> [--allow-unswept]
       |               [--queue | --protected] [--min <units>] [--batcher-fee <ERG>] [--refund-fee <ERG>]
       |               [--expires-in <blocks>]
       |      buys units now; with --queue, posts the deposit for a batcher to fill, for at least --min units. It then
       |      rests 30 blocks, about an hour, or up to 60 with --expires-in: any batcher may fill it before a loss is swept.
       |      Every deposit pays the same price: the series' cash and every loan on a straight line to its repayment.
       |      A loan liquidated and not swept still counts in full, so a deposit is refused then unless
       |      --allow-unswept. --protected posts one that fills only beside a proof that no loan has ended, and only
       |      in a Lithos miner's block.
       |  redeem-series <series id> [--units <n>] [--early] [--queue [--min <amount>] [--batcher-fee <ERG>] [--expires-in <blocks>]]
       |      from maturity: burns units (default: all you hold) for their part of the cash. Before every loan is swept
       |      that needs --early, and gives up the loans still out to the holders who stay.
       |  close-series <series id>           end a series at any height: only for whoever holds every unit, with no loan out
       |  renew-series <series id>           anyone: open a renewing series' withdrawal window once its loans are settled, or
       |                                     start its next cycle once the window has ended; keeps at most the sweep fee
       |  cancel-series-order <order box id>
       |  refund-series-order <order box id> anyone, after expiry; keeps its fee
       |  lend-series <series id> (--order <order box id> | --ask <ask box id>)
       |      anyone: lend the series' cash to an order, or buy a live bond unit; keeps the series' fill fee
       |  fill-series-orders <series id> [<order box id> ...]
       |      anyone: fill up to 12 resting deposits, or redemptions, at one price; keeps their batcher fees
       |  sweep-series <series id> [<slot box id> ...]
       |      anyone: return up to 12 repaid or settled loans to the series; keeps their fees
       |  refill-series <series id> [--amount <ERG>] [--gift]
       |      anyone: sell a SigUSD series the ERG its loans need, for SigUSD; --gift asks nothing for it
       |  pull-slot <slot box id>            anyone: bring what a defaulted loan's sale raised, and what it did not sell, into its
       |                                     slot; keeps the pull fee. The sale's price must be down to 110% first
       |  buy-slot <slot box id> [--percent <n> | --pay <amount>]
       |                                     anyone: buy the collateral a slot is auctioning at its current price, all that is
       |                                     left unless told otherwise. What nobody bought is free in the end
       |""".stripMargin

  def dispatch(app: StandardApp, a: Args): Unit = a.command.get match {
    case "series" => a.positional match {
      case Seq() => list(app, a.flag("mine"))
      case Seq(id) => show(app, id)
      case _ => throw CliError("series takes at most one series id")
    }
    case "create-series" => create(app, a)
    case "mint-series" => app.submit(app.mintSeries(one(a, "series request box id")))
    case "cancel-series" => app.submit(app.cancelSeries(one(a, "series request box id")))
    case "deposit-series" => deposit(app, a)
    case "redeem-series" => redeem(app, a)
    case "lend-series" =>
      val id = one(a, "series id")
      (a.opt("order"), a.opt("ask")) match {
        case (Some(order), None) => app.submit(app.lendToOrder(id, order))
        case (None, Some(ask)) => app.submit(app.lendToAsk(id, ask))
        case _ => throw CliError("lend-series needs exactly one of --order <order box id> or --ask <ask box id>")
      }
    case "sweep-series" => val (id, slots) = many(a); app.submit(app.sweepSeries(id, slots))
    case "fill-series-orders" => val (id, orders) = many(a); app.submit(app.fillSeriesOrders(id, orders))
    case "cancel-series-order" => app.submit(app.cancelSeriesOrder(one(a, "order box id")))
    case "refund-series-order" => app.submit(app.refundSeriesOrder(one(a, "order box id")))
    case "refill-series" =>
      app.submit(app.refillSeries(one(a, "series id"), a.opt("amount").map(parseErg), a.flag("gift")))
    case "renew-series" => app.submit(app.renewSeries(one(a, "series id")))
    case "close-series" => app.submit(app.closeSeries(one(a, "series id")))
    case "pull-slot" => app.submit(app.pullSlot(one(a, "slot box id")))
    case "buy-slot" => app.submit(app.buySlot(one(a, "slot box id"), app.takeOf(a)))
  }

  // ═══ ARGUMENTS ════════════════════════════════════════════════════════════

  private def many(a: Args): (String, Seq[String]) =
    (a.positional.headOption.getOrElse(throw CliError(s"${a.command.get} takes a series id, then box ids")), a.positional.drop(1))

  private def bps(a: Args, key: String): Option[Long] = a.opt(key).map(ExchangeCommands.nonNegativeBps(_, key))
  private def price(a: Args, key: String, what: String): Long =
    bps(a, key).getOrElse(throw CliError(s"missing --$key <percent>: $what, and it is yours to choose"))
  private def blocks(a: Args, key: String, default: Long): Long = a.opt(key).map(parseLong(_, s"--$key")).getOrElse(default)
  private def erg(a: Args, key: String, default: String): Long = parseErg(a.opt(key).getOrElse(default))

  private def create(app: StandardApp, a: Args): Unit = {
    if (a.positional.nonEmpty) throw CliError("create-series takes only options")
    val m = ExchangeCommands.market(a)
    app.series.market(m) // Refuses a market without an oracle.
    val now = app.height.toLong
    // --window is the withdrawal window here, not an order's range of maturities.
    val maturity = schedule(a.copy(options = a.options - "window"), app.height) match {
      case FixedMaturity(h) => if (a.flag("exact-maturity")) h else StandardProtocol.snapMaturity(h, now)
      case _ => throw CliError("a series has one fixed maturity: give --maturity or --term")
    }
    val rates = a.need("rates").split(":").toSeq.map(ExchangeCommands.nonNegativeBps(_, "rates"))
    if (rates.size != 3) throw CliError("--rates takes three yields: nothing lent, at the kink, and all lent, such as 4:10:50")
    val fees = Seq("fill-fee", "pull-fee", "sweep-fee").map(erg(a, _, "0.005"))
    def amount(key: String, default: Long): Long = a.opt(key).map(Units.parse(_, m, s"--$key")).getOrElse(default)
    val opening = bps(a, "auction-opening").getOrElse(SeriesProtocol.DefaultOpening)
    val fall = blocks(a, "auction-length", SalePricing.Halving)
    val fallback = blocks(a, "auction-fallback", SeriesProtocol.ClaimPhase)
    val hold = SeriesProtocol.ClaimPhase
    val cycle = a.opt("renews").map(parseLong(_, "--renews")).getOrElse(0L)
    if (cycle == 0L && a.opt("window").isDefined) throw CliError("--window is for a series that renews: add --renews <blocks>")
    val life = if (cycle > 0L) math.min(cycle, maturity - now) else maturity - now
    val unit = if (m.token.isEmpty) 100000000L else 100L
    val terms = SeriesTerms(Seq(
      rates.head, blocks(a, "min-blocks", 720L), maturity, fees.head, erg(a, "fee-reserve", "0.05"),
      price(a, "collateral-floor", "the least collateral a loan starts with"),
      blocks(a, "cutoff", if (cycle > 0L) maturity - life / 2L else now + life / 2L), amount("min-loan", unit), blocks(a, "oracle-age", 30L),
      bps(a, "kink").getOrElse(8000L), rates(1), rates(2), bps(a, "cap").getOrElse(9500L), amount("min-deposit", unit),
      fees(1), fees(2), opening,
      bps(a, "auction-floor").getOrElse(math.min(SeriesProtocol.ClaimFloor, opening)), fall,
      math.max(fall, blocks(a, "auction-expiry", hold)), fallback, blocks(a, "max-tokens", 10L),
      a.opt("lend-from").map(parseLong(_, "--lend-from")).getOrElse(0L),
      a.opt("loan-charge").map(s => if (Try(BigDecimal(s)).toOption.exists(_.signum == 0)) 0L else Units.parse(s, m, "--loan-charge"))
        .getOrElse(0L),
      bps(a, "liquidation-charge").getOrElse(SalePricing.ChargeBps),
      if (m.token.isEmpty) 0L else a.opt("erg-target").map(s => if (Try(BigDecimal(s)).toOption.exists(_.signum == 0)) 0L else parseErg(s))
        .getOrElse(erg(a, "erg-reserve", "1")),
      if (m.token.isEmpty) 0L else bps(a, "refill-premium").getOrElse(200L),
      cycle, if (cycle > 0L) blocks(a, "window", SeriesProtocol.DefaultWindow) else 0L, 0L))
    if (m.token.isEmpty) Seq("erg-reserve", "erg-target", "refill-premium").find(a.opt(_).isDefined).foreach(k => throw CliError(s"--$k is for a SigUSD series: an ERG one pays its costs from its cash"))
    app.submit(app.createSeries(m, Units.parse(a.need("capital"), m, "--capital"), terms, erg(a, "mint-fee", "0.005"),
      if (m.token.isEmpty) 0L else erg(a, "erg-reserve", "1")))
  }

  private def units(a: Args, key: String, m: Market): Option[Long] = a.opt(key).map { s =>
    val n = Try(BigDecimal(s) * BigDecimal(10).pow(SeriesProtocol.unitDecimals(m))).getOrElse(throw CliError(s"--$key: $s is not a number"))
    if (!n.isWhole || n <= 0) throw CliError(s"--$key: $s is not a positive number with at most ${SeriesProtocol.unitDecimals(m)} decimals")
    Try(n.toLongExact).getOrElse(throw CliError(s"--$key: $s is too large"))
  }

  private def deposit(app: StandardApp, a: Args): Unit = {
    val id = one(a, "series id")
    val p = app.seriesPool(id)
    val amount = Units.parse(a.need("amount"), p.market, "--amount")
    val resting = a.flag("queue") || a.flag("protected")
    if (a.flag("queue") && a.flag("protected")) throw CliError("choose --queue or --protected")
    if (!resting) {
      if (Seq("min", "batcher-fee", "refund-fee", "expires-in").exists(a.opt(_).isDefined))
        throw CliError("--min and the fees are for a resting deposit: add --queue or --protected")
      app.submit(app.depositSeries(id, amount, a.flag("allow-unswept")))
    } else {
      val expiry = a.opt("expires-in").map(s => app.height + parseLong(s, "--expires-in"))
        .getOrElse(math.min(app.height + (if (a.flag("protected")) StandardCommands.DefaultExpiry else SeriesProtocol.QueuedDepositBlocks), p.terms.cutoff))
      if (a.flag("protected")) app.submit(app.queueProtected(id, amount, units(a, "min", p.market), erg(a, "batcher-fee", "0.01"),
        erg(a, "refund-fee", "0.002"), expiry))
      else app.submit(app.queueDeposit(id, amount, units(a, "min", p.market), erg(a, "batcher-fee", "0.005"), expiry, a.flag("allow-unswept")))
    }
  }

  private def redeem(app: StandardApp, a: Args): Unit = {
    val id = one(a, "series id")
    val p = app.seriesPool(id)
    val n = units(a, "units", p.market)
    if (!a.flag("queue")) {
      if (a.opt("min").isDefined) throw CliError("--min is for a resting redemption: add --queue")
      app.submit(app.redeemSeries(id, n, a.flag("early")))
    } else {
      // Redemptions open at maturity and wait for sweeps, so by default the order rests well past both.
      val expiry = a.opt("expires-in").map(s => app.height + parseLong(s, "--expires-in"))
        .getOrElse(math.max(app.height.toLong, p.terms.maturity) + SeriesProtocol.LoanSale + p.terms.expiry + p.terms.fallback + StandardCommands.DefaultExpiry)
      app.submit(app.queueRedemption(id, n, a.opt("min").map(Units.parse(_, p.market, "--min")), a.flag("early"),
        erg(a, "batcher-fee", "0.005"), expiry))
    }
  }

  // ═══ LISTINGS ═════════════════════════════════════════════════════════════

  private def summary(app: StandardApp, p: SeriesPool): Seq[String] = {
    val m = p.market
    val t = p.terms
    val now = app.height.toLong
    val at = math.min(now, t.maturity)
    val phase = if (now >= t.maturity) (if (p.empty) "matured: every loan is swept, redeem in full" + (
        if (!t.renews) "" else if (p.cash < t.minLoan) "; it holds too little to renew"
        else if (p.supply < SeriesProtocol.minRenewalUnits(m)) "; too few units left to renew"
        else if (t.windowEnd == 0L) "; its withdrawal window can open (renew-series)"
        else if (now < t.windowEnd) s" until ${t.windowEnd}, when its next cycle can start" else ". Its next cycle can start now (renew-series)")
      else s"matured: ${p.count} loan(s) to sweep")
      else if (now < t.lendFrom) s"collecting deposits, lends from ${t.lendFrom}"
      else if (now < t.cutoff) s"open to deposits until ${t.cutoff}" else "closed to deposits"
    Seq(s"${p.lpId}  $m, pool code ${StandardMetadata.seriesCode(p.slotToken)}, matures at ${t.maturity}${if (t.renews) s" and renews every ${t.cycle} blocks" else ""}; $phase",
      s"    ${Units.amount(p.cash, m)} cash" + (if (p.erg) "" else s" and ${Fmt.erg(p.ergReserve)}") +
        s"; ${p.count} loan(s): ${Units.amount(p.principal, m)} lent for ${Units.amount(p.face, m)}; ${Units.percent(p.utilizationBps)} lent",
      s"    ${SeriesProtocol.formatUnits(p.supply, m)} units worth ${Units.amount(p.value(at), m)}" +
        (if (p.supply > 0L) s"; one is worth ${Units.amount(p.worth(BigInt(10).pow(SeriesProtocol.unitDecimals(m)).toLong, at), m)}" else ""))
  }

  private def list(app: StandardApp, mine: Boolean): Unit = {
    val held = if (app.walletAvailable) app.walletBoxes.flatMap(_.tokens).groupBy(_.id).map { case (id, ts) => id -> ts.map(_.amount).sum }
      else Map.empty[org.ergoplatform.sdk.ErgoId, Long]
    val all = app.seriesPools()
    val pools = all.filter(app.seriesVerified).filter(p => !mine || held.contains(p.lpId)).sortBy(_.terms.maturity)
    println(s"${pools.size} open series")
    pools.foreach { p =>
      summary(app, p).foreach(l => println("  " + l))
      held.get(p.lpId).foreach(n => println(s"      yours: ${SeriesProtocol.formatUnits(n, p.market)} units, worth " +
        Units.amount(p.worth(n, math.min(app.height.toLong, p.terms.maturity)), p.market)))
      app.unknownRules(p.market, p.rules).foreach(r => println(s"      WARNING: runs a $r this client does not know"))
    }
    val fakes = all.count(p => !app.seriesVerified(p))
    if (fakes > 0) println(s"$fakes box(es) under the pool script were not minted by the series mint and are left out")
    val requests = app.seriesRequests().filter(r => !mine || app.isOwnHash(r.creatorHash))
    if (requests.nonEmpty) println(s"${requests.size} series waiting to be minted")
    requests.foreach(r => println(s"  ${r.box.id}  ${r.market}, matures at ${r.terms.maturity}, seed ${Units.amount(r.seed, r.market)}, " +
      s"mint fee ${Fmt.erg(r.mintFee)}" + r.terms.problem(app.height.toLong).fold("")(p => s"; can only be cancelled: $p") +
      (if (app.isOwnHash(r.creatorHash)) " (yours)" else "")))
  }

  private def show(app: StandardApp, id: String): Unit = {
    val p = app.seriesPool(id)
    val m = p.market
    summary(app, p).foreach(println)
    app.describeTerms(m, p.terms).foreach(t => println(s"  $t"))
    app.depthNotes(p).foreach(n => println(s"  $n"))
    app.ruleNames(m, p.rules).foreach { case (role, name) =>
      println(name.fold(s"  WARNING: runs a $role this client does not know")(n => s"  $role: $n")) }
    val price = Try(app.oracle()).toOption.flatten
    val held = app.positions(p)
    println(s"${p.count} loan(s) not swept")
    if (held.size != p.count) println(s"  only ${held.size} found: the node's index may be behind")
    held.foreach { h =>
      val s = h.slot
      println(s"  ${s.box.id}  lent ${Units.amount(s.price, m)} for ${Units.amount(s.face, m)}; " + (h.state match {
        case LivePosition(b) => s"live, cover ${price.flatMap(o => app.protocol.ratioBps(b, o.price)).fold("?")(Units.percent)}, bond ${b.box.id}"
        case SettledPosition(v) if !v.collectable(app.height.toLong) => app.waiting(v)
        case SettledPosition(v) if v.liquidated => "liquidated, and its own sale is over or down to 110%: pull-slot"
        case SettledPosition(_) => "repaid: sweep-series"
        case AuctionPosition => app.salePrice(s).fold(s"for sale by a rule this client does not know until ${s.auctionEnd}, then to anyone (buy-slot)")(t =>
          s"auction: ${if (t.isValidLong) Units.amount(t.toLong, m) else t.toString} buys all that is left, ${Fmt.contents(s.lotErg, s.lot)}, free from height ${s.auctionEnd} (buy-slot)")
        case CashPosition => s"${Units.amount(s.held, m)} recovered: sweep-series"
        case UnknownPosition => "its bond cannot be read right now"
      }))
    }
    val resting = app.seriesIntents().filter(_.lpId == p.lpId)
    val guarded = app.protectedOrders().filter(_.lpId == p.lpId)
    println(s"${resting.size + guarded.size} resting order(s)")
    def yours(hash: Array[Byte]) = if (app.isOwnHash(hash)) " (yours)" else ""
    resting.foreach(i => println(s"  ${i.box.id}  ${i.describe} of " +
      (if (i.deposit) Units.amount(i.amount, m) else s"${SeriesProtocol.formatUnits(i.amount, m)} units") +
      s", fee ${Fmt.erg(i.fee)}, until ${i.expiry}${yours(i.ownerHash)}"))
    guarded.foreach(o => println(s"  ${o.box.id}  protected deposit of ${Units.amount(o.amount, m)}" +
      s", Lithos blocks only, fee ${Fmt.erg(o.fillFee)}, until ${o.expiry}${yours(o.ownerHash)}"))
  }
}
