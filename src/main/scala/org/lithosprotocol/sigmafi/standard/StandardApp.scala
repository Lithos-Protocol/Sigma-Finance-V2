package org.lithosprotocol.sigmafi
package standard

import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.app._
import org.ergoplatform.appkit.{BlockchainContext, ErgoValue}
import org.ergoplatform.sdk.ErgoId
import scorex.util.encode.Base16
import sigma.ast.ErgoTree
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

import scala.util.Try

/** The liquidation rule a borrower asks for, with the oracle rule's payload. */
sealed trait RuleChoice
case object MaturityChoice extends RuleChoice
/** `ratioBps`: liquidate strictly below this collateral ratio (15000 = 150%); `maxAge`: oldest oracle, blocks. */
case class OracleChoice(ratioBps: Long, maxAge: Long) extends RuleChoice

sealed trait OrderPrice
/**
 * A simple block yield that moves in a straight line from `startBps` now to `endBps` at `endHeight`, then holds:
 * a rising or falling order. `endBps` defaults to `startBps` (one fixed yield), `endHeight` to the order's expiry.
 */
case class YieldOrderPrice(startBps: Long, endBps: Option[Long] = None, endHeight: Option[Long] = None) extends OrderPrice
/**
 * A window order's curve: the most simple yield the borrower pays at each number of blocks to maturity, `maxBps`
 * at most and with no points everywhere. The lender picks the maturity and pays the principal the curve prices there.
 */
case class CurveOrderPrice(maxBps: Long, points: Seq[(Long, Long)] = Seq.empty) extends OrderPrice

/**
 * A borrower's terms for a standard order. A standard loan is lent and repaid in one asset, the market's:
 * `principal` and `repayment` are nanoERG for ERG, raw token units for a token market.
 */
case class StdLoan(market: Market, principal: Long, repayment: Long, collateralErg: Long,
                   collateralTokens: Seq[Token], schedule: Schedule, rule: RuleChoice,
                   expiry: Long, expiryFee: Long, requestedMaturity: Option[Long] = None,
                   allowLiquidatable: Boolean = false, fillRatio: Option[Long] = None,
                   price: Option[OrderPrice] = None, auctionOpening: Option[Long] = None)

/**
 * The ZC Standard set over a single Ergo node: the CLI's default commands. It builds with the pinned trees
 * (`StandardPins`), never with a fresh compile. Boxes come from the node's extra index, keys and signatures
 * from its wallet; protocol inputs sit at the positions their contracts read, wallet boxes after them. Every
 * transaction follows the zcs1 off-chain rules (docs/ZC_STANDARD_OFFCHAIN.md).
 */
class StandardApp(ctx: BlockchainContext, node: NodeApi, settings: AppSettings, out: String => Unit = println,
                  val protocol: StandardProtocol = new StandardProtocol(), scripts: ScriptBook = new ScriptBook)
  extends AppBase(ctx, node, settings, out, scripts)
    with StandardShares with StandardAsks with StandardOffers with StandardBatch with StandardWraps with StandardSeries
    with StandardAuctionCheck with StandardSales {

  import StandardProtocol._

  protected def nameOf(tree: ErgoTree): Option[String] = protocol.nameOf(tree).orElse(series.nameOf(tree))

  /** The borrower, owner or seller hash in each output's named-script register. A series position names a borrower after its pool. */
  override protected def namedScripts(outputs: Seq[UTXO]): Seq[Array[Byte]] =
    outputs.flatMap { o =>
      def bytes(r: Int): Option[Array[Byte]] = o.registers.lift(r - 4)
        .flatMap(v => Try(v.getValue.asInstanceOf[sigma.Coll[Byte]].toArray).toOption)
      val inSeries = if (series.isSlot(o.contract.ergoTree)) bytes(7).filter(_.length == SeriesProtocol.SlotIds).map(SeriesProtocol.borrowerOf)
        else if (series.isRequest(o.contract.ergoTree)) bytes(7).filter(_.length == SeriesProtocol.RequestHashes).map(_.take(32))
        else if (series.namesOwner(o.contract.ergoTree)) bytes(4).filter(_.length == 32) else None
      // A vault on sale names the borrower before the loan's currency.
      val onSale = if (!sameTree(o.contract.ergoTree, protocol.contracts.vault.ergoTree) || o.registers.size < 5) None
        else bytes(8).filter(b => b.length == 32 || b.length == 64).map(_.take(32))
      inSeries ++ onSale ++ protocol.namedScriptRegister(o.contract.ergoTree).flatMap(r => o.registers.lift(r - 4))
        .flatMap(v => Try(v.getValue.asInstanceOf[sigma.Coll[Byte]].toArray).toOption)
        .filter(b => b.length == 32 || (protocol.isShareMint(o.contract.ergoTree) && b.length == 64)).map(_.take(32))
    }

  // ═══ LOOKING AROUND ═══════════════════════════════════════════════════════

  /** One indexed lookup per issuing type finds all its markets. */
  def orders(): Seq[StdOrder] =
    Seq(protocol.orderTemplateHash, protocol.pricedOrderTemplateHash)
      .flatMap(h => decoded(node.unspentByTemplateHash(Base16.encode(h)))).flatMap(protocol.asOrder)

  def bonds(): Seq[StdBond] =
    decoded(node.unspentByTemplateHash(Base16.encode(protocol.bondTemplateHash))).flatMap(protocol.asBond)

  /** Every bond vault, the earlier contract's included: loans of released clients still settle there. */
  def settlements(): Seq[StdSettlement] =
    Seq(protocol.contracts.vault.ergoTreeHex, StandardPins.EarlierVault).flatMap(t => decoded(node.unspentByErgoTree(t))).flatMap(protocol.asSettlement)

  /** Settled bond vault boxes holding `asset`'s reserve, via an O(1) indexed token lookup. */
  def settlementsOf(asset: ErgoId): Seq[StdSettlement] =
    decoded(node.unspentByTokenId(asset.toString)).flatMap(protocol.asSettlement).filter(_.asset == asset)

  /**
   * The USD oracle pool box as confirmed on chain, never one from the mempool, even with --mempool. Oracles
   * race to refresh the pool and the losing refresh's box never exists, so a data input read from the
   * mempool can vanish, taking the transaction and everything chained on it. The mempool is only asked
   * whether a refresh already spends the confirmed box (`refreshing`).
   */
  def oracle(): Option[OracleState] = {
    val nft = OracleNft.toString
    protocol.asOracle(decoded(node.withMempool(false).unspentByTokenId(nft))).map { o =>
      val pooled = Try(decoded(node.withMempool(true).unspentByTokenId(nft))).toOption
      o.copy(refreshing = pooled.exists(boxes => !boxes.exists(_.id == o.box.id)))
    }
  }

  /** The oracle as a data input: refused while a refresh in the mempool spends it, since the read would fail. */
  private[standard] def readableOracle(o: OracleState): OracleState =
    if (!o.refreshing) o
    else fail("the oracle pool is being refreshed: a transaction in the mempool spends its box, so a transaction " +
      "reading it now would fail once that confirms. Try again after the next block")

  /**
   * Whether a bond asset is genuine: the box whose id it is was spent under this market's standard order,
   * whose script mints exactly 3 units and locks 2 in the bond. Without this, a box under the bond script
   * proves nothing.
   */
  def originVerified(bond: StdBond): Boolean =
    spentOrigin(bond.asset.toString).exists(o => protocol.orderMarket(o.input.getErgoTree).contains(bond.market))

  /**
   * A bond asset's bond as its terms stand: the live bond, or once settled, the bond box the settlement
   * names (spent, read from the index). None when neither is found.
   */
  def bondRecord(asset: ErgoId): Option[StdBond] = {
    val holders = decoded(node.unspentByTokenId(asset.toString)).filter(_.tokens.headOption.contains(Token(asset, 2L)))
    holders.flatMap(protocol.asBond).headOption.orElse {
      holders.flatMap(protocol.asSettlement).headOption.flatMap { s =>
        node.boxById(Base16.encode(s.bondId)).flatMap(j => Try(NodeJson.box(j)).toOption).flatMap(protocol.asBond)
      }
    }
  }

  /** What a bond asset's zcs1 metadata is built from, read from its bond record. */
  def bondFacts(asset: ErgoId): Option[StandardMetadata.BondFacts] =
    bondRecord(asset).map(b => StandardMetadata.BondFacts.of(b, protocol.ruleOf(b.liqHash)))

  /**
   * How a bond unit's metadata departs from zcs1: the fill's OUTPUTS(0) is the issuing box and OUTPUTS(1) the
   * first bond, so one lookup of the fill rebuilds the expected bytes. A wallet delivery may additionally
   * tag R7 with an input id; other extra registers are flagged. Empty when it matches.
   */
  def bondMetadataIssues(asset: ErgoId): Seq[String] = {
    val fill = node.boxById(asset.toString).flatMap(NodeJson.spentBy).flatMap(node.transactionById)
    val outputs = fill.toSeq.flatMap(_.hcursor.downField("outputs").focus.flatMap(_.asArray).getOrElse(Vector.empty))
      .flatMap(j => Try(NodeJson.box(j)).toOption)
    (outputs.lift(0), outputs.lift(1).flatMap(protocol.asBond)) match {
      case (Some(issuing), Some(first)) =>
        val facts = StandardMetadata.BondFacts.of(first, protocol.ruleOf(first.liqHash))
        val expected = StandardMetadata.bond(facts)
        val inputIds = fill.toSeq.flatMap(_.hcursor.downField("inputs").focus.flatMap(_.asArray).getOrElse(Vector.empty))
          .flatMap(_.hcursor.downField("boxId").as[String].toOption).toSet
        val taggedDelivery = issuing.registers.size == 4 && bytesReg(issuing, 7)
          .exists(tag => tag.length == 32 && inputIds.contains(Base16.encode(tag)))
        metadataIssues(issuing, expected, Seq(expected, StandardMetadata.oldBond(facts))) ++
          (if (!protocol.isShareMint(issuing.input.getErgoTree) && issuing.registers.size > 3 && !taggedDelivery)
            Seq("its issuing box sets R7 to R9, which zcs1 leaves empty") else Seq.empty)
      case _ => Seq("cannot read the fill that minted it")
    }
  }

  /** Where `box`'s R4 to R6 differ from every one of `allowed`, described against `expected`. */
  private[standard] def metadataIssues(box: InputUTXO, expected: Seq[String], allowed: Seq[Seq[String]]): Seq[String] = {
    val found = (4 to 6).map(r => bytesReg(box, r).map(StandardMetadata.text))
    if (allowed.exists(a => found == a.map(Some(_)))) Seq.empty
    else Seq("name", "description", "decimals").zip(found).zip(expected).collect {
      case ((field, actual), want) if !actual.contains(want) =>
        val is = actual.fold("missing")(a => "'" + a.take(60) + "'")
        s"its $field is $is, not zcs1's '${want.take(60)}'"
    }
  }

  // ═══ BORROWER ═════════════════════════════════════════════════════════════

  private[standard] def byteArraysValue(items: Seq[Array[Byte]]): ErgoValue[_] =
    ErgoValue.of(sigma.Colls.fromArray(items.map(i => sigma.Colls.fromArray(i)).toArray)(sigma.collRType(sigma.ByteType)),
      org.ergoplatform.appkit.ErgoType.collType(org.ergoplatform.appkit.scalaapi.scalaByteType))

  /**
   * The maturity a fill at `start` gives the bond: the fixed height, the start plus an on-close duration, or for a
   * window order `chosen` (by default zcs1's choice), which must lie in the window.
   */
  def orderMaturity(order: StdOrder, start: Long, chosen: Option[Long] = None): Long =
    if (order.window) {
      val (lo, hi) = protocol.orderWindow(order).getOrElse(fail("the window order has no maximum duration in R9(0)"))
      val m = chosen.getOrElse(defaultWindowMaturity(order, start))
      if (m - start < lo || m - start > hi)
        fail(s"maturity $m is outside the order's window: $lo to $hi blocks after a fill at $start, so heights " +
          s"${start + lo} to ${start + hi}")
      m
    } else {
      val fixed = if (order.onClose) addAmount(start, order.terms(3)) else order.terms(3)
      chosen.filter(_ != fixed).foreach(m => fail(s"only a window order lets the lender choose its maturity; this one matures at $fixed, not $m"))
      fixed
    }

  /**
   * zcs1's maturity for a window order when the lender names none: the earliest grid height (a multiple of 21,600)
   * in the window, so bonds gather on series maturities, else the window's shortest maturity.
   */
  def defaultWindowMaturity(order: StdOrder, start: Long): Long = {
    val (lo, hi) = protocol.orderWindow(order).getOrElse(fail("the window order has no maximum duration in R9(0)"))
    windowGrid(start + lo, start + hi).headOption.getOrElse(start + lo)
  }

  /** The grid heights from `from` to `to`, inclusive. */
  private[standard] def windowGrid(from: Long, to: Long): Seq[Long] = {
    val first = Math.floorDiv(from + MaturityGrid - 1L, MaturityGrid) * MaturityGrid
    Iterator.iterate(first)(_ + MaturityGrid).takeWhile(_ <= to).take(64).toSeq
  }

  /** Minimum principal at an inclusion height, without fees or the refunded expiry fee. */
  def orderPrincipal(order: StdOrder, at: Long, start: Long, chosen: Option[Long] = None): Long = {
    if (!order.priced) return order.principal
    protocol.orderPricingOf(order) // Refuse unknown policies rather than applying an unrelated formula.
    val maturity = orderMaturity(order, start, chosen)
    if (maturity <= at) fail("no blocks left to maturity")
    val price = if (protocol.curveOrder(order))
      protocol.orderBorrowCurve(order).filter(_.valid).getOrElse(fail("invalid curve pricing terms")).price(order.repayment, maturity - at)
    else protocol.orderYieldLine(order).filter(_.valid).getOrElse(fail("invalid yield pricing terms"))
      .price(order.repayment, 1L, 1L, maturity - at, at)
    val result = price.max(BigInt(order.principal))
    if (result <= 0 || !result.isValidLong) fail("the priced principal is outside the supported amount range")
    result.toLong
  }

  /**
   * Blocks a priced quote covers: signing runs at the current height and inclusion lands up to a few blocks
   * later. A two-point yield can move the price either way, so a quote takes the most over the window.
   */
  private[standard] val QuoteBlocks: Long = 3L

  /** Quote a few blocks ahead; store exactly what is actually paid in the standard bond. */
  private[standard] def resolveOrder(order: StdOrder, start: Long, chosen: Option[Long] = None): StdOrder = {
    val amount = (0L to QuoteBlocks).map(d => orderPrincipal(order, height.toLong + d, start, chosen)).max
    if (!order.priced) order
    else order.market.token match {
      case None => order.copy(terms = order.terms.updated(1, amount))
      case Some(id) => order.copy(principalTokens = Seq(Token(id, amount)))
    }
  }

  /**
   * The collateral, under the market's order. R4 to R7 are the terms the bond will copy. The wallet funds it,
   * so the transaction discloses the borrower's script (zcs1): a lender pays the principal without asking.
   */
  def createOrder(loan: StdLoan): Prepared = {
    val m = loan.market
    if (!m.hasOracle) {
      if (loan.rule != MaturityChoice || loan.fillRatio.isDefined)
        fail(s"no oracle prices $m, so a loan in it can only be liquidated from maturity: leave out the oracle rule and its fill guard")
      if (loan.price.isDefined || loan.schedule.isInstanceOf[MaturityWindow])
        fail(s"a loan in $m has a fixed principal, and a fixed maturity or a set duration: it takes no yield, curve or window")
    }
    if (loan.principal <= 0L) fail("the principal must be positive")
    if (loan.repayment <= 0L) fail("the repayment must be positive")
    if (loan.collateralErg < MinBox) fail("the collateral must hold at least 0.001 ERG")
    if (loan.expiryFee < MinBatchingFee) fail(s"the expiry fee must be at least ${Fmt.erg(MinBatchingFee)}")
    if (repeatsToken(loan.collateralTokens)) fail("list each collateral token once")
    val most = maxOrderTokens(m, loan.collateralTokens)
    if (loan.collateralTokens.size > most)
      fail(s"at most $most distinct collateral tokens are supported" + (if (most == MaxCollateralTokens) " (so a liquidated bond fits " +
        "inside a Dutch/Selective share vault on pull under Ergo's 4,096-byte box limit)"
        else s" here: a bond takes $MaxCollateralTokens, and one place stays free so that you can add $m to it later"))
    if (loan.expiry <= height.toLong + 1L) fail(s"the order's expiry ${loan.expiry} is not above the current height $height")
    if (myTree.bytes.length > protocol.longestBorrower(m)) fail(longScript(myTree.bytes.length, m))
    val (maturityTerm, mode) = loan.schedule match {
      case FixedMaturity(h) =>
        if (h <= height.toLong + 2L) fail(s"maturity $h is not far enough above the current height $height")
        (h, 0L)
      case OnClose(d) =>
        if (d < 30L) fail("an on-close order's duration must be at least 30 blocks")
        (d, 1L)
      case MaturityWindow(lo, hi) =>
        if (lo < 30L) fail("a window's minimum duration must be at least 30 blocks")
        if (hi < lo) fail(s"the window's maximum $hi is under its minimum $lo")
        if (!loan.price.exists(_.isInstanceOf[CurveOrderPrice]))
          fail("a window order is priced by a yield curve: give --yield <the most you pay> and optionally --curve")
        (lo, 2L)
    }
    loan.price.foreach {
      case _: CurveOrderPrice if !loan.schedule.isInstanceOf[MaturityWindow] =>
        fail("--curve on an order needs --window: a fixed or on-close order has one maturity, so one yield prices it")
      case _ =>
    }
    loan.auctionOpening.foreach { o =>
      if (o < SalePricing.MinStart || o > SalePricing.MaxStart) fail(s"a sale at maturity starts at ${Units.percent(SalePricing.MinStart)} to " +
        s"${Units.percent(SalePricing.MaxStart)} of the repayment, not ${Units.percent(o)}")
    }
    val (saleStart, startNotes) = startPrice(loan)
    val (rule, payload) = loan.rule match {
      case MaturityChoice =>
        if (loan.fillRatio.isDefined) fail("a fill guard needs the oracle liquidation rule")
        (protocol.contracts.auctionRule, saleStart.toSeq)
      case OracleChoice(ratio, age) =>
        if (ratio <= 0L) fail("the liquidation ratio must be positive")
        if (ratio > MaxRatio) fail(s"the liquidation ratio may be at most ${Units.percent(MaxRatio)}: a sale starts at 1.2 times it, and never above " +
          s"${Units.percent(SalePricing.MaxStart)}, so a higher one would sell your collateral for less than it is worth")
        if (age < 1L || age > 100000L) fail("the oracle age must be 1 to 100000 blocks")
        loan.fillRatio.foreach { f =>
          if (f < ratio) fail(s"the fill guard's ratio ${Units.percent(f)} is under the liquidation ratio " +
            s"${Units.percent(ratio)}: a fill could then start a bond already liquidatable")
        }
        // The fill guard reads its minimum at payload index 2, after the rule's ratio and oracle age, and the rule
        // the start price of a sale at maturity at index 3; without a guard, index 2 is only a placeholder.
        val opening = saleStart.toSeq
        (protocol.contracts.oracleRule, Seq(ratio, age) ++ (if (opening.isEmpty) loan.fillRatio.toSeq
          else loan.fillRatio.getOrElse(0L) +: opening))
    }
    val coverNotes = loan.rule match {
      case MaturityChoice => Seq.empty[String]
      case OracleChoice(ratio, _) =>
        orderCover(m, loan.collateralErg, loan.collateralTokens, loan.repayment, ratio, loan.fillRatio,
          loan.allowLiquidatable)
    }
    // A fill as late as the order allows: before its expiry, and at least 2 blocks before a fixed maturity.
    val termNotes = loan.schedule match {
      case FixedMaturity(h) =>
        val lastFill = math.min(loan.expiry - 1L, h - 2L)
        if (h - lastFill >= (h - height.toLong) / 2L) Seq.empty
        else Seq(s"WARNING: a fill at height $lastFill leaves only ${h - lastFill} blocks to repay; from maturity on " +
          "your collateral is sold to pay the debt and a 10% charge. An earlier --expires-in leaves more")
      case OnClose(_) | MaturityWindow(_, _) => Seq.empty
    }
    // One asset: an ERG loan's floor never binds; a token loan carries only box minimums beside its token.
    val (principalErg, floor, principalTokens) = m.token match {
      case None => (loan.principal, loan.repayment, Seq.empty[Token])
      case Some(id) => (0L, MinBox, Seq(Token(id, loan.principal)))
    }
    val terms = Seq(loan.repayment, principalErg, floor, maturityTerm, loan.expiry, loan.expiryFee, mode) ++ payload
    val line = loan.price.collect { case YieldOrderPrice(startBps, endBps, endHeight) =>
      if (loan.schedule.isInstanceOf[MaturityWindow]) fail("a window order is priced by a curve, not a moving yield")
      val l = YieldLine(height.toLong, startBps, endHeight.getOrElse(loan.expiry), endBps.getOrElse(startBps))
      if (l.startBps < 0L || l.endBps < 0L) fail("the yield cannot be negative")
      if (l.end <= l.start) fail(s"the yield's end height ${l.end} is not above the current height $height")
      l
    }
    val borrowCurve = loan.price.collect { case CurveOrderPrice(maxBps, points) =>
      val curve = BorrowCurve(maxBps, points)
      if (points.size > MaxCurvePoints) fail(s"a yield curve has at most $MaxCurvePoints points")
      if (maxBps < 0L || points.exists { case (y, d) => y < 0L || d < 1L })
        fail("curve yields cannot be negative, and maturities are at least 1 block")
      if (!curve.ordered) fail("the curve's maturities must strictly increase from point to point")
      curve
    }
    val windowMax = loan.schedule match { case MaturityWindow(_, hi) => Seq(hi); case _ => Seq.empty[Long] }
    // Only a market with an oracle has the priced order, its expressions and the guard: `full` refuses any other.
    def full: MarketContracts = protocol.market(m)
    val pricing = line.map(l => full.yieldOrderPricing -> l.terms).orElse(borrowCurve.map(cv =>
      full.curveOrderPricing -> (windowMax ++ Seq(cv.maxBps) ++ cv.points.flatMap { case (y, d) => Seq(y, d) })))
    val coreRegs = Seq(longsValue(terms: _*), tokensValue(principalTokens), bytesValue(hashOf(myTree)), bytesValue(rule.hashedValueBytes))
    val extraRegs = pricing.fold(loan.fillRatio.map(_ => bytesValue(full.fillGuard.hashedValueBytes)).toSeq) { case (expression, data) =>
      Seq(byteArraysValue(Seq(expression.hashedValueBytes,
        if (loan.fillRatio.isDefined) full.fillGuard.hashedValueBytes else Array.emptyByteArray)), longsValue(data: _*))
    }
    val order = UTXO(if (pricing.isDefined) full.pricedOrder else protocol.loan(m).order,
      addAmount(loan.collateralErg, loan.expiryFee), loan.collateralTokens, coreRegs ++ extraRegs,
      if (pricing.isDefined) Some(height) else None)
    val orderSize = boxSize(order)
    if (orderSize > MaxBoxSize)
      fail(s"the order box would be $orderSize bytes, above Ergo's $MaxBoxSize-byte box limit")
    val minOrderValue = minBoxValue(order)
    if (order.value < minOrderValue)
      fail(s"the order needs at least ${Fmt.erg(minOrderValue)} to cover its $orderSize-byte box minimum")

    val notes = Seq(
      s"${if (loan.price.isDefined) "principal floor" else "borrow"}: ${Units.amount(loan.principal, m)}; repay ${Units.amount(loan.repayment, m)}",
      s"collateral: ${Fmt.contents(loan.collateralErg, loan.collateralTokens)}",
      loan.schedule match {
        case FixedMaturity(h) => s"maturity: height $h (${h - height} blocks from now)" +
          loan.requestedMaturity.filter(_ != h).fold("")(r => s", the zcs1 grid height nearest the $r asked for " +
            "(--exact-maturity keeps an exact height)")
        case OnClose(d) => s"maturity: $d blocks after a lender fills it"
        case MaturityWindow(lo, hi) => s"maturity: the lender's choice, $lo to $hi blocks after it fills the order " +
          "(zcs1 batchers prefer grid heights, multiples of 21,600)"
      },
      "liquidation: " + (loan.rule match {
        case MaturityChoice => "only from maturity on"
        case OracleChoice(r, a) => s"below ${Units.percent(r)} of the repayment at a USD oracle price at most $a blocks old, " +
          "or from maturity on"
      }) + (loan.schedule match {
        case FixedMaturity(h) => s". Repay before height $h: one block late and your collateral can go on sale"
        case _ => ". Repay before the bond matures: one block late and your collateral can go on sale" }),
      s"if unpaid, your collateral is sold in parts until ${owedText(loan.repayment, m)} is raised for the lender, and you get back the rest, as collateral or in $m. " +
        s"At maturity the price of all of it starts at ${Units.percent(saleStart.getOrElse(SalePricing.MinStart))} of the repayment and halves every ${SalePricing.Halving} blocks" +
        (loan.rule match {
          case OracleChoice(r, _) => s"; under the ratio, at ${Units.percent(earlyStart(m, r, loan.collateralTokens))}. You can add collateral before that"
          case MaturityChoice => "" }) + ". Once it is down to what is owed, the lender may also take what is raised and all that is left. " +
        "While it is on sale you can buy everything back for what is owed (`buy-lot`)",
      s"expiry: height ${loan.expiry}; from then anyone may return it to you and keep the ${Fmt.erg(loan.expiryFee)} " +
        "expiry fee, which a fill refunds to you instead") ++ noOracleNotes(m, borrowing = true) ++
      startNotes ++ unpricedNotes(loan) ++ auctionNotes(m, loan.repayment, loan.collateralErg, loan.collateralTokens) ++
      sigUsdNotes(m, loan.collateralTokens) ++ bankNotes(m, loan.collateralTokens, refuse = true) ++ coverNotes ++ termNotes :+
      "Output 0 is the order. Cancel it any time before it is filled with `cancel-order <its box id>`."
    val priceNotes = line.toSeq.map { l =>
      val rate = if (l.fixed) s"${Units.percent(l.startBps)} simple yield per 262800 blocks"
        else s"a simple yield per 262800 blocks moving in a straight line from ${Units.percent(l.startBps)} now to " +
          s"${Units.percent(l.endBps)} at height ${l.end}"
      s"PricedOrder: principal at $rate, never under the principal floor; fees excluded, so quote a little above " +
        "a lend offer's yield to leave room for its batcher fee"
    } ++ borrowCurve.toSeq.flatMap { cv =>
      val (lo, hi) = loan.schedule match { case MaturityWindow(a, b) => (a, b); case _ => (0L, 0L) }
      def quote(d: Long): String = Units.amount(cv.price(loan.repayment, d).max(BigInt(loan.principal)).toLong, m)
      Seq(s"PricedOrder with CurveOrder_Pricing: you pay at most ${cv.describe} (simple yield per 262800 blocks), " +
        "never under the principal floor; fees excluded",
        s"principal you receive: ${quote(lo)} at the shortest maturity ($lo blocks), ${quote(hi)} at the longest ($hi blocks); " +
          s"you repay ${Units.amount(loan.repayment, m)} either way")
    }
    prepare("Create order", plan(Seq.empty, Seq(order)), notes ++ priceNotes)
  }

  /**
   * Where a sale at maturity should start, when the borrower does not say: at twice what the collateral is worth, between 300%
   * and 600%, since one buyer may take everything at the start price. None leaves the rule its 300%. Only an oracle gives that
   * worth: where none does, the borrower is told to set the price. Nothing is read when the loan needs no sale.
   */
  private def startPrice(loan: StdLoan): (Option[Long], Seq[String]) = {
    val m = loan.market
    val hint = s"WARNING: if your collateral is worth over 150% of the repayment, raise --auction-opening (now ${Units.percent(SalePricing.MinStart)}): " +
      "one buyer may take all of it at that price"
    if (!needsBuyer(m, loan.repayment, loan.collateralErg, loan.collateralTokens)) (loan.auctionOpening, Seq.empty)
    else if (!m.hasOracle) (loan.auctionOpening, if (loan.auctionOpening.isEmpty) Seq(hint) else Seq.empty)
    else {
      val worth = Try(oracle()).toOption.flatten.flatMap(o => coverOf(m, loan.collateralErg, loan.collateralTokens, loan.repayment, o.price))
        .map { case (c, d) => (c * 10000 / d).min(BigInt(Long.MaxValue)).toLong }
      val start = loan.auctionOpening.orElse(worth.map(w => (BigInt(w) * 2).min(BigInt(SalePricing.MaxStart)).toLong).filter(_ > SalePricing.MinStart))
      val low = worth.filter(_ > start.getOrElse(SalePricing.MinStart)).map(w => s"WARNING: your collateral is worth ${Units.percent(w)} of the repayment, and a sale at " +
        s"maturity starts at ${Units.percent(start.getOrElse(SalePricing.MinStart))}: one buyer may take all of it at that price")
      (start, if (worth.isEmpty && loan.auctionOpening.isEmpty) Seq(hint) else low.toSeq)
    }
  }

  /** What tokens no oracle prices mean for a loan that an oracle watches, and what an NFT among them means for any loan. */
  private def unpricedNotes(loan: StdLoan): Seq[String] = {
    val foreign = loan.collateralTokens.filterNot(t => loan.market.token.contains(t.id))
    (if (loan.market.hasOracle && foreign.exists(_.id != Market.SigUsdId)) Seq("NOTE: unpriced tokens don't count toward your ratio or sale price") else Seq.empty) ++
      (if (foreign.exists(_.amount == 1L)) Seq("WARNING: an NFT sells only as a whole. You may get much less than it is worth") else Seq.empty) ++
      (loan.rule match {
        case OracleChoice(r, _) if loan.market == Market.SigUsd && r < SigUsdComfort =>
          Seq(s"WARNING: SigUSD often trades above $$1, so a loan in it is better with a ratio of at least ${Units.percent(SigUsdComfort)}")
        case _ => Seq.empty
      })
  }

  /**
   * zcs1's cover check for a new oracle order, at the confirmed oracle price. With a fill guard (`fill`), the
   * contract itself refuses a fill under that ratio, so the notes say at what ERG price the order stops filling
   * and warn when it cannot fill now. Without one, an order already below its own ratio is refused unless
   * `allow`: a fill would start a bond whose collateral anyone could put on sale at once.
   * Without a readable oracle nothing is checked, and a note says so.
   */
  private def orderCover(m: Market, collateralErg: Long, collateral: Seq[Token], repayment: Long, ratio: Long,
                         fill: Option[Long], allow: Boolean): Seq[String] = {
    val line = fill.getOrElse(ratio)
    val crossing = crossingPrice(m, collateralErg, collateral, repayment, line).map { case (p, higher) =>
      val side = if (higher) "falls under" else "rises above"
      if (fill.isDefined) s"so it cannot be filled once ERG $side ${usdPerErg(p)}"
      else s"a fill starts a bond that can be liquidated at once if ERG $side ${usdPerErg(p)}, so the order is safe to " +
        "leave open only while the price stays clear of that (a fill guard, the default, would stop such a fill)"
    }
    val guardNote = fill.map(f => s"fill guard: a fill must leave collateral worth at least ${Units.percent(f)} of " +
      "the repayment at a fresh oracle price, which the order's contract checks").toSeq
    guardNote ++ crossing ++ (Try(oracle()).toOption.flatten match {
      case None => Seq("the USD oracle pool could not be read, so the order's cover now was not checked")
      case Some(o) =>
        val (c, d) = coverOf(m, collateralErg, collateral, repayment, o.price).getOrElse(fail("the oracle price is unusable"))
        val now = Units.percent((c * 10000 / d).min(BigInt(Long.MaxValue)).toLong)
        val below = c * 10000 < d * ratio
        if (fill.isEmpty && below && !allow)
          fail(s"at the oracle price (ERG at ${usdPerErg(o.price)}) the collateral is $now of the repayment, already under " +
            s"the order's ${Units.percent(ratio)} ratio: a fill would start a bond anyone could liquidate at once, " +
            "which puts your collateral on sale for the debt and a 10% charge. Add collateral, keep the fill guard, or pass --allow-liquidatable")
        Seq(s"cover now: $now of the repayment at ERG ${usdPerErg(o.price)}" +
          (if (below && fill.isEmpty) s", UNDER its ${Units.percent(ratio)} ratio (--allow-liquidatable)" else "")) ++
          fill.filter(f => c * 10000 < d * f).map(f => s"WARNING: at this price the fill guard refuses every fill: " +
            s"the order waits until the price recovers to ${Units.percent(f)} cover, or you cancel it").toSeq
    })
  }

  /**
   * Why the order's fill guard would refuse a fill of `bond` now, or None when it has none or would pass: the
   * guard must be the standard one for the order's market, its terms whole, and the confirmed oracle fresh
   * enough for the order's rule with the bond's cover at least the guard's ratio.
   */
  private[standard] def guardRefusal(order: StdOrder, bond: StdBond, oracle: Option[OracleState]): Option[String] =
    order.guardHash.flatMap { hash =>
      val at = height.toLong + 1L
      val p = order.payload
      if (!protocol.isFillGuard(hash, order.market)) Some("the order names a fill guard this client does not know")
      else if (p.size < 3 || p(0) <= 0L || p(2) < p(0) || p(1) < 1L || p(1) > 100000L)
        Some("the order's fill guard terms are malformed, so no fill can pass it; its borrower can only cancel it")
      else oracle match {
        case None => Some("a guarded order fills only with the USD oracle pool as a data input, and the node's index " +
          "has no single pool box")
        case Some(o) if at - o.created > p(1) => Some(s"the oracle price is older than the order's ${p(1)} blocks")
        case Some(o) if !protocol.cover(bond, o.price).exists { case (c, d) => c * 10000 >= d * p(2) } =>
          Some(s"the bond would start at ${protocol.ratioBps(bond, o.price).fold("?")(Units.percent)} of its " +
            s"repayment, under the order's ${Units.percent(p(2))} fill guard")
        case _ => None
      }
    }

  /** Fill witnesses in ascending order: optional guard in var 1, mandatory priced-order policy in var 2. */
  private[standard] def orderInput(order: StdOrder): InputUTXO = {
    val guarded = if (order.guardHash.isEmpty) order.box
      else order.box.withCtxVar(1.toByte, bytesValue(protocol.market(order.market).fillGuard.valueBytes))
    if (order.priced) guarded.withCtxVar(2.toByte, bytesValue(protocol.orderPricingOf(order).valueBytes)) else guarded
  }

  /**
   * zcs1: no fill or purchase leaves a bond below its own oracle ratio, which anyone could liquidate at once. It
   * refuses one at the confirmed oracle price unless `allow`, saying `why` and what to do `instead`, and otherwise
   * notes the cover. A bond without the oracle rule, or a client without a readable oracle, is not checked.
   */
  private[standard] def coverCheck(bond: StdBond, allow: Boolean, why: String, instead: String): Seq[String] =
    protocol.ownRatio(bond).toSeq.flatMap { ratio =>
      Try(oracle()).toOption.flatten match {
        case None => Seq("the USD oracle pool could not be read, so the bond's cover was not checked")
        case Some(o) =>
          val now = protocol.ratioBps(bond, o.price).fold("?")(Units.percent)
          val below = protocol.belowOwnRatio(bond, o.price)
          if (below && !allow)
            fail(s"$why at $now of its repayment, under its own ${Units.percent(ratio)} ratio at the oracle price: anyone " +
              s"could liquidate it at once, which puts its collateral on sale. $instead; --allow-liquidatable overrides")
          Seq(s"cover: $now of the repayment at ERG ${usdPerErg(o.price)}; its ratio is ${Units.percent(ratio)}" +
            (if (below) " (UNDER it: liquidatable now)" else ""))
      }
    }

  /** Take the collateral back, authorized by a box at the borrower address. */
  def cancelOrder(orderId: String): Prepared = {
    val order = protocol.asOrder(unspent(orderId)).getOrElse(fail(s"$orderId is not a ZC Standard order"))
    prepare(s"Cancel order $orderId", sweep(Seq(order.box, walletBoxAt(order.borrowerHash, "borrower"))))
  }

  /**
   * From the order's expiry on, anyone may return it to its borrower, tagged with its id, and keep the
   * expiry fee less the miner fee.
   */
  def refundOrder(orderId: String): Prepared = {
    val order = protocol.asOrder(unspent(orderId)).getOrElse(fail(s"$orderId is not a ZC Standard order"))
    packed(s"Refund order $orderId", Seq(orderRefund(order)))
  }

  /**
   * The order is INPUTS(0), so the fill mints the bond asset: 1 unit to this wallet at OUTPUTS(0), with EIP-4
   * metadata, and 2 locked in the bond at OUTPUTS(1). The principal and the unused expiry fee go to the
   * borrower at OUTPUTS(2). This wallet funds the principal and the lender's liquidation fee reserve.
   */
  def fillOrder(orderId: String, feeReserve: Long, allowLiquidatable: Boolean = false,
                chosenMaturity: Option[Long] = None): Prepared = {
    if (feeReserve < 0L) fail("the fee reserve cannot be negative")
    val original = protocol.asOrder(unspent(orderId)).getOrElse(fail(s"$orderId is not a ZC Standard order"))
    checkOrder(original, chosenMaturity)
    val order = resolveOrder(original, height.toLong, chosenMaturity)
    val m = order.market
    val rule = protocol.ruleOf(order.liqHash)
      .getOrElse(fail("the order names a liquidation expression this client does not know"))
    rule match {
      case OracleRatio(_) if !m.hasOracle =>
        fail(s"the order names the oracle rule, but no oracle prices $m: the bond could only be liquidated from maturity, " +
          "whatever ratio the order shows, so this client does not fill it")
      case OracleRatio(_) if oracleTerms(m, order.payload).isEmpty =>
        fail("the order's oracle rule has no ratio or oracle age it accepts, so it could never liquidate before maturity")
      case _ =>
    }
    val start = height.toLong
    val maturity = orderMaturity(order, start, chosenMaturity)
    val prospect = prospective(order, start, maturity, feeReserve)
    // A guarded order's contract reads the confirmed oracle as a data input; refuse here what it would refuse.
    val guardOracle = if (order.guardHash.isEmpty) None else Try(oracle()).toOption.flatten.map(readableOracle)
    guardRefusal(order, prospect, guardOracle).foreach(r => fail(s"the order's fill guard refuses this fill: $r"))
    val coverNotes = coverCheck(prospect, allowLiquidatable, "the bond would start",
      "Wait for the price or for the borrower to cancel") ++
      order.fillRatio.map(f => s"the order's fill guard (at least ${Units.percent(f)}) runs in this fill").toSeq ++
      reserveNote(prospect) ++ defaultNotes(prospect) ++ noOracleNotes(m, borrowing = false) ++ auctionNotes(prospect) ++
      sigUsdNotes(m, order.collateral) ++ bankNotes(m, order.collateral, refuse = false)
    val borrower = fillBorrower(order)
    val asset = order.box.id

    val unit = UTXO(Contract(myTree), MinBox, Seq(Token(asset, 1L)), bondMetadata(order, rule, start, maturity))
    // The order pins the bond's creation height to its start: the recollateralize wait counts from it.
    val bond = UTXO(protocol.loan(m).bond, addAmount(order.collateralErg, feeReserve),
      Token(asset, 2L) +: order.collateral,
      Seq(bytesValue(asset.getBytes), bytesValue(order.borrowerHash), longsValue(order.terms: _*),
        tokensValue(order.principalTokens), bytesValue(order.liqHash), longsValue(feeReserve, start, maturity)),
      Some(start.toInt))
    val principal = UTXO(Contract(borrower), addAmount(order.expiryFee, order.principalErg), order.principalTokens,
      Seq(bytesValue(order.box.id.getBytes)))

    val windowNote = protocol.orderWindow(order).toSeq.map { case (lo, hi) =>
      s"window order: you chose maturity $maturity (${maturity - start} blocks) from ${start + lo} to ${start + hi}" +
        (if (chosenMaturity.isEmpty) "; zcs1's default, the earliest grid height in it, else its shortest (--maturity <height> picks another)" else "")
    }
    val notes = Seq(
      s"lend: ${Units.amount(order.principal, m)}; repaid ${Units.amount(order.repayment, m)} by height $maturity " +
        s"(${maturity - height} blocks)",
      s"collateral: ${Fmt.contents(order.collateralErg, order.collateral)}; liquidation: ${describeRule(rule, order.payload, m)}",
      s"You also fund a ${Fmt.erg(feeReserve)} liquidation fee reserve: it pays whoever liquidates, and goes to " +
        "the vault on repayment.",
      s"Your bond asset is $asset. Claim the bond's payout with `claim $asset`.") ++ windowNote ++ coverNotes
    prepare(s"Fill order $orderId", plan(Seq(orderInput(order)), Seq(unit, bond, principal), minted = Some(asset),
      dataInputs = guardOracle.map(_.box).toSeq), notes)
  }

  /** What a lender is owed after a default, in words. */
  private[standard] def owedText(repayment: Long, m: Market): String = {
    val owed = debtOf(repayment)
    val rounded = if (BigInt(repayment) * SalePricing.ChargeBps % 10000 == 0) "" else ", rounded up"
    if (owed.isValidLong) s"${Units.amount(owed.toLong, m)} (the repayment and a 10% charge$rounded)" else "the repayment and a 10% charge"
  }

  /** What a lender, or whoever buys their claim, gets when the loan is not repaid. */
  private[standard] def defaultNotes(b: StdBond): Seq[String] =
    if (!needsBuyer(b.market, b.repayment, b.collateralErg, b.collateral)) Seq.empty
    else Seq(s"if unpaid: ${owedText(b.repayment, b.market)} from the sale of the collateral, or what it raised and the collateral that is left")

  /** What each side of a loan in a market without an oracle must know (docs/ZC_STANDARD_OFFCHAIN.md). Empty in the others. */
  private[standard] def noOracleNotes(m: Market, borrowing: Boolean): Seq[String] =
    if (m.hasOracle) Seq.empty
    else if (borrowing) Seq(
      s"WARNING: you must hold $m again before maturity to repay. It may be costly or impossible to find by then, and a loan " +
        "not repaid costs you the collateral: you get back only what its sale leaves, and nothing if no buyer comes",
      s"WARNING: a use that locks the $m you borrow, such as a permit, must release it before maturity")
    else Seq(
      s"WARNING: no oracle prices $m. A fall in the collateral's price never triggers a liquidation, so your protection is " +
        "the collateral as it stands now, and this client cannot tell you what it is worth",
      s"WARNING: if nobody buys the collateral after a default, you get it instead of $m")

  /** A warning when the lender's fee reserve is worth more than lend offers and series accept: it comes off the charge a default brings. */
  private def reserveNote(bond: StdBond): Seq[String] = {
    if (!bond.market.hasOracle) return if (bond.feeReserve <= 0L) Seq.empty else Seq(s"whoever liquidates keeps the " +
      s"${Fmt.erg(bond.feeReserve)} fee reserve. Check that it is worth much less than the 10% charge, which this client cannot measure in ${bond.market}")
    val price = if (bond.market.token.isEmpty) Some(1L) else Try(oracle()).toOption.flatten.map(_.price)
    if (!price.exists(protocol.reserveOverLimit(bond, _))) Seq.empty
    else Seq(s"WARNING: the ${Fmt.erg(bond.feeReserve)} fee reserve is worth more than 5% of this loan's repayment. Whoever liquidates " +
      "keeps the reserve, so it comes off the 10% charge a default brings you. Lend offers and series refuse such a bond")
  }

  /** A new bond unit's zcs1 metadata, as EIP-4 registers, from the order and the fill's heights. */
  private[standard] def bondMetadata(order: StdOrder, rule: LiquidationRule, start: Long, maturity: Long): Seq[ErgoValue[_]] =
    StandardMetadata.bond(StandardMetadata.BondFacts(order.market, order.box.id, order.principal, order.repayment,
      start, maturity, StandardMetadata.ruleText(Some(rule), order.payload, order.liqHash))).map(utf8Value)

  /** The fill's own checks, so a lender learns why before the node refuses. */
  private[standard] def checkOrder(o: StdOrder, chosenMaturity: Option[Long] = None): Unit = {
    if (o.window) {
      if (!o.priced || !protocol.curveOrder(o))
        fail("the window order is not priced by CurveOrder_Pricing, the one expression that prices every maturity in " +
          "a window, so this client does not fill it")
      val (lo, hi) = protocol.orderWindow(o).getOrElse(fail("the window order has no maximum duration"))
      if (lo < 30L || hi < lo) fail(s"the window order's window, $lo to $hi blocks, is malformed: no fill can pass it")
    } else if (o.priced && protocol.curveOrder(o) && o.pricingTerms.isEmpty)
      fail("the curve order has no pricing terms")
    if (o.priced) {
      val policies = bytesListReg(o.box, 8).getOrElse(Seq.empty)
      if (policies.size != 2 || policies.head.length != 32 ||
        (policies(1).nonEmpty && policies(1).length != 32) || o.pricingTerms.size > 64)
        fail("the priced order has malformed policy commitments")
      orderPrincipal(o, height.toLong + QuoteBlocks, height.toLong, chosenMaturity)
    }
    val oneAsset = o.market.token match {
      case None => o.principalTokens.isEmpty && o.principalErg > 0L && o.ergFloor <= o.repayment
      case Some(id) => o.principalTokens.map(_.id) == Seq(id) && o.principalErg <= MinBox && o.ergFloor <= MinBox
    }
    if (!oneAsset) fail(s"the order does not lend and repay in ${o.market} alone, so it cannot be filled")
    if (o.repayment <= 0L || o.ergFloor <= 0L || o.principalErg < 0L) fail("the order has invalid amounts")
    if (o.terms(6) != 0L && o.terms(6) != 1L && !(o.terms(6) == 2L && o.priced))
      fail("the order has an unknown maturity mode")
    if (o.expiryFee < MinBatchingFee || o.expiryFee > o.box.value - MinBox) fail("the order's expiry fee is out of bounds")
    if (repeatsToken(o.collateral)) fail("the order's collateral lists a token twice, which this client cannot sign for, so it could " +
      "not settle the loan: it does not fill the order")
    if (o.collateral.size > MaxCollateralTokens) fail(s"the order carries ${o.collateral.size} collateral tokens, over the $MaxCollateralTokens the order contract allows")
    if (height.toLong + 1L >= o.expiry) fail(s"the order expired at height ${o.expiry}")
    if (o.onClose && o.terms(3) < 30L) fail("the order's duration is under the 30-block minimum")
    if (o.terms(6) == 0L && o.terms(3) <= height.toLong + 2L) fail(s"the order matures at ${o.terms(3)}, too close to fill")
  }

  /** Every vault box holding the asset's reserve, claimed at once with the unit; all of the asset is burned. */
  def claim(assetId: String): Prepared = {
    val asset = Try(ErgoId.create(assetId)).getOrElse(fail(s"$assetId is not a token id"))
    val settled = settlementsOf(asset)
    if (settled.isEmpty) fail(s"no vault box holds $assetId: its bond has not been repaid or liquidated yet")
    val unit = walletBoxes.find(_.tokens.exists(_.id == asset)).getOrElse(fail(s"this wallet does not hold bond asset $assetId"))
    val burned = settled.map(_.box.tokens.head.amount).sum + unit.tokens.filter(_.id == asset).map(_.amount).sum
    prepare(s"Claim bond asset $assetId", sweep(settled.map(collecting) :+ unit, burn = Seq(Token(asset, burned))),
      Seq(s"Claims ${settled.size} vault box(es) holding " +
        s"${Fmt.contents(settled.map(_.box.value).sum, settled.flatMap(_.proceeds))}" +
        (if (settled.exists(_.liquidated)) " (liquidated)" else " (repaid)") + s", and burns all $burned units.") ++
        settled.flatMap(_.sale).map(s => s"this ends the sale: ${raisedText(s)}, and you take the collateral that is left with it. " +
          "Without a claim it stays on sale at that price"))
  }

  // ═══ BORROWER: REPAY AND RECOLLATERALIZE ══════════════════════════════════

  /**
   * The repayment to the vault with the bond's reserve, tagged R4 = bond id and R5 = 0, and the collateral
   * back to the borrower, tagged too. Anyone may repay. With `fromCollateral`, the borrower's co-spend lets
   * the return keep back up to the repayment of the repayment asset, so the collateral pays it.
   */
  def repay(bondId: String, fromCollateral: Boolean = false): Prepared = {
    val bond = liveBond(bondId)
    val m = bond.market
    if (height.toLong + 1L >= bond.maturity) fail(s"the bond matures at height ${bond.maturity}: repayment is closed")
    val borrower = bondBorrowerTree(bond)

    val tag = Seq(bytesValue(bond.box.id.getBytes), ErgoValue.of(0.toByte))
    val settlement = m.token match {
      case None => UTXO(protocol.contracts.vault, addAmount(bond.feeReserve, bond.repayment), Seq(Token(bond.asset, 2L)), tag)
      case Some(id) => UTXO(protocol.contracts.vault, math.max(MinBox, addAmount(bond.feeReserve, bond.ergFloor)),
        Seq(Token(bond.asset, 2L), Token(id, bond.repayment)), tag)
    }
    val (returned, kept, auth) =
      if (!fromCollateral) ((bond.collateralErg, bond.collateral), 0L, Seq.empty[InputUTXO])
      else {
        val held = bond.heldRepaymentAsset
        val minReturnErg = minBoxValue(UTXO(Contract(borrower), MinBox, bond.collateral, Seq(bytesValue(bond.box.id.getBytes))))
        val k = m.token match {
          case None => math.min(bond.repayment, bond.collateralErg - minReturnErg)
          case Some(_) => math.min(bond.repayment, held)
        }
        if (k <= 0L) fail(s"the bond's collateral holds no ${m} it can repay from")
        val back = m.token match {
          case None => (bond.collateralErg - k, bond.collateral)
          case Some(id) => (bond.collateralErg, bond.collateral.flatMap(t =>
            if (t.id != id) Some(t) else if (t.amount > k) Some(Token(id, t.amount - k)) else None))
        }
        (back, k, Seq(walletBoxAt(bond.borrowerHash, "borrower")))
      }
    val collateralBase = UTXO(Contract(borrower), math.max(returned._1, MinBox), returned._2, Seq(bytesValue(bond.box.id.getBytes)))
    val collateral = collateralBase.setValue(math.max(returned._1, minBoxValue(collateralBase)))

    val notes = Seq(
      s"repay: ${Units.amount(bond.repayment, m)} into the vault, for the holder of ${bond.asset}",
      if (kept > 0L) s"from collateral: ${Units.amount(kept, m)}; you bring the other ${Units.amount(bond.repayment - kept, m)}"
      else "from collateral: nothing (add --from-collateral to repay from the bond's own " + m + ")",
      s"lender fee reserve to the vault: ${Fmt.erg(bond.feeReserve)}",
      s"collateral back: ${Fmt.contents(returned._1, returned._2)}" +
        (if (isWalletHash(hashOf(borrower))) " to this wallet" else s" to ${addressOf(borrower)}"),
      s"maturity: height ${bond.maturity} (${bond.maturity - height} blocks left)")
    val input = bond.box.withCtxVar(1.toByte, intValue(0)).withCtxVar(2.toByte, intValue(1))
    prepare(s"Repay bond $bondId", plan(input +: auth, Seq(settlement, collateral)), notes)
  }

  /**
   * Add collateral before maturity, at most once per 60 blocks: more ERG, more of a held token, or, for a
   * token bond holding none of it, its repayment token appended last. Needs the borrower's co-spend. The
   * successor keeps every register and is stamped with the current height, which restarts the wait.
   */
  def recollateralize(bondId: String, addErg: Long, addTokens: Seq[Token]): Prepared = {
    val bond = liveBond(bondId)
    if (addErg < 0L) fail("cannot add a negative amount")
    if (addErg == 0L && addTokens.isEmpty) fail("add something: --add-erg <ERG> or --add-token <token id>:<amount>")
    if (addTokens.map(_.id).distinct.size != addTokens.size) fail("list each added token once")
    if (height.toLong + 1L >= bond.maturity) fail(s"the bond matures at height ${bond.maturity}: it can no longer take collateral")
    if (height.toLong < bond.recollateralizableFrom)
      fail(s"the bond last moved at height ${bond.movedAt}; it can take collateral again from height ${bond.recollateralizableFrom}")

    val held = bond.collateral.map(_.id).toSet
    val appended = addTokens.filterNot(t => held.contains(t.id))
    appended.foreach { t =>
      if (!bond.market.token.contains(t.id))
        fail(s"the bond does not hold ${t.id}: it only takes more of its own tokens, or its repayment token")
    }
    if (bond.collateral.size + appended.size > MaxCollateralTokens)
      fail(s"the bond already holds ${bond.collateral.size} collateral tokens, and no lend offer takes one with over $MaxCollateralTokens: add ERG, or " +
        "more of a token it holds")
    val grown = bond.box.tokens.map(t => addTokens.find(_.id == t.id).fold(t)(a => Token(t.id, addAmount(t.amount, a.amount))))
    val successor = UTXO(bond.box.contract, addAmount(bond.box.value, addErg), grown ++ appended,
      bond.box.registers, Some(height))

    val notes = Seq(
      s"adds: ${Fmt.contents(addErg, addTokens)}",
      s"collateral after: ${Fmt.contents(successor.value - bond.feeReserve, successor.tokens.drop(1))}",
      s"the bond can take collateral again from height ${height + RecollateralizeWait}")
    val input = bond.box.withCtxVar(3.toByte, intValue(0))
    prepare(s"Recollateralize bond $bondId",
      plan(Seq(input, walletBoxAt(bond.borrowerHash, "borrower")), Seq(successor)), notes)
  }

  /**
   * Close a live bond at any height by burning all 3 units: the bond's 2-unit reserve and the circulating unit
   * this wallet holds. Needs a borrower-script co-spend (satisfied by the unit box itself when held at the
   * borrower address) and returns the collateral and lender fee reserve directly, skipping the vault.
   */
  def extinguish(bondId: String): Prepared = {
    val bond = liveBond(bondId)
    val unit = walletBoxes.find(_.tokens.exists(_.id == bond.asset))
      .getOrElse(fail(s"this wallet does not hold bond asset ${bond.asset}"))
    val auth = if (hashOf(unit.input.getErgoTree).sameElements(bond.borrowerHash)) Seq.empty
      else Seq(walletBoxAt(bond.borrowerHash, "borrower"))
    val burned = bond.box.tokens.head.amount + unit.tokens.filter(_.id == bond.asset).map(_.amount).sum
    prepare(s"Extinguish bond $bondId", sweep(bond.box +: unit +: auth, burn = Seq(Token(bond.asset, burned))),
      Seq(s"burns all $burned units of ${bond.asset} directly on the bond (skipping the vault)",
        s"returns ${Fmt.contents(bond.box.value, bond.collateral)} (including the ${Fmt.erg(bond.feeReserve)} fee reserve)"))
  }

  // ═══ EXECUTOR ═════════════════════════════════════════════════════════════

  /**
   * Liquidate bonds in one batch: put their collateral on sale, or settle those that need no buyer. Each runs its rule from
   * context var 0 and names its vault output in var 1.
   * An oracle-rule bond before maturity reads the oracle pool as a data input. This wallet keeps the fee
   * reserves, less the miner fee.
   */
  def liquidate(bondIds: Seq[String]): Prepared = {
    if (bondIds.isEmpty) fail("name at least one bond box id")
    val pieces = bondIds.distinct.map(id => liquidation(liveBond(id)))
    packed(s"Liquidate ${pieces.size} bond(s)", pieces)
  }

  // ═══ HELPERS ══════════════════════════════════════════════════════════════

  private[standard] def liveBond(bondId: String): StdBond =
    protocol.asBond(unspent(bondId)).getOrElse(fail(s"$bondId is not a live ZC Standard bond"))

  private[standard] def borrowerTree(hash: Array[Byte], box: InputUTXO): ErgoTree = scriptOf(hash, box, "borrower")

  /**
   * A bond's borrower script: disclosed by the transaction that made the bond box (zcs1), or else found in the fill
   * that minted the bond asset, which paid the principal to it. A paid refresh is open to anyone, zcs1 client or not,
   * so a refreshed bond's own creating transaction may disclose nothing; the fill always can.
   */
  private[standard] def bondBorrowerTree(b: StdBond): ErgoTree =
    treeFor(b.borrowerHash, b.box, Seq.empty).orElse {
      val fill = node.boxById(b.asset.toString).flatMap(NodeJson.spentBy).flatMap(node.transactionById)
      val found = fill.toSeq.flatMap(NodeJson.transactionTrees).find(t => hashOf(t).sameElements(b.borrowerHash))
      found.foreach(scripts.add)
      found
    }.getOrElse(fail(s"cannot find bond ${b.box.id}'s borrower script: neither the box's creating transaction nor " +
      s"the fill that minted ${b.asset} carries it"))

  /** The script a fill of `o` pays, refused when it is longer than the order's contract accepts. */
  private[standard] def fillBorrower(o: StdOrder): ErgoTree = {
    val tree = borrowerTree(o.borrowerHash, o.box)
    if (tree.bytes.length > protocol.longestBorrower(o.market)) fail(longScript(tree.bytes.length, o.market))
    tree
  }

  private def longScript(bytes: Int, m: Market): String = s"the borrower's script is $bytes bytes, over the " +
    s"${protocol.longestBorrower(m)} a loan in $m allows: a longer one could leave no room to return its collateral"

  private[standard] def ownerTree(hash: Array[Byte], box: InputUTXO, who: String): ErgoTree = scriptOf(hash, box, who)

  /**
   * The script a box names by hash, found as zcs1 script disclosure promises: in one lookup of the
   * transaction that created the box (see `treeFor`). A box that does not disclose it cannot be served by
   * anyone but `who`, whose own wallet knows it.
   */
  private[standard] def scriptOf(hash: Array[Byte], box: InputUTXO, who: String): ErgoTree =
    treeFor(hash, box, Seq.empty).getOrElse(fail(s"box ${box.id} does not disclose its $who's script (zcs1 script " +
      s"disclosure): its creating transaction neither carries it in context variable ${DisclosureVar.toInt} nor " +
      s"spends from or pays to it, so only the $who can act on it"))

  /** Whether `box` discloses the script `hash` names, so a batcher can serve it. */
  private[standard] def discloses(hash: Array[Byte], box: InputUTXO): Boolean =
    Try(treeFor(hash, box, Seq.empty)).toOption.flatten.isDefined

  def describeRule(rule: LiquidationRule, payload: Seq[Long], m: Market): String = rule match {
    case OracleRatio(_) if !m.hasOracle => s"on sale from maturity only: its oracle rule has no price for $m"
    case AtMaturity(_) => "on sale from maturity"
    case OracleRatio(_) => oracleTerms(m, payload).fold("oracle rule without terms it accepts: on sale from maturity only") { case (ratio, age) =>
      s"on sale below ${Units.percent(ratio)} at an oracle price at most $age blocks old, or from maturity"
    }
  }
}

/** Amounts in a market's own unit, with its decimals: 9 for ERG, 2 for SigUSD, none for SigRSV. */
object Units {
  def decimals(m: Market): Int = m.decimals

  def amount(raw: Long, m: Market): String =
    (BigDecimal(raw) / BigDecimal(10).pow(decimals(m))).bigDecimal.stripTrailingZeros.toPlainString + " " + m.name

  /** Parse "12.5" as raw units of the market, refusing more decimals than it has. */
  def parse(s: String, m: Market, what: String): Long = {
    val raw = Try(BigDecimal(s) * BigDecimal(10).pow(decimals(m))).getOrElse(throw CliError(s"$what: $s is not an amount"))
    if (!raw.isWhole || raw <= 0) throw CliError(s"$what: $s is not a positive ${m.name} amount with at most ${decimals(m)} decimals")
    Try(raw.toLongExact).getOrElse(throw CliError(s"$what: $s is too large"))
  }

  def percent(bps: Long): String = (BigDecimal(bps) / 100).bigDecimal.stripTrailingZeros.toPlainString + "%"
}
