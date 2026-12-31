package org.lithosprotocol.sigmafi
package standard

import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.app._
import org.ergoplatform.sdk.ErgoId
import scorex.util.encode.Base16
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

import scala.util.Try

/** Shares a lend offer asks for its bond units: minted by a batcher into this owner's wallet. */
case class OfferDelivery(terms: ShareTerms)

/**
 * A lender's yield-curve bid. `capital` and `minPrice` are raw units of the market's asset; `fees` is the nanoERG
 * a token offer carries for batcher fees and box minimums (an ERG offer pays them from its capital). `yieldBps`
 * is the minimum yield at every maturity; `curve` adds up to 20 (yield bps, blocks left) points, interpolated
 * in straight lines. `auctionExpiry` bounds how long a Dutch-pair share's unsold auction can hold its holders.
 * `pooledUnits` lets it buy units of series pools too.
 */
case class OfferSpec(market: Market, capital: Long, fees: Long, yieldBps: Long, minBlocks: Long, maxBlocks: Long,
                     batcherFee: Long, feeReserve: Long, floorBps: Long, maxAge: Long, expiry: Long, minPrice: Long,
                     auctionFloorBps: Long, auctionExpiry: Long, delivery: Option[OfferDelivery],
                     minFillBps: Long = 100L, batcherBudget: Option[Long] = None, curve: Seq[(Long, Long)] = Seq.empty,
                     pooledUnits: Boolean = true)

/**
 * Lend offers: ZC_Standard_LendOffer with ZC_Standard_ERG_SigUSD_CollateralPolicy. Creating, cancelling and
 * refunding one, and matching it, which any batcher does for the offer's fee: against a standard order (a new
 * bond) or against an ask selling a bond unit, shares of one, or units of a series pool.
 */
trait StandardOffers extends AppBase { self: StandardApp =>

  import StandardProtocol._

  def offers(): Seq[StdOffer] = {
    decoded(nodeApi.unspentByTemplateHash(Base16.encode(protocol.offerTemplateHash))).flatMap(protocol.asOffer)
  }

  // ═══ CREATE, CANCEL, REFUND ═══════════════════════════════════════════════

  def createOffer(s: OfferSpec): Prepared = {
    val m = s.market
    protocol.market(m) // Refuses a market without an oracle before anything else.
    if (s.capital <= 0L) fail("the offer's capital must be positive")
    if (s.yieldBps < 0L) fail("the yield cannot be negative")
    if (s.minBlocks < 1L || s.maxBlocks < s.minBlocks) fail("the maturity window needs 1 <= min blocks <= max blocks")
    if (s.batcherFee < MinBatchingFee) fail(s"the batcher fee must be at least ${Fmt.erg(MinBatchingFee)}")
    if (m.token.isEmpty && s.batcherFee >= s.capital - MinBox)
      fail("on an ERG offer, the batcher fee must leave capital above the 0.001 ERG box minimum")
    if (s.feeReserve < 0L) fail("the fee reserve cannot be negative")
    if (s.floorBps <= 0L) fail("the collateral floor must be positive")
    if (s.maxAge < 1L || s.maxAge > 100000L) fail("the oracle age must be 1 to 100000 blocks")
    if (s.expiry <= height.toLong + 1L) fail("the offer's expiry must be above the current height")
    if (s.minPrice < 1L) fail("the minimum price must be at least 1")
    if (m.token.isDefined && (s.minFillBps < 100L || s.minFillBps > 10000L))
      fail("the minimum fill must be 1% to 100% of the original capital")
    if (s.auctionFloorBps < 0L || s.auctionExpiry < 0L) fail("the auction bounds cannot be negative")
    val curve = YieldCurve(s.yieldBps, s.curve)
    if (s.curve.size > MaxCurvePoints) fail(s"a yield curve has at most $MaxCurvePoints points")
    if (s.curve.exists { case (y, d) => y < 0L || d < 1L }) fail("curve yields cannot be negative, and maturities are at least 1 block")
    if (!curve.ordered) fail("the curve's maturities must strictly increase from point to point")
    // An offer is posted before it knows which bond it buys, so zcs1 metadata here leaves the bond out.
    val standard = s.delivery.map(d => StandardMetadata.shares(m, d.terms.auction, None))
    val (fractional, metadata, mint) = s.delivery match {
      case None => (Seq.empty[Long], textsValue(), Array.empty[Byte])
      case Some(OfferDelivery(t)) =>
        if (t.shares < 1L || t.shares > 1000000000L) fail("the share count must be 1 to 1000000000")
        if (t.pullFee < MinBatchingFee || t.mintFee < MinBatchingFee) fail(s"the pull and mint fees must each be at least ${Fmt.erg(MinBatchingFee)}")
        t.auction.foreach(checkAuction)
        (t.longs, textsValue(t.metadata(standard.get): _*),
          if (t.auction.isDefined) protocol.market(m).dutchMint.hashedPropBytes else protocol.contracts.fractionalMint.hashedPropBytes)
    }
    val budgetTerms = if (m.token.isEmpty) Seq.empty else {
      val spend = BigInt(s.fees) - MinBox - s.batcherFee
      val reward = s.batcherBudget.getOrElse(((BigInt(MinBatchingFee) * 10000L + s.minFillBps - 1L) / s.minFillBps).toLong)
      if (reward <= 0L || spend <= reward || !spend.isValidLong)
        fail("token offer ERG funding must cover the batcher budget, additional box/reserve costs, and the expiry refund")
      Seq(s.capital, spend.toLong, s.minFillBps, reward)
    }
    val terms = Seq(s.yieldBps, s.minBlocks, s.maxBlocks, s.batcherFee, s.feeReserve, s.floorBps, s.expiry,
      s.minPrice, s.maxAge, s.auctionFloorBps, s.auctionExpiry) ++ budgetTerms ++ s.curve.flatMap { case (y, d) => Seq(y, d) }
    val rules = offerRules(protocol.market(m).policy, if (s.pooledUnits) Some(series.market(m).unitClaim) else None)
    val regs = Seq(bytesValue(hashOf(myTree)), longsValue(terms: _*), bytesValue(rules), longsValue(fractional: _*), metadata, bytesValue(mint))
    val offer = m.token match {
      case None => UTXO(protocol.market(m).offer, s.capital, Seq.empty, regs)
      case Some(id) => UTXO(protocol.market(m).offer, s.fees, Seq(Token(id, s.capital)), regs)
    }
    // Check the projected post-fill continuation (which appends 32-byte SELF.id to R6) against consensus limits.
    val projected = offer.withRegNum(6, bytesValue(rules ++ Array.fill(32)(0.toByte)))
    val projectedSize = boxSize(projected)
    if (projectedSize > MaxBoxSize)
      fail(s"the offer's continuation would be $projectedSize bytes, above Ergo's $MaxBoxSize-byte box limit: " +
        "use a shorter share description or fewer curve points")
    val minOfferValue = minBoxValue(projected)
    if (offer.value < minOfferValue)
      fail(s"the offer needs at least ${Fmt.erg(minOfferValue)} to cover its $projectedSize-byte box minimum")
    val offerWarnings =
      (if (m.token.isEmpty && BigInt(s.batcherFee) * 5 >= BigInt(s.capital))
        Seq(s"WARNING: batcher fee ${Fmt.erg(s.batcherFee)} is at least 20% of the offer's ${Fmt.erg(s.capital)} capital " +
          "(and is also paid outright on an expiry refund)")
      else Seq.empty) ++
      (if (s.auctionExpiry > 0L && s.auctionFloorBps == 0L)
        Seq("WARNING: a 0% minimum auction floor admits Selective/Dutch shares with opening = 0%, whose vault never sells what the loan's own sale left")
      else Seq.empty)
    prepare("Create lend offer", plan(Seq.empty, Seq(offer)), Seq(
      s"lend up to ${Units.amount(s.capital, m)} at a simple yield per 262800 blocks of ${curve.describe}, or better",
      s"bonds maturing ${s.minBlocks} to ${s.maxBlocks} blocks after a fill, with the oracle rule at a ratio of at " +
        s"least ${Units.percent(s.floorBps)} and collateral worth that now; minimum price ${Units.amount(s.minPrice, m)}",
      (if (m.token.isEmpty) s"batcher fee ${Fmt.erg(s.batcherFee)} per fill"
       else s"batcher reward budget ${Fmt.erg(budgetTerms(3))}, proportional to the filled capital; " +
         s"minimum fill ${Units.percent(s.minFillBps)} of original capital; total ERG spend budget ${Fmt.erg(budgetTerms(1))}") +
        s"; bond liquidation fee reserve ${Fmt.erg(s.feeReserve)} (exact for new bonds, minimum for secondary buys)",
      if (s.auctionExpiry == 0L) "buys no shares"
      else s"buys Selective or Dutch shares with an auction floor of at least ${Units.percent(s.auctionFloorBps)} and an " +
        s"expiry of at most ${s.auctionExpiry} blocks",
      if (s.pooledUnits) "buys units of series pools on the standard rules, from their deposit cutoff to maturity, by the same yield, term and collateral " +
        "terms, if the pool's own terms are as strict; they come to this wallet, and you redeem them yourself from the pool's maturity. A pool may renew: miss its window and they stay in for one more cycle, within --max-blocks (--no-pooled-units to refuse them)"
      else "buys no units of series pools",
      s.delivery.fold("bond units come to this wallet")(d => s"bond units are delivered into ${d.terms.shares} shares" +
        d.terms.auction.fold(" (plain fractional)")(a => s" (${a.kind})") + s", named '${d.terms.metadata(standard.get).head}'"),
      s"expires at height ${s.expiry}; cancel it any time with `cancel-offer <its box id>`") ++
      offerWarnings ++ s.delivery.toSeq.flatMap(_.terms.departures(standard.get)))
  }

  /** How an offer's share delivery departs from zcs1: its count and its metadata, which omit the bond. */
  def offerMetadataIssues(o: StdOffer): Seq[String] =
    if (!o.delivers) Seq.empty
    else {
      val auction = AuctionTerms.fromLongs(o.fractional.drop(3))
      val standard = StandardMetadata.shares(o.market, auction, None)
      val found = o.metadata.map(StandardMetadata.text)
      (if (o.fractional.head != StandardMetadata.ShareCount)
        Seq(s"it delivers ${o.fractional.head} shares, not zcs1's ${StandardMetadata.ShareCount}") else Seq.empty) ++
        (if (found == standard || found == StandardMetadata.oldShares(o.market, auction, None)) Seq.empty
        else if (found.headOption.contains(standard.head)) Seq("its share description or decimals are not zcs1's")
        else Seq(s"its share name is '${found.headOption.getOrElse("")}', not zcs1's '${standard.head}'"))
    }

  def cancelOffer(offerId: String): Prepared = {
    val o = protocol.asOffer(unspent(offerId)).getOrElse(fail(s"$offerId is not a ZC Standard lend offer"))
    prepare(s"Cancel offer $offerId", sweep(Seq(o.box, walletBoxAt(o.ownerHash, "owner"))))
  }

  /** From an offer's expiry on, anyone returns it to its owner, tagged, and keeps its batcher fee. */
  def refundOffer(offerId: String): Prepared = {
    val o = protocol.asOffer(unspent(offerId)).getOrElse(fail(s"$offerId is not a ZC Standard lend offer"))
    packed(s"Refund offer $offerId", Seq(offerRefund(o)))
  }

  // ═══ THE OFFER'S OWN CHECKS, OFF CHAIN ════════════════════════════════════

  /** Minimum ERG an offer continuation needs under consensus rules (360 nanoERG/byte, at least MinBox). */
  private[standard] def minContinuationErg(o: StdOffer, price: Long): Long = {
    val tokens = o.market.token match {
      case None => Seq.empty[Token]
      case Some(id) => if (o.capital - price > 0L) Seq(Token(id, o.capital - price)) else Seq.empty
    }
    minBoxValue(UTXO(Contract(o.box.input.getErgoTree), MinBox, tokens, o.box.registers)
      .withRegNum(6, bytesValue(o.rules ++ o.box.id.getBytes)))
  }

  /**
   * Why `offer` would refuse paying `price` for `units` of `whole` units of `bond`, or None if it would not:
   * expiry, the maturity window, the minimum price, the yield test, capital, ERG affordability, and the collateral
   * policy at the oracle's price. Checks inclusion across [height + 1, min(height + QuoteBlocks, expiry - 1)] so a
   * match near `minBlocks` or on a downward-sloping curve survives mempool latency.
   */
  def offerRefusal(o: StdOffer, bond: StdBond, price: Long, units: Long, whole: Long,
                   oracle: Option[OracleState], primary: Boolean = false, shares: Boolean = false): Option[String] = {
    val at = height.toLong + 1L
    val c = protocol.market(o.market)
    // What this client can build. An offer outside it is still refunded, but must not claim a source another could take.
    if (!o.policyHash.sameElements(c.policy.hashedValueBytes)) return Some("the offer names a collateral policy this client does not know")
    if (o.delivers && (o.fractional.size < 3 || o.fractional.size > 16)) return Some("the offer's share terms are malformed")
    if (o.delivers && !shares && deliveryMint(o).isEmpty) return Some("the offer delivers into a mint script this client does not know")
    val delivery = if (!o.delivers || shares) BigInt(MinBox) else BigInt(2L * MinBox) + o.fractional(1) + o.fractional(2)
    // A token price travels in a box with its own ERG.
    val carried = if (o.market.token.isEmpty) 0L else if (primary) bond.terms(1) else MinBox
    val rule = protocol.contracts.oracleRule.hashedValueBytes
    lazy val cover = oracle.flatMap(p => protocol.cover(bond, p.price))
    val refused = termsRefusal(o, "bond", bond.market, bond.repayment, bond.maturity, price, units, whole,
      delivery + (if (primary) o.feeReserve else 0L) + carried)
    if (refused.isDefined) refused
    // The offer's policy refuses it, whatever the offer delivers.
    else if (bond.collateral.size > MaxCollateralTokens)
      Some(s"the bond carries ${bond.collateral.size} distinct collateral tokens (over the $MaxCollateralTokens-token " +
        "limit for Dutch/Selective share vaults to pull under Ergo's 4,096-byte box limit)")
    else if (repeatsToken(bond.collateral)) Some("the bond's collateral lists a token twice, which the offer's policy refuses")
    else if (!primary && bond.feeReserve < o.feeReserve)
      Some(s"the bond's liquidation reserve ${Fmt.erg(bond.feeReserve)} is under the offer's ${Fmt.erg(o.feeReserve)}")
    else if (!bond.liqHash.sameElements(rule)) Some("the bond's liquidation rule is not the oracle rule the offer's policy requires")
    else if (bond.payload.size < 2 || bond.payload(0) < o.floorBps || bond.payload(1) < o.maxAge || bond.payload(1) > 100000L)
      Some(s"the bond's own ratio is under ${Units.percent(o.floorBps)} or its oracle age is outside ${o.maxAge} to 100000 blocks")
    else if (oracle.isEmpty) Some("the node's index has no single USD oracle pool box")
    else if (at - oracle.get.created > o.maxAge) Some(s"the oracle price is older than the offer's ${o.maxAge} blocks")
    else if (!cover.exists { case (c, d) => c * 10000 >= d * o.floorBps })
      Some(s"the collateral is at ${protocol.ratioBps(bond, oracle.get.price).fold("?")(Units.percent)}, under the offer's floor")
    // The policy refuses these two as well: the first could go on sale at once, and the second leaves the lender too little of the charge.
    else if (protocol.belowOwnRatio(bond, oracle.get.price))
      Some(s"the bond is at ${protocol.ratioBps(bond, oracle.get.price).fold("?")(Units.percent)}, under its own " +
        s"${Units.percent(bond.payload(0))} ratio, so it could be liquidated at once")
    else if (protocol.reserveOverLimit(bond, oracle.get.price))
      Some(s"the bond's ${Fmt.erg(bond.feeReserve)} fee reserve is worth more than 5% of its " +
        s"${Units.amount(bond.repayment, bond.market)} repayment")
    else None
  }

  /**
   * Why the offer's own terms would refuse paying `price` for `units` of `whole` units of a claim (`what`) on
   * `repayment` at `maturity`. `beside` is the ERG a fill takes besides an ERG price and the batcher's fee.
   */
  private def termsRefusal(o: StdOffer, what: String, market: Market, repayment: Long, maturity: Long, price: Long,
                           units: Long, whole: Long, beside: BigInt): Option[String] = {
    val at = height.toLong + 1L
    val slackAt = math.max(at, math.min(height.toLong + QuoteBlocks, o.expiry - 1L))
    val remaining = maturity - at
    val remainingLate = maturity - slackAt
    val fee = o.fillFee(price)
    val cost = if (o.market.token.isEmpty) BigInt(price) + fee else BigInt(price)
    val ergOut = beside + fee + (if (o.market.token.isEmpty) price else 0L)
    if (at >= o.expiry) Some(s"the offer expired at height ${o.expiry}")
    else if (o.market != market) Some(s"the offer lends in ${o.market}, the $what repays in $market")
    else if (remaining <= 0L || remainingLate < o.terms(1) || remaining > o.terms(2))
      Some(s"the $what matures in $remaining blocks, outside the offer's ${o.terms(1)} to ${o.terms(2)}")
    else if (price <= 0L || price < o.minPrice) Some(s"the price ${Units.amount(price, o.market)} is under the offer's minimum")
    else if (!o.curve.ordered || o.yieldBps < 0L) Some("the offer's yield curve is malformed")
    else if (!cost.isValidLong || cost <= 0) Some("the fill cost is outside the supported amount range")
    else if (!(at to slackAt).forall(h => o.curve.accepts(repayment, units, cost.toLong, whole, maturity - h)))
      Some(s"${Units.amount(price, o.market)} for $units of $whole is under the offer's " +
        s"${Units.percent(o.curve.bpsAt(remaining))} yield at $remaining blocks")
    else if (o.capital < price) Some(s"the offer holds only ${Units.amount(o.capital, o.market)}")
    else if (o.market.token.isEmpty && BigInt(o.box.value) - ergOut < BigInt(minContinuationErg(o, price)))
      Some(s"the offer's ${Fmt.erg(o.box.value)} cannot cover ${Fmt.erg(ergOut.min(BigInt(Long.MaxValue)).toLong)} plus its continuation box minimum")
    else if (o.market.token.isDefined && (o.originalCapital <= 0L || o.capital > o.originalCapital ||
      o.spendBudget <= 0L || o.batcherBudget <= 0L || o.batcherBudget >= o.spendBudget ||
      o.minFillBps < 100L || o.minFillBps > 10000L || o.batcherFee < MinBatchingFee))
      Some("the token offer has invalid original capital or fee-budget terms")
    else if (o.market.token.isDefined && BigInt(price) * 10000L < BigInt(o.originalCapital) * o.minFillBps)
      Some(s"the fill is under ${Units.percent(o.minFillBps)} of the offer's original capital")
    else if (fee < MinBatchingFee) Some("the calculated batcher reward is below 0.002 ERG")
    else if (o.market.token.isDefined && ergOut * o.originalCapital > BigInt(o.spendBudget) * price)
      Some("the fill's fees, box funding and reserve exceed its proportional ERG budget")
    else if (o.market.token.isDefined && BigInt(o.box.value) - ergOut < BigInt(math.max(minContinuationErg(o, price), MinBox + o.batcherFee)))
      Some("the fill would spend the token offer's expiry refund reserve")
    else None
  }

  /**
   * Why `offer` would refuse paying `price` for `units` units of a series, whose `claim` was proven for this offer, or
   * None if it would not. A unit goes straight to the owner, whatever the offer does with a bond unit.
   */
  def unitRefusal(o: StdOffer, claim: UnitClaim, price: Long, units: Long): Option[String] =
    termsRefusal(o, "series", claim.pool.market, claim.repayment, claim.pool.terms.maturity, price, units, claim.pool.supply,
      BigInt(MinBox) + (if (o.market.token.isEmpty) 0L else MinBox))

  /**
   * The spent mint request whose id is `shareId`, which carries the shares' auction terms; None when the node's
   * index has no standard share mint request by that id.
   */
  def shareMintRequest(shareId: ErgoId): Option[StdShareRequest] =
    nodeApi.boxById(shareId.toString).flatMap(j => Try(NodeJson.box(j)).toOption).flatMap(protocol.asShareRequest)

  /**
   * Why offer `o` would refuse shares minted by `req`, or None if it would buy them: it buys only Selective or
   * Dutch shares, only when it buys shares at all, and only with an auction floor and expiry inside its bounds.
   * Both match-offer and the batch scan apply it, so the scan never lists a purchase the offer refuses.
   */
  def shareRefusal(o: StdOffer, req: StdShareRequest): Option[String] =
    if (req.dutch.isEmpty) Some("offers buy shares only from the Selective/Dutch mint: plain fractional shares are paid " +
      "in kind after a liquidation")
    else if (o.terms(10) == 0L) Some("the offer buys no shares")
    else if (req.auction(1) < o.terms(9) || req.auction(3) > o.terms(10))
      Some(s"the shares' auction (floor ${Units.percent(req.auction(1))}, expiry ${req.auction(3)} blocks) is outside " +
        "the offer's bounds")
    else None

  /**
   * zcs1's maturity for filling window order `order` from offer `o`, or None when no maturity suits both. The
   * candidates are the ends of the heights both accept, both curves' breakpoints and the grid heights between:
   * both raw curves are piecewise linear between them (on ERG offers the fixed batcher fee makes net implied yield
   * slightly concave, so this candidate set is a deterministic heuristic). Of the ones the offer accepts,
   * a grid height comes first (bonds then gather on series maturities), then the widest gap between the yield the
   * offer would earn and the yield it requires (the most room for the inclusion height to move), then the shorter.
   * Nothing on chain enforces this: it is how every zcs1 batcher picks the same maturity.
   */
  def windowMaturity(o: StdOffer, order: StdOrder, oracle: Option[OracleState]): Option[Long] = {
    val start = height.toLong
    val at = start + 1L
    val slackAt = math.max(at, math.min(start + QuoteBlocks, o.expiry - 1L))
    (protocol.orderWindow(order), protocol.orderBorrowCurve(order)) match {
      case (Some((lo, hi)), Some(borrow)) =>
        val from = math.max(start + lo, slackAt + o.minBlocks)
        val to = math.min(start + hi, at + o.maxBlocks)
        if (from > to) None
        else {
          def gapAt(m: Long): Option[BigInt] = Try {
            val resolved = resolveOrder(order, start, Some(m))
            val (rate, span) = o.curve.at(m - at)
            impliedYield(o, resolved.repayment, resolved.principal, 1L, 1L, m) - rate * 1000000 / span
          }.toOption
          // On ERG offers, fixed batcherFee makes net implied yield concave inside a piecewise linear segment;
          // a discrete ternary search locates any interior peak between adjacent breakpoints.
          def interiorPeak(a: Long, b: Long): Seq[Long] =
            if (o.market.token.isDefined || b - a < 2L) Seq.empty
            else {
              var l = a
              var r = b
              while (r - l > 2L) {
                val m1 = l + (r - l) / 3L
                val m2 = r - (r - l) / 3L
                val g1 = gapAt(m1)
                val g2 = gapAt(m2)
                if (g1.isDefined && g2.forall(g1.get >= _)) r = m2 else l = m1
              }
              ((l to r): Seq[Long]).filter(m => m > a && m < b)
            }
          val knots = (Seq(from, to) ++ borrow.breakpoints.map(at + _) ++ o.curve.points.map(p => at + p._2))
            .filter(m => m >= from && m <= to).distinct.sorted
          val peaks = knots.sliding(2).flatMap { case Seq(a, b) => interiorPeak(a, b); case _ => Seq.empty }.toSeq
          val candidates = (knots ++ peaks ++ windowGrid(from, to)).filter(m => m >= from && m <= to).distinct
          val feasible: Seq[(Long, BigInt)] = candidates.flatMap { m =>
            Try[Option[(Long, BigInt)]] {
              val resolved = resolveOrder(order, start, Some(m))
              val bond = prospective(resolved, start, m, o.feeReserve)
              if (offerRefusal(o, bond, resolved.principal, 1L, 1L, oracle, primary = true).isEmpty &&
                guardRefusal(resolved, bond, oracle).isEmpty) {
                val (rate, span) = o.curve.at(m - at)
                Some(m -> (impliedYield(o, resolved.repayment, resolved.principal, 1L, 1L, m) - rate * 1000000 / span))
              } else None
            }.toOption.flatten.toSeq
          }
          feasible.sortBy { case (m, gap) => (if (m % MaturityGrid == 0L) 0 else 1, -gap, m) }.headOption.map(_._1)
        }
      case _ => None
    }
  }

  /** The offer's context vars common to every match: 0 its continuation, 1 the policy expression. */
  private def offerInput(o: StdOffer, nextIndex: Int): InputUTXO =
    o.box.withCtxVar(0.toByte, intValue(nextIndex)).withCtxVar(1.toByte, bytesValue(protocol.market(o.market).policy.valueBytes))

  /** The offer after paying `price` and `ergOut`. */
  private def offerRest(o: StdOffer, price: Long, ergOut: Long): UTXO = {
    val tokens = o.market.token match {
      case None => Seq.empty[Token]
      case Some(id) => if (o.capital - price > 0L) Seq(Token(id, o.capital - price)) else Seq.empty
    }
    val value = o.box.value - ergOut
    val base = UTXO(Contract(o.box.input.getErgoTree), MinBox, tokens, o.box.registers)
      .withRegNum(6, bytesValue(o.rules ++ o.box.id.getBytes))
    val size = boxSize(base)
    if (size > MaxBoxSize)
      fail(s"the offer's continuation would be $size bytes, above Ergo's $MaxBoxSize-byte box limit")
    val minKeep = minBoxValue(base)
    if (value < minKeep)
      fail(s"the offer's ${Fmt.erg(o.box.value)} cannot cover ${Fmt.erg(ergOut)} of fees and box minimums " +
        s"(its $size-byte continuation needs at least ${Fmt.erg(minKeep)})")
    base.setValue(value)
  }

  /** The share mint an offer delivers into, by the hash in its R9; None when this client does not know it. */
  private def deliveryMint(o: StdOffer): Option[Contract] =
    Seq(protocol.contracts.fractionalMint, protocol.market(o.market).dutchMint).find(_.hashedPropBytes.sameElements(o.mintHash))

  /** Where the offer sends a bond unit: to its owner, or into the share mint request it names. */
  private def unitDelivery(o: StdOffer, asset: ErgoId, eip4: Seq[org.ergoplatform.appkit.ErgoValue[_]]): (UTXO, Long) = {
    val owner = ownerTree(o.ownerHash, o.box, "offer owner")
    val front = if (eip4.nonEmpty) eip4 else Seq.fill(3)(bytesValue(Array.emptyByteArray))
    if (!o.delivers) (UTXO(Contract(owner), MinBox, Seq(Token(asset, 1L)),
      front :+ bytesValue(o.box.id.getBytes)), MinBox)
    else {
      val mint = deliveryMint(o).getOrElse(fail("the offer delivers into a mint script this client does not know"))
      val funding = 2L * MinBox + o.fractional(1) + o.fractional(2)
      // Registers are dense: R7 to R9 need something in R4 to R6. A fill puts the asset's EIP-4 there; a
      // unit bought from an ask has none, so the shares' own metadata stands in.
      val front = if (eip4.nonEmpty) eip4 else o.metadata.map(bytesValue)
      (UTXO(mint, funding, Seq(Token(asset, 1L)),
        front ++ Seq(bytesValue(o.ownerHash ++ o.box.id.getBytes), longsValue(o.fractional: _*), bytesListValue(o.metadata))), funding)
    }
  }

  private def bytesListValue(items: Seq[Array[Byte]]): org.ergoplatform.appkit.ErgoValue[_] =
    org.ergoplatform.appkit.ErgoValue.of(sigma.Colls.fromArray(items.map(i => sigma.Colls.fromArray(i)).toArray)(
      sigma.collRType(sigma.ByteType)), org.ergoplatform.appkit.ErgoType.collType(org.ergoplatform.appkit.scalaapi.scalaByteType))

  // ═══ MATCHES ══════════════════════════════════════════════════════════════

  /**
   * Fill a standard order from an offer: the order at INPUTS(0) mints the bond asset, the offer pays the
   * principal and the new bond's fee reserve, and this wallet keeps the offer's batcher fee. Outputs: 0 the
   * delivery, 1 the bond, 2 the principal, 3 the offer's continuation.
   */
  def matchOrder(offerId: String, orderId: String, chosenMaturity: Option[Long] = None): Prepared = {
    val o = protocol.asOffer(unspent(offerId)).getOrElse(fail(s"$offerId is not a ZC Standard lend offer"))
    val original = protocol.asOrder(unspent(orderId)).getOrElse(fail(s"$orderId is not a ZC Standard order"))
    checkOrder(original, chosenMaturity)
    val oracle = Try(self.oracle()).toOption.flatten
    val start = height.toLong
    // A window order matches at the maturity given, or else the one zcs1's rule picks for this offer.
    val maturity = if (!original.window) orderMaturity(original, start, chosenMaturity)
      else orderMaturity(original, start, chosenMaturity.orElse(windowMaturity(o, original, oracle))
        .orElse(Some(fail("no maturity in the order's window suits the offer: its window, curve, minimum price or policy refuse every one"))))
    val order = resolveOrder(original, start, Some(maturity))
    val asset = order.box.id
    val bond = prospective(order, start, maturity, o.feeReserve)
    offerRefusal(o, bond, order.principal, 1L, 1L, oracle, primary = true).foreach(r => fail(s"the offer refuses this order: $r"))
    guardRefusal(order, bond, oracle).foreach(r => fail(s"the order's fill guard refuses this fill: $r"))
    oracle.foreach(readableOracle)

    val rule = protocol.ruleOf(order.liqHash).getOrElse(fail("the order names a liquidation expression this client does not know"))
    val (delivery, funding) = unitDelivery(o, asset, bondMetadata(order, rule, start, maturity))
    val bondOut = UTXO(protocol.market(order.market).bond, addAmount(order.collateralErg, o.feeReserve),
      Token(asset, 2L) +: order.collateral,
      Seq(bytesValue(asset.getBytes), bytesValue(order.borrowerHash), longsValue(order.terms: _*),
        tokensValue(order.principalTokens), bytesValue(order.liqHash), longsValue(o.feeReserve, start, maturity)),
      Some(start.toInt))
    val principal = UTXO(Contract(fillBorrower(order)),
      addAmount(order.expiryFee, order.principalErg), order.principalTokens, Seq(bytesValue(order.box.id.getBytes)))
    val fee = o.fillFee(order.principal)
    val ergOut = fee + funding + o.feeReserve + (if (o.market.token.isEmpty) order.principal else order.principalErg)
    val rest = offerRest(o, order.principal, ergOut)
    prepare(s"Match offer $offerId with order $orderId",
      plan(Seq(orderInput(order), offerInput(o, 3)), Seq(delivery, bondOut, principal, rest), minted = Some(asset),
        dataInputs = oracle.map(_.box).toSeq),
      Seq(s"the offer lends ${Units.amount(order.principal, o.market)} for ${Units.amount(order.repayment, o.market)} " +
        s"at height $maturity", s"you keep the offer's ${Fmt.erg(fee)} batcher fee, less the miner fee"))
  }

  /**
   * Buy from an ask with an offer: a bond unit, or shares of one, priced by the ask. The offer verifies the
   * asset's origin (var 4), the live bond (data input 0) and for shares their mint request (var 6). Inputs:
   * 0 the ask, 1 the offer. Outputs: 0 the payout, 1 the delivery, 2 the offer, 3 the ask's continuation.
   * Units of a series pool are bought the same way, with the pool in the bond's place (`matchUnits`).
   */
  def matchAsk(offerId: String, askId: String, units: Option[Long]): Prepared = {
    val o = protocol.asOffer(unspent(offerId)).getOrElse(fail(s"$offerId is not a ZC Standard lend offer"))
    val ask = protocol.asAsk(unspent(askId)).getOrElse(fail(s"$askId is not a ZC Standard ask"))
    if (ask.market != o.market) fail(s"the ask is paid in ${ask.market}, the offer lends ${o.market}")
    seriesOf(ask.token.id).fold(matchClaim(o, ask, units))(p => matchUnits(o, ask, p, units.getOrElse(ask.token.amount)))
  }

  /** `matchAsk` for a bond unit or shares of one. */
  private def matchClaim(o: StdOffer, ask: StdAsk, units: Option[Long]): Prepared = {
    val token = ask.token.id
    val shares = shareVault(token)
    if (shares.exists(v => !shareVerified(v)))
      fail(s"$token sits in a share vault, but no standard share mint minted it: the offer would refuse it on chain")
    val asset = shares.fold(token)(_.bondAsset)
    val whole = shares.fold(1L)(_.n)
    val n = units.getOrElse(ask.token.amount)
    checkFill(ask, n)
    if (shares.isEmpty && n != 1L) fail("an offer buys one bond unit at a time")
    val bond = decoded(nodeApi.unspentByTokenId(asset.toString)).flatMap(protocol.asBond).find(_.asset == asset)
      .getOrElse(fail(s"bond $asset is not live: an offer buys only claims on a live bond"))
    // The offer judges a purchase at the payout's whole value, so an ERG price under the box minimum is that minimum.
    val price = if (o.market.token.isEmpty) math.max(askPrice(ask, n)._1, MinBox) else askPrice(ask, n)._1
    val oracle = Try(self.oracle()).toOption.flatten
    offerRefusal(o, bond, price, n, whole, oracle, shares = shares.isDefined).foreach(r => fail(s"the offer refuses this ask: $r"))
    saleGuardRefusal(ask, bond, oracle).foreach(r => fail(s"the ask's sale guard refuses this sale: $r"))
    oracle.foreach(readableOracle)

    val originBytes = youngOrigin(asset.toString, s"the order that minted $asset").bytes
    val requestBytes = shares.map { v =>
      val request = youngOrigin(v.shareId.toString, "the request that minted the shares")
      val req = protocol.asShareRequest(request).getOrElse(fail("the shares were not minted by a standard share mint"))
      shareRefusal(o, req).foreach(fail)
      request.bytes
    }
    val rest = askRest(ask, n)
    val (delivery, funding) =
      if (shares.isDefined) (UTXO(Contract(ownerTree(o.ownerHash, o.box, "offer owner")), MinBox, Seq(Token(token, n)),
        Seq.fill(3)(bytesValue(Array.emptyByteArray)) :+ bytesValue(o.box.id.getBytes)), MinBox)
      else unitDelivery(o, asset, Seq.empty)
    val fee = o.fillFee(price)
    val ergOut = fee + funding + (if (o.market.token.isEmpty) price else MinBox)
    val offerIn = requestBytes.foldLeft(offerInput(o, 2).withCtxVar(2.toByte, intValue(0)).withCtxVar(3.toByte, intValue(0))
      .withCtxVar(4.toByte, bytesValue(originBytes)).withCtxVar(5.toByte, intValue(1)))((b, bytes) => b.withCtxVar(6.toByte, bytesValue(bytes)))
      .withCtxVar(7.toByte, intValue(0))
    prepare(s"Match offer ${o.box.id} with ask ${ask.box.id}",
      plan(Seq(askInput(ask, 0, rest.map(_ => 3)), offerIn),
        Seq(askPayout(ask, n, price), delivery, offerRest(o, price, ergOut)) ++ rest,
        dataInputs = bond.box +: oracle.map(_.box).toSeq),
      Seq(s"the offer pays ${Units.amount(price, o.market)} for $n of $token" + shares.fold("")(v => s" (shares of bond ${v.bondAsset})"),
        s"you keep the offer's ${Fmt.erg(fee)} batcher fee, less the miner fee"))
  }

  /**
   * Buy `n` units of series `p` from an ask with an offer. The offer runs its unit rule, which reads the request that minted
   * the units (var 4), the claim (var 8), and as data inputs the pool, the oracle, every slot and the bonds of the counted loans.
   */
  private def matchUnits(o: StdOffer, ask: StdAsk, p: SeriesPool, n: Long): Prepared = {
    checkFill(ask, n)
    val oracle = Try(self.oracle()).toOption.flatten
    val claim = unitClaim(o, p, positions(p), oracle).fold(r => fail(s"the offer refuses these units: $r"), identity)
    val price = if (o.market.token.isEmpty) math.max(askPrice(ask, n)._1, MinBox) else askPrice(ask, n)._1
    unitRefusal(o, claim, price, n).foreach(r => fail(s"the offer refuses this ask: $r" +
      (if (claim.left.isEmpty) "" else s" (${claim.left.size} loan(s) count as nothing: ${claim.left.mkString("; ")})")))
    readableOracle(claim.oracle)
    val rest = askRest(ask, n)
    val delivery = UTXO(Contract(ownerTree(o.ownerHash, o.box, "offer owner")), MinBox, Seq(Token(p.lpId, n)),
      Seq.fill(3)(bytesValue(Array.emptyByteArray)) :+ bytesValue(o.box.id.getBytes))
    val fee = o.fillFee(price)
    val ergOut = fee + MinBox + (if (o.market.token.isEmpty) price else MinBox)
    val ints = Seq(0 -> 2, 2 -> 0, 3 -> 0, 5 -> 1, 7 -> 0, 9 -> claim.counted.size)
    val offerIn = ints.foldLeft(o.box) { case (b, (id, v)) => b.withCtxVar(id.toByte, intValue(v)) }
      .withCtxVar(1.toByte, bytesValue(series.market(o.market).unitClaim.valueBytes))
      .withCtxVar(4.toByte, bytesValue(claim.request.bytes)).withCtxVar(8.toByte, longsValue(claim.longs: _*))
    prepare(s"Match offer ${o.box.id} with ask ${ask.box.id}",
      plan(Seq(askInput(ask, 0, rest.map(_ => 3)), offerIn),
        Seq(askPayout(ask, n, price), delivery, offerRest(o, price, ergOut)) ++ rest, dataInputs = claim.dataInputs),
      Seq(s"the offer pays ${Units.amount(price, o.market)} for ${SeriesProtocol.formatUnits(n, p.market)} units of series ${p.lpId}, which repay " +
        s"${Units.amount((BigInt(claim.repayment) * n / p.supply).toLong, p.market)} at height ${p.terms.maturity} if its ${claim.counted.size} counted loan(s) do",
        s"the units go to the offer's owner, who redeems them from that height (`redeem-series ${p.lpId}`)") ++
        claim.left.map(l => s"counted as nothing: $l") :+
        s"you keep the offer's ${Fmt.erg(fee)} batcher fee, less the miner fee")
  }

}
