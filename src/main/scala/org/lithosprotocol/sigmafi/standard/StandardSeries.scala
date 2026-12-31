package org.lithosprotocol.sigmafi
package standard

import org.ergoplatform.appkit.ErgoValue
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.app._
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import scorex.util.encode.Base16
import sigma.ast.ErgoTree

import scala.util.Try

/** Where one of a series' positions stands. */
sealed trait PositionState
case class LivePosition(bond: StdBond) extends PositionState
/** Paid to the bond vault and not collected yet. */
case class SettledPosition(settlement: StdSettlement) extends PositionState
case object AuctionPosition extends PositionState
case object CashPosition extends PositionState
/** Its bond is in none of the places a client can read, such as a settlement still in the mempool. */
case object UnknownPosition extends PositionState

case class SeriesPosition(slot: SeriesSlot, state: PositionState) {
  /** Ready to return to the pool in one sweep. */
  def sweepable: Boolean = state match {
    case CashPosition => true
    case SettledPosition(s) => !s.liquidated
    case _ => false
  }
  /** Its loan may have ended in a loss that the pool's price does not show until it is swept. */
  def doubtful: Boolean = state match {
    case LivePosition(_) => false
    case SettledPosition(s) => s.liquidated
    case _ => true
  }
}

/**
 * Series pools (docs/ZC_SERIES_POOLS.md): shared funds that lend at one maturity at a time through the standard's own orders
 * and asks. A series is named by its unit token id, which stays put while its pool box moves with every action.
 */
trait StandardSeries extends AppBase { self: StandardApp =>
  import SeriesProtocol._

  lazy val series: SeriesProtocol = SeriesProtocol.pinned

  // ═══ READING ══════════════════════════════════════════════════════════════

  private def byTemplate(hash: String): Seq[InputUTXO] = decoded(nodeApi.unspentByTemplateHash(hash))
  def seriesPools(): Seq[SeriesPool] = byTemplate(series.poolTemplate).flatMap(series.asPool)
  def seriesRequests(): Seq[SeriesRequest] = byTemplate(series.requestTemplate).flatMap(series.asRequest)
  def seriesIntents(): Seq[SeriesIntent] = byTemplate(series.intentTemplate).flatMap(series.asIntent)
  def protectedOrders(): Seq[SeriesProtectedOrder] = byTemplate(series.protectedTemplate).flatMap(series.asProtected)

  /**
   * Whether the series mint made this pool. The unit token's id is the id of the box that minted it, so one lookup of
   * that box settles it: a spent request under this market's mint, which issues a fixed supply and keeps the majority
   * in the pool. Anyone can put a box under the pool script; nobody can give it a genuine majority. A renewed pool has
   * other dates than its request, and the pool contract vouches for those.
   */
  def seriesVerified(p: SeriesPool): Boolean = seriesOrigin(p.lpId).exists { r =>
    r.market == p.market && r.slotToken.id == p.slotToken && r.terms.undated == p.terms.undated && r.rules.same(p.rules)
  }
  private val origins = scala.collection.mutable.Map.empty[ErgoId, Option[SeriesRequest]]
  private def seriesOrigin(id: ErgoId): Option[SeriesRequest] = origins.getOrElseUpdate(id,
    spentOrigin(id.toString).flatMap(series.asRequest))

  /** The rules this client builds a series with, and the only ones whose behaviour it can state. */
  private def standardRules(m: Market): SeriesRules =
    SeriesRules.of(protocol.market(m).policy, series.market(m).curvePricing, series.market(m).auctionSettlement)

  /** Each expression a series chose, by role: its name, or None when this client does not know it. */
  def ruleNames(m: Market, r: SeriesRules): Seq[(String, Option[String])] = {
    val known = standardRules(m)
    Seq(("collateral policy", "ERG/SigUSD oracle ratio", r.policy, known.policy),
      ("pricing rule", "average of the rate curve", r.pricing, known.pricing),
      ("settlement rule", "falling auction in parts, all of it the series'", r.settlement, known.settlement))
      .map { case (role, name, has, of) => role -> (if (has.sameElements(of)) Some(name) else None) }
  }
  /** The roles whose expression this client does not know. It lends, deposits and settles nothing by a rule it cannot read. */
  def unknownRules(m: Market, r: SeriesRules): Seq[String] = ruleNames(m, r).collect { case (role, None) => role }
  private def knownSettlement(s: SeriesSlot): Boolean = s.settlementHash.sameElements(standardRules(s.market).settlement)
  /** What all that is left of a position's lot costs now: by the rule, or by the contract's last resort if unknown here. */
  def salePrice(s: SeriesSlot): Option[BigInt] =
    if (knownSettlement(s)) Some(SalePricing.cost(s.price(height.toLong), 0L, s.left)) else s.lastResort(height.toLong).map(t => BigInt(t - s.held))
  private def underRule(s: SeriesSlot): InputUTXO =
    s.box.withCtxVar(0.toByte, intValue(0)).withCtxVar(8.toByte, bytesValue(series.market(s.market).auctionSettlement.valueBytes))

  /** The pool of a series by its unit token id, refused unless the series mint made it. */
  def seriesPool(id: String): SeriesPool = {
    val token = Try(ErgoId.create(id)).getOrElse(fail(s"$id is not a token id"))
    val found = seriesPools().filter(p => p.lpId == token)
    val p = found.headOption.getOrElse(fail(s"no open series has units $id"))
    if (!seriesVerified(p)) fail(s"series $id was not minted by the standard series mint: its units prove nothing")
    unspent(p.box.id.toString) // Refuses a pool box this session already spent and the index still lists.
    p
  }

  /** Every unswept position. The slot token exists only in the pool and its genuine slots. */
  def positions(p: SeriesPool): Seq[SeriesPosition] = if (p.empty) Seq.empty else
    decoded(nodeApi.unspentByTokenId(p.slotToken.toString)).flatMap(series.asSlot)
      .filter(s => s.lpId == p.lpId && s.marker == Token(p.slotToken, 1L)).map(positionOf)

  private def positionOf(s: SeriesSlot): SeriesPosition = SeriesPosition(s, s.asset match {
    case Some(asset) =>
      val holders = decoded(nodeApi.unspentByTokenId(asset.toString)).filter(_.tokens.headOption.contains(Token(asset, 2L)))
      holders.flatMap(protocol.asSettlement).headOption.map(SettledPosition(_): PositionState)
        .orElse(holders.flatMap(protocol.asBond).headOption.map(LivePosition(_))).getOrElse(UnknownPosition)
    case None => if (s.ready) CashPosition else AuctionPosition
  })

  // ═══ UNITS AS A CLAIM ═════════════════════════════════════════════════════

  /** The open series `token` is a unit of, or None. Refused when a pool box names the token and the series mint did not make it. */
  private[standard] def seriesOf(token: ErgoId): Option[SeriesPool] =
    poolNaming(token).map(p => if (seriesVerified(p)) p else fail(fakeUnits(token)))
  private def poolNaming(token: ErgoId): Option[SeriesPool] =
    decoded(nodeApi.unspentByTokenId(token.toString)).flatMap(series.asPool).find(_.lpId == token)
  /** Why units of `token` prove nothing: a pool box holds them, though no series mint minted them. */
  def fakeUnits(token: ErgoId): String =
    s"$token sits in a series pool box, but the standard series mint did not mint it: anyone can make such a box, so it claims nothing"
  def unverifiedUnits(token: ErgoId): Boolean = poolNaming(token).exists(p => !seriesVerified(p))

  /** Why offer `o` would count this loan as nothing at the oracle price `p`: it asks of each what it asks of a bond it buys. */
  private def uncounted(o: StdOffer, h: SeriesPosition, p: OracleState): Option[String] = (h.state match {
    case LivePosition(b) =>
      if (b.payload.size < 2 || b.payload(0) < o.floorBps || b.payload(1) < o.maxAge)
        Some(s"its own ratio is under ${Units.percent(o.floorBps)} or it accepts no oracle ${o.maxAge} blocks old")
      else if (b.feeReserve < o.feeReserve) Some(s"its liquidation reserve is under the offer's ${Fmt.erg(o.feeReserve)}")
      else if (!protocol.cover(b, p.price).exists { case (c, d) => c * 10000 >= d * b.payload(0) })
        Some(s"it is at ${protocol.ratioBps(b, p.price).fold("?")(Units.percent)}, under its own ${Units.percent(b.payload(0))} ratio")
      else if (protocol.reserveOverLimit(b, p.price)) Some("its liquidation reserve is worth more than 5% of its repayment")
      else None
    case SettledPosition(v) => Some(if (v.liquidated) "liquidated" else "repaid, not swept yet")
    case AuctionPosition => Some("its collateral is for sale")
    case CashPosition => Some("settled, not swept yet")
    case UnknownPosition => Some("its bond cannot be read")
  }).map(why => s"loan ${h.slot.box.id}: $why")

  /**
   * Units of `p` as offer `o` would buy them, given the pool's slots, or why it would not whatever the price. A loan that is
   * not live or not as well covered as the offer asks counts as nothing, which only lowers what the units are worth to it.
   */
  private[standard] def unitClaim(o: StdOffer, p: SeriesPool, held: Seq[SeriesPosition], price: Option[OracleState]): Either[String, UnitClaim] = {
    val next = height.toLong + 1L
    val rule = series.market(o.market).unitClaim
    if (o.unitRule.isEmpty) Left("it does not buy units of series pools")
    else if (!o.unitRule.exists(_.sameElements(rule.hashedValueBytes))) Left("it names a unit rule this client does not know")
    else if (p.market != o.market) Left(s"it lends in ${o.market}, the series in ${p.market}")
    else if (!p.rules.same(standardRules(p.market))) Left("the series does not run on the standard rules")
    else if (p.terms.unsoldToOffers.isDefined) Left(p.terms.unsoldToOffers.get)
    // The pool lends on after the purchase, so its own terms must be as strict as the offer's.
    else if (p.terms.collateralFloorBps < o.floorBps)
      Left(s"the series lends at a ${Units.percent(p.terms.collateralFloorBps)} collateral floor, under the offer's ${Units.percent(o.floorBps)}")
    else if (p.terms.oracleAge < o.maxAge)
      Left(s"the series' oracle age of ${p.terms.oracleAge} blocks is under the offer's ${o.maxAge}")
    else if (p.terms.reserve < o.feeReserve)
      Left(s"the series' liquidation reserve of ${Fmt.erg(p.terms.reserve)} is under the offer's ${Fmt.erg(o.feeReserve)}")
    // Whoever misses the window stays for a cycle.
    else if (p.terms.renews && p.terms.maturity + p.terms.cycle - height > o.terms(2))
      Left(s"the series renews, and its maturity after the next one is ${p.terms.maturity + p.terms.cycle - height} blocks away, over the offer's longest term of ${o.terms(2)}")
    // A script sees the height it is built at when signed offline, and the next one when included.
    else if (height.toLong < p.terms.cutoff) Left(s"offers buy units from the deposit cutoff, height ${p.terms.cutoff}: until then new deposits share the interest")
    else if (next >= p.terms.maturity) Left(s"the series matured at height ${p.terms.maturity}: its units are redeemed, not sold to offers")
    else if (held.size != p.count) Left(s"only ${held.size} of the series' ${p.count} loan(s) were found: the node's index may be behind")
    else if (!underRentAge(p.box)) Left("the pool box is about four years old and must be refreshed first")
    else price match {
      case None => Left("the node's index has no single USD oracle pool box")
      case Some(x) if next - x.created > o.maxAge => Left(s"the oracle price is older than the offer's ${o.maxAge} blocks")
      case Some(x) =>
        def order(id: ErgoId): BigInt = BigInt(id.getBytes) // Signed, as byteArrayToBigInt compares.
        val (good, bad) = held.partition(uncounted(o, _, x).isEmpty)
        val counted = good.collect { case SeriesPosition(s, LivePosition(b)) => s -> b }.sortBy { case (_, b) => order(b.asset) }
        val total = p.repays(counted.map(_._1), height.toLong, x.price)
        if (total <= 0 || !total.isValidLong) Left("nothing the series holds can be counted")
        else Try(youngOrigin(p.lpId.toString, "the request that minted the units")).toEither.left.map(_.getMessage).right.map(request =>
          UnitClaim(p, request, x, counted, bad.map(_.slot).sortBy(s => order(s.box.id)), bad.flatMap(uncounted(o, _, x)), total.toLong))
    }
  }

  /**
   * The least raw units worth selling at once: enough to claim one raw unit of the lending currency. A SigUSD series has a
   * million units to the cent, so a smaller sale would round to nothing.
   */
  private[standard] def unitLot(p: SeriesPool): Long = {
    val whole = BigInt(p.cash) + p.face
    if (whole <= 0) 1L else ((BigInt(p.supply) + whole - 1) / whole).max(1).toLong
  }

  /** What units of `p` are, for someone about to sell (`selling`) or buy `units` of them. */
  private[standard] def unitNotes(p: SeriesPool, units: Long, selling: Boolean): Seq[String] = {
    val t = p.terms
    val now = height.toLong
    val whole = BigInt(p.cash) + p.face
    Seq(s"${formatUnits(units, p.market)} units of series ${p.lpId}: worth ${Units.amount(p.worth(units, math.min(now, t.maturity)), p.market)} now, and " +
      s"${Units.amount((whole * units / p.supply).toLong, p.market)} at height ${t.maturity} if every loan is repaid") ++
      (if (now >= t.maturity) Seq(s"the series has matured: its units can be redeemed (`redeem-series ${p.lpId}`)")
      else if (selling && t.unsoldToOffers.isDefined) Seq(s"no lend offer buys units of this series, only a person can: ${t.unsoldToOffers.get}")
      else if (selling && now < t.cutoff) Seq(s"lend offers buy units only from the deposit cutoff, height ${t.cutoff}; until then a person can buy them, or deposit instead")
      else if (selling) Seq("lend offers that take pooled units can buy them, if the series' collateral floor, oracle age and reserve are at least their own" +
        (if (t.renews) s", and their longest term reaches height ${t.maturity + t.cycle}" else ""))
      else Seq(s"you redeem them yourself from height ${t.maturity} (`redeem-series ${p.lpId}`), once its loans are settled; a default can delay that by up to 12 hours")) ++
      (if (selling) Nil else stayNotes(t))
  }

  /** Every position of a genuine open series whose collateral is for sale. */
  def auctioningSlots(): Seq[SeriesSlot] = seriesPools().filter(p => !p.empty && seriesVerified(p)).flatMap(positions)
    .collect { case SeriesPosition(s, AuctionPosition) => s }

  private def slotOf(id: String): SeriesSlot = {
    val s = series.asSlot(unspent(id)).getOrElse(fail(s"$id is not a series position"))
    if (!seriesPools().exists(p => p.lpId == s.lpId && p.slotToken == s.marker.id && seriesVerified(p)))
      fail(s"$id does not carry the slot token of an open standard series")
    s
  }

  /**
   * The script of the borrower a slot names. A purchase and a pull disclose it. If the transaction that made
   * this slot did not, it is looked up the same way at each slot this one came from, then as the script the bond's fill paid.
   */
  private[standard] def slotBorrowerTree(s: SeriesSlot): ErgoTree = {
    def viaFill(asset: ErgoId): Option[ErgoTree] = Try(bondRecord(asset).map(bondBorrowerTree)).toOption.flatten
    def before(slot: SeriesSlot): Option[SeriesSlot] =
      nodeApi.transactionById(slot.box.input.getTransactionId)
        .flatMap(_.hcursor.downField("inputs").focus).flatMap(_.asArray).getOrElse(Vector.empty)
        .flatMap(j => Try(NodeJson.box(j)).toOption).flatMap(series.asSlot).find(_.marker.id == s.marker.id)
    def along(slot: SeriesSlot, hops: Int): Option[ErgoTree] =
      treeFor(s.borrowerHash, slot.box, Seq.empty).orElse(slot.asset.flatMap(viaFill))
        .orElse(if (hops == 0) None else before(slot).flatMap(along(_, hops - 1)))
    along(s, 4)
      .filter(t => hashOf(t).sameElements(s.borrowerHash))
      .getOrElse(fail(s"cannot find the borrower's script that position ${s.box.id} names"))
  }

  // ═══ GENESIS ══════════════════════════════════════════════════════════════

  /**
   * Post a series for a batcher to mint. The transaction issues the slot token, every unit of which goes into the
   * request: its id is the id of the transaction's first input. That makes the request the token's issuing box, so
   * R4 to R6 name it. The seed buys the first units, one per nanoERG.
   */
  def createSeries(m: Market, seed: Long, terms: SeriesTerms, mintFee: Long, ergReserve: Long): Prepared = {
    if (seed < minimumSeed(m)) fail(s"a $m series starts with at least ${Units.amount(minimumSeed(m), m)}")
    if (BigInt(seed) * unitsPerRaw(m) > MaxUnits) fail(s"a $m series starts with at most ${Units.amount(MaxUnits / unitsPerRaw(m), m)}")
    if (mintFee < StandardProtocol.MinBatchingFee) fail(s"the mint fee must be at least ${Fmt.erg(StandardProtocol.MinBatchingFee)}")
    // Someone else mints it a little later, so the schedule must still hold then.
    terms.problem(height.toLong).orElse(terms.problem(height.toLong + 10L)).foreach(fail)
    if (terms.collateralFloorBps <= 10000L + terms.liquidationChargeBps)
      fail(s"the collateral floor must be over 100% plus the ${Units.percent(terms.liquidationChargeBps)} liquidation charge, or the series could never lend")
    if (m.token.isDefined && ergReserve < 2L * MinBox + terms.slotFunding + terms.fillFee + terms.reserve)
      fail(s"a $m series needs ERG for its loans' boxes, reserves and fees: at least " +
        Fmt.erg(2L * MinBox + terms.slotFunding + terms.fillFee + terms.reserve) + " to make one loan")
    val wallet = walletBoxes.sortBy(b => (b.tokens.size, -b.value)).headOption.getOrElse(fail("the wallet holds no box to spend"))
    val value = addAmount(mintFee, if (m.token.isEmpty) addAmount(seed, 2L * MinBox) else addAmount(ergReserve, MinBox))
    val request = UTXO(series.market(m).mint, value,
      Token(wallet.id, Long.MaxValue) +: m.token.map(Token(_, seed)).toSeq,
      StandardMetadata.seriesSlot(m, terms).map(utf8Value) ++ Seq(bytesValue(hashOf(myTree) ++ standardRules(m).bytes),
        longsValue(Seq(mintFee, if (m.token.isEmpty) 0L else ergReserve) ++ terms.values: _*),
        textsValue(StandardMetadata.series(m, terms, wallet.id): _*)))
    prepare(s"Create $m series", plan(Seq(wallet), Seq(request), minted = Some(wallet.id)),
      Seq(s"seed: ${Units.amount(seed, m)}, for ${formatUnits(seed * unitsPerRaw(m), m)} units, delivered to this wallet",
        s"wallets will show its units as ${StandardMetadata.seriesName(wallet.id)}") ++
        m.token.map(_ => s"ERG for loans' boxes, reserves and fees: ${Fmt.erg(ergReserve)}, part of what the units claim").toSeq ++
        describeTerms(m, terms) ++
        (if (m.token.isDefined && terms.collateralFloorBps < StandardProtocol.SigUsdComfort) Seq(s"WARNING: SigUSD often trades above $$1, so a series in it is " +
          s"better with a collateral floor of at least ${Units.percent(StandardProtocol.SigUsdComfort)}") else Nil) ++ terms.unsoldToOffers.map(why => s"WARNING: no lend offer will buy units of this series: $why").toSeq ++
        Seq(s"any batcher mints it for its ${Fmt.erg(mintFee)} fee; output 0 is the request (`mint-series`, `cancel-series`)",
          if (terms.renews) "nothing can change a series' terms once it is minted; only its dates move on, one cycle at a time"
          else "nothing can change a series' terms once it is minted, and deposits stop at the cutoff"))
  }

  /** When holders of a renewing series may leave, what staying means, and how long it can hold their money. */
  private def stayNotes(t: SeriesTerms): Seq[String] = if (!t.renews) Nil else Seq(
    "it renews: " + (if (t.windowEnd > 0L) s"withdrawals are open at least until height ${t.windowEnd}"
      else s"the next date to leave is height ${t.maturity}, and withdrawals stay open at least ${t.window} blocks once every loan is settled"),
    s"do nothing and your units stay in for another cycle, about ${t.cycle} blocks; missing a window can hold them up to ${t.longestLock} blocks",
    "a resting redemption (`redeem-series --queue`) leaves for you: it can be posted now and fills once the pool pays out")

  /** A series' terms, in the words a depositor needs. */
  def describeTerms(m: Market, t: SeriesTerms): Seq[String] = {
    val left = t.maturity - height
    Seq(
      s"every loan matures at height ${t.maturity} (${if (left > 0) s"$left blocks from now" else "passed"}); deposits stop at ${t.cutoff}; " +
        (if (t.lendFrom == 0L) "it lends at once" else s"it lends from height ${t.lendFrom}")) ++ stayNotes(t) ++ Seq(
      s"rate curve: ${Units.percent(t.baseBps)} rising to ${Units.percent(t.kinkRateBps)} at ${Units.percent(t.kinkBps)} lent and " +
        s"${Units.percent(t.fullRateBps)} at 100%, never over ${Units.percent(t.capBps)} lent",
      s"a loan pays the average of the curve over what it uses: loans pay ${Units.percent(t.averageRateBps(t.kinkBps))} on average with " +
        s"${Units.percent(t.kinkBps)} lent and ${Units.percent(t.averageRateBps(t.capBps))} with ${Units.percent(t.capBps)}; plus the ERG each one costs" +
        (if (t.loanCharge > 0L) s" and ${Units.amount(t.loanCharge, m)}" else ""),
      s"collateral: at least ${Units.percent(t.collateralFloorBps)} of the repayment, at an oracle price at most ${t.oracleAge} blocks old, " +
        s"in at most ${t.maxTokens} tokens; loans of at least ${Units.amount(t.minLoan, m)} and ${t.minBlocks} blocks",
      s"after a default: the loan's own sale raises ${Units.percent(10000L + SalePricing.ChargeBps)} of the repayment and returns the rest to the borrower. Collateral it " +
        s"does not sell is auctioned by the series, in parts, from ${Units.percent(t.openingBps)} down to ${Units.percent(t.floorBps)}, halving every ${t.fall} blocks; it holds there to block " +
        s"${t.expiry}, then falls to nothing over ${t.fallback}. The series keeps all of it",
      s"every loan's collateral also covers a ${Units.percent(t.liquidationChargeBps)} charge and the ${Fmt.erg(t.reserve)} liquidation reserve") ++
      (if (t.openingBps >= 10000L + SalePricing.ChargeBps) Nil
       else Seq(s"NOTE: the auction opens at ${Units.percent(t.openingBps)}, under the ${Units.percent(10000L + SalePricing.ChargeBps)} the loan's own sale stops at: " +
         "collateral left beside that much cash is free from the start")) ++
      (if (m.token.isEmpty) Nil
       else if (t.ergTarget == 0L) Seq("nobody is paid to refill the ERG it lends with: only gifts can (`refill-series --gift`)")
       else Seq(s"it buys ERG for its loans' costs from anyone, up to ${Fmt.erg(t.ergTarget)} held, at the oracle price plus ${Units.percent(t.refillPremiumBps)}"))
  }

  def mintSeries(requestId: String): Prepared = {
    val r = series.asRequest(unspent(requestId)).getOrElse(fail(s"$requestId is not a series mint request"))
    r.terms.problem(height.toLong).foreach(p => fail(s"the request can no longer be minted, only cancelled: $p"))
    val m = r.market
    if (r.units < 1L || r.units > MaxUnits || r.seed < minimumSeed(m)) fail("the request's seed is out of bounds")
    val creator = ownerTree(r.creatorHash, r.box, "series creator")
    val id = r.box.id
    val issue = UTXO(Contract(creator), MinBox, Seq(Token(id, r.units)), r.metadata.map(bytesValue))
    val pool = UTXO(series.market(m).guard, if (m.token.isEmpty) addAmount(r.seed, MinBox) else r.ergReserve,
      Seq(Token(id, Issued - r.units), r.slotToken) ++ r.box.tokens.drop(1),
      Seq(longsValue(0L, 0L, 0L, 0L, 0L), longsValue(r.terms.values: _*),
        bytesValue(series.market(m).pins(r.rules))))
    prepare(s"Mint series $requestId", plan(Seq(r.box), Seq(issue, pool), minted = Some(id)),
      Seq(s"mints series $id: ${formatUnits(r.units, m)} units to its creator for ${Units.amount(r.seed, m)}",
        s"you keep the ${Fmt.erg(r.mintFee)} mint fee, less the miner fee"))
  }

  /** The creator takes the seed back. The slot token is burned: only a pool gives it a use. */
  def cancelSeries(requestId: String): Prepared = {
    val r = series.asRequest(unspent(requestId)).getOrElse(fail(s"$requestId is not a series mint request"))
    prepare(s"Cancel series request $requestId",
      sweep(Seq(r.box, walletBoxAt(r.creatorHash, "creator")), burn = Seq(r.slotToken)))
  }

  // ═══ LENDING ══════════════════════════════════════════════════════════════

  private def poolInput(p: SeriesPool, operation: SeriesMarket => Contract): InputUTXO =
    p.box.withCtxVar(0.toByte, bytesValue(operation(series.market(p.market)).valueBytes))

  /** A purchase also runs the series' collateral policy and pricing rule. */
  private def purchaseInput(p: SeriesPool, operation: SeriesMarket => Contract): InputUTXO =
    poolInput(p, operation).withCtxVar(1.toByte, bytesValue(protocol.market(p.market).policy.valueBytes))
      .withCtxVar(8.toByte, bytesValue(series.market(p.market).curvePricing.valueBytes))

  /** The pool with new contents: `nano` ERG, `cash` of its currency, and what is left of its two token reserves. */
  private def nextPool(p: SeriesPool, nano: Long, cash: Long, units: Long, state: Seq[Long]): UTXO =
    UTXO(Contract(p.box.input.getErgoTree), nano,
      Seq(Token(p.lpId, units), Token(p.slotToken, Long.MaxValue - state.head)) ++
        p.market.token.filter(_ => cash > 0L).map(Token(_, cash)),
      longsValue(state: _*) +: p.box.registers.slice(1, 3))

  /** Why the series would not buy `bond` at `price` now, or None. `seller` is ERG it pays beside a token price. */
  def purchaseRefusal(p: SeriesPool, bond: StdBond, price: Long, seller: Long, primary: Boolean,
                      oracle: Option[OracleState]): Option[String] = {
    val t = p.terms
    val m = p.market
    val now = height.toLong
    val late = now + QuoteBlocks
    val cost = p.purchaseErg(primary, seller) + (if (p.erg) price else 0L)
    val face = bond.repayment
    val rate = oracle.fold(0L)(_.price)
    lazy val least = p.minimumFace(price, now, primary, rate)
    lazy val debt = BigInt(p.owed(face, math.min(bond.feeReserve, t.reserve), rate))
    if (bond.market != m) Some(s"the series lends $m, the bond repays ${bond.market}")
    else if (unknownRules(m, p.rules).nonEmpty) Some(s"the series runs a ${unknownRules(m, p.rules).mkString(" and a ")} this client does not know")
    else if (bond.maturity != t.maturity) Some(s"the bond matures at ${bond.maturity}, not the series' ${t.maturity}")
    else if (!p.erg && rate <= 0L) Some("the node's index has no single USD oracle pool box, which prices the series' ERG costs")
    else if (now < t.lendFrom) Some(s"the series lends from height ${t.lendFrom}")
    else if (t.maturity - late < t.minBlocks) Some(s"under ${t.minBlocks} blocks are left to maturity, the series' shortest loan")
    else if (price < t.minLoan) Some(s"the series lends at least ${Units.amount(t.minLoan, m)}, not ${Units.amount(price, m)}")
    else if (bond.collateral.size > t.maxTokens) Some(s"the bond carries ${bond.collateral.size} collateral tokens, over the series' ${t.maxTokens}")
    else if (StandardProtocol.repeatsToken(bond.collateral)) Some("the bond's collateral lists a token twice, which the series' policy refuses")
    else if (bond.feeReserve < t.reserve)
      Some(s"the bond's liquidation reserve ${Fmt.erg(bond.feeReserve)} is under the series' ${Fmt.erg(t.reserve)}")
    else if (BigInt(p.box.value) - cost < MinBox || (!p.erg && p.cash < price))
      Some(s"the series cannot cover ${Units.amount(price, m)}" + (if (p.erg) s" and ${Fmt.erg(cost - price)} of loan costs"
        else s" and ${Fmt.erg(cost)}") + s": it holds ${Units.amount(p.cash, m)}" + (if (p.erg) "" else s" and ${Fmt.erg(p.ergReserve)}") +
        (if (!p.erg && p.refillGap(now) >= MinRefill) ". Anyone may sell it ERG first (`refill-series`)" else ""))
    else if (!p.withinCap(price, primary)) Some(s"it would lend over ${Units.percent(t.capBps)} of the series")
    else if (least > face) Some(s"the series lends ${Units.amount(price, m)} for a repayment of at least " +
      s"${Units.amount(least.min(BigInt(Long.MaxValue)).toLong, m)}, not ${Units.amount(face, m)}")
    else if (debt * 10000 > BigInt(face) * t.collateralFloorBps)
      Some(s"the loan is too small for the series' ${Fmt.erg(t.reserve)} liquidation reserve: after a default it would owe " +
        s"${Units.amount(debt.toLong, m)}, over the ${Units.percent(t.collateralFloorBps)} of ${Units.amount(face, m)} its collateral must cover")
    else if (!bond.liqHash.sameElements(protocol.contracts.oracleRule.hashedValueBytes))
      Some("the bond's liquidation rule is not the oracle rule the series' policy requires")
    else if (bond.payload.size < 2 || bond.payload(0) < t.collateralFloorBps || bond.payload(1) < t.oracleAge || bond.payload(1) > 100000L)
      Some(s"the bond's own ratio is under ${Units.percent(t.collateralFloorBps)} or its oracle age is outside ${t.oracleAge} to 100000 blocks")
    else oracle match {
      case None => Some("the node's index has no single USD oracle pool box")
      case Some(o) if now + 1L - o.created > t.oracleAge => Some(s"the oracle price is older than the series' ${t.oracleAge} blocks")
      case Some(o) if !protocol.cover(bond, o.price).exists { case (c, d) => c * 10000 >= d * t.collateralFloorBps } =>
        Some(s"the collateral is at ${protocol.ratioBps(bond, o.price).fold("?")(Units.percent)}, under the series' ${Units.percent(t.collateralFloorBps)}")
      case Some(o) if protocol.belowOwnRatio(bond, o.price) =>
        Some(s"the bond is under its own ${Units.percent(bond.payload(0))} ratio, so it could be liquidated at once")
      case Some(o) if protocol.reserveOverLimit(bond, o.price) =>
        Some(s"the bond's ${Fmt.erg(bond.feeReserve)} fee reserve is worth more than 5% of its ${Units.amount(face, m)} repayment")
      case _ => None
    }
  }

  /** The new position's slot and the pool that owns it. The slot's stamp is where its claim starts to accrue. */
  private def bought(p: SeriesPool, bond: StdBond, price: Long, seller: Long, primary: Boolean, rate: Long,
                     metadata: Seq[ErgoValue[_]]): (UTXO, UTXO) = {
    val t = p.terms
    val face = bond.repayment
    val slope = (BigInt(face - price) * Scale / (t.maturity - height)).toLong
    val counted = math.min(bond.feeReserve, t.reserve)
    val slot = UTXO(series.market(p.market).slot, t.slotFunding, Seq(Token(bond.asset, 1L), Token(p.slotToken, 1L)),
      metadata ++ Seq(bytesValue(p.lpId.getBytes ++ bond.borrowerHash ++ p.rules.settlement),
        longsValue((Seq(face, price) ++ t.values.slice(14, 21) ++ Seq(0L, slope, counted, p.owed(face, counted, rate), p.fixedCharge(rate).toLong) ++
          t.extra): _*),
        ErgoValue.of(Holding)), Some(height))
    val cost = p.purchaseErg(primary, seller) + (if (p.erg) price else 0L)
    (slot, nextPool(p, p.box.value - cost, p.cash - price, p.reserveUnits,
      Seq(p.count + 1L, p.face + face, p.principal + price, p.slope + slope, p.reserves + counted)))
  }

  private def lendNotes(p: SeriesPool, price: Long, face: Long, primary: Boolean): Seq[String] = Seq(
    s"the series pays ${Units.amount(price, p.market)} for ${Units.amount(face, p.market)} at height ${p.terms.maturity}; " +
      s"${Units.percent((BigInt(p.principal + price) * 10000 / p.capitalAfter(primary).max(1)).toLong)} of it is then lent",
    s"you keep the series' ${Fmt.erg(p.terms.fillFee)} fill fee, less the miner fee")

  /** Fill an order with a series' cash. Outputs: the position, the bond, the principal, the pool. */
  def lendToOrder(seriesId: String, orderId: String): Prepared = {
    val p = seriesPool(seriesId)
    val original = protocol.asOrder(unspent(orderId)).getOrElse(fail(s"$orderId is not a ZC Standard order"))
    val o = Try(oracle()).toOption.flatten
    val (order, bond) = seriesOrder(p, original)
    purchaseRefusal(p, bond, order.principal, order.principalErg, primary = true, o).foreach(r => fail(s"the series refuses this order: $r"))
    guardRefusal(order, bond, o).foreach(r => fail(s"the order's fill guard refuses this fill: $r"))
    o.foreach(readableOracle)
    val rule = protocol.ruleOf(order.liqHash).getOrElse(fail("the order names a liquidation expression this client does not know"))
    val start = height.toLong
    val asset = order.box.id
    val (slot, next) = bought(p, bond, order.principal, order.principalErg, primary = true, o.fold(0L)(_.price), bondMetadata(order, rule, start, bond.maturity))
    val bondOut = UTXO(protocol.market(p.market).bond, addAmount(order.collateralErg, p.terms.reserve), Token(asset, 2L) +: order.collateral,
      Seq(bytesValue(asset.getBytes), bytesValue(order.borrowerHash), longsValue(order.terms: _*),
        tokensValue(order.principalTokens), bytesValue(order.liqHash), longsValue(p.terms.reserve, start, bond.maturity)), Some(height))
    val principal = UTXO(Contract(fillBorrower(order)), addAmount(order.expiryFee, order.principalErg),
      order.principalTokens, Seq(bytesValue(asset.getBytes)))
    val spend = purchaseInput(p, _.fillPrimary).withCtxVar(4.toByte, intValue(3))
    prepare(s"Lend from series $seriesId to order $orderId",
      plan(Seq(orderInput(order), spend), Seq(slot, bondOut, principal, next), minted = Some(asset), dataInputs = o.map(_.box).toSeq),
      lendNotes(p, order.principal, order.repayment, primary = true) ++ depthNotes(p, order.repayment))
  }

  /** The order as this series would fill it, and the bond that would make. */
  private[standard] def seriesOrder(p: SeriesPool, original: StdOrder): (StdOrder, StdBond) = {
    val chosen = if (original.window) Some(p.terms.maturity) else None
    checkOrder(original, chosen)
    val start = height.toLong
    val order = resolveOrder(original, start, chosen)
    (order, StandardProtocol.prospective(order, start, orderMaturity(original, start, chosen), p.terms.reserve))
  }

  /** Buy a whole live bond from an ask with a series' cash. Outputs: the seller's payout, the position, the pool. */
  def lendToAsk(seriesId: String, askId: String): Prepared = {
    val p = seriesPool(seriesId)
    val ask = protocol.asAsk(unspent(askId)).getOrElse(fail(s"$askId is not a ZC Standard ask"))
    val o = Try(oracle()).toOption.flatten
    val (bond, price) = seriesAsk(p, ask)
    purchaseRefusal(p, bond, price, MinBox, primary = false, o).foreach(r => fail(s"the series refuses this ask: $r"))
    saleGuardRefusal(ask, bond, o).foreach(r => fail(s"the ask's sale guard refuses this sale: $r"))
    o.foreach(readableOracle)
    bondBorrowerTree(bond)
    val origin = youngOrigin(bond.asset.toString, s"the order that minted ${bond.asset}").bytes
    val (slot, next) = bought(p, bond, price, MinBox, primary = false, o.fold(0L)(_.price), Seq.fill(3)(bytesValue(Array.emptyByteArray)))
    val spend = Seq(2 -> 0, 3 -> 0, 5 -> 1, 6 -> 2, 7 -> 0).foldLeft(purchaseInput(p, _.buySecondary)
      .withCtxVar(4.toByte, bytesValue(origin))) { case (b, (id, i)) => b.withCtxVar(id.toByte, intValue(i)) }
    prepare(s"Buy bond ${bond.asset} for series $seriesId", plan(Seq(askInput(ask, 0, None), spend),
      Seq(askPayout(ask, 1L, price), slot, next), dataInputs = bond.box +: o.map(_.box).toSeq),
      lendNotes(p, price, bond.repayment, primary = false) ++ depthNotes(p, bond.repayment))
  }

  private[standard] def seriesAsk(p: SeriesPool, ask: StdAsk): (StdBond, Long) = {
    if (ask.market != p.market) fail(s"the ask is paid in ${ask.market}, the series lends ${p.market}")
    if (ask.token.amount != 1L) fail("a series buys whole bond units, one ask of one unit at a time")
    checkFill(ask, 1L)
    val bond = decoded(nodeApi.unspentByTokenId(ask.token.id.toString)).flatMap(protocol.asBond).find(_.asset == ask.token.id)
      .getOrElse(fail(s"${ask.token.id} is not a live bond's unit: a series buys nothing else"))
    val price = askPrice(ask, 1L)._1
    (bond, if (p.erg) math.max(price, MinBox) else price)
  }

  // ═══ DEPOSITS AND REDEMPTIONS ═════════════════════════════════════════════

  /**
   * Lend `amount` through the series from this wallet now. The price counts every claim on its line, so a loan already
   * settled at a loss, and not swept, still counts in full: such a deposit is refused unless `allowUnswept`.
   */
  def depositSeries(seriesId: String, amount: Long, allowUnswept: Boolean = false): Prepared = {
    val p = seriesPool(seriesId)
    checkDeposit(p, amount)
    val notes = depositWarnings(p, allowUnswept)
    val quote = height.toLong + QuoteAhead
    val units = p.unitsFor(amount, quote).getOrElse(fail("the series has no value left to buy into"))
    if (units < 1L) fail("the deposit is too small to buy a unit")
    if (p.depositRoundingLoss(amount, quote))
      fail("this deposit would lose more than 1% to unit rounding because the series has too few units left per unit of value")
    if (p.supply > MaxUnits - units) fail("the series is full")
    val erg = p.ergFor(units)
    val next = nextPool(p, p.box.value + (if (p.erg) amount else erg), p.cash + amount, p.reserveUnits - units, p.state)
    val spend = poolInput(p, _.depositRedeem).withCtxVar(4.toByte, intValue(0)).withCtxVar(5.toByte, intValue(quote.toInt))
    prepare(s"Deposit into series $seriesId",
      plan(Seq(spend), Seq(next, UTXO(Contract(myTree), MinBox, Seq(Token(p.lpId, units))))),
      Seq(s"${Units.amount(amount, p.market)} buys ${formatUnits(units, p.market)} units, ${Units.percent((BigInt(units) * 10000 / (p.supply + units)).toLong)} of the series",
        s"redeem from height ${p.terms.maturity}: there is no earlier way out except selling the units") ++
        stayNotes(p.terms) ++ (if (p.erg) Nil else Seq(s"plus ${Fmt.erg(erg)} for the units' part of the ERG the series lends with")) ++ notes)
  }

  private def checkDeposit(p: SeriesPool, amount: Long): Unit = {
    if (height.toLong + 1L >= p.terms.cutoff) fail(s"the series stopped taking deposits at height ${p.terms.cutoff}" +
      (if (p.terms.renews) "; it takes them again once its next cycle starts" else ""))
    if (amount < p.terms.minDeposit) fail(s"the series takes deposits of at least ${Units.amount(p.terms.minDeposit, p.market)}")
    val unknown = unknownRules(p.market, p.rules)
    if (unknown.nonEmpty) fail(s"the series runs a ${unknown.mkString(" and a ")} this client does not know, so it cannot say what backs its loans or what they earn")
  }

  /** A deposit left resting past the cutoff could fill in a later cycle its owner did not choose. */
  private def checkDepositExpiry(p: SeriesPool, expiry: Long): Unit =
    if (expiry > p.terms.cutoff) fail(s"a resting deposit must expire by the deposit cutoff, height ${p.terms.cutoff}, not at $expiry")

  /** A loan the pool counts and the index does not show is as unknown as one whose bond cannot be read. */
  private def doubtfulLoans(p: SeriesPool, held: Seq[SeriesPosition]): Long = held.count(_.doubtful) + math.max(0L, p.count - held.size)

  /** The live loans whose collateral an oracle prices under their repayment. */
  private def shortLoans(held: Seq[SeriesPosition]): Int = {
    val price = Try(oracle()).toOption.flatten
    held.map(_.state).collect { case LivePosition(b) => b }.count(b => price.exists(o => protocol.ratioBps(b, o.price).exists(_ < 10000L)))
  }

  /** What makes units of `p` worth less than its cash and every loan in full, which is how their worth is stated. */
  private[standard] def unitRisks(p: SeriesPool): Seq[String] = {
    val held = positions(p)
    val (off, short) = (doubtfulLoans(p, held), shortLoans(held))
    (if (off == 0L) Nil else Seq(s"WARNING: $off of the series' ${p.count} loan(s) ended in a liquidation or cannot be read, and still count in full above")) ++
      (if (short == 0) Nil else Seq(s"WARNING: $short live loan(s) hold less oracle-priced collateral than they repay, and count in full above"))
  }

  private def depositWarnings(p: SeriesPool, allowUnswept: Boolean): Seq[String] = {
    val held = positions(p)
    val off = doubtfulLoans(p, held)
    if (off > 0L && !allowUnswept)
      fail(s"$off of the series' ${p.count} loans ended in a liquidation, or cannot be read, and are not swept yet: " +
        "the price still counts them in full, so a deposit now could pay for a loss. Wait for the sweep (`sweep-series`), or pass --allow-unswept")
    val short = shortLoans(held)
    depthNotes(p) ++ (if (off == 0L) Nil else Seq(s"WARNING: $off loan(s) liquidated or not found still count in full in the price (--allow-unswept)")) ++
      (if (short == 0) Nil else Seq(s"WARNING: $short live loan(s) hold less oracle-priced collateral than they repay, but count in full in the price"))
  }

  /**
   * Burn `units` for their part of the cash the series holds. Until every position is swept that gives up the rest,
   * so it needs `early`. The last holder out closes the series and takes everything left.
   */
  def redeemSeries(seriesId: String, units: Option[Long], early: Boolean = false): Prepared = {
    val p = seriesPool(seriesId)
    val mine = unitsHeld(p)
    if (height.toLong < p.terms.maturity) fail(s"the series pays out from its maturity, height ${p.terms.maturity}; until then its units can be sold with `sell`" +
      (if (p.empty && mine == p.supply) ". This wallet holds every unit, so `close-series` can end the series now" else ""))
    val n = units.getOrElse(mine)
    if (n < 1L || n > mine) fail(s"this wallet holds ${formatUnits(mine, p.market)} units of the series")
    if (!p.empty && !early) fail(s"${p.count} loan(s) of ${Units.amount(p.face, p.market)} are not swept yet. Sweep them first " +
      "(`sweep-series`), or pass --early to take the cash now and give up those claims to the holders who stay")
    if (!p.empty && n >= p.supply) fail("someone must stay to own the loans not swept yet: redeem less than every unit")
    val (nano, tokens) = p.payout(n)
    val loss = if (p.empty) Nil else Seq(s"WARNING: gives up this wallet's part of ${Units.amount(p.face, p.market)} still to be swept, " +
      s"about ${Units.amount((BigInt(p.face) * n / p.supply).toLong, p.market)}")
    if (n == p.supply) {
      closing(p)
    } else {
      val next = nextPool(p, p.box.value - nano, if (p.erg) 0L else p.cash - tokens, p.reserveUnits + n, p.state)
      prepare(s"Redeem from series $seriesId", plan(Seq(poolInput(p, _.depositRedeem).withCtxVar(4.toByte, intValue(0))), Seq(next)),
        Seq(s"${formatUnits(n, p.market)} units pay ${Fmt.contents(nano, p.market.token.filter(_ => tokens > 0L).map(Token(_, tokens)).toSeq)}") ++ loss)
    }
  }

  private def unitsHeld(p: SeriesPool): Long = walletBoxes.flatMap(_.tokens).filter(_.id == p.lpId).map(_.amount).sum

  /** Burns every unit, all from this wallet, and takes all the pool holds. */
  private def closing(p: SeriesPool): Prepared = {
    val holders = walletBoxes.filter(_.tokens.exists(_.id == p.lpId))
    prepare(s"Close series ${p.lpId}", sweep(poolInput(p, _.depositRedeem) +: holders,
      burn = Seq(Token(p.lpId, Issued), p.box.tokens(1))),
      Seq(s"burns the last ${formatUnits(p.supply, p.market)} units and takes everything left: ${Fmt.contents(p.box.value, p.box.tokens.drop(2))}"))
  }

  /** End a series at any height. Whoever holds every unit may, while no loan is out: nobody else has a claim on it. */
  def closeSeries(seriesId: String): Prepared = {
    val p = seriesPool(seriesId)
    if (!p.empty) fail(s"the series has ${p.count} loan(s) not swept yet: it can close once each is settled and swept")
    val mine = unitsHeld(p)
    if (mine != p.supply) fail(s"this wallet holds ${formatUnits(mine, p.market)} of the series' ${formatUnits(p.supply, p.market)} units: " +
      s"only whoever holds every unit can close it. From its maturity, height ${p.terms.maturity}, any holder can redeem")
    closing(p)
  }

  // ─── renewal ──────────────────────────────────────────────────────────────

  /** What a renewal step can pay its sender: the sweep fee, or what the pool can spare of it. */
  private def renewalFee(p: SeriesPool): Long =
    math.max(0L, math.min(p.terms.sweepFee, if (p.erg) p.cash - p.terms.minLoan else p.ergReserve))

  /** Whether the contract would take a renewal step now, or why not. */
  private[standard] def renewalRefusal(p: SeriesPool): Option[String] = {
    val t = p.terms
    val now = height.toLong
    if (!t.renews) Some("the series does not renew: it closes after its maturity")
    else if (now < t.maturity) Some(s"the series runs until height ${t.maturity}")
    else if (!p.empty) Some(s"${p.count} loan(s) are not swept yet: the window opens once each is settled and swept")
    else if (now < t.windowEnd) Some(s"the withdrawal window is open until height ${t.windowEnd}")
    else if (p.cash < t.minLoan) Some(s"the series holds only ${Units.amount(p.cash, p.market)}, under its smallest loan, so it does not renew: its holders redeem")
    else if (p.supply < minRenewalUnits(p.market)) Some(s"the series has only ${formatUnits(p.supply, p.market)} units left, under the ${formatUnits(minRenewalUnits(p.market), p.market)} minimum to renew, so it does not renew: its holders redeem")
    else None
  }

  /**
   * Take a renewing series one step on, for at most its sweep fee: open the withdrawal window once every loan is settled,
   * or start the next cycle once the window has ended. The contract cannot see resting redemptions, so this refuses to
   * start a cycle past one that can be filled.
   */
  def renewSeries(seriesId: String): Prepared = {
    val p = seriesPool(seriesId)
    renewalRefusal(p).foreach(fail)
    val fee = renewalFee(p)
    val opening = p.terms.windowEnd == 0L
    val terms = if (opening) p.terms.opened(height.toLong + p.terms.window + QuoteAhead) else {
      val waiting = fillableIntents(p).map(_.box.id.toString).filter(id => Try(fillSeriesOrders(seriesId, Seq(id))).isSuccess)
      if (waiting.nonEmpty) fail(s"${waiting.size} resting redemption(s) can be filled first (`fill-series-orders $seriesId`): the next cycle would keep them in")
      p.terms.nextCycle(height.toLong)
    }
    val next = UTXO(Contract(p.box.input.getErgoTree), p.box.value - fee, p.box.tokens, p.box.registers.take(3).updated(1, longsValue(terms.values: _*)))
    prepare(if (opening) s"Open the withdrawal window of series $seriesId" else s"Start the next cycle of series $seriesId",
      plan(Seq(poolInput(p, _.renew).withCtxVar(4.toByte, intValue(0))), Seq(next)),
      (if (opening) Seq(s"holders can redeem until height ${terms.windowEnd}, and until someone starts the next cycle after that")
      else Seq(s"every loan now matures at height ${terms.maturity}, and deposits are open until ${terms.cutoff}",
        "units stay the same; whoever did not redeem is in for this cycle")) :+
        s"you keep ${Fmt.erg(fee)} from the series, less the miner fee")
  }

  // ─── resting orders ───────────────────────────────────────────────────────

  /**
   * ERG a SigUSD depositor sends along for the units' part of the pool's ERG. The part is only known at the fill, so
   * this carries half as much again as it is now; what is left returns with the units.
   */
  private def ergAllowance(p: SeriesPool, units: Long): Long = if (p.erg) 0L else p.ergFor(units) / 2L * 3L + MinBox

  /** Units a deposit resting to `expiry` should get at least: today's book at the latest fill, less five percent for loans that pay early. */
  private def restingMinimum(p: SeriesPool, amount: Long, expiry: Long): Long = {
    val last = math.min(expiry, p.terms.cutoff)
    math.max(1L, (BigInt(p.unitsFor(amount, last).getOrElse(fail("the series has no value left to buy into"))) * 95 / 100).toLong)
  }

  /** Leave a deposit for a batcher to fill at the pool's price then, for at least `minimum` units. */
  def queueDeposit(seriesId: String, amount: Long, minimum: Option[Long], fee: Long, expiry: Long, allowUnswept: Boolean = false): Prepared = {
    val p = seriesPool(seriesId)
    checkDeposit(p, amount)
    checkDepositExpiry(p, expiry)
    if (expiry > height.toLong + MaxQueuedDepositBlocks) fail(s"a deposit left for any batcher may rest at most $MaxQueuedDepositBlocks blocks, " +
      "since one of them may fill it before a loss is swept, at a price that still counts the loan in full")
    val notes = depositWarnings(p, allowUnswept)
    val last = math.min(expiry, p.terms.cutoff)
    if (p.depositRoundingLoss(amount, last))
      fail("this deposit would lose more than 1% to unit rounding because the series has too few units left per unit of value")
    val least = minimum.getOrElse(restingMinimum(p, amount, expiry))
    val units = p.unitsFor(amount, height.toLong).getOrElse(0L)
    postIntent(p, 0L, if (p.erg) Nil else p.market.token.map(Token(_, amount)).toSeq,
      if (p.erg) amount else ergAllowance(p, units), least, fee, expiry, s"Queue deposit into series $seriesId",
      Seq(s"deposits ${Units.amount(amount, p.market)} for at least ${formatUnits(least, p.market)} units (${formatUnits(units, p.market)} at this height)") ++ stayNotes(p.terms) ++
        (if (p.erg) Nil else Seq(s"carries ${Fmt.erg(ergAllowance(p, units))} for the units' part of the series' ERG; what is not needed comes back with them")) ++ notes)
  }

  /** Leave units for a batcher to redeem from maturity on: once every position is swept, or `early` for a stated minimum. */
  def queueRedemption(seriesId: String, units: Option[Long], minimum: Option[Long], early: Boolean, fee: Long, expiry: Long): Prepared = {
    val p = seriesPool(seriesId)
    val mine = walletBoxes.flatMap(_.tokens).filter(_.id == p.lpId).map(_.amount).sum
    val n = units.getOrElse(mine)
    if (n < 1L || n > mine) fail(s"this wallet holds ${formatUnits(mine, p.market)} units of the series")
    if (expiry <= p.terms.maturity) fail(s"the order would expire at $expiry, before redemptions open at height ${p.terms.maturity}")
    if (early && !minimum.exists(_ > 0L)) fail("an early redemption gives up loans not swept yet: name the least you accept with --min")
    val least = minimum.getOrElse(0L)
    postIntent(p, if (early) 2L else 1L, Seq(Token(p.lpId, n)), 0L, least, fee, expiry, s"Queue redemption from series $seriesId",
      Seq(s"redeems ${formatUnits(n, p.market)} units " + (if (early) "from maturity, even with loans still to be swept" else "once every loan is swept") +
        (if (least > 0L) s", for at least ${Units.amount(least, p.market)}" else "")))
  }

  private def postIntent(p: SeriesPool, action: Long, tokens: Seq[Token], nano: Long, minimum: Long, fee: Long, expiry: Long,
                         title: String, notes: Seq[String]): Prepared = {
    if (fee < StandardProtocol.MinBatchingFee) fail(s"the batcher fee must be at least ${Fmt.erg(StandardProtocol.MinBatchingFee)}")
    if (expiry <= height.toLong + 1L) fail(s"the expiry $expiry is not above the current height $height")
    if (minimum < 0L) fail("the minimum cannot be negative")
    val box = UTXO(series.market(p.market).intent, addAmount(addAmount(nano, fee), MinBox), tokens,
      Seq(bytesValue(hashOf(myTree)), bytesValue(p.lpId.getBytes), longsValue(action, minimum, fee, expiry)))
    prepare(title, plan(Seq.empty, Seq(box)), notes ++ Seq(
      s"any batcher fills it for its ${Fmt.erg(fee)} fee; from height $expiry anyone may return it to you for the same fee",
      "output 0 is the order: `cancel-series-order` takes it back at any time"))
  }

  /** What a pool transaction gives one resting order: its output, and its part of the change to the pool. */
  private case class Fill(intent: SeriesIntent, units: Long, erg: Long, tokens: Long, output: UTXO)

  /** Why a batcher cannot fill `i` now, or its fill at quote height `quote`. */
  private def fillOf(p: SeriesPool, i: SeriesIntent, quote: Long): Either[String, Fill] = {
    val now = height.toLong
    val name = s"${i.describe} ${i.box.id}"
    val tag = Seq(bytesValue(i.box.id.getBytes))
    if (i.lpId != p.lpId || i.market != p.market) Left(s"$name is for another series")
    else if (now + 1L >= i.expiry) Left(s"$name expired at height ${i.expiry}")
    else if (!discloses(i.ownerHash, i.box)) Left(s"$name does not disclose its owner's script (zcs1)")
    else {
      val owner = Contract(ownerTree(i.ownerHash, i.box, "owner"))
      // A long owner script needs more ERG than its order may carry. One such order must not stop those it would fill beside.
      def filled(f: Fill): Either[String, Fill] =
        if (boxSize(f.output) > MaxBoxSize) Left(s"$name: what it would get does not fit in a box with its owner's script")
        else if (f.output.value < minBoxValue(f.output)) Left(s"$name does not carry enough ERG for a box with its owner's script")
        else Right(f)
      if (i.deposit) {
        val units = p.unitsFor(i.amount, quote).getOrElse(0L)
        val erg = p.ergFor(units)
        val back = if (p.erg) MinBox else i.box.value - i.fee - erg
        if (now + 1L >= p.terms.cutoff) Left(s"$name: deposits stopped at height ${p.terms.cutoff}")
        else if (i.amount < p.terms.minDeposit) Left(s"$name is under the series' smallest deposit")
        else if (units < 1L || units < i.minimum) Left(s"$name would get ${formatUnits(units, p.market)} units, under its minimum ${formatUnits(i.minimum, p.market)}")
        else if (back < MinBox) Left(s"$name does not carry enough ERG for its part of the series' reserves")
        else filled(Fill(i, units, if (p.erg) i.amount else erg, if (p.erg) 0L else i.amount, UTXO(owner, back, Seq(Token(p.lpId, units)), tag)))
      } else {
        val (nano, tokens) = p.payout(i.amount)
        val paid = if (p.erg) nano else tokens
        if (now < p.terms.maturity) Left(s"$name: redemptions open at height ${p.terms.maturity}")
        else if (i.action == 1L && !p.empty) Left(s"$name waits until every loan is swept")
        else if (paid < i.minimum) Left(s"$name would get ${Units.amount(paid, p.market)}, under its minimum ${Units.amount(i.minimum, p.market)}")
        else filled(Fill(i, i.amount, nano, tokens, UTXO(owner, i.box.value - i.fee + nano,
          p.market.token.filter(_ => tokens > 0L).map(Token(_, tokens)).toSeq, tag)))
      }
    }
  }

  /** Fill up to 12 resting orders of one kind in one transaction, every one at the same price. */
  def fillSeriesOrders(seriesId: String, ids: Seq[String]): Prepared = {
    val p = seriesPool(seriesId)
    val intents = (if (ids.isEmpty) fillableIntents(p).map(_.box.id.toString) else ids.distinct)
      .map(id => series.asIntent(unspent(id)).getOrElse(fail(s"$id is not a resting series order")))
    if (intents.isEmpty) fail("no resting order can be filled now")
    if (intents.size > BatchLimit) fail(s"a pool transaction fills at most $BatchLimit orders")
    val deposit = intents.head.deposit
    if (intents.exists(_.deposit != deposit)) fail("deposits and redemptions cannot share a transaction")
    val quote = height.toLong + QuoteAhead
    val fills = intents.map(fillOf(p, _, quote).fold(fail, identity))
    val units = fills.map(_.units).sum
    val n = fills.size
    val base = poolInput(p, _.depositRedeem)
    val reward = intents.map(_.fee).sum
    val notes = fills.map(f => s"${f.intent.describe} ${f.intent.box.id}: ${formatUnits(f.units, p.market)} units " +
      (if (deposit) s"for ${Units.amount(f.intent.amount, p.market)}" else s"pay ${Fmt.contents(f.erg, p.market.token.filter(_ => f.tokens > 0L).map(Token(_, f.tokens)).toSeq)}")) :+
      s"you keep ${Fmt.erg(reward)} in batcher fees, less the miner fee"
    val boxes = intents.map(_.box)
    if (deposit) {
      if (p.supply > MaxUnits - units) fail("the series is full")
      val next = nextPool(p, p.box.value + fills.map(_.erg).sum, p.cash + fills.map(_.tokens).sum, p.reserveUnits - units, p.state)
      prepare(s"Fill $n deposit(s) into series $seriesId", plan(
        base.withCtxVar(4.toByte, intValue(n)).withCtxVar(5.toByte, intValue(quote.toInt)) +: boxes, fills.map(_.output) :+ next), notes)
    } else if (units == p.supply && p.empty) {
      // Every unit: the last order also gets the rounding dust and the pool's own box minimum.
      val dust = if (p.erg) 0L else p.cash - fills.map(_.tokens).sum
      val last = fills.last.output.addValue(p.box.value - fills.map(_.erg).sum)
      val closing = if (dust <= 0L) last else last.setTokens(Token(p.market.token.get, fills.last.tokens + dust))
      prepare(s"Close series $seriesId", plan(base +: boxes, fills.init.map(_.output) :+ closing,
        burn = Seq(Token(p.lpId, Issued), p.box.tokens(1))), notes)
    } else {
      if (units >= p.supply) fail("someone must stay to own the loans not swept yet: leave one order out")
      val next = nextPool(p, p.box.value - fills.map(_.erg).sum, if (p.erg) 0L else p.cash - fills.map(_.tokens).sum, p.reserveUnits + units, p.state)
      prepare(s"Fill $n redemption(s) from series $seriesId", plan(base.withCtxVar(4.toByte, intValue(n)) +: boxes, fills.map(_.output) :+ next), notes)
    }
  }

  /** The best-paying orders that fill together now: deposits before the cutoff, redemptions from maturity. */
  private[standard] def fillableIntents(p: SeriesPool, all: Seq[SeriesIntent] = seriesIntents()): Seq[SeriesIntent] = {
    val ready = all.filter(i => i.lpId == p.lpId).filter(i => fillOf(p, i, height.toLong + QuoteAhead).isRight)
      .sortBy(i => (-i.fee, i.box.id.toString))
    var units = 0L
    ready.filter(_.deposit == (height.toLong < p.terms.maturity)).filter { i =>
      val fits = i.deposit || p.empty || units + i.amount < p.supply
      if (fits) units += i.amount
      fits
    }.take(BatchLimit)
  }

  // ─── protected deposits ───────────────────────────────────────────────────

  /**
   * Leave a deposit that fills only in a Lithos miner's block, whose builder proves every unswept loan was live one block before, so
   * no hidden loss is in the price. It fills through a chain of transactions inside one block, which only a Lithos
   * miner's software can make; this client posts, cancels and refunds the order.
   */
  def queueProtected(seriesId: String, amount: Long, minimum: Option[Long], fee: Long, refundFee: Long, expiry: Long): Prepared = {
    val p = seriesPool(seriesId)
    checkDeposit(p, amount)
    checkDepositExpiry(p, expiry)
    if (fee < StandardProtocol.MinBatchingFee || refundFee < StandardProtocol.MinBatchingFee || refundFee > fee)
      fail(s"the fees must be at least ${Fmt.erg(StandardProtocol.MinBatchingFee)}, and the refund fee at most the fill fee")
    if (expiry <= height.toLong + 1L) fail(s"the expiry $expiry is not above the current height $height")
    if (p.depositRoundingLoss(amount, math.min(expiry, p.terms.cutoff)))
      fail("this deposit would lose more than 1% to unit rounding because the series has too few units left per unit of value")
    val units = p.unitsFor(amount, height.toLong).getOrElse(0L)
    val least = minimum.getOrElse(restingMinimum(p, amount, expiry))
    val nano = addAmount(addAmount(if (p.erg) amount else ergAllowance(p, units), fee), MinBox)
    val order = UTXO(series.market(p.market).lithosOrder, nano, if (p.erg) Nil else p.market.token.map(Token(_, amount)).toSeq,
      Seq(bytesValue(hashOf(myTree)), bytesValue(p.lpId.getBytes ++ p.slotToken.getBytes),
        longsValue(least, fee, refundFee, expiry), bytesValue(Array.emptyByteArray), longsValue(0L, 0L, 0L)))
    prepare(s"Queue protected deposit into series $seriesId", plan(Seq.empty, Seq(order)), Seq(
      s"deposits ${Units.amount(amount, p.market)} for at least ${formatUnits(least, p.market)} units",
      s"fills only beside a proof that all of the series' unswept loans were live at the block before, for ${Fmt.erg(fee)}, and only in a block a Lithos miner builds",
      "until Lithos miners' software fills these orders, it waits until it expires",
      s"from height $expiry anyone may return it to you for ${Fmt.erg(refundFee)}; `cancel-series-order` takes it back at any time") ++ stayNotes(p.terms))
  }

  // ─── cancel and refund ────────────────────────────────────────────────────

  def cancelSeriesOrder(id: String): Prepared = {
    val box = unspent(id)
    val owner = series.asIntent(box).map(_.ownerHash).orElse(series.asProtected(box).map(_.ownerHash))
      .getOrElse(fail(s"$id is not a resting series order"))
    prepare(s"Cancel series order $id", sweep(Seq(box, walletBoxAt(owner, "owner"))))
  }

  def refundSeriesOrder(id: String): Prepared =
    packed(s"Refund series order $id", Seq(seriesOrderRefund(unspent(id)).getOrElse(fail(s"$id is not a resting series order"))))

  /** Both kinds name their refund by index; the protected order's sits at its own input index, as `packed` places it. */
  private[standard] def seriesOrderRefund(box: InputUTXO): Option[Piece] = {
    def piece(owner: Array[Byte], fee: Long, expiry: Long, input: Int => InputUTXO): Piece = {
      if (height.toLong < expiry) fail(s"the series order expires at height $expiry; it can be refunded from then on")
      if (fee < 0L || box.value - fee < MinBox) fail("the order's fee leaves no box minimum: only its owner can cancel it")
      val refund = UTXO(Contract(ownerTree(owner, box, "owner")), box.value - fee, box.tokens, Seq(bytesValue(box.id.getBytes)))
      Piece(box.id.toString, input, Seq(refund), fee, s"returns ${Fmt.contents(refund.value, refund.tokens)} to the owner of " +
        s"series order ${box.id}, for its ${Fmt.erg(fee)} fee")
    }
    series.asIntent(box).map(i => piece(i.ownerHash, i.fee, i.expiry, n => box.withCtxVar(0.toByte, intValue(n))))
      .orElse(series.asProtected(box).map(o =>
        piece(o.ownerHash, o.refundFee, o.expiry, _ => box.withCtxVar(0.toByte, ErgoValue.of(2.toByte)))))
  }

  // ═══ SETTLEMENT ═══════════════════════════════════════════════════════════

  private def movedSlot(s: SeriesSlot, value: Long, tokens: Seq[Token], state: Byte, start: Long, count: Seq[Long] = Nil): UTXO = {
    def counted(i: Int) = count.lift(i).fold(Array.emptyByteArray)(java.nio.ByteBuffer.allocate(8).putLong(_).array)
    UTXO(Contract(s.box.input.getErgoTree), value, tokens, (0 to 2).map(i => bytesValue(counted(i))) ++
      Seq(bytesValue(s.ids), longsValue(s.terms.updated(9, start): _*), ErgoValue.of(state)))
  }

  /**
   * Bring a settled bond's payout into its position. A loan's own sale usually leaves the lending currency alone, which is
   * ready to sweep at once (in a SigUSD series with up to 0.01 ERG beside it). Collateral that sale did not sell goes to the
   * series' own auction. All of it is the series': the borrower got their part in the loan's sale.
   */
  def pullSlot(slotId: String): Prepared = {
    val s = slotOf(slotId)
    val asset = s.asset.getOrElse(fail("the position's bond is already pulled"))
    val vault = settlementsOf(asset).find(_.box.tokens.head.amount == 2L).getOrElse(fail(s"bond $asset has not settled"))
    val vaultIn = collecting(vault)
    slotBorrowerTree(s) // The slot names the borrower, so this transaction discloses them again.
    val cash = vault.liquidated && cashLot(s.market, vault.box.value, vault.proceeds)
    // The settlement rule takes a cash lot in. If this client cannot run it, the lot may wait in the auction instead.
    val old = height.toLong - vault.box.input.getCreationHeight > LastResortBlocks
    if (cash && !knownSettlement(s) && !old)
      fail("the series settles by a rule this client does not know, and the lot has not waited long enough to go without it")
    val auction = vault.liquidated && (!cash || !knownSettlement(s))
    val total = if (s.erg) vault.box.value else vault.proceeds.filter(t => s.market.token.contains(t.id)).map(_.amount).sum
    val next = movedSlot(s, addAmount(s.box.value - s.pullFee, vault.box.value), s.marker +: vault.proceeds,
      if (auction) Auctioning else Ready, if (auction) height.toLong else 0L, if (auction) Seq(SalePricing.Whole, total) else Nil)
    if (boxSize(next) > MaxBoxSize) fail(s"the position would be ${boxSize(next)} bytes with its collateral, above Ergo's $MaxBoxSize")
    val spend = if (cash && !auction) underRule(s) else s.box.withCtxVar(0.toByte, intValue(0))
    prepare(s"Pull position $slotId", plan(Seq(spend, vaultIn), Seq(next), burn = Seq(Token(asset, 3L))),
      Seq(if (!vault.liquidated) s"the loan was repaid: ${Units.amount(s.face, s.market)} is ready to sweep (`sweep-series` does both at once)"
        else if (auction) s"the loan's own sale raised ${Units.amount(total, s.market)}, and the series now sells the rest of the collateral from ${Units.percent(s.terms(4))} of the repayment, that included (`buy-slot`)"
        else s"the loan's own sale raised ${Units.amount(total, s.market)}, ready to sweep",
        s"you keep the ${Fmt.erg(s.pullFee)} pull fee, less the miner fee"))
  }

  /**
   * Buy from the collateral a position is auctioning, everything left unless `take` says less, for its share of the lot's
   * price now. The price only falls, so a later block still accepts it. Once it is nothing the lot goes whole, for free.
   * Under a settlement rule this client does not know, only the contract's own last resort is open, for all of it.
   */
  def buySlot(slotId: String, take: Take = TakeNeeded): Prepared = {
    val s = slotOf(slotId)
    if (!s.auctioning) fail("the position has no open auction")
    slotBorrowerTree(s)
    val m = s.market
    val known = knownSettlement(s)
    if (known && (s.left < 1L || s.left > SalePricing.Whole)) fail("the position's count of its lot is malformed: it cannot be bought")
    val whole = if (known) s.price(height.toLong) else s.lastResort(height.toLong).map(t => BigInt(t - s.held)).getOrElse(fail(
      s"the series settles by a rule this client does not know; anyone may buy the lot without it after height ${s.auctionEnd}"))
    val all = take match { case TakeNeeded | TakeAll | TakePart(10000L) => true; case _ => false }
    if (!all && !known) fail("without the settlement rule the lot sells only whole: leave out --percent and --pay")
    if (!all && whole == 0) fail("the lot is free now, and only goes whole: leave out --percent and --pay")
    val sold = if (all) s.left else share(take, s.left, whole, s.left)
    if (known) smallest(sold, s.left, whole, m)
    val after = if (all) 0L else s.left - sold
    val cost = if (known) SalePricing.cost(whole, 0L, sold) else whole
    if (!cost.isValidLong) fail("the auction price exceeds the supported amount range")
    val pay = cost.toLong
    val raised = addAmount(s.held, pay)
    val (keptErg, kept) = if (after == 0L) (0L, Nil) else s.stays(after)
    val base = movedSlot(s, if (s.erg) addAmount(s.box.value, pay) else MinBox + s.sweepFee + keptErg,
      (s.marker +: kept) ++ m.token.filter(_ => raised > 0L).map(Token(_, raised)), if (after == 0L) Ready else Auctioning, s.start,
      if (after == 0L) Nil else Seq(after, s.heldAtStart))
    val next = base.setValue(math.max(base.value, minBoxValue(base)))
    prepare(s"Buy the collateral of position $slotId", plan(Seq(if (known) underRule(s) else s.box.withCtxVar(0.toByte, intValue(0))), Seq(next)),
      boughtNotes(math.max(0L, s.box.value - next.value), s.lot, kept, pay, m, after) :+
        (s"the series then holds ${Units.amount(raised, m)} for the ${Units.amount(s.face, m)} repayment" +
          (if (after == 0L) ", ready to sweep" else s", and ${percentOf(after)} of the original lot stays on sale")))
  }

  /**
   * Return up to 12 finished positions to the pool: ones already in cash, and repaid ones straight from the bond
   * vault. Without ids, every one that is ready.
   */
  def sweepSeries(seriesId: String, slotIds: Seq[String] = Nil): Prepared = {
    val p = seriesPool(seriesId)
    val all = positions(p)
    val chosen = if (slotIds.isEmpty) all.filter(_.sweepable).take(BatchLimit)
      else slotIds.distinct.map(id => all.find(_.slot.box.id.toString == id).getOrElse(fail(s"$id is not a position of this series")))
    if (chosen.isEmpty) fail(s"none of the series' ${p.count} position(s) is ready to sweep")
    if (chosen.size > BatchLimit) fail(s"a sweep takes at most $BatchLimit positions")
    val parts = chosen.map { c =>
      val s = c.slot
      c.state match {
        case CashPosition => (s, s.box.value - s.sweepFee, s.held, None, s.sweepFee)
        case SettledPosition(v) if !v.liquidated =>
          (s, s.box.value - s.pullFee - s.sweepFee + v.box.value, if (s.erg) 0L else v.box.tokens(1).amount, Some(v), s.pullFee + s.sweepFee)
        case SettledPosition(_) => fail(s"position ${s.box.id} was liquidated: pull it first (`pull-slot`)")
        case AuctionPosition => fail(s"position ${s.box.id} is still selling its collateral (`buy-slot`)")
        case _ => fail(s"position ${s.box.id}'s loan has not settled")
      }
    }
    val slots = parts.map(_._1)
    val vaults = parts.flatMap(_._4)
    def less(i: Int, f: SeriesSlot => Long): Long = p.state(i) - slots.map(f).sum
    val nano = parts.map(_._2).sum
    val tokens = if (p.erg) 0L else parts.map(_._3).sum
    val next = nextPool(p, addAmount(p.box.value, nano), if (p.erg) 0L else p.cash + tokens, p.reserveUnits,
      Seq(p.count - slots.size, less(1, _.face), less(2, _.price), less(3, _.slope), less(4, _.reserve)))
    prepare(s"Sweep ${slots.size} position(s) into series $seriesId",
      plan((poolInput(p, _.sweepSlots).withCtxVar(4.toByte, intValue(0)) +: slots.map(_.box.withCtxVar(1.toByte, intValue(0)))) ++ vaults.map(_.box),
        Seq(next), burn = vaults.map(v => Token(v.asset, 3L))),
      Seq(s"returns ${Fmt.contents(nano, p.market.token.filter(_ => tokens > 0L).map(Token(_, tokens)).toSeq)} for " +
        s"${Units.amount(slots.map(_.face).sum, p.market)} of repayments due; ${p.count - slots.size} position(s) remain",
        s"you keep ${Fmt.erg(parts.map(_._5).sum)} in fees, less the miner fee"))
  }

  // ═══ REFILL ═══════════════════════════════════════════════════════════════

  /**
   * Sell a SigUSD series the ERG its loans need, for its SigUSD at the oracle price plus its premium: `amount`, or all it
   * still buys. A `gift` takes nothing for it, has no upper limit, and works when the series buys no more.
   */
  def refillSeries(seriesId: String, amount: Option[Long], gift: Boolean = false): Prepared = {
    val p = seriesPool(seriesId)
    if (p.erg) fail("an ERG series pays its costs from its own cash: only a SigUSD series needs refilling")
    if (p.cash < 1L) fail("the series holds no SigUSD right now: sweep a loan first")
    val gap = p.refillGap(height.toLong + 1L)
    val o = Try(oracle()).toOption.flatten
    val (added, paid) = if (gift) (amount.getOrElse(fail("name the gift with --amount <ERG>")), 0L) else {
      if (gap < MinRefill) fail(s"the series holds ${Fmt.erg(p.ergReserve)} and buys ERG only up to ${Fmt.erg(p.terms.ergTarget)}, " +
        s"until height ${p.terms.maturity - p.terms.minBlocks}; --gift adds more for nothing")
      val price = o.filter(x => height + 1 - x.created <= p.terms.oracleAge).getOrElse(fail(s"no oracle price under ${p.terms.oracleAge} blocks old"))
      readableOracle(price)
      val nano = amount.getOrElse(gap)
      if (nano > gap) fail(s"the series buys at most ${Fmt.erg(gap)} more")
      // The pool box must keep some SigUSD.
      val most = p.cash - 1L
      if (p.refillPays(nano, price.price) <= most) (nano, p.refillPays(nano, price.price))
      else if (amount.isDefined) fail(s"the series holds only ${Units.amount(p.cash, p.market)} to pay with")
      else ((BigInt(most) * price.price * 10000 / (100L * (10000L + p.terms.refillPremiumBps))).toLong + 1L, most)
    }
    if (added < MinRefill) fail(s"a refill adds at least ${Fmt.erg(MinRefill)}")
    if (!gift && paid < 1L) fail("that is too little ERG for the series to pay a cent for")
    val next = nextPool(p, addAmount(p.box.value, added), p.cash - paid, p.reserveUnits, p.state)
    prepare(s"Refill series $seriesId", plan(Seq(poolInput(p, _.refillErg).withCtxVar(4.toByte, intValue(0))), Seq(next),
      dataInputs = if (gift) Nil else o.map(_.box).toSeq),
      Seq(if (gift) s"gives the series ${Fmt.erg(added)}: every unit gains a part of it, and nothing comes back"
        else s"sells the series ${Fmt.erg(added)} for ${Units.amount(paid, p.market)}, the oracle price plus ${Units.percent(p.terms.refillPremiumBps)}",
        s"it then holds ${Fmt.erg(p.ergReserve + added)} to make loans with"))
  }

  // ═══ REFRESH ══════════════════════════════════════════════════════════════

  /** An old pool, re-created unchanged. It runs a pool operation, so nothing else of the series can share its transaction. */
  private[standard] def refreshPool(p: SeriesPool): Prepared = {
    val created = p.box.input.getCreationHeight.toLong
    if (!StandardProtocol.refreshable(created, height.toLong))
      fail(s"the pool was made at height $created; it can be refreshed from height ${created + StandardProtocol.RefreshAge + 1}")
    val value = StandardProtocol.refreshedValue(p.box.value, MinBox)
    prepare(s"Refresh series ${p.lpId}", plan(Seq(poolInput(p, _.refresh).withCtxVar(4.toByte, intValue(0))),
      Seq(UTXO(Contract(p.box.input.getErgoTree), value, p.box.tokens, p.box.registers.take(3), Some(height)))),
      Seq(s"re-creates the pool, made at height $created, for a ${Fmt.erg(p.box.value - value)} bounty"))
  }

  /** An old position, re-created unchanged. An ERG auction pays no bounty: its ERG is what the lot is priced by. */
  private[standard] def slotRefresh(s: SeriesSlot): Piece = {
    val created = s.box.input.getCreationHeight.toLong
    if (!StandardProtocol.refreshable(created, height.toLong))
      fail(s"position ${s.box.id} was made at height $created; it can be refreshed from height ${created + StandardProtocol.RefreshAge + 1}")
    slotBorrowerTree(s)
    val same = UTXO(Contract(s.box.input.getErgoTree), s.box.value, s.box.tokens, s.box.registers, Some(height))
    val floor = math.max(MinBox + s.sweepFee + (if (s.holding) s.pullFee else 0L), minBoxValue(same))
    val value = StandardProtocol.refreshedValue(s.box.value, floor)
    val kept = if (s.erg && s.auctioning) s.box.value else value
    Piece(s.box.id.toString, i => s.box.withCtxVar(9.toByte, intValue(i)), Seq(same.setValue(kept)), s.box.value - kept,
      s"refreshes position ${s.box.id}, made at height $created, for a ${Fmt.erg(s.box.value - kept)} bounty")
  }

  // ═══ BATCHING ═════════════════════════════════════════════════════════════

  /**
   * What series pools pay a batcher for now, given the scan's open orders and asks and the sources other work took. One
   * pool transaction at a time spends the pool box, so each pool's work is listed in the order it helps holders: collect
   * finished loans, then fill resting orders, then renew, then lend to the source paying most over the series' own minimum.
   */
  private[standard] def seriesWork(orders: Seq[StdOrder], asks: Seq[StdAsk], taken: Set[String],
                                   price: Option[OracleState]): Seq[Work] = {
    def alone(fee: Long) = fee > minerFee
    val now = height.toLong
    def old(box: InputUTXO) = StandardProtocol.refreshable(box.input.getCreationHeight.toLong, now)
    def packWork(summary: String, command: String, reward: Long, box: InputUTXO) =
      Work(summary, command, reward, Set(box.id.toString), Some(box.id.toString))
    val mints = seriesRequests().filter(r => alone(r.mintFee) && Try(mintSeries(r.box.id.toString)).isSuccess)
      .map(r => Work(s"mint a ${r.market} series maturing at ${r.terms.maturity}", s"mint-series ${r.box.id}", r.mintFee, Set(r.box.id.toString)))
    val intents = seriesIntents()
    val expired = (intents.filter(now >= _.expiry).map(_.box) ++ protectedOrders().filter(now >= _.expiry).map(_.box))
      .flatMap(b => Try(seriesOrderRefund(b)).toOption.flatten.map(b -> _)).filter(_._2.reward > 0L)
      .map { case (b, piece) => packWork(s"return expired series order ${b.id} to its owner", s"refund-series-order ${b.id}", piece.reward, b) }
    val used = scala.collection.mutable.Set(taken.toSeq: _*)
    val pools = seriesPools().filter(p => seriesVerified(p)).sortBy(_.lpId.toString).flatMap { p =>
      val pool = p.box.id.toString
      val held = positions(p)
      val pulls = held.collect { case SeriesPosition(s, SettledPosition(v)) if v.liquidated && v.collectable(now) && alone(s.pullFee) &&
        (knownSettlement(s) || Try(pullSlot(s.box.id.toString)).isSuccess) =>
        Work(s"pull the liquidated bond ${v.asset} into series ${p.lpId}", s"pull-slot ${s.box.id}", s.pullFee, Set(s.box.id.toString, v.box.id.toString))
      }
      // A lot nobody bought is free in the end, and holds up the series until someone takes it. That pays nothing, but its sweep then does.
      val unsold = held.collect { case SeriesPosition(s, AuctionPosition) if knownSettlement(s) && s.price(now) == 0 && s.sweepFee > 2L * minerFee &&
        (!walletAvailable || Try(buySlot(s.box.id.toString)).isSuccess) =>
        Work(s"take what nobody bought of series position ${s.box.id}, so that it can be swept", s"buy-slot ${s.box.id}", 0L, Set(s.box.id.toString))
      }
      val refreshes = held.filter(h => old(h.slot.box)).flatMap(h => Try(slotRefresh(h.slot)).toOption.map(h.slot -> _)).filter(_._2.reward > 0L)
        .map { case (s, piece) => packWork(s"refresh series position ${s.box.id}", s"refresh ${s.box.id}", piece.reward, s.box) }
      val sweeps = held.filter(_.sweepable).take(BatchLimit)
      val sweepFee = sweeps.map(h => h.slot.sweepFee + (if (h.slot.holding) h.slot.pullFee else 0L)).sum
      val sweepWork = if (sweeps.nonEmpty && alone(sweepFee)) Seq(Work(s"sweep ${sweeps.size} finished loan(s) into series ${p.lpId}",
        s"sweep-series ${p.lpId} ${sweeps.map(_.slot.box.id).mkString(" ")}", sweepFee,
        Set(pool) ++ sweeps.map(_.slot.box.id.toString) ++ sweeps.map(_.state).collect { case SettledPosition(v) => v.box.id.toString })) else Nil
      // A deposit waits while a liquidated loan is unswept: the price would charge the depositor for a loss.
      val clean = held.size == p.count && !held.exists(_.doubtful)
      val fills = if (now < p.terms.maturity && !clean) Nil else fillableIntents(p, intents)
      val fillFee = fills.map(_.fee).sum
      val fillWork = if (fills.nonEmpty && alone(fillFee)) Seq(Work(
        s"fill ${fills.size} ${if (fills.head.deposit) "deposit" else "redemption"}(s) of series ${p.lpId}",
        s"fill-series-orders ${p.lpId} ${fills.map(_.box.id).mkString(" ")}", fillFee, Set(pool) ++ fills.map(_.box.id.toString),
        group = Some(WorkGroup(s"fill-series-orders ${p.lpId}", fills.map(i => i.box.id.toString -> i.fee))))) else Nil
      // Redemptions first: a cycle must not start past one that a batcher could have filled.
      val step = renewalFee(p)
      val renew = if (fillWork.isEmpty && renewalRefusal(p).isEmpty && alone(step) && (!walletAvailable || Try(renewSeries(p.lpId.toString)).isSuccess))
        Seq(Work(if (p.terms.windowEnd == 0L) s"open the withdrawal window of series ${p.lpId}" else s"start the next cycle of series ${p.lpId}",
          s"renew-series ${p.lpId}", step, Set(pool))) else Nil
      def lending(id: String, bond: StdBond, paid: Long, seller: Long, primary: Boolean, refusal: => Option[String], flag: String): Option[(BigInt, String, Work)] =
        if (purchaseRefusal(p, bond, paid, seller, primary, price).orElse(refusal).nonEmpty) None
        else Some((BigInt(bond.repayment) - p.minimumFace(paid, now, primary, price.fold(0L)(_.price)), id,
          Work(s"lend ${Units.amount(paid, p.market)} from series ${p.lpId}", s"lend-series ${p.lpId} $flag $id", p.terms.fillFee, Set(pool, id))))
      // Worth doing once the premium on what the series still buys pays for the transaction.
      val gap = p.refillGap(now + 1L)
      val refill = price.toSeq.filter(_ => gap >= MinRefill).flatMap { o =>
        val gain = (BigInt(p.refillPays(gap, o.price)) * o.price / 100 - gap).toLong
        if (alone(gain) && Try(refillSeries(p.lpId.toString, Some(gap))).isSuccess)
          Seq(Work(s"sell ${Fmt.erg(gap)} to series ${p.lpId} for its loans' costs", s"refill-series ${p.lpId}", gain, Set(pool), ownFunds = true))
        else Nil
      }
      type Loan = (BigInt, String, Work)
      val loans: Seq[Loan] = if (!alone(p.terms.fillFee) || now >= p.terms.maturity) Nil else
        orders.filter(o => o.market == p.market && !used(o.box.id.toString)).flatMap(o => Try[Option[Loan]] {
          val (order, bond) = seriesOrder(p, o)
          fillBorrower(order)
          lending(o.box.id.toString, bond, order.principal, order.principalErg, primary = true, guardRefusal(order, bond, price), "--order")
        }.toOption.flatten.toSeq) ++
        asks.filter(a => a.market == p.market && a.token.amount == 1L && !used(a.box.id.toString)).flatMap(a => Try[Option[Loan]] {
          val (bond, paid) = seriesAsk(p, a)
          bondBorrowerTree(bond)
          if (!originVerified(bond)) None
          else lending(a.box.id.toString, bond, paid, MinBox, primary = false, saleGuardRefusal(a, bond, price), "--ask")
        }.toOption.flatten.toSeq)
      // As for offers: a loan that cannot be built must not keep the series from the next best.
      val loan = loans.sortBy { case (gain, id, _) => (-gain, id) }.find { case (_, id, w) =>
        !walletAvailable || Try(if (w.command.contains(" --order ")) lendToOrder(p.lpId.toString, id) else lendToAsk(p.lpId.toString, id)).isSuccess
      }
      loan.foreach { case (_, id, _) => used += id }
      val renewal = if (old(p.box) && alone(p.box.value - StandardProtocol.refreshedValue(p.box.value, MinBox)))
        Seq(Work(s"refresh the pool of series ${p.lpId}", s"refresh ${p.box.id}", p.box.value - StandardProtocol.refreshedValue(p.box.value, MinBox), Set(pool))) else Nil
      pulls ++ unsold ++ refreshes ++ sweepWork ++ fillWork ++ renew ++ refill ++ loan.map(_._3) ++ renewal
    }
    mints ++ expired ++ pools
  }
}
