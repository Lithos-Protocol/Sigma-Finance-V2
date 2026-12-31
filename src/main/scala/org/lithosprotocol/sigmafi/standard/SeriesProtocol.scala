package org.lithosprotocol.sigmafi
package standard

import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token}
import scorex.util.encode.Base16
import sigma.ast.ErgoTree

/**
 * The terms of a series, R5 of its pool: 30 every series has, then up to 8 parameters of its own rules. Only a renewal
 * changes any: the maturity, cutoff, first lending height and window end. Rates are simple yields in basis points per
 * 262800 blocks, amounts are raw units of the lending currency, and fees are nanoERG.
 */
case class SeriesTerms(values: Seq[Long]) {
  def baseBps: Long = values(0)
  def minBlocks: Long = values(1)
  def maturity: Long = values(2)
  def fillFee: Long = values(3)
  /** The liquidation reserve a new loan's bond carries, and the most of any bond's that the entry price counts. */
  def reserve: Long = values(4)
  def collateralFloorBps: Long = values(5)
  /** Deposits stop at this height. */
  def cutoff: Long = values(6)
  def minLoan: Long = values(7)
  def oracleAge: Long = values(8)
  def kinkBps: Long = values(9)
  def kinkRateBps: Long = values(10)
  def fullRateBps: Long = values(11)
  def capBps: Long = values(12)
  /** The mean of the rate curve over the first `lentBps` of the pool: what the loans that fill it that far pay on average. */
  def averageRateBps(lentBps: Long): Long = {
    val low = math.min(lentBps, kinkBps)
    val high = lentBps - low
    val below = BigDecimal(low) * (2 * BigDecimal(baseBps) + BigDecimal(kinkRateBps - baseBps) * low / kinkBps) / 2
    val above = BigDecimal(high) * (2 * BigDecimal(kinkRateBps) + BigDecimal(fullRateBps - kinkRateBps) * high / (10000 - kinkBps)) / 2
    if (lentBps <= 0L) baseBps else ((below + above) / lentBps).setScale(0, BigDecimal.RoundingMode.HALF_UP).toLong
  }
  def minDeposit: Long = values(13)
  def pullFee: Long = values(14)
  def sweepFee: Long = values(15)
  def openingBps: Long = values(16)
  def floorBps: Long = values(17)
  /** Blocks the auction's price takes to halve. */
  def fall: Long = values(18)
  def expiry: Long = values(19)
  def fallback: Long = values(20)
  def maxTokens: Long = values(21)
  /** First lending height, or 0 to lend at once. */
  def lendFrom: Long = values(22)
  def loanCharge: Long = values(23)
  def liquidationChargeBps: Long = values(24)
  /** ERG up to which a SigUSD series buys ERG with its SigUSD, and the premium over the oracle price it pays. */
  def ergTarget: Long = values(25)
  def refillPremiumBps: Long = values(26)
  /** Blocks each cycle moves the maturity by, or 0 for a series that closes after its maturity. */
  def cycle: Long = values(27)
  /** Least blocks holders have to leave between cycles, once every loan is settled. */
  def window: Long = values(28)
  /** Height the open withdrawal window ends, or 0 while the series runs. */
  def windowEnd: Long = values(29)
  def renews: Boolean = cycle > 0L
  /** Blocks from the deposit cutoff to maturity, the same in every cycle. */
  def gap: Long = maturity - cutoff
  /** The most blocks a cycle can hold the money of someone who missed the window before it. */
  def longestLock: Long = cycle + gap + window
  /** The terms with the dates a renewal moves left out: what a renewed pool still shares with its mint request. */
  def undated: Seq[Long] = if (!renews) values else Seq(2, 6, 22, 29).foldLeft(values)((v, i) => v.updated(i, 0L))
  /** The terms with a withdrawal window ending at `end`. */
  def opened(end: Long): SeriesTerms = SeriesTerms(values.updated(29, end))
  /** The next cycle's terms if it starts at `height`: the fewest whole cycles on that leave a window's length of deposits. */
  def nextCycle(height: Long): SeriesTerms = {
    val moved = (height + window - cutoff + cycle - 1L) / cycle * cycle
    SeriesTerms(values.updated(2, maturity + moved).updated(6, cutoff + moved).updated(22, 0L).updated(29, 0L))
  }
  /** Parameters only the series' own rules read. The default rules use none. */
  def extra: Seq[Long] = values.drop(SeriesProtocol.TermCount)

  /** The shortest cycle that fits deposits, the gap to maturity, a default's two auctions, a window and a day to spare. */
  def shortestCycle: BigInt =
    BigInt(gap) + BigInt(window) * 2 + SeriesProtocol.LoanSale + expiry + fallback + SeriesProtocol.CycleSlack

  /** ERG a new slot holds: two box floors and the fees that pull and sweep it. */
  def slotFunding: Long = 2L * MinBox + pullFee + sweepFee

  /**
   * Why no lend offer on the standard unit rule buys units of a series on these terms, or None. The pool lends on after such
   * a purchase, so ZC_Series_UnitClaim asks for an auction in which a loan's collateral cannot be had for nothing: one that
   * opens too high keeps every buyer out until the lot is free.
   */
  def unsoldToOffers: Option[String] =
    if (openingBps != SeriesProtocol.ClaimOpening || floorBps < SeriesProtocol.ClaimFloor)
      Some(s"its auction opens at ${Units.percent(openingBps)} and holds at ${Units.percent(floorBps)} of the repayment, and offers ask for " +
        s"exactly ${Units.percent(SeriesProtocol.ClaimOpening)} and at least ${Units.percent(SeriesProtocol.ClaimFloor)}")
    else if (fall < SalePricing.Halving)
      Some(s"its auction's price halves in $fall blocks, and offers ask for at least ${SalePricing.Halving}")
    else if (expiry < SeriesProtocol.ClaimPhase || fallback < SeriesProtocol.ClaimPhase)
      Some(s"its auction keeps its floor for $expiry blocks and its fallback takes $fallback, and offers ask for at least ${SeriesProtocol.ClaimPhase} each")
    else if (oracleAge > SeriesProtocol.ClaimOracleAge)
      Some(s"it lends on an oracle price up to $oracleAge blocks old, and offers ask for at most ${SeriesProtocol.ClaimOracleAge}")
    else None

  /** Why the mint would refuse these terms at `height`, in the contract's own order. */
  def problem(height: Long): Option[String] = {
    val v = values
    def within(x: Long, lo: Long, hi: Long) = x >= lo && x <= hi
    if (v.size < SeriesProtocol.TermCount || v.size > SeriesProtocol.MaxTerms)
      Some(s"a series has ${SeriesProtocol.TermCount} to ${SeriesProtocol.MaxTerms} terms, not ${v.size}")
    else if (minBlocks < 30L) Some("the shortest loan must be at least 30 blocks")
    else if (maturity > Int.MaxValue) Some("the maturity is out of range")
    else if (height >= cutoff) Some(s"deposits would already be closed: the cutoff $cutoff is not above height $height")
    else if (maturity - cutoff < minBlocks) Some(s"the deposit cutoff $cutoff leaves less than the shortest loan before maturity $maturity")
    else if ((maturity - cutoff) * 4L < maturity - height)
      Some(s"the deposit cutoff $cutoff leaves under a quarter of the life still to run before maturity $maturity")
    else if (lendFrom != 0L && (lendFrom <= height || lendFrom >= cutoff))
      Some(s"the first lending height $lendFrom must be above height $height and before the deposit cutoff $cutoff")
    else if (baseBps < 0L || baseBps > kinkRateBps || kinkRateBps > fullRateBps || fullRateBps > 1000000L)
      Some("the rates must not fall from base to kink to full, and stay within 10,000%")
    else if (!within(kinkBps, 1L, 9999L) || !within(capBps, kinkBps, 10000L))
      Some("the kink must lie inside 0% to 100% utilization, and the cap between the kink and 100%")
    else if (Seq(fillFee, pullFee, sweepFee).exists(!within(_, 2000000L, 1000000000L))) Some("each fee must be 0.002 to 1 ERG")
    else if (!within(reserve, SeriesProtocol.MinReserve, 1000000000L)) Some("the liquidation reserve must be 0.005 to 1 ERG")
    else if (!within(collateralFloorBps, 1L, 1000000L)) Some("the collateral floor must be above 0% and at most 10,000%")
    else if (minLoan < 1L || minDeposit < 1L) Some("the smallest loan and deposit must be at least 1 raw unit")
    else if (!within(oracleAge, 1L, 100000L)) Some("the oracle age must be 1 to 100000 blocks")
    else if (!within(maxTokens, 1L, 30L)) Some("a loan may carry at most 1 to 30 collateral tokens")
    else if (!within(loanCharge, 0L, 1000000000000L)) Some("the loan charge is out of range")
    else if (!within(liquidationChargeBps, 0L, 5000L)) Some("the liquidation charge must be at most 50%")
    else if (!within(ergTarget, 0L, 100000000000L) || !within(refillPremiumBps, 0L, 1000L))
      Some("the ERG target must be at most 100 ERG and the refill premium at most 10%")
    else if (floorBps < 0L || floorBps > openingBps || openingBps > 1000000L)
      Some("an auction opens at or above its floor, within 10,000%")
    else if (fall < 1L || fall > expiry || fallback < 1L || BigInt(expiry) + fallback > SeriesProtocol.MaxAuction)
      Some(s"an auction falls, then holds, then falls to nothing, all within ${SeriesProtocol.MaxAuction} blocks")
    else if (windowEnd != 0L) Some("a new series has no withdrawal window open")
    else if (cycle == 0L) { if (window == 0L) None else Some("a withdrawal window is for a series that renews") }
    else if (window < SeriesProtocol.MinWindow) Some(s"the withdrawal window must be at least ${SeriesProtocol.MinWindow} blocks")
    else if (BigInt(cycle) > BigInt(gap) * 4)
      Some(s"a cycle of $cycle blocks is over four times the $gap blocks from the deposit cutoff to maturity: set an earlier cutoff")
    else if (BigInt(cycle) < shortestCycle)
      Some(s"a cycle of $cycle blocks is too short for a slow default: with these terms it needs at least $shortestCycle")
    else None
  }
}

/**
 * A live series pool: R4 (unswept positions, their face, principal, slope and reserves), R5 the terms, R6 what it
 * trusts. The script proves nothing by itself; `StandardSeries.seriesVerified` checks who minted its units.
 */
case class SeriesPool(box: InputUTXO, market: Market, state: Seq[Long], terms: SeriesTerms, rules: SeriesRules) {
  import SeriesProtocol._

  def erg: Boolean = market.token.isEmpty
  def lpId: ErgoId = box.tokens.head.id
  def slotToken: ErgoId = box.tokens(1).id
  def reserveUnits: Long = box.tokens.head.amount
  def supply: Long = Issued - reserveUnits
  def count: Long = state(0)
  def face: Long = state(1)
  def principal: Long = state(2)
  def slope: Long = state(3)
  def reserves: Long = state(4)
  def empty: Boolean = count == 0L
  def cash: Long = if (erg) box.value - MinBox else box.tokens.lift(2).map(_.amount).getOrElse(0L)
  /** ERG a SigUSD pool pays loans' box minimums, reserves and fees from. */
  def ergReserve: Long = if (erg) 0L else box.value - MinBox

  /**
   * What the series is worth at `height`, times 10^6: its cash and every claim on a straight line from its price to
   * its face at maturity. An ERG series adds the reserves and box floors a sweep returns.
   */
  def scaledValue(height: Long): BigInt =
    (BigInt(cash) + face + (if (erg) BigInt(reserves) + BigInt(2L * MinBox) * count else BigInt(0))) * Scale -
      BigInt(slope) * (terms.maturity - height)
  def value(height: Long): Long = (scaledValue(height) / Scale).toLong

  /** Units a deposit of `amount` buys, quoted at `height`, rounded down. */
  def unitsFor(amount: Long, height: Long): Option[Long] = {
    val v = scaledValue(height)
    if (v <= 0) None else Some(BigInt(amount) * supply * Scale / v).filter(_.isValidLong).map(_.toLong)
  }
  /** Whether a deposit of `amount` at `height` loses more than 1% of its value to unit rounding. */
  def depositRoundingLoss(amount: Long, height: Long): Boolean = {
    val v = scaledValue(height)
    if (v <= 0) true
    else unitsFor(amount, height).forall(u => BigInt(u) * v * 100 < BigInt(amount) * supply * Scale * 99)
  }
  /** What `units` are worth on the same line, in the lending currency. */
  def worth(units: Long, height: Long): Long = (scaledValue(height) * units / Scale / supply).toLong

  /** ERG that buying `units` of a SigUSD series adds for its share of the pool's ERG, rounded up. */
  def ergFor(units: Long): Long = if (erg) 0L else {
    val backing = BigInt(ergReserve) + reserves + BigInt(3L * MinBox) * count
    ((backing * units + supply - 1) / supply).toLong
  }

  /** (nanoERG, lending token) that burning `units` takes from the cash held now. */
  def payout(units: Long): (Long, Long) = {
    def part(x: Long) = (BigInt(x) * units / supply).toLong
    (part(box.value - MinBox), if (erg) 0L else part(cash))
  }

  /** ERG a purchase takes from the pool besides an ERG price. `seller` is the ERG paid beside a token price. */
  def purchaseErg(primary: Boolean, seller: Long): Long =
    terms.slotFunding + terms.fillFee + (if (primary) terms.reserve else 0L) + (if (erg) 0L else seller)

  /** Cash plus principal after a purchase: the capital its utilization is measured on. */
  def capitalAfter(primary: Boolean): BigInt = BigInt(cash) + principal - (if (erg) purchaseErg(primary, 0L) else 0L)
  def withinCap(price: Long, primary: Boolean): Boolean =
    (BigInt(principal) + price) * 10000 <= capitalAfter(primary) * terms.capBps
  /** Deployed principal over capital, in bps. */
  def utilizationBps: Long = if (principal == 0L) 0L else (BigInt(principal) * 10000 / (BigInt(cash) + principal)).toLong

  /**
   * What `nano` ERG costs the series in its lending currency, rounded up. `rate` is the oracle's nanoERG per USD, read
   * only by a SigUSD series, which pays its refill premium on top to buy that ERG back.
   */
  def costOf(nano: Long, rate: Long): BigInt = if (erg) BigInt(nano) else {
    val down = BigInt(rate) * 10000
    (BigInt(nano) * 100 * (10000L + terms.refillPremiumBps) + down - 1) / down
  }

  /** Fixed currency cost of one loan: the per-loan charge and the ERG the pool pays for it and never gets back. */
  def fixedCharge(rate: Long): BigInt =
    costOf(terms.fillFee + terms.pullFee + terms.sweepFee + (if (erg) 0L else 1000000L), rate) + terms.loanCharge

  /** What the series is owed out of a liquidation: the repayment, the charge on it, and the reserve that was spent. */
  def owed(face: Long, counted: Long, rate: Long): Long =
    (BigInt(face) + BigInt(face) * terms.liquidationChargeBps / 10000 + costOf(counted, rate)).toLong

  /** ERG a SigUSD series would still buy at `height`. */
  def refillGap(height: Long): Long =
    if (erg || height >= terms.maturity - terms.minBlocks) 0L else math.max(0L, terms.ergTarget - ergReserve)

  /** SigUSD it pays for `nano` ERG at most, rounded down. */
  def refillPays(nano: Long, rate: Long): Long =
    (BigInt(nano) * 100 * (10000L + terms.refillPremiumBps) / (BigInt(rate) * 10000)).toLong

  /**
   * What all units together repay at maturity if each loan in `counted` is repaid: the pool's cash, their faces, and in
   * ERG what a sweep returns beside them. A SigUSD pool's SigUSD may still buy ERG, so what that can cost now is left out, as
   * is the sweep fee an ERG pool that renews may pay for opening its window.
   * The most ZC_Series_UnitClaim accepts from `height` on, with `rate` the oracle's nanoERG per USD.
   */
  def repays(counted: Seq[SeriesSlot], height: Long, rate: Long): BigInt =
    BigInt(cash) + counted.map(s => BigInt(s.face) + (if (erg) BigInt(s.reserve) + 2L * MinBox else BigInt(0))).sum -
      (if (erg && terms.renews) terms.sweepFee else 0L) - (if (rate <= 0L) 0L else refillPays(refillGap(height), rate))

  /**
   * The smallest repayment a purchase at `price` accepts from `start`: the average of the rate curve over the
   * utilization it uses, for the blocks to maturity, plus the fixed charge at the oracle price `rate`. The curve's exact area, rounded up.
   */
  def minimumFace(price: Long, start: Long, primary: Boolean, rate: Long): BigInt = {
    val total = capitalAfter(primary)
    val kink = BigInt(terms.kinkBps)
    val low = 10000 - kink
    val (rb, ro, rm) = (BigInt(terms.baseBps), BigInt(terms.kinkRateBps), BigInt(terms.fullRateBps))
    val edge = total * kink
    def area(x: BigInt): BigInt =
      if (x <= edge) low * (2 * rb * edge * x + (ro - rb) * x * x)
      else {
        val z = x - edge
        low * (rb + ro) * edge * edge + 2 * ro * z * edge * low + (rm - ro) * z * z * kink
      }
    if (total <= 0) return BigInt(Long.MaxValue)
    val interest = (area((BigInt(principal) + price) * 10000) - area(BigInt(principal) * 10000)) * (terms.maturity - start)
    val unit = 2 * edge * low * 10000 * StandardProtocol.Year
    BigInt(price) + fixedCharge(rate) + (interest + unit - 1) / unit
  }
}

/** One bond in a series' custody. R9: 0 holding the bond, 1 its collateral at auction, 2 cash for a sweep. */
case class SeriesSlot(box: InputUTXO, market: Market, ids: Array[Byte], terms: Seq[Long], state: Byte) {
  import SeriesProtocol._
  def erg: Boolean = market.token.isEmpty
  def holding: Boolean = state == Holding
  def auctioning: Boolean = state == Auctioning
  def ready: Boolean = state == Ready
  def lpId: ErgoId = new ErgoId(ids.take(32))
  def borrowerHash: Array[Byte] = borrowerOf(ids)
  /** The settlement rule its series chose. */
  def settlementHash: Array[Byte] = ids.drop(64)
  def asset: Option[ErgoId] = if (holding) Some(box.tokens.head.id) else None
  def marker: Token = if (holding) box.tokens(1) else box.tokens.head
  def face: Long = terms(0)
  def price: Long = terms(1)
  def pullFee: Long = terms(2)
  def sweepFee: Long = terms(3)
  def start: Long = terms(9)
  def slope: Long = terms(10)
  def reserve: Long = terms(11)
  /** What a default owes the series, which its collateral had to cover. The settlement rule does not read it. */
  def owed: Long = terms(12)
  /** What the loan cost the series, in its lending currency. */
  def costs: Long = terms(13)
  /** The slot's own ERG funding after a pull, which is not proceeds. */
  def base: Long = 2L * MinBox + sweepFee
  /** Lending currency already in a pulled slot. */
  def held: Long = market.token.fold(box.value - base)(id => box.tokens.drop(1).filter(_.id == id).map(_.amount).sum)
  /** What the auction's buyer takes: every token but the slot's own and the currency. */
  def lot: Seq[Token] = box.tokens.drop(1).filterNot(t => market.token.contains(t.id))
  def auctionEnd: Long = start + terms(7) + terms(8)

  /** What is left of an auction's lot in billionths, and the lending currency the slot held when it opened (R4 and R5). */
  def left: Long = countedLong(4)
  def heldAtStart: Long = countedLong(5)
  private def countedLong(r: Int): Long = bytesReg(box, r).filter(_.length == 8).map(java.nio.ByteBuffer.wrap(_).getLong).getOrElse(0L)
  /** The lot's ERG in a token market: all over the slot's own floor. */
  def lotErg: Long = if (erg) 0L else math.max(0L, box.value - MinBox - sweepFee)

  /** What the whole original lot costs at `height` by the standard settlement rule. Nothing once its fallback has run out. */
  def price(height: Long): BigInt =
    SalePricing.backupPrice(face, terms(4), terms(5), terms(6), height - start, heldAtStart, terms(7), terms(8))
  /** What stays of the lot when it goes to `after` billionths: its ERG and its tokens. */
  def stays(after: Long): (Long, Seq[Token]) = (SalePricing.stays(lotErg, left, after),
    if (after == 0L) Nil else lot.map(t => Token(t.id, SalePricing.stays(t.amount, left, after))))

  /**
   * Currency the slot must hold for anyone to buy the lot without the settlement rule, once the whole auction has run
   * out: what it holds now, and an extra that falls from the opening price to nothing. None before that.
   */
  def lastResort(height: Long): Option[Long] = {
    val late = height - auctionEnd
    if (!auctioning || late <= 0L) None else {
      val left = BigInt(math.max(0L, LastResortBlocks - late))
      val den = BigInt(10000L) * LastResortBlocks
      Some(held + ((BigInt(face) * terms(4) * left + den - 1) / den).toLong)
    }
  }

}

/**
 * Units of a series as a claim a lend offer buys (ZC_Series_UnitClaim). `counted` are the loans shown to be live and as well
 * covered as the offer asks, by bond asset id; `others` are the pool's other slots, by box id, which count as nothing for
 * the reasons in `left`. All units together repay at least `repayment` at maturity if the counted loans do.
 */
case class UnitClaim(pool: SeriesPool, request: InputUTXO, oracle: OracleState, counted: Seq[(SeriesSlot, StdBond)],
                     others: Seq[SeriesSlot], left: Seq[String], repayment: Long) {
  def longs: Seq[Long] = Seq(repayment, pool.supply, pool.terms.maturity)
  /** In the order the rule reads them, from the pool on. */
  def dataInputs: Seq[InputUTXO] =
    Seq(pool.box, oracle.box) ++ counted.map(_._1.box) ++ counted.map(_._2.box) ++ others.map(_.box)
}

/** A resting order for a series pool. Action 0 deposits, 1 redeems once every position is swept, 2 redeems early. */
case class SeriesIntent(box: InputUTXO, market: Market, ownerHash: Array[Byte], lpId: ErgoId, terms: Seq[Long]) {
  def action: Long = terms(0)
  def deposit: Boolean = action == 0L
  def minimum: Long = terms(1)
  def fee: Long = terms(2)
  def expiry: Long = terms(3)
  /** Capital to lend, or units to redeem. */
  def amount: Long = if (deposit && market.token.isEmpty) box.value - fee - MinBox else box.tokens.head.amount
  def describe: String = action match {
    case 0L => "deposit"
    case 1L => "redemption after every position is swept"
    case _ => "early redemption"
  }
}

/** A series waiting for a batcher to mint it. */
case class SeriesRequest(box: InputUTXO, market: Market, creatorHash: Array[Byte], terms: SeriesTerms,
                         rules: SeriesRules, mintFee: Long, ergReserve: Long, metadata: Seq[Array[Byte]]) {
  def slotToken: Token = box.tokens.head
  def seed: Long = if (market.token.isEmpty) box.value - mintFee - 2L * MinBox else box.tokens(1).amount
  def units: Long = seed * SeriesProtocol.unitsPerRaw(market)
}

/** A deposit that only a Lithos miner's block fills, after proving every position was live at the previous block. */
case class SeriesProtectedOrder(box: InputUTXO, market: Market, ownerHash: Array[Byte], ids: Array[Byte],
                                terms: Seq[Long], progress: Seq[Long]) {
  def lpId: ErgoId = new ErgoId(ids.take(32))
  def minimum: Long = terms(0)
  def fillFee: Long = terms(1)
  def refundFee: Long = terms(2)
  def expiry: Long = terms(3)
  def amount: Long = if (market.token.isEmpty) box.value - fillFee - MinBox else box.tokens.head.amount
}

/** Reads the series boxes over the pinned trees. */
class SeriesProtocol(val contracts: SeriesContracts) {
  import SeriesProtocol._

  def market(m: Market): SeriesMarket = contracts.market(m)

  private def marketWhere(tree: ErgoTree, of: SeriesMarket => Contract): Option[Market] =
    Market.withOracle.find(m => sameTree(tree, of(market(m)).ergoTree))

  private def template(of: SeriesMarket => Contract): String = Base16.encode(templateHash(of(market(Market.Erg)).ergoTree))
  val poolTemplate: String = template(_.guard)
  val requestTemplate: String = template(_.mint)
  val intentTemplate: String = template(_.intent)
  val protectedTemplate: String = template(_.lithosOrder)

  def asPool(box: InputUTXO): Option[SeriesPool] = for {
    m <- marketWhere(box.input.getErgoTree, _.guard)
    if box.tokens.size == 2 || (box.tokens.size == 3 && m.token.contains(box.tokens(2).id))
    if box.tokens.head.amount > MaxUnits && box.tokens.head.amount < Issued
    state <- longsReg(box, 4) if state.length == 5
    terms <- longsReg(box, 5) if terms.length >= TermCount && terms.length <= MaxTerms
    pins <- bytesReg(box, 6) if pins.length == 160
    c = market(m)
    if pins.slice(32, 64).sameElements(c.slot.hashedPropBytes) && pins.slice(64, 96).sameElements(c.intent.hashedPropBytes)
  } yield SeriesPool(box, m, state.toSeq, SeriesTerms(terms.toSeq),
    SeriesRules(pins.take(32), pins.slice(96, 128), pins.drop(128)))

  def asSlot(box: InputUTXO): Option[SeriesSlot] = for {
    m <- marketWhere(box.input.getErgoTree, _.slot)
    ids <- bytesReg(box, 7) if ids.length == SlotIds
    terms <- longsReg(box, 8) if terms.length >= SlotTerms && terms.length <= SlotTerms + MaxTerms - TermCount
    state <- byteReg(box, 9) if state >= Holding && state <= Ready
    if box.tokens.size >= (if (state == Holding) 2 else 1)
  } yield SeriesSlot(box, m, ids, terms.toSeq, state)

  def asIntent(box: InputUTXO): Option[SeriesIntent] = for {
    m <- marketWhere(box.input.getErgoTree, _.intent)
    owner <- bytesReg(box, 4) if owner.length == 32
    id <- bytesReg(box, 5) if id.length == 32
    terms <- longsReg(box, 6) if terms.length == 4 && terms(0) >= 0L && terms(0) <= 2L
    if terms(1) >= (if (terms(0) == 2L) 1L else 0L) && terms(2) >= StandardProtocol.MinBatchingFee
    if box.value - terms(2) >= MinBox
    lp = new ErgoId(id)
    if (if (terms(0) != 0L) box.tokens.size == 1 && box.tokens.head.id == lp
        else if (m.token.isEmpty) box.tokens.isEmpty && box.value - terms(2) > MinBox
        else box.tokens.size == 1 && m.token.contains(box.tokens.head.id))
  } yield SeriesIntent(box, m, owner, lp, terms.toSeq)

  def asRequest(box: InputUTXO): Option[SeriesRequest] = for {
    m <- marketWhere(box.input.getErgoTree, _.mint)
    hashes <- bytesReg(box, 7) if hashes.length == RequestHashes
    config <- longsReg(box, 8) if config.length >= TermCount + 2 && config.length <= MaxTerms + 2
    metadata <- bytesListReg(box, 9) if metadata.size == 3
    if box.tokens.size == (if (m.token.isEmpty) 1 else 2) && box.tokens.head.amount == Long.MaxValue
    if m.token.forall(id => box.tokens(1).id == id)
  } yield SeriesRequest(box, m, hashes.take(32), SeriesTerms(config.toSeq.drop(2)),
    SeriesRules(hashes.slice(32, 64), hashes.slice(64, 96), hashes.drop(96)), config(0), config(1), metadata)

  def asProtected(box: InputUTXO): Option[SeriesProtectedOrder] = for {
    m <- marketWhere(box.input.getErgoTree, _.lithosOrder)
    owner <- bytesReg(box, 4) if owner.length == 32
    ids <- bytesReg(box, 5) if ids.length == 64
    terms <- longsReg(box, 6) if terms.length == 4
    progress <- longsReg(box, 8) if progress.length == 3
    if m.token.fold(box.tokens.isEmpty)(id => box.tokens.size == 1 && box.tokens.head.id == id)
  } yield SeriesProtectedOrder(box, m, owner, ids, terms.toSeq, progress.toSeq)

  def isSlot(tree: ErgoTree): Boolean = marketWhere(tree, _.slot).isDefined
  def isRequest(tree: ErgoTree): Boolean = marketWhere(tree, _.mint).isDefined
  /** Whether `tree` is a series box naming its owner in R4. A mint request names its creator first in R7 instead. */
  def namesOwner(tree: ErgoTree): Boolean =
    Seq[SeriesMarket => Contract](_.intent, _.lithosOrder).exists(marketWhere(tree, _).isDefined)

  def nameOf(tree: ErgoTree): Option[String] =
    contracts.entries.find(e => !e.expression && sameTree(tree, e.contract.ergoTree)).map(e => s"ZC_Series_${e.name} ${e.market}")
}

object SeriesProtocol {
  val TermCount = 30
  /** With the most parameters a series' own rules may add. */
  val MaxTerms = 38
  /** A mint request's R7: the creator's script hash, then the hashes of the three rules. */
  val RequestHashes = 128
  /** A slot's R7: its series' unit id, the borrower's script hash and the settlement rule's hash. */
  val SlotIds = 96
  def borrowerOf(ids: Array[Byte]): Array[Byte] = ids.slice(32, 64)
  /** Fields of a slot's R8 before those parameters. */
  val SlotTerms = 14
  /** Blocks over which a lot no settlement rule has sold falls to nothing, once its auction has run out. */
  val LastResortBlocks = 2160L
  /** The most blocks a series' own auction and its fallback last together, and what a cycle keeps for a loan's own sale before it. */
  val MaxAuction = 180L
  val LoanSale = 180L
  /** The shortest withdrawal window, about a day, and what the client gives a renewing series by default. */
  val MinWindow = 720L
  val DefaultWindow = 2160L
  /** What a lend offer asks of the auction of a pool whose units it buys: opening and floor in bps, blocks before and after the floor ends, and the oldest price it lends on. */
  val ClaimOpening = 11000L
  val ClaimFloor = 8000L
  val ClaimPhase = 90L
  val ClaimOracleAge = 720L
  /** Blocks a cycle keeps to spare, so that late batching does not make a renewal skip one. */
  val CycleSlack = 720L
  /**
   * Whether a liquidated bond left `nano` ERG and `tokens` that are the series' own currency already. Such a lot is
   * divided at the pull instead of sold, as the slot and the settlement rule have it.
   */
  def cashLot(m: Market, nano: Long, tokens: Seq[Token]): Boolean =
    tokens.forall(t => m.token.contains(t.id)) && (m.token.isEmpty || nano <= StandardProtocol.SpareLotErg)
  /** The least liquidation reserve a series may set, which is then the least in any bond it buys. */
  val MinReserve = 5000000L
  /** The least ERG one refill adds. */
  val MinRefill = 10000000L
  /** N: circulating units never pass it, so 2N+1 issued units leave a majority with the genuine pool. */
  val MaxUnits: Long = 1000000000000000L
  val Issued: Long = 2L * MaxUnits + 1L
  val Scale: BigInt = BigInt(1000000L)

  val Holding: Byte = 0
  val Auctioning: Byte = 1
  val Ready: Byte = 2

  /** Slots or intents one pool transaction takes. */
  val BatchLimit = 12
  /** Blocks a deposit's quote height and a window's end may lead inclusion, and a purchase's stamp may trail it. */
  val QuoteAhead = 8L
  /** Blocks a deposit left for any batcher rests by default, about an hour, and the most it may. */
  val QueuedDepositBlocks = 30L
  val MaxQueuedDepositBlocks = 60L
  /** Where the client opens a series' auction by default: the loan's own sale already offered its collateral down to this. */
  val DefaultOpening = 11000L

  /** The mint's smallest seeds, in raw units. */
  def minimumSeed(m: Market): Long = if (m.token.isEmpty) 100000000L else 1000L
  /** Units the seed gets per raw unit of the currency, so both markets start with fine enough shares. */
  def unitsPerRaw(m: Market): Long = if (m.token.isEmpty) 1L else 1000000L
  /** Least circulating units a renewing series needs to open a window or start its next cycle (matches PoolMint). */
  def minRenewalUnits(m: Market): Long = minimumSeed(m) * unitsPerRaw(m)
  def unitDecimals(m: Market): Int = if (m.token.isEmpty) 9 else 8

  def formatUnits(n: Long, m: Market): String =
    (BigDecimal(n) / BigDecimal(10).pow(unitDecimals(m))).bigDecimal.stripTrailingZeros.toPlainString

  /** The series this client builds with: the pinned trees. */
  lazy val pinned: SeriesProtocol = new SeriesProtocol(SeriesPins.load)
}
