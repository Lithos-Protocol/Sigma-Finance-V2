package org.lithosprotocol.sigmafi
package standard

import org.lithosprotocol.sigmafi.app.Protocol._
import org.ergoplatform.sdk.ErgoId
import scorex.util.encode.Base16
import sigma.ast.ErgoTree
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token}

/** How a bond may be liquidated: the expression its R8 names. */
sealed trait LiquidationRule {
  def name: String
  def expression: Contract
}

/** ZC_Standard_AuctionLiquidation: nothing before maturity, then the lender's vault sells the collateral for the debt. */
case class AtMaturity(expression: Contract) extends LiquidationRule {
  def name = "maturity sale"
}

/**
 * ZC_Standard_ERG_SigUSD_Liquidation: the same sale, from maturity on or as soon as a fresh USD oracle price puts the
 * collateral strictly below the borrower's ratio. The oracle decides when, never at what price. One expression serves
 * every market: it reads the loan's currency from the bond.
 */
case class OracleRatio(expression: Contract) extends LiquidationRule {
  def name = "oracle ratio"
}

/** What a liquidation does with a bond's collateral at one height. Anyone may send it, and keeps the fee reserve. */
sealed trait Liquidation

/**
 * No sale is needed. The lender's plain vault gets `vaultErg` and `proceeds`; `back` is what the borrower gets, None
 * when nothing is due. `whole`: all the collateral goes to the lender.
 */
case class SettleNow(vaultErg: Long, proceeds: Seq[Token], back: Option[(Long, Seq[Token])], whole: Boolean) extends Liquidation

/** All the collateral goes to the lender's vault, which sells it from `start`, in basis points of the repayment. */
case class StartSale(start: Long) extends Liquidation

/**
 * A loan's collateral on sale from the lender's vault (ZC_Standard_VaultSale), as the vault's R7 and R8 give it. `left` is
 * what is unsold in billionths of the original lot, `own` the loan's currency the lot held at the start.
 */
case class LoanSale(box: InputUTXO, market: Market, repayment: Long, start: Long, began: Long, left: Long, own: Long,
                    borrowerHash: Array[Byte]) {
  import StandardProtocol.taken
  def erg: Boolean = market.token.isEmpty
  val debt: Long = SalePricing.debt(repayment).toLong
  /** What has been raised: every unit of the loan's currency in the vault, the lot's own included. */
  def held: Long = market.token.fold(box.value)(id => box.tokens.drop(1).filter(_.id == id).map(_.amount).sum)
  def missing: Long = debt - held
  /** What is for sale besides the currency: the tokens, and for a token loan the ERG over the box's own minimum. */
  def lot: Seq[Token] = box.tokens.drop(1).filterNot(t => market.token.contains(t.id))
  def lotErg: Long = if (erg) 0L else math.max(0L, box.value - MinBox)
  /** The whole original lot's price at `height`, the currency it held at the start included. */
  def price(height: Long): BigInt = SalePricing.price(repayment, start, height - began)
  /** The first height at which the price is the debt, from when on the holder may collect. */
  def collectableFrom: Long = began + Iterator.from(0).find(t => SalePricing.atDebt(repayment, start, t)).get
  /** The first height at which the holder collects without the sale rule, whatever it says. */
  def lastResort: Long = box.input.getCreationHeight.toLong + SalePricing.LastResort + 1L
  /** What going from `left` to `after` costs at `height`. */
  def cost(height: Long, after: Long): BigInt = SalePricing.cost(price(height), own, left - after)
  /** The most billionths of the lot `amount` pays for at `height`. */
  def bought(height: Long, amount: BigInt): Long = taken(amount, price(height) - own, left)
  /** What stays of the lot after a purchase, rounded against the buyer: its ERG and its tokens. */
  def stays(after: Long): (Long, Seq[Token]) = (SalePricing.stays(lotErg, left, after),
    if (after == 0L) Nil else lot.map(t => Token(t.id, SalePricing.stays(t.amount, left, after))))
}

/** How much of a lot on sale to buy. */
sealed trait Take
/** What brings a loan's sale to its end: the rest of the debt, for its share of the lot. Everything left in other sales. */
case object TakeNeeded extends Take
case object TakeAll extends Take
/** Basis points of what is left now. */
case class TakePart(bps: Long) extends Take
/** As much as `amount` of the loan's currency buys. */
case class TakeFor(amount: Long) extends Take

/**
 * A simple block yield moving in a straight line between two heights: the start yield up to `start`, the end
 * yield from `end` on. Yields are bps per 262800 blocks. The payload of the yield pricing expressions, which
 * compare exactly as this does: the yield at a height is `rate / span`.
 */
case class YieldLine(start: Long, startBps: Long, end: Long, endBps: Long) {
  def valid: Boolean = startBps >= 0L && endBps >= 0L && end > start
  def terms: Seq[Long] = Seq(start, startBps, end, endBps)
  def fixed: Boolean = startBps == endBps

  /** The yield at `height`, exactly `rate / span` bps. */
  def at(height: Long): (BigInt, BigInt) = {
    val h = height.max(start).min(end)
    val span = BigInt(end) - start
    (BigInt(startBps) * span + (BigInt(endBps) - startBps) * (BigInt(h) - start), span)
  }

  /** The yield at `height` in whole bps, rounded down, for display. */
  def bpsAt(height: Long): Long = { val (r, s) = at(height); (r / s).toLong }

  /**
   * The least a buyer pays for `units` of the `whole` units of a bond repaying `repayment` with `blocksLeft`
   * blocks left, at `height`: ceil(units * R * B * L / (whole * (B * L + Y * D))).
   */
  def price(repayment: Long, units: Long, whole: Long, blocksLeft: Long, height: Long): BigInt = {
    val (rate, span) = at(height)
    val num = BigInt(units) * repayment * StandardProtocol.Year * span
    val den = BigInt(whole) * (StandardProtocol.Year * span + rate * blocksLeft)
    (num + den - 1) / den
  }
}

/**
 * A lend offer's required yield by blocks left to maturity: straight lines between (yield bps, blocks left)
 * points, flat beyond the first and last, and never below `minBps`. With no points it is `minBps` everywhere.
 * The offer compares exactly as `accepts` does.
 */
case class YieldCurve(minBps: Long, points: Seq[(Long, Long)]) {
  def ordered: Boolean = points.map(_._2).sliding(2).forall { case Seq(a, b) => b > a; case _ => true }

  /** The yield required at `blocksLeft`, exactly `rate / span` bps. */
  def at(blocksLeft: Long): (BigInt, BigInt) = {
    val below = points.count(_._2 <= blocksLeft)
    val (rate, span) =
      if (points.isEmpty) (BigInt(minBps), BigInt(1))
      else if (below == 0) (BigInt(points.head._1), BigInt(1))
      else if (below == points.size) (BigInt(points.last._1), BigInt(1))
      else {
        val (y1, d1) = points(below - 1)
        val (y2, d2) = points(below)
        val l = BigInt(d2) - d1
        (BigInt(y1) * l + (BigInt(y2) - y1) * (BigInt(blocksLeft) - d1), l)
      }
    (rate.max(BigInt(minBps) * span), span)
  }

  /** The yield required at `blocksLeft` in whole bps, rounded up, for display. */
  def bpsAt(blocksLeft: Long): Long = { val (r, s) = at(blocksLeft); ((r + s - 1) / s).toLong }

  /** Whether paying `cost` for `units` of the `whole` units of a bond repaying R, D blocks out, meets the curve. */
  def accepts(repayment: Long, units: Long, cost: Long, whole: Long, blocksLeft: Long): Boolean = {
    val (rate, span) = at(blocksLeft)
    BigInt(repayment) * units * StandardProtocol.Year * span >=
      BigInt(cost) * whole * (StandardProtocol.Year * span + rate * blocksLeft)
  }

  /** The most an offer pays for `units` of `whole` (cost including an ERG offer's fee), rounded down. */
  def ceiling(repayment: Long, units: Long, whole: Long, blocksLeft: Long): BigInt = {
    val (rate, span) = at(blocksLeft)
    BigInt(repayment) * units * StandardProtocol.Year * span / (BigInt(whole) * (StandardProtocol.Year * span + rate * blocksLeft))
  }

  def describe: String =
    if (points.isEmpty) s"${Units.percent(minBps)} at every maturity"
    else points.map { case (y, d) => s"${Units.percent(y)} at $d blocks" }.mkString(", ") +
      (if (minBps > 0L) s", never below ${Units.percent(minBps)}" else "")
}

/**
 * A window order's yield curve (CurveOrder_Pricing): the most it pays at each number of blocks left, in straight
 * lines between (yield bps, blocks left) points, flat beyond the first and last, and never above `maxBps`. With no
 * points it is `maxBps` everywhere. The mirror of `YieldCurve`, compared exactly as the expression does.
 */
case class BorrowCurve(maxBps: Long, points: Seq[(Long, Long)]) {
  def ordered: Boolean = points.map(_._2).sliding(2).forall { case Seq(a, b) => b > a; case _ => true }
  def valid: Boolean = maxBps >= 0L && points.size <= StandardProtocol.MaxCurvePoints && ordered && points.forall(_._1 >= 0L)

  /** The yield paid at `blocksLeft`, exactly `rate / span` bps. */
  def at(blocksLeft: Long): (BigInt, BigInt) = {
    val (rate, span) = YieldCurve(0L, points).at(blocksLeft) match {
      case _ if points.isEmpty => (BigInt(maxBps), BigInt(1))
      case other => other
    }
    (rate.min(BigInt(maxBps) * span), span)
  }

  def bpsAt(blocksLeft: Long): Long = { val (r, s) = at(blocksLeft); (r / s).toLong }

  /** The least principal for a bond repaying `repayment`, `blocksLeft` blocks out: ceil(R B L / (B L + Y D)). */
  def price(repayment: Long, blocksLeft: Long): BigInt = {
    val (rate, span) = at(blocksLeft)
    val num = BigInt(repayment) * StandardProtocol.Year * span
    val den = StandardProtocol.Year * span + rate * blocksLeft
    (num + den - 1) / den
  }

  /** The curve's own breakpoints, in blocks left. */
  def breakpoints: Seq[Long] = points.map(_._2)

  def describe: String =
    if (points.isEmpty) s"${Units.percent(maxBps)} at every maturity"
    else points.map { case (y, d) => s"${Units.percent(y)} at $d blocks" }.mkString(", ") + s", never above ${Units.percent(maxBps)}"
}

/**
 * A fixed or priced order. `terms` is R4; a priced fill resolves principal before copying it: 0 repayment, 1 principal nanoERG,
 * 2 repayment ERG floor, 3 maturity height, duration or (window) minimum duration, 4 expiry height, 5 expiry fee,
 * 6 mode (0 fixed, 1 on-close, 2 window), 7.. payload.
 * `guardHash` is fixed Order R8 or PricedOrder R8(1), the optional fill guard; the
 * standard guard reads its minimum fill ratio at payload(2).
 */
case class StdOrder(box: InputUTXO, market: Market, terms: Seq[Long], principalTokens: Seq[Token],
                    borrowerHash: Array[Byte], liqHash: Array[Byte], guardHash: Option[Array[Byte]] = None,
                    pricingHash: Option[Array[Byte]] = None, pricingTerms: Seq[Long] = Seq.empty) {
  def priced: Boolean = pricingHash.isDefined
  /** The guard's minimum collateral ratio at the fill, in basis points of the repayment. */
  def fillRatio: Option[Long] = guardHash.flatMap(_ => payload.lift(2))
  def repayment: Long = terms(0)
  def principalErg: Long = terms(1)
  def ergFloor: Long = terms(2)
  def expiry: Long = terms(4)
  def expiryFee: Long = terms(5)
  def onClose: Boolean = terms(6) == 1L
  /** A window order: the lender picks the maturity, between `terms(3)` and R9(0) blocks after the start. */
  def window: Boolean = terms(6) == 2L
  def payload: Seq[Long] = terms.drop(7)
  /** The principal in the market's unit: nanoERG, or the one principal token's amount. */
  def principal: Long = if (market.token.isEmpty) principalErg else principalTokens.headOption.fold(0L)(_.amount)
  def collateralErg: Long = box.value - expiryFee
  def collateral: Seq[Token] = box.tokens
}

/**
 * A live standard bond. R9 is (lender fee reserve, start height, maturity height). `pending`: not yet made, the
 * bond a fill of the order `box` would make; the order holds the collateral alone, with its expiry fee.
 */
case class StdBond(box: InputUTXO, market: Market, terms: Seq[Long], principalTokens: Seq[Token],
                   borrowerHash: Array[Byte], liqHash: Array[Byte], feeReserve: Long, start: Long, maturity: Long,
                   pending: Boolean = false) {
  def asset: ErgoId = if (pending) box.id else box.tokens.head.id
  def repayment: Long = terms(0)
  def ergFloor: Long = terms(2)
  def payload: Seq[Long] = terms.drop(7)
  def principal: Long = if (market.token.isEmpty) terms(1) else principalTokens.headOption.fold(0L)(_.amount)
  def collateral: Seq[Token] = if (pending) box.tokens else box.tokens.drop(1)
  def collateralErg: Long = box.value - (if (pending) terms(5) else feeReserve)
  /** The box's creation height: when the bond last moved, which starts its recollateralize wait. */
  def movedAt: Int = box.input.getCreationHeight
  def recollateralizableFrom: Long = movedAt.toLong + StandardProtocol.RecollateralizeWait
  /** How much of the repayment asset the collateral holds: nanoERG, or the repayment token. */
  def heldRepaymentAsset: Long = market.token.fold(collateralErg)(id => collateral.filter(_.id == id).map(_.amount).sum)
}

/** What a bond vault does with its contents until the unit's holder collects them. */
sealed trait VaultState
/** Nothing: the holder collects at any time. */
case object PlainVault extends VaultState
case class SellingVault(sale: LoanSale) extends VaultState
/** It names a sale rule, or terms for ours, that this client cannot read. Only the vault's last resort is open. */
case object UnknownSale extends VaultState

/** A settlement at the bond vault: the bond's 2-unit reserve and its proceeds. */
case class StdSettlement(box: InputUTXO, asset: ErgoId, bondId: Array[Byte], liquidated: Boolean, state: VaultState = PlainVault) {
  def proceeds: Seq[Token] = box.tokens.drop(1)
  def sale: Option[LoanSale] = state match { case SellingVault(s) => Some(s); case _ => None }
  /** The first height at which the unit's holder may collect it, or None when that is at once. */
  def collectableFrom: Option[Long] = state match {
    case PlainVault => None
    case SellingVault(s) => Some(math.min(s.collectableFrom, s.lastResort))
    case UnknownSale => Some(box.input.getCreationHeight.toLong + SalePricing.LastResort + 1L)
  }
  def collectable(height: Long): Boolean = collectableFrom.forall(height >= _)
}

/**
 * One read of the USD oracle pool: nanoERG per USD, as the oracle rule reads it. `refreshing`: a refresh in
 * the mempool already spends this box, so a transaction reading it fails once that refresh confirms.
 */
case class OracleState(box: InputUTXO, price: Long, epoch: Int, created: Int, refreshing: Boolean = false)

/**
 * A request to turn one bond unit into shares: ZC_Standard_FractionalMint, or a market's
 * ZC_Standard_DutchAuctionMint (`dutch`). R8 is (N, pull fee, mint fee), then for a Dutch request the
 * auction's (opening bps, floor bps, length, expiry, in-kind threshold).
 */
case class StdShareRequest(box: InputUTXO, dutch: Option[Market], ownerHash: Array[Byte], terms: Seq[Long],
                           metadata: Seq[Array[Byte]]) {
  def bondAsset: ErgoId = box.tokens.head.id
  def shares: Long = terms(0)
  def pullFee: Long = terms(1)
  def mintFee: Long = terms(2)
  def auction: Seq[Long] = terms.drop(3)
  def shareId: ErgoId = box.id
}

/**
 * A share vault: ZC_Standard_FractionalVault or ZC_Standard_DutchAuctionVault. It holds the share's
 * N+1 reserve, then the bond unit until the pull, then the settlement's proceeds. For a Dutch vault,
 * `auction` is (repayment, opening bps, floor bps, blocks for the price to halve, expiry, in-kind threshold, start
 * height), and once a pull opened an auction, what is left of the lot in billionths and the currency held then.
 * `state` is 0 repaid, 1 auction open short of the floor, 2 sold or nothing to sell, 3 paid in kind after an
 * auction, 4 excess auction open (the floor already held; meaningful only after the pull).
 */
case class StdShareVault(box: InputUTXO, dutch: Boolean, bondAsset: ErgoId, n: Long, outstanding: Long,
                         pullFee: Long, state: Option[Byte], auction: Seq[Long], currency: Option[Array[Byte]]) {
  def shareId: ErgoId = box.tokens.head.id
  def assets: Seq[Token] = box.tokens.drop(1)
  def holding: Boolean = assets.exists(_.id == bondAsset)
  def auctionOpen: Boolean = dutch && !holding && (state.contains(1.toByte) || state.contains(4.toByte))
  /** An excess auction: the vault held the floor at the pull, and only its thin items sell, together, with no floor. */
  def excess: Boolean = auctionOpen && state.contains(4.toByte)
  def currencyToken: Option[ErgoId] = currency.filter(_.length == 32).map(new ErgoId(_))
  def halving: Long = auction(3)
  def auctionExpiry: Long = auction(4)
  def threshold: Long = auction(5)
  def auctionStart: Long = auction(6)
  /** What is left of an auction's lot, in billionths, and the currency the vault held when it opened. */
  def left: Long = auction(7)
  def heldAtStart: Long = auction(8)
  /** The first height at which holders may claim an unsold lot in kind: the auction's expiry. */
  def claimableFrom: Long = auctionStart + auctionExpiry
  /** What the vault holds of its currency now. */
  def held: Long = currencyToken.fold(box.value)(id => assets.filter(_.id == id).map(_.amount).sum)
  /** What is not the currency: the tokens, and for a token currency the nanoERG above the box minimum. */
  def lot: Seq[Token] = assets.filterNot(t => currencyToken.contains(t.id))
  def lotErg: Long = if (currencyToken.isEmpty) 0L else math.max(0L, box.value - MinBox)
  /** The price of the whole original lot at `height`; in an excess auction, of its thin items, which sell together. */
  def price(height: Long): BigInt = {
    val Seq(repayment, opening, floor, _, _, _, began) = auction.take(7)
    if (excess) SalePricing.thinPrice(repayment, opening, halving, height - began)
    else SalePricing.backupPrice(repayment, opening, floor, halving, height - began, heldAtStart)
  }
  /**
   * What a sale going to `after` billionths leaves in the vault: its ERG and its tokens, in the vault's order. An excess
   * auction leaves every item at or above the in-kind threshold for pro rata claims.
   */
  def stays(after: Long): (Long, Seq[Token]) = {
    def kept(n: Long): Long = if (excess) (if (n >= threshold) n else 0L) else SalePricing.stays(n, left, after)
    (kept(lotErg), lot.flatMap(t => Some(kept(t.amount)).filter(_ > 0L).map(Token(t.id, _))))
  }
}

/** An ask: a ZC_Standard_SaleOrder, or a ZC_Standard_PricedAsk (`priced`) priced by its R6 expression. */
case class StdAsk(box: InputUTXO, market: Market, priced: Boolean, sellerHash: Array[Byte], terms: Seq[Long],
                  pricingHash: Option[Array[Byte]], pricedAsset: Option[ErgoId], yieldBased: Boolean = false) {
  def token: Token = box.tokens.head
  def numerator: Long = terms(0)
  def denominator: Long = terms(1)
  def minFill: Long = terms(2)
  def expiry: Long = terms(3)
  def wholeUnits: Long = if (priced) terms(4) else 1L
  /** A yield ask's two points: R5(5..8). */
  def yieldLine: Option[YieldLine] = if (!yieldBased || terms.size < 9) None
    else Some(YieldLine(terms(5), terms(6), terms(7), terms(8)))
  /** The fixed price (a sale order's price, a priced ask's floor) of `units` raw units. */
  def fixedPrice(units: Long): BigInt = (BigInt(units) * numerator + denominator - 1) / denominator
}

/**
 * A ZC_Standard_WrapMint request: one token (any amount) waiting to be wrapped. R4 the owner's script hash, R5 the
 * mint fee, R6 the receipt's EIP-4 (name, description, decimals).
 */
case class StdWrapRequest(box: InputUTXO, ownerHash: Array[Byte], mintFee: Long, metadata: Seq[Array[Byte]]) {
  def wrapped: Token = box.tokens.head
  def receiptId: ErgoId = box.id
}

/** A ZC_Standard_WrapVault: the receipt's 2-unit reserve, and the wrapped token, released by burning all 3. */
case class StdWrapVault(box: InputUTXO) {
  def receiptId: ErgoId = box.tokens.head.id
  def wrapped: Token = box.tokens(1)
}

/** A ZC_Standard_LotAuction: everything in the box sold whole for the market's asset at a falling price. */
case class StdLot(box: InputUTXO, market: Market, sellerHash: Array[Byte], terms: Seq[Long]) {
  def opening: Long = terms(0)
  def floor: Long = terms(1)
  def start: Long = terms(2)
  def end: Long = terms(3)
  def expiry: Long = terms(4)
  def refundFee: Long = terms(5)
  def valid: Boolean = floor >= 1L && floor <= opening && start < end && end <= expiry
  /** The least the lot sells for at `height`: the opening, falling in a straight line to the floor. */
  def price(height: Long): Long = {
    val at = height.max(start).min(end)
    val span = BigInt(end) - BigInt(start)
    // paid * span >= opening * span - (opening - floor) * (at - start), rounded up.
    val owed = BigInt(opening) * span - (BigInt(opening) - BigInt(floor)) * (BigInt(at) - BigInt(start))
    ((owed + span - 1) / span).toLong
  }
  /** What the buyer takes: every token, and for a token currency the nanoERG too. */
  def lot: Seq[Token] = box.tokens
}

/**
 * A lend offer. R5 terms: 0 minimum yield bps, 1 min and 2 max blocks to maturity, 3 batcher fee, 4 liquidation
 * fee reserve (exact for new bonds, minimum for existing bonds/shares), 5 collateral floor bps, 6 expiry, 7 minimum price, 8 oracle age, 9 min auction floor, 10 max
 * auction expiry. Token offers append 11 original capital, 12 total ERG spend budget, 13 minimum fill
 * bps of original capital, 14 batcher reward budget. Then the yield curve: up to 20 (yield bps, blocks left)
 * points. R6: the collateral policy's hash, then the unit rule's or zeros. R7, R8, R9: fractional terms, metadata, mint hash.
 */
case class StdOffer(box: InputUTXO, market: Market, ownerHash: Array[Byte], terms: Seq[Long],
                    rules: Array[Byte], fractional: Seq[Long], metadata: Seq[Array[Byte]], mintHash: Array[Byte]) {
  /** The collateral policy it runs on a bond, then the rule it runs on units of a series: the 64 bytes every fill keeps. */
  def policyHash: Array[Byte] = rules.take(32)
  /** The rule by which it buys units of a series pool, or None when its lender does not allow them. */
  def unitRule: Option[Array[Byte]] = Some(rules.drop(32)).filter(_.exists(_ != 0))
  /** The offer's minimum yield: the floor of its curve, and with no points its one yield. */
  def yieldBps: Long = terms(0)
  def curve: YieldCurve = YieldCurve(terms(0), StandardProtocol.curvePoints(terms.drop(StandardProtocol.offerBase(market))))
  def minBlocks: Long = terms(1)
  def maxBlocks: Long = terms(2)
  def batcherFee: Long = terms(3)
  def originalCapital: Long = if (market.token.isEmpty) box.value else terms(11)
  def spendBudget: Long = if (market.token.isEmpty) 0L else terms(12)
  def minFillBps: Long = if (market.token.isEmpty) 0L else terms(13)
  def batcherBudget: Long = if (market.token.isEmpty) 0L else terms(14)
  /** The ERG reward for this fill; token rewards round down and never acquire a minimum top-up. */
  def fillFee(price: Long): Long = if (market.token.isEmpty) batcherFee
    else if (originalCapital <= 0L || batcherBudget <= 0L || price <= 0L || price > originalCapital) 0L
    else (BigInt(batcherBudget) * price / originalCapital).toLong
  def feeReserve: Long = terms(4)
  def floorBps: Long = terms(5)
  def expiry: Long = terms(6)
  def minPrice: Long = terms(7)
  def maxAge: Long = terms(8)
  /** Capital in the market's unit: the box's nanoERG, or its repayment token. */
  def capital: Long = market.token.fold(box.value)(id => box.tokens.filter(_.id == id).map(_.amount).sum)
  def delivers: Boolean = fractional.nonEmpty
}

/**
 * The ZC Standard as a client sees it, over the pinned trees: which boxes are orders, bonds and settlements,
 * and their terms. Recognizing a box's script and shape does not prove its asset genuine; see `originOf` in
 * the app for that.
 */
class StandardProtocol(val contracts: StandardContracts = StandardPins.load) {

  import StandardProtocol._

  /** The full set of a market with an oracle; any other is refused. `loan` serves every market. */
  def market(m: Market): MarketContracts = contracts.market(m)
  def loan(m: Market): LoanContracts = contracts.loan(m)

  /** The longest borrower script an order of `m` fills for: the bond's own, so a settlement can always pay it in one box. */
  def longestBorrower(m: Market): Int = loan(m).bond.propBytes.length

  val bondTemplateHash: Array[Byte] = templateHash(market(Market.Erg).bond.ergoTree)
  val orderTemplateHash: Array[Byte] = templateHash(market(Market.Erg).order.ergoTree)
  val pricedOrderTemplateHash: Array[Byte] = templateHash(market(Market.Erg).pricedOrder.ergoTree)

  private def marketWhere(tree: ErgoTree, of: MarketContracts => Contract): Option[Market] =
    Market.withOracle.find(m => sameTree(tree, of(market(m)).ergoTree))

  private def loanWhere(tree: ErgoTree, of: LoanContracts => Contract): Option[Market] =
    Market.all.find(m => sameTree(tree, of(loan(m)).ergoTree))

  def bondMarket(tree: ErgoTree): Option[Market] = loanWhere(tree, _.bond)
  def orderMarket(tree: ErgoTree): Option[Market] = loanWhere(tree, _.order).orElse(marketWhere(tree, _.pricedOrder))

  // ─── liquidation rules ───────────────────────────────────────────────────

  lazy val rules: Seq[LiquidationRule] =
    Seq(AtMaturity(contracts.auctionRule), OracleRatio(contracts.oracleRule))

  def ruleOf(hash: Array[Byte]): Option[LiquidationRule] = rules.find(_.expression.hashedValueBytes.sameElements(hash))

  def ruleName(hash: Array[Byte]): String = ruleOf(hash).fold(s"UNKNOWN (${Base16.encode(hash)})")(_.name)

  // ─── boxes ───────────────────────────────────────────────────────────────

  def asOrder(box: InputUTXO): Option[StdOrder] = for {
    m <- orderMarket(box.input.getErgoTree)
    terms <- longsReg(box, 4) if terms.length >= 7 && terms.length <= 64
    principal <- tokensReg(box, 5)
    borrower <- bytesReg(box, 6) if borrower.length == 32
    liq <- bytesReg(box, 7) if liq.length == 32
  } yield {
    val priced = marketWhere(box.input.getErgoTree, _.pricedOrder).isDefined
    val policies = if (priced) bytesListReg(box, 8).getOrElse(Seq.empty) else Seq.empty
    StdOrder(box, m, terms.toSeq, principal, borrower, liq,
      if (priced) policies.lift(1).filter(_.nonEmpty) else bytesReg(box, 8),
      if (priced) Some(policies.headOption.getOrElse(Array.emptyByteArray)) else None,
      if (priced) longsReg(box, 9).fold(Seq.empty[Long])(_.toSeq) else Seq.empty)
  }

  def orderPricingOf(order: StdOrder): Contract = {
    val c = market(order.market)
    Seq(c.yieldOrderPricing, c.curveOrderPricing).find(p => order.pricingHash.exists(_.sameElements(p.hashedValueBytes)))
      .getOrElse(throw app.CliError("the order names an unknown pricing expression"))
  }

  def yieldOrder(order: StdOrder): Boolean = order.pricingHash.exists(_.sameElements(market(order.market).yieldOrderPricing.hashedValueBytes))

  def curveOrder(order: StdOrder): Boolean = order.pricingHash.exists(_.sameElements(market(order.market).curveOrderPricing.hashedValueBytes))

  /** A window order's durations from the start: (R4(3) minimum, R9(0) maximum), as its shell reads them. */
  def orderWindow(order: StdOrder): Option[(Long, Long)] =
    if (!order.window || order.pricingTerms.isEmpty) None else Some(order.terms(3) -> order.pricingTerms.head)

  /** A curve order's curve: R9 = (maximum duration, maximum yield, then (yield, blocks left) points). */
  def orderBorrowCurve(order: StdOrder): Option[BorrowCurve] =
    if (!curveOrder(order) || order.pricingTerms.size < 2 || order.pricingTerms.size % 2 != 0) None
    else Some(BorrowCurve(order.pricingTerms(1), curvePoints(order.pricingTerms.drop(2))))

  /** A yield order's two points, R9 = (start height, start yield, end height, end yield). */
  def orderYieldLine(order: StdOrder): Option[YieldLine] =
    if (!yieldOrder(order) || order.pricingTerms.size != 4) None
    else Some(YieldLine(order.pricingTerms(0), order.pricingTerms(1), order.pricingTerms(2), order.pricingTerms(3)))

  /** Whether `hash` is the standard fill guard compiled for `m`. A market without an oracle has none. */
  def isFillGuard(hash: Array[Byte], m: Market): Boolean = m.hasOracle && hash.sameElements(market(m).fillGuard.hashedValueBytes)

  /** Whether a priced ask's R6 names a guarded pricing expression, which also holds a sale to a minimum cover. */
  def isGuarded(ask: StdAsk): Boolean = ask.pricingHash.exists(h =>
    market(ask.market).guardedYieldPricing.hashedValueBytes.sameElements(h))

  def yieldAsk(ask: StdAsk): Boolean = ask.pricingHash.exists(h =>
    Seq(market(ask.market).yieldPricing, market(ask.market).guardedYieldPricing).exists(_.hashedValueBytes.sameElements(h)))

  /** A guarded ask's (minimum cover bps, oracle age): R5(9..10). */
  def saleGuard(ask: StdAsk): Option[(Long, Long)] =
    if (!isGuarded(ask) || ask.terms.size < 11) None else Some(ask.terms(9) -> ask.terms(10))

  /** The pricing expression a priced ask's R6 names, as the bytes its var 2 carries. */
  def pricingOf(ask: StdAsk): Contract = {
    val c = market(ask.market)
    Seq(c.yieldPricing, c.guardedYieldPricing)
      .find(p => ask.pricingHash.exists(_.sameElements(p.hashedValueBytes)))
      .getOrElse(throw app.CliError("the ask names an unknown pricing expression"))
  }

  def asBond(box: InputUTXO): Option[StdBond] = for {
    m <- bondMarket(box.input.getErgoTree)
    if box.tokens.nonEmpty && box.tokens.head.amount == 2L
    origin <- bytesReg(box, 4) if origin.sameElements(box.tokens.head.id.getBytes)
    borrower <- bytesReg(box, 5) if borrower.length == 32
    terms <- longsReg(box, 6) if terms.length >= 7 && terms.length <= 64
    principal <- tokensReg(box, 7)
    liq <- bytesReg(box, 8) if liq.length == 32
    lender <- longsReg(box, 9) if lender.length == 3 && lender(0) >= 0L && lender(0) <= box.value - MinBox
  } yield StdBond(box, m, terms.toSeq, principal, borrower, liq, lender(0), lender(1), lender(2))

  /** The vault before December 2026, which every loan of released Lithos Clients still settles in. It never sells anything. */
  val earlierVault: ErgoTree = org.lithosprotocol.sigmafi.app.NodeJson.tree(StandardPins.EarlierVault)

  def asSettlement(box: InputUTXO): Option[StdSettlement] = {
    val current = sameTree(box.input.getErgoTree, contracts.vault.ergoTree)
    if ((!current && !sameTree(box.input.getErgoTree, earlierVault)) || box.tokens.isEmpty || box.tokens.head.amount != 2L) None
    else for {
      bondId <- bytesReg(box, 4) if bondId.length == 32
      path <- byteReg(box, 5) if path == 0.toByte || path == 1.toByte
    } yield {
      // As the vault reads it: R6 means something only after a default, so a repayment is plain whatever sits there.
      val state = if (!current || path == 0.toByte || box.registers.size < 3) PlainVault
        else saleOf(box).fold[VaultState](UnknownSale)(SellingVault(_))
      StdSettlement(box, box.tokens.head.id, bondId, path == 1.toByte, state)
    }
  }

  /** The sale a liquidated vault runs, when it is by our rule and on terms our rule can price. */
  private def saleOf(box: InputUTXO): Option[LoanSale] = for {
    rule <- bytesReg(box, 6) if rule.sameElements(contracts.saleRule.hashedValueBytes)
    terms <- longsReg(box, 7) if terms.length == 5
    owner <- bytesReg(box, 8) if owner.length == 32 || owner.length == 64
    m <- Market.of(Some(owner.drop(32)).filter(_.nonEmpty).map(new ErgoId(_)))
    if terms(0) > 0L && SalePricing.debt(terms(0)).isValidLong && terms(1) >= 0L && terms(1) <= SalePricing.MaxStart && terms(2) >= 0L &&
      terms(3) > 0L && terms(3) <= SalePricing.Whole && terms(4) >= 0L && terms(4) < SalePricing.debt(terms(0))
  } yield LoanSale(box, m, terms(0), terms(1), terms(2), terms(3), terms(4), owner.take(32))

  val askTemplateHash: Array[Byte] = templateHash(market(Market.Erg).saleOrder.ergoTree)
  val pricedAskTemplateHash: Array[Byte] = templateHash(market(Market.Erg).pricedAsk.ergoTree)
  val offerTemplateHash: Array[Byte] = templateHash(market(Market.Erg).offer.ergoTree)
  val dutchMintTemplateHash: Array[Byte] = templateHash(market(Market.Erg).dutchMint.ergoTree)
  val lotTemplateHash: Array[Byte] = templateHash(market(Market.Erg).lotAuction.ergoTree)

  def asShareRequest(box: InputUTXO): Option[StdShareRequest] = {
    val tree = box.input.getErgoTree
    val dutch = loanWhere(tree, _.dutchMint)
    for {
      _ <- if (dutch.isDefined || sameTree(tree, contracts.fractionalMint.ergoTree)) Some(()) else None
      if box.tokens.size == 1 && box.tokens.head.amount == 1L
      ownerRecord <- bytesReg(box, 7) if ownerRecord.length == 32 || ownerRecord.length == 64
      owner = ownerRecord.take(32)
      terms <- longsReg(box, 8) if terms.length == (if (dutch.isDefined) 8 else 3)
      metadata <- bytesListReg(box, 9) if metadata.size == 3
    } yield StdShareRequest(box, dutch, owner, terms.toSeq, metadata)
  }

  def asShareVault(box: InputUTXO): Option[StdShareVault] = {
    val tree = box.input.getErgoTree
    val dutch = sameTree(tree, contracts.dutchVault.ergoTree)
    for {
      _ <- if (dutch || sameTree(tree, contracts.fractionalVault.ergoTree)) Some(()) else None
      if box.tokens.nonEmpty
      asset <- bytesReg(box, 4) if asset.length == 32
      supply <- longsReg(box, 5) if supply.length == 3 && box.tokens.head.amount == supply(0) + 1L
      auction <- if (dutch) longsReg(box, 7).filter(a => a.length == 7 || a.length == 9).map(_.toSeq) else Some(Seq.empty[Long])
      currency <- if (dutch) bytesReg(box, 8).map(Some(_)) else Some(None)
    } yield StdShareVault(box, dutch, new ErgoId(asset), supply(0), supply(1), supply(2), byteReg(box, 6), auction, currency)
  }

  def asAsk(box: InputUTXO): Option[StdAsk] = {
    val tree = box.input.getErgoTree
    val sale = loanWhere(tree, _.saleOrder)
    val nav = marketWhere(tree, _.pricedAsk)
    for {
      m <- sale.orElse(nav)
      if box.tokens.size == 1
      seller <- bytesReg(box, 4) if seller.length == 32
      terms <- longsReg(box, 5) if (if (nav.isDefined) terms.length >= 5 && terms.length <= 64 else terms.length == 4)
      if terms(0) > 0L && terms(1) > 0L
      pricing <- if (nav.isDefined) bytesReg(box, 6).map(Some(_)) else Some(None)
      asset <- if (nav.isDefined) bytesReg(box, 7).filter(_.length == 32).map(a => Some(new ErgoId(a))) else Some(None)
    } yield StdAsk(box, m, nav.isDefined, seller, terms.toSeq, pricing, asset, pricing.exists(h =>
      Seq(market(m).yieldPricing, market(m).guardedYieldPricing).exists(_.hashedValueBytes.sameElements(h))))
  }

  def asOffer(box: InputUTXO): Option[StdOffer] = for {
    m <- marketWhere(box.input.getErgoTree, _.offer)
    owner <- bytesReg(box, 4) if owner.length == 32
    terms <- longsReg(box, 5) if offerTermsShape(m, terms.length)
    policyRecord <- bytesReg(box, 6) if policyRecord.length == 64 || policyRecord.length == 96
    fractional <- longsReg(box, 7)
    metadata <- bytesListReg(box, 8)
    mint <- bytesReg(box, 9)
  } yield StdOffer(box, m, owner, terms.toSeq, policyRecord.take(64), fractional.toSeq, metadata, mint)

  def asLot(box: InputUTXO): Option[StdLot] = for {
    m <- marketWhere(box.input.getErgoTree, _.lotAuction)
    seller <- bytesReg(box, 4) if seller.length == 32
    terms <- longsReg(box, 5) if terms.length == 6
  } yield StdLot(box, m, seller, terms.toSeq)

  def asWrapRequest(box: InputUTXO): Option[StdWrapRequest] =
    if (!sameTree(box.input.getErgoTree, contracts.wrapMint.ergoTree) || box.tokens.size != 1) None
    else for {
      owner <- bytesReg(box, 4) if owner.length == 32
      fee <- longReg(box, 5)
      metadata <- bytesListReg(box, 6) if metadata.size == 3
    } yield StdWrapRequest(box, owner, fee, metadata)

  def asWrapVault(box: InputUTXO): Option[StdWrapVault] =
    if (!sameTree(box.input.getErgoTree, contracts.wrapVault.ergoTree) || box.tokens.size != 2 ||
      box.tokens.head.amount != 2L || box.registers.nonEmpty) None
    else Some(StdWrapVault(box))

  /** A short name for a script this client knows, for transaction summaries. */
  def nameOf(tree: ErgoTree): Option[String] =
    contracts.entries.find(e => !e.expression && sameTree(tree, e.contract.ergoTree)).map(e => s"ZC_Standard_${e.label}")

  /** Whether a script is one of the share mint requests: ZC_Standard_FractionalMint or a Dutch mint. */
  def isShareMint(tree: ErgoTree): Boolean =
    sameTree(tree, contracts.fractionalMint.ergoTree) || loanWhere(tree, _.dutchMint).isDefined

  /**
   * The register in which a box under `tree` names a script by its hash, which zcs1 script disclosure
   * covers: an order's borrower (R6), a bond's borrower (R5), a lend offer's owner, an ask's seller and a wrap
   * request's owner (R4), and a share mint request's owner (R7).
   */
  def namedScriptRegister(tree: ErgoTree): Option[Int] =
    if (orderMarket(tree).isDefined) Some(6)
    else if (bondMarket(tree).isDefined) Some(5)
    else if (loanWhere(tree, _.saleOrder).isDefined ||
      Seq[MarketContracts => Contract](_.offer, _.pricedAsk, _.lotAuction).exists(marketWhere(tree, _).isDefined)) Some(4)
    else if (sameTree(tree, contracts.wrapMint.ergoTree)) Some(4)
    else if (isShareMint(tree)) Some(7)
    else None

  // ─── oracle ──────────────────────────────────────────────────────────────

  /** The oracle pool's state, from boxes holding its NFT: exactly one, holding exactly one unit. */
  def asOracle(boxes: Seq[InputUTXO]): Option[OracleState] =
    boxes.filter(_.tokens.exists(t => t.id == OracleNft && t.amount == 1L)) match {
      case Seq(b) => for {
        price <- longReg(b, 4) if price > 0L
        epoch <- intReg(b, 5) if epoch >= 0
      } yield OracleState(b, price, epoch, b.input.getCreationHeight)
      case _ => None
    }

  /** Collateral value and debt in the oracle rule's common unit; None without a usable price for `bond.market`. */
  def cover(bond: StdBond, price: Long): Option[(BigInt, BigInt)] =
    coverOf(bond.market, bond.collateralErg, bond.collateral, bond.repayment, price)

  /** The collateral ratio in basis points of the repayment, in `bond.market`. */
  def ratioBps(bond: StdBond, price: Long): Option[Long] =
    cover(bond, price).map { case (c, d) => (c * 10000 / d).min(BigInt(Long.MaxValue)).toLong }

  /** The bond's own early-liquidation ratio, when its rule is the oracle rule and can fire before maturity (`oracleTerms`). */
  def ownRatio(bond: StdBond): Option[Long] = ruleOf(bond.liqHash) match {
    case Some(OracleRatio(_)) => oracleTerms(bond.market, bond.payload).map(_._1)
    case _ => None
  }

  /**
   * Whether the bond's collateral is strictly below its own oracle ratio at `price`: its rule then lets anyone put it on
   * sale as soon as an oracle that fresh is read.
   */
  def belowOwnRatio(bond: StdBond, price: Long): Boolean =
    ownRatio(bond).exists(r => cover(bond, price).exists { case (c, d) => c * 10000 < d * r })

  /**
   * Whether a bond's fee reserve is worth more than 5% of its repayment. The collateral policy refuses it: whoever
   * liquidates keeps the reserve, so it comes off the 10% charge a default brings the lender.
   */
  def reserveOverLimit(bond: StdBond, price: Long): Boolean =
    coverOf(bond.market, 0L, Seq.empty, bond.repayment, price)
      .exists { case (_, d) => BigInt(bond.feeReserve) * 100 * 10000 > d * ReserveLimitBps }

  /** The start price of a sale at maturity in bps of the repayment, as the bond's rule reads it: held to 300% to 600%. */
  def saleStart(bond: StdBond): Long = {
    val asked = ruleOf(bond.liqHash) match {
      case Some(OracleRatio(_)) => bond.payload.lift(3)
      case _ => bond.payload.headOption
    }
    math.min(SalePricing.MaxStart, math.max(SalePricing.MinStart, asked.getOrElse(SalePricing.MinStart)))
  }

  /**
   * What the bond's own rule does with it at `height`, computed exactly as the contract does, or why it does nothing yet.
   * `price` is the oracle's nanoERG per USD, which only opens a liquidation before maturity. Its freshness is the caller's.
   */
  def liquidationOf(bond: StdBond, height: Long, price: Option[Long]): Either[String, Liquidation] = {
    // Every rule settles the same way: a split when the collateral holds the debt, all of it when nothing needs a buyer.
    def settled(start: => Long): Liquidation = {
      val owed = debtOf(bond.repayment)
      val held = BigInt(bond.heldRepaymentAsset)
      val nano = BigInt(bond.collateralErg)
      if (needsBuyer(bond.market, bond.repayment, bond.collateralErg, bond.collateral)) StartSale(start)
      else if (held < owed) SettleNow(bond.collateralErg, bond.collateral, None, whole = true)
      else {
        val id = bond.market.token
        val rest = bond.collateral.flatMap(t => if (!id.contains(t.id)) Some(t)
          else if (BigInt(t.amount) > owed) Some(Token(t.id, (BigInt(t.amount) - owed).toLong)) else None)
        val proceeds = id.map(Token(_, owed.toLong)).toSeq
        val ergs = if (id.isEmpty) owed else BigInt(MinBox)
        // ERG under a box minimum and nothing else needs no output for the borrower: the vault keeps it.
        if (rest.isEmpty && nano - ergs < MinBox) SettleNow(bond.collateralErg, proceeds, None, whole = false)
        else SettleNow(ergs.toLong, proceeds, Some((nano - ergs).toLong -> rest), whole = false)
      }
    }
    ruleOf(bond.liqHash) match {
      case None => Left("it names a liquidation expression this client does not know")
      case Some(_) if height >= bond.maturity => Right(settled(saleStart(bond)))
      case Some(AtMaturity(_)) => Left(s"it matures at height ${bond.maturity}; it can be liquidated from then on")
      case Some(OracleRatio(_)) => price match {
        case _ if !bond.market.hasOracle =>
          Left(s"no oracle prices ${bond.market}, so its rule waits for maturity; it can be liquidated from height ${bond.maturity}")
        case _ if oracleTerms(bond.market, bond.payload).isEmpty =>
          Left(s"it has no oracle terms its rule accepts; it can be liquidated from maturity, height ${bond.maturity}")
        case None => Left("the oracle price is needed before maturity")
        case Some(p) if !belowOwnRatio(bond, p) => Left(s"it is at ${ratioBps(bond, p).fold("?")(Units.percent)}, not below its " +
          s"${Units.percent(bond.payload.head)}; it can be liquidated at maturity, height ${bond.maturity}")
        case Some(_) => Right(settled(earlyStart(bond.market, bond.payload.head, bond.collateral)))
      }
    }
  }
}

object StandardProtocol {
  /** The USD oracle pool v2 singleton NFT the oracle rule reads, on mainnet. */
  val OracleNft: ErgoId = ErgoId.create("6a2b821b5727e85beb5e78b4efb9f0250d59cd48481d2ded2c23e91ba1d07c66")

  /** Blocks a bond must rest between recollateralizations, and how old a successor's stamp may be. */
  val RecollateralizeWait: Long = 60L
  val StampSlack: Long = 15L

  /**
   * The most a bond's fee reserve may be worth, in basis points of the repayment, for a lend offer or series to buy it. Not
   * the charge a default adds, which is `SalePricing.ChargeBps`: whoever starts the sale keeps the reserve.
   */
  val ReserveLimitBps: Long = 500L

  /** The highest liquidation ratio this client writes: from 500% up a sale's 600% cap leaves too little room over it. */
  val MaxRatio: Long = 50000L

  /** The least collateral that is comfortable for a loan in SigUSD, which often trades above $1. */
  val SigUsdComfort: Long = 15000L

  /** The oldest price, in blocks, the oracle rule and the guards may be told to accept. */
  val MaxOracleAge: Long = 100000L

  /**
   * The oracle rule's (ratio bps, oldest oracle in blocks) from a borrower payload, when it can fire before maturity. The
   * rule reads any other value as "never", so terms outside its range promise a protection that does not exist.
   */
  def oracleTerms(m: Market, payload: Seq[Long]): Option[(Long, Long)] = payload match {
    case Seq(ratio, age, _*) if m.hasOracle && ratio > 0L && age >= 1L && age <= MaxOracleAge => Some(ratio -> age)
    case _ => None
  }

  /** What a lender is owed after a default: the repayment and the 10% charge, rounded up. */
  def debtOf(repayment: Long): BigInt = SalePricing.debt(repayment)

  /** The start price of a sale before maturity, given the loan's ratio: higher when the collateral holds a token no oracle prices. */
  def earlyStart(m: Market, ratio: Long, collateral: Seq[Token]): Long =
    SalePricing.earlyStart(ratio, unpriced = collateral.exists(t => !m.token.contains(t.id) && t.id != Market.SigUsdId))

  /** The most billionths `amount` pays for when the whole lot costs `whole`, up to the `left` there are. */
  def taken(amount: BigInt, whole: BigInt, left: Long): Long =
    if (whole <= 0) left else (amount * SalePricing.Whole / whole).min(BigInt(left)).toLong

  /**
   * Whether a loan's collateral goes up for sale after a default: not when it holds the debt in the loan's own currency, nor
   * when it holds nothing else.
   */
  def needsBuyer(m: Market, repayment: Long, collateralErg: Long, collateral: Seq[Token]): Boolean = {
    val held = m.token.fold(BigInt(collateralErg))(id => collateral.filter(_.id == id).map(t => BigInt(t.amount)).sum)
    val onlyCurrency = collateral.forall(t => m.token.contains(t.id)) && (m.token.isEmpty || collateralErg <= MinBox)
    held < debtOf(repayment) && !onlyCurrency
  }

  /** The start-height window a fill may use. */
  val StartSlack: Long = 8L

  /**
   * The paid refresh on bonds, bond vaults, share vaults and wrap vaults, matching LithosDex's T2T provisions: a
   * box more than `RefreshAge` blocks old (about two years) may be re-created unchanged by anyone, who keeps up to
   * `RefreshBounty` of its nanoERG, never taking it below the box's own floor. The successor's creation height is
   * within `RefreshSlack` blocks of inclusion; a bond's is also at least `RecollateralizeWait` old, and a bond is
   * not refreshed in the `RefreshMaturityGap` blocks before its maturity.
   */
  val RefreshAge: Long = 525600L
  val RefreshBounty: Long = 10000000L
  val RefreshSlack: Long = 1000L
  val RefreshMaturityGap: Long = 720L

  /** What a refresh must leave in a box holding `value` with floor `floor`: at most the bounty less, never under it. */
  def refreshedValue(value: Long, floor: Long): Long = math.max(math.min(value, floor), value - RefreshBounty)

  /** Whether a box created at `created` may be refreshed at `height`. */
  def refreshable(created: Long, height: Long): Boolean = created < height - RefreshAge

  /** zcs1's default refresh reserve funded into a new wrap vault: three refreshes, about six more years. */
  val DefaultRefreshReserve: Long = 3L * RefreshBounty

  /** The floor every standard batching fee shares on-chain: 0.002 ERG. */
  val MinBatchingFee: Long = 2000000L

  /**
   * The yield of a guarded fixed-price ask: so large that the yield price is next to nothing, so its floor, the
   * fixed price, is what a buyer pays, and the guarded expression still holds the sale to its cover.
   */
  val GuardedFixedYield: Long = 1000000000000000L

  /** One year of 2-minute blocks times the basis-point denominator, as every yield test uses it. */
  val Year: BigInt = BigInt(2628000000L)

  /** Yield-curve points a lend offer may carry. */
  val MaxCurvePoints: Int = 20

  /**
   * The most collateral tokens the collateral policy accepts, and this client writes, leaving safe headroom below Ergo's
   * 4,096-byte box-size limit when a liquidated bond's proceeds are pulled into DutchAuctionVault (~2.2 KB tree).
   */
  val MaxCollateralTokens: Int = 30

  /**
   * The most collateral tokens an order this client writes may list. The borrower of a token loan may add its currency as
   * collateral later, so an order that does not hold it leaves it a place: over the cap no lend offer takes the bond.
   */
  def maxOrderTokens(m: Market, collateral: Seq[Token]): Int =
    if (m.token.exists(id => !collateral.exists(_.id == id))) MaxCollateralTokens - 1 else MaxCollateralTokens

  /**
   * Whether a token is listed twice. Ergo allows such a box and this client's SDK cannot sign for one, so a loan on that
   * collateral could not be liquidated. The collateral policy refuses it too.
   */
  def repeatsToken(tokens: Seq[Token]): Boolean = tokens.map(_.id).distinct.size != tokens.size

  /** ERG beside a settlement in SigUSD alone, up to which neither a Dutch vault nor a series opens an auction for it. */
  val SpareLotErg: Long = 10000000L

  /** A lend offer's R6 when posted: the policy it runs on a bond, and the rule it runs on units of a series, or 32 zero bytes for none. */
  def offerRules(policy: Contract, unitRule: Option[Contract]): Array[Byte] =
    policy.hashedValueBytes ++ unitRule.fold(new Array[Byte](32))(_.hashedValueBytes)

  /** Where a lend offer's yield curve starts in R5: after the fixed terms of its market. */
  def offerBase(m: Market): Int = if (m.token.isEmpty) 11 else 15

  def offerTermsShape(m: Market, size: Int): Boolean = {
    val base = offerBase(m)
    size >= base && size <= base + 2 * MaxCurvePoints && (size - base) % 2 == 0
  }

  /** A curve tail as (yield bps, blocks left) pairs. */
  def curvePoints(tail: Seq[Long]): Seq[(Long, Long)] = tail.grouped(2).collect { case Seq(y, d) => (y, d) }.toSeq

  /** Dutch-pair in-kind thresholds: Selective auctions only thin lots; Dutch auctions every lot. */
  val SelectiveThreshold: Long = 100L
  val DutchThreshold: Long = Long.MaxValue

  /** zcs1's maturity grid: fixed maturities are multiples of 21,600 blocks, about 30 days of 2-minute blocks. */
  val MaturityGrid: Long = 21600L

  /**
   * zcs1's snap: a maturity at least one grid step away moves to the nearest grid height, a tie going to the
   * later one, so it moves by at most half a step and the term stays at least 10,800 blocks. A nearer maturity
   * keeps its height: rounding it could shorten a 10-day loan to minutes.
   */
  def snapMaturity(target: Long, height: Long): Long =
    if (target - height < MaturityGrid) target
    else {
      val below = Math.floorDiv(target, MaturityGrid) * MaturityGrid
      Seq(below, below + MaturityGrid).minBy(g => (math.abs(g - target), -g))
    }

  /**
   * zcs1's default order expiry: a week, but never more than half of a fixed maturity's remaining term, so a
   * fill always leaves the borrower at least half the term to repay.
   */
  def defaultOrderExpiry(height: Long, maturity: Option[Long], week: Long): Long =
    maturity.fold(height + week)(h => math.max(height + 2L, math.min(height + week, height + (h - height) / 2L)))

  /**
   * Collateral value and debt in the oracle rule's common unit: C = 100 * nanoERG + price * SigUSD raw, and
   * L = 100 * repayment nanoERG or price * repayment raw SigUSD. Other tokens count as zero. None for an unusable
   * price, and for a loan in a market without an oracle, whose repayment nothing can value.
   */
  def coverOf(market: Market, collateralErg: Long, collateral: Seq[Token], repayment: Long,
              price: Long): Option[(BigInt, BigInt)] =
    if (price <= 0L || !market.hasOracle) None
    else {
      val sigUsd = collateral.filter(_.id == Market.SigUsdId).map(t => BigInt(t.amount)).sum
      val value = BigInt(collateralErg) * 100 + BigInt(price) * sigUsd
      val debt = if (market.token.isEmpty) BigInt(repayment) * 100 else BigInt(price) * repayment
      if (debt <= 0) None else Some(value -> debt)
    }

  /**
   * Where collateral crosses `ratioBps` of the repayment, as an oracle price in nanoERG per USD, and which way:
   * `belowWhenHigher` is true when prices above it (ERG cheaper) put the collateral below the ratio. None when
   * no price moves it across: all-ERG collateral against an ERG repayment, or SigUSD that covers it alone,
   * or a loan in a market without an oracle.
   */
  def crossingPrice(market: Market, collateralErg: Long, collateral: Seq[Token], repayment: Long,
                    ratioBps: Long): Option[(BigInt, Boolean)] = {
    val sigUsd = collateral.filter(_.id == Market.SigUsdId).map(t => BigInt(t.amount)).sum
    if (!market.hasOracle) None
    else if (market.token.isEmpty) {
      // (100 E + P U) 10000 < 100 R ratio  <=>  P < 100 (R ratio - 10000 E) / (10000 U)
      val gap = BigInt(100) * (BigInt(repayment) * ratioBps - BigInt(10000) * collateralErg)
      if (sigUsd <= 0 || gap <= 0) None else Some((gap / (sigUsd * 10000)) -> false)
    } else {
      // (100 E + P U) 10000 < P R ratio  <=>  P > 1000000 E / (R ratio - 10000 U)
      val gap = BigInt(repayment) * ratioBps - sigUsd * 10000
      if (gap <= 0) None else Some((BigInt(1000000) * collateralErg / gap) -> true)
    }
  }

  /** An oracle price, nanoERG per USD, as dollars per ERG. */
  def usdPerErg(price: BigInt): String =
    if (price <= 0) "an unbounded price"
    else "$" + (BigDecimal(1000000000) / BigDecimal(price)).setScale(4, BigDecimal.RoundingMode.HALF_UP).bigDecimal.toPlainString

  /** The bond a fill of `order` at `start` would make, as the cover and offer checks read it. */
  def prospective(order: StdOrder, start: Long, maturity: Long, feeReserve: Long = 0L): StdBond =
    StdBond(order.box, order.market, order.terms, order.principalTokens, order.borrowerHash, order.liqHash,
      feeReserve, start, maturity, pending = true)
}
