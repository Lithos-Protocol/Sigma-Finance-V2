package org.lithosprotocol.sigmafi
package standard

/**
 * What defaulted collateral costs while it is sold in parts, in exact integers. Three contracts sell this way: the
 * loan's own sale (ZC_Standard_VaultSale), auctioned share vaults and series pools. A lot is counted in billionths of what
 * it was at the start, never by the cash raised, so an earlier part cannot make a later one cheaper.
 */
object SalePricing {
  /** A whole lot, in the billionths a sale counts in. */
  val Whole: Long = 1000000000L
  /** The least one purchase takes, unless it takes all that is left or ends the sale: 0.01% of the lot (Kirat, 30 December 2026). */
  val SmallestPart: Long = 100000L
  /** What a defaulting borrower owes over the repayment, in basis points of it. */
  val ChargeBps: Long = 1000L
  /** A sale's start price at maturity, in basis points of the repayment, and the blocks its price takes to halve. */
  val MinStart: Long = 30000L
  val MaxStart: Long = 60000L
  val Halving: Long = 60L
  /** How long a selling vault rests before its holder collects without the rule. */
  val LastResort: Int = 21600

  def ceil(n: BigInt, d: BigInt): BigInt = (n + d - 1) / d

  /** `amount` basis points of a repayment, `elapsed` blocks into a price that halves every `halving`, as an exact fraction. */
  private def fallen(repayment: BigInt, bps: BigInt, halving: Long, elapsed: Long): (BigInt, BigInt) =
    (repayment * bps * (2 * halving - elapsed % halving), BigInt(10000) * 2 * halving * BigInt(2).pow((elapsed / halving).min(64L).toInt))

  /** The debt a sale raises: the repayment and the charge, rounded up. */
  def debt(repayment: Long): BigInt = ceil(BigInt(repayment) * (10000L + ChargeBps), 10000)

  /** The price of a loan's whole lot, its own currency included, never under the debt. */
  def price(repayment: Long, start: Long, elapsed: Long): BigInt = {
    val (n, d) = fallen(repayment, start, Halving, elapsed)
    ceil(n, d).max(debt(repayment))
  }

  /** Whether the price has reached the debt, from when on the bond unit's holder may collect. */
  def atDebt(repayment: Long, start: Long, elapsed: Long): Boolean = price(repayment, start, elapsed) == debt(repayment)

  /** The start price of a sale before maturity, for a loan's ratio in basis points: 1.2 times it, and 300% at least with a token no oracle prices. */
  def earlyStart(ratio: Long, unpriced: Boolean): Long = {
    val tight = if (ratio >= MaxStart * 10 / 12) MaxStart else ratio * 12 / 10
    if (unpriced) tight.max(MinStart) else tight
  }

  /** What `sold` billionths cost at `price`, for a lot that held `own` of the currency at the start. */
  def cost(price: BigInt, own: Long, sold: Long): BigInt = ceil((price - own) * sold, Whole)

  // ─── what a loan's sale left over: auctioned shares and pools ──────────────

  /**
   * The price of the whole lot a share vault or a pool was left with, of which it holds `held` in cash from the start. It opens
   * at what the cash is short of `opening`, halves every `halving` blocks, and stops at its share of the floor. With `expiry` and
   * `fallback`, a pool's, it then falls in a straight line to nothing.
   */
  def backupPrice(repayment: Long, opening: Long, floor: Long, halving: Long, elapsed: Long, held: Long,
                  expiry: Long = Long.MaxValue, fallback: Long = 1L): BigInt = {
    val missing = (BigInt(repayment) * opening - BigInt(held) * 10000).max(0)
    val (over, under) = (BigInt(2 * halving - elapsed % halving), BigInt(2 * halving) * BigInt(2).pow((elapsed / halving).min(40L).toInt))
    val (n, d) = if (elapsed > expiry) (BigInt(floor) * (BigInt(expiry) + fallback - elapsed).max(0), BigInt(opening) * fallback)
      else if (over * opening < under * floor) (BigInt(floor), BigInt(opening)) else (over, under)
    ceil(missing * n, d * 10000)
  }

  /** The price of the items a share vault sells because they cannot be split, when its holders already have the floor in cash. */
  def thinPrice(repayment: Long, opening: Long, halving: Long, elapsed: Long): BigInt = backupPrice(repayment, opening, 0L, halving, elapsed, 0L)

  /** What stays of `amount` when a lot goes from `before` to `after` billionths: rounded up, so nothing indivisible leaves with a part. */
  def stays(amount: Long, before: Long, after: Long): Long = ceil(BigInt(amount) * after, before).toLong
}
