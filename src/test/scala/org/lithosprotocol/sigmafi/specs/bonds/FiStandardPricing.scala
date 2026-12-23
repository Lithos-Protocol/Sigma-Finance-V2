package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit.ErgoValue
import org.lithosprotocol.sigmafi.mutations.{Token, UTXO}
import scorex.crypto.hash.Blake2b256

/**
 * The FI amounts and limits the builders and the specs share, written from the contract headers' formulas: what a
 * repayment owes, the boundary price of the lend offer and of the priced order, the heights a claim is open at, the
 * bond's size limits, and what to check before a token offer is posted. Amounts are in the bond's repayment asset
 * (nanoERG or raw SigUSD) unless an asset is named. `terms` is a bond's R6, `state` its R9.
 */
object FiStandardPricing {
  /** 10000 basis points x 262800 blocks. */
  val Year: BigInt = BigInt(2628000000L)
  /** A claim or an absorb signs from this many blocks after the pot's stamp. */
  val ClaimWait: Int = 16
  /** The least blocks between the end of a call protection and maturity. */
  val ProtectionRoom: Long = 720L
  /** The most bytes of a bond, without its transaction id and index: at the fill, and after a Cure or a Recollateralize. */
  val MaxFillBytes: Int = 4040
  val MaxTopUpBytes: Int = 4053
  /** The most bytes a node accepts in any box, reference included. */
  val MaxBoxBytes: Int = 4096
  /** Blocks from the start of a covenant bond to its first checkpoint: the fill guard asks for 120 from the fill, a start may lie 8 back. */
  val FirstCheckpoint: Long = 128L

  private def clamp(v: Long, low: Long): Long = math.min(math.max(v, low), 1000000000L)

  /**
   * Accrued interest at `h`, rounded up to one raw unit: the bond adds it to a repayment and the priced ask to the
   * clean price. Blocks since the last paid coupon's due height over the period (in the first period, since the start
   * over the first offset), stopping at the last due height.
   */
  def accrued(terms: Seq[Long], state: Seq[Long], h: Long): Long = {
    val (coupon, count, first, period) = (terms(7), terms(8), clamp(terms(9), 0L), clamp(terms(10), 1L))
    val (start, paid) = (state(1), state(3))
    val span = if (paid == 0L && h < start + first) first else period
    val since = (BigInt(h) - (BigInt(start) + first + BigInt(paid) * period) + span).max(0)
    val elapsed = since.min(BigInt(span) * math.max(0L, count - paid))
    ((BigInt(coupon) * elapsed + span - 1) / span).toLong
  }

  /** What a repayment owes above R6(0): the accrued interest, or every unpaid coupon while the call protection runs. */
  def interest(terms: Seq[Long], state: Seq[Long], h: Long): Long =
    if (h - state(1) < terms.lift(15).getOrElse(0L)) terms(7) * math.max(0L, terms(8) - state(3))
    else accrued(terms, state, h)

  /** Everything the unit still pays: the repayment and the unpaid coupons. */
  def owed(terms: Seq[Long], paid: Long = 0L): BigInt = BigInt(terms.head) + BigInt(terms(7)) * (terms(8) - paid)

  /** The most a lend offer pays, its fee included, at `rate` bps with `blocks` left; `discount` is its R5(9). */
  def mostCost(terms: Seq[Long], paid: Long, rate: Long, blocks: Long, discount: Long = 0L): Long =
    (owed(terms, paid) * Year / (Year + BigInt(rate) * blocks)).min(BigInt(terms.head) * (10000L - discount) / 10000L).toLong

  /** (rate, span) of the yield a lend offer asks for with `blocks` left: its curve R5(11 or 15) on, never below R5(0). */
  def offerYield(r5: Seq[Long], erg: Boolean, blocks: Long): (BigInt, BigInt) = {
    val points = r5.drop(if (erg) 11 else 15).grouped(2).collect { case Seq(y, d) => (y, d) }.toSeq
    val below = points.count(_._2 <= blocks)
    val (rate, span) =
      if (points.isEmpty) (BigInt(r5.head), BigInt(1))
      else if (below == 0) (BigInt(points.head._1), BigInt(1))
      else if (below == points.size) (BigInt(points.last._1), BigInt(1))
      else {
        val ((y1, d1), (y2, d2)) = (points(below - 1), points(below))
        (BigInt(y1) * (d2 - d1) + (BigInt(y2) - y1) * (blocks - d1), BigInt(d2) - d1)
      }
    (rate.max(BigInt(r5.head) * span), span)
  }

  /** The most the lend offer `r5` pays, its fee included, with `blocks` left. */
  def mostCostAt(terms: Seq[Long], paid: Long, r5: Seq[Long], erg: Boolean, blocks: Long): Long = {
    val (rate, span) = offerYield(r5, erg, blocks)
    (owed(terms, paid) * Year * span / (Year * span + rate * blocks)).min(BigInt(terms.head) * (10000L - r5(9)) / 10000L).toLong
  }

  /** The least principal of a priced order at `rate` / `span` bps with `blocks` left, rounded up. */
  def leastPrincipal(terms: Seq[Long], rate: BigInt, span: BigInt, blocks: Long): Long = {
    val d = Year * span + rate * blocks
    ((owed(terms) * Year * span + d - 1) / d).toLong
  }

  /** The coupon quiet zone, in blocks. */
  def quietZone(grace: Long): Long = math.max(2L, math.min(720L, grace / 2L))

  /** Blocks a claim is open between two Pays made at the last height allowed; 0 or less: coupons come with the settlement. */
  def claimWindow(terms: Seq[Long]): Long = terms(10) - (ClaimWait - 1) - quietZone(terms(11))

  /** The batcher's raw token units for a fill at `price`, from a token offer's R5. */
  def tokenFee(r5: Seq[Long], price: Long): Long = (BigInt(r5(14)) * price / r5(11)).toLong

  /** The reward budget R5(14) that pays `fee` raw units on a price of `price` out of a capital of `price + fee`. */
  def rewardFor(price: Long, fee: Long): Long = ((BigInt(fee) * (price + fee) + price - 1) / price).toLong

  /** The spending budget R5(12), nanoERG, that lets `ergOut` nanoERG leave on a price of `price`. */
  def budgetFor(ergOut: Long, price: Long, capital: Long): Long = ((BigInt(ergOut) * capital + price - 1) / price).toLong

  /** The least price that meets the minimum fill R5(13) of a token offer within its capital; None when no price does. */
  def leastFill(r5: Seq[Long]): Option[Long] = {
    val capital = r5(11)
    def cost(p: Long): Long = p + tokenFee(r5, p)
    def enough(p: Long): Boolean = BigInt(cost(p)) * 10000 >= BigInt(capital) * r5(13)
    // cost rises with the price, so the least price that is enough is found by halving.
    var (low, high) = (1L, capital)
    if (!enough(high)) None else {
      while (low < high) { val mid = low + (high - low) / 2L; if (enough(mid)) high = mid else low = mid + 1L }
      if (cost(low) <= capital) Some(low) else None
    }
  }

  // ─── before a box is posted ───────────────────────────────────────────────

  /** The bytes of a Coll[Byte] register; None for any other type. */
  private def bytesIn(v: ErgoValue[_]): Option[Array[Byte]] =
    if (v.getType.getRType == sigma.collRType(sigma.ByteType)) Some(v.getValue.asInstanceOf[sigma.Coll[Byte]].toArray) else None

  /** What is wrong with the owner hash `r` of a box, its register `name`; `owner` is the hash of the owner's own script. */
  private def ownerProblems(name: String, registers: Seq[ErgoValue[_]], at: Int, owner: Array[Byte]): Seq[String] =
    registers.lift(at) match {
      case None => Seq(s"$name, the owner's script hash, is missing: the box could never be spent")
      case Some(v) => bytesIn(v) match {
        case None => Seq(s"$name, the owner's script hash, is not a Coll[Byte]: the box could never be spent")
        case Some(b) if b.length != 32 => Seq(s"$name, the owner's script hash, is ${b.length} bytes, not 32")
        case Some(b) if !b.sameElements(owner) => Seq(s"$name is not the hash of the owner's script")
        case _ => Nil
      }
    }

  /** What is wrong with the owner register R4 of a lend offer, `registers` from R4 on; empty when its owner can take it back. */
  def offerOwnerProblems(registers: Seq[ErgoValue[_]], owner: Array[Byte]): Seq[String] = ownerProblems("R4", registers, 0, owner)

  /**
   * What is wrong with a share mint request, `registers` from R4 on and `value` its nanoERG: R7 the owner's 32-byte hash, the
   * pull fee R8(1) at least 100000000 nanoERG, the mint fee R8(2) at least 2000000, and a value that pays for both and for the
   * vault's and the share box's 1000000 each.
   */
  def mintRequestProblems(registers: Seq[ErgoValue[_]], value: Long, owner: Array[Byte]): Seq[String] =
    ownerProblems("R7", registers, 3, owner) ++ (registers.lift(4) match {
      case Some(v) if v.getType.getRType == sigma.collRType(sigma.LongType) =>
        val t = v.getValue.asInstanceOf[sigma.Coll[Long]].toArray
        if (t.length != 3) Seq("R8 does not hold the share count, the pull fee and the mint fee")
        else Seq(
          (t(1) < 100000000L) -> "the pull fee R8(1) is under 100000000 nanoERG, so no shares are minted",
          (t(2) < 2000000L) -> "the mint fee R8(2) is under 2000000 nanoERG, so no shares are minted",
          (BigInt(value) < BigInt(2000000L) + t(1) + t(2)) -> "the request's nanoERG do not cover both fees and the two boxes of the mint"
        ).collect { case (true, problem) => problem }
      case _ => Seq("R8 is not a Coll[Long]")
    })

  /**
   * What is wrong with the pricing expression a priced order names: any hash but that of `yieldOrder`, FI_Standard_YieldOrder_Pricing
   * compiled for the order's own market, is refused. The other market's compares amounts of two assets.
   */
  def pricingProblems(pricingHash: Array[Byte], yieldOrder: Array[Byte]): Seq[String] =
    if (pricingHash.sameElements(yieldOrder)) Nil
    else Seq("the pricing expression is not FI_Standard_YieldOrder_Pricing of the order's own repayment asset")

  /** How many blocks after its start a fill of `terms` can still be mined: 8, or fewer when the first coupon is close. Below 0: never. */
  def startSlack(terms: Seq[Long]): Long =
    if (terms(8) > 0L) Seq(8L, terms(9), terms(9) + terms(11) - 30L).min else 8L

  /**
   * What to tell a borrower about an order that can still be posted, of either maturity mode: a first coupon close to the start
   * leaves the filler fewer than the 8 blocks a start may lie back, so the fill has less time to be mined.
   */
  def orderWarnings(terms: Seq[Long]): Seq[String] = {
    val slack = startSlack(terms)
    if (slack < 8L)
      Seq(s"the first coupon falls due ${terms(9)} blocks after the start: a fill must be mined within ${math.max(0L, slack)} blocks of being built, not 8")
    else Nil
  }

  /** Bytes of `v` as the node writes an unsigned number: 7 bits a byte. */
  private def vlq(v: Long): Int = math.max(1, (64 - java.lang.Long.numberOfLeadingZeros(v) + 6) / 7)

  /**
   * Bytes of the box that returns `tokens` and `value` nanoERG to `script`, a box id in its R4 and nothing after it, with its
   * reference: a creation height of 4 bytes (from height 2097152 on), and an output index under 128.
   */
  def returnBytes(script: Array[Byte], value: Long, tokens: Seq[Token]): Int =
    vlq(value) + script.length + 4 + 1 + tokens.map(t => 32 + vlq(t.amount)).sum + 1 + 34 + 33

  /** The hashes a priced order names in R8, the pricing expression's and the guard's; None for any type but Coll[Coll[Byte]]. */
  private def policiesOf(order: UTXO): Option[Seq[Array[Byte]]] = order.registers.lift(4)
    .filter(_.getType.getRType == sigma.collRType(sigma.collRType(sigma.ByteType)))
    .map(_.getValue.asInstanceOf[sigma.Coll[sigma.Coll[Byte]]].toArray.toSeq.map(_.toArray))

  /** The guard hash an order names in R8: R8 itself on the plain order, R8(1) on the priced one; empty for none. */
  private def guardOf(order: UTXO, priced: Boolean): Array[Byte] =
    (if (priced) policiesOf(order).flatMap(_.lift(1)) else order.registers.lift(4).flatMap(bytesIn)).getOrElse(Array.emptyByteArray)

  /** What is wrong with R8 and R9 of a priced order: the two hashes, the first that of `yieldOrder`, and the yield line. */
  private def pricedProblems(order: UTXO, yieldOrder: Array[Byte]): Seq[String] =
    (policiesOf(order) match {
      case Some(Seq(pricing, _)) => pricingProblems(pricing, yieldOrder)
      case _ => Seq("R8 does not hold exactly two hashes, the pricing expression's and the fill guard's (empty for none)")
    }) ++ (order.registers.lift(5).filter(_.getType.getRType == sigma.collRType(sigma.LongType))
      .map(_.getValue.asInstanceOf[sigma.Coll[Long]].toArray.toSeq) match {
      case Some(Seq(start, startYield, end, endYield)) if end > start && startYield >= 0L && endYield >= 0L => Nil
      case _ => Seq("R9 is not a yield line: start height, start yield, a later end height, end yield, no yield below 0")
    })

  /**
   * What is wrong with an order, plain or `priced`, before it is posted. `borrowerScript` is the borrower's own script and
   * `standardGuard` the hash of FI_Standard_ERG_SigUSD_FillGuard. An order that names another guard is not held to its distance.
   * `yieldOrder` is the hash of FI_Standard_YieldOrder_Pricing for the order's own market, the only one a priced order may name.
   */
  def orderProblems(order: UTXO, borrowerScript: Array[Byte], priced: Boolean, standardGuard: Array[Byte],
                    yieldOrder: Array[Byte]): Seq[String] = {
    val terms = order.parseCollReg[Long](0).toSeq
    val back = returnBytes(borrowerScript, order.value, order.tokens)
    // The bond's collateral, without the lender's fee reserve, goes back to the borrower at a repayment.
    val collateral = returnBytes(borrowerScript, order.value - terms(5), order.tokens)
    ownerProblems("R6", order.registers, 2, Blake2b256.hash(borrowerScript)) ++
      (if (priced) pricedProblems(order, yieldOrder) else Nil) ++ Seq(
      (terms(8) > 0L && terms(10) < 15L) -> s"a period R4(10) of ${terms(10)} blocks: with coupons a period under 15 never fills",
      (terms(12) > 0L && terms(9) < FirstCheckpoint && guardOf(order, priced).sameElements(standardGuard)) ->
        s"the first coupon R4(9) is ${terms(9)} blocks after the start: with a covenant and the standard fill guard write 128 or more",
      (back > MaxBoxBytes) -> s"the box that returns the order to the borrower would be $back bytes, over $MaxBoxBytes: no cancel and no refund",
      (collateral > MaxBoxBytes) -> s"the box that returns the bond's collateral would be $collateral bytes, over $MaxBoxBytes: the loan could never be repaid"
    ).collect { case (true, problem) => problem }
  }

  /** The yield line R9 of a priced order at height `h`, as (rate, span). */
  def lineAt(line: Seq[Long], h: Long): (BigInt, BigInt) = {
    val (at, span) = (math.min(math.max(h, line.head), line(2)), BigInt(line(2)) - line.head)
    (BigInt(line(1)) * span + (BigInt(line(3)) - line(1)) * (at - line.head), span)
  }

  /** The last start the order contracts' schedule check allows a bond of `terms` with a fixed maturity. */
  def lastStart(terms: Seq[Long]): Long = {
    val maturity = terms(3)
    val lastMiss = terms(9) + terms(11) + math.max(0L, terms(8) - 1L) * terms(10)
    Seq(
      if (terms(8) > 0L) maturity - 1L - lastMiss else maturity,
      if (terms(12) > 0L) maturity - 721L - terms(9) - terms(11) else maturity,
      terms.lift(15).filter(_ > 0L).fold(maturity)(maturity - ProtectionRoom - _)).min
  }

  /**
   * The last height from `now` on at which a priced order of `terms` and yield line `line` can fill within the repayment, and how
   * many blocks after its start that fill stays valid; None when there is none. The lowest of the yield's limit, the schedule's
   * and the expiry. `guarded`: a covenant order that names the standard fill guard.
   */
  def lastFill(terms: Seq[Long], line: Seq[Long], now: Long, guarded: Boolean = false): Option[(Long, Long)] = {
    def fits(h: Long, blocks: Long): Boolean = {
      val (rate, span) = lineAt(line, h)
      blocks > 0L && leastPrincipal(terms, rate, span, blocks) <= terms.head
    }
    val slack = if (guarded && terms(12) > 0L) math.min(startSlack(terms), terms(9) - 120L) else startSlack(terms)
    if (slack < 0L) None
    else if (terms(6) == 1L)
      (terms(4) - 1L to now by -1L).find(fits(_, terms(3)))
        .map(s => (s, (1L to slack).takeWhile(k => fits(s + k, terms(3) - k)).size.toLong))
    else {
      val maturity = terms(3)
      val last = lastStart(terms)
      (Seq(terms(4) - 1L, maturity - 30L, last + slack).min to now by -1L).find(h => fits(h, maturity - h))
        .map(h => (h, math.max(0L, math.min(slack, last + slack - h))))
    }
  }

  /**
   * What to tell the borrower of a priced order quoted exactly at the repayment, by its minimum `least` or by its yield at `now`:
   * the last height it can fill at. `least` is R4(1) nanoERG or R5's raw SigUSD.
   */
  def parWarnings(terms: Seq[Long], least: Long, line: Seq[Long], now: Long, guarded: Boolean = false): Seq[String] = {
    val (rate, span) = lineAt(line, now)
    val left = if (terms(6) == 1L) terms(3) else terms(3) - now
    if (least != terms.head && (left <= 0L || leastPrincipal(terms, rate, span, left) != terms.head)) Nil
    else lastFill(terms, line, now, guarded) match {
      case None => Seq("priced at the repayment, and no height is left at which it can fill")
      case Some((h, _)) if terms(6) == 0L => Seq(s"priced at the repayment: the last height it can fill at is $h")
      case Some((h, k)) => Seq(s"priced at the repayment: the last height it can fill at is $h, and a fill can be mined at most $k blocks after its start")
    }
  }

  /**
   * What is wrong with an ask and a lend offer of one owner for the same bond: a height from `now` to the first of the two
   * expiries at which the offer `r5` pays more, its fee included, than the ask asks. Anyone could then buy the unit from the ask
   * and sell it to the offer. `ask` gives the ask's price at a height; a fixed price is the same at each. `state` is the bond's R9
   * now: a coupon paid later only lowers what the offer pays.
   */
  def crossingProblems(terms: Seq[Long], state: Seq[Long], r5: Seq[Long], erg: Boolean, ask: Long => Long, askExpiry: Long, now: Long): Seq[String] =
    (now until Seq(askExpiry, r5(6), state(2)).min).find(h => mostCostAt(terms, state(3), r5, erg, state(2) - h) > ask(h))
      .map(h => s"at height $h the offer pays up to ${mostCostAt(terms, state(3), r5, erg, state(2) - h)} and the ask asks ${ask(h)}: the owner's quotes cross")
      .toSeq

  /**
   * Which terms of a lend offer that names FI_Standard_ERG_SigUSD_CollateralPolicy no bond can meet. `newBonds`: the offer is
   * meant for new bonds, whose orders name FI_Standard_ERG_SigUSD_FillGuard when `guarded`. An existing bond may have any time left.
   * Each coupon asked for beyond the first adds a period of at least 240 blocks, under any guard.
   */
  def leastTermProblems(r5: Seq[Long], r7: Seq[Long], newBonds: Boolean, guarded: Boolean = true): Seq[String] = {
    val life = if (!newBonds) 0L else if (guarded) math.max(1081L, 361L + 240L * (r7(1) - 1L)) else math.max(961L, 241L + 240L * (r7(1) - 1L))
    Seq(
      (r5(8) < 6L) -> "the oracle age R5(8) is under 6: a bond's is at least 60 and at most 10 times it",
      (r7(2) < 961L) -> "the gap R7(2) is under 961 blocks",
      (r7(3) < 240L) -> "the grace R7(3) is under 240 blocks",
      (r7(4) < 30L) -> "the cure window R7(4) is under 30 blocks",
      (r5(10) > 0L && r5(10) > r5(2) - ProtectionRoom) -> "the call protection R5(10) is over R5(2) - 720",
      (r5(2) < life) -> (s"the most blocks left R5(2) is under $life, the least life of such a new bond" +
        (if (guarded) "; write 1089 or more, since an order's first coupon should be 128 blocks after its start" else ""))
    ).collect { case (true, problem) => problem }
  }

  /**
   * What to tell the owner of a share mint request whose script is not a plain public key: a cancel's refund carries only the
   * request's id in R4, so a script that needs any other register or its own data there could never spend it. A multisig is
   * safe; it is not recognised here, and the owner is asked to check.
   */
  def ownerWarnings(ownerScript: Array[Byte]): Seq[String] =
    if (ownerScript.length == 36 && ownerScript.take(3).sameElements(Array[Byte](0, 8, 0xcd.toByte))) Nil
    else Seq("the owner is not a public key: unless it is a plain multisig, a refund made by a cancel could be locked for good")

  /**
   * What is wrong with a token offer before it is posted, empty when it can fill. `ergOut` is the nanoERG one fill lets
   * out, `value` the nanoERG the offer box holds. A term out of the contract's range is named by its place in R5.
   */
  def tokenOfferProblems(r5: Seq[Long], ergOut: Long, value: Long): Seq[String] = {
    def outside(i: Int, low: Long, high: Long = Long.MaxValue): Boolean = r5(i) < low || r5(i) > high
    val terms = Seq(
      outside(0, 0L) -> "the yield R5(0) is negative",
      outside(3, 100000000L) -> "the refund fee R5(3) is under 100000000 nanoERG",
      outside(9, 0L, 9999L) -> "the discount R5(9) is not from 0 to 9999 basis points",
      outside(11, 1L) -> "the capital R5(11) is not above 0",
      outside(12, 1L) -> "the nanoERG budget R5(12) is not above 0",
      outside(13, 100L, 10000L) -> "the minimum fill R5(13) is not from 100 to 10000 basis points",
      outside(14, 1L) -> "the reward budget R5(14) is not above 0",
      (BigInt(value) - ergOut < BigInt(1000000L) + r5(3)) -> "the nanoERG left after a fill is under 1000000 and the refund fee"
    ).collect { case (true, problem) => problem }
    if (r5(11) < 1L) terms
    else {
      // The least price a fill may have: the lender's own R5(7), or what the minimum fill asks for when that is more.
      val least = leastFill(r5).map(math.max(_, r5(7))).filter(p => p <= r5(11) && p + tokenFee(r5, p) <= r5(11))
      terms ++ (least match {
        case None => Seq("no price within the capital meets the minimum fill and the least price R5(7)")
        case Some(p) =>
          (if (tokenFee(r5, p) < 1L) Seq("the batcher fee is 0 raw units at the minimum fill") else Nil) ++
            (if (BigInt(ergOut) * r5(11) > BigInt(r5(12)) * p) Seq("the nanoERG budget does not cover a fill at the minimum") else Nil)
      })
    }
  }
}
