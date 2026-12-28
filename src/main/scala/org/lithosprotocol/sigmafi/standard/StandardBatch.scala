package org.lithosprotocol.sigmafi
package standard

import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.app._
import org.ergoplatform.appkit.ErgoValue
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

import scala.collection.mutable
import scala.util.Try

/**
 * One piece of batchable work: what it does, the CLI command that does it alone, the nanoERG it pays whoever
 * runs it (before the miner fee), and the boxes it spends, so a batch run never spends a box twice. A refund
 * or a liquidation also names its `packBox`: such work shares a transaction with others through `pack`.
 * `agedInputs` marks a bond refresh, whose transaction may spend only boxes at least 60 blocks old (EIP-39), so
 * it packs only with other bond refreshes.
 * `group` names the boxes of others it serves together, so that one that fails does not hold back the rest.
 * `ownFunds` marks a trade of the batcher's own ERG rather than a job for a fee, which a batch run leaves out unless asked.
 */
case class Work(summary: String, command: String, reward: Long, spends: Set[String], packBox: Option[String] = None,
                agedInputs: Boolean = false, ownFunds: Boolean = false, group: Option[WorkGroup] = None) {
  def packable: Boolean = packBox.isDefined
}

/** Work on several boxes with one command: `command` followed by their ids. `parts` are those ids and the fee each pays. */
case class WorkGroup(command: String, parts: Seq[(String, Long)]) {
  def one(id: String): String = s"$command $id"
  def all: String = s"$command ${parts.map(_._1).mkString(" ")}"
}

/** A scan's work, and what it passed over because no batcher can serve it, with why. */
case class BatchScan(work: Seq[Work], skipped: Seq[String])

/**
 * Part of a packed transaction: one protocol input, given the position of its first output, the outputs it
 * names, the fee it leaves the runner, and the oracle box it reads as data input 0, if any. `stamp` is the
 * creation height a piece gives an output below the current height (a bond refresh's successor): no output may be
 * stamped below an input (EIP-39), so every input of its transaction must have been made at or before it.
 */
case class Piece(boxId: String, input: Int => InputUTXO, outputs: Seq[UTXO], reward: Long, note: String,
                 oracle: Option[OracleState] = None, stamp: Option[Long] = None)

/**
 * Everything in the standard set that waits on someone other than its owner: share mints and pulls, expiry
 * refunds, liquidations, and lend offers that some order or ask would satisfy, each paying its runner a fee
 * the poster committed. It follows the zcs1 batching rules: refunds and liquidations pack into shared
 * transactions, offers take the source that gives them the best yield, and boxes that do not disclose the
 * scripts they name are passed over.
 */
trait StandardBatch extends AppBase { self: StandardApp =>

  import StandardBatch._
  import StandardProtocol._

  /** The USD oracle pool's state, read once per run. */
  private[standard] lazy val oracleNow: Option[OracleState] = Try(oracle()).toOption.flatten

  // ═══ PIECES ═══════════════════════════════════════════════════════════════

  private[standard] def orderRefund(order: StdOrder): Piece = {
    if (height.toLong < order.expiry) fail(s"the order expires at height ${order.expiry}; it can be refunded from then on")
    if (order.expiryFee < MinBatchingFee || order.expiryFee > order.box.value - MinBox)
      fail("the order's expiry fee is outside its contract's bounds, so only its borrower can cancel it")
    val refund = UTXO(Contract(borrowerTree(order.borrowerHash, order.box)), order.box.value - order.expiryFee,
      order.collateral, Seq(bytesValue(order.box.id.getBytes)))
    Piece(order.box.id.toString, i => order.box.withCtxVar(0.toByte, intValue(i)), Seq(refund), order.expiryFee,
      s"returns ${Fmt.contents(refund.value, refund.tokens)} to the borrower of order ${order.box.id}, for its " +
        s"${Fmt.erg(order.expiryFee)} expiry fee")
  }

  private[standard] def offerRefund(o: StdOffer): Piece = {
    if (height.toLong < o.expiry) fail(s"the offer expires at height ${o.expiry}; it can be refunded from then on")
    if (o.batcherFee < 0L) fail("the offer's fee is negative: only its owner can cancel it")
    val taken = if (o.batcherFee <= o.box.value - MinBox) o.batcherFee else 0L
    val refund = UTXO(Contract(ownerTree(o.ownerHash, o.box, "offer owner")), o.box.value - taken, o.box.tokens,
      Seq(bytesValue(o.box.id.getBytes)))
    Piece(o.box.id.toString, i => o.box.withCtxVar(0.toByte, intValue(i)), Seq(refund), taken,
      s"returns ${Fmt.contents(refund.value, refund.tokens)} to the owner of offer ${o.box.id}, for its " +
        s"${Fmt.erg(taken)} batcher fee")
  }

  private[standard] def askRefund(ask: StdAsk): Piece = {
    if (height.toLong < ask.expiry) fail(s"the ask expires at height ${ask.expiry}; it can be refunded from then on")
    val refund = UTXO(Contract(ownerTree(ask.sellerHash, ask.box, "seller")), math.min(MinBox, ask.box.value),
      Seq(ask.token), Seq(bytesValue(ask.box.id.getBytes)))
    Piece(ask.box.id.toString, i => ask.box.withCtxVar(0.toByte, intValue(i)), Seq(refund), ask.box.value - refund.value,
      s"returns ${ask.token.amount} of ${ask.token.id} to the seller of ask ${ask.box.id}, for " +
        Fmt.erg(ask.box.value - refund.value))
  }

  private[standard] def lotRefund(lot: StdLot): Piece = {
    if (height.toLong < lot.expiry) fail(s"the lot expires at height ${lot.expiry}; it can be refunded from then on")
    if (lot.refundFee < 0L) fail("the lot's refund fee is negative: only its seller can cancel it")
    val taken = if (lot.refundFee <= lot.box.value - MinBox) lot.refundFee else 0L
    val refund = UTXO(Contract(ownerTree(lot.sellerHash, lot.box, "seller")), lot.box.value - taken, lot.box.tokens,
      Seq(bytesValue(lot.box.id.getBytes)))
    Piece(lot.box.id.toString, i => lot.box.withCtxVar(0.toByte, intValue(i)), Seq(refund), taken,
      s"returns lot ${lot.box.id} to its seller, for its ${Fmt.erg(taken)} refund fee")
  }

  /** The oracle price an early liquidation of `b` reads: None from maturity on, or when the bond has no terms its rule accepts. */
  private def liquidationOracle(b: StdBond): Option[OracleState] = protocol.ruleOf(b.liqHash) match {
    case Some(OracleRatio(_)) if height.toLong < b.maturity && oracleTerms(b.market, b.payload).isDefined =>
      val price = readableOracle(oracleNow.getOrElse(fail("the node's index has no single USD oracle pool box")))
      if (height.toLong + 1L - price.created > b.payload(1))
        fail(s"the oracle price is from height ${price.created}, older than bond ${b.box.id} accepts (${b.payload(1)} blocks)")
      Some(price)
    case _ => None
  }

  /** The vault output of a liquidation, holding at least `value`, and the borrower's output when something is due. */
  private def liquidationOutputs(b: StdBond, value: Long, proceeds: Seq[Token], back: Option[(Long, Seq[Token])]): Seq[UTXO] = {
    def funded(u: UTXO, least: Long): UTXO = u.setValue(math.max(least, minBoxValue(u.setValue(math.max(least, MinBox)))))
    val tag = bytesValue(b.box.id.getBytes)
    funded(UTXO(protocol.contracts.vault, MinBox, b.box.tokens.head +: proceeds, Seq(tag, ErgoValue.of(1.toByte))), value) +:
      back.toSeq.map { case (erg, tokens) => funded(UTXO(Contract(bondBorrowerTree(b)), MinBox, tokens, Seq(tag)), erg) }
  }

  /** The bond with its rule in var 0, the vault output's index in var 1 and, when there is one, the borrower's in var 2. */
  private def liquidationInput(b: StdBond, first: Int, refund: Boolean): InputUTXO = {
    val rule = protocol.ruleOf(b.liqHash).getOrElse(fail(s"bond ${b.box.id} names a liquidation expression this client does not know"))
    val input = b.box.withCtxVar(0.toByte, bytesValue(rule.expression.valueBytes)).withCtxVar(1.toByte, intValue(first))
    if (refund) input.withCtxVar(2.toByte, intValue(first + 1)) else input
  }

  /**
   * A liquidation that needs no buyer: an early split or, from maturity, the split or the whole collateral. An early
   * one reads the oracle pool as data input 0. The bond's fee reserve goes to the runner, less what it adds to
   * outputs under their box minimum. A bond whose collateral is up for sale is refused: `buy-lot` buys it.
   */
  private[standard] def liquidation(b: StdBond): Piece = {
    val reads = liquidationOracle(b)
    protocol.liquidationOf(b, height.toLong, reads.map(_.price)) match {
      case Left(why) => fail(s"bond ${b.box.id}: $why")
      case Right(sale: OnSale) => fail(s"bond ${b.box.id}'s collateral is up for sale at ${Units.amount(sale.price, b.market)} " +
        s"(`buy-lot ${b.box.id}`); unsold, it can be liquidated from height ${sale.ends}")
      case Right(s: SettleNow) =>
        val outputs = liquidationOutputs(b, s.vaultErg, s.proceeds, s.back)
        val reward = b.box.value - outputs.map(_.value).sum
        Piece(b.box.id.toString, i => liquidationInput(b, i, s.back.isDefined), outputs, reward,
          s"liquidates bond ${b.box.id} (${b.market}), for ${Fmt.erg(reward)} of its fee reserve: " +
            (if (s.whole) "all the collateral goes to the lender"
             else s"${Fmt.contents(outputs.head.value, s.proceeds)} to the lender" +
               outputs.lift(1).fold("")(o => s", ${Fmt.contents(o.value, o.tokens)} back to the borrower")), reads)
    }
  }

  /**
   * Buy a matured bond's collateral at its auction's current price, in the loan's currency. The lender's vault gets
   * the debt and the borrower the rest; this wallet gets all the collateral, which may pay part of the price, and
   * the bond's fee reserve. The price only falls, so a purchase priced now stays valid at later heights.
   */
  def buyCollateral(b: StdBond): Prepared =
    protocol.liquidationOf(b, height.toLong, None) match {
      case _ if height.toLong < b.maturity => fail(s"bond ${b.box.id} matures at height ${b.maturity}: nothing is for sale before that")
      case Left(why) => fail(s"bond ${b.box.id}: $why")
      case Right(_: SettleNow) => fail(s"bond ${b.box.id}'s collateral is not for sale: `liquidate ${b.box.id}` settles it")
      case Right(sale: OnSale) =>
        val m = b.market
        // ERG due under a box minimum needs no output for the borrower: the vault gets the whole price.
        val hasBack = if (m.token.isEmpty) sale.due >= MinBox else sale.due > 0L
        val outputs = m.token match {
          case None => liquidationOutputs(b, if (hasBack) sale.debt else sale.price, Seq.empty,
            if (hasBack) Some(sale.due -> Seq.empty[Token]) else None)
          case Some(id) => liquidationOutputs(b, MinBox, Seq(Token(id, sale.debt)),
            if (hasBack) Some(0L -> Seq(Token(id, sale.due))) else None)
        }
        prepare(s"Buy the collateral of bond ${b.box.id}", plan(Seq(liquidationInput(b, 0, hasBack)), outputs), Seq(
          s"price now: ${Units.amount(sale.price, m)}, falling to ${Units.amount(sale.debt, m)} by height ${sale.ends}",
          s"you receive ${Fmt.contents(b.collateralErg, b.collateral)} and the ${Fmt.erg(b.feeReserve)} fee reserve; any ${m.name} " +
            "among it pays part of the price",
          s"the lender gets ${Units.amount(sale.debt, m)} and the borrower ${Units.amount(if (hasBack) sale.due else 0L, m)}"))
    }

  /**
   * A paid refresh (StandardProtocol.RefreshAge): the box re-created unchanged, keeping at most the bounty and never
   * going under the box's floor, its successor named in context var 9. Bonds, bond vaults and share vaults pack with
   * other pieces; a wrap vault must be its transaction's only input (`wrapRefresh`). A bond's successor is stamped
   * 60 blocks back, so the borrower may recollateralize at once, and the transaction discloses the borrower's script
   * (zcs1), so later batchers still find it.
   */
  private[standard] def refreshPiece(box: InputUTXO): Piece = {
    val now = height.toLong
    val created = box.input.getCreationHeight.toLong
    if (!refreshable(created, now))
      fail(s"box ${box.id} was made at height $created; it can be refreshed from height ${created + RefreshAge + 1}")
    val (floor, stamp, what, regs) = protocol.asBond(box) match {
      case Some(b) =>
        if (now < b.maturity && now + 1L >= b.maturity - RefreshMaturityGap)
          fail(s"bond ${box.id} matures at height ${b.maturity}: it is not refreshed in the $RefreshMaturityGap blocks " +
            "before maturity, where a refresh could void a borrower's repayment; from maturity on it may be")
        bondBorrowerTree(b)
        (b.feeReserve + MinBox, now - RecollateralizeWait, s"bond ${box.id}", box.registers.take(6))
      case None =>
        protocol.asSettlement(box).map(_ => (MinBox, now, s"bond vault ${box.id}", box.registers.take(2)))
          .orElse(protocol.asShareVault(box).map(v =>
            (if (v.holding) MinBox + v.pullFee else MinBox, now, s"share vault ${box.id}",
              box.registers.take(if (v.dutch) 5 else if (v.holding) 2 else 3))))
          .getOrElse(fail(s"${box.id} is not a bond, bond vault or share vault (a wrap vault is refreshed on its own)"))
    }
    val base = UTXO(Contract(box.input.getErgoTree), MinBox, box.tokens, regs, Some(stamp.toInt))
    val minErg = minBoxValue(base)
    val effectiveFloor = math.max(floor, minErg)
    val value = math.max(refreshedValue(box.value, effectiveFloor), minErg)
    val successor = base.setValue(value)
    val reward = math.max(0L, box.value - value)
    Piece(box.id.toString, i => box.withCtxVar(9.toByte, intValue(i)), Seq(successor), reward,
      s"refreshes $what, made at height $created, for a ${Fmt.erg(reward)} bounty",
      stamp = if (stamp < now) Some(stamp) else None)
  }

  /** Refresh boxes old enough for it: several bonds and vaults pack into one transaction; a wrap vault goes alone. */
  def refresh(boxIds: Seq[String]): Prepared = {
    if (boxIds.isEmpty) fail("name at least one box id")
    val boxes = boxIds.distinct.map(unspent)
    boxes.flatMap(protocol.asWrapVault) match {
      case Seq(v) if boxes.size == 1 => wrapRefresh(v)
      case Seq() => boxes.flatMap(series.asPool) match {
        case Seq(p) if boxes.size == 1 => refreshPool(p)
        case Seq() => packed(s"Refresh ${boxes.size} box(es)", boxes.map(b => series.asSlot(b).fold(refreshPiece(b))(slotRefresh)))
        case _ => fail("a series pool is refreshed on its own: refresh each one by itself")
      }
      case _ => fail("a wrap vault must be its refresh's only input: refresh each one by itself")
    }
  }

  /**
   * Several pieces in one transaction: inputs in order, each naming its own outputs, one miner fee, and the
   * fees left over to this wallet. Each contract reads only its own context variables and outputs, so pieces
   * of different kinds mix.
   */
  private[standard] def packed(title: String, pieces: Seq[Piece]): Prepared = {
    if (pieces.isEmpty) fail("nothing to do")
    if (pieces.map(_.boxId).distinct.size != pieces.size) fail("a box is named twice")
    if (pieces.size > PackLimit) fail(s"pack at most $PackLimit boxes into one transaction")
    val starts = pieces.scanLeft(0)(_ + _.outputs.size)
    val inputs = pieces.zip(starts).map { case (p, at) => p.input(at) }
    val price = pieces.flatMap(_.oracle).headOption
    // A bond refresh stamps its successor 60 blocks back, and no output may be stamped below an input (EIP-39):
    // every input, the wallet's included, must have been made by then.
    val madeBy = pieces.flatMap(_.stamp).reduceOption(_ min _)
    madeBy.foreach { stamp =>
      pieces.zip(inputs).foreach { case (p, in) =>
        val made = in.input.getCreationHeight.toLong
        if (made > stamp) fail(s"box ${p.boxId} was made at height $made, but a bond refresh here stamps its successor " +
          s"at height $stamp, and no output may be stamped below an input (EIP-39): refresh bonds in a transaction of " +
          "their own")
      }
    }
    prepare(title, plan(inputs, pieces.flatMap(_.outputs), dataInputs = price.map(_.box).toSeq, madeBy = madeBy),
      pieces.map(_.note) ++
        price.map(o => s"oracle price: ${o.price} nanoERG per USD, from height ${o.created}") ++
        Seq(s"you keep ${Fmt.erg(pieces.map(_.reward).sum)} in fees, less the miner fee"))
  }

  /** Refund expired orders, offers and asks and liquidate bonds, any mix, in one transaction. */
  def pack(boxIds: Seq[String]): Prepared = {
    if (boxIds.isEmpty) fail("name at least one box id")
    val pieces = boxIds.distinct.map { id =>
      val box = unspent(id)
      protocol.asOrder(box).map(orderRefund)
        .orElse(protocol.asOffer(box).map(offerRefund))
        .orElse(protocol.asAsk(box).map(askRefund))
        .orElse(protocol.asLot(box).map(lotRefund))
        .orElse(protocol.asBond(box).map(b => if (refreshable(box.input.getCreationHeight.toLong, height.toLong) &&
          (Try(liquidation(b)).isFailure || b.feeReserve == 0L)) refreshPiece(box) else liquidation(b)))
        .orElse((protocol.asSettlement(box) orElse protocol.asShareVault(box)).map(_ => refreshPiece(box)))
        .orElse(seriesOrderRefund(box))
        .orElse(series.asSlot(box).map(slotRefresh))
        .getOrElse(fail(s"$id is not a ZC Standard order, offer, ask, lot, bond, vault, series order or series position"))
    }
    packed(s"Pack ${pieces.size} refund(s), liquidation(s) and refresh(es)", pieces)
  }

  // ═══ SCAN ═════════════════════════════════════════════════════════════════

  def batchable(): Seq[Work] = batchScan().work

  /**
   * Every piece of work worth running now. Refunds and liquidations pack together, so each is listed when it
   * pays anything; everything else must pay more than the miner fee alone. A box whose creating transaction
   * does not disclose the script it names is passed over and reported.
   */
  def batchScan(): BatchScan = {
    val work = mutable.ArrayBuffer.empty[Work]
    val skipped = mutable.LinkedHashMap.empty[String, String]
    // Paths open from a height count at the signing height; ones open before it, at the next block.
    val now = height.toLong
    val next = now + 1L
    // While a refresh in the mempool spends the oracle box, nothing that reads it can be built.
    val usableOracle = oracleNow.filterNot(_.refreshing)
    if (oracleNow.exists(_.refreshing))
      skipped("oracle") = "offer matches and early oracle liquidations: the oracle pool is being refreshed; next block"
    def alone(fee: Long) = fee > minerFee
    def served(hash: Array[Byte], box: InputUTXO, what: String, who: String): Boolean = {
      val ok = discloses(hash, box)
      if (!ok) skipped(box.id.toString) = s"$what ${box.id}: does not disclose its $who's script (zcs1); only the $who can act on it"
      ok
    }
    def packWork(summary: String, command: String, reward: Long, box: String) =
      Work(summary, command, reward, Set(box), Some(box))

    shareRequests().filter(r =>
      alone(r.mintFee) &&
      r.shares >= 1L && r.shares <= 1000000000L &&
      r.pullFee >= MinBatchingFee && r.mintFee >= MinBatchingFee &&
      BigInt(r.box.value) - r.mintFee >= BigInt(2L * MinBox) + r.pullFee &&
      r.dutch.forall(_ => AuctionTerms.fromLongs(r.auction).exists(a => Try(checkAuction(a)).isSuccess) &&
        Try(bondState(r.bondAsset)).isSuccess) &&
      served(r.ownerHash, r.box, "share request", "owner")).foreach { r =>
      work += Work(s"mint ${r.shares} shares of bond ${r.bondAsset}" +
        r.dutch.fold(" (plain fractional)")(_ => AuctionTerms.fromLongs(r.auction).fold(" (Dutch pair)")(a => s" (${a.kind})")),
        s"mint-shares ${r.box.id}", r.mintFee, Set(r.box.id.toString))
    }
    val settled = settlements().map(s => s.asset -> s).toMap
    shareVaults().filter(v => v.holding && settled.contains(v.bondAsset) && v.pullFee >= 0L && v.pullFee <= v.box.value &&
      alone(v.pullFee) && Try(pull(v.box.id.toString)).isSuccess).foreach { v =>
      work += Work(s"pull the settled bond ${v.bondAsset} into its share vault", s"pull ${v.box.id}", v.pullFee,
        Set(v.box.id.toString, settled(v.bondAsset).box.id.toString))
    }

    val liveBonds = self.bonds()
    liveBonds.foreach { b =>
      // What needs a buyer is not a job for a fee, and is left to `buy-lot`.
      Try(liquidation(b)).toOption.filter(_.reward > 0L).foreach(p =>
        work += packWork(s"liquidate bond ${b.box.id} (${b.market})", s"liquidate ${b.box.id}", p.reward, b.box.id.toString))
    }

    // Paid refreshes: anything more than two years old that pays a bounty. A bond that is also due is liquidated
    // instead, and none is refreshed in the blocks before its maturity.
    def bounty(box: InputUTXO, floor: Long, regCount: Int): Long = {
      val minErg = minBoxValue(UTXO(Contract(box.input.getErgoTree), MinBox, box.tokens, box.registers.take(regCount)))
      val kept = math.max(refreshedValue(box.value, math.max(floor, minErg)), minErg)
      math.max(0L, box.value - kept)
    }
    def old(box: InputUTXO): Boolean = refreshable(box.input.getCreationHeight.toLong, now)
    val liquidating = work.flatMap(_.packBox).toSet
    liveBonds.filter(b => old(b.box) && !liquidating(b.box.id.toString) &&
      (now >= b.maturity || next < b.maturity - RefreshMaturityGap) && bounty(b.box, b.feeReserve + MinBox, 6) > 0L &&
      Try(bondBorrowerTree(b)).isSuccess).foreach { b =>
      work += packWork(s"refresh bond ${b.box.id}, made at height ${b.box.input.getCreationHeight}", s"refresh ${b.box.id}",
        bounty(b.box, b.feeReserve + MinBox, 6), b.box.id.toString).copy(agedInputs = true)
    }
    (settlements().map(s => (s.box, MinBox, 2)) ++
      shareVaults().map(v => (v.box, if (v.holding) MinBox + v.pullFee else MinBox, if (v.dutch) 5 else if (v.holding) 2 else 3)))
      .filter { case (box, floor, regs) => old(box) && bounty(box, floor, regs) > 0L }.foreach { case (box, floor, regs) =>
        work += packWork(s"refresh vault ${box.id}, made at height ${box.input.getCreationHeight}", s"refresh ${box.id}",
          bounty(box, floor, regs), box.id.toString)
      }
    wrapVaults().filter(v => old(v.box) && alone(bounty(v.box, MinBox, 0))).foreach { v =>
      work += Work(s"refresh wrap vault ${v.box.id} (alone: it holds a wrapped token)", s"refresh ${v.box.id}",
        bounty(v.box, MinBox, 0), Set(v.box.id.toString))
    }
    wrapRequests().filter(r => alone(r.mintFee) && r.mintFee >= MinBatchingFee && r.mintFee <= r.box.value - 2L * MinBox &&
      served(r.ownerHash, r.box, "wrap request", "owner")).foreach { r =>
      work += Work(s"mint the wrap receipt for ${r.wrapped.amount} of ${r.wrapped.id}", s"mint-wrap ${r.box.id}", r.mintFee,
        Set(r.box.id.toString))
    }

    val openOrders = orders()
    openOrders.filter(o => now >= o.expiry && o.expiryFee >= MinBatchingFee && o.expiryFee <= o.box.value - MinBox &&
      served(o.borrowerHash, o.box, "order", "borrower")).foreach { o =>
      work += packWork(s"return expired order ${o.box.id} to its borrower", s"refund-order ${o.box.id}", o.expiryFee, o.box.id.toString)
    }
    val allOffers = offers()
    allOffers.filter(o => now >= o.expiry && o.batcherFee > 0L && o.batcherFee <= o.box.value - MinBox &&
      served(o.ownerHash, o.box, "lend offer", "owner")).foreach { o =>
      work += packWork(s"return expired offer ${o.box.id} to its owner", s"refund-offer ${o.box.id}", o.batcherFee, o.box.id.toString)
    }
    val openAsks = asks()
    openAsks.filter(a => now >= a.expiry && a.box.value > MinBox && served(a.sellerHash, a.box, "ask", "seller")).foreach { a =>
      work += packWork(s"return expired ask ${a.box.id} to its seller", s"refund-ask ${a.box.id}", a.box.value - MinBox,
        a.box.id.toString)
    }
    lots().filter(l => now >= l.expiry && l.refundFee > 0L && l.box.value - l.refundFee >= MinBox &&
      served(l.sellerHash, l.box, "lot", "seller")).foreach { l =>
      work += packWork(s"return expired lot ${l.box.id} to its seller", s"refund-lot ${l.box.id}", l.refundFee, l.box.id.toString)
    }

    // Matches. Offers go by maximum remaining batcher reward, highest first, then box id; each takes the order or ask that gives it
    // the highest yield, then the lower box id. A source goes to one offer per scan.
    val orderSources = openOrders.filter(order => next < order.expiry && Try(checkOrder(order)).isSuccess &&
      served(order.borrowerHash, order.box, "order", "borrower"))
    val askSources = openAsks.filter(a => next < a.expiry && served(a.sellerHash, a.box, "ask", "seller"))
    // Shares carry their auction terms in their mint request: one lookup per share token, whatever the offers.
    val mintRequests = mutable.Map.empty[String, Option[StdShareRequest]]
    def mintRequest(shareId: org.ergoplatform.sdk.ErgoId) = mintRequests.getOrElseUpdate(shareId.toString, shareMintRequest(shareId))
    // Units of a series: its pool and slots are read once, whatever the offers.
    val unitPools = mutable.Map.empty[String, Option[(SeriesPool, Seq[SeriesPosition])]]
    def unitPool(token: org.ergoplatform.sdk.ErgoId) =
      unitPools.getOrElseUpdate(token.toString, Try(seriesOf(token)).toOption.flatten.map(p => p -> positions(p)))
    val taken = mutable.Set.empty[String]
    allOffers.filter(o => next < o.expiry && alone(o.fillFee(o.capital)) && served(o.ownerHash, o.box, "lend offer", "owner"))
      .sortBy(o => (-o.fillFee(o.capital), o.box.id.toString)).foreach { o =>
        type Match = (BigInt, String, Work, () => Prepared)
        // Anyone can post an offer or an order with any terms, so one that cannot be read is no match, never an end to the scan.
        val fromOrders: Seq[Match] = orderSources.filter(x => x.market == o.market && !taken(x.box.id.toString)).flatMap { original => Try[Option[Match]] {
          // A window order matches at the maturity zcs1's rule picks for this offer, if any maturity in it suits both.
          val chosen = if (original.window) windowMaturity(o, original, usableOracle) else Some(orderMaturity(original, height.toLong))
          chosen.flatMap { maturity =>
            val order = resolveOrder(original, height.toLong, Some(maturity))
            val bond = prospective(order, height.toLong, maturity, o.feeReserve)
            if (!alone(o.fillFee(order.principal)) || offerRefusal(o, bond, order.principal, 1L, 1L, usableOracle, primary = true).nonEmpty ||
              guardRefusal(order, bond, usableOracle).nonEmpty) None
            else Some((impliedYield(o, order.repayment, order.principal, 1L, 1L, maturity), order.box.id.toString,
              Work(s"fill order ${order.box.id} from offer ${o.box.id}" + (if (original.window) s" at maturity $maturity" else ""),
                s"match-offer ${o.box.id} --order ${order.box.id}" + (if (original.window) s" --maturity $maturity" else ""),
                o.fillFee(order.principal), Set(o.box.id.toString, order.box.id.toString)),
              () => matchOrder(o.box.id.toString, order.box.id.toString, chosen.filter(_ => original.window))))
          }
        }.toOption.flatten.toSeq }
        val fromAsks: Seq[Match] = askSources.filter(a => a.market == o.market && !taken(a.box.id.toString)).flatMap { a =>
          Try[Option[Match]] {
            val claimed = unitPool(a.token.id).filter(_ => o.unitRule.isDefined)
              .map { case (p, held) => unitClaim(o, p, held, usableOracle).fold(fail, identity) }
            val (asset, whole) = claimed.fold(bondOf(a.token.id).get)(c => a.token.id -> c.pool.supply)
            def affordableUnits(u: Long): Boolean = Try(askPrice(a, u)._1).toOption.exists { p =>
              if (o.market.token.isEmpty) {
                val eff = math.max(p, MinBox)
                val ergOut = BigInt(o.fillFee(eff)) + MinBox + eff
                BigInt(o.box.value) - ergOut >= minContinuationErg(o, eff)
              } else {
                val ergOut = BigInt(o.fillFee(p)) + 2L * MinBox
                p <= o.capital && BigInt(o.box.value) - ergOut >= BigInt(math.max(minContinuationErg(o, p), MinBox + o.batcherFee))
              }
            }
            val units = if (whole == 1L) 1L
              else if (affordableUnits(a.token.amount) || a.minFill >= a.token.amount) a.token.amount
              else {
                var lo = a.minFill
                var hi = a.token.amount
                var best = 0L
                while (lo <= hi) {
                  val mid = lo + (hi - lo) / 2L
                  if (affordableUnits(mid)) { best = mid; lo = mid + 1L } else hi = mid - 1L
                }
                best
              }
            if (units < 1L || (units < a.minFill && units != a.token.amount)) None
            else {
              val price = if (o.market.token.isEmpty) math.max(askPrice(a, units)._1, MinBox) else askPrice(a, units)._1
              def found(repayment: Long, maturity: Long): Match =
                (impliedYield(o, repayment, price, units, whole, maturity), a.box.id.toString,
                  Work(s"buy $units of ${a.token.id} from ask ${a.box.id} with offer ${o.box.id}",
                    s"match-offer ${o.box.id} --ask ${a.box.id}" + (if (units != a.token.amount) s" --amount $units" else ""),
                    o.fillFee(price), Set(o.box.id.toString, a.box.id.toString)),
                  () => matchAsk(o.box.id.toString, a.box.id.toString, Some(units)))
              if (!alone(o.fillFee(price))) None
              else claimed match {
                case Some(c) => if (unitRefusal(o, c, price, units).nonEmpty) None else Some(found(c.repayment, c.pool.terms.maturity))
                case None =>
                  val bond = liveBonds.find(_.asset == asset).get
                  val shares = a.token.id != asset
                  // As match-offer: shares only when the offer buys them and their auction is inside its bounds.
                  if (shares && mintRequest(a.token.id).forall(req => shareRefusal(o, req).nonEmpty)) None
                  else if (offerRefusal(o, bond, price, units, whole, usableOracle, shares = shares).nonEmpty ||
                    saleGuardRefusal(a, bond, usableOracle).nonEmpty) None
                  else Some(found(bond.repayment, bond.maturity))
              }
            }
          }.toOption.flatten.toSeq
        }
        // A match that cannot be built, such as one whose continuation is too large, must not keep the source from other offers.
        (fromOrders ++ fromAsks).sortBy { case (y, id, _, _) => (-y, id) }.find { case (_, _, _, built) =>
          !walletAvailable || Try(built()).isSuccess
        }.foreach { case (_, id, w, _) =>
          work += w
          taken += id
        }
      }
    // Lend offers chose first, above; a series pool lends to what they left.
    work ++= seriesWork(orderSources, askSources, taken.toSet, usableOracle)
    BatchScan(work.result(), skipped.values.toSeq)
  }

  /**
   * The simple yield a purchase gives the offer, in basis points a year times 1,000,000, for ranking: R for
   * `units` of `whole` against the cost, the price plus the batcher fee on an ERG offer, as its own test reads it.
   */
  private[standard] def impliedYield(o: StdOffer, repayment: Long, price: Long, units: Long, whole: Long,
                                     maturity: Long): BigInt = {
    val cost = (if (o.market.token.isEmpty) BigInt(price) + o.fillFee(price) else BigInt(price)) * whole
    val left = math.max(maturity - (height.toLong + 1L), 1L)
    (BigInt(repayment) * units - cost) * BigInt(2628000000L) * 1000000 / (cost * left)
  }

  // ═══ RUN ══════════════════════════════════════════════════════════════════

  /**
   * Run the work, in rounds. Each round scans again, packs the refunds, liquidations and refreshes into
   * transactions of at most PackLimit pieces that together pay more than the miner fee (bond refreshes only with
   * each other, since they spend aged boxes alone), and runs everything else one by one.
   * A later round finds what an earlier one made, such as an offer's continuation, so several fills of one
   * offer chain in a single run; with a node that reads the mempool they can land in one block. A box is
   * spent at most once, and a command that failed is not tried again. `run` executes a command line and
   * says whether it worked. Returns each command with its outcome.
   */
  def runBatch(run: String => Boolean, maxRounds: Int = DefaultRounds, refill: Boolean = false): Seq[(String, Boolean)] = {
    val spent = mutable.Set.empty[String]
    val failed = mutable.Set.empty[String]
    val log = mutable.ArrayBuffer.empty[(String, Boolean)]
    var round = 0
    var progress = true
    while (progress && round < maxRounds) {
      round += 1
      progress = false
      val fresh = batchScan().work.filter(w => refill || !w.ownFunds).filterNot(_.spends.exists(spent.contains))
      val (packable, single) = fresh.partition(_.packable)
      // Bond refreshes may spend only aged boxes (EIP-39), so they pack among themselves.
      val (aged, rest) = packable.partition(_.agedInputs)
      val packs = (aged.grouped(PackLimit) ++ rest.grouped(PackLimit)).filter(_.map(_.reward).sum > minerFee)
        .map(chunk => (s"pack ${chunk.flatMap(_.packBox).mkString(" ")}", chunk.flatMap(_.spends).toSet, chunk)).toSeq
      def attempt(command: String, spends: Set[String]): Boolean =
        !spends.exists(spent.contains) && !failed.contains(command) && {
          val ok = run(command)
          log += command -> ok
          if (ok) {
            spent ++= spends
            progress = true
          } else failed += command
          ok
        }
      // A pack that fails is retried piece by piece, for the pieces that pay their own miner fee.
      packs.foreach { case (command, spends, chunk) =>
        if (!attempt(command, spends) && chunk.size > 1) chunk.filter(w => w.reward > minerFee).foreach(w => attempt(w.command, w.spends))
      }
      // So is a group, which goes on without those that failed alone.
      single.foreach { w => w.group match {
        case None => attempt(w.command, w.spends)
        case Some(g) =>
          val left = g.copy(parts = g.parts.filterNot { case (id, _) => failed.contains(g.one(id)) })
          val ids = g.parts.map(_._1).toSet
          if (left.parts.map(_._2).sum > minerFee && !attempt(left.all, w.spends -- ids ++ left.parts.map(_._1)) && left.parts.size > 1)
            left.parts.filter(_._2 > minerFee).foreach { case (id, _) => attempt(g.one(id), w.spends -- ids + id) }
      }}
    }
    log.result()
  }
}

object StandardBatch {
  /** The most refunds, liquidations and refreshes one packed transaction takes. */
  val PackLimit = 20

  /** How many times `batch --run` scans again for work an earlier round made possible. */
  val DefaultRounds = 5
}
