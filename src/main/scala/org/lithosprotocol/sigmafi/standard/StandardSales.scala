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

/**
 * What a purchase of part of a lot comes to: the lot goes to `after` billionths for `pay` of the currency, and `ergs` and
 * `tokens` stay in it. The share vaults' and the series' sales read the same way as a loan's.
 */
case class Part(after: Long, pay: Long, ergs: Long, tokens: Seq[Token])

/**
 * Collateral on sale after a default. A liquidation moves it into the lender's bond vault, which sells it in parts at a
 * price that halves every 60 blocks (ZC_Standard_VaultSale), until 110% of the repayment is raised. The rest is the
 * borrower's. Everyone who empties such a vault goes through `collecting`.
 */
trait StandardSales extends AppBase { self: StandardApp =>

  import StandardProtocol._

  /** Every loan's collateral on sale now, by a rule this client can price. */
  def loanSales(): Seq[(StdSettlement, LoanSale)] = settlements().flatMap(v => v.sale.map(v -> _))

  /** The script a sale returns what is left to: disclosed by whatever made the vault, or else the one the bond's fill paid. */
  private[standard] def saleBorrowerTree(v: StdSettlement, s: LoanSale): ErgoTree =
    treeFor(s.borrowerHash, v.box, Seq.empty)
      .orElse(Try(nodeApi.boxById(Base16.encode(v.bondId)).flatMap(j => Try(NodeJson.box(j)).toOption).flatMap(protocol.asBond)
        .map(bondBorrowerTree)).toOption.flatten.filter(t => hashOf(t).sameElements(s.borrowerHash)))
      .getOrElse(fail(s"cannot find the script the sale of bond ${v.asset} returns the rest of its collateral to"))

  // ═══ COLLECTING ═══════════════════════════════════════════════════════════

  /**
   * The bond vault as an input of whoever burns the bond's units: a claim, a share vault's pull or a series position's. A
   * vault on sale is only collected once its price has reached the debt, under its rule in var 8, or by its last resort.
   */
  private[standard] def collecting(v: StdSettlement): InputUTXO = v.state match {
    case PlainVault => v.box
    case _ if !v.collectable(height.toLong) => fail(waiting(v))
    case SellingVault(s) if height.toLong < s.lastResort => v.box.withCtxVar(8.toByte, bytesValue(protocol.contracts.saleRule.valueBytes))
    case _ => v.box
  }

  /** Why a vault cannot be collected yet. */
  private[standard] def waiting(v: StdSettlement): String = {
    val from = v.collectableFrom.getOrElse(0L)
    v.sale.fold(s"bond ${v.asset}'s collateral is on sale by a rule this client does not know; without it the vault can be collected from height $from")(s =>
      s"bond ${v.asset}'s collateral is on sale (`buy-lot ${v.asset}`): ${raisedText(s)}. It can be collected once that is raised, " +
        s"or from height $from, when the price is down to it")
  }

  private[standard] def raisedText(s: LoanSale): String =
    s"${Units.amount(math.min(s.held, s.debt), s.market)} of the ${Units.amount(s.debt, s.market)} owed is raised"

  // ═══ BUYING ═══════════════════════════════════════════════════════════════

  /**
   * Buy from what a default left for sale: a loan's own sale, or a Dutch vault's auction. `id` is a box, or the bond's or
   * shares' token id, which stays the same while every purchase moves the box. A vault that moved is followed.
   */
  def buyLot(id: String, take: Take = TakeNeeded): Prepared = {
    val token = Try(ErgoId.create(id)).getOrElse(fail(s"$id is not a box or token id"))
    val known = nodeApi.boxById(id).flatMap(j => Try(NodeJson.box(j)).toOption)
    def settled: Option[StdSettlement] = settlementsOf(token).headOption
      .orElse(known.flatMap(b => protocol.asSettlement(b).map(_.asset).orElse(protocol.asBond(b).map(_.asset))).flatMap(settlementsOf(_).headOption))
    def shares: Option[StdShareVault] = shareVault(token).orElse(known.flatMap(protocol.asShareVault).flatMap(v => shareVault(v.shareId)))
    settled match {
      case Some(v) => v.state match {
        case SellingVault(s) => buyLoanLot(v, s, take)
        case PlainVault => fail(s"bond ${v.asset}'s vault has nothing for sale: " + (if (v.liquidated) "the sale is over, or none was needed" else "the loan was repaid"))
        case UnknownSale => fail(s"bond ${v.asset}'s collateral is on sale by a rule this client does not know")
      }
      case None => shares match {
        case Some(v) => buyVaultLot(v, take)
        case None =>
          val bond = known.flatMap(protocol.asBond).orElse(bondRecord(token)).getOrElse(fail(s"$id names nothing for sale: it is neither a live bond, a bond vault nor a share vault"))
          if (nodeApi.boxById(bond.box.id.toString).flatMap(NodeJson.spentBy).isDefined)
            fail(s"bond ${bond.asset} is settled, and its vault collected: nothing is left for sale")
          val price = if (height.toLong >= bond.maturity) None else oracleNow.map(_.price)
          protocol.liquidationOf(bond, height.toLong, price) match {
            case Left(why) => fail(s"bond ${bond.box.id}: nothing is for sale yet: $why")
            case Right(_: StartSale) => fail(s"bond ${bond.box.id}'s collateral is not on sale yet: `liquidate ${bond.box.id}` starts the sale")
            case Right(_: SettleNow) => fail(s"bond ${bond.box.id}'s collateral needs no buyer: `liquidate ${bond.box.id}` settles it")
          }
      }
    }
  }

  /** --percent, --pay or --all of a sale, in the currency of whatever is for sale. None of them ends a loan's sale, or takes all of another. */
  private[standard] def takeOf(a: Args): Take = (a.opt("percent"), a.opt("pay"), a.flag("all")) match {
    case (None, None, false) => TakeNeeded
    case (None, None, true) => TakeAll
    case (Some(p), None, false) => TakePart(ExchangeCommands.nonNegativeBps(p, "percent"))
    case (None, Some(n), false) => TakeFor(Units.parse(n, saleMarket(a.positional.headOption.getOrElse(fail("name what to buy"))), "--pay"))
    case _ => fail("give one of --percent, --pay and --all")
  }

  /** The currency a box or token id sells for. */
  private def saleMarket(id: String): Market = {
    val token = Try(ErgoId.create(id)).getOrElse(fail(s"$id is not a box or token id"))
    val box = nodeApi.boxById(id).flatMap(j => Try(NodeJson.box(j)).toOption)
    settlementsOf(token).headOption.flatMap(_.sale).map(_.market)
      .orElse(box.flatMap(protocol.asBond).map(_.market)).orElse(box.flatMap(protocol.asSettlement).flatMap(_.sale).map(_.market))
      .orElse(box.flatMap(series.asSlot).map(_.market))
      .orElse(box.flatMap(protocol.asShareVault).orElse(shareVault(token)).flatMap(v => Market.of(v.currencyToken)))
      .getOrElse(fail(s"$id names nothing for sale"))
  }

  /** How many billionths to take of the `left` there are, when all of the original lot costs `whole` now. */
  private[standard] def share(take: Take, left: Long, whole: BigInt, needed: => Long): Long = take match {
    case TakeNeeded => needed
    case TakeAll => left
    case TakePart(bps) =>
      if (bps < 1L || bps > 10000L) fail("buy 0.01% to 100% of what is left")
      (BigInt(left) * bps / 10000).toLong
    case TakeFor(amount) =>
      if (amount < 1L) fail("pay at least one raw unit")
      taken(amount, whole, left)
  }

  /** Refuses a part under the least the contracts sell, 0.01% of the original lot, unless it is all that is left. */
  private[standard] def smallest(sold: Long, left: Long, whole: BigInt, m: Market): Unit =
    if (sold < SalePricing.SmallestPart && sold < left)
      fail(s"one purchase takes at least 0.01% of the lot, for ${Units.amount(SalePricing.cost(whole, 0L, math.min(left, SalePricing.SmallestPart)).toLong, m)} now")

  /**
   * Buy part of a loan's collateral from the lender's vault at its price now. The purchase that brings the vault to the debt
   * ends the sale: the vault keeps the debt, and the borrower gets all that was not sold and any currency above it. The price
   * only falls, so a purchase built now stays valid while the vault does not move, for up to 15 blocks.
   */
  private def buyLoanLot(v: StdSettlement, s: LoanSale, take: Take): Prepared = {
    unspent(v.box.id.toString)
    val m = s.market
    val now = height.toLong
    val whole = s.price(now) - s.own
    val need = math.max(0L, s.missing)
    val sold = share(take, s.left, whole, s.bought(now, need))
    val after = s.left - sold
    val cost = s.cost(now, after)
    if (!cost.isValidLong) fail("the price is outside the supported amount range")
    // Rounding can leave the exact price a unit short of the debt. Whoever means to end the sale pays that unit.
    val ending = take match { case TakeNeeded | TakeAll => true; case TakeFor(a) => a >= need; case _ => false }
    val pay = if (ending) math.max(cost.toLong, need) else cost.toLong
    val raised = addAmount(s.held, pay)
    val ends = raised >= s.debt
    if (!ends) smallest(sold, s.left, whole, m)
    val (keptErg, kept) = s.stays(after)
    val script = Contract(v.box.input.getErgoTree)
    val regs = v.box.registers.take(5)
    val rule = bytesValue(protocol.contracts.saleRule.valueBytes)
    def input(back: Boolean): InputUTXO = {
      val base = v.box.withCtxVar(0.toByte, intValue(0))
      (if (back) base.withCtxVar(2.toByte, intValue(1)) else base).withCtxVar(3.toByte, ErgoValue.of(after)).withCtxVar(8.toByte, rule)
    }
    val (outputs, result) = if (!ends) {
      // The tokens keep their order, the currency its place among them.
      val amounts = kept.map(t => t.id -> t.amount).toMap ++ m.token.map(_ -> raised)
      val there = v.box.tokens.drop(1).map(t => Token(t.id, amounts(t.id)))
      val cash = m.token.filter(id => raised > 0L && !there.exists(_.id == id)).map(Token(_, raised)).toSeq
      val next = UTXO(script, if (s.erg) raised else MinBox + keptErg, v.box.tokens.head +: (there ++ cash),
        regs.updated(3, longsValue(s.repayment, s.start, s.began, after, s.own)), Some(height))
      (Seq(if (s.erg) next else next.setValue(math.max(next.value, minBoxValue(next)))),
        s"the sale goes on with ${percentOf(after)} of the original lot: ${Units.amount(raised, m)} of ${Units.amount(s.debt, m)} is raised")
    } else {
      val over = raised - s.debt
      val backErg = if (s.erg) over else keptErg
      val backTokens = kept ++ m.token.filter(_ => over > 0L).map(Token(_, over)).toSeq
      val due = backTokens.nonEmpty || backErg >= MinBox
      // ERG under a box minimum and nothing else needs no output for the borrower: the vault keeps it.
      val base = UTXO(script, (if (s.erg) s.debt else MinBox) + (if (due) 0L else backErg),
        v.box.tokens.head +: m.token.map(Token(_, s.debt)).toSeq, regs.take(2), Some(height))
      val vault = base.setValue(math.max(base.value, minBoxValue(base)))
      val back = if (!due) Nil else {
        val out = UTXO(Contract(saleBorrowerTree(v, s)), math.max(backErg, MinBox), backTokens, Seq(bytesValue(v.box.id.getBytes)))
        Seq(out.setValue(math.max(out.value, minBoxValue(out))))
      }
      (vault +: back, s"the sale is over: the lender's vault keeps ${Units.amount(s.debt, m)}" + back.headOption.fold("")(o =>
        s", and the borrower gets ${Fmt.contents(o.value, o.tokens)}" + (if (isOwnHash(s.borrowerHash)) ", which is you" else "")))
    }
    saleBorrowerTree(v, s) // Disclosed again while the sale goes on, so the next buyer finds it.
    prepare(s"Buy from the sale of bond ${v.asset}", plan(Seq(input(outputs.size > 1)), outputs),
      Seq(saleText(s)) ++ boughtNotes(s.lotErg - keptErg, s.lot, kept, pay, m, after) :+ result)
  }

  /** What a purchase takes and pays, and what it had to leave because it cannot be divided. */
  private[standard] def boughtNotes(ergs: Long, lot: Seq[Token], kept: Seq[Token], pay: Long, m: Market, after: Long): Seq[String] = {
    val stays = kept.map(t => t.id -> t.amount).toMap
    val got = lot.flatMap(t => Some(t.amount - stays.getOrElse(t.id, 0L)).filter(_ > 0L).map(Token(t.id, _)))
    val left = if (after == 0L) Nil else lot.map(_.id).filterNot(got.map(_.id).contains)
    Seq(s"pay ${Units.amount(pay, m)} for ${Fmt.contents(ergs, got)}") ++
      (if (left.isEmpty) Nil else Seq(s"NOTE: not divided by a purchase this small, so you get none of it: ${left.mkString(", ")}. An NFT comes only with everything left (`--all`)"))
  }

  /** Billionths of a lot as a percentage, to two decimals. */
  private[standard] def percentOf(billionths: Long): String = Units.percent(billionths / 100000L)

  /** A loan's sale in a line: its price, what is raised, and until when it falls. */
  def saleText(s: LoanSale): String = {
    val now = height.toLong
    val m = s.market
    val all = s.cost(now, 0L)
    s"on sale: all that is left costs ${if (all.isValidLong) Units.amount(all.toLong, m) else all.toString} now, ${Units.amount(math.max(0L, s.missing), m)} ends the sale; " +
      raisedText(s) + (if (now >= s.collectableFrom) s"; the price is down to that since height ${s.collectableFrom}"
        else s"; the price halves every ${SalePricing.Halving} blocks and is down to that at height ${s.collectableFrom}")
  }
}
