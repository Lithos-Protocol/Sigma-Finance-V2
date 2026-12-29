package org.lithosprotocol.sigmafi
package standard

import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.app._
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token}

import scala.util.{Success, Try}

/**
 * One DEX pool as a swap sees it. `x` is None when that side is ERG. A swap keeps `keep` / `per` of what is paid in, after
 * `sideX` or `sideY` of it, over the same `per`, has left for the pool's fee vault. `first`: its contract makes it the first
 * input and output of a transaction, so no transaction holds two such pools.
 */
case class DexPool(id: String, x: Option[ErgoId], y: ErgoId, heldX: Long, heldY: Long, keep: Long, per: Long, first: Boolean,
                   sideX: Long = 0L, sideY: Long = 0L) {
  import DexPools._

  def pair: Set[Asset] = Set(x, Some(y))
  def depth: BigInt = BigInt(heldX) * heldY

  /** What reaches the curve: a token/token pool rounds its side fee up, an ERG pool rounds it down. */
  private def reaching(paidX: Boolean, amount: BigInt): BigInt = {
    val fee = amount * (if (paidX) sideX else sideY)
    amount - (if (x.isDefined) ceil(fee, per) else fee / per)
  }

  /** Whether the pool can give up `amount` of a side: never all of it, and an ERG pool keeps its box minimum. */
  private def parts(fromX: Boolean, amount: BigInt): Boolean =
    amount > 0 && amount < (if (!fromX) BigInt(heldY) else if (x.isEmpty) BigInt(heldX) - MinPoolErg else BigInt(heldX))

  /** The most `amount` of `sold` buys of the other side, rounded as the pool's contract rounds. */
  def out(sold: Asset, amount: BigInt): Option[BigInt] = {
    val paidX = sold == x
    val (in, other) = if (paidX) (heldX, heldY) else (heldY, heldX)
    val fed = reaching(paidX, amount) * keep
    if (fed <= 0) None else Some(fed * other / (BigInt(in) * per + fed)).filter(parts(!paidX, _))
  }

  /** The least of `sold` that buys `amount` of the other side. */
  def cost(sold: Asset, amount: BigInt): Option[BigInt] = {
    val paidX = sold == x
    val (in, other) = if (paidX) (heldX, heldY) else (heldY, heldX)
    if (!parts(!paidX, amount)) None
    else {
      val traded = ceil(amount * in * per, BigInt(keep) * (BigInt(other) - amount))
      // No smaller input leaves `traded` after the side fee, and rounding needs a step or two more at most
      val from = (traded - 1) * per / (per - (if (paidX) sideX else sideY)) + 1
      Iterator.iterate(from)(_ + 1).find(reaching(paidX, _) >= traded)
    }
  }
}

/** The pools batchers sell collateral through: ErgoDEX, MewFinance and LithosDex V1. */
object DexPools {
  /** None is ERG. */
  type Asset = Option[ErgoId]

  /** What an ERG pool has to keep. */
  val MinPoolErg: Long = 10000000L

  private[standard] def ceil(num: BigInt, den: BigInt): BigInt = (num + den - 1) / den

  // One tree each, with no constants of a pool's own. Tokens are [NFT, LP, Y] beside ERG, else [NFT, LP, X, Y]; R4 is the
  // Int fee kept, over 1,000 on ErgoDEX and 10,000 on MewFinance.

  val ErgoDexErg: String =
    "1999030f0400040204020404040405feffffffffffffffff0105feffffffffffffffff01050004d00f040004000406050005" +
    "000580dac409d819d601b2a5730000d602e4c6a70404d603db63087201d604db6308a7d605b27203730100d606b272047302" +
    "00d607b27203730300d608b27204730400d6099973058c720602d60a999973068c7205027209d60bc17201d60cc1a7d60d99" +
    "720b720cd60e91720d7307d60f8c720802d6107e720f06d6117e720d06d612998c720702720fd6137e720c06d6147308d615" +
    "7e721206d6167e720a06d6177e720906d6189c72117217d6199c72157217d1ededededededed93c27201c2a793e4c6720104" +
    "04720293b27203730900b27204730a00938c7205018c720601938c7207018c72080193b17203730b9593720a730c95720e92" +
    "9c9c721072117e7202069c7ef07212069a9c72137e7214067e9c720d7e72020506929c9c721372157e7202069c7ef0720d06" +
    "9a9c72107e7214067e9c72127e7202050695ed720e917212730d907216a19d721872139d72197210ed9272189c7216721392" +
    "72199c7216721091720b730e"

  val ErgoDexToken: String =
    "19a9030f040004020402040404040406040605feffffffffffffffff0105feffffffffffffffff01050004d00f0400040005" +
    "000500d81ad601b2a5730000d602e4c6a70404d603db63087201d604db6308a7d605b27203730100d606b27204730200d607" +
    "b27203730300d608b27204730400d609b27203730500d60ab27204730600d60b9973078c720602d60c999973088c72050272" +
    "0bd60d8c720802d60e998c720702720dd60f91720e7309d6108c720a02d6117e721006d6127e720e06d613998c7209027210" +
    "d6147e720d06d615730ad6167e721306d6177e720c06d6187e720b06d6199c72127218d61a9c72167218d1edededededed93" +
    "c27201c2a793e4c672010404720292c17201c1a793b27203730b00b27204730c00938c7205018c720601ed938c7207018c72" +
    "0801938c7209018c720a019593720c730d95720f929c9c721172127e7202069c7ef07213069a9c72147e7215067e9c720e7e" +
    "72020506929c9c721472167e7202069c7ef0720e069a9c72117e7215067e9c72137e7202050695ed720f917213730e907217" +
    "a19d721972149d721a7211ed9272199c7217721492721a9c72177211"

  val MewErg: String =
    "19e103150400040204020404040405feffffffffffffffff0105feffffffffffffffff0106022710040004060500040004a0" +
    "9c010500050005000580dac40904a00b040004000402d819d601b2a5e4e3000400d602e4c6a70404d603db63087201d604db" +
    "6308a7d605b27204730000d606b27203730100d607b27204730200d608b27203730300d609b27204730400d60a9973058c72" +
    "0702d60b999973068c720602720ad60cc17201d60dc1a7d60e99720c720dd60f8c720902d6107e720f06d6117e720e06d612" +
    "998c720802720fd6137e721206d6147e720d06d6157307d6167e720b06d6177e720a06d6189c72117217d6199c72137217d1" +
    "ededededededededed93c27201c2a793e4c672010404720293b272037308007205938c7206018c720701938c7208018c7209" +
    "0193b1720373099593720b730aeded917202730b907202730cd801d61a7e7202069591720e730d929c9c72107211721a9cf0" +
    "72139a9c721472159c7211721a929c9c72147213721a9cf072119a9c721072159c7213721a95ed91720e730e917212730f90" +
    "7216a19d721872149d72197210ed9272189c721672149272199c7216721091720c7310928cc772010199a3731193b1b5a4d9" +
    "011a63d801d61cdb6308721aed91b1721c7312938cb2721c731300018c7205017314"

  val MewToken: String =
    "19fa0316040004020402040404040406040605feffffffffffffffff0105feffffffffffffffff0106022710040004080500" +
    "040004a09c0105000500050004a00b040004000402d81ad601b2a5e4e3000400d602e4c6a70404d603db63087201d604db63" +
    "08a7d605b27204730000d606b27203730100d607b27204730200d608b27203730300d609b27204730400d60ab27203730500" +
    "d60bb27204730600d60c9973078c720702d60d999973088c720602720cd60e8c720902d60f998c720802720ed6108c720b02" +
    "d6117e721006d6127e720f06d613998c720a027210d6147e721306d6157e720e06d6167309d6177e720d06d6187e720c06d6" +
    "199c72127218d61a9c72147218d1edededededededededed93c27201c2a793e4c672010404720293b27203730a007205938c" +
    "7206018c720701938c7208018c720901938c720a018c720b0193b17203730b9593720d730ceded917202730d907202730ed8" +
    "01d61b7e7202069591720f730f929c9c72117212721b9cf072149a9c721572169c7212721b929c9c72157214721b9cf07212" +
    "9a9c721172169c7214721b95ed91720f73109172137311907217a19d721972159d721a7211ed9272199c7217721592721a9c" +
    "7217721192c17201c1a7928cc772010199a3731293b1b5a4d9011b63d801d61ddb6308721bed91b1721d7313938cb2721d73" +
    "1400018c7205017315"

  /** The LithosDex V1 pools as of 29 December 2026: the NFT that proves each, and its X and Y. */
  val LithosDex: Seq[(ErgoId, Asset, ErgoId)] = {
    def id(m: Market): ErgoId = m.token.get
    Seq(
      ("c0b21ac51481a5d242809d9b1e189a8baf3803fe347ca01833c1aeb380e6eb29", None, id(Market.Lit)),
      ("bb86965ea46ba01a4d687b82836ce51458c683e348807872e6a1b7ef92cc42dc", Some(id(Market.Lit)), id(Market.Hns)),
      ("9d7bfb3d39c8c5e323543552698539cc3ab1f9408e444186f1e2fa4ff30b3ab0", Some(id(Market.Meow)), id(Market.Lit)),
      ("5495181954aa2c6766ea8e8ed7aeba6283469163660d962570fbf62d660d8fd0", Some(id(Market.Lit)), id(Market.Rsn))
    ).map { case (nft, x, y) => (ErgoId.create(nft), x, y) }
  }

  private def longs(b: InputUTXO, register: Int): Option[Seq[Long]] =
    Try(b.parseCollReg[Long](register - 4).toSeq).toOption

  /** The pool in a box at one of the four trees above, when its tokens and its fee are as that contract has them. */
  def shared(b: InputUTXO): Option[DexPool] = {
    val tree = b.contract.ergoTreeHex
    val (erg, mew) = (tree == ErgoDexErg || tree == MewErg, tree == MewErg || tree == MewToken)
    val per = if (mew) 10000L else 1000L
    if (!erg && tree != ErgoDexToken && tree != MewToken || !distinct(b.tokens, if (erg) 3 else 4)) None
    else for {
      keep <- Try(b.registers.head.getValue).toOption.collect { case i: java.lang.Integer => i.toLong }
      if keep > 0L && keep <= per
      x = if (erg) None else Some(b.tokens(2))
      if !erg || b.value > MinPoolErg
    } yield DexPool(b.id.toString, x.map(_.id), b.tokens.last.id, x.fold(b.value)(_.amount), b.tokens.last.amount, keep, per, first = !mew)
  }

  /**
   * The LithosDex pool `nft` proves. Tokens are [NFT, Y, provision token] beside ERG, else [NFT, X, Y, provision token].
   * R5 is (curve kept, X side fee, Y side fee) over 10,000, and R6 the pending fees, which are not in the reserves.
   */
  def lithosDex(b: InputUTXO, nft: ErgoId, x: Asset, y: ErgoId): Option[DexPool] = {
    val pair = x.toSeq :+ y
    if (!distinct(b.tokens, pair.size + 2) || b.tokens.take(pair.size + 1).map(_.id) != nft +: pair) None
    else (longs(b, 5), longs(b, 6)) match {
      case (Some(Seq(keep, sideX, sideY)), Some(Seq(pendingX, pendingY)))
        if keep > 0L && keep <= 10000L && Seq(sideX, sideY).forall(f => f >= 0L && f < 10000L) && pendingX >= 0L && pendingY >= 0L =>
        val pool = DexPool(b.id.toString, x, y, x.fold(b.value)(_ => b.tokens(1).amount) - pendingX, b.tokens(pair.size).amount - pendingY,
          keep, 10000L, first = true, sideX, sideY)
        if (pool.heldX > 0L && pool.heldY > 0L) Some(pool) else None
      case _ => None
    }
  }

  /** `size` different tokens, the first a single unit. */
  private def distinct(tokens: Seq[Token], size: Int): Boolean =
    tokens.size == size && tokens.head.amount == 1L && tokens.forall(_.amount > 0L) && tokens.map(_.id).distinct.size == size
}

/**
 * Whether batchers could buy a loan's collateral if it defaulted: whether one transaction could sell it to `pools` and pay the
 * lowest price its maturity auction reaches. Every client answers this by the same rule (docs/ZC_STANDARD_OFFCHAIN.md, "Collateral
 * that may not sell").
 */
class AuctionCheck(pools: Seq[DexPool]) {
  import AuctionCheck._
  import DexPools._

  /** The deepest pools of each pair, those that must stand first apart from the others. */
  private val byPair: Map[Set[Asset], Seq[DexPool]] = pools.groupBy(_.pair).map { case (pair, all) =>
    pair -> all.groupBy(_.first).values.flatMap(_.sortBy(-_.depth).take(PoolsPerPair)).toSeq
  }
  private val partners: Map[Asset, Set[Asset]] = byPair.keys.toSeq.flatMap(p => p.map(a => a -> (p - a)))
    .groupBy(_._1).map { case (a, all) => a -> all.flatMap(_._2).toSet }

  private def between(a: Asset, b: Asset): Seq[DexPool] = byPair.getOrElse(Set(a, b), Seq.empty)
  private def fits(route: Seq[DexPool]): Boolean = route.count(_.first) <= 1 && route.map(_.id).distinct.size == route.size

  /** One or two swaps from `from` to `to`, each with the asset paid into it. */
  private def paths(from: Asset, to: Asset): Seq[Seq[(Asset, DexPool)]] =
    between(from, to).map(p => Seq(from -> p)) ++ (for {
      mid <- (partners.getOrElse(from, Set.empty) & partners.getOrElse(to, Set.empty)).toSeq
      a <- between(from, mid)
      b <- between(mid, to)
      if fits(Seq(a, b))
    } yield Seq(from -> a, mid -> b))

  def sells(m: Market, repayment: Long, collateralErg: Long, collateral: Seq[Token], feeReserve: Long): Boolean = {
    val debt = StandardProtocol.debtOf(repayment)
    val onHand = BigInt(collateralErg) + feeReserve - (if (m.token.isEmpty) 0L else OutputErg)
    // Each token sold whole for ERG: the pools it takes, and what they pay
    val sales = for {
      t <- collateral
      path <- paths(Some(t.id), None)
      got <- path.foldLeft(Option(BigInt(t.amount))) { case (amount, (paid, pool)) => amount.flatMap(pool.out(paid, _)) }
    } yield path.map(_._2) -> got
    m.token match {
      case None => sales.exists { case (_, got) => onHand + got - debt >= Margin }
      case owed =>
        lazy val buys = for {
          path <- paths(None, owed)
          cost <- path.foldRight(Option(debt)) { case ((paid, pool), amount) => amount.flatMap(pool.cost(paid, _)) }
        } yield path.map(_._2) -> cost
        def direct = onHand >= Margin && collateral.exists(t => !owed.contains(t.id) &&
          between(Some(t.id), owed).exists(_.cost(Some(t.id), debt).exists(_ <= t.amount)))
        def throughErg = ((Seq.empty[DexPool] -> BigInt(0)) +: sales).exists { case (sold, got) =>
          buys.exists { case (bought, cost) => onHand + got - cost >= Margin && fits(sold ++ bought) }
        }
        direct || throughErg
    }
  }
}

object AuctionCheck {
  val MayNotSell: String = "This collateral may not sell at auction"
  val Unchecked: String = "Could not check whether this collateral would sell at auction"

  /** The fee reserve an order is taken to be filled with. */
  val PostingReserve: Long = 50000000L

  /** The ERG a token loan's own outputs take, and what a batcher has to be left with. */
  val OutputErg: Long = 2000000L
  val Margin: Long = 11000000L

  private val PoolsPerPair = 3
}

/** The warning a borrower gets before posting an order, and a lender before funding a loan or buying a claim on one. */
trait StandardAuctionCheck extends AppBase { self: StandardApp =>

  /**
   * Reads the pools, confirmed ones only, and says when the collateral would probably find no buyer, or when that could not be
   * checked. It never fails. Nothing is read or said when the loan would not need a buyer.
   */
  private[standard] def auctionNotes(m: Market, repayment: Long, collateralErg: Long, collateral: Seq[Token], feeReserve: Long): Seq[String] =
    if (!StandardProtocol.needsBuyer(m, repayment, collateralErg, collateral)) Seq.empty
    else Try {
      val pools = dexPools()
      // A node without the index answers that nothing is there
      if (pools.isEmpty) fail("the node lists no pools")
      new AuctionCheck(pools).sells(m, repayment, collateralErg, collateral, feeReserve)
    } match {
      case Success(true) => Seq.empty
      case Success(false) => Seq(s"WARNING: ${AuctionCheck.MayNotSell}")
      case _ => Seq(s"WARNING: ${AuctionCheck.Unchecked}")
    }

  private[standard] def auctionNotes(b: StdBond): Seq[String] =
    auctionNotes(b.market, b.repayment, b.collateralErg, b.collateral, b.feeReserve)

  /**
   * Every pool the check knows. The four shared trees hold a few hundred boxes, where a common token's own boxes run to
   * thousands. LithosDex V2 pools and the SigmaUSD bank are left out.
   */
  private def dexPools(): Seq[DexPool] = {
    import DexPools._
    val confirmed = nodeApi.withMempool(false)
    Seq(ErgoDexErg, ErgoDexToken, MewErg, MewToken).flatMap(tree => decoded(confirmed.unspentByErgoTree(tree))).flatMap(shared) ++
      LithosDex.flatMap { case (nft, x, y) => decoded(confirmed.unspentByTokenId(nft.toString)).flatMap(lithosDex(_, nft, x, y)) }
  }
}
