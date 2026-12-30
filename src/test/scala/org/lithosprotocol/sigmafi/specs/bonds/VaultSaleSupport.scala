package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.SalePricing

/** Bond vaults that sell by ZC_Standard_VaultSale, and the purchases that take parts of them. */
trait VaultSaleSupport extends ZcStandardSpecBase {
  import BondSpecBase._

  protected val Whole: Long = SalePricing.Whole

  protected def saleRule(ctx: BlockchainContext): Contract = ZcStandardSpecBase.compiled(ctx).saleRule

  /** Registers R6 to R8 of a vault that starts to sell. */
  protected def saleRegs(ctx: BlockchainContext, repayment: Long, start: Long, began: Long, own: Long, currency: Array[Byte],
                         left: Long = Whole, borrower: Contract = null): Seq[ErgoValue[_]] =
    Seq(bytesValue(saleRule(ctx).hashedValueBytes), longsValue(repayment, start, began, left, own),
      bytesValue(hashOf(if (borrower == null) borrowerTree(ctx) else borrower) ++ currency))

  // ─── what a liquidation does ──────────────────────────────────────────────

  /** What the standard rules allow at one height, worked out here from their documents and not by the client. */
  protected sealed trait Settled
  /** The collateral holds the debt in the loan's currency: the vault's ERG and tokens, and the borrower's part, if one is due. */
  protected case class Split(ergs: Long, proceeds: Seq[Token], back: Option[(Long, Seq[Token])]) extends Settled
  /** Nothing to sell: all of it goes to a plain vault. */
  protected case object Everything extends Settled
  /** All of it goes to a vault that sells it from this price, in basis points of the repayment. */
  protected case class Sells(start: Long) extends Settled

  /** `start` is the price a sale would start at, which only the rule and the time decide. */
  protected def settledBy(f: Flow, bond: InputUTXO, start: Long): Settled = {
    val nano = bond.value - f.fee
    val collateral = bond.tokens.drop(1)
    val id = f.principalToken
    val (own, others) = collateral.partition(t => id.contains(t.id))
    val held = if (id.isEmpty) BigInt(nano) else own.map(t => BigInt(t.amount)).sum
    val debt = SalePricing.debt(f.data.head)
    if (held >= debt) {
      val rest = others ++ (if (held > debt && id.isDefined) Seq(Token(id.get, (held - debt).toLong)) else Nil)
      val ergs = if (id.isEmpty) debt.toLong else minBox
      val proceeds = id.map(Token(_, debt.toLong)).toSeq
      if (rest.isEmpty && nano - ergs < minBox) Split(nano, proceeds, None) else Split(ergs, proceeds, Some((nano - ergs) -> rest))
    } else if (others.isEmpty && (id.isEmpty || nano <= minBox)) Everything
    else Sells(start)
  }

  /** The vault a liquidation makes to sell all of `bond`'s collateral from `start`, stamped and started at `began`. */
  protected def sellingBox(f: Flow, bond: InputUTXO, start: Long, began: Int): UTXO = {
    val nano = bond.value - f.fee
    val own = f.principalToken.fold(nano)(id => bond.tokens.drop(1).filter(_.id == id).map(_.amount).sum)
    val box = proceedsBox(f, bond)
    box.setRegs(box.registers ++ saleRegs(f.ctx, f.data.head, start, began.toLong, own, f.principalToken.fold(Array.emptyByteArray)(_.getBytes)): _*)
      .setCreationHeight(began)
  }

  /** A vault a liquidation made, as the sale's own helper sees it, so that parts of it can be bought. */
  protected def onSale(f: Flow, vault: InputUTXO, start: Long, began: Int, bondId: ErgoId): OnSaleVault = {
    val id = f.principalToken
    val own = vault.tokens.drop(1).filter(t => id.contains(t.id)).map(_.amount).sum
    OnSaleVault(f.ctx, id, f.data.head, start, nano = if (id.isEmpty) vault.value else vault.value - minBox,
      tokens = vault.tokens.drop(1).filterNot(t => id.contains(t.id)), own = own, began = began, asset = f.asset, bondId = bondId, real = vault)
  }

  protected implicit class FlowCurrency(f: Flow) {
    /** The loan's token, as the bond's R7 names it. */
    def principalToken: Option[ErgoId] = if (f.kind == ErgBond) None else Some(f.principal.tokens.head.id)
  }

  /**
   * A vault on sale, made by hand so that a spec can give it any lot, price and height. `raised` is what earlier purchases
   * added. `nano` is the lot's ERG: the own currency of an ERG loan, else the collateral ERG over the box's own 0.001.
   */
  protected case class OnSaleVault(ctx: BlockchainContext, currency: Option[ErgoId], repayment: Long, start: Long = 30000L,
                                   nano: Long = 0L, tokens: Seq[Token] = Nil, own: Long = 0L, raised: Long = 0L, left: Long = Whole,
                                   began: Int = 200000, asset: ErgoId = otherBondAsset, bondId: ErgoId = ErgoId.create("09" * 32),
                                   stamp: Int = -1, index: Int = 0, real: InputUTXO = null, borrower: Contract = null) {
    private val debtor: Contract = if (borrower == null) borrowerTree(ctx) else borrower
    val erg: Boolean = currency.isEmpty
    /** What the lot held of the loan's currency when the sale began. */
    val c: Long = if (erg) nano else own
    val held: Long = c + raised
    val debt: Long = SalePricing.debt(repayment).toLong
    val value: Long = if (erg) nano + raised else minBox + nano
    private def bytes = currency.fold(Array.emptyByteArray)(_.getBytes)
    private def cash(n: Long): Seq[Token] = currency.filter(_ => n > 0).map(Token(_, n)).toSeq
    def regs(left: Long = left): Seq[ErgoValue[_]] = Seq(bytesValue(bondId.getBytes), ErgoValue.of(1.toByte)) ++
      saleRegs(ctx, repayment, start, began, c, bytes, left, debtor)
    val box: UTXO = UTXO(ZcStandardSpecBase.scripts(ctx).vault, value, Token(asset, 2L) +: (tokens ++ cash(held).filter(_ => !erg)),
      regs(), Some(if (stamp < 0) began else stamp))
    val in: InputUTXO = if (real != null) real else inputAt(box, ctx, index)

    def price(at: Int): BigInt = SalePricing.price(repayment, start, at - began)
    def cost(at: Int, after: Long): Long = SalePricing.cost(price(at), c, left - after).toLong
    def kept(after: Long): Seq[Token] = tokens.map(t => Token(t.id, SalePricing.stays(t.amount, left, after)))
    def keptErg(after: Long): Long = if (erg) 0L else SalePricing.stays(nano, left, after)

    /** The vault still on sale, having got `paid`, by default the least the price asks. */
    def next(at: Int, after: Long, paid: Long = -1L): UTXO = {
      val n = held + (if (paid < 0) cost(at, after) else paid)
      UTXO(box.contract, if (erg) n else minBox + keptErg(after), Token(asset, 2L) +: (kept(after) ++ (if (erg) Nil else cash(n))),
        regs(after), Some(at))
    }
    /** The plain vault a sale ends with, holding `n`, by default the debt. */
    def sold(at: Int, n: Long = -1L): UTXO = {
      val got = if (n < 0) debt else n
      UTXO(box.contract, if (erg) got else minBox, Token(asset, 2L) +: (if (erg) Nil else cash(got)), regs().take(2), Some(at))
    }
    /** What the borrower gets when a purchase leaving `after` ends the sale, their box's own minimum included. */
    def back(at: Int, after: Long, over: Long = -1L): UTXO = {
      val more = if (over < 0) math.max(0L, held + cost(at, after) - debt) else over
      UTXO(debtor, math.max(minBox, if (erg) more else keptErg(after)),
        (if (after == 0) Nil else kept(after)) ++ (if (erg) Nil else cash(more)), Seq(bytesValue(in.id.getBytes)))
    }
    def buying(after: Long, back: Boolean = false, next: Int = 0, in: InputUTXO = in): InputUTXO = {
      val base = in.withCtxVar(0.toByte, ErgoValue.of(next))
      (if (back) base.withCtxVar(2.toByte, ErgoValue.of(next + 1)) else base)
        .withCtxVar(3.toByte, ErgoValue.of(after)).withCtxVar(8.toByte, liqVar(saleRule(ctx)))
    }
    def wallet(by: ErgoProver = executor(ctx), more: Seq[Token] = Nil): InputUTXO =
      funding(ctx, by, 7, 1000 * slack, currency.map(Token(_, Long.MaxValue / 4)).toSeq ++ more)
    def tx(at: Int, after: Long, next: UTXO, back: Option[UTXO] = None, by: ErgoProver = executor(ctx),
           more: Seq[Token] = Nil): UnsignedTransaction =
      buildAt(ctx, at, Seq(buying(after, back.isDefined), wallet(by, more)), next +: back.toSeq, by.getAddress)
    def ok(at: Int, after: Long, next: UTXO, back: Option[UTXO] = None): SignedTransaction = accepts(executor(ctx), tx(at, after, next, back))
    def no(at: Int, after: Long, next: UTXO, back: Option[UTXO] = None): Unit = rejectsAtSigning(executor(ctx), tx(at, after, next, back))

    /** The holder burns `burn` units and takes the vault, with the rule in var 8 or without it. */
    def collect(at: Int, ruled: Boolean = true, burn: Long = 3L, unit: Boolean = true, in: InputUTXO = in): UnsignedTransaction = {
      val holder = lender(ctx)
      val more = if (unit) Seq(Token(asset, 1L)) else Nil
      buildAt(ctx, at, Seq(if (ruled) in.withCtxVar(8.toByte, liqVar(saleRule(ctx))) else in, funding(ctx, holder, 8, slack, more)),
        Seq(UTXO(lenderTree(ctx), in.value, in.tokens.drop(1))), holder.getAddress,
        burn = if (burn > 0) Seq(Token(asset, burn)) else Nil)
    }
    /** The same sale after a purchase, as the next buyer finds it. */
    def then(tx: SignedTransaction, after: Long, i: Int = 0): OnSaleVault = {
      val b = InputUTXO(tx.getOutputsToSpend.get(i))
      val now = if (erg) b.value else b.tokens.filter(t => currency.contains(t.id)).map(_.amount).sum
      copy(nano = if (erg) nano else b.value - minBox, tokens = b.tokens.drop(1).filterNot(t => currency.contains(t.id)),
        raised = now - c, left = after, real = b)
    }
  }
}
