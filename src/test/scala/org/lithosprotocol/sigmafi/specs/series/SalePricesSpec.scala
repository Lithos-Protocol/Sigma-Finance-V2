package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}
import org.lithosprotocol.sigmafi.standard.SalePrices
import org.lithosprotocol.sigmafi.standard.SalePrices.Row

/**
 * The shared table of sale prices (`SalePrices`), signed against the contract each row is about: a purchase at its cost, and
 * one raw unit less refused. The loan's currency is SigUSD and the lot an NFT and a token, so that nothing but the price decides.
 */
class SalePricesSpec extends SeriesSuite {
  import BondSpecBase._
  import ZcStandardSpecBase.{SigUSD, exchange}

  private val began = 200000
  private val shareId: ErgoId = ErgoId.create("5a" * 32)
  private val lot = Seq(Token(collateralToken, 1000000000L))

  private def wallet(ctx: BlockchainContext): InputUTXO = funding(ctx, executor(ctx), 7, slack, Seq(Token(SigUSD, Long.MaxValue / 4)))
  private def buy(ctx: BlockchainContext, at: Int, in: InputUTXO, next: UTXO, back: Option[UTXO] = None): UnsignedTransaction =
    buildAt(ctx, at, Seq(in, wallet(ctx)), next +: back.toSeq, executor(ctx).getAddress)
  private def usd(n: Long): Seq[Token] = if (n > 0L) Seq(Token(SigUSD, n)) else Nil

  /** The purchase of `row` for `paid`. */
  private def purchase(ctx: BlockchainContext, w: World, row: Row, paid: Long): UnsignedTransaction = {
    val at = began + row.blocks.toInt
    val stay = if (row.after == 0L) Nil else Seq(Token(collateralToken, 1000000000L))
    row.kind match {
      case "loan" =>
        val v = OnSaleVault(ctx, Some(SigUSD), row.repayment, row.start, tokens = lot, own = row.held, left = row.before, began = began)
        val held = v.held + paid
        // Bought to the end or to the debt, the sale is over, and the rest of the lot and of the money is the borrower's.
        if (held >= v.debt || row.after == 0L) {
          val more = math.max(0L, v.held + row.cost.toLong - v.debt)
          // One unit short of the price is one unit less for the borrower, or for the lender when nothing is over.
          val less = v.held + row.cost.toLong - held
          val (toVault, toBorrower) = if (more >= less) (v.debt, more - less) else (v.debt - less, 0L)
          val back = UTXO(borrowerTree(ctx), minBox, stay ++ usd(toBorrower), Seq(bytesValue(v.in.id.getBytes)))
          v.tx(at, row.after, v.sold(at, toVault), Some(back))
        } else v.tx(at, row.after, v.next(at, row.after, paid).setTokens(Token(v.asset, 2L) +: (stay ++ usd(held)): _*))
      case "shares" =>
        val n = 1000L
        def vault(left: Long, held: Long, tokens: Seq[Token]): UTXO = UTXO(exchange(ctx).dutchVault, 2 * minBox, Token(shareId, n + 1L) +: (tokens ++ usd(held)),
          Seq(bytesValue(otherBondAsset.getBytes), longsValue(n, n, minFee), byteValue(if (left == 0L) 2 else 1),
            longsValue(row.repayment, row.start, row.floor, row.halving, row.expiry, Long.MaxValue, began.toLong, left, row.held), bytesValue(SigUSD.getBytes)))
        buy(ctx, at, inputAt(vault(row.before, row.held, lot), ctx, 0).withCtxVar(0.toByte, ErgoValue.of(0)), vault(row.after, row.held + paid, stay))
      case _ =>
        val terms = Seq(row.repayment, row.repayment / 2, minFee, minFee, row.start, row.floor, row.halving, row.expiry, row.fallback, began.toLong, 1L, 5000000L, row.repayment, 0L)
        def slot(left: Long, held: Long, tokens: Seq[Token]): UTXO = UTXO(w.c.slot, 2 * minBox + minFee, Token(markerId, 1L) +: (usd(held) ++ tokens),
          (if (left == 0L) Seq.fill(3)(emptyBytes) else Seq(w.count(left), w.count(row.held), emptyBytes)) ++
            Seq(w.slotIds(), longsValue(terms: _*), byteValue(if (left == 0L) Cash else Auction)), Some(at))
        buy(ctx, at, inputAt(slot(row.before, row.held, lot), ctx, 0).withCtxVar(0.toByte, ErgoValue.of(0)).withCtxVar(8.toByte, liqVar(w.settlement)),
          slot(row.after, row.held + paid, stay))
    }
  }

  for (kind <- Seq("loan", "shares", "pool")) property(s"$kind: every row of the table is what the contract asks, to one raw unit") {
    withCtx { ctx =>
      val w = World(ctx, TokenBond)
      val rows = SalePrices.rows.filter(_.kind == kind)
      rows.size should be > 80
      rows.foreach { row => withClue(row.line + ": ") {
        // A pool sells no part once its price is nothing.
        if (kind == "pool" && row.price == BigInt(0) && row.after > 0L) rejectsAtSigning(executor(ctx), purchase(ctx, w, row, 0L))
        else {
          accepts(executor(ctx), purchase(ctx, w, row, row.cost.toLong))
          if (row.cost > 0) rejectsAtSigning(executor(ctx), purchase(ctx, w, row, row.cost.toLong - 1L))
        }
      } }
      info(s"${rows.size} rows")
    }
  }
}
