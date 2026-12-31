package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.SalePricing

/**
 * ZC_Standard_DutchAuctionMint and ZC_Standard_DutchAuctionVault, layered on a standard bond. The lender
 * owns the request and the shares; the executor batches mints, pulls and auction purchases.
 */
class ZcStandardDutchAuctionSpec extends AnyPropSpec with VaultSaleSupport {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val kinds: Seq[Kind] = Seq(ErgBond, TokenBond)
  private val pullFee: Long = 2000000L
  private val mintFee: Long = 2000000L
  private val shares: Long = 1000L
  private val metadata: Seq[String] = Seq("Auction shares", "Shares of one bond", "0")

  /** Auction terms: `length` is the blocks the price takes to halve. The expiry defaults to it, the threshold to Dutch's (always auction). */
  private case class Auction(opening: Long, floor: Long, length: Long, expiry: Long = -1L, threshold: Long = Long.MaxValue) {
    def until: Long = if (expiry < 0L) length else expiry
    def longs: Seq[Long] = Seq(opening, floor, length, until, threshold)
  }

  /**
   * A 7 ERG repayment against 10 ERG of collateral: the vault holds about 10.001 ERG of its currency
   * after the pull, so a 150% floor (10.5 ERG) leaves it short and opens an auction. A SigUSD bond's
   * default collateral holds no SigUSD, so any floor opens one.
   */
  private def defaultAuction(kind: Kind): Auction =
    if (kind == ErgBond) Auction(20000L, 15000L, 500L) else Auction(15000L, 11000L, 500L)

  private def currency(kind: Kind): Array[Byte] = if (kind == ErgBond) Array.empty[Byte] else SigUSD.getBytes

  private case class Wrapped(f: Flow, a: Auction, fill: SignedTransaction, request: InputUTXO) {
    def shareId: ErgoId = request.id
    def bond: InputUTXO = InputUTXO(fill.getOutputsToSpend.get(1))
    def kind: Kind = f.kind
    def ctx: BlockchainContext = f.ctx
  }

  private def requestBox(ctx: BlockchainContext, kind: Kind, asset: ErgoId, a: Auction): UTXO =
    UTXO(marketOf(ctx, kind).dutchMint, 2L * minBox + pullFee + mintFee, Seq(Token(asset, 1L)),
      eip4() ++ Seq(bytesValue(hashOf(lenderTree(ctx))),
        longsValue(Seq(shares, pullFee, mintFee) ++ a.longs: _*), textsValue(metadata: _*)))

  /** A fill whose circulating unit goes straight into a Dutch auction request. */
  private def wrap(ctx: BlockchainContext, kind: Kind = ErgBond, a: Auction = null,
                   collateral: Seq[Token] = defaultCollateral, nano: Long = collateralErg): Wrapped = {
    val auction = if (a == null) defaultAuction(kind) else a
    // The lender side is what is tested here, so the bond runs a rule that hands over whatever it holds.
    val f = flow(ctx, kind, collateralValue = nano, collateral = collateral, liq = alwaysTrue(ctx))
    val fill = accepts(f.holder, standardFillTx(f, unit = requestBox(ctx, kind, f.asset, auction)))
    Wrapped(f, auction, fill, spendOutput(fill, 0))
  }

  private def shareBox(w: Wrapped): UTXO =
    UTXO(lenderTree(w.ctx), minBox, Seq(Token(w.shareId, shares)), metadata.map(utf8))

  private def auctionLongs(w: Wrapped, start: Long): ErgoValue[_] =
    longsValue(Seq(w.f.data(0)) ++ w.a.longs ++ Seq(start): _*)

  /** R6 is only a placeholder at mint: registers are dense and R7, R8 follow it. */
  private def vaultBox(w: Wrapped): UTXO =
    UTXO(exchange(w.ctx).dutchVault, w.request.value - mintFee - minBox,
      Seq(Token(w.shareId, shares + 1L), Token(w.f.asset, 1L)),
      Seq(bytesValue(w.f.asset.getBytes), longsValue(shares, shares, pullFee), ErgoValue.of(0.toByte),
        auctionLongs(w, 0L), bytesValue(currency(w.kind))))

  /** Run by a batcher with the request alone. Var 0: the state data input; var 1: a settled bond's bytes. */
  private def mintTx(w: Wrapped, shareOut: UTXO = null, vault: UTXO = null, state: InputUTXO = null,
                     bondBytes: Array[Byte] = null): UnsignedTransaction = {
    val base = w.request.withCtxVar(0.toByte, ErgoValue.of(0))
    val in = if (bondBytes == null) base else base.withCtxVar(1.toByte, bytesValue(bondBytes))
    build(w.ctx, Seq(in), Seq(if (shareOut == null) shareBox(w) else shareOut, if (vault == null) vaultBox(w) else vault),
      executor(w.ctx).getAddress, dataInputs = Seq(if (state == null) w.bond else state))
  }

  private def repaid(w: Wrapped): InputUTXO =
    spendOutput(accepts(w.f.owner, standardRepayTx(w.f, repayInput(w.bond))), 0)

  private def liquidated(w: Wrapped): InputUTXO =
    spendOutput(accepts(executor(w.ctx), standardLiquidationTx(w.f, liquidationInput(w.f, w.bond))), 0)

  // ═══ MINT ═════════════════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"$kind mint: 2N+1 shares, and the vault records the live bond's repayment and the auction terms") {
      withCtx { ctx =>
        val w = wrap(ctx, kind)
        val tx = accepts(executor(ctx), mintTx(w))
        val shareOut = tx.getOutputsToSpend.get(0)
        shareOut.getTokens.get(0).getId shouldBe w.shareId
        shareOut.getTokens.get(0).getValue.longValue shouldBe shares
        val vault = tx.getOutputsToSpend.get(1)
        vault.getTokens.get(0).getValue.longValue shouldBe shares + 1L
        vault.getRegisters.get(3) shouldBe auctionLongs(w, 0L)
        vault.getRegisters.get(4) shouldBe bytesValue(currency(kind))
      }
    }
  }

  property("mint: the auction terms are bounded") {
    withCtx { ctx =>
      Seq(Auction(1000000L, 0L, 1000000L), Auction(10000L, 10000L, 1L),
        Auction(10000L, 10000L, 1L, expiry = 1000000L, threshold = 100L)).foreach { a =>
        accepts(executor(ctx), mintTx(wrap(ctx, a = a)))
      }
      Seq(Auction(10000L, 10001L, 500L), Auction(1000001L, 10000L, 500L), Auction(15000L, 11000L, 0L),
        Auction(15000L, 11000L, 1000001L), Auction(15000L, -1L, 500L),
        // The expiry runs from the length to 1000000 blocks; the in-kind threshold is at least 100.
        Auction(15000L, 11000L, 500L, expiry = 499L), Auction(15000L, 11000L, 500L, expiry = 1000001L),
        Auction(15000L, 11000L, 500L, threshold = 99L)).foreach { a =>
        rejectsAtSigning(executor(ctx), mintTx(wrap(ctx, a = a)))
      }
    }
  }

  property("mint: the vault carries this bond's repayment and the market's currency, from this bond's state box") {
    withCtx { ctx =>
      val w = wrap(ctx)
      val vault = vaultBox(w)
      accepts(executor(ctx), mintTx(w, vault = vault))
      Seq(vault.withRegNum(7, longsValue(w.f.data(0) - 1L, 20000L, 15000L, 500L, 500L, Long.MaxValue, 0L)),
        vault.withRegNum(7, longsValue(w.f.data(0), 20000L, 15000L, 500L, 500L, Long.MaxValue, 1L)),
        vault.withRegNum(7, longsValue(w.f.data(0), 20000L, 14999L, 500L, 500L, Long.MaxValue, 0L)),
        vault.withRegNum(7, longsValue(w.f.data(0), 20000L, 15000L, 500L, 501L, Long.MaxValue, 0L)),
        vault.withRegNum(7, longsValue(w.f.data(0), 20000L, 15000L, 500L, 500L, 100L, 0L)),
        vault.withRegNum(8, bytesValue(SigUSD.getBytes)),
        vault.withRegNum(5, longsValue(shares, shares - 1L, pullFee)),
        vault.setContract(scripts(ctx).fractionalVault)).foreach { bad =>
        rejectsAtSigning(executor(ctx), mintTx(w, vault = bad))
      }
      val bond = w.bond.toUTXO
      val collateral = bond.tokens.drop(1)
      Seq(bond.setTokens(Token(otherBondAsset, 2L) +: collateral: _*), bond.setTokens(Token(w.f.asset, 1L) +: collateral: _*),
        bond.setContract(otherTree(ctx)), bond.setContract(bondOf(ctx, TokenBond))).foreach { fake =>
        rejectsAtSigning(executor(ctx), mintTx(w, state = inputAt(fake, ctx, 30)))
      }
    }
  }

  property("mint: after the bond settles, the bond is read from its bytes, proved by the settlement's R4") {
    withCtx { ctx =>
      Seq[Wrapped => InputUTXO](repaid, liquidated).foreach { settle =>
        val w = wrap(ctx)
        val settlement = settle(w)
        accepts(executor(ctx), mintTx(w, state = settlement, bondBytes = w.bond.bytes))
        // Without the bytes the settlement is not a bond; other bytes do not hash to its R4.
        rejectsAtSigning(executor(ctx), mintTx(w, state = settlement))
        rejectsAtSigning(executor(ctx), mintTx(w, state = settlement, bondBytes = w.request.bytes))
      }
      // Against the live bond, the bytes that hash to its R4 are the order box, which is not a bond.
      val w = wrap(ctx)
      rejectsAtSigning(executor(ctx), mintTx(w, bondBytes = w.f.orderIn.bytes))
    }
  }

  for (kind <- kinds) {
    property(s"$kind mint: extra refresh-reserve ERG stays pinned to the Dutch vault and cannot divert to shareOut") {
      withCtx { ctx =>
        val refreshReserve = 30000000L
        val a = defaultAuction(kind)
        val f = flow(ctx, kind, liq = alwaysTrue(ctx))
        val req = requestBox(ctx, kind, f.asset, a).addValue(refreshReserve)
        val fill = accepts(f.holder, standardFillTx(f, unit = req))
        val w = Wrapped(f, a, fill, spendOutput(fill, 0))
        val v = vaultBox(w)
        v.value shouldBe minBox + pullFee + refreshReserve
        accepts(executor(ctx), mintTx(w, shareOut = shareBox(w), vault = v))
        val diverted = build(ctx, Seq(w.request.withCtxVar(0.toByte, ErgoValue.of(0)), funding(ctx, executor(ctx), 5)),
          Seq(shareBox(w).addValue(1L), v.subValue(1L)), executor(ctx).getAddress, dataInputs = Seq(w.bond))
        rejectsAtSigning(executor(ctx), diverted)
      }
    }
  }

  property("mint: a refreshed bond is read like any other, live or settled, by the bytes of the box that settled") {
    withCtx { ctx =>
      val w = wrap(ctx)
      // Refreshed after maturity (the default bond matures 1000 blocks out), 525601 blocks after its start.
      val at = w.bond.input.getCreationHeight + 525601
      val refreshed = spendOutput(accepts(executor(ctx), buildAt(ctx, at, Seq(w.bond.withCtxVar(9.toByte, ErgoValue.of(0))),
        Seq(w.bond.toUTXO.subValue(10000000L).setCreationHeight(at - 60)), executor(ctx).getAddress)), 0)
      accepts(executor(ctx), mintTx(w, state = refreshed))
      val settled = spendOutput(accepts(executor(ctx), standardLiquidationTx(w.f, liquidationInput(w.f, refreshed), height = at)), 0)
      accepts(executor(ctx), mintTx(w, state = settled, bondBytes = refreshed.bytes))
      // The bond as it stood before the refresh no longer hashes to the settlement's R4.
      rejectsAtSigning(executor(ctx), mintTx(w, state = settled, bondBytes = w.bond.bytes))
    }
  }

  property("mint: the owner cancels a request and nobody else can") {
    withCtx { ctx =>
      val w = wrap(ctx)
      def cancel(by: ErgoProver): UnsignedTransaction =
        build(ctx, Seq(w.request, funding(ctx, by, 5)), Seq(UTXO(contractOf(by), w.request.value, Seq(Token(w.f.asset, 1L)))),
          by.getAddress)
      accepts(lender(ctx), cancel(lender(ctx)))
      rejectsAtSigning(other(ctx), cancel(other(ctx)))
    }
  }

  // ═══ PULL ═════════════════════════════════════════════════════════════════

  private case class Minted(w: Wrapped, mint: SignedTransaction) {
    def vault: InputUTXO = InputUTXO(mint.getOutputsToSpend.get(1))
    def holder: InputUTXO = InputUTXO(mint.getOutputsToSpend.get(0))
    /** Pulls, sales and claims run after maturity, once a liquidation is possible. */
    def height: Int = w.f.maturity.toInt + 5
  }

  private def minted(ctx: BlockchainContext, kind: Kind = ErgBond, a: Auction = null,
                     collateral: Seq[Token] = defaultCollateral, nano: Long = collateralErg): Minted = {
    val w = wrap(ctx, kind, a, collateral, nano)
    Minted(w, accepts(executor(ctx), mintTx(w)))
  }

  /** An auction that opens also records a whole lot and the currency held. */
  private def pulledBox(m: Minted, source: InputUTXO, state: Byte, start: Long, value: Long = -1L): UTXO = {
    val nano = if (value < 0L) m.vault.value + source.value - pullFee else value
    val held = if (m.w.kind == ErgBond) nano else source.tokens.filter(_.id == SigUSD).map(_.amount).sum
    val opens = state == 1.toByte || state == 4.toByte
    UTXO(exchange(m.w.ctx).dutchVault, nano, Token(m.w.shareId, shares + 1L) +: source.tokens.drop(1),
      Seq(bytesValue(m.w.f.asset.getBytes), longsValue(shares, shares, pullFee), ErgoValue.of(state),
        longsValue(((m.w.f.data(0) +: m.w.a.longs) :+ start) ++ (if (opens) Seq(Whole, held) else Nil): _*), bytesValue(currency(m.w.kind))))
  }

  /** The executor spends the two vaults, burns all 3 bond units and keeps the pull fee. */
  private def pullTx(m: Minted, source: InputUTXO, out: UTXO, height: Int = -1, funded: Boolean = false): UnsignedTransaction =
    buildAt(m.w.ctx, if (height < 0) m.height else height,
      Seq(m.vault.withCtxVar(0.toByte, ErgoValue.of(0)), source) ++
        (if (funded) Seq(funding(m.w.ctx, executor(m.w.ctx), 9)) else Seq.empty),
      Seq(out), executor(m.w.ctx).getAddress, burn = Seq(Token(m.w.f.asset, 3L)))

  for (kind <- kinds) {
    property(s"$kind pull: a repaid bond opens no auction, and a liquidated lot short of the floor opens one") {
      withCtx { ctx =>
        val m = minted(ctx, kind)
        val paid = repaid(m.w)
        accepts(executor(ctx), pullTx(m, paid, pulledBox(m, paid, 0.toByte, 0L)))
        rejectsAtSigning(executor(ctx), pullTx(m, paid, pulledBox(m, paid, 1.toByte, m.height)))
        rejectsAtSigning(executor(ctx), pullTx(m, paid, pulledBox(m, paid, 0.toByte, m.height)))

        val l = minted(ctx, kind)
        val proceeds = liquidated(l.w)
        Seq(l.height, l.height - 8).foreach { start =>
          accepts(executor(ctx), pullTx(l, proceeds, pulledBox(l, proceeds, 1.toByte, start.toLong)))
        }
        Seq(l.height - 9L, l.height + 1L, 0L).foreach { start =>
          rejectsAtSigning(executor(ctx), pullTx(l, proceeds, pulledBox(l, proceeds, 1.toByte, start)))
        }
        rejectsAtSigning(executor(ctx), pullTx(l, proceeds, pulledBox(l, proceeds, 2.toByte, 0L)))
        // The auction terms ride along unchanged.
        rejectsAtSigning(executor(ctx), pullTx(l, proceeds,
          pulledBox(l, proceeds, 1.toByte, l.height).withRegNum(7, longsValue(l.w.f.data(0), 20000L, 1L, 500L, 500L,
            Long.MaxValue, l.height, Whole, if (kind == ErgBond) pulledBox(l, proceeds, 1.toByte, 0L).value else 0L))))
        // The count starts at a whole lot, and the currency held is written as it is. A repaid vault gains no count.
        val opened = pulledBox(l, proceeds, 1.toByte, l.height)
        val terms = opened.parseCollReg[Long](3).toArray.toSeq
        accepts(executor(ctx), pullTx(l, proceeds, opened))
        for (i <- Seq(7, 8); by <- Seq(-1L, 1L)) rejectsAtSigning(executor(ctx), pullTx(l, proceeds, opened.withRegNum(7, longsValue(terms.updated(i, terms(i) + by): _*))))
        Seq(terms.take(7), terms.take(8), terms :+ 0L).foreach(t => rejectsAtSigning(executor(ctx), pullTx(l, proceeds, opened.withRegNum(7, longsValue(t: _*)))))
        val plain = pulledBox(m, paid, 0.toByte, 0L)
        rejectsAtSigning(executor(ctx), pullTx(m, paid, plain.withRegNum(7, longsValue(plain.parseCollReg[Long](3).toArray.toSeq ++ Seq(Whole, 0L): _*))))
      }
    }
  }

  /** The start a pulled vault records: the pull height when an auction opens (state 1 or 4), else 0. */
  private def startFor(m: Minted, state: Byte): Long =
    if (state == 1.toByte || state == 4.toByte) m.height.toLong else 0L

  property("pull: currency held at the floor target opens the excess auction, one unit below it the floor auction") {
    withCtx { ctx =>
      // ERG: the floor target is 7 ERG * 150% = 10.5 ERG. The puller may add nanoERG to the vault.
      val m = minted(ctx)
      val proceeds = liquidated(m.w)
      val target = 10500000000L
      accepts(executor(ctx), pullTx(m, proceeds, pulledBox(m, proceeds, 4.toByte, m.height, target), funded = true))
      Seq(1.toByte, 2.toByte).foreach { wrong =>
        rejectsAtSigning(executor(ctx), pullTx(m, proceeds, pulledBox(m, proceeds, wrong, startFor(m, wrong), target), funded = true))
      }
      // The excess auction records its start like the floor auction: within 8 blocks of the pull.
      rejectsAtSigning(executor(ctx), pullTx(m, proceeds, pulledBox(m, proceeds, 4.toByte, 0L, target), funded = true))
      rejectsAtSigning(executor(ctx), pullTx(m, proceeds, pulledBox(m, proceeds, 4.toByte, m.height - 9L, target), funded = true))
      accepts(executor(ctx), pullTx(m, proceeds, pulledBox(m, proceeds, 1.toByte, m.height, target - 1L), funded = true))
      Seq(2.toByte, 4.toByte).foreach { wrong =>
        rejectsAtSigning(executor(ctx), pullTx(m, proceeds, pulledBox(m, proceeds, wrong, startFor(m, wrong), target - 1L), funded = true))
      }

      // SigUSD: the floor target is 700 * 110% = 770 raw SigUSD, counted among the proceeds.
      Seq(770L -> 4.toByte, 769L -> 1.toByte).foreach { case (held, state) =>
        val t = minted(ctx, TokenBond, collateral = Seq(Token(collateralToken, 100L), Token(SigUSD, held)))
        val src = liquidated(t.w)
        accepts(executor(ctx), pullTx(t, src, pulledBox(t, src, state, startFor(t, state))))
        Seq(1.toByte, 2.toByte, 4.toByte).filter(_ != state).foreach { other =>
          rejectsAtSigning(executor(ctx), pullTx(t, src, pulledBox(t, src, other, startFor(t, other))))
        }
      }
    }
  }

  property("pull: a settlement in the currency alone opens no auction for the little ERG beside it") {
    withCtx { ctx =>
      // $7 repaid, 105% paid. The floor of 110% can then never be held, and 100% always is. Dutch sells every item.
      def of(nano: Long, floor: Long, tokens: Seq[Token] = Seq(Token(SigUSD, 735L))) =
        minted(ctx, TokenBond, Auction(15000L, floor, 500L, 1000000L), tokens, nano)
      def only(m: Minted, state: Byte): Unit = {
        val src = liquidated(m.w)
        accepts(executor(ctx), pullTx(m, src, pulledBox(m, src, state, startFor(m, state)), funded = true))
        Seq(1.toByte, 2.toByte, 4.toByte).filter(_ != state).foreach { s =>
          rejectsAtSigning(executor(ctx), pullTx(m, src, pulledBox(m, src, s, startFor(m, s)), funded = true))
        }
      }
      for ((floor, open) <- Seq(11000L -> 1.toByte, 10000L -> 4.toByte)) withClue(s"floor $floor: ") {
        Seq(minBox, 10000000L).foreach(nano => only(of(nano, floor), 2.toByte))
        // From there the ERG is worth selling, and any other token always is.
        only(of(10000001L, floor), open)
        only(of(minBox, floor, Seq(Token(SigUSD, 735L), Token(collateralToken, 1L))), open)
      }
      // Holders are paid at once, both assets pro rata.
      val m = of(minBox, 11000L)
      val src = liquidated(m.w)
      val pulled = spendOutput(accepts(executor(ctx), pullTx(m, src, pulledBox(m, src, 2.toByte, 0L), funded = true)), 0)
      val claim = accepts(m.w.f.holder, partialTx(m.w, pulled, m.holder, 200L, shares, 2.toByte, m.height))
      claim.getOutputsToSpend.get(0).getTokens.get(0).getValue.longValue shouldBe 147L
    }
  }

  property("pull: nothing to sell, an opening of 0, or a Selective lot that splits pro rata, opens no auction") {
    withCtx { ctx =>
      val bare = minted(ctx, collateral = Seq.empty)
      val src = liquidated(bare.w)
      accepts(executor(ctx), pullTx(bare, src, pulledBox(bare, src, 2.toByte, 0L)))
      rejectsAtSigning(executor(ctx), pullTx(bare, src, pulledBox(bare, src, 1.toByte, bare.height)))
      rejectsAtSigning(executor(ctx), pullTx(bare, src, pulledBox(bare, src, 4.toByte, bare.height)))
      // A floor of 0 is never short, so a thin lot gets the excess auction, with no reserve.
      val zero = minted(ctx, a = Auction(20000L, 0L, 500L))
      val src0 = liquidated(zero.w)
      accepts(executor(ctx), pullTx(zero, src0, pulledBox(zero, src0, 4.toByte, zero.height)))
      rejectsAtSigning(executor(ctx), pullTx(zero, src0, pulledBox(zero, src0, 2.toByte, 0L)))
      rejectsAtSigning(executor(ctx), pullTx(zero, src0, pulledBox(zero, src0, 1.toByte, zero.height)))
      // An opening of 0 (so a floor of 0) opens nothing.
      val none = minted(ctx, a = Auction(0L, 0L, 500L))
      val srcN = liquidated(none.w)
      accepts(executor(ctx), pullTx(none, srcN, pulledBox(none, srcN, 2.toByte, 0L)))
      rejectsAtSigning(executor(ctx), pullTx(none, srcN, pulledBox(none, srcN, 4.toByte, none.height)))
      // Selective (threshold 100): a token of 100 raw units splits and is paid in kind; one of 99 is auctioned.
      Seq(100L -> 2.toByte, 99L -> 1.toByte).foreach { case (units, state) =>
        val s = minted(ctx, a = Auction(20000L, 15000L, 500L, threshold = 100L), collateral = Seq(Token(collateralToken, units)))
        val srcS = liquidated(s.w)
        def startOf(st: Byte): Long = if (st == 1.toByte) s.height.toLong else 0L
        val wrong: Byte = if (state == 1.toByte) 2.toByte else 1.toByte
        accepts(executor(ctx), pullTx(s, srcS, pulledBox(s, srcS, state, startOf(state))))
        rejectsAtSigning(executor(ctx), pullTx(s, srcS, pulledBox(s, srcS, wrong, startOf(wrong))))
      }
    }
  }

  property("pull: CONST_VAULT_HASH blocks pulling from a live bond (Extinguish) or any fake source with a Byte R5") {
    withCtx { ctx =>
      val m = minted(ctx, TokenBond)
      val liveBond = m.w.bond
      // 1. Live bond + borrower co-spend: liveBond itself would pass Extinguish, but the Dutch vault pins CONST_VAULT_HASH.
      val hijackOut = pulledBox(m, liveBond, 1.toByte, m.height.toLong)
      rejectsAtSigning(m.w.f.owner, buildAt(ctx, m.height,
        Seq(m.vault.withCtxVar(0.toByte, ErgoValue.of(0)), liveBond, funding(ctx, m.w.f.owner, 9)),
        Seq(hijackOut), m.w.f.owner.getAddress, burn = Seq(Token(m.w.f.asset, 3L))))

      // 2. Fake source under another script carrying R5 = 0.toByte or 1.toByte: blocked explicitly by CONST_VAULT_HASH.
      Seq(0.toByte -> (0.toByte, 0L), 1.toByte -> (1.toByte, m.height.toLong)).foreach { case (path, (state, start)) =>
        val fakeSource = inputAt(UTXO(org.lithosprotocol.sigmafi.mutations.Contract.SIGMA_TRUE, minBox + pullFee,
          Seq(Token(m.w.f.asset, 2L), Token(collateralToken, 100L)),
          Seq(bytesValue(liveBond.id.getBytes), ErgoValue.of(path))), ctx, 15)
        rejectsAtSigning(executor(ctx), pullTx(m, fakeSource, pulledBox(m, fakeSource, state, start)))
      }
    }
  }

  // ═══ SALE ═════════════════════════════════════════════════════════════════

  /** An open auction: a floor auction, which sells in parts, or an excess one, which sells only what is thin. */
  private case class Open(m: Minted, vault: InputUTXO, start: Int, excess: Boolean = false) {
    def ctx: BlockchainContext = m.w.ctx
    def kind: Kind = m.w.kind
    def isErg: Boolean = kind == ErgBond
    val terms: Seq[Long] = vault.parseCollReg[Long](3).toArray.toSeq
    def left: Long = terms(7)
    def cash(b: InputUTXO): Long = if (isErg) b.value else b.tokens.filter(_.id == SigUSD).map(_.amount).sum
    def held: Long = cash(vault)

    /** The price of the whole lot, and of going from what is left to `after` billionths of it. */
    def price(since: Long): Long = {
      val a = m.w.a
      (if (excess) SalePricing.thinPrice(m.w.f.data(0), a.opening, a.length, since)
       else SalePricing.backupPrice(m.w.f.data(0), a.opening, a.floor, a.length, since, terms(8))).toLong
    }
    def cost(since: Long, after: Long = 0L): Long = SalePricing.cost(price(since), 0L, if (excess) Whole else left - after).toLong

    /** The vault after a purchase that adds `paid`, by default the least the price asks. */
    def sold(since: Long, after: Long = 0L, paid: Long = -1L): UTXO = {
      val got = held + (if (paid < 0L) cost(since, after) else paid)
      val stays = if (after == 0L) Nil else vault.tokens.drop(1).filterNot(_.id == SigUSD && !isErg).map(t => Token(t.id, SalePricing.stays(t.amount, left, after)))
      val nano = if (isErg) got else if (after == 0L) minBox else minBox + SalePricing.stays(vault.value - minBox, left, after)
      vault.toUTXO.copy(value = nano, tokens = vault.tokens.head +: ((if (isErg) Nil else Seq(Token(SigUSD, got))) ++ stays),
        registers = vault.registers.updated(2, ErgoValue.of((if (after == 0L) 2 else 1).toByte)).updated(3, longsValue(terms.updated(7, after): _*)))
    }
    def then(tx: SignedTransaction): Open = copy(vault = spendOutput(tx, 0))
  }

  private def open(ctx: BlockchainContext, kind: Kind, a: Auction = null, collateral: Seq[Token] = defaultCollateral, nano: Long = collateralErg): Open = {
    val m = minted(ctx, kind, a, collateral, nano)
    val src = liquidated(m.w)
    val tx = accepts(executor(ctx), pullTx(m, src, pulledBox(m, src, 1.toByte, m.height.toLong)))
    Open(m, spendOutput(tx, 0), m.height)
  }

  private def saleTx(o: Open, out: UTXO, since: Long, vault: InputUTXO = null): UnsignedTransaction =
    buildAt(o.ctx, o.start + since.toInt,
      Seq((if (vault == null) o.vault else vault).withCtxVar(0.toByte, ErgoValue.of(0)),
        funding(o.ctx, executor(o.ctx), 9, 5 * slack, if (o.isErg) Seq.empty[Token] else Seq(Token(SigUSD, 100000L)))),
      Seq(out), executor(o.ctx).getAddress)
  private def ok(o: Open, out: UTXO, since: Long): SignedTransaction = accepts(executor(o.ctx), saleTx(o, out, since))
  private def no(o: Open, out: UTXO, since: Long): Unit = rejectsAtSigning(executor(o.ctx), saleTx(o, out, since))

  for (kind <- kinds) {
    property(s"$kind sale: what is missing to the opening halves every length, down to the floor, to one raw unit") {
      withCtx { ctx =>
        // 7 repaid, 110% to 80%, halving every 60 blocks, held until 180: the client's defaults.
        val a = Auction(11000L, 8000L, 60L, expiry = 180L)
        // No currency in the lot but the 0.001 ERG a vault needs, so ERG and SigUSD read alike.
        val o = open(ctx, kind, a, Seq(Token(collateralToken, 1000L)), nano = minBox)
        val unit = if (kind == ErgBond) 10000000L else 1L
        val c = o.terms(8)
        // 770 falls to 385 over 60 blocks and is at 560 from block 33 on.
        Seq(0L -> 77000L, 1L -> 76358L, 32L -> 56467L, 33L -> 56000L, 60L -> 56000L, 179L -> 56000L, 180L -> 56000L, 5000L -> 56000L).foreach { case (since, hundredths) =>
          withClue(s"$since blocks: ") {
            val whole = BigDecimal(hundredths) * unit / 100
            // An ERG vault's own ERG counts as already paid, in the same proportion as the price.
            (BigDecimal(o.price(since)) - whole * (BigDecimal(1) - BigDecimal(c) / (BigDecimal(770) * unit))).abs should be <= BigDecimal(if (kind == ErgBond) 100000 else 1)
            ok(o, o.sold(since), since)
            no(o, o.sold(since, paid = o.cost(since) - 1L), since)
          }
        }
        // A purchase priced early holds later, never sooner.
        ok(o, o.sold(10L), 11L)
        no(o, o.sold(10L), 9L)
      }
    }

    property(s"$kind sale: cash already held comes off the opening, and what is left keeps its share of the floor") {
      withCtx { ctx =>
        // The loan's own sale raised 77% of the repayment and left collateral. 33% is missing to 110%.
        val a = Auction(11000L, 8000L, 60L, expiry = 180L)
        val o = if (kind == ErgBond) open(ctx, kind, a, Seq(Token(collateralToken, 1000L)), nano = 5390000000L - minBox)
          else open(ctx, kind, a, Seq(Token(collateralToken, 1000L), Token(SigUSD, 539L)), nano = minBox)
        val (start, floor) = if (kind == ErgBond) (7700000000L - o.terms(8), 1680000000L) else (231L, 168L)
        o.price(0L) shouldBe start
        // 24% at the floor, not the 3% by which the cash is short of it.
        o.price(100L) shouldBe floor
        ok(o, o.sold(100L), 100L)
        no(o, o.sold(100L, paid = o.cost(100L) - 1L), 100L)
      }
    }

    property(s"$kind sale: parts are counted, so the last one costs its full share and the whole never raises less than the floor") {
      withCtx { ctx =>
        val a = Auction(11000L, 8000L, 60L, expiry = 180L)
        val random = new scala.util.Random(20261230L)
        for (i <- 1 to 6) withClue(s"case $i: ") {
          val first = open(ctx, kind, a, Seq(Token(collateralToken, 1000L + random.nextInt(1000)), Token(stableToken, 1L + random.nextInt(4))),
            nano = minBox + random.nextInt(1000000000))
          var o = first
          var at = 0L
          for (_ <- 1 to 3) {
            at += random.nextInt(60)
            val after = o.left - 10000000L - random.nextInt((o.left / 2).toInt)
            val next = o.sold(at, after)
            no(o, o.sold(at, after, o.cost(at, after) - 1L), at)
            no(o, next.setTokens(next.tokens.map(t => if (t.id == collateralToken) t - 1L else t): _*), at)
            if (!o.isErg) no(o, next.subValue(1L), at)
            o = o.then(ok(o, next, at))
            // The price of the whole has not moved for having sold a part.
            o.price(at) shouldBe first.price(at)
            BigInt(o.held) should be >= BigInt(first.held) + SalePricing.cost(first.price(at), 0L, Whole - after)
          }
          at += random.nextInt(60)
          val last = o.then(ok(o, o.sold(at), at))
          BigInt(last.held) should be >= SalePricing.ceil(BigInt(first.terms.head) * a.floor, 10000)
          // What is left at the end costs its share of the floor, however much came in before.
          BigInt(o.cost(5000L)) * Whole should be >= BigInt(first.price(5000L)) * o.left
        }
      }
    }
  }

  property("sale: a part of 0.01% or more leaves the auction open, all of the lot closes it, and nothing else moves the vault") {
    withCtx { ctx =>
      for (kind <- kinds) withClue(s"$kind: ") {
        val o = open(ctx, kind, collateral = Seq(Token(collateralToken, 100000L), Token(secondCollateral, 1L)))
        val half = o.sold(100L, Whole / 2)
        half.tokens.last shouldBe Token(secondCollateral, 1L)
        ok(o, half, 100L)
        ok(o, o.sold(100L, Whole - 100000L), 100L)
        no(o, o.sold(100L, Whole - 99999L), 100L)
        no(o, o.sold(100L, Whole, 1000L), 100L)
        // Less than nothing left, however it is paid for and whatever state it claims.
        for (count <- Seq(-1L, Long.MinValue); state <- Seq(1, 2)) no(o, o.sold(100L, paid = o.cost(100L) * 2)
          .withRegNum(7, longsValue(o.terms.updated(7, count): _*)).withRegNum(6, ErgoValue.of(state.toByte)), 100L)
        // The state says whether anything is left.
        no(o, half.withRegNum(6, ErgoValue.of(2.toByte)), 100L)
        no(o, o.sold(100L).withRegNum(6, ErgoValue.of(1.toByte)), 100L)
        // An NFT leaves only with everything.
        no(o, half.setTokens(half.tokens.init: _*), 100L)
        // Whatever is left out of the count, and every term, stays as it was.
        val t = half.parseCollReg[Long](3).toArray.toSeq
        for (i <- t.indices) no(o, half.withRegNum(7, longsValue(t.updated(i, t(i) + (if (i == 7) -Whole / 100 else 1L)): _*)), 100L)
        no(o, half.withRegNum(7, longsValue(t.take(7): _*)), 100L)
        no(o, half.setContract(otherTree(ctx)), 100L)
        // A buyer may leave more behind, but add nothing new.
        ok(o, half.setTokens(half.tokens.map(x => if (x.id == collateralToken) x + 1000L else x): _*), 100L)
        val end = o.sold(100L)
        no(o, end.setTokens(end.tokens :+ Token(collateralToken, 1L): _*), 100L)
        // A vault with nothing to sell (state 2) has no auction to buy into.
        val closed = o.then(ok(o, end, 100L))
        no(closed, end.addValue(1000000000L), 101L)
      }
    }
  }

  property("sale: thirty collateral tokens and the currency still fit the vault, whatever is sold") {
    withCtx { ctx =>
      for (kind <- kinds) {
        val many = (1 to 30).map(i => Token(ErgoId.create(f"$i%02x" * 32), Long.MaxValue / 2))
        val o = open(ctx, kind, Auction(11000L, 8000L, 60L, expiry = 180L), many, nano = minBox * 2)
        val next = o.sold(20L, Whole / 2)
        val part = o.then(ok(o, next.setValue(math.max(next.value, 2 * minBox)), 20L))
        val sizes = Seq(o.vault, part.vault).map(_.bytes.length)
        info(s"$kind: ${sizes.head} bytes after the pull, ${sizes(1)} after a part")
        sizes.foreach(_ should be <= 4096)
        val end = o.sold(20L)
        inputAt(end, ctx, 0).bytes.length * 360L should be <= minBox
        ok(part, part.sold(30L), 30L)
      }
    }
  }

  /** A liquidated ERG vault lifted to the 10.5 ERG floor target at the pull: its thin lot is surplus. */
  private def openExcess(ctx: BlockchainContext, a: Auction = null): Open = {
    val m = minted(ctx, a = a)
    val src = liquidated(m.w)
    val tx = accepts(executor(ctx), pullTx(m, src, pulledBox(m, src, 4.toByte, m.height.toLong, 10500000000L), funded = true))
    Open(m, spendOutput(tx, 0), m.height, excess = true)
  }

  property("excess sale: the thin items sell together, at a price that halves from the opening until the expiry") {
    withCtx { ctx =>
      val o = openExcess(ctx, Auction(20000L, 15000L, 500L, expiry = 1200L))
      // 7 ERG at 200%: 14 ERG at the start, 10.5 halfway through the first 500 blocks, 7 at 500 and 3.5 at 1000.
      Seq(0L -> 14000000000L, 250L -> 10500000000L, 500L -> 7000000000L, 1000L -> 3500000000L).foreach { case (since, price) =>
        o.price(since) shouldBe price
        ok(o, o.sold(since), since)
        no(o, o.sold(since, paid = price - 1L), since)
      }
      ok(o, o.sold(1199L), 1199L)
      // From the expiry on the items are the holders', and no payment buys them.
      Seq(1200L, 5000L).foreach(since => no(o, o.sold(since, paid = 15000000000L), since))
      no(o, o.sold(100L, paid = 0L), 100L)
      // No parts: all of it, and the state closes.
      val sold = o.sold(100L)
      no(o, o.sold(100L, Whole / 2, paid = 14000000000L), 100L)
      no(o, sold.setTokens(sold.tokens.head, Token(collateralToken, 1L)), 100L)
      no(o, sold.withRegNum(6, ErgoValue.of(4.toByte)), 100L)
      no(o, sold.withRegNum(7, longsValue(o.terms: _*)), 100L)
    }
  }

  property("excess claims: wait for the expiry, then take the lot in kind") {
    withCtx { ctx =>
      val o = openExcess(ctx, Auction(20000L, 15000L, 500L, expiry = 700L))
      val w = o.m.w
      rejectsAtSigning(w.f.holder, partialTx(w, o.vault, o.m.holder, 250L, shares, 3.toByte, o.start + 699))
      rejectsAtSigning(w.f.holder, partialTx(w, o.vault, o.m.holder, 250L, shares, 4.toByte, o.start + 700))
      val tx = accepts(w.f.holder, partialTx(w, o.vault, o.m.holder, 250L, shares, 3.toByte, o.start + 700))
      // 100 raw units of the thin token, a quarter of the shares: 25 units in kind.
      tx.getOutputsToSpend.get(0).getTokens.get(0).getValue.longValue shouldBe 25L
      // The final claim needs no wait, in an excess auction too.
      accepts(w.f.holder, finalTx(w, o.vault, o.m.holder, o.start + 1))
    }
  }

  property("claims: a lot sold in part pays its cash and what is unsold pro rata once the auction expires") {
    withCtx { ctx =>
      val o0 = open(ctx, TokenBond, Auction(11000L, 8000L, 60L, expiry = 180L), Seq(Token(collateralToken, 1000L)))
      val o = o0.then(ok(o0, o0.sold(33L, Whole / 4), 33L))
      val w = o.m.w
      rejectsAtSigning(w.f.holder, partialTx(w, o.vault, o.m.holder, 500L, shares, 3.toByte, o.start + 179))
      val paid = accepts(w.f.holder, partialTx(w, o.vault, o.m.holder, 500L, shares, 3.toByte, o.start + 180)).getOutputsToSpend.get(0)
      // Three quarters sold for $4.20, and half of that and of the 250 units left to half of the shares.
      paid.getTokens.get(0).getValue.longValue shouldBe 210L
      paid.getTokens.get(1).getValue.longValue shouldBe 125L
    }
  }

  // ═══ FROM THE LOAN'S OWN SALE ═════════════════════════════════════════════

  property("pull: shares take a vault that is still on sale only once its price is at 110%, with its rule, then sell what is left") {
    withCtx { ctx =>
      for (kind <- kinds; plain <- Seq(false, true)) withClue(s"$kind, ${if (plain) "plain" else "Dutch"} shares: ") {
        val m = minted(ctx, kind, Auction(11000L, 8000L, 60L, expiry = 180L), Seq(Token(collateralToken, 100000L)), nano = if (kind == ErgBond) minBox else 1000000000L)
        val f = m.w.f
        val at0 = f.maturity.toInt
        val vault = inputAt(sellingBox(f, m.w.bond, 30000L, at0), ctx, 40)
        val s0 = onSale(f, vault, 30000L, at0, m.w.bond.id)
        val s = s0.then(s0.ok(at0 + 80, Whole * 6 / 10, s0.next(at0 + 80, Whole * 6 / 10)), Whole * 6 / 10)
        def ruled(v: InputUTXO) = v.withCtxVar(8.toByte, liqVar(saleRule(ctx)))
        if (plain) {
          val held = inputAt(UTXO(scripts(ctx).fractionalVault, minBox + pullFee, Seq(Token(m.w.shareId, shares + 1L), Token(f.asset, 1L)),
            Seq(bytesValue(f.asset.getBytes), longsValue(shares, shares, pullFee))), ctx, 41)
          def pull(v: InputUTXO, at: Int): UnsignedTransaction = buildAt(ctx, at, Seq(held.withCtxVar(0.toByte, ErgoValue.of(0)), v),
            Seq(UTXO(held.toUTXO.contract, held.value + s.in.value - pullFee, held.tokens.head +: s.in.tokens.drop(1),
              held.registers :+ ErgoValue.of(1.toByte))), executor(ctx).getAddress, burn = Seq(Token(f.asset, 3L)))
          rejectsAtSigning(executor(ctx), pull(ruled(s.in), at0 + 91))
          rejectsAtSigning(executor(ctx), pull(s.in, at0 + 92))
          accepts(executor(ctx), pull(ruled(s.in), at0 + 92))
        } else {
          rejectsAtSigning(executor(ctx), pullTx(m, ruled(s.in), pulledBox(m, s.in, 1.toByte, at0 + 91), at0 + 91))
          rejectsAtSigning(executor(ctx), pullTx(m, s.in, pulledBox(m, s.in, 1.toByte, at0 + 92), at0 + 92))
          val pulled = accepts(executor(ctx), pullTx(m, ruled(s.in), pulledBox(m, s.in, 1.toByte, at0 + 92), at0 + 92))
          val o = Open(m, spendOutput(pulled, 0), at0 + 92)
          o.held should be >= s.held
          ok(o, o.sold(33L), 33L)
        }
      }
    }
  }

  // ═══ CLAIMS ═══════════════════════════════════════════════════════════════

  private def share(amount: Long, burned: Long, outstanding: Long): Long = (BigInt(amount) * burned / outstanding).toLong

  /** Outputs: 0 the payout, 1 the continuing vault, in state `nextState`. */
  private def partialTx(w: Wrapped, vault: InputUTXO, holder: InputUTXO, burned: Long, outstanding: Long,
                        nextState: Byte, height: Int): UnsignedTransaction = {
    val ctx = w.ctx
    val assets = vault.tokens.drop(1)
    val paidERG = share(vault.value, burned, outstanding)
    val paid = assets.map(t => Token(t.id, share(t.amount, burned, outstanding))).filter(_.amount > 0L)
    val kept = assets.map(t => Token(t.id, t.amount - share(t.amount, burned, outstanding))).filter(_.amount > 0L)
    val next = UTXO(exchange(ctx).dutchVault, vault.value - paidERG, Token(w.shareId, shares + 1L) +: kept,
      Seq(vault.registers.head, longsValue(shares, outstanding - burned, pullFee), ErgoValue.of(nextState),
        vault.registers(3), vault.registers(4)))
    buildAt(ctx, height,
      Seq(vault.withCtxVar(0.toByte, ErgoValue.of(1)).withCtxVar(1.toByte, ErgoValue.of(0)), holder,
        funding(ctx, w.f.holder, 9)),
      Seq(tagged(lenderTree(ctx), math.max(paidERG, minBox), vault.id, paid), next), w.f.holder.getAddress,
      burn = Seq(Token(w.shareId, burned)))
  }

  /** Every outstanding share and the reserve burn; the payout takes the whole vault. */
  private def finalTx(w: Wrapped, vault: InputUTXO, holder: InputUTXO, height: Int): UnsignedTransaction =
    buildAt(w.ctx, height, Seq(vault.withCtxVar(1.toByte, ErgoValue.of(0)), holder, funding(w.ctx, w.f.holder, 9)),
      Seq(tagged(lenderTree(w.ctx), vault.value, vault.id, vault.tokens.drop(1))), w.f.holder.getAddress,
      burn = Seq(Token(w.shareId, 2L * shares + 1L)))

  property("claims: an open auction blocks partial claims until its expiry, then a claim takes the lot in kind and closes it") {
    withCtx { ctx =>
      // Falls for 500 blocks, then holds at the floor until 700.
      val o = open(ctx, ErgBond, Auction(20000L, 15000L, 500L, expiry = 700L))
      val w = o.m.w
      val end = o.start + 700
      // Past the fall the lot is still for sale at the floor, and claims still wait.
      accepts(executor(ctx), saleTx(o, o.sold(600L), 600L))
      rejectsAtSigning(w.f.holder, partialTx(w, o.vault, o.m.holder, 250L, shares, 3.toByte, o.start + 600))
      rejectsAtSigning(w.f.holder, partialTx(w, o.vault, o.m.holder, 250L, shares, 3.toByte, end - 1))
      rejectsAtSigning(w.f.holder, partialTx(w, o.vault, o.m.holder, 250L, shares, 1.toByte, end))
      val tx = accepts(w.f.holder, partialTx(w, o.vault, o.m.holder, 250L, shares, 3.toByte, end))
      tx.getOutputsToSpend.get(0).getTokens.get(0).getValue.longValue shouldBe 25L
      // In kind for good: the rest of the lot can no longer be bought.
      val after = spendOutput(tx, 1)
      rejectsAtSigning(executor(ctx), saleTx(o.copy(vault = after), o.copy(vault = after).sold(701L), 701L))
    }
  }

  property("claims: after a sale they pay pro rata in the currency, and the final claim takes everything in every state") {
    withCtx { ctx =>
      val o = open(ctx, ErgBond)
      val w = o.m.w
      // Open auction: the final claim needs no wait.
      accepts(w.f.holder, finalTx(w, o.vault, o.m.holder, o.start + 1))
      // Sold: partial claims run at once, in the currency only.
      val sold = spendOutput(accepts(executor(ctx), saleTx(o, o.sold(0L), 0L)), 0)
      val claim = accepts(w.f.holder, partialTx(w, sold, o.m.holder, 250L, shares, 2.toByte, o.start + 1))
      claim.getOutputsToSpend.get(0).getValue shouldBe sold.value / 4L
      claim.getOutputsToSpend.get(0).getTokens.size shouldBe 0
      accepts(w.f.holder, finalTx(w, sold, o.m.holder, o.start + 1))
      // Before the pull, all shares un-fractionalize; after a repayment, they take the repayment.
      val m = minted(ctx, TokenBond)
      accepts(m.w.f.holder, finalTx(m.w, m.vault, m.holder, m.height))
      val paid = repaid(m.w)
      val pulled = spendOutput(accepts(executor(ctx), pullTx(m, paid, pulledBox(m, paid, 0.toByte, 0L))), 0)
      accepts(m.w.f.holder, partialTx(m.w, pulled, m.holder, 500L, shares, 0.toByte, m.height))
      accepts(m.w.f.holder, finalTx(m.w, pulled, m.holder, m.height))
    }
  }
}
