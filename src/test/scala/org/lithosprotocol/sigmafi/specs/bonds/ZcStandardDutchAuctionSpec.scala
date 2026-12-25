package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}

/**
 * ZC_Standard_DutchAuctionMint and ZC_Standard_DutchAuctionVault, layered on a standard bond. The lender
 * owns the request and the shares; the executor batches mints, pulls and auction purchases.
 */
class ZcStandardDutchAuctionSpec extends AnyPropSpec with ZcStandardSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val kinds: Seq[Kind] = Seq(ErgBond, TokenBond)
  private val pullFee: Long = 2000000L
  private val mintFee: Long = 2000000L
  private val shares: Long = 1000L
  private val metadata: Seq[String] = Seq("Auction shares", "Shares of one bond", "0")

  /** Auction terms; the expiry defaults to the length, and the threshold to Dutch's (always auction). */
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

  private def pulledBox(m: Minted, source: InputUTXO, state: Byte, start: Long, value: Long = -1L): UTXO =
    UTXO(exchange(m.w.ctx).dutchVault, if (value < 0L) m.vault.value + source.value - pullFee else value,
      Token(m.w.shareId, shares + 1L) +: source.tokens.drop(1),
      Seq(bytesValue(m.w.f.asset.getBytes), longsValue(shares, shares, pullFee), ErgoValue.of(state),
        auctionLongs(m.w, start), bytesValue(currency(m.w.kind))))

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
            Long.MaxValue, l.height))))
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

  private case class Open(m: Minted, vault: InputUTXO, start: Int) {
    def ctx: BlockchainContext = m.w.ctx
    def kind: Kind = m.w.kind
  }

  private def open(ctx: BlockchainContext, kind: Kind, a: Auction = null): Open = {
    val m = minted(ctx, kind, a)
    val src = liquidated(m.w)
    val tx = accepts(executor(ctx), pullTx(m, src, pulledBox(m, src, 1.toByte, m.height.toLong)))
    Open(m, spendOutput(tx, 0), m.height)
  }

  /** The least currency the vault must hold after a sale `since` blocks into the auction. */
  private def target(o: Open, since: Long): Long = {
    val a = o.m.w.a
    val s = math.min(since, a.length)
    ceilDiv(BigInt(o.m.w.f.data(0)) * (BigInt(a.opening) * a.length - BigInt(a.opening - a.floor) * s),
      BigInt(10000L) * a.length)
  }

  /** The buyer brings the vault's currency up to `after` and takes the lot as change. */
  private def soldBox(o: Open, after: Long): UTXO = {
    val v = o.vault.toUTXO
    val regs = v.registers.updated(2, ErgoValue.of(2.toByte))
    if (o.kind == ErgBond) v.copy(value = after, tokens = Seq(v.tokens.head), registers = regs)
    else v.copy(value = minBox, tokens = Seq(v.tokens.head, Token(SigUSD, after)), registers = regs)
  }

  private def saleTx(o: Open, out: UTXO, since: Long, vault: InputUTXO = null): UnsignedTransaction =
    buildAt(o.ctx, o.start + since.toInt,
      Seq((if (vault == null) o.vault else vault).withCtxVar(0.toByte, ErgoValue.of(0)),
        funding(o.ctx, executor(o.ctx), 9, slack, if (o.kind == ErgBond) Seq.empty[Token] else Seq(Token(SigUSD, 100000L)))),
      Seq(out), executor(o.ctx).getAddress)

  for (kind <- kinds) {
    property(s"$kind sale: the vault's currency must reach the falling target, to one raw unit, and then stays at the floor") {
      withCtx { ctx =>
        val o = open(ctx, kind)
        Seq(0L, 250L, 500L, 800L).foreach { since =>
          accepts(executor(ctx), saleTx(o, soldBox(o, target(o, since)), since))
          rejectsAtSigning(executor(ctx), saleTx(o, soldBox(o, target(o, since) - 1L), since))
        }
        target(o, 800L) shouldBe target(o, 500L)
      }
    }
  }

  property("sale: the lot leaves whole, the auction closes, and its terms stay") {
    withCtx { ctx =>
      val o = open(ctx, ErgBond)
      val sold = soldBox(o, target(o, 100L))
      accepts(executor(ctx), saleTx(o, sold, 100L))
      Seq(sold.setTokens(sold.tokens.head, Token(collateralToken, 1L)),
        sold.withRegNum(6, ErgoValue.of(1.toByte)),
        sold.withRegNum(7, auctionLongs(o.m.w, o.start + 1L)),
        sold.setContract(otherTree(ctx))).foreach { bad =>
        rejectsAtSigning(executor(ctx), saleTx(o, bad, 100L))
      }
      // A vault with nothing to sell (state 2) has no auction to buy into.
      val bare = minted(ctx, collateral = Seq.empty)
      val src = liquidated(bare.w)
      val closed = spendOutput(accepts(executor(ctx), pullTx(bare, src, pulledBox(bare, src, 2.toByte, 0L))), 0)
      rejectsAtSigning(executor(ctx), saleTx(o, soldBox(o.copy(vault = closed), 20000000000L), 100L, vault = closed))
    }
  }

  /** A liquidated ERG vault lifted to the 10.5 ERG floor target at the pull: its thin lot is surplus. */
  private def openExcess(ctx: BlockchainContext, a: Auction = null): Open = {
    val m = minted(ctx, a = a)
    val src = liquidated(m.w)
    val tx = accepts(executor(ctx), pullTx(m, src, pulledBox(m, src, 4.toByte, m.height.toLong, 10500000000L), funded = true))
    Open(m, spendOutput(tx, 0), m.height)
  }

  /** What an excess sale `since` blocks in must add: repayment * opening * (length - since) / (10000 * length). */
  private def excessPrice(o: Open, since: Long): Long = {
    val a = o.m.w.a
    ceilDiv(BigInt(o.m.w.f.data(0)) * a.opening * (a.length - since), BigInt(10000L) * a.length)
  }

  property("excess sale: the price falls from the opening to zero over the length, to one raw unit, and must stay above zero") {
    withCtx { ctx =>
      val o = openExcess(ctx)
      val held = o.vault.value
      // 7 ERG at 200%: 14 ERG at the start, 7 ERG halfway, 0.028 ERG one block before the end.
      excessPrice(o, 0L) shouldBe 14000000000L
      Seq(0L, 250L, 499L).foreach { since =>
        accepts(executor(ctx), saleTx(o, soldBox(o, held + excessPrice(o, since)), since))
        rejectsAtSigning(executor(ctx), saleTx(o, soldBox(o, held + excessPrice(o, since) - 1L), since))
      }
      // At the end of the fall the price is zero and no payment buys the lot.
      Seq(500L, 800L).foreach { since =>
        rejectsAtSigning(executor(ctx), saleTx(o, soldBox(o, held + 15000000000L), since))
      }
      // The floor auction's target is no excess price: reaching 150% of the repayment pays nothing here.
      rejectsAtSigning(executor(ctx), saleTx(o, soldBox(o, held), 100L))
      // The lot leaves whole and the state closes.
      val sold = soldBox(o, held + excessPrice(o, 100L))
      Seq(sold.setTokens(sold.tokens.head, Token(collateralToken, 1L)), sold.withRegNum(6, ErgoValue.of(4.toByte))).foreach { bad =>
        rejectsAtSigning(executor(ctx), saleTx(o, bad, 100L))
      }
    }
  }

  property("excess claims: wait for the end of the fall, not the expiry, then take the lot in kind") {
    withCtx { ctx =>
      // Falls for 500 blocks; the 700-block expiry does not apply to an excess auction.
      val o = openExcess(ctx, Auction(20000L, 15000L, 500L, expiry = 700L))
      val w = o.m.w
      rejectsAtSigning(w.f.holder, partialTx(w, o.vault, o.m.holder, 250L, shares, 3.toByte, o.start + 499))
      rejectsAtSigning(w.f.holder, partialTx(w, o.vault, o.m.holder, 250L, shares, 4.toByte, o.start + 500))
      val tx = accepts(w.f.holder, partialTx(w, o.vault, o.m.holder, 250L, shares, 3.toByte, o.start + 500))
      // 100 raw units of the thin token, a quarter of the shares: 25 units in kind.
      tx.getOutputsToSpend.get(0).getTokens.get(0).getValue.longValue shouldBe 25L
      // The final claim needs no wait, in an excess auction too.
      accepts(w.f.holder, finalTx(w, o.vault, o.m.holder, o.start + 1))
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
      accepts(executor(ctx), saleTx(o, soldBox(o, target(o, 600L)), 600L))
      rejectsAtSigning(w.f.holder, partialTx(w, o.vault, o.m.holder, 250L, shares, 3.toByte, o.start + 600))
      rejectsAtSigning(w.f.holder, partialTx(w, o.vault, o.m.holder, 250L, shares, 3.toByte, end - 1))
      rejectsAtSigning(w.f.holder, partialTx(w, o.vault, o.m.holder, 250L, shares, 1.toByte, end))
      val tx = accepts(w.f.holder, partialTx(w, o.vault, o.m.holder, 250L, shares, 3.toByte, end))
      tx.getOutputsToSpend.get(0).getTokens.get(0).getValue.longValue shouldBe 25L
      // In kind for good: the rest of the lot can no longer be bought.
      val after = spendOutput(tx, 1)
      rejectsAtSigning(executor(ctx), saleTx(o.copy(vault = after), soldBox(o.copy(vault = after), 20000000000L),
        701L, vault = after))
    }
  }

  property("claims: after a sale they pay pro rata in the currency, and the final claim takes everything in every state") {
    withCtx { ctx =>
      val o = open(ctx, ErgBond)
      val w = o.m.w
      // Open auction: the final claim needs no wait.
      accepts(w.f.holder, finalTx(w, o.vault, o.m.holder, o.start + 1))
      // Sold: partial claims run at once, in the currency only.
      val sold = spendOutput(accepts(executor(ctx), saleTx(o, soldBox(o, target(o, 0L)), 0L)), 0)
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
