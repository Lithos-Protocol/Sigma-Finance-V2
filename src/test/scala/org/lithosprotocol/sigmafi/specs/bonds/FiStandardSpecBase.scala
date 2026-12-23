package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.app.Protocol
import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import sigma.Colls
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

import scala.collection.JavaConverters._

/**
 * The FI Standard contracts for the specs: FI_Standard_Bond (one tree per repayment asset), the
 * ERG/SigUSD covenant expression it runs on Record breach and Cure, and FI_Standard_CouponVault, the
 * bond's coupon pot.
 *
 * `StandardContracts.compile` does not know these contracts yet, so they are compiled here, from
 * their files, with the same constant bindings it would use (the ZC bond vault's tree hash, the
 * repayment asset, the coupon vault's tree hash, the covenant's expression hash).
 *
 * ZC's two liquidation expressions read R9 as exactly 3 Longs, so neither can run on an FI bond (R9
 * is 7). `payout` is FI_Standard_Liquidation, read from its file: ZC's maturity payout with no
 * eligibility of its own, so the bond's `liquidatable` alone decides. `MaturitySrc` adds ZC's
 * maturity condition to it, to show that an expression narrows eligibility and cannot widen it.
 */
object FiStandardSpecBase {
  val BondPath = "bonds/fi/core/FI_Standard_Bond"
  val CovenantPath = "bonds/fi/policies/FI_Standard_ERG_SigUSD_Covenant"
  val CouponVaultPath = "bonds/fi/core/FI_Standard_CouponVault"
  val LiquidationPath = "bonds/fi/liquidations/FI_Standard_Liquidation"
  /** CONST_RECORD_BOUNTY of the standard markets: 0.5 ERG. */
  val RecordBounty: Long = 500000000L
  /** The nanoERG a claim leaves in a coupon pot, and the least its first Pay puts there beside the coupon. */
  val PotFloor: Long = 1000000L

  lazy val PayoutSrc: String = ScriptGenerator.mkScript(LiquidationPath)

  lazy val MaturitySrc: String = {
    val marker = "sigmaProp(lender(0) >= 0L"
    require(PayoutSrc.contains(marker), s"$LiquidationPath no longer contains `$marker`")
    PayoutSrc.replace(marker, "sigmaProp(HEIGHT.toLong >= lender(2) && lender(0) >= 0L")
  }

  /** `src` with each (from, to) replaced; every `from` must occur. */
  def edited(src: String, edits: Seq[(String, String)]): String = edits.foldLeft(src) { case (s, (a, b)) =>
    require(s.contains(a), s"source no longer contains `$a`")
    s.replace(a, b)
  }

  private val variants = scala.collection.mutable.Map.empty[String, Contract]

  /** One compilation per distinct `key` and `src` and JVM, so `key` must tell the `terms` apart: the sigma compiler mutates shared AST nodes. */
  def variant(ctx: BlockchainContext, key: String, src: String, terms: (String, Any)*): Contract = synchronized {
    variants.getOrElseUpdate(key + "|" + src, {
      val constants = terms.foldLeft(ConstantsBuilder.create()) { case (b, (k, v)) => b.item(k, v) }.build()
      Contract.fromErgoContract(ctx.compileContract(constants, src))
    })
  }

  private def vaultHash(ctx: BlockchainContext) = Colls.fromArray(ZcStandardSpecBase.scripts(ctx).vault.hashedPropBytes)

  /** The coupon pot compiled from its file with `edits` applied: a mutant, to show which clause refuses. */
  def potVariant(ctx: BlockchainContext, edits: (String, String)*): Contract =
    variant(ctx, "pot", edited(ScriptGenerator.mkScript(CouponVaultPath), edits), "CONST_VAULT_HASH" -> vaultHash(ctx))

  /**
   * A bond compiled from its file with `edits` applied, for the repayment asset `token` (empty for ERG),
   * pinning `pot` as its coupon pot script and the real covenant of that asset.
   */
  def bondVariant(ctx: BlockchainContext, token: Array[Byte], pot: Contract, edits: (String, String)*): Contract = {
    val f = compiled(ctx)
    val covenant = if (token.isEmpty) f.ergCovenant else f.tokenCovenant
    variant(ctx, s"bond|${token.isEmpty}|${pot.hashedPropBytesHex}", edited(ScriptGenerator.mkScript(BondPath), edits),
      "CONST_VAULT_HASH" -> vaultHash(ctx),
      "CONST_REPAYMENT_TOKEN" -> Colls.fromArray(token),
      "CONST_COUPON_VAULT_HASH" -> Colls.fromArray(pot.hashedPropBytes),
      "CONST_COVENANT_HASH" -> Colls.fromArray(covenant.hashedValueBytes),
      "CONST_RECORD_BOUNTY" -> RecordBounty)
  }

  /** FI_Standard_Liquidation compiled from its file with `edits` applied. */
  def payoutVariant(ctx: BlockchainContext, edits: (String, String)*): Contract = variant(ctx, "payout", edited(PayoutSrc, edits))

  /** A box script that only runs the expression in context var 0: an expression on its own, with no bond around it. */
  def expressionHost(ctx: BlockchainContext): Contract = variant(ctx, "host", "{ executeFromVar[SigmaProp](0) }")

  private var otherCache: Option[Contract] = None

  /**
   * Another covenant expression: the real one with its "below" test made non-strict. The covenant reads the
   * repayment asset from the bond's R7, so both markets run one expression; this one has another hash.
   */
  def otherCovenant(ctx: BlockchainContext): Contract = synchronized {
    otherCache.getOrElse {
      val c = Contract.fromErgoContract(ctx.compileContract(ConstantsBuilder.empty(),
        edited(ScriptGenerator.mkScript(CovenantPath), Seq("cover * 10000L.toBigInt < debt" -> "cover * 10000L.toBigInt <= debt"))))
      otherCache = Some(c)
      c
    }
  }

  case class Fi(couponVault: Contract, ergBond: Contract, tokenBond: Contract,
                ergCovenant: Contract, tokenCovenant: Contract, payout: Contract, maturityOnly: Contract)

  private var cache: Option[Fi] = None

  /** Compiled once per JVM; the sigma compiler mutates shared AST nodes. */
  def compiled(ctx: BlockchainContext): Fi = synchronized {
    cache.getOrElse {
      def build(path: String, terms: (String, Any)*): Contract = {
        val constants = terms.foldLeft(ConstantsBuilder.create()) { case (b, (k, v)) => b.item(k, v) }.build()
        Contract.fromErgoContract(ctx.compileContract(constants, ScriptGenerator.mkScript(path)))
      }
      def expr(src: String): Contract = Contract.fromErgoContract(ctx.compileContract(ConstantsBuilder.empty(), src))
      val vaultHash = Colls.fromArray(ZcStandardSpecBase.scripts(ctx).vault.hashedPropBytes)
      val couponVault = build(CouponVaultPath, "CONST_VAULT_HASH" -> vaultHash)
      def market(token: Array[Byte]): (Contract, Contract) = {
        val asset = Colls.fromArray(token)
        // The covenant reads the repayment asset from the bond's R7, so it has no constant: one expression
        // serves both markets.
        val covenant = build(CovenantPath)
        val bond = build(BondPath, "CONST_VAULT_HASH" -> vaultHash, "CONST_REPAYMENT_TOKEN" -> asset,
          "CONST_COUPON_VAULT_HASH" -> Colls.fromArray(couponVault.hashedPropBytes),
          "CONST_COVENANT_HASH" -> Colls.fromArray(covenant.hashedValueBytes), "CONST_RECORD_BOUNTY" -> RecordBounty)
        (bond, covenant)
      }
      val (ergBond, ergCovenant) = market(Array.emptyByteArray)
      val (tokenBond, tokenCovenant) = market(ZcStandardSpecBase.SigUSD.getBytes)
      val fi = Fi(couponVault, ergBond, tokenBond, ergCovenant, tokenCovenant, expr(PayoutSrc), expr(MaturitySrc))
      Seq(couponVault -> "FI CouponVault", ergBond -> "FI Bond ERG", tokenBond -> "FI Bond SigUSD")
        .foreach { case (c, n) => specs.harness.ContractSpecBase.nameScript(c, n) }
      cache = Some(fi)
      fi
    }
  }
}

/**
 * Builders for FI bond transactions. Every bond box here is built directly with the registers
 * FI_Standard_Order requires (R9 = fee, start, maturity, 0, -1, 0, start),
 * created at its start height, rather than signed into existence by a fill.
 *
 * Every builder returns a [[Tx]]: the unsigned transaction, the inclusion height, and how many of its
 * outputs are the ones the spec planned (appkit appends change and the miner fee after them). `ok`
 * signs it and then applies the node rules the offline harness does not run, to the planned outputs.
 */
trait FiStandardSpecBase extends ZcStandardSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  /** The lender's liquidation reserve, the offer's fees and the order's expiry fee: the FI floor, 0.1 ERG. */
  override protected val batchingFee: Long = 100000000L

  protected def fi(ctx: BlockchainContext): FiStandardSpecBase.Fi = FiStandardSpecBase.compiled(ctx)

  // ─── terms ────────────────────────────────────────────────────────────────

  protected val firstOffset: Int = 200
  protected val period: Int = 200
  /**
   * The grace of a bond box built directly. An order accepts a covenant bond only with a grace of at least 240 blocks and an
   * oracle age of at least 60: `FiStandardMarketSpecBase`, whose bonds come from orders, has its own schedule.
   */
  protected val grace: Int = 30
  protected val couponCount: Long = 3L
  protected val minRatio: Long = 15000L
  protected val cureBlocks: Int = 100
  protected val maxAge: Int = 30
  protected val Bounty: Long = 10000000L
  protected val RefreshAge: Int = 525600
  /** Blocks after maturity at which the specs try to take a paid coupon: about 30 days, and about 19 years. */
  protected val LongAfter: Seq[Int] = Seq(21600, 10000000)
  protected val MaxBox: Int = 4096

  /**
   * One FI bond's world. Token bond (SigUSD repayment): 800 raw SigUSD ($8) owed, 7 ERG of collateral
   * and 100 of an unpriced token; at 0.5 ERG/USD that is 175%, at 0.6 it is 145.8%, and 0.2 ERG more
   * restores exactly 150%. ERG bond: 4 ERG owed, 1 ERG and 1000 raw SigUSD of collateral; at 0.6
   * ERG/USD 175%, at 0.4 125%, and 250 raw SigUSD more restores exactly 150%.
   */
  protected case class W(ctx: BlockchainContext, kind: Kind, start: Int, maturity: Long, terms: Seq[Long],
                         collateralErg: Long, collateral: Seq[Token]) {
    def due(k: Int): Int = start + firstOffset + k * period
    def erg: Boolean = kind == ErgBond
    def bond: Contract = if (erg) fi(ctx).ergBond else fi(ctx).tokenBond
    def covenant: Contract = if (erg) fi(ctx).ergCovenant else fi(ctx).tokenCovenant
    def otherCovenant: Contract = FiStandardSpecBase.otherCovenant(ctx)
    def coupon: Long = terms(7)
    def repayment: Long = terms(0)
    def calm: Long = if (erg) 600000000L else 500000000L
    def slump: Long = if (erg) 400000000L else 600000000L
    def tokens: Seq[Token] = Token(bondAsset, 2L) +: collateral
  }

  protected def world(ctx: BlockchainContext, kind: Kind = TokenBond, life: Long = 2000L,
                      payload: Seq[Long] = Seq.empty, collateralErg: Long = -1L,
                      collateral: Seq[Token] = null): W = {
    val s = ctx.getHeight + 10
    val maturity = s + life
    val erg = kind == ErgBond
    val loan = if (erg) Seq(4000000000L, 3000000000L, 4000000000L) else Seq(800L, minBox, minBox)
    val coupon = if (erg) 100000000L else 20L
    val terms = loan ++ Seq(maturity, s + 490L, 100000000L, 0L,
      coupon, couponCount, firstOffset.toLong, period.toLong, grace.toLong, minRatio, cureBlocks.toLong,
      maxAge.toLong) ++ payload
    W(ctx, kind, s, maturity, terms,
      if (collateralErg >= 0L) collateralErg else if (erg) Parameters.OneErg else 7000000000L,
      if (collateral != null) collateral
      else if (erg) Seq(Token(SigUSD, 1000L)) else Seq(Token(collateralToken, 100L)))
  }

  protected def loanTokens(w: W): Seq[Token] = if (w.erg) Seq.empty else Seq(Token(SigUSD, 600L))

  /** The coupon pot's NFT id of a bond box built directly in a paid state: a stand-in for the id its first Pay spent. */
  protected val potNft: ErgoId = ErgoId.create("e0" * 32)
  /** Another bond's pot NFT. */
  protected val otherNft: ErgoId = ErgoId.create("e1" * 32)

  /** The R9 an order writes, then the state given. `clock` -1 is the start height. */
  protected def fiState(w: W, paid: Long = 0L, last: Long = -1L, deadline: Long = 0L, clock: Long = -1L): Seq[Long] =
    Seq(batchingFee, w.start.toLong, w.maturity, paid, last, deadline, if (clock < 0L) w.start.toLong else clock)

  /**
   * A bond box in the state given. R4 is the bond asset before the first Pay and `nft` (default `potNft`) once a
   * coupon is paid.
   */
  protected def fiBox(w: W, paid: Long = 0L, last: Long = -1L, deadline: Long = 0L, clock: Long = -1L,
                      stamp: Int = -1, value: Long = -1L, tokens: Seq[Token] = null, terms: Seq[Long] = null,
                      liq: Contract = null, r9: Seq[Long] = null, borrowerHash: Array[Byte] = null,
                      nft: ErgoId = null): UTXO = {
    val state = if (r9 != null) r9 else fiState(w, paid, last, deadline, clock)
    val held = if (tokens != null) tokens else w.tokens
    UTXO(w.bond, if (value >= 0L) value else w.collateralErg + batchingFee, held,
      Seq(bytesValue((if (nft != null) nft else if (state(3) >= 1L) potNft else held.head.id).getBytes),
        bytesValue(if (borrowerHash != null) borrowerHash else hashOf(borrowerTree(w.ctx))),
        longsValue((if (terms != null) terms else w.terms): _*), Protocol.tokensValue(loanTokens(w)),
        bytesValue((if (liq != null) liq else fi(w.ctx).payout).hashedValueBytes),
        longsValue(state: _*)),
      Some(if (stamp < 0) w.start else stamp))
  }

  protected def fiIn(w: W, box: UTXO): InputUTXO = inputAt(box, w.ctx, 0)

  protected def r9(b: InputUTXO): Seq[Long] = b.registers(5).getValue.asInstanceOf[sigma.Coll[Long]].toArray.toSeq
  protected def r6(b: InputUTXO): Seq[Long] = b.registers(2).getValue.asInstanceOf[sigma.Coll[Long]].toArray.toSeq

  /** The id a bond's R4 holds. */
  protected def r4(b: InputUTXO): ErgoId = ErgoId.create(
    org.bouncycastle.util.encoders.Hex.toHexString(b.registers.head.getValue.asInstanceOf[sigma.Coll[Byte]].toArray))

  /** The bond re-created with R9 replaced, stamped at `stamp`. */
  protected def succ(b: InputUTXO, state: Seq[Long], stamp: Int): UTXO =
    b.toUTXO.withRegNum(9, longsValue(state: _*)).setCreationHeight(stamp)

  protected def oracle(ctx: BlockchainContext, price: Long, created: Int, nft: ErgoId = OracleNFT,
                       amount: Long = 1L, epoch: Int = 1, index: Int = 20): InputUTXO =
    inputAt(UTXO(Contract.SIGMA_TRUE, minBox, Seq(Token(nft, amount)),
      Seq(ErgoValue.of(price), ErgoValue.of(epoch)), Some(created)), ctx, index)

  /** A key-held box; `created` is its creation height (the node's monotonic rule reads it). */
  protected def wallet(ctx: BlockchainContext, p: ErgoProver, index: Int, created: Int,
                       tokens: Seq[Token] = Seq.empty, value: Long = slack): InputUTXO =
    inputAt(UTXO(contractOf(p), value, tokens, Seq.empty, Some(created)), ctx, index)

  /** What the borrower's co-spent box brings: SigUSD for coupons and top-ups, ERG as slack. */
  protected val borrowerFunds: Seq[Token] = Seq(Token(SigUSD, 5000L), Token(secondCollateral, 10L))

  protected def vars(in: InputUTXO, vs: Seq[(Int, ErgoValue[_])]): InputUTXO =
    vs.sortBy(_._1).foldLeft(in) { case (i, (id, v)) => i.withCtxVar(id.toByte, v) }

  protected def int(i: Int): ErgoValue[_] = ErgoValue.of(i)

  // ─── transactions ─────────────────────────────────────────────────────────

  /** A transaction, its inclusion height, and the number of planned outputs at its front. */
  protected case class Tx(unsigned: UnsignedTransaction, height: Int, planned: Int)

  protected def txAt(ctx: BlockchainContext, h: Int, ins: Seq[InputUTXO], outs: Seq[UTXO], changeTo: Address,
                     data: Seq[InputUTXO] = Seq.empty, burn: Seq[Token] = Seq.empty): Tx = {
    val stamped = outs.map(o => if (o.creationHeight.isDefined) o else o.setCreationHeight(h))
    Tx(buildAt(ctx, h, ins, stamped, changeTo, data, burn), h, outs.size)
  }

  /**
   * The node's output rules the offline harness does not run (ergo-core ErgoTransaction.verifyOutput):
   * no output stamped below the highest creation height of a spent input (txMonotonicHeight), none
   * above the inclusion height (txFuture), and no box over 4096 bytes. Checked on the planned outputs:
   * appkit stamps its own change and fee outputs at the mocked context height, not the preheader's.
   */
  protected def nodeRules(t: Tx, signed: SignedTransaction): Seq[String] = {
    val maxIn = t.unsigned.getInputs.asScala.map(_.getCreationHeight).max
    (0 until t.planned).flatMap { i =>
      val c = t.unsigned.getOutputs.get(i).getCreationHeight
      val size = signed.getOutputsToSpend.get(i).getBytes.length
      (if (c < maxIn) Seq(s"out$i stamped $c below input creation height $maxIn") else Nil) ++
        (if (c > t.height) Seq(s"out$i stamped $c above inclusion height ${t.height}") else Nil) ++
        (if (size > MaxBox) Seq(s"out$i is $size bytes, over $MaxBox") else Nil)
    }
  }

  /** Accepted by every contract, and by the node rules above. */
  protected def ok(p: ErgoProver, t: Tx): SignedTransaction = {
    val signed = accepts(p, t.unsigned)
    withClue("node rules: ")(nodeRules(t, signed) shouldBe empty)
    signed
  }

  /** What a cancel of `in` leaves at its owner's script: everything the box held, R4 the box's id. */
  protected def cancelRefund(in: InputUTXO, owner: Contract): UTXO = tagged(owner, in.value, in.id, in.tokens)

  /**
   * `by` cancels an order, an offer or a mint request, spending `own` (default a new key box) beside it. Output 0 is the
   * refund, or `back` of it; the input's var 0 names it.
   */
  protected def cancelTx(ctx: BlockchainContext, in: InputUTXO, by: ErgoProver, h: Int, ownCreated: Int = -1,
                         back: UTXO => UTXO = identity): Tx =
    txAt(ctx, h, Seq(in.withCtxVar(0.toByte, int(0)), wallet(ctx, by, 9, if (ownCreated < 0) ctx.getHeight else ownCreated)),
      Seq(back(cancelRefund(in, contractOf(by)))), by.getAddress)

  /** Built, then refused by a contract when signing. */
  protected def no(p: ErgoProver, t: => Tx): Throwable = rejectsAtSigning(p, t.unsigned)

  /** The first height a claim or an absorb of `pot` signs at, as far as the wait goes. */
  protected def claimableAt(pot: InputUTXO): Int = pot.input.getCreationHeight + FiStandardPricing.ClaimWait

  /** Bytes of the box `u` without its transaction id and index, as the scripts count them. */
  protected def bareBytes(ctx: BlockchainContext, u: UTXO): Int = inputAt(if (u.creationHeight.isDefined) u else u.setCreationHeight(ctx.getHeight), ctx, 0).bytes.length - 33

  /** Byte length of planned output `i` of a signed transaction. */
  protected def outBytes(s: SignedTransaction, i: Int): Int = s.getOutputsToSpend.get(i).getBytes.length

  // ── The coupon pot.

  protected def potRegs(w: W, claimed: Long = 0L, asset: ErgoId = bondAsset): Seq[ErgoValue[_]] =
    Seq(bytesValue(asset.getBytes), ErgoValue.of(claimed), bytesValue(repaymentBytes(w)))

  /**
   * A coupon pot holding `coupons` uncollected (default one coupon): nanoERG above the floor for an ERG bond,
   * SigUSD for a token bond, whose pot at 0 has no SigUSD entry. `extraErg` is nanoERG a carrier added.
   */
  protected def potBox(w: W, nft: ErgoId = potNft, claimed: Long = 0L, coupons: Long = -1L, extraErg: Long = 0L,
                       asset: ErgoId = bondAsset, contract: Contract = null): UTXO = {
    val c = if (coupons < 0L) w.coupon else coupons
    UTXO(if (contract != null) contract else fi(w.ctx).couponVault,
      FiStandardSpecBase.PotFloor + extraErg + (if (w.erg) c else 0L),
      Token(nft, 1L) +: (if (!w.erg && c > 0L) Seq(Token(SigUSD, c)) else Seq.empty), potRegs(w, claimed, asset))
  }

  protected def potIn(w: W, u: UTXO, created: Int, index: Int = 1): InputUTXO =
    inputAt(u.setCreationHeight(created), w.ctx, index, "ab" * 32)

  protected def sigUsd(ts: Seq[Token]): Long = ts.filter(_.id == SigUSD).map(_.amount).sum

  /** Uncollected coupons in a pot: nanoERG above the floor (ERG bond) or SigUSD (token bond). */
  protected def uncollected(w: W, pot: InputUTXO): Long =
    if (w.erg) pot.value - FiStandardSpecBase.PotFloor else sigUsd(pot.tokens)

  /** The pot re-created with its registers, `more` of the repayment asset on top. */
  protected def potNext(w: W, pot: InputUTXO, more: Long = 0L): UTXO = {
    val u = pot.toUTXO
    if (w.erg) u.addValue(more)
    else {
      val t = sigUsd(u.tokens) + more
      u.setTokens(u.tokens.filterNot(_.id == SigUSD) ++ (if (t > 0L) Seq(Token(SigUSD, t)) else Seq.empty): _*)
    }
  }

  /** The pot of a bond box in a paid state, none of its coupons claimed; None before the first Pay. */
  protected def standingPot(w: W, b: InputUTXO): Option[InputUTXO] = r9(b)(3) match {
    case n if n >= 1L =>
      Some(potIn(w, potBox(w, nft = r4(b), coupons = n * w.coupon, asset = b.tokens.head.id), w.start, index = 13))
    case _ => None
  }

  /** Boxes put where the pot belongs, none of them this bond's pot. Those at a contract's script are at the always-true one. */
  protected def notThePot(w: W, potScript: Contract): Seq[(String, InputUTXO)] = {
    val open = Contract.SIGMA_TRUE
    def in(u: UTXO): InputUTXO = potIn(w, u, w.start, index = 14)
    val state = fiBox(w, paid = 1L)
    Seq("the lender's box holding 1 unit" -> unit(w.ctx, w.start, index = 14, holder = borrower(w.ctx)),
      "2 units of another token" -> in(UTXO(open, 5L * minBox, Seq(Token(otherBondAsset, 2L), Token(SigUSD, 100L)), potRegs(w))),
      "the settlement box holding the 2 units" -> in(UTXO(open, 5L * minBox, Seq(Token(bondAsset, 2L), Token(SigUSD, 100L)),
        Seq(bytesValue(potNft.getBytes), ErgoValue.of(1.toByte)))),
      "another NFT with the pot's registers at another script" -> in(potBox(w, nft = otherNft, contract = lenderTree(w.ctx)).setContract(borrowerTree(w.ctx))),
      "a box with the bond's registers and made-up terms" -> in(state.setContract(open).withRegNum(8, bytesValue(alwaysTrue(w.ctx).hashedValueBytes))
        .withRegNum(9, longsValue(batchingFee, 0L, 1L, 1L, -1L, 0L, 0L))),
      "a second pot of this asset" -> in(potBox(w, nft = otherNft, contract = potScript)),
      "another bond's pot" -> in(potBox(w, nft = otherNft, asset = otherBondAsset, contract = potScript)))
  }

  // ── Pay. Outputs: 0 successor, 1 the pot. The bond is the first input, as its first Pay needs.

  /** Pay's successor: R9(3) one higher and, at the first Pay, R4 the pot's NFT, this box's id. */
  protected def paid(w: W, b: InputUTXO, h: Int): UTXO = {
    val c = r9(b)
    val u = succ(b, c.updated(3, c(3) + 1L), h)
    if (c(3) == 0L) u.withRegNum(4, bytesValue(b.id.getBytes)) else u
  }

  /**
   * The first Pay creates the pot; a later Pay spends `pots` (default the bond's `standingPot`) and re-creates it
   * with one coupon more. `pot` replaces the pot output.
   */
  protected def payTx(w: W, b: InputUTXO, h: Int, next: UTXO = null, pot: UTXO = null, by: ErgoProver = null,
                      vs: Seq[(Int, ErgoValue[_])] = null, extraOuts: Seq[UTXO] = Seq.empty,
                      extraIns: Seq[InputUTXO] = Seq.empty, data: Seq[InputUTXO] = Seq.empty,
                      burn: Seq[Token] = Seq.empty, coSpend: Boolean = true, payerCreated: Int = -1,
                      pots: Seq[InputUTXO] = null, payerFirst: Boolean = false): Tx = {
    val p = if (by == null) borrower(w.ctx) else by
    val spent = if (pots != null) pots else standingPot(w, b).toSeq
    val potOut =
      if (pot != null) pot
      else if (spent.nonEmpty) potNext(w, spent.head, w.coupon)
      else potBox(w, nft = b.id, asset = b.tokens.head.id)
    val payer = if (coSpend) wallet(w.ctx, p, 6, if (payerCreated < 0) h else payerCreated, borrowerFunds)
      else wallet(w.ctx, executor(w.ctx), 7, h, borrowerFunds)
    val bond = vars(b, if (vs == null) Seq(4 -> int(0)) else vs)
    txAt(w.ctx, h, (if (payerFirst) Seq(payer, bond) else Seq(bond)) ++ spent ++ extraIns ++
      (if (payerFirst) Seq.empty else Seq(payer)),
      Seq(if (next == null) paid(w, b, h) else next, potOut) ++ extraOuts, p.getAddress, data, burn)
  }

  // ── Claim. Output 0 the pot's successor, output 1 the unit back at its home.

  /** What a claim must leave: the NFT alone beside the floor (or all the nanoERG, if less), R5 = the bond's R9(3). */
  protected def claimedPot(pot: InputUTXO, paidNow: Long): UTXO =
    UTXO(pot.contract, math.min(pot.value, FiStandardSpecBase.PotFloor), pot.tokens.take(1),
      pot.registers.updated(1, ErgoValue.of(paidNow)))

  /**
   * The unit holder claims `pot`, the bond boxes in `data` as data inputs. `home` is the box holding the unit
   * (default the lender's, or `by`'s, key box), re-created by `outs` (default at `by`'s key).
   */
  protected def potClaimTx(w: W, pot: InputUTXO, data: Seq[InputUTXO], h: Int, home: InputUTXO = null,
                           potOut: UTXO = null, outs: Seq[UTXO] = null, by: ErgoProver = null,
                           extraIns: Seq[InputUTXO] = Seq.empty, burn: Seq[Token] = Seq.empty): Tx = {
    val p = if (by == null) lender(w.ctx) else by
    val at = if (home == null) unit(w.ctx, pot.input.getCreationHeight, holder = p) else home
    txAt(w.ctx, h, Seq(pot, at) ++ extraIns,
      (if (potOut != null) potOut else claimedPot(pot, data.headOption.map(d => r9(d)(3)).getOrElse(1L))) +:
        (if (outs != null) outs else Seq(UTXO(contractOf(p), minBox, at.tokens))), p.getAddress, data, burn)
  }

  // ── Record breach. Output 0 successor.

  protected def covVar(c: Contract): ErgoValue[_] = liqVar(c)

  protected def recorded(w: W, b: InputUTXO, h: Int, k: Long, deadline: Long = -1L): UTXO = {
    val c = r9(b)
    succ(b, c.updated(4, k).updated(5, if (deadline < 0L) h.toLong + cureBlocks else deadline), h)
  }

  protected def recordTx(w: W, b: InputUTXO, h: Int, k: Long, next: UTXO = null, price: Long = -1L, priced: Int = -1,
                         vs: Seq[(Int, ErgoValue[_])] = null, data: Seq[InputUTXO] = null,
                         by: ErgoProver = null, extraOuts: Seq[UTXO] = Seq.empty, burn: Seq[Token] = Seq.empty,
                         extraIns: Seq[InputUTXO] = Seq.empty): Tx = {
    val p = if (by == null) executor(w.ctx) else by
    txAt(w.ctx, h, (vars(b, if (vs == null) Seq(6 -> int(0), 8 -> covVar(w.covenant)) else vs) +: extraIns) :+
      wallet(w.ctx, p, 7, h),
      (if (next == null) recorded(w, b, h, k) else next) +: extraOuts, p.getAddress,
      if (data != null) data else Seq(oracle(w.ctx, if (price < 0L) w.slump else price, if (priced < 0) h - 5 else priced)),
      burn)
  }

  // ── Cure. Output 0 successor.

  /** Collateral that restores exactly the 150% at the slump price; `short` leaves it one unit under. */
  protected def toppedUp(w: W, u: UTXO, short: Boolean = false): UTXO =
    if (w.erg) u.setTokens(u.tokens.map(t => if (t.id == SigUSD) Token(SigUSD, t.amount + (if (short) 249L else 250L)) else t): _*)
    else u.addValue(if (short) 199999999L else 200000000L)

  protected def cured(w: W, b: InputUTXO, h: Int, short: Boolean = false): UTXO =
    toppedUp(w, succ(b, r9(b).updated(5, 0L), h), short)

  protected def cureTx(w: W, b: InputUTXO, h: Int, next: UTXO = null, price: Long = -1L, priced: Int = -1,
                       by: ErgoProver = null, vs: Seq[(Int, ErgoValue[_])] = null,
                       data: Seq[InputUTXO] = null, extraOuts: Seq[UTXO] = Seq.empty, burn: Seq[Token] = Seq.empty,
                       extraIns: Seq[InputUTXO] = Seq.empty): Tx = {
    val p = if (by == null) borrower(w.ctx) else by
    txAt(w.ctx, h, (vars(b, if (vs == null) Seq(7 -> int(0), 8 -> covVar(w.covenant)) else vs) +: extraIns) :+
      wallet(w.ctx, p, 6, h, borrowerFunds),
      (if (next == null) cured(w, b, h) else next) +: extraOuts, p.getAddress,
      if (data != null) data else Seq(oracle(w.ctx, if (price < 0L) w.slump else price, if (priced < 0) h - 5 else priced)),
      burn)
  }

  // ── Recollateralize. Output 0 successor.

  protected def regrown(w: W, b: InputUTXO, h: Int, clock: Long = -1L): UTXO =
    succ(b, r9(b).updated(6, if (clock < 0L) h.toLong else clock), h).addValue(1L)

  protected def recollatTx(w: W, b: InputUTXO, h: Int, next: UTXO = null, by: ErgoProver = null,
                           vs: Seq[(Int, ErgoValue[_])] = null, burn: Seq[Token] = Seq.empty,
                           extraIns: Seq[InputUTXO] = Seq.empty, extraOuts: Seq[UTXO] = Seq.empty,
                           payerCreated: Int = -1): Tx = {
    val p = if (by == null) borrower(w.ctx) else by
    txAt(w.ctx, h, (vars(b, if (vs == null) Seq(3 -> int(0)) else vs) +: extraIns) :+
      wallet(w.ctx, p, 6, if (payerCreated < 0) h else payerCreated, borrowerFunds),
      (if (next == null) regrown(w, b, h) else next) +: extraOuts, p.getAddress, burn = burn)
  }

  // ── Refresh. Output 0 successor; the executor's box pays the miner fee; a post-maturity bounty is change.

  /**
   * The Refresh successor: before maturity the box unchanged (a Refresh takes nothing then); from maturity on it
   * keeps up to the 0.01 ERG bounty. Stamped 60 blocks back.
   */
  protected def refreshed(b: InputUTXO, h: Int): UTXO = {
    val u = b.toUTXO.setCreationHeight(h - 60)
    if (h.toLong >= r9(b)(2)) u.subValue(Bounty) else u
  }

  /** The executor's box that pays the miner fee of a Refresh, created early enough for the successor's stamp. */
  protected def refreshFee(w: W, h: Int): InputUTXO = wallet(w.ctx, executor(w.ctx), 7, h - 2000)

  protected def refreshTx(w: W, b: InputUTXO, h: Int, next: UTXO = null,
                          vs: Seq[(Int, ErgoValue[_])] = null, burn: Seq[Token] = Seq.empty,
                          extraIns: Seq[InputUTXO] = Seq.empty, extraOuts: Seq[UTXO] = Seq.empty): Tx =
    txAt(w.ctx, h, (vars(b, if (vs == null) Seq(9 -> int(0)) else vs) +: extraIns) :+ refreshFee(w, h),
      (if (next == null) refreshed(b, h) else next) +: extraOuts, executor(w.ctx).getAddress, burn = burn)

  // ── Settlements, into ZC_Standard_BondVault. A bond that has paid a coupon settles together with its pot: `pots`
  //    are spent beside it (default the bond's `standingPot`), their NFTs burned unless `burnNft` is false.

  protected def settled(w: W, b: InputUTXO, value: Long, tokens: Seq[Token], path: Byte): UTXO =
    UTXO(scripts(w.ctx).vault, value, tokens, Seq(bytesValue(b.id.getBytes), ErgoValue.of(path)))

  /** `u` holding everything `pots` hold but their NFTs: SigUSD on the entry `u` has, or appended last. */
  protected def onTop(u: UTXO, pots: Seq[InputUTXO]): UTXO = {
    val t = pots.map(p => sigUsd(p.tokens)).sum
    val v = u.addValue(pots.map(_.value).sum)
    if (t == 0L) v
    else if (v.tokens.exists(_.id == SigUSD)) v.setTokens(v.tokens.map(x => if (x.id == SigUSD) Token(SigUSD, x.amount + t) else x): _*)
    else v.setTokens(v.tokens :+ Token(SigUSD, t): _*)
  }

  /** A liquidation's settlement without the pot. */
  protected def proceeds(w: W, b: InputUTXO): UTXO = settled(w, b, b.value - batchingFee, b.tokens, 1.toByte)

  /** `out` replaces the settlement; the default is `proceeds` with the pots' content on top. */
  protected def fiLiquidateTx(w: W, b: InputUTXO, h: Int, out: UTXO = null, ran: Contract = null,
                            vs: Seq[(Int, ErgoValue[_])] = null, data: Seq[InputUTXO] = Seq.empty,
                            burn: Seq[Token] = Seq.empty, pots: Seq[InputUTXO] = null, burnNft: Boolean = true,
                            extraIns: Seq[InputUTXO] = Seq.empty, extraOuts: Seq[UTXO] = Seq.empty,
                            by: ErgoProver = null): Tx = {
    val spent = if (pots != null) pots else standingPot(w, b).toSeq
    txAt(w.ctx, h, Seq(vars(b, if (vs == null) Seq(0 -> liqVar(if (ran == null) fi(w.ctx).payout else ran), 1 -> int(0)) else vs)) ++
      spent ++ extraIns,
      Seq(if (out == null) onTop(proceeds(w, b), spent) else out) ++ extraOuts,
      (if (by == null) executor(w.ctx) else by).getAddress, data, burn ++ (if (burnNft) spent.map(_.tokens.head) else Nil))
  }

  /** What a repayment of `b` at `h` owes, in the repayment asset: R6(0) and the interest. */
  protected def owedAt(b: InputUTXO, h: Int): Long = r6(b).head + FiStandardPricing.interest(r6(b), r9(b), h)

  /** The settlement of a repayment that pays `amount` of the repayment asset, the reserve beside it, without the pot. */
  protected def paying(w: W, b: InputUTXO, amount: Long): UTXO =
    if (w.erg) settled(w, b, amount + batchingFee, Seq(b.tokens.head), 0.toByte)
    else settled(w, b, minBox + batchingFee, Seq(b.tokens.head, Token(SigUSD, amount)), 0.toByte)

  /** A repayment's settlement at `h` without the pot: exactly what the bond asks, the repayment and the interest. */
  protected def repaid(w: W, b: InputUTXO, h: Int): UTXO = paying(w, b, owedAt(b, h))

  protected def returned(w: W, b: InputUTXO): UTXO = tagged(borrowerTree(w.ctx), b.value - batchingFee, b.id, b.tokens.drop(1))

  /** `settle` replaces the settlement; the default is `repaid` with the pots' content on top. */
  protected def fiRepayTx(w: W, b: InputUTXO, h: Int, settle: UTXO = null, back: UTXO = null, payer: ErgoProver = null,
                        vs: Seq[(Int, ErgoValue[_])] = null, payerCreated: Int = -1, pots: Seq[InputUTXO] = null,
                        burnNft: Boolean = true, extraIns: Seq[InputUTXO] = Seq.empty, extraOuts: Seq[UTXO] = Seq.empty,
                        burn: Seq[Token] = Seq.empty): Tx = {
    val p = if (payer == null) borrower(w.ctx) else payer
    val spent = if (pots != null) pots else standingPot(w, b).toSeq
    txAt(w.ctx, h, (vars(b, if (vs == null) Seq(1 -> int(0), 2 -> int(1)) else vs) +: spent) ++
      (wallet(w.ctx, p, 6, if (payerCreated < 0) h else payerCreated, borrowerFunds) +: extraIns),
      Seq(if (settle == null) onTop(repaid(w, b, h), spent) else settle, if (back == null) returned(w, b) else back) ++ extraOuts,
      p.getAddress, burn = burn ++ (if (burnNft) spent.map(_.tokens.head) else Nil))
  }

  // ── The unit.

  /** The circulating unit, in the lender's (or `holder`'s) key box. */
  protected def unit(ctx: BlockchainContext, created: Int, holder: ErgoProver = null, asset: ErgoId = bondAsset,
                     amount: Long = 1L, index: Int = 8): InputUTXO =
    wallet(ctx, if (holder == null) lender(ctx) else holder, index, created, Seq(Token(asset, amount)), minBox * 5L)

  protected def repaymentBytes(w: W): Array[Byte] = if (w.erg) Array.emptyByteArray else SigUSD.getBytes

  /** The holder burns the 3 units beside the settled bond vault and takes everything it holds. */
  protected def burnUnitsTx(w: W, vault: InputUTXO, h: Int, created: Int): Tx =
    txAt(w.ctx, h, Seq(vault, unit(w.ctx, created)), Seq(UTXO(lenderTree(w.ctx), minBox)), lender(w.ctx).getAddress,
      burn = Seq(Token(bondAsset, 3L)))

  /**
   * `by` (default the borrower, so the transaction spends an input at the borrower's script) tries to take
   * `box` outright: the box and a key box of `by` in, everything the box holds out to `by`, no bond unit.
   */
  protected def takeTx(w: W, box: InputUTXO, h: Int, by: ErgoProver = null): Tx = {
    val p = if (by == null) borrower(w.ctx) else by
    txAt(w.ctx, h, Seq(box, wallet(w.ctx, p, 6, h)), Seq(UTXO(contractOf(p), box.value, box.tokens)), p.getAddress)
  }

  /** `box` with the same contents and creation height at an always-true script. */
  protected def opened(w: W, box: InputUTXO, index: Int = 1): InputUTXO =
    inputAt(box.toUTXO.setContract(Contract.SIGMA_TRUE).setCreationHeight(box.input.getCreationHeight), w.ctx, index, "cd" * 32)

  /** `tx` on `box` is refused, and signs on the same box moved to an always-true script: the box's own rules refused it. */
  protected def poolRefuses(p: ErgoProver, w: W, box: InputUTXO)(tx: InputUTXO => Tx): Unit = {
    no(p, tx(box))
    ok(p, tx(opened(w, box)))
  }
}
