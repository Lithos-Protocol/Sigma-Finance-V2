package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import sigma.Colls
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

import java.math.BigInteger
import scala.collection.JavaConverters._

/**
 * FI_Standard_FractionalVault and the share mint that creates it. The mint is FI_Standard_FractionalMint:
 * ZC_Standard_FractionalMint with a 0.1 ERG minimum pull fee, compiled with the FI vault's hash as
 * CONST_FRACTIONAL_VAULT_HASH. `zcMintFor` is ZC's own mint bound to the FI vault, which the FI vault
 * also runs (smaller fee, no lock). The FI vault pins the ZC bond vault, the coupon pot, the FI bond of its market
 * and the repayment token, so there is one vault and one mint per repayment asset.
 */
object FiStandardSharesSpecBase {
  val VaultPath = "bonds/fi/lender-scripts/FI_Standard_FractionalVault"
  val MintPath = "bonds/fi/lender-scripts/FI_Standard_FractionalMint"

  /**
   * The FI fractional vault of one market compiled from its file with `edits` applied. `pot` and `settled` replace the
   * scripts it pins as the coupon pot and as the settled bond vault: with an always-true script there, only the vault's
   * own rules are left to refuse. Compiled once per JVM for each set of arguments.
   */
  def vaultFor(ctx: BlockchainContext, erg: Boolean, pot: Contract = null, settled: Contract = null,
               edits: Seq[(String, String)] = Seq.empty): Contract = {
    val f = FiStandardSpecBase.compiled(ctx)
    val (p, v) = (if (pot == null) f.couponVault else pot, if (settled == null) ZcStandardSpecBase.scripts(ctx).vault else settled)
    FiStandardSpecBase.variant(ctx, s"share vault|$erg|${p.hashedPropBytesHex}|${v.hashedPropBytesHex}",
      FiStandardSpecBase.edited(ScriptGenerator.mkScript(VaultPath), edits),
      "CONST_VAULT_HASH" -> Colls.fromArray(v.hashedPropBytes),
      "CONST_COUPON_VAULT_HASH" -> Colls.fromArray(p.hashedPropBytes),
      "CONST_BOND_HASH" -> Colls.fromArray((if (erg) f.ergBond else f.tokenBond).hashedPropBytes),
      "CONST_REPAYMENT_TOKEN" -> Colls.fromArray(if (erg) Array.emptyByteArray else ZcStandardSpecBase.SigUSD.getBytes))
  }

  /** FI_Standard_FractionalMint (or `path`), bound to `vault`. */
  def mintFor(ctx: BlockchainContext, vault: Contract, path: String = MintPath): Contract = synchronized {
    Contract.fromErgoContract(ctx.compileContract(ConstantsBuilder.create()
      .item("CONST_FRACTIONAL_VAULT_HASH", Colls.fromArray(vault.hashedPropBytes)).build(),
      ScriptGenerator.mkScript(path)))
  }

  /** ZC_Standard_FractionalMint's own source, bound to `vault`. */
  def zcMintFor(ctx: BlockchainContext, vault: Contract): Contract =
    mintFor(ctx, vault, "bonds/lender-scripts/ZC_Standard_FractionalMint")

  /** `vault` and `mint` for SigUSD repayment; `ergVault` and `ergMint` for ERG repayment. */
  case class Shares(vault: Contract, mint: Contract, ergVault: Contract, ergMint: Contract)

  private var cache: Option[Shares] = None

  def compiled(ctx: BlockchainContext): Shares = synchronized {
    cache.getOrElse {
      val vault = vaultFor(ctx, erg = false)
      val ergVault = vaultFor(ctx, erg = true)
      val s = Shares(vault, mintFor(ctx, vault), ergVault, mintFor(ctx, ergVault))
      specs.harness.ContractSpecBase.nameScript(s.vault, "FI FractionalVault SigUSD")
      specs.harness.ContractSpecBase.nameScript(s.mint, "FI FractionalMint SigUSD")
      specs.harness.ContractSpecBase.nameScript(s.ergVault, "FI FractionalVault ERG")
      specs.harness.ContractSpecBase.nameScript(s.ergMint, "FI FractionalMint ERG")
      cache = Some(s)
      s
    }
  }
}

/**
 * Builders for an FI unit fractionalized into shares: the mint request, the mint, Absorb (the vault spent
 * beside the bond's coupon pot, the bond a data input), Pull, and the claims. Every expected successor is computed
 * here from the rule the header states, so a spec compares the contract against the documented layout, not
 * against itself.
 */
trait FiStandardSharesSpecBase extends FiStandardSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  protected def shares(ctx: BlockchainContext): FiStandardSharesSpecBase.Shares = FiStandardSharesSpecBase.compiled(ctx)
  /** The SigUSD-repayment vault. */
  protected def fv(ctx: BlockchainContext): Contract = shares(ctx).vault
  /** The vault and the mint for this world's repayment asset. */
  protected def fvOf(w: W): Contract = if (w.erg) shares(w.ctx).ergVault else shares(w.ctx).vault
  protected def mintOf(w: W): Contract = if (w.erg) shares(w.ctx).ergMint else shares(w.ctx).mint

  protected val N: Long = 1000L
  /** FI_Standard_FractionalMint's minimum pull fee, 0.1 ERG. */
  protected val pullFee: Long = 100000000L
  protected val mintFee: Long = 2000000L
  protected val shareMeta: Seq[String] = Seq("FI shares", "Shares of one FI bond", "0")

  protected def third(ctx: BlockchainContext): ErgoProver = proverWith(ctx, BigInteger.valueOf(5005L))

  // ─── the mint ─────────────────────────────────────────────────────────────

  /** The lender's request: the unit, the owner hash, (N, pull fee, mint fee), the share metadata. */
  protected def requestBox(w: W, asset: ErgoId = bondAsset, n: Long = N, mint: Contract = null, fee: Long = pullFee): UTXO =
    UTXO(if (mint == null) mintOf(w) else mint, minBox + fee + minBox + mintFee, Seq(Token(asset, 1L)),
      eip4() ++ Seq(bytesValue(hashOf(lenderTree(w.ctx))), longsValue(n, fee, mintFee), textsValue(shareMeta: _*)))

  protected def requestIn(w: W, created: Int, asset: ErgoId = bondAsset, index: Int = 40, mint: Contract = null,
                          fee: Long = pullFee): InputUTXO =
    inputAt(requestBox(w, asset, mint = mint, fee = fee).setCreationHeight(created), w.ctx, index)

  protected def shareBox(w: W, shareId: ErgoId, n: Long = N): UTXO =
    UTXO(lenderTree(w.ctx), minBox, Seq(Token(shareId, n)), shareMeta.map(utf8))

  protected def freshVault(w: W, req: InputUTXO, asset: ErgoId = bondAsset, n: Long = N, vault: Contract = null,
                           fee: Long = pullFee): UTXO =
    UTXO(if (vault == null) fvOf(w) else vault, req.value - mintFee - minBox,
      Seq(Token(req.id, n + 1L), Token(asset, 1L)), Seq(bytesValue(asset.getBytes), longsValue(n, n, fee)))

  /** The request is the only input: the share id is its box id. Outputs: 0 the shares, 1 the vault. */
  protected def mintTx(w: W, req: InputUTXO, h: Int, vault: UTXO = null): Tx =
    txAt(w.ctx, h, Seq(req), Seq(shareBox(w, req.id), if (vault == null) freshVault(w, req) else vault),
      executor(w.ctx).getAddress)

  protected case class Minted(shareId: ErgoId, vault: InputUTXO, held: InputUTXO, tx: SignedTransaction)

  protected def minted(w: W, created: Int, h: Int, asset: ErgoId = bondAsset, index: Int = 40): Minted = {
    val req = requestIn(w, created, asset, index)
    val s = ok(executor(w.ctx), mintTx(w, req, h))
    Minted(req.id, spendOutput(s, 1), spendOutput(s, 0), s)
  }

  // ─── absorb ───────────────────────────────────────────────────────────────

  protected def sumOf(ts: Seq[Token], id: ErgoId): Long = ts.filter(_.id == id).map(_.amount).sum

  /** The repayment token a vault script pins: SigUSD, or none for the ERG vault (read from its tree). */
  protected def couponIdOf(c: Contract): Option[ErgoId] =
    if (c.ergoTreeHex.contains(org.bouncycastle.util.encoders.Hex.toHexString(SigUSD.getBytes))) Some(SigUSD) else None

  /** The coupon entry: (repayment token, `amount`), when above 0. */
  protected def couponEntry(id: Option[ErgoId], amount: Long): Seq[Token] =
    id.filter(_ => amount > 0L).map(Token(_, amount)).toSeq

  /** What a claim pays out of `pot`: the nanoERG above the floor, and the repayment token. */
  protected def payoutErg(pot: InputUTXO): Long = pot.value - math.min(pot.value, FiStandardSpecBase.PotFloor)
  protected def payoutTok(pot: InputUTXO): Long = sigUsd(pot.tokens)

  /** The absorb's successor: the vault plus everything the pot pays out. */
  protected def absorbed(vault: InputUTXO, pot: InputUTXO): UTXO = {
    val id = couponIdOf(vault.contract)
    val held = id.map(sumOf(vault.tokens, _)).getOrElse(0L)
    UTXO(vault.contract, vault.value + payoutErg(pot),
      vault.tokens.take(2) ++ couponEntry(id, held + payoutTok(pot)), vault.registers.take(2))
  }

  /**
   * Anyone: the vault (var 0 = output 0) and the bond's pot in, the live bond in `data`; out, the vault's successor and
   * the pot emptied to its floor, R5 = the bond's R9(3). The caller pays the miner fee and keeps nothing. `pots`
   * replaces the pot input and `potOuts` its successor.
   */
  protected def absorbTx(w: W, vault: InputUTXO, pot: InputUTXO, data: Seq[InputUTXO], h: Int, next: UTXO = null,
                         pots: Seq[InputUTXO] = null, potOuts: Seq[UTXO] = null,
                         extraIns: Seq[InputUTXO] = Seq.empty, extraOuts: Seq[UTXO] = Seq.empty,
                         by: ErgoProver = null, index: Int = 0, burn: Seq[Token] = Seq.empty,
                         callerTokens: Seq[Token] = Seq.empty, walletCreated: Int = -1): Tx = {
    val p = if (by == null) executor(w.ctx) else by
    val paidNow = data.find(_.registers.size == 6).map(r9(_)(3)).getOrElse(1L)
    txAt(w.ctx, h, (vault.withCtxVar(0.toByte, int(index)) +: (if (pots == null) Seq(pot) else pots)) ++ extraIns :+
      wallet(w.ctx, p, 7, if (walletCreated < 0) h else walletCreated, callerTokens),
      (if (next == null) absorbed(vault, pot) else next) +:
        ((if (potOuts == null) Seq(claimedPot(pot, paidNow)) else potOuts) ++ extraOuts), p.getAddress, data, burn)
  }

  // ─── pull ─────────────────────────────────────────────────────────────────

  /** Reserve, then the coupon entry over the vault and the proceeds, then the proceeds' other tokens. */
  protected def pulledTokens(vault: InputUTXO, source: InputUTXO): Seq[Token] = {
    val id = couponIdOf(vault.contract)
    val proceeds = source.tokens.drop(1)
    vault.tokens.head +: (couponEntry(id, id.map(sumOf(vault.tokens ++ proceeds, _)).getOrElse(0L)) ++
      proceeds.filterNot(u => id.contains(u.id)))
  }

  /** The pull's successor: everything in, less `keep` (default the pull fee). */
  protected def pulledBox(vault: InputUTXO, source: InputUTXO, keep: Long = pullFee): UTXO =
    UTXO(vault.contract, vault.value + source.value - keep, pulledTokens(vault, source),
      vault.registers.take(2) :+ source.registers(1))

  /** The two vaults alone: the pull fee is the executor's miner fee and reward. All 3 units burn. */
  protected def pullTx(w: W, vault: InputUTXO, source: InputUTXO, h: Int, out: UTXO = null,
                       extraIns: Seq[InputUTXO] = Seq.empty, extraOuts: Seq[UTXO] = Seq.empty,
                       burn: Seq[Token] = Seq(Token(bondAsset, 3L)), data: Seq[InputUTXO] = Seq.empty,
                       by: ErgoProver = null): Tx = {
    val p = if (by == null) executor(w.ctx) else by
    txAt(w.ctx, h, Seq(vault.withCtxVar(0.toByte, int(0)), source) ++ extraIns,
      (if (out != null) out else pulledBox(vault, source)) +: extraOuts, p.getAddress, data, burn)
  }

  // ─── claims ───────────────────────────────────────────────────────────────

  protected def part(amount: Long, burned: Long, outstanding: Long): Long = (BigInt(amount) * burned / outstanding).toLong

  protected def outstandingOf(vault: InputUTXO): Long =
    vault.registers(1).getValue.asInstanceOf[sigma.Coll[Long]].toArray.apply(1)

  /** Outputs: 0 the payout (exactly the pro-rata part), 1 the continuation. Leftover shares are change. */
  protected def partialTx(w: W, vault: InputUTXO, held: InputUTXO, burned: Long, by: ErgoProver, h: Int,
                          payout: UTXO = null, next: UTXO = null, walletCreated: Int = -1): Tx = {
    val outstanding = outstandingOf(vault)
    val assets = vault.tokens.drop(1)
    val paidERG = part(vault.value, burned, outstanding)
    val paid = assets.map(t => t.id -> part(t.amount, burned, outstanding)).filter(_._2 > 0L).map { case (i, a) => Token(i, a) }
    val kept = assets.map(t => t.id -> (t.amount - part(t.amount, burned, outstanding))).filter(_._2 > 0L)
      .map { case (i, a) => Token(i, a) }
    val pay = tagged(contractOf(by), paidERG, vault.id, paid)
    val cont = UTXO(vault.contract, vault.value - paidERG, vault.tokens.head +: kept,
      Seq(vault.registers.head, longsValue(N, outstanding - burned, pullFee)) ++ vault.registers.drop(2))
    txAt(w.ctx, h, Seq(vault.withCtxVar(0.toByte, int(1)).withCtxVar(1.toByte, int(0)), held,
      wallet(w.ctx, by, 9, if (walletCreated < 0) h else walletCreated)),
      Seq(if (payout == null) pay else payout, if (next == null) cont else next), by.getAddress,
      burn = Seq(Token(vault.tokens.head.id, burned)))
  }

  /** Every outstanding share and the reserve burn; the payout takes the whole vault. */
  protected def finalTx(w: W, vault: InputUTXO, held: InputUTXO, by: ErgoProver, h: Int,
                        payout: UTXO = null, burn: Long = -1L): Tx =
    txAt(w.ctx, h, Seq(vault.withCtxVar(1.toByte, int(0)), held, wallet(w.ctx, by, 9, h)),
      Seq(if (payout == null) tagged(contractOf(by), vault.value, vault.id, vault.tokens.drop(1)) else payout),
      by.getAddress,
      burn = Seq(Token(vault.tokens.head.id, if (burn < 0L) outstandingOf(vault) + N + 1L else burn)))

  /** What one signed transaction paid to `to`'s planned outputs: nanoERG and each token. */
  protected def paidTo(s: SignedTransaction, planned: Int, to: Contract): (Long, Map[ErgoId, Long]) = {
    val outs = (0 until planned).map(s.getOutputsToSpend.get).filter(_.getErgoTree == to.ergoTree)
    (outs.map(_.getValue.longValue).sum,
      outs.flatMap(_.getTokens.asScala).groupBy(_.getId).map { case (id, ts) => id -> ts.map(_.getValue.longValue).sum })
  }

  /** Split the lender's shares box: `amounts` to each prover (the lender's own share last, as change). */
  protected def splitTx(w: W, held: InputUTXO, to: Seq[(ErgoProver, Long)], h: Int): Tx = {
    val id = held.tokens.head.id
    txAt(w.ctx, h, Seq(held, wallet(w.ctx, lender(w.ctx), 8, h)),
      to.map { case (p, a) => UTXO(contractOf(p), minBox, Seq(Token(id, a))) }, lender(w.ctx).getAddress)
  }

  // ─── boxes made directly, for the refresh and attack specs ───────────────

  protected val handShare: ErgoId = ErgoId.create("5a" * 32)

  /** A vault box in a given state, created at `created`; `path` adds R6 (after the pull). */
  protected def vaultBox(ctx: BlockchainContext, value: Long, tokens: Seq[Token], created: Int,
                         outstanding: Long = N, path: Option[Byte] = None, asset: ErgoId = bondAsset,
                         c: Contract = null, index: Int = 30): InputUTXO =
    inputAt(UTXO(if (c == null) fv(ctx) else c, value, tokens,
      Seq(bytesValue(asset.getBytes), longsValue(N, outstanding, pullFee)) ++ path.map(b => ErgoValue.of(b)).toSeq,
      Some(created)), ctx, index)

  /** A settled ZC_Standard_BondVault box for `asset`, created at `created`. */
  protected def settledIn(ctx: BlockchainContext, created: Int, tokens: Seq[Token], value: Long, path: Byte,
                          asset: ErgoId = bondAsset, index: Int = 31): InputUTXO =
    inputAt(UTXO(scripts(ctx).vault, value, Token(asset, 2L) +: tokens,
      Seq(bytesValue(ErgoId.create("77" * 32).getBytes), ErgoValue.of(path)), Some(created)), ctx, index)

  /** `k` distinct token ids nobody else uses. */
  protected def junk(k: Int, amount: Long = 1L, salt: Int = 0): Seq[Token] =
    (0 until k).map(i => Token(ErgoId.create(f"${0xe0 + salt}%02x" + f"$i%062x"), amount))
}
