package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{ContinuousSeriesPoolContracts, Market, SeriesPoolCompiler}
import org.scalatest.propspec.AnyPropSpec
import specs.harness.ContractSpecBase

abstract class SeriesPoolSuite(protected val family: SeriesPoolCompiler) extends AnyPropSpec with SeriesPoolSpecBase

/** Signed examples share the standard issuers, oracle, settlements and transaction builder.
 *  Mutations use logical register numbers (R4 is withRegNum(4, ...)).
 */
trait SeriesPoolSpecBase extends ZcStandardSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase.SigUSD

  protected def family: SeriesPoolCompiler
  protected def continuous: Boolean = family == ContinuousSeriesPoolContracts

  protected val maxShares = 1000000000000000L
  protected val issued = 2 * maxShares + 1
  protected val minFee = 2000000L
  protected val fundingSlot = 2 * minBox + 2 * minFee
  protected val maturity = 151200
  protected val emptyBytes = bytesValue(Array.emptyByteArray)
  protected val kinds = Seq(ErgBond, TokenBond)
  protected val markerId = ErgoId.create("ad" * 32)
  protected val lpId = ErgoId.create("ae" * 32)

  protected def output(tx: SignedTransaction, i: Int): InputUTXO = InputUTXO(tx.getOutputsToSpend.get(i))
  protected def at(in: InputUTXO, id: Int, index: Int): InputUTXO = in.withCtxVar(id.toByte, ErgoValue.of(index))
  protected def op(in: InputUTXO, script: Contract): InputUTXO = in.withCtxVar(0, liqVar(script))
  protected def slotData(t: Seq[Long], face: Long, price: Long, start: Long = 0L): ErgoValue[_] =
    longsValue((Seq(face, price) ++ t.slice(14, 21) :+ start): _*)

  protected case class World(ctx: BlockchainContext, kind: Kind) {
    val erg = kind == ErgBond
    val market = if (erg) Market.Erg else Market.SigUsd
    val zc = ZcStandardSpecBase.compiled(ctx).market(market)
    val oracleRule = ZcStandardSpecBase.compiled(ctx).oracleRule
    val p = family.compile(ctx)(market)
    p.trees.foreach { case (name, c) => ContractSpecBase.nameScript(c, s"${family.scriptName(name)} $market") }
    val runner = executor(ctx)
    val h = ctx.getHeight + 10 // standard order fixture height and hybrid lending start
    val basicTerms = Vector(400L, 30L, maturity.toLong, batchingFee, batchingFee, 13000L,
      maturity - 720L, 1L, 30L, 8000L, 1000L, 5000L, 9800L, 1L, minFee, minFee,
      12000L, 9000L, 100L, 200L, 100L, 30L) ++ (if (continuous) Vector.empty else Vector(h.toLong))
    val seed = if (erg) 20000000000L else 2000L
    val scale = if (erg) 1L else 1000000L
    val buffer = 500000000L
    val initialValue = if (erg) seed + minBox else buffer
    def currency(n: Long): Seq[Token] = if (erg || n == 0) Nil else Seq(Token(SigUSD, n))
    def pool(cash: Long = seed, shares: Long = seed * scale, count: Long = 0L,
             face: Long = 0L, principal: Long = 0L, terms: Seq[Long] = basicTerms,
             id: ErgoId = lpId, marker: ErgoId = markerId, policy: Contract = zc.policy,
             nano: Long = buffer): UTXO =
      UTXO(p.guard, if (erg) cash + minBox else nano,
        Seq(Token(id, issued - shares), Token(marker, Long.MaxValue - count)) ++ currency(cash),
        Seq(longsValue(count, face, principal), longsValue(terms: _*), bytesValue(p.pins(policy))))

    def order(price: Long = if (erg) principalErg else 600L,
              face: Long = if (erg) repaymentErg else 700L, end: Long = maturity,
              collateral: Seq[Token] = defaultCollateral, guard: Boolean = false,
              collateralValue: Long = -1L): Flow =
      // Over the order's own 150% ratio, which the policy requires.
      flow(ctx, kind, collateralValue = if (collateralValue >= 0L) collateralValue
        else if (erg) math.max(14L * Parameters.OneErg, face * 8 / 5) else 14L * Parameters.OneErg, collateral = collateral,
        principalValue = if (erg) price else minBox, principalAssets = currency(price),
        fixedMaturity = end, repayment = face, liq = oracleRule, guard = if (guard) zc.fillGuard else null,
        extra = Seq(15000L, 60L, 16000L))

    def credit(in: InputUTXO, nano: Long, cash: Long, count: Long, face: Long, principal: Long): UTXO = {
      val state = in.parseCollReg[Long](0)
      val balance = in.tokens.lift(2).map(_.amount).getOrElse(0L)
      val assets = Seq(in.tokens.head, in.tokens(1) - count) ++ currency(balance + cash)
      in.toUTXO.addValue(nano).setTokens(assets: _*)
        .withRegNum(4, longsValue(state(0) + count, state(1) + face, state(2) + principal))
    }

    def purchase(f: Flow, poolIn: InputUTXO, price: Long, primary: Boolean): (UTXO, UTXO) = {
      val terms = poolIn.parseCollReg[Long](1)
      val metadata = if (primary) f.unit.registers else Seq.fill(3)(emptyBytes)
      val slot = UTXO(p.slot, fundingSlot, Seq(Token(f.asset, 1L), Token(poolIn.tokens(1).id, 1L)),
        metadata ++ Seq(bytesValue(poolIn.tokens.head.id.getBytes), slotData(terms, f.data.head, price), ErgoValue.of(0.toByte)))
      val cost = (if (erg) price else minBox) + fundingSlot + terms(3) + (if (primary) terms(4) else 0L)
      (slot, credit(poolIn, -cost, -price, 1L, f.data.head, price))
    }

    def fill(f: Flow, in: InputUTXO, slot: UTXO = null, next: UTXO = null,
             poolWitness: InputUTXO = null, data: Seq[InputUTXO] = null, extra: Seq[InputUTXO] = Nil,
             policy: Contract = zc.policy): UnsignedTransaction = {
      val price = if (erg) f.data(1) else f.principal.tokens.head.amount
      val (delivery, continuation) = purchase(f, in, price, primary = true)
      val spend = if (poolWitness != null) poolWitness else at(op(in, p.primary).withCtxVar(1, liqVar(policy)), 4, 3)
      buildAt(ctx, f.height, Seq(f.orderIn, spend) ++ extra,
        Seq(Option(slot).getOrElse(delivery), f.bond, f.principal, Option(next).getOrElse(continuation)),
        runner.getAddress, dataInputs = Option(data).getOrElse(Seq(oracleBox(f))))
    }

    def deposit(in: InputUTXO, amount: Long, shares: Long, height: Int,
                contribution: Long = 0L): UnsignedTransaction = {
      val id = in.tokens.head.id
      val next = credit(in, if (erg) amount else contribution, amount, 0L, 0L, 0L)
        .removeToken(id, shares).setCreationHeight(height)
      val delivery = UTXO(contractOf(runner), minBox, Seq(Token(id, shares)))
      val spend = at(op(in, p.depositRedeem), 4, 0)
      buildAt(ctx, height, Seq(spend, funding(ctx, runner, 9, slack, currency(amount))),
        Seq(next, delivery), runner.getAddress)
    }

    def ready(value: Long, cash: Long, face: Long, principal: Long, state: Byte = 2,
              start: Long = 0L, marker: ErgoId = markerId, tail: Seq[Token] = Nil): UTXO =
      UTXO(p.slot, value, Seq(Token(marker, 1L)) ++ currency(cash) ++ tail,
        Seq(emptyBytes, emptyBytes, emptyBytes, bytesValue(lpId.getBytes),
          slotData(basicTerms, face, principal, start), ErgoValue.of(state)))

    def sweep(in: InputUTXO, slots: Seq[InputUTXO], next: UTXO, vaults: Seq[InputUTXO] = Nil,
              extras: Seq[InputUTXO] = Nil, outputs: Seq[UTXO] = Nil, height: Int = maturity): UnsignedTransaction =
      buildAt(ctx, height, Seq(at(op(in, p.sweep), 4, 0)) ++ slots.map(at(_, 1, 0)) ++ vaults ++ extras,
        next +: outputs, runner.getAddress, burn = vaults.map(v => Token(v.tokens.head.id, 3L)))
  }

  protected case class Genesis(w: World, request: UTXO, input: InputUTXO, issue: UTXO, initial: UTXO) {
    def tx(out: UTXO = issue, pool: UTXO = initial, atHeight: Int = w.ctx.getHeight + 1,
           extra: Seq[UTXO] = Nil): UnsignedTransaction =
      buildAt(w.ctx, atHeight, Seq(input), Seq(out, pool) ++ extra, w.runner.getAddress)
  }

  /** Post the dedicated tokens in the creator's ordinary funding transaction.
   *  The batcher later issues exactly 2N+1 independent LP units from the resulting request.
   */
  protected def genesis(w: World, editTerms: Vector[Long] => Seq[Long] = identity, seed: Long = -1L,
                        markers: Long = Long.MaxValue): Genesis = {
    val terms = editTerms(w.basicTerms)
    val amount = if (seed == -1L) w.seed else seed
    val ctx = w.ctx
    val creator = lender(ctx)
    val value = if (w.erg) amount + minBox else w.buffer
    val wallet = funding(ctx, creator, 3, value + 10000000L, w.currency(amount))
    val name = "ZC Pooled Bond Series"
    val decimals = if (w.erg) "9" else "8"
    val request = UTXO(w.p.mint, value + minBox + batchingFee, Token(wallet.id, markers) +: w.currency(amount),
      Seq(bytesValue(hashOf(lenderTree(ctx))), longsValue(terms: _*), bytesValue(w.zc.policy.hashedValueBytes),
        longsValue(batchingFee, if (w.erg) 0L else w.buffer), textsValue(name, "Series LP", decimals)))
    val posted = accepts(creator, build(ctx, Seq(wallet), Seq(request), creator.getAddress))
    val in = output(posted, 0)
    val issue = UTXO(lenderTree(ctx), minBox, Seq(Token(in.id, amount * w.scale)), eip4(name, "Series LP", decimals))
    val initial = w.pool(amount, amount * w.scale, terms = terms, id = in.id, marker = wallet.id)
      .setTokens((Seq(Token(in.id, issued - amount * w.scale), Token(wallet.id, markers)) ++ w.currency(amount)): _*)
    Genesis(w, request, in, issue, initial)
  }
}
