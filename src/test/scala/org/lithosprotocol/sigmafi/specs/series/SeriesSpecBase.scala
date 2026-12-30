package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, VaultSaleSupport, ZcStandardSpecBase}
import org.lithosprotocol.sigmafi.specs.harness.ContractSpecBase
import org.lithosprotocol.sigmafi.standard.{Market, SalePricing, SeriesContracts, SeriesRules}
import org.scalatest.propspec.AnyPropSpec

/**
 * Signed transactions against the accrual series pools. Bonds, orders, oracle and settlements are the ZC
 * Standard's own. Every expected price comes from the BigInt model here, written from the documented rules and
 * not from the contract text.
 */
abstract class SeriesSuite extends AnyPropSpec with VaultSaleSupport {
  import BondSpecBase._
  import ZcStandardSpecBase.SigUSD

  protected val maxShares = 1000000000000000L
  protected val issued: Long = 2 * maxShares + 1
  protected val minFee = 2000000L
  protected val fundingSlot: Long = 2 * minBox + 2 * minFee
  protected val maturity = 151200
  protected val scale = BigInt(1000000L)
  protected val yearBps = BigInt(2628000000L) // 262800 blocks in basis points
  protected val emptyBytes: ErgoValue[_] = bytesValue(Array.emptyByteArray)
  protected val kinds = Seq(ErgBond, TokenBond)
  protected val markerId: ErgoId = ErgoId.create("ad" * 32)
  protected val lpId: ErgoId = ErgoId.create("ae" * 32)

  /** Settled slots go through these states. */
  protected val Holding: Byte = 0
  protected val Auction: Byte = 1
  protected val Cash: Byte = 2

  protected def output(tx: SignedTransaction, i: Int): InputUTXO = InputUTXO(tx.getOutputsToSpend.get(i))
  protected def at(in: InputUTXO, id: Int, index: Int): InputUTXO = in.withCtxVar(id.toByte, ErgoValue.of(index))
  protected def op(in: InputUTXO, script: Contract): InputUTXO = in.withCtxVar(0, liqVar(script))
  protected def byteValue(b: Byte): ErgoValue[_] = ErgoValue.of(b)

  /** A purchased position and the pool after it. */
  protected case class Position(f: Flow, slot: InputUTXO, bond: InputUTXO, pool: InputUTXO, price: Long) {
    def face: Long = f.data.head
  }

  /** A series on the default pricing and settlement rules, or on others. */
  protected case class World(ctx: BlockchainContext, kind: Kind, edit: Vector[Long] => Vector[Long] = identity,
                             otherPricing: Option[Contract] = None, otherSettlement: Option[Contract] = None) {
    val erg: Boolean = kind == ErgBond
    val market: Market = if (erg) Market.Erg else Market.SigUsd
    val zc = ZcStandardSpecBase.compiled(ctx).market(market)
    val oracleRule: Contract = ZcStandardSpecBase.compiled(ctx).oracleRule
    val c = SeriesContracts.compile(ctx).market(market)
    c.entries.foreach { case (n, s) => ContractSpecBase.nameScript(s, s"Series $n $market") }
    val pricing: Contract = otherPricing.getOrElse(c.curvePricing)
    val settlement: Contract = otherSettlement.getOrElse(c.auctionSettlement)
    val runner: ErgoProver = executor(ctx)
    val h: Int = ctx.getHeight + 10
    val cutoff: Int = h + (maturity - h) / 2
    val charge: Long = if (erg) 100000L else 3L
    val terms: Vector[Long] = edit(Vector(400L, 30L, maturity.toLong, batchingFee, batchingFee, 13000L,
      cutoff.toLong, 1L, 30L, 8000L, 1000L, 5000L, 9800L, 1L, minFee, minFee,
      11000L, 8000L, 60L, 90L, 90L, 30L, 0L, charge, 1000L) ++ (if (erg) Vector(0L, 0L) else Vector(1000000000L, 200L)) ++ Vector(0L, 0L, 0L))
    val seed: Long = if (erg) 20000000000L else 2000L
    val units: Long = if (erg) 1L else 1000000L
    val buffer = 500000000L
    /** The specs' oracle price, nanoERG per USD. */
    val rate = 500000000L
    /** ERG costs in the lending currency, rounded up: a SigUSD series adds its refill premium. */
    def inCurrency(nano: Long): Long =
      if (erg) nano else ceilDiv(BigInt(nano) * 100 * (10000 + terms(26)), BigInt(rate) * 10000)
    lazy val fixed: Long = terms(23) + inCurrency(terms(3) + terms(14) + terms(15) + (if (erg) 0L else minBox))
    val basicPrice: Long = if (erg) principalErg else 600L

    def currency(n: Long): Seq[Token] = if (erg || n == 0) Nil else Seq(Token(SigUSD, n))
    def rules(policy: Contract = zc.policy): SeriesRules = SeriesRules.of(policy, pricing, settlement)
    def pins(policy: Contract = zc.policy): ErgoValue[_] = bytesValue(c.pins(rules(policy)))

    def pool(cash: Long = seed, shares: Long = seed * units, state: Seq[Long] = Seq(0, 0, 0, 0, 0),
             nano: Long = buffer, policy: Contract = zc.policy, id: ErgoId = lpId, marker: ErgoId = markerId): UTXO =
      UTXO(c.guard, if (erg) cash + minBox else nano,
        Seq(Token(id, issued - shares), Token(marker, Long.MaxValue - state.head)) ++ currency(cash),
        Seq(longsValue(state: _*), longsValue(terms: _*), pins(policy)))
    def poolIn(u: UTXO = pool()): InputUTXO = inputAt(u, ctx, 1)

    // ─── reading a pool ─────────────────────────────────────────────────────
    def state(in: InputUTXO): Seq[Long] = in.parseCollReg[Long](0).toArray.toSeq
    def cash(in: InputUTXO): Long = if (erg) in.value - minBox else in.tokens.lift(2).map(_.amount).getOrElse(0L)
    def supply(in: InputUTXO): Long = issued - in.tokens.head.amount
    def slope(face: Long, price: Long, start: Int): Long = (BigInt(face - price) * scale / (maturity - start)).toLong
    def owed(face: Long, reserve: Long = terms(4)): Long =
      (BigInt(face) + BigInt(face) * terms(24) / 10000 + inCurrency(reserve)).toLong

    /** Series value, scaled by 10^6: cash, every claim on its line at `q`, and in ERG what a sweep gives back. */
    def nav(in: InputUTXO, q: Int): BigInt = {
      val s = state(in)
      (BigInt(cash(in)) + s(1) + (if (erg) s(4) + 2 * minBox * s.head else 0L)) * scale - BigInt(s(3)) * (maturity - q)
    }
    def sharesFor(in: InputUTXO, amount: Long, q: Int): Long = (BigInt(amount) * supply(in) * scale / nav(in, q)).toLong
    def contribution(in: InputUTXO, units: Long): Long = if (erg) 0L else {
      val s = state(in)
      ceilDiv(BigInt(units) * (BigInt(in.value) - minBox + s(4) + 3 * minBox * s.head), BigInt(supply(in)))
    }

    /** The smallest repayment a purchase at `price` accepts: exact rational area under the curve, rounded up. */
    def minimumFace(in: InputUTXO, price: Long, start: Int = h, primary: Boolean = true): Long = {
      val from = BigInt(state(in)(2))
      val total = BigInt(cash(in)) + from -
        (if (erg) terms(3) + fundingSlot + (if (primary) terms(4) else 0L) else 0L)
      val Seq(rb, ro, rm, k) = Seq(terms(0), terms(10), terms(11), terms(9)).map(BigInt(_))
      val den = 2 * total * k * (10000 - k) * 10000
      def area(x: BigInt): BigInt = {
        val low = 10000 * x min total * k
        val high = 10000 * x - low
        rb * low * 2 * total * k * (10000 - k) + (ro - rb) * low * low * (10000 - k) +
          ro * high * 2 * total * k * (10000 - k) + (rm - ro) * high * high * k
      }
      val num = (area(from + price) - area(from)) * (maturity - start)
      price + fixed + ((num + den * yearBps - 1) / (den * yearBps)).toLong
    }

    /** Collateral ERG over the orders' own 150% ratio, which the policy requires: 14 ERG, or more for a large repayment. */
    def backing(face: Long): Long = if (erg) math.max(14L * Parameters.OneErg, face * 8 / 5) else 14L * Parameters.OneErg

    // ─── purchases ──────────────────────────────────────────────────────────
    def order(price: Long = basicPrice, face: Long = if (erg) repaymentErg else 700L, end: Long = maturity,
              collateral: Seq[Token] = defaultCollateral, collateralValue: Long = -1L,
              guard: Contract = null, expiry: Long = -1L): Flow =
      flow(ctx, kind, collateralValue = if (collateralValue >= 0L) collateralValue else backing(face), collateral = collateral, expiry = expiry,
        principalValue = if (erg) price else minBox, principalAssets = currency(price),
        fixedMaturity = end, repayment = face, liq = oracleRule, guard = guard, extra = Seq(15000L, 60L, 16000L))

    def slotTerms(face: Long, price: Long, start: Int, clock: Long = 0L, reserve: Long = terms(4)): ErgoValue[_] =
      longsValue((Seq(face, price) ++ terms.slice(14, 21) ++
        Seq(clock, slope(face, price, start), reserve, owed(face, reserve), fixed) ++ terms.drop(30)): _*)
    def slotIds(id: ErgoId = lpId, borrower: Contract = borrowerTree(ctx)): ErgoValue[_] =
      bytesValue(id.getBytes ++ hashOf(borrower) ++ settlement.hashedValueBytes)

    def slotFor(f: Flow, in: InputUTXO, price: Long, start: Int, primary: Boolean, reserve: Long = terms(4)): UTXO =
      UTXO(c.slot, fundingSlot, Seq(Token(f.asset, 1L), Token(in.tokens(1).id, 1L)),
        (if (primary) f.unit.registers else Seq.fill(3)(emptyBytes)) ++
          Seq(slotIds(in.tokens.head.id), slotTerms(f.data.head, price, start, reserve = reserve), byteValue(Holding)),
        Some(start))

    def bought(in: InputUTXO, face: Long, price: Long, start: Int, cost: Long, reserve: Long = terms(4)): UTXO = {
      val s = state(in)
      in.toUTXO.subValue(cost).setTokens((Seq(in.tokens.head, in.tokens(1) - 1L) ++ currency(cash(in) - price)): _*)
        .withRegNum(4, longsValue(s.head + 1, s(1) + face, s(2) + price, s(3) + slope(face, price, start), s(4) + reserve))
    }
    def costOf(price: Long, primary: Boolean): Long =
      (if (erg) price else minBox) + fundingSlot + terms(3) + (if (primary) terms(4) else 0L)

    /** The pool running `operation` with its collateral policy and pricing rule. */
    def purchase(in: InputUTXO, operation: Contract, policy: Contract = zc.policy, rule: Contract = pricing): InputUTXO =
      op(in, operation).withCtxVar(1, liqVar(policy)).withCtxVar(8, liqVar(rule))

    /** A fill at `height`, with the slot stamped `start`. The bond and order keep the flow's own start. */
    def fill(f: Flow, in: InputUTXO, start: Int = -1, height: Int = -1, editSlot: UTXO => UTXO = identity,
             editPool: UTXO => UTXO = identity, witness: InputUTXO => InputUTXO = identity,
             data: Seq[InputUTXO] = null, policy: Contract = zc.policy, rule: Contract = pricing): UnsignedTransaction = {
      val now = if (height < 0) f.height else height
      val from = if (start < 0) f.height else start
      val price = if (erg) f.data(1) else f.principal.tokens.head.amount
      val spend = witness(at(purchase(in, c.fillPrimary, policy, rule), 4, 3))
      buildAt(ctx, now, Seq(f.orderIn, spend),
        Seq(editSlot(slotFor(f, in, price, from, primary = true)), f.bond, f.principal,
          editPool(bought(in, f.data.head, price, from, costOf(price, primary = true)))),
        runner.getAddress, dataInputs = Option(data).getOrElse(Seq(oracleBox(f))))
    }

    /** Signs one loan at the smallest accepted repayment plus `extra`. */
    def lend(in: InputUTXO, price: Long, extra: Long = 0L, height: Int = h, collateral: Seq[Token] = defaultCollateral,
             collateralValue: Long = 14L * Parameters.OneErg): Position = {
      val f = moveFill(order(price, minimumFace(in, price, height) + extra, collateral = collateral,
        collateralValue = collateralValue), height)
      val signed = accepts(runner, fill(f, in))
      Position(f, output(signed, 0), output(signed, 1), output(signed, 3), price)
    }

    // ─── deposits ───────────────────────────────────────────────────────────
    def deposit(in: InputUTXO, amount: Long, shares: Long, height: Int, quote: Int = -1, short: Long = 0L,
                editPool: UTXO => UTXO = identity): UnsignedTransaction = {
      val q = if (quote < 0) height else quote
      val next = in.toUTXO.addValue(if (erg) amount else contribution(in, shares) - short)
        .setTokens((Seq(in.tokens.head - shares, in.tokens(1)) ++ currency(cash(in) + amount)): _*)
      buildAt(ctx, height, Seq(at(at(op(in, c.depositRedeem), 4, 0), 5, q), funding(ctx, runner, 9, slack, currency(amount))),
        Seq(editPool(next), UTXO(contractOf(runner), minBox, Seq(Token(in.tokens.head.id, shares)))), runner.getAddress)
    }

    // ─── settlement ─────────────────────────────────────────────────────────
    def repay(p: Position, height: Int): InputUTXO = output(accepts(p.f.owner, standardRepayTx(p.f, repayInput(p.bond),
      repaidBox(p.f, p.bond).setCreationHeight(height), returnedBox(p.f, p.bond).setCreationHeight(height), height)), 0)
    /**
     * A liquidated bond's vault holding all the collateral, plain: what another liquidation rule might hand over. Built by
     * hand, so a slot can be given any lot at any height. SeriesSaleSpec takes bonds through their real rule and sale.
     */
    def liquidate(p: Position, height: Int = maturity): InputUTXO =
      inputAt(proceedsBox(p.f, p.bond).setCreationHeight(height), ctx, 40)

    /** A count as a slot's R4 and R5 hold it: a Long in 8 bytes. */
    def count(n: Long): ErgoValue[_] = bytesValue(java.nio.ByteBuffer.allocate(8).putLong(n).array())
    def countOf(slot: InputUTXO, reg: Int = 4): Long = java.nio.ByteBuffer.wrap(slot.parseCollReg[Byte](reg - 4).toArray).getLong
    private def onSaleRegs(held: Long): Seq[ErgoValue[_]] = Seq(count(Whole), count(held), emptyBytes)

    /** The slot after a pull. `less` is ERG kept back from it. */
    def pulled(slot: InputUTXO, vault: InputUTXO, auction: Boolean, height: Int, less: Long = 0L): UTXO = {
      val t = slot.parseCollReg[Long](4).toArray.toSeq
      val held = if (erg) vault.value else vault.tokens.filter(_.id == SigUSD).map(_.amount).sum
      UTXO(c.slot, slot.value + vault.value - terms(14) - less, slot.tokens.last +: vault.tokens.tail,
        (if (auction) onSaleRegs(held) else Seq.fill(3)(emptyBytes)) ++ Seq(slot.registers(3),
          longsValue(t.updated(9, if (auction) height.toLong else 0L): _*), byteValue(if (auction) Auction else Cash)),
        Some(height))
    }
    def pull(slot: InputUTXO, vault: InputUTXO, next: UTXO, height: Int, others: Seq[UTXO] = Nil,
             refund: Option[Int] = None, burn: Long = 3L, rule: Option[Contract] = None): UnsignedTransaction = {
      val base = rule.foldLeft(at(slot, 0, 0))((b, r) => b.withCtxVar(8, liqVar(r)))
      val spend = refund.foldLeft(base)((b, i) => at(b, 2, i))
      buildAt(ctx, height, Seq(spend, vault, funding(ctx, runner, 12)), next +: others, runner.getAddress,
        burn = Seq(Token(slot.tokens.head.id, burn)))
    }

    /**
     * Someone who would take a mixed lot at the pull: one raw unit of currency for each unit of the token beside it, the
     * series kept at what it is owed and the borrower paid the rest. A rule that only adds up the vault would allow it.
     */
    def snatch(slot: InputUTXO, vault: InputUTXO, height: Int): UnsignedTransaction = {
      val total = vault.tokens.tail.map(_.amount).sum
      val debt = slot.parseCollReg[Long](4)(12)
      val next = pulled(slot, vault, auction = false, height, minBox).setTokens(slot.tokens.last, Token(SigUSD, debt))
      buildAt(ctx, height, Seq(at(at(slot, 0, 0), 2, 1).withCtxVar(8, liqVar(settlement)), vault, funding(ctx, runner, 12, slack, currency(1000L))),
        Seq(next, tagged(borrowerTree(ctx), minBox, slot.id, currency(total - debt))), runner.getAddress, burn = Seq(Token(slot.tokens.head.id, 3L)))
    }

    /** A slot past its pull. `held` is currency already in the box beyond the slot's own funding, there since the pull. */
    def settled(state: Byte, face: Long, held: Long, clock: Long = 0L, tail: Seq[Token] = Nil, price: Long = -1L,
                nano: Long = 2 * minBox, marker: ErgoId = markerId): UTXO = {
      UTXO(c.slot, terms(15) + (if (erg) 2 * minBox + held else nano), Seq(Token(marker, 1L)) ++ currency(held) ++ tail,
        (if (state == Auction) onSaleRegs(held) else Seq.fill(3)(emptyBytes)) ++ Seq(slotIds(),
          slotTerms(face, if (price < 0) face / 2 else price, h, clock), byteValue(state)))
    }

    /** Currency a slot past its pull holds beyond its own funding. */
    def proceeds(slot: InputUTXO): Long = if (erg) slot.value - terms(15) - 2 * minBox else slot.tokens.filter(_.id == SigUSD).map(_.amount).sum
    /** What all that is left of a lot costs at `height`, or a part of it that leaves `after` billionths, by the default rule. */
    def lotCost(lot: InputUTXO, height: Int, after: Long = 0L): Long = {
      val t = lot.parseCollReg[Long](4).toArray.toSeq
      SalePricing.cost(SalePricing.backupPrice(t.head, t(4), t(5), t(6), height - t(9), countOf(lot, 5), t(7), t(8)), 0L, countOf(lot) - after).toLong
    }
    /** The slot still on sale after a part of its lot went for `paid`, by default the least the price asks. */
    def parted(lot: InputUTXO, height: Int, after: Long, paid: Long = -1L): UTXO = {
      val left = countOf(lot)
      val got = if (paid < 0L) lotCost(lot, height, after) else paid
      val own = terms(15) + minBox
      val stay = lot.tokens.tail.filterNot(_.id == SigUSD && !erg).map(t => Token(t.id, SalePricing.stays(t.amount, left, after)))
      UTXO(c.slot, if (erg) lot.value + got else own + SalePricing.stays(lot.value - own, left, after),
        lot.tokens.head +: (currency(proceeds(lot) + got).filter(_ => !erg) ++ stay), count(after) +: lot.registers.tail, Some(height))
    }
    def buyPart(lot: InputUTXO, height: Int, next: UTXO, rule: Option[Contract] = Some(settlement)): UnsignedTransaction =
      buildAt(ctx, height, Seq(rule.foldLeft(at(lot, 0, 0))((b, r) => b.withCtxVar(8, liqVar(r))),
        funding(ctx, runner, 6, 3 * slack, currency(20 * seed))), Seq(next), runner.getAddress)

    /** A sale of `lot` at `height`: `kept` for the series, `refund` for the borrower. No `rule` is the slot's last resort. */
    def sale(lot: InputUTXO, height: Int, kept: Long, refund: Option[Long] = None, editNext: UTXO => UTXO = identity,
             editRefund: UTXO => UTXO = identity, point: Boolean = true, rule: Option[Contract] = Some(settlement),
             data: Seq[InputUTXO] = Nil): UnsignedTransaction = {
      val next = editNext(UTXO(c.slot, terms(15) + (if (erg) 2 * minBox + kept else minBox),
        lot.tokens.head +: currency(kept), Seq.fill(3)(emptyBytes) ++ lot.registers.slice(3, 5) :+ byteValue(Cash)))
      val returned = refund.map(v => editRefund(tagged(borrowerTree(ctx), if (erg) v else minBox, lot.id, currency(v))))
      val base = rule.foldLeft(at(lot, 0, 0))((b, r) => b.withCtxVar(8, liqVar(r)))
      buildAt(ctx, height, Seq(if (refund.isDefined && point) at(base, 2, 1) else base,
        funding(ctx, runner, 6, 3 * slack, currency(20 * seed))), next +: returned.toSeq, runner.getAddress, dataInputs = data)
    }

    /** A sweep of `slots`, crediting `nano` and `tokens` in all. */
    def sweep(in: InputUTXO, slots: Seq[InputUTXO], vaults: Seq[InputUTXO], nano: Long, tokens: Long, height: Int,
              editPool: UTXO => UTXO = identity, extras: Seq[InputUTXO] = Nil): UnsignedTransaction = {
      val s = state(in)
      val t = slots.map(_.parseCollReg[Long](4).toArray.toSeq)
      val next = in.toUTXO.addValue(nano)
        .setTokens((Seq(in.tokens.head, in.tokens(1) + slots.size.toLong) ++
          currency((if (erg) 0L else cash(in)) + tokens)): _*)
        .withRegNum(4, longsValue(s.head - slots.size, s(1) - t.map(_.head).sum, s(2) - t.map(_(1)).sum,
          s(3) - t.map(_(10)).sum, s(4) - t.map(_(11)).sum))
      buildAt(ctx, height, Seq(at(op(in, c.sweepSlots), 4, 0)) ++ slots.map(at(_, 1, 0)) ++ vaults ++ extras,
        Seq(editPool(next)), runner.getAddress, burn = vaults.map(v => Token(v.tokens.head.id, 3L)))
    }
    /** Sweeps one repaid position straight from its vault. */
    def collect(in: InputUTXO, p: Position, vault: InputUTXO, height: Int): InputUTXO =
      output(accepts(runner, sweep(in, Seq(p.slot), Seq(vault),
        p.slot.value - terms(14) - terms(15) + vault.value, if (erg) 0L else p.face, height)), 0)

    // ─── intents ────────────────────────────────────────────────────────────
    def intent(action: Long, amount: Long, i: Int, minimum: Long = 1L, expiry: Long = maturity + 5000L,
               spare: Long = 0L, id: ErgoId = lpId, by: ErgoProver = lender(ctx)): InputUTXO =
      inputAt(UTXO(c.intent, minBox + minFee + spare + (if (erg && action == 0) amount else 0L),
        if (action == 0) currency(amount) else Seq(Token(id, amount)),
        Seq(bytesValue(hashOf(contractOf(by))), bytesValue(id.getBytes), longsValue(action, minimum, minFee, expiry))), ctx, i)

    def batch(in: InputUTXO, intents: Seq[InputUTXO], payouts: Seq[UTXO], next: Option[UTXO], height: Int,
              quote: Int = -1, burn: Seq[Token] = Nil): UnsignedTransaction = {
      val base = op(in, c.depositRedeem)
      val pointed = if (next.isDefined) at(base, 4, payouts.size) else base
      val spend = if (quote >= 0) at(pointed, 5, quote) else pointed
      buildAt(ctx, height, spend +: intents, payouts ++ next, runner.getAddress, burn = burn)
    }
  }

  /** One whole unit of a live bond at an ordinary ask. The seller put `fee` into the bond as its liquidation reserve. */
  protected case class Listing(w: World, fee: Long, face: Long = -1L, expiry: Long = -1L) {
    import w.{ctx, erg, kind}
    val price: Long = w.basicPrice
    val f: Flow = flow(ctx, kind, collateralValue = 14L * Parameters.OneErg, principalValue = if (erg) price else minBox,
      principalAssets = w.currency(price), fixedMaturity = maturity,
      repayment = if (face >= 0) face else if (erg) repaymentErg else 700L,
      liq = w.oracleRule, extra = Seq(15000L, 60L, 16000L), fee = fee, expiry = expiry)
    val bond: InputUTXO = output(filled(f), 1)
    val raw: InputUTXO = at(inputAt(UTXO(w.zc.saleOrder, 3 * minBox, f.unit.tokens,
      Seq(bytesValue(hashOf(otherTree(ctx))), longsValue(1L, 1L, 1L, f.expiry))), ctx, 2), 0, 0)
    val payout: UTXO = UTXO(otherTree(ctx), if (erg) price else minBox, w.currency(price),
      Seq(bytesValue(raw.id.getBytes), ErgoValue.of(1L)))
    def buy(reserve: Long = math.min(fee, w.terms(4)), in: InputUTXO = w.poolIn(), origin: Array[Byte] = f.orderIn.bytes,
            state: InputUTXO = bond, paid: UTXO = payout, start: Int = w.h, height: Int = w.h,
            editSlot: UTXO => UTXO = identity, editPool: UTXO => UTXO = identity,
            oracle: InputUTXO = oracleBox(f), rule: Contract = w.pricing): UnsignedTransaction = {
      val base = w.purchase(in, w.c.buySecondary, rule = rule).withCtxVar(4, bytesValue(origin))
      val spend = Seq(2 -> 1, 3 -> 0, 5 -> 1, 6 -> 2, 7 -> 0).foldLeft(base) { case (b, (k, v)) => at(b, k, v) }
      buildAt(ctx, height, Seq(spend, raw), Seq(paid,
        editSlot(w.slotFor(f, in, price, start, primary = false, reserve = reserve)),
        editPool(w.bought(in, f.data.head, price, start, w.costOf(price, primary = false), reserve))),
        w.runner.getAddress, Seq(state, oracle))
    }
  }

  protected case class Genesis(w: World, input: InputUTXO, issue: UTXO, initial: UTXO) {
    def tx(out: UTXO = issue, pool: UTXO = initial, height: Int = w.ctx.getHeight + 1,
           extra: Seq[UTXO] = Nil): UnsignedTransaction =
      buildAt(w.ctx, height, Seq(input), Seq(out, pool) ++ extra, w.runner.getAddress)
  }

  /** Issues the slot token by posting the mint request, as the client does. */
  protected def genesis(w: World, seed: Long = -1L, markers: Long = Long.MaxValue): Genesis = {
    val ctx = w.ctx
    val amount = if (seed < 0) w.seed else seed
    val creator = lender(ctx)
    val value = if (w.erg) amount + minBox else w.buffer
    val wallet = funding(ctx, creator, 3, value + 10000000L, w.currency(amount))
    val text = Seq("ZC Pooled Bond Series", "Series LP", if (w.erg) "9" else "8")
    val request = UTXO(w.c.mint, value + minBox + batchingFee, Token(wallet.id, markers) +: w.currency(amount),
      eip4("ZC Pooled Bond Series Slot", "Series slot", "0") ++ Seq(bytesValue(hashOf(lenderTree(ctx)) ++ w.rules().bytes),
        longsValue(Seq(batchingFee, if (w.erg) 0L else w.buffer) ++ w.terms: _*), textsValue(text: _*)))
    val in = output(accepts(creator, build(ctx, Seq(wallet), Seq(request), creator.getAddress)), 0)
    val initial = w.pool(amount, amount * w.units, id = in.id, marker = wallet.id)
      .setTokens((Seq(Token(in.id, issued - amount * w.units), Token(wallet.id, markers)) ++ w.currency(amount)): _*)
    Genesis(w, in, UTXO(lenderTree(ctx), minBox, Seq(Token(in.id, amount * w.units)), eip4(text.head, text(1), text(2))), initial)
  }
}
