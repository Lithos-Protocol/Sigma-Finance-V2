package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.ContinuousSeriesPoolContracts

/** World, transaction builders and independent BigInt model shared by the accrual experiments. */
abstract class SeriesPoolAccrualSuite extends SeriesPoolSuite(ContinuousSeriesPoolContracts) {
  import BondSpecBase._

  protected val year = BigInt(2628000000L)
  protected val scale = BigInt(1000000L)

  /** Smallest repayment admitted by the average-rate rule, from the curve's area. */
  protected def minimumFace(t: Seq[Long], total: BigInt, from: Long, price: Long, fixed: Long, blocks: Long): Long = {
    val (rb, ro, rm, k) = (BigInt(t(0)), BigInt(t(10)), BigInt(t(11)), BigInt(t(9)))
    // Exact rational area under the bps curve, over deployed principal: (numerator, denominator).
    def area(x: BigInt): (BigInt, BigInt) = {
      val den = 2 * total * k * (10000 - k) * 10000
      val xk = 10000 * x min total * k
      val z = 10000 * x - xk
      val low = rb * xk * 2 * total * k * (10000 - k) + (ro - rb) * xk * xk * (10000 - k)
      val high = ro * z * 2 * total * k * (10000 - k) + (rm - ro) * z * z * k
      (low + high, den)
    }
    val (a, den) = area(from)
    val (b, _) = area(BigInt(from) + price)
    val num = (b - a) * blocks
    price + fixed + ((num + den * year - 1) / (den * year)).toLong
  }

  protected case class Lab(ctx: BlockchainContext, kind: Kind, accrual: Boolean, charge: Long = 0L) {
    val w = World(ctx, kind)
    val a = AccrualPrototype.compile(ctx)((w.market, accrual))
    ContractName.name(a, s"$kind accrual=$accrual")
    val terms = w.basicTerms :+ charge
    val fixed = charge + (if (w.erg) batchingFee + 2 * minFee else 0L)

    def pool(cash: Long, shares: Long, state: Seq[Long] = Seq(0, 0, 0, 0, 0)): UTXO =
      w.pool(cash, shares, state.head).setContract(a.guard).withRegNum(4, longsValue(state: _*))
        .withRegNum(5, longsValue(terms: _*)).withRegNum(6, bytesValue(a.pins(w.zc.policy)))
    def state(in: InputUTXO): Seq[Long] = in.parseCollReg[Long](0).toArray.toSeq
    def cash(in: InputUTXO): Long = if (w.erg) in.value - minBox else in.tokens.lift(2).map(_.amount).getOrElse(0L)
    def supply(in: InputUTXO): Long = issued - in.tokens.head.amount
    def slope(face: Long, price: Long, h: Int): Long = (BigInt(face - price) * scale / (maturity - h)).toLong
    def slotTerms(face: Long, price: Long, h: Int, start: Long = 0L): ErgoValue[_] =
      longsValue((Seq(face, price) ++ terms.slice(14, 21) ++ Seq(start, slope(face, price, h), batchingFee)): _*)

    /** Total cash plus principal after the fill, the denominator of utilization. */
    def total(in: InputUTXO): BigInt = BigInt(cash(in)) + state(in)(2) -
      (if (w.erg) batchingFee + fundingSlot + batchingFee else 0L)
    def quote(in: InputUTXO, price: Long, h: Int = w.h): Long =
      minimumFace(terms, total(in), state(in)(2), price, fixed, maturity - h)

    def fill(in: InputUTXO, price: Long, face: Long, h: Int = w.h,
             editSlot: UTXO => UTXO = identity, editPool: UTXO => UTXO = identity): (Flow, UnsignedTransaction) = {
      val f = moveFill(w.order(price, face), h)
      val (slot, next) = w.purchase(f, in, price, primary = true)
      val s = state(in)
      val out = next.setCreationHeight(h).withRegNum(4, longsValue(s.head + 1, s(1) + face, s(2) + price,
        s(3) + slope(face, price, h), s(4) + batchingFee))
      val delivery = slot.setContract(a.slot).withRegNum(8, slotTerms(face, price, h)).setCreationHeight(h)
      (f, w.fill(f, in, editSlot(delivery), editPool(out),
        at(op(in, a.primary).withCtxVar(1, liqVar(w.zc.policy)), 4, 3)))
    }

    /** Largest issue and its SigUSD pool's ERG contribution. */
    def shares(in: InputUTXO, amount: Long, h: Int): Long = {
      val s = state(in)
      val nav = (BigInt(cash(in)) + s(1) + (if (w.erg) s(4) + 2 * minBox * s.head else 0L)) * scale -
        (if (accrual) BigInt(s(3)) * (maturity - h) else BigInt(0))
      (BigInt(amount) * supply(in) * scale / nav).toLong
    }
    def contribution(in: InputUTXO, units: Long): Long = if (w.erg) 0L else {
      val s = state(in)
      ceilDiv(BigInt(units) * (BigInt(in.value) - minBox + s(4) + 3 * minBox * s.head), BigInt(supply(in)))
    }
    def deposit(in: InputUTXO, amount: Long, units: Long, h: Int, short: Long = 0L): UnsignedTransaction = {
      val extra = contribution(in, units) - short
      val next = in.toUTXO.addValue(if (w.erg) amount else extra)
        .setTokens((Seq(in.tokens.head - units, in.tokens(1)) ++ w.currency(cash(in) + amount)): _*).setCreationHeight(h)
      buildAt(ctx, h, Seq(at(op(in, a.lp), 4, 0), funding(ctx, w.runner, 9, slack, w.currency(amount))),
        Seq(next, UTXO(contractOf(w.runner), minBox, Seq(Token(in.tokens.head.id, units)))), w.runner.getAddress)
    }

    def sweep(in: InputUTXO, slot: InputUTXO, vault: Option[InputUTXO], nano: Long, tokens: Long, h: Int,
              drop: Seq[Long] = Seq(0, 0)): UnsignedTransaction = {
      val t = slot.parseCollReg[Long](4)
      val s = state(in)
      val next = in.toUTXO.addValue(nano)
        .setTokens((Seq(in.tokens.head, in.tokens(1) + 1L) ++ w.currency(cash(in) + tokens)): _*)
        .withRegNum(4, longsValue(s.head - 1, s(1) - t(0), s(2) - t(1), s(3) - t(10) + drop.head, s(4) - t(11) + drop(1)))
        .setCreationHeight(h)
      buildAt(ctx, h, Seq(at(op(in, a.sweep), 4, 0), at(slot, 1, 0)) ++ vault, Seq(next), w.runner.getAddress,
        burn = vault.map(v => Token(v.tokens.head.id, 3L)).toSeq)
    }

    /** One loan, bought at the minimum repayment plus `extra`. */
    def lend(in: InputUTXO, price: Long, extra: Long = 0L): (Flow, InputUTXO, InputUTXO, InputUTXO) = {
      val (f, tx) = fill(in, price, quote(in, price) + extra)
      val signed = accepts(w.runner, tx)
      (f, output(signed, 0), output(signed, 1), output(signed, 3))
    }
    def repay(f: Flow, bond: InputUTXO, h: Int): InputUTXO = output(accepts(f.owner, standardRepayTx(f, repayInput(bond),
      repaidBox(f, bond).setCreationHeight(h), returnedBox(f, bond).setCreationHeight(h), h)), 0)
  }

  protected object ContractName {
    def name(a: AccrualPrototype, label: String): Unit = Seq("guard" -> a.guard, "slot" -> a.slot)
      .foreach { case (n, c) => _root_.org.lithosprotocol.sigmafi.specs.harness.ContractSpecBase.nameScript(c, s"prototype $n $label") }
  }
}
