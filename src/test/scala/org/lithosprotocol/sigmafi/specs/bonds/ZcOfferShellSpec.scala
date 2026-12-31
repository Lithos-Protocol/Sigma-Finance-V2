package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{Market => StdMarket}
import org.scalatest.propspec.AnyPropSpec

/**
 * The lend offer's script alone. An order, an ask or a share mint beside it refuses most of these cases too, but the
 * offer names none of the asks and cannot see whether the others ran, so each check it makes is shown to be its own.
 * The policy accepts everything.
 */
class ZcOfferShellSpec extends AnyPropSpec with ZcStandardSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val kinds = Seq[Kind](ErgBond, TokenBond)
  private val capital = 1000L
  private val budget = 900000000L
  private val reward = 200000000L

  private def ownerHash(ctx: BlockchainContext): Array[Byte] = hashOf(lenderTree(ctx))
  private def baseTerms(ctx: BlockchainContext, kind: Kind): Seq[Long] =
    Seq(0L, 1L, 100000L, batchingFee, batchingFee, 13000L, ctx.getHeight + 5000L, 1L, 30L, 0L, 1000000L) ++
      (if (kind == ErgBond) Nil else Seq(capital, budget, 100L, reward))

  /** An offer whose R7 is `fractional`, delivered to `alwaysTrue` as its mint when there is one. */
  private def offer(ctx: BlockchainContext, kind: Kind, terms: Seq[Long] = null, fractional: Seq[Long] = Nil): UTXO = {
    val regs = Seq(bytesValue(ownerHash(ctx)), longsValue(Option(terms).getOrElse(baseTerms(ctx, kind)): _*),
      bytesValue(offerRules(alwaysTrue(ctx))), longsValue(fractional: _*),
      if (fractional.isEmpty) textsValue() else textsValue("name", "about", "0"),
      bytesValue(if (fractional.isEmpty) Array.emptyByteArray else hashOf(alwaysTrue(ctx))))
    if (kind == ErgBond) UTXO(marketOf(ctx, kind).offer, slack, Nil, regs)
    else UTXO(marketOf(ctx, kind).offer, Parameters.OneErg, Seq(Token(SigUSD, capital)), regs)
  }
  private def termsOf(box: UTXO): Seq[Long] = box.parseCollReg[Long](1).toSeq

  /** The offer less `price` and at most `out` nanoERG beside its fee and the price. */
  private def left(kind: Kind, box: UTXO, id: ErgoId, price: Long, out: Long): UTXO = {
    val t = termsOf(box)
    val next = offerSuccessor(box, id)
    if (kind == ErgBond) next.subValue(t(3) + price + out)
    else {
      val kept = box.tokens.head.amount - price
      next.subValue((BigInt(t(14)) * price / t(11)).toLong + out).setTokens((if (kept > 0L) Seq(Token(SigUSD, kept)) else Nil): _*)
    }
  }

  private def supply(more: Token*): Seq[Token] =
    Seq(Token(SigUSD, 5000L), Token(stableToken, 5000L), Token(collateralToken, 500L)) ++ more
  private def allows(tx: UnsignedTransaction): Boolean = scriptAllows(tx, 1)
  private def yes(tx: UnsignedTransaction, why: String = "the good one"): Unit = withClue(s"$why: ")(allows(tx) shouldBe true)
  private def no(tx: UnsignedTransaction, why: String): Unit = withClue(s"$why: ")(allows(tx) shouldBe false)

  // ═══ A NEW BOND ═══════════════════════════════════════════════════════════

  /** What `f` becomes when `order` is the box that mints it. */
  private def mintedBy(f: Flow, order: UTXO): Flow = {
    val in = inputAt(order, f.ctx, 0)
    f.copy(order = order, orderIn = in, unit = f.unit.setTokens(Token(in.id, 1L)),
      bond = f.bond.setTokens(Token(in.id, 2L) +: f.collateral: _*).withRegNum(4, bytesValue(in.id.getBytes)))
  }

  /** `box` is input 1, the order input 0. Outputs: delivery, bond, principal, continuation. */
  private def fill(f: Flow, box: UTXO, unit: UTXO => UTXO = identity, bond: UTXO => UTXO = identity, next: UTXO => UTXO = identity,
                   vars: Seq[(Int, ErgoValue[_])] = Nil, price: Long = -1L): UnsignedTransaction = {
    val ctx = f.ctx
    val fractional = box.parseCollReg[Long](3).toSeq
    val in = vars.foldLeft(inputAt(box, ctx, 1).withCtxVar(0.toByte, ErgoValue.of(3)).withCtxVar(1.toByte, liqVar(alwaysTrue(ctx)))) {
      case (b, (i, v)) => b.withCtxVar(i.toByte, v)
    }
    val paid = if (price >= 0L) price else if (f.kind == ErgBond) f.data(1) else 600L
    val funded = if (fractional.isEmpty) minBox else 2 * minBox + fractional(1) + fractional(2)
    val delivery = if (fractional.isEmpty) offerDelivery(f.unit, in.id)
      else UTXO(alwaysTrue(ctx), funded, f.unit.tokens, eip4() ++ Seq(bytesValue(ownerHash(ctx) ++ in.id.getBytes), longsValue(fractional: _*), box.registers(4)))
    buildAt(ctx, f.height, Seq(f.orderIn, in, funding(ctx, executor(ctx), 9, 5 * slack, supply())), Seq(unit(delivery), bond(f.bond), f.principal,
      next(left(f.kind, box, in.id, paid, funded + f.fee + (if (f.kind == ErgBond) 0L else minBox)))), executor(ctx).getAddress)
  }

  for (kind <- kinds) property(s"$kind new bond: only a standard order at input 0 vouches for it, for one unit of what that order mints") {
    withCtx { ctx =>
      val f = flow(ctx, kind)
      val box = offer(ctx, kind)
      yes(fill(f, box))
      val priced = ZcStandardSpecBase.compiled(ctx).market(if (kind == ErgBond) StdMarket.Erg else StdMarket.SigUsd).pricedOrder
      yes(fill(mintedBy(f, f.order.setContract(priced)), box), "a priced order")
      no(fill(mintedBy(f, f.order.setContract(otherTree(ctx))), box), "a box that is no order")
      no(fill(f, box, unit = _.setTokens(Token(stableToken, 1L)), bond = _.setTokens(Token(stableToken, 2L) +: f.collateral: _*)),
        "a unit and a bond of something the order did not mint")
      no(fill(f, box, unit = _.setTokens(Token(f.asset, 2L))), "two units delivered as one bond")
      no(fill(f, box, unit = _.addToken(Token(stableToken, 1L))), "a token beside the unit")
    }
  }

  for (kind <- kinds) property(s"$kind new bond: neither a share request nor a matured bond gets round the yield") {
    withCtx { ctx =>
      val f = flow(ctx, kind)
      val greedy = offer(ctx, kind, baseTerms(ctx, kind).updated(0, 1000000000L))
      no(fill(f, greedy), "a yield nobody pays")
      // Shares are priced by the count in their request. Here there are none, so a count of zero would make any price fair.
      val request = inputAt(UTXO(marketOf(ctx, kind).dutchMint, slack, Seq(Token(f.asset, 1L)), eip4() ++
        Seq(bytesValue(ownerHash(ctx)), longsValue(0L, 2000000L, 2000000L, 15000L, 10000L, 300L, 500L, 100L), textsValue("a", "b", "0"))), ctx, 10)
      no(fill(f, greedy, vars = Seq(6 -> bytesValue(request.bytes))), "a request for no shares named beside a new bond")
      val anyRules = offerRules(alwaysTrue(ctx), alwaysTrue(ctx))
      no(fill(f, greedy.withRegNum(6, bytesValue(anyRules)), vars = Seq(8 -> longsValue(f.data.head * 1000L, 1L, f.maturity))), "a claim named beside a new bond")
      // The lender's own bounds let a bond past its maturity through.
      val open = offer(ctx, kind, baseTerms(ctx, kind).updated(1, -100L))
      def due(at: Long) = fill(f, open, bond = _.withRegNum(9, longsValue(f.fee, f.start, at)))
      yes(due(f.height + 1L), "a block left")
      no(due(f.height.toLong), "matured")
      if (kind == ErgBond) {
        val any = offer(ctx, kind, baseTerms(ctx, kind).updated(7, 0L))
        def lent(n: Long) = fill(f, any, bond = _.withRegNum(6, longsValue(f.data.updated(1, n): _*)), price = n)
        yes(lent(1L), "one nanoERG lent")
        no(lent(0L), "a fee and a reserve paid for a loan of nothing")
      }
    }
  }

  for (kind <- kinds) property(s"$kind terms: an offer of the wrong shape never fills") {
    withCtx { ctx =>
      val f = flow(ctx, kind)
      val box = offer(ctx, kind)
      if (kind == ErgBond) no(fill(f, offer(ctx, kind, baseTerms(ctx, kind).take(9))), "9 terms")
      val record = offerRules(alwaysTrue(ctx))
      yes(fill(f, box.withRegNum(6, bytesValue(record ++ originOrderId))), "both rules and a predecessor")
      no(fill(f, box.withRegNum(6, bytesValue(record :+ 1.toByte))), "both rules and one byte")
      no(fill(f, box.withRegNum(6, bytesValue(record.take(32)))), "a policy alone")
      def into(n: Int) = fill(f, offer(ctx, kind, fractional = Seq(1000L, 2000000L, 2000000L) ++ Seq.fill(n - 3)(1L)))
      yes(into(3), "3 mint terms")
      yes(into(16), "16 mint terms")
      no(into(17), "17 mint terms")
    }
  }

  // ═══ WHAT STAYS IN THE BOX ════════════════════════════════════════════════

  property("ERG capital: an offer that holds a token, or would, never fills") {
    withCtx { ctx =>
      val f = flow(ctx, ErgBond)
      val box = offer(ctx, ErgBond)
      no(fill(f, box.addToken(Token(stableToken, 5L)), next = _.setTokens()), "the offer's token taken by the batcher")
      no(fill(f, box, next = _.addToken(Token(stableToken, 5L))), "a token slipped into the continuation")
    }
  }

  property("token capital: only the repayment token counts, never more than the original, and the rest stays whole") {
    withCtx { ctx =>
      val f = flow(ctx, TokenBond)
      val box = offer(ctx, TokenBond)
      yes(fill(f, box))
      no(fill(f, box.addToken(Token(stableToken, 5L)), next = _.setTokens(Token(SigUSD, 400L))), "the offer's second token taken by the batcher")
      no(fill(f, box.setTokens(Token(stableToken, capital)), next = _.setTokens(Token(SigUSD, 400L))), "capital in another token")
      no(fill(f, box.setTokens(Token(SigUSD, capital + 1L))), "more capital than the budgets were set for")
      no(fill(f, box, next = _.setTokens(Token(stableToken, 400L))), "other money left in its place")
      no(fill(f, box, next = _.addToken(Token(stableToken, 1L))), "a token slipped in")
    }
  }

  property("token fees: the refund fee, the reward and the ERG left are held to their range by themselves") {
    withCtx { ctx =>
      val f = flow(ctx, TokenBond)
      def terms(i: Int, v: Long) = offer(ctx, TokenBond, baseTerms(ctx, TokenBond).updated(i, v))
      yes(fill(f, terms(3, 2000000L)), "a refund fee at its floor")
      no(fill(f, terms(3, 1999999L)), "one under it")
      // The batcher adds the delivery and the reserve itself, so its reward alone uses up what this fill may spend.
      def spent(rewards: Long) = {
        val o = terms(14, rewards)
        fill(f, o, next = _.setValue(o.value - (BigInt(rewards) * 600L / capital).toLong))
      }
      yes(spent(budget - 1L), "a reward under the budget")
      no(spent(budget), "a reward that is all of it")
      // The box minimum and the refund fee must be left: 0.006 ERG here.
      val out = reward * 600L / capital + 2 * minBox + f.fee
      yes(fill(f, offer(ctx, TokenBond).setValue(out + minBox + batchingFee)), "just enough ERG left")
      no(fill(f, offer(ctx, TokenBond).setValue(out + minBox + batchingFee - 1L)), "one nanoERG less")
    }
  }

  // ═══ AN EXISTING BOND, OR SHARES OF ONE ═══════════════════════════════════

  /**
   * Buys `units` of what the ask holds for `price`. Any box may be the ask, so it runs no rule of its own here. Inputs: ask,
   * offer. Outputs: payout, delivery, continuation.
   */
  private def buy(f: Flow, box: UTXO, selling: Token, delivered: Token = null, price: Long = -1L, money: ErgoId = SigUSD,
                  request: InputUTXO = null): UnsignedTransaction = {
    val ctx = f.ctx
    val paid = if (price >= 0L) price else if (f.kind == ErgBond) 6 * Parameters.OneErg else 600L
    val ask = inputAt(UTXO(otherTree(ctx), minBox, Seq(selling), Seq(bytesValue(hashOf(otherTree(ctx))))), ctx, 2)
    val out = Option(delivered).getOrElse(selling)
    val base = Seq(0 -> 2, 2 -> 0, 3 -> 0, 5 -> 1, 7 -> 0).foldLeft(inputAt(box, ctx, 1)) { case (b, (i, v)) => b.withCtxVar(i.toByte, ErgoValue.of(v)) }
      .withCtxVar(1.toByte, liqVar(alwaysTrue(ctx))).withCtxVar(4.toByte, bytesValue(f.orderIn.bytes))
    val in = if (request == null) base else base.withCtxVar(6.toByte, bytesValue(request.bytes))
    val regs = Seq(bytesValue(ask.id.getBytes), ErgoValue.of(out.amount))
    val payout = if (f.kind == ErgBond) UTXO(otherTree(ctx), paid, Nil, regs) else UTXO(otherTree(ctx), minBox, Seq(Token(money, paid)), regs)
    buildAt(ctx, f.height + 300, Seq(ask, in, funding(ctx, executor(ctx), 9, 5 * slack, supply(Token(f.asset, 5L)))),
      Seq(payout, offerDelivery(UTXO(lenderTree(ctx), minBox, Seq(out)), in.id), left(f.kind, box, in.id, paid, if (f.kind == ErgBond) minBox else 2 * minBox)),
      executor(ctx).getAddress, Seq(inputAt(f.bond, ctx, 31)))
  }

  for (kind <- kinds) property(s"$kind existing bond: one unit of that bond, sold by the ask that is paid, in the loan's own money") {
    withCtx { ctx =>
      val f = flow(ctx, kind)
      val box = offer(ctx, kind)
      val unit = Token(f.asset, 1L)
      yes(buy(f, box, unit))
      val priced = ZcStandardSpecBase.compiled(ctx).market(if (kind == ErgBond) StdMarket.Erg else StdMarket.SigUsd).pricedOrder
      val g = mintedBy(f, f.order.setContract(priced))
      yes(buy(g, box, Token(g.asset, 1L)), "a bond a priced order made")
      no(buy(f, box, Token(stableToken, 1L)), "a unit of something else, beside a good bond")
      no(buy(f, box, Token(f.asset, 2L)), "two units as one bond")
      no(buy(f, box, Token(stableToken, 1L), delivered = unit), "a unit the paid ask did not sell")
      if (kind == TokenBond) no(buy(f, box, unit, money = stableToken), "paid in other money")
    }
  }

  property("ERG existing bond: a unit split on delivery is not paid for by the box that delivers it") {
    withCtx { ctx =>
      // A seller naming the mint's script as its own can be paid by the very request the offer asked for.
      val f = flow(ctx, ErgBond)
      val box = offer(ctx, ErgBond, fractional = Seq(1000L, 2000000L, 2000000L))
      val price = 6 * Parameters.OneErg
      val funded = 6 * minBox
      val ask = inputAt(UTXO(otherTree(ctx), minBox, Seq(Token(f.asset, 1L)), Seq(bytesValue(hashOf(alwaysTrue(ctx))))), ctx, 2)
      def tx(apart: Boolean) = {
        val last = if (apart) 2 else 1
        val in = Seq(0 -> last, 2 -> 0, 3 -> 0, 5 -> 0, 7 -> (if (apart) 1 else 0)).foldLeft(inputAt(box, ctx, 1)) { case (b, (i, v)) =>
          b.withCtxVar(i.toByte, ErgoValue.of(v)) }.withCtxVar(1.toByte, liqVar(alwaysTrue(ctx))).withCtxVar(4.toByte, bytesValue(f.orderIn.bytes))
        val paid = Seq(bytesValue(ask.id.getBytes), ErgoValue.of(1L))
        val request = UTXO(alwaysTrue(ctx), price, Seq(Token(f.asset, 1L)), paid ++ Seq(utf8("0"),
          bytesValue(ownerHash(ctx) ++ in.id.getBytes), box.registers(3), box.registers(4)))
        val outputs = (request +: (if (apart) Seq(UTXO(alwaysTrue(ctx), price, Nil, paid)) else Nil)) :+ left(ErgBond, box, in.id, price, funded)
        buildAt(ctx, f.height + 300, Seq(ask, in, funding(ctx, executor(ctx), 9, 5 * slack)), outputs, executor(ctx).getAddress, Seq(inputAt(f.bond, ctx, 31)))
      }
      yes(tx(apart = true), "two boxes")
      no(tx(apart = false), "one box as payment and delivery")
    }
  }

  for (kind <- kinds) property(s"$kind shares: of the one bond their request held, never more than there are, and always to the owner") {
    withCtx { ctx =>
      val f = flow(ctx, kind)
      def request(held: Token*) = inputAt(UTXO(marketOf(ctx, kind).dutchMint, 6 * minBox, held, eip4() ++ Seq(bytesValue(ownerHash(ctx)),
        longsValue(10L, 2000000L, 2000000L, 15000L, 10000L, 300L, 500L, 100L), textsValue("a", "b", "0"))), ctx, 10)
      def shares(r: InputUTXO, n: Long, box: UTXO = offer(ctx, kind)) = buy(f, box, Token(r.id, n), request = r)
      val good = request(Token(f.asset, 1L))
      yes(shares(good, 10L), "every share")
      no(shares(good, 11L), "one share more than the bond has")
      yes(shares(good, 10L, offer(ctx, kind, fractional = Seq(1000L, 2000000L, 2000000L))), "an offer that has units split delivers shares as they are")
      no(shares(good, 10L, offer(ctx, kind, fractional = Seq(1000L, 2000000L))), "an offer with two mint terms, which a share purchase does not read")
      no(shares(request(Token(stableToken, 1L)), 10L), "shares of another bond")
      no(shares(request(Token(f.asset, 1L), Token(stableToken, 1L)), 10L), "a request holding more than the unit")
    }
  }
}
