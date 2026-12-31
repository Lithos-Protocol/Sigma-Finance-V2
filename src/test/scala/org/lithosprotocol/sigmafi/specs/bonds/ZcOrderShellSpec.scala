package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.app.Protocol
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{Market => StdMarket}
import org.scalatest.propspec.AnyPropSpec

/**
 * What Order and PricedOrder both check on a fill and a refund, each condition broken alone. PricedOrder repeats
 * Order's checks in its own source, so each must hold in both: a spec of one says nothing about the other.
 */
class ZcOrderShellSpec extends AnyPropSpec with ZcStandardSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val kinds = Seq[Kind](ErgBond, TokenBond)

  private def policies(hashes: Array[Byte]*): ErgoValue[_] = ErgoValue.of(
    sigma.Colls.fromArray(hashes.map(sigma.Colls.fromArray(_)).toArray)(sigma.collRType(sigma.ByteType)),
    ErgoType.collType(org.ergoplatform.appkit.scalaapi.scalaByteType))

  /** The flow's order, changed by `order` and then by `terms` (its R4), with the bond and payout that match it. */
  private def issued(f: Flow, priced: Boolean, order: UTXO => UTXO = identity, terms: Seq[Long] => Seq[Long] = identity): Flow = {
    val data = terms(f.data)
    val fixed = f.order.withRegNum(4, longsValue(data: _*))
    val shell = order(if (!priced) fixed else fixed.setContract(ZcStandardSpecBase.compiled(f.ctx)
      .market(if (f.kind == ErgBond) StdMarket.Erg else StdMarket.SigUsd).pricedOrder)
      .withRegNum(8, policies(alwaysTrue(f.ctx).hashedValueBytes, Array.emptyByteArray)).withRegNum(9, longsValue()))
    val made = inputAt(shell, f.ctx, 0)
    val in = if (priced) made.withCtxVar(2.toByte, liqVar(alwaysTrue(f.ctx))) else made
    f.copy(order = shell, orderIn = in, data = data, unit = f.unit.setTokens(Token(in.id, 1L)),
      bond = f.bond.setValue(shell.value - data(5) + f.fee).setTokens(Token(in.id, 2L) +: shell.tokens: _*)
        .withRegNum(4, bytesValue(in.id.getBytes)).withRegNum(6, longsValue(data: _*)).withRegNum(7, shell.registers(1)),
      principal = f.principal.setValue(data(1) + data(5)).withRegNum(4, bytesValue(in.id.getBytes)))
  }

  /** A fill funded with some of every token, so whatever a case breaks, only the order can refuse it. */
  private def fill(f: Flow, unit: UTXO = null, bond: UTXO = null, principal: UTXO = null, extra: Seq[UTXO] = Nil,
                   height: Int = -1): UnsignedTransaction =
    buildAt(f.ctx, if (height < 0) f.height else height, Seq(f.orderIn, funding(f.ctx, f.holder, 1, 5 * slack,
      Seq(Token(SigUSD, 5000L), Token(stableToken, 5000L), Token(collateralToken, 50L)))),
      Seq(Option(unit).getOrElse(f.unit), Option(bond).getOrElse(f.bond), Option(principal).getOrElse(f.principal)) ++ extra,
      f.holder.getAddress)

  for (kind <- kinds; priced <- Seq(false, true)) {
    val name = s"$kind ${if (priced) "priced order" else "order"}"
    def no(f: Flow, tx: => UnsignedTransaction, why: String): Unit = withClue(s"$why: ")(rejectsAtSigning(f.holder, tx))

    property(s"$name fill: three units and no more, two under the bond's own script and one to the lender") {
      withCtx { ctx =>
        val f = issued(flow(ctx, kind), priced)
        val id = f.asset
        def box(n: Long) = UTXO(otherTree(ctx), minBox, Seq(Token(id, n)))
        accepts(f.holder, fill(f))
        no(f, fill(f, extra = Seq(box(1L))), "a fourth unit")
        no(f, fill(f, bond = f.bond.setTokens(Token(id, 1L) +: f.collateral: _*), extra = Seq(box(1L))), "one of the bond's two elsewhere")
        no(f, fill(f, bond = f.bond.setTokens(Token(stableToken, 2L) +: f.collateral: _*), extra = Seq(box(2L))), "another token in the reserve's place")
        no(f, fill(f, unit = f.unit.setTokens(Token(stableToken, 1L), Token(id, 1L))), "the unit is not first")
        no(f, fill(f, bond = f.bond.setContract(otherTree(ctx))), "the bond's script")
        no(f, fill(f, unit = f.unit.withRegNum(4, ErgoValue.of(1L))), "the unit's name is not bytes")
        no(f, fill(f, unit = f.unit.withRegNum(5, ErgoValue.of(1L))), "the unit's description is not bytes")
        no(f, fill(f, unit = f.unit.withRegNum(6, bytesValue("1".getBytes))), "the unit's decimals")
      }
    }

    property(s"$name fill: the bond holds the collateral and records the order, its borrower, terms and rule") {
      withCtx { ctx =>
        val f = issued(flow(ctx, kind), priced)
        no(f, fill(f, bond = f.bond.subValue(1L)), "one nanoERG of collateral missing")
        no(f, fill(f, bond = f.bond.subValue(f.fee).withRegNum(9, longsValue(-1L, f.start, f.maturity))), "a negative reserve")
        no(f, fill(f, bond = f.bond.setTokens(f.bond.tokens.init :+ (f.bond.tokens.last - 1L): _*)), "one token of collateral missing")
        no(f, fill(f, bond = f.bond.setTokens(f.bond.tokens :+ Token(stableToken, 1L): _*)), "a token slipped in")
        Seq(4, 5, 8).foreach(r => no(f, fill(f, bond = f.bond.withRegNum(r, bytesValue(originOrderId))), s"R$r"))
        for (i <- f.data.indices if !(priced && kind == ErgBond && i == 1))
          no(f, fill(f, bond = f.bond.withRegNum(6, longsValue(f.data.updated(i, f.data(i) + 1L): _*))), s"R6($i)")
        no(f, fill(f, bond = f.bond.withRegNum(6, longsValue(f.data :+ 1L: _*))), "a term added")
        no(f, fill(f, bond = f.bond.withRegNum(9, longsValue(f.fee, f.start, f.maturity, 0L))), "a fourth lender value")
        if (kind == ErgBond) no(f, fill(f, bond = f.bond.withRegNum(7, Protocol.tokensValue(Seq(Token(SigUSD, 1L)))),
          principal = f.principal.setTokens(Token(SigUSD, 1L))), "a token beside an ERG principal")
      }
    }

    property(s"$name fill: the start is within 8 blocks and stamps the bond, the maturity is the order's, and fills stop at the expiry") {
      withCtx { ctx =>
        val f = issued(flow(ctx, kind), priced)
        def at(start: Long, stamp: Long, maturity: Long = f.maturity) =
          f.bond.withRegNum(9, longsValue(f.fee, start, maturity)).setCreationHeight(stamp.toInt)
        accepts(f.holder, fill(f, bond = at(f.start - 8L, f.start - 8L)))
        no(f, fill(f, bond = at(f.start - 9L, f.start - 9L)), "nine blocks old")
        no(f, fill(f, bond = at(f.start + 1L, f.start + 1L)), "a block ahead")
        no(f, fill(f, bond = at(f.start, f.start - 1L)), "stamped before its start")
        Seq(-1L, 1L).foreach(d => no(f, fill(f, bond = at(f.start, f.start, f.maturity + d)), s"maturity off by $d"))
        accepts(f.holder, fill(moveFill(f, (f.expiry - 1L).toInt), height = (f.expiry - 1L).toInt))
        no(f, fill(moveFill(f, f.expiry.toInt), height = f.expiry.toInt), "filled at its expiry")

        // A fixed maturity leaves one full block to repay; an on-close duration is at least 30 blocks.
        def due(after: Long) = issued(flow(ctx, kind, fixedMaturity = ctx.getHeight + 10L + after), priced)
        accepts(f.holder, fill(due(2L)))
        no(f, fill(due(1L)), "matures at the next block")
        def lasting(blocks: Long) = issued(flow(ctx, kind, style = OnClose, duration = blocks), priced)
        accepts(f.holder, fill(lasting(30L)))
        no(f, fill(lasting(29L)), "a 29-block loan")
        no(f, fill(lasting(30L), bond = lasting(30L).bond.withRegNum(9, longsValue(f.fee, f.start, f.start + 31L))), "a longer one than asked")
      }
    }

    property(s"$name fill: the borrower gets the principal and the expiry fee, tagged, and nothing in its place") {
      withCtx { ctx =>
        val f = issued(flow(ctx, kind), priced)
        no(f, fill(f, principal = f.principal.subValue(1L)), "one nanoERG short")
        no(f, fill(f, principal = f.principal.setContract(otherTree(ctx))), "paid to another script")
        no(f, fill(f, principal = f.principal.withRegNum(4, bytesValue(originOrderId))), "another order's tag")
        no(f, fill(f, principal = f.principal.setTokens(f.principal.tokens :+ Token(stableToken, 1L): _*)), "a token slipped in")
        if (kind == TokenBond) no(f, fill(f, principal = f.principal.setTokens(Token(SigUSD, 599L))), "one raw unit short")
      }
    }

    property(s"$name terms: one asset, positive amounts, a funded expiry fee and 7 to 64 values, or no fill") {
      withCtx { ctx =>
        def withTerms(i: Int, v: Long) = issued(flow(ctx, kind), priced, terms = _.updated(i, v))
        def bad(i: Int, v: Long): Unit = { val f = withTerms(i, v); no(f, fill(f), s"R4($i) = $v") }
        bad(0, 0L)
        bad(2, 0L)
        bad(6, 3L)
        bad(5, 1999999L)
        if (kind == ErgBond) {
          bad(1, 0L)
          bad(2, repaymentErg + 1L)
          val tokens = issued(flow(ctx, kind), priced, order = _.withRegNum(5, Protocol.tokensValue(Seq(Token(SigUSD, 600L)))))
          no(tokens, fill(tokens, principal = tokens.principal.setTokens(Token(SigUSD, 600L))), "an ERG order lending a token too")
        } else {
          accepts(lender(ctx), fill(withTerms(1, 0L)))
          bad(1, -1L)
          bad(1, minBox + 1L)
          bad(2, minBox + 1L)
          Seq(Seq(Token(stableToken, 40L)), Seq(Token(SigUSD, 600L), Token(stableToken, 40L)), Nil).foreach { lent =>
            val f = issued(flow(ctx, kind), priced, order = _.withRegNum(5, Protocol.tokensValue(lent)))
            no(f, fill(f, principal = f.principal.setTokens(lent: _*)), s"lending $lent")
          }
        }
        // 0.001 ERG of collateral must be left once the expiry fee is out.
        def left(nano: Long) = issued(flow(ctx, kind, collateralValue = nano), priced)
        accepts(lender(ctx), fill(left(minBox)))
        val poor = left(minBox - 1L)
        no(poor, fill(poor, bond = poor.bond.addValue(1L)), "collateral under a box minimum")
        accepts(lender(ctx), fill(issued(flow(ctx, kind, extra = Seq.fill(57)(1L)), priced)))
        val long = issued(flow(ctx, kind, extra = Seq.fill(58)(1L)), priced)
        no(long, fill(long), "65 terms")
      }
    }

    property(s"$name refund: from the expiry on, everything less the fee, to the borrower, tagged") {
      withCtx { ctx =>
        val f = issued(flow(ctx, kind), priced)
        val back = tagged(borrowerTree(ctx), f.order.value - f.expiryFee, f.orderIn.id, f.order.tokens)
        def tx(refund: UTXO = back, height: Long = f.expiry, from: Flow = f, index: Int = 0) = buildAt(ctx, height.toInt,
          Seq(from.orderIn.withCtxVar(0.toByte, ErgoValue.of(index)), funding(ctx, executor(ctx), 9, slack, Seq(Token(stableToken, 5L)))), Seq(refund), executor(ctx).getAddress)
        def refused(t: => UnsignedTransaction, why: String): Unit = withClue(s"$why: ")(rejectsAtSigning(executor(ctx), t))
        accepts(executor(ctx), tx())
        refused(tx(height = f.expiry - 1L), "a block early")
        refused(tx(back.subValue(1L)), "one nanoERG short")
        refused(tx(back.setTokens(back.tokens.init :+ (back.tokens.last - 1L): _*)), "one token short")
        refused(tx(back.setTokens(back.tokens :+ Token(stableToken, 1L): _*)), "a token slipped in")
        refused(tx(back.setContract(otherTree(ctx))), "to another script")
        refused(tx(back.withRegNum(4, bytesValue(originOrderId))), "another order's tag")
        Seq(-1, 9).foreach(i => refused(tx(index = i), s"output $i"))
        // Terms no fill would take are not refunded for a fee either: only the borrower can take those back.
        val cheap = issued(flow(ctx, kind), priced, terms = _.updated(5, 1999999L))
        refused(tx(tagged(borrowerTree(ctx), cheap.order.value, cheap.orderIn.id, cheap.order.tokens), from = cheap), "a fee under 0.002 ERG")
        val greedy = issued(flow(ctx, kind), priced, terms = t => t.updated(5, f.order.value - minBox + 1L))
        refused(tx(tagged(borrowerTree(ctx), minBox, greedy.orderIn.id, greedy.order.tokens), from = greedy), "a fee that leaves no box")
      }
    }
  }

  for (kind <- kinds) property(s"$kind priced order: the pricing and guard commitments are two, whole, and each runs") {
    withCtx { ctx =>
      val (yes, never) = (alwaysTrue(ctx), neverTrue(ctx))
      def priced(regs: ErgoValue[_], payload: Seq[Long] = Nil) = issued(flow(ctx, kind), priced = true,
        order = _.withRegNum(8, regs).withRegNum(9, longsValue(payload: _*)))
      def vars(f: Flow, pricing: Contract, guard: Contract): Flow =
        f.copy(orderIn = f.orderIn.setCtxVars(ContextVar.of(1.toByte, liqVar(guard)), ContextVar.of(2.toByte, liqVar(pricing))))
      val both = priced(policies(yes.hashedValueBytes, yes.hashedValueBytes))
      accepts(both.holder, fill(vars(both, yes, yes)))
      rejectsAtSigning(both.holder, fill(vars(both, never, yes)))
      rejectsAtSigning(both.holder, fill(vars(both, yes, never)))
      val stopped = priced(policies(yes.hashedValueBytes, never.hashedValueBytes))
      rejectsAtSigning(stopped.holder, fill(vars(stopped, yes, never)))
      // Only the committed expressions run: a lender's own would allow anything.
      rejectsAtSigning(stopped.holder, fill(vars(stopped, yes, yes)))
      val dear = priced(policies(never.hashedValueBytes, Array.emptyByteArray))
      rejectsAtSigning(dear.holder, fill(vars(dear, yes, yes)))
      // The plain order's guard, and the order's own checks beside a guard that allows everything.
      def guarded(by: Contract) = issued(flow(ctx, kind, guard = by), priced = false)
      def ran(f: Flow, by: Contract) = f.copy(orderIn = f.orderIn.withCtxVar(1.toByte, liqVar(by)))
      accepts(stopped.holder, fill(ran(guarded(yes), yes)))
      rejectsAtSigning(stopped.holder, fill(ran(guarded(never), yes)))
      rejectsAtSigning(stopped.holder, fill(guarded(yes)))
      rejectsAtSigning(stopped.holder, fill(ran(guarded(yes), yes), principal = guarded(yes).principal.subValue(1L)))
      // The quote names the market's own token, and one of it.
      if (kind == TokenBond) Seq(Nil, Seq(Token(stableToken, 1L)), Seq(Token(SigUSD, 1L), Token(stableToken, 1L))).foreach { quoted =>
        val f = priced(policies(yes.hashedValueBytes, Array.emptyByteArray))
        val odd = f.order.withRegNum(5, Protocol.tokensValue(quoted))
        val g = issued(flow(ctx, kind), priced = true, order = _ => odd)
        rejectsAtSigning(g.holder, fill(g, bond = g.bond.withRegNum(7, f.order.registers(1))))
      }
      Seq(policies(yes.hashedValueBytes), policies(yes.hashedValueBytes, Array.emptyByteArray, Array.emptyByteArray)).foreach { regs =>
        val f = priced(regs)
        rejectsAtSigning(f.holder, fill(f))
      }
      accepts(both.holder, fill(priced(policies(yes.hashedValueBytes, Array.emptyByteArray), Seq.fill(64)(1L))))
      rejectsAtSigning(both.holder, fill(priced(policies(yes.hashedValueBytes, Array.emptyByteArray), Seq.fill(65)(1L))))
    }
  }

  // ═══ THE ORDER'S SCRIPT ALONE ═════════════════════════════════════════════

  for (kind <- kinds; priced <- Seq(false, true)) property(s"$kind ${if (priced) "priced order" else "order"}, run alone: modes, negative terms and its own consent") {
    withCtx { ctx =>
      def allowed(tx: UnsignedTransaction): Boolean = scriptAllows(tx, 0)
      val f = issued(flow(ctx, kind), priced)
      allowed(fill(f)) shouldBe true
      // An on-close loan in a mode nobody defined, right in every other way.
      val closing = issued(flow(ctx, kind, style = OnClose), priced)
      allowed(fill(closing)) shouldBe true
      allowed(fill(issued(flow(ctx, kind, style = OnClose), priced, terms = _.updated(6, 3L)))) shouldBe false
      if (kind == TokenBond) {
        // The borrower asks for less than nothing: paid the expiry fee alone, or one nanoERG under it.
        val under = issued(flow(ctx, kind), priced, terms = _.updated(1, -1L))
        Seq(0L, -1L).foreach(d => allowed(fill(under, principal = under.principal.setValue(under.data(5) + d))) shouldBe false)
      }
      // A refund reads two terms only, so it must count them itself.
      def refunded(terms: Seq[Long]): Boolean = {
        val in = inputAt(f.order.withRegNum(4, longsValue(terms: _*)), ctx, 0).withCtxVar(0.toByte, ErgoValue.of(0))
        allowed(buildAt(ctx, f.expiry.toInt, Seq(in, funding(ctx, executor(ctx), 9)),
          Seq(tagged(borrowerTree(ctx), f.order.value - f.expiryFee, in.id, f.order.tokens)), executor(ctx).getAddress))
      }
      refunded(f.data.take(7)) shouldBe true
      refunded(f.data.take(6)) shouldBe false
      refunded(f.data.take(7) ++ Seq.fill(57)(1L)) shouldBe true
      refunded(f.data.take(7) ++ Seq.fill(58)(1L)) shouldBe false
      // An order whose borrower script is its own is not its own consent.
      val self = inputAt(f.order.withRegNum(6, bytesValue(hashOf(f.order.contract))), ctx, 0)
      allowed(buildAt(ctx, f.height, Seq(self, funding(ctx, executor(ctx), 9)), Seq(UTXO(otherTree(ctx), minBox)), executor(ctx).getAddress)) shouldBe false
    }
  }

  property("priced order, run alone: a token loan is paid in its own token, for a real quote, with the ERG the order names") {
    withCtx { ctx =>
      val f = issued(flow(ctx, TokenBond), priced = true)
      def paid(tokens: Seq[Token], g: Flow = f): Boolean = scriptAllows(fill(g, bond = g.bond.withRegNum(7, Protocol.tokensValue(tokens)),
        principal = g.principal.setTokens(tokens: _*)), 0)
      paid(Seq(Token(SigUSD, 600L))) shouldBe true
      // The lender chooses what the bond records, so the order must know its own token.
      paid(Seq(Token(stableToken, 600L))) shouldBe false
      paid(Seq(Token(SigUSD, 600L), Token(stableToken, 1L))) shouldBe false
      // `Token` refuses a zero amount, so this quote is written out.
      def quote(n: Long): ErgoValue[_] = ErgoValue.of(sigma.Colls.fromArray(Array((sigma.Colls.fromArray(SigUSD.getBytes), n)))(
        sigma.data.RType.pairRType(sigma.collRType(sigma.ByteType), sigma.LongType)),
        ErgoType.pairType(ErgoType.collType(org.ergoplatform.appkit.scalaapi.scalaByteType), org.ergoplatform.appkit.scalaapi.scalaLongType))
      def asking(n: Long): Flow = issued(flow(ctx, TokenBond), priced = true, order = _.withRegNum(5, quote(n)))
      paid(Seq(Token(SigUSD, 1L)), asking(1L)) shouldBe true
      paid(Seq(Token(SigUSD, 1L)), asking(0L)) shouldBe false
      paid(Seq(Token(SigUSD, 1L)), asking(-1L)) shouldBe false
      val more = f.data.updated(1, f.data(1) + 1L)
      scriptAllows(fill(f, bond = f.bond.withRegNum(6, longsValue(more: _*)), principal = f.principal.addValue(1L)), 0) shouldBe false
      // An ERG order that also asks for a token would never see it: the bond is free to record none.
      val erg = issued(flow(ctx, ErgBond), priced = true)
      scriptAllows(fill(erg), 0) shouldBe true
      val both = issued(flow(ctx, ErgBond), priced = true, order = _.withRegNum(5, quote(600L)))
      scriptAllows(fill(both, bond = both.bond.withRegNum(7, erg.order.registers(1))), 0) shouldBe false
    }
  }
}
