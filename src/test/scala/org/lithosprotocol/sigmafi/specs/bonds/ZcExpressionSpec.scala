package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{Market => StdMarket}
import org.scalatest.propspec.AnyPropSpec

/**
 * The policy, guard and pricing expressions, each run alone as the script of a box shaped like its host. The host's own
 * checks then cannot refuse in their place, so every case shows what the expression itself decides.
 */
class ZcExpressionSpec extends AnyPropSpec with VaultSaleSupport {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val kinds = Seq[Kind](ErgBond, TokenBond)
  private val oracleTerms = Seq(13000L, 30L)

  /** One evaluation: what `SELF` holds, its variables, the outputs and the data inputs. */
  private case class Run(f: Flow, script: Contract, tokens: Seq[Token], regs: Seq[ErgoValue[_]], vars: Seq[(Int, ErgoValue[_])],
                         outputs: Seq[UTXO], data: Seq[InputUTXO]) {
    def allowed: Boolean = {
      val self = vars.foldLeft(inputAt(UTXO(script, 100 * minBox, tokens, regs), f.ctx, 5)) { case (b, (i, v)) => b.withCtxVar(i.toByte, v) }
      val supply = Seq(Token(f.asset, 5L), Token(SigUSD, 200000L), Token(stableToken, 5000L), Token(collateralToken, 200L))
      scriptAllows(buildAt(f.ctx, f.height, Seq(self, funding(f.ctx, f.holder, 1, 10 * slack, supply)), outputs, f.holder.getAddress,
        dataInputs = data), 0)
    }
    def reg(n: Int, v: ErgoValue[_]): Run = copy(regs = regs.updated(n - 4, v))
  }
  private def yes(r: Run): Unit = r.allowed shouldBe true
  private def no(r: Run, why: String): Unit = withClue(s"$why: ")(r.allowed shouldBe false)

  private def longs(v: Seq[Long]) = longsValue(v: _*)
  private def blank = bytesValue(Array.emptyByteArray)

  private def policy(ctx: BlockchainContext, kind: Kind, terms: Seq[Long] = Seq(0L, 1L, 100000L, batchingFee, batchingFee, 13000L, 1000000L, 1L, 30L, 0L, 0L),
                     extra: Seq[Long] = oracleTerms): Run = {
    val f = flow(ctx, kind, extra = extra, liq = scripts(ctx).oracle)
    Run(f, marketOf(ctx, kind).policy, Nil, Seq(blank, longs(terms)), Nil, Seq(UTXO(lenderTree(ctx), minBox), f.bond), Seq(oracleBox(f)))
  }

  private def fillGuard(ctx: BlockchainContext, kind: Kind, extra: Seq[Long] = Seq(13000L, 30L, 14000L)): Run = {
    val f = flow(ctx, kind, extra = extra)
    Run(f, marketOf(ctx, kind).fillGuard, Nil, Seq(longs(f.data)), Nil, Seq(UTXO(lenderTree(ctx), minBox), f.bond), Seq(oracleBox(f)))
  }

  /** Selling 1 unit, or 400 of 1000 shares, at a 5% yield for `paid`; the bond's own box is data input 0. */
  private def yieldAsk(ctx: BlockchainContext, kind: Kind, guarded: Boolean, paid: Long = -1L): Run = {
    val f = flow(ctx, kind, extra = oracleTerms)
    val price = if (paid >= 0L) paid else f.data(0)
    val terms = Seq(1L, 1000000L, 1L, f.expiry, 1L, f.height - 10L, 500L, f.height + 10L, 500L) ++ (if (guarded) Seq(13000L, 30L) else Nil)
    val pay = if (kind == ErgBond) UTXO(otherTree(ctx), price) else UTXO(otherTree(ctx), minBox, Seq(Token(SigUSD, price)))
    Run(f, if (guarded) marketOf(ctx, kind).guardedYieldPricing else marketOf(ctx, kind).yieldPricing, Seq(Token(f.asset, 1L)),
      Seq(blank, longs(terms), blank, bytesValue(f.asset.getBytes)), Seq(0 -> ErgoValue.of(0), 3 -> ErgoValue.of(0)), Seq(pay),
      inputAt(f.bond, ctx, 31) +: (if (guarded) Seq(oracleBox(f)) else Nil))
  }

  // ═══ THE ORACLE ═══════════════════════════════════════════════════════════

  for (kind <- kinds) property(s"$kind: policy, fill guard and sale guard read one fresh, live pool, known by its NFT alone") {
    withCtx { ctx =>
      Seq[(String, Run)]("policy" -> policy(ctx, kind), "fill guard" -> fillGuard(ctx, kind), "sale guard" -> yieldAsk(ctx, kind, guarded = true))
        .foreach { case (name, run) => withClue(s"$name: ") {
          val (f, others) = (run.f, run.data.init)
          def pool(b: InputUTXO*): Run = run.copy(data = others ++ b)
          yes(run)
          yes(pool(oracleBox(f, created = f.height - 30)))
          no(pool(oracleBox(f, created = f.height - 31)), "31 blocks old")
          no(pool(oracleBox(f, created = f.height + 1)), "from the future")
          no(pool(), "none")
          no(pool(oracleBox(f, nft = otherBondAsset)), "another NFT")
          no(pool(oracleBox(f, amount = 2L)), "two of the NFT")
          no(pool(oracleBox(f), inputAt(oracleBox(f).toUTXO, ctx, 21)), "two pools")
          Seq(0L, -1L).foreach(p => no(pool(oracleBox(f, price = p)), s"price $p"))
          no(pool(oracleBox(f, epoch = -1)), "before its first epoch")
        } }
    }
  }

  // ═══ TERMS ════════════════════════════════════════════════════════════════

  for (kind <- kinds) property(s"$kind policy: floor, ages and the bond's own values are held to their range") {
    withCtx { ctx =>
      val run = policy(ctx, kind)
      val terms = Seq(0L, 1L, 100000L, batchingFee, batchingFee, 13000L, 1000000L, 1L, 30L, 0L, 0L)
      Seq(0L, -1L).foreach(floor => no(policy(ctx, kind, terms.updated(5, floor)), s"floor $floor"))
      yes(policy(ctx, kind, terms.updated(8, 100000L), Seq(13000L, 100000L)))
      no(policy(ctx, kind, terms.updated(8, 100001L), Seq(13000L, 100001L)), "an age no rule accepts")
      no(policy(ctx, kind, terms.updated(8, 0L), Seq(13000L, 30L)), "no age")
      def bond(change: UTXO => UTXO): Run = run.copy(outputs = Seq(run.outputs.head, change(run.outputs(1))))
      def reserve(n: Long) = longsValue(n, run.f.start, run.f.maturity)
      no(bond(_.withRegNum(9, reserve(-1L))), "a negative reserve")
      no(bond(_.withRegNum(9, longsValue(run.f.fee, run.f.start, run.f.maturity, 0L))), "four lender values")
      Seq(0L, -1L).foreach(r => no(bond(_.withRegNum(6, longs(run.f.data.updated(0, r)))), s"repayment $r"))
      no(policy(ctx, kind, extra = Seq(13000L)), "no oracle age in the bond")
    }
  }

  for (kind <- kinds) property(s"$kind fill guard: ratios, age, reserve and repayment are held to their range") {
    withCtx { ctx =>
      yes(fillGuard(ctx, kind, Seq(13000L, 30L, 13000L)))
      no(fillGuard(ctx, kind, Seq(13000L, 30L, 12999L)), "a fill below the rule's ratio")
      yes(fillGuard(ctx, kind, Seq(13000L, 100000L, 14000L)))
      no(fillGuard(ctx, kind, Seq(13000L, 100001L, 14000L)), "an age no rule accepts")
      no(fillGuard(ctx, kind, Seq(13000L, 0L, 14000L)), "no age")
      no(fillGuard(ctx, kind, Seq(0L, 30L, 14000L)), "no ratio")
      val run = fillGuard(ctx, kind)
      no(run.copy(outputs = Seq(run.outputs.head, run.outputs(1).withRegNum(9, longsValue(-1L, run.f.start, run.f.maturity)))), "a negative reserve")
      Seq(0L, -1L).foreach(r => no(run.reg(4, longs(run.f.data.updated(0, r))), s"repayment $r"))
    }
  }

  // ═══ PRICES ═══════════════════════════════════════════════════════════════

  for (kind <- kinds; guarded <- Seq(false, true)) property(
    s"$kind ${if (guarded) "guarded " else ""}yield ask: priced against the live bond's own box, in the loan's currency, for the units sold") {
    withCtx { ctx =>
      val run = yieldAsk(ctx, kind, guarded)
      val (f, bond, rest) = (run.f, run.f.bond, run.data.drop(1))
      def state(box: UTXO): Run = run.copy(data = inputAt(box, ctx, 31) +: rest)
      yes(run)
      no(state(bond.setContract(scripts(ctx).vault)), "a settled bond")
      no(state(bond.setContract(otherTree(ctx))), "a look-alike")
      no(state(bond.setTokens(Token(f.asset, 1L) +: f.collateral: _*)), "one unit")
      no(state(bond.setTokens(Token(otherBondAsset, 2L) +: f.collateral: _*)), "another bond")
      no(state(bond.withRegNum(9, longsValue(f.fee, f.start, f.height.toLong))), "a matured bond")
      Seq(0L, -1L).foreach(r => no(state(bond.withRegNum(6, longs(f.data.updated(0, r)))), s"repayment $r"))
      no(yieldAsk(ctx, kind, guarded, if (kind == ErgBond) f.data(0) / 2 else 300L), "half the price")
      if (kind == TokenBond) no(run.copy(outputs = Seq(UTXO(otherTree(ctx), 5 * slack, Seq(Token(stableToken, 40L))))), "other money")
      val terms = run.regs(1).getValue.asInstanceOf[sigma.Coll[Long]].toArray.toSeq
      def term(i: Int, v: Long): Unit = no(run.reg(5, longs(terms.updated(i, v))), s"R5($i) = $v")
      term(4, 0L)
      term(6, -1L)
      term(8, -1L)
      term(7, terms(5))
      no(run.reg(5, longs(terms.updated(4, 1000000001L))), "over 10^9 units a bond")
      if (guarded) { term(9, 0L); term(10, 0L); term(10, 100001L) }
      no(run.copy(vars = Seq(0 -> ErgoValue.of(0), 3 -> ErgoValue.of(9))), "no such data input")
    }
  }

  for (kind <- kinds) property(s"$kind order prices: a badly made yield line or curve prices nothing") {
    withCtx { ctx =>
      val m = ZcStandardSpecBase.compiled(ctx).market(if (kind == ErgBond) StdMarket.Erg else StdMarket.SigUsd)
      def order(script: Contract, payload: Seq[Long], f: Flow = flow(ctx, kind, style = OnClose)): Run =
        Run(f, script, Nil, Seq(longs(f.data), blank, blank, blank, blank, longs(payload)), Nil, Seq(UTXO(lenderTree(ctx), minBox), f.bond), Nil)
      def curve(payload: Long*): Run = order(m.curveOrderPricing, payload)
      val cap = 1000000L
      yes(curve(2000L, cap))
      no(curve(2000L), "no cap")
      no(curve(2000L, -1L), "a negative cap")
      yes(curve(2000L, cap, 500000L, 10L, 600000L, 5000L))
      no(curve(2000L, cap, 500000L, 10L, 600000L), "half a point")
      no(curve(2000L, cap, 500000L, 5000L, 600000L, 10L), "points out of order")
      no(curve(2000L, cap, 500000L, 10L, 600000L, 10L), "two points at one maturity")
      no(curve(2000L, cap, 600000L, 1000L, -1L, 5000L), "a negative yield")
      val twenty = (1 to 20).flatMap(i => Seq(600000L, i * 100L))
      yes(curve(Seq(2000L, cap) ++ twenty: _*))
      no(curve(Seq(2000L, cap) ++ twenty ++ Seq(600000L, 2100L): _*), "21 points")
      def line(payload: Long*): Run = order(m.yieldOrderPricing, payload)
      yes(line(0L, cap, 10L, cap))
      no(line(0L, cap, 10L, cap, 0L), "five values")
      no(line(10L, cap, 10L, cap), "no length")
      no(line(0L, -1L, 10L, cap), "a negative start")
      no(line(0L, cap, 200000L, -1L), "a negative end")
      // Both refuse a bond with nothing left to run or nothing to repay.
      Seq(m.curveOrderPricing -> Seq(2000L, cap), m.yieldOrderPricing -> Seq(0L, cap, 10L, cap)).foreach { case (script, payload) =>
        val run = order(script, payload)
        def bond(change: UTXO => UTXO) = run.copy(outputs = Seq(run.outputs.head, change(run.outputs(1))))
        no(bond(_.withRegNum(9, longsValue(run.f.fee, run.f.start, run.f.height.toLong))), "matured")
        Seq(0L, -1L).foreach(r => no(bond(_.withRegNum(6, longs(run.f.data.updated(0, r)))), s"repayment $r"))
      }
    }
  }

  // ═══ SHAPES THE HOST ALREADY CHECKS ═══════════════════════════════════════

  for (kind <- kinds) property(s"$kind rules, guards and yield asks: a box of the wrong shape is refused without the host's help") {
    withCtx { ctx =>
      val live = flow(ctx, kind)
      val f = live.copy(height = live.maturity.toInt)
      for ((name, rule) <- Seq("auction" -> scripts(ctx).auction, "oracle" -> scripts(ctx).oracle)) withClue(s"$name: ") {
        // Everything goes to a vault that sells it. The host would check the vault's script, tag and path.
        val own = if (kind == ErgBond) 100 * minBox - f.fee else 0L
        val vault = UTXO(scripts(ctx).vault, 100 * minBox - f.fee, f.bond.tokens, Seq(blank, blank) ++ saleRegs(ctx, f.data.head, 30000L, f.height.toLong,
          own, if (kind == ErgBond) Array.emptyByteArray else SigUSD.getBytes), Some(f.height))
        val run = Run(f, rule, f.bond.tokens, f.bond.registers, Seq(1 -> ErgoValue.of(0)), Seq(vault), Nil)
        yes(run)
        yes(run.reg(6, longs(f.data.take(7))))
        no(run.reg(6, longs(f.data.take(6))), "6 terms")
        no(run.reg(9, longsValue(f.fee, f.start, f.maturity, 0L)), "four lender values")
      }
      val guard = fillGuard(ctx, kind)
      yes(guard)
      no(guard.copy(outputs = Seq(guard.outputs.head, guard.outputs(1).withRegNum(9, longsValue(guard.f.fee, guard.f.start, guard.f.maturity, 0L)))), "four lender values")
      for (guarded <- Seq(false, true)) {
        val ask = yieldAsk(ctx, kind, guarded)
        yes(ask)
        no(ask.copy(tokens = ask.tokens :+ Token(stableToken, 1L)), "a second token for sale")
      }
    }
  }

  // ═══ CASES THE PRICE WOULD HIDE ═══════════════════════════════════════════

  for (kind <- kinds) property(s"$kind order prices: a principal over the repayment hides no bad cap or matured bond, and every curve reaches its ends") {
    withCtx { ctx =>
      val m = ZcStandardSpecBase.compiled(ctx).market(if (kind == ErgBond) StdMarket.Erg else StdMarket.SigUsd)
      val f = flow(ctx, kind, style = OnClose, principalValue = if (kind == ErgBond) repaymentErg + 1L else minBox,
        principalAssets = if (kind == ErgBond) Nil else Seq(Token(SigUSD, 701L)))
      def order(script: Contract, payload: Long*): Run =
        Run(f, script, Nil, Seq(longs(f.data), blank, blank, blank, blank, longs(payload)), Nil, Seq(UTXO(lenderTree(ctx), minBox), f.bond), Nil)
      def curve(points: Long*): Run = order(m.curveOrderPricing, 2000L +: points: _*)
      val cap = 1000000L
      yes(curve(0L))
      no(curve(-1L), "a negative cap")
      // The bond has 1000 blocks left: before the first point, after the last, and between two.
      yes(curve(cap, 500000L, 5000L, 600000L, 6000L))
      yes(curve(cap, 500000L, 5L, 600000L, 10L))
      yes(curve(cap, 500000L, -5L, 600000L, 5000L))
      Seq(curve(cap), order(m.yieldOrderPricing, 0L, cap, 10L, cap)).foreach { run =>
        yes(run)
        no(run.copy(outputs = Seq(run.outputs.head, run.outputs(1).withRegNum(9, longsValue(f.fee, f.start, f.height.toLong)))), "matured")
      }
    }
  }

  property("policy and guards: a reserve larger than its bond, or nothing to repay, is refused though the collateral covers") {
    withCtx { ctx =>
      // 100 ERG to repay on $1000 at 0.5 ERG a dollar, with a reserve of 4 ERG: within 5%.
      val f = flow(ctx, ErgBond, repayment = 100L * Parameters.OneErg, collateral = Seq(Token(SigUSD, 100000L)), fee = 4L * Parameters.OneErg,
        extra = Seq(13000L, 30L, 14000L), liq = scripts(ctx).oracle)
      val terms = Seq(0L, 1L, 100000L, batchingFee, batchingFee, 13000L, 1000000L, 1L, 30L, 0L, 0L)
      val ask = Seq(1L, 1000000L, 1L, f.expiry, 1L, f.height - 10L, 500L, f.height + 10L, 500L, 13000L, 30L)
      val m = marketOf(ctx, ErgBond)
      def runs(bond: UTXO): Seq[(String, Run)] = Seq(
        "policy" -> Run(f, m.policy, Nil, Seq(blank, longs(terms)), Nil, Seq(UTXO(lenderTree(ctx), minBox), bond), Seq(oracleBox(f))),
        "fill guard" -> Run(f, m.fillGuard, Nil, Seq(longs(f.data)), Nil, Seq(UTXO(lenderTree(ctx), minBox), bond), Seq(oracleBox(f))),
        "sale guard" -> Run(f, m.guardedYieldPricing, Seq(Token(f.asset, 1L)), Seq(blank, longs(ask), blank, bytesValue(f.asset.getBytes)),
          Seq(0 -> ErgoValue.of(0), 3 -> ErgoValue.of(0)), Seq(UTXO(otherTree(ctx), f.data(0))), Seq(inputAt(bond, ctx, 31), oracleBox(f))))
      runs(f.bond.setValue(f.fee)).foreach { case (name, run) => withClue(s"$name: ")(yes(run)) }
      runs(f.bond.setValue(f.fee - 1L)).foreach { case (name, run) => no(run, name) }
      runs(f.bond.withRegNum(9, longsValue(-1L, f.start, f.maturity))).foreach { case (name, run) => no(run, s"$name, a negative reserve") }
      val free = f.bond.withRegNum(9, longsValue(0L, f.start, f.maturity))
      yes(runs(free).head._2)
      no(runs(free.withRegNum(6, longs(f.data.updated(0, 0L)))).head._2, "policy, nothing to repay")
    }
  }

  for (kind <- kinds; guarded <- Seq(false, true)) property(s"$kind ${if (guarded) "guarded " else ""}yield ask: nothing sold has no price, and other money is no payment however much") {
    withCtx { ctx =>
      val run = yieldAsk(ctx, kind, guarded)
      no(run.copy(vars = run.vars :+ (1 -> ErgoValue.of(1)), outputs = run.outputs :+ UTXO(otherTree(ctx), minBox, Seq(Token(run.f.asset, 1L)))), "nothing sold")
      if (kind == TokenBond) no(run.copy(outputs = Seq(UTXO(otherTree(ctx), minBox, Seq(Token(stableToken, 5000L))))), "other money")
    }
  }
}
