package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{OnSale, SettleNow, StandardProtocol}
import org.scalatest.propspec.AnyPropSpec

import scala.util.Random

/**
 * ZC_Standard_AuctionLiquidation and ZC_Standard_ERG_SigUSD_Liquidation, run by the bond. Amounts are written out where
 * a reader can check them, and the client's own reading of the rules (`liquidationOf`) is held to the contracts.
 */
class ZcStandardLiquidationSpec extends AnyPropSpec with ZcStandardSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val kinds = Seq[Kind](ErgBond, TokenBond)
  private val Length = 1440
  private val oracleRate = 500000000L

  private def erg(s: String): Long = (BigDecimal(s) * BigDecimal(1000000000L)).toLongExact

  /** A live bond on one of the two rules. The auction's opening sits at payload 0 for one and 3 for the other. */
  private case class Case(f: Flow, bond: InputUTXO) {
    val isErg: Boolean = f.kind == ErgBond
    val maturity: Int = f.maturity.toInt
    val nano: Long = bond.value - f.fee
    val collateral: Seq[Token] = bond.tokens.drop(1)

    /** The vault holding `n` of the loan's currency; a token vault keeps 0.001 ERG beside it. */
    def vault(n: Long, value: Long = minBox): UTXO =
      if (isErg) vaultBox(f, bond.id, n, Seq.empty, 1.toByte) else vaultBox(f, bond.id, value, Seq(Token(SigUSD, n)), 1.toByte)
    /** The borrower's share of a sale: `n` of the loan's currency. */
    def back(n: Long): UTXO = if (isErg) borrowerPart(f, bond, n) else borrowerPart(f, bond, minBox, Seq(Token(SigUSD, n)))
    def whole: UTXO = proceedsBox(f, bond)
    def tx(height: Int, vault: UTXO, back: Option[UTXO], data: Seq[InputUTXO] = Nil, by: ErgoProver = null,
           index: Option[Int] = Some(1)): UnsignedTransaction =
      settleTx(f, bond, height, vault, back, data, Seq(Token(SigUSD, 100000L), Token(stableToken, 5L)), by, index)
    def ok(height: Int, vault: UTXO, back: Option[UTXO], data: Seq[InputUTXO] = Nil): SignedTransaction =
      accepts(executor(f.ctx), tx(height, vault, back, data))
    def no(height: Int, vault: UTXO, back: Option[UTXO], data: Seq[InputUTXO] = Nil, index: Option[Int] = Some(1)): Unit =
      rejectsAtSigning(executor(f.ctx), tx(height, vault, back, data, index = index))
  }

  private def live(f: Flow): Case = Case(f, spendOutput(filled(f), 1))

  private def rulesOf(ctx: BlockchainContext): Seq[(String, Contract, Option[Long] => Seq[Long])] = Seq(
    ("auction rule", scripts(ctx).auction, _.toSeq),
    // The fill guard's minimum sits between the oracle terms and the opening. It is large here so that reading it
    // as the opening would show.
    ("oracle rule", scripts(ctx).oracle, o => Seq(15000L, 30L) ++ o.toSeq.flatMap(x => Seq(90000L, x))))

  /** Collateral that does not cover the debt in the loan's own currency: 5 ERG or $4, and 100 unpriced tokens. */
  private def shortOf(ctx: BlockchainContext, kind: Kind, rule: Contract, payload: Seq[Long]): Case = live(flow(ctx, kind,
    collateralValue = erg("5"), collateral = defaultCollateral ++ (if (kind == ErgBond) Nil else Seq(Token(SigUSD, 400L))),
    liq = rule, extra = payload))

  /** Runs `check` for both rules in both markets. */
  private def everywhere(check: (BlockchainContext, Kind, Contract, Option[Long] => Seq[Long]) => Unit): Unit =
    withCtx { ctx =>
      for (kind <- kinds; (name, rule, payload) <- rulesOf(ctx)) withClue(s"$name, $kind: ")(check(ctx, kind, rule, payload))
    }

  // ═══ FROM MATURITY: THE AUCTION ═══════════════════════════════════════════

  property("auction: the price falls in a straight line from 300% to the debt over 1440 blocks, and the borrower gets what is over it") {
    everywhere { (ctx, kind, rule, payload) =>
      val c = shortOf(ctx, kind, rule, payload(None))
      // 7 ERG or 700 raw SigUSD repaid: the debt is 7.35, the opening 21, and each block takes 13.65 / 1440 off.
      val unit = if (c.isErg) 10000000L else 1L
      val debt = 735L * unit
      Seq(0 -> 2100L, 720 -> 1418L, 1440 -> 735L, 5000 -> 735L).foreach { case (after, hundredths) =>
        val at = c.maturity + after
        // 720 blocks in, the price is exactly 14.175: 1417.5 hundredths, rounded up in raw SigUSD.
        val price = if (after == 720 && c.isErg) 14175000000L else hundredths * unit
        ruleAt(c.f, c.bond, at) match {
          case s: OnSale => s shouldBe OnSale(price, debt, c.maturity.toLong + Length)
          case s: SettleNow => after should be >= Length; s.whole shouldBe true
        }
        val due = price - debt
        if (due == 0L) c.ok(at, c.vault(debt), None)
        else {
          c.ok(at, c.vault(debt), Some(c.back(due)))
          c.no(at, c.vault(debt), Some(c.back(due - 1L)))
          c.no(at, c.vault(debt - 1L), Some(c.back(due + 1L)))
          // What the borrower is due cannot be moved to the lender, in part or by leaving their output out.
          c.no(at, c.vault(debt + 1L), Some(c.back(due - 1L)))
          c.no(at, c.vault(price), None)
        }
        c.no(at, c.vault(debt - 1L), None)
      }
      // The price only falls: a purchase priced at one height is still good later, and never earlier.
      val price = ruleAt(c.f, c.bond, c.maturity + 100).asInstanceOf[OnSale]
      Seq(100 -> true, 101 -> true, 1400 -> true, 99 -> false, 0 -> false).foreach { case (after, good) =>
        val (v, b) = (c.vault(price.debt), Some(c.back(price.due)))
        if (good) c.ok(c.maturity + after, v, b) else c.no(c.maturity + after, v, b)
      }
    }
  }

  property("auction: before maturity nothing can be sold, split or taken") {
    withCtx { ctx =>
      for (kind <- kinds) {
        val rich = live(flow(ctx, kind, collateral = Seq(Token(SigUSD, 2000L))))
        val poor = shortOf(ctx, kind, scripts(ctx).auction, Nil)
        val oracle = Seq(oracleBox(rich.f, created = rich.maturity - 1))
        for (c <- Seq(rich, poor); at <- Seq(c.f.height, c.maturity - 1)) {
          c.no(at, c.whole, None, oracle)
          c.no(at, c.vault(if (c.isErg) erg("7.35") else 735L), Some(c.back(if (c.isErg) erg("60") else 60000L)), oracle)
        }
      }
    }
  }

  property("auction: the lender gets all the collateral only once 1440 blocks passed with no buyer") {
    everywhere { (ctx, kind, rule, payload) =>
      val c = shortOf(ctx, kind, rule, payload(None))
      Seq(0, 1, Length - 1).foreach(after => c.no(c.maturity + after, c.whole, None))
      Seq(Length, Length + 50000).foreach(after => c.ok(c.maturity + after, c.whole, None))
      val end = c.maturity + Length
      c.no(end, c.whole.subValue(1L), None)
      c.no(end, c.whole.setTokens(c.whole.tokens.dropRight(1): _*), None)
      c.no(end, c.whole.setTokens(c.whole.tokens.init :+ (c.whole.tokens.last - 1L): _*), None)
      // A buyer may still pay the debt until someone settles it.
      c.ok(end, c.vault(if (c.isErg) erg("7.35") else 735L), None)
    }
  }

  property("auction: the opening is the borrower's within 300% to 1000%, and no value stops a sale or a settlement") {
    everywhere { (ctx, kind, rule, payload) =>
      Seq(None -> 30000L, Some(0L) -> 30000L, Some(-1L) -> 30000L, Some(Long.MinValue) -> 30000L, Some(29999L) -> 30000L,
        Some(30001L) -> 30001L, Some(100000L) -> 100000L, Some(100001L) -> 100000L, Some(Long.MaxValue) -> 100000L)
        .foreach { case (asked, bps) =>
          withClue(s"$asked: ") {
            val c = shortOf(ctx, kind, rule, payload(asked))
            val price = if (c.isErg) 700000L * bps else ceilDiv(BigInt(7L) * bps, 100)
            val debt = if (c.isErg) erg("7.35") else 735L
            ruleAt(c.f, c.bond, c.maturity) shouldBe OnSale(price, debt, c.maturity.toLong + Length)
            c.ok(c.maturity, c.vault(debt), Some(c.back(price - debt)))
            c.no(c.maturity, c.vault(debt), Some(c.back(price - debt - 1L)))
            c.ok(c.maturity + Length, c.whole, None)
          }
        }
    }
  }

  property("auction: the borrower's part goes to their own script, tagged, in the loan's currency, and never doubles as the vault") {
    everywhere { (ctx, kind, rule, payload) =>
      val c = shortOf(ctx, kind, rule, payload(None))
      val s = ruleAt(c.f, c.bond, c.maturity + 10).asInstanceOf[OnSale]
      val (at, vault, back) = (c.maturity + 10, c.vault(s.debt), c.back(s.due))
      c.ok(at, vault, Some(back))
      Seq(back.setContract(otherTree(ctx)), back.setContract(lenderTree(ctx)), back.withRegNum(4, bytesValue(originOrderId)),
        back.withRegNum(4, ErgoValue.of(1L))).foreach(b => c.no(at, vault, Some(b)))
      Seq(None, Some(0), Some(2), Some(-1), Some(99)).foreach(i => c.no(at, vault, Some(back), index = i))
      // Other money is not the loan's currency.
      if (!c.isErg) {
        c.no(at, vault, Some(borrowerPart(c.f, c.bond, minBox, Seq(Token(stableToken, 5L)))))
        c.no(at, vault, Some(borrowerPart(c.f, c.bond, erg("30"))))
        c.no(at, c.vault(s.debt, minBox - 1L), Some(back))
      }
      // Nothing may be slipped into the vault: a share vault would take it for a lot.
      c.no(at, vault.setTokens(vault.tokens :+ Token(stableToken, 1L): _*), Some(back))
      // The host's own checks still hold.
      Seq(vault.setContract(otherTree(ctx)), vault.withRegNum(5, ErgoValue.of(0.toByte)), vault.withRegNum(4, bytesValue(originOrderId)))
        .foreach(v => c.no(at, v, Some(back)))
    }
  }

  property("auction: a borrower whose script is the vault's cannot have one output counted twice") {
    everywhere { (ctx, kind, rule, payload) =>
      val f0 = flow(ctx, kind, collateralValue = erg("5"), liq = rule, extra = payload(None))
      val hash = bytesValue(scripts(ctx).vault.hashedPropBytes)
      val made = inputAt(f0.bond.withRegNum(5, hash), ctx, 31)
      val c = Case(f0, made)
      val s = ruleAt(f0, made, c.maturity).asInstanceOf[OnSale]
      val vault = c.vault(s.price)
      rejectsAtSigning(executor(ctx), settleTx(f0, made, c.maturity, vault, Some(UTXO(otherTree(ctx), minBox)),
        funds = Seq(Token(SigUSD, 100000L)), backIndex = Some(0)))
    }
  }

  property("auction: the borrower buys their own collateral back on the same terms as anyone") {
    everywhere { (ctx, kind, rule, payload) =>
      val c = shortOf(ctx, kind, rule, payload(None))
      val s = ruleAt(c.f, c.bond, c.maturity).asInstanceOf[OnSale]
      accepts(c.f.owner, c.tx(c.maturity, c.vault(s.debt), Some(c.back(s.due)), by = c.f.owner))
      rejectsAtSigning(c.f.owner, c.tx(c.maturity, c.vault(s.debt), None, by = c.f.owner))
      rejectsAtSigning(c.f.owner, c.tx(c.maturity, c.vault(s.debt), Some(c.back(s.due - 1L)), by = c.f.owner))
    }
  }

  // ═══ FROM MATURITY: NO BUYER NEEDED ═══════════════════════════════════════

  property("covered: collateral holding the debt in the loan's currency is split at once, and is then never sold or taken whole") {
    everywhere { (ctx, kind, rule, payload) =>
      // 10 ERG against 7.35, or $20 against $7.35, with 100 unpriced tokens beside it.
      val isErg = kind == ErgBond
      val c = live(flow(ctx, kind, collateral = defaultCollateral ++ (if (isErg) Nil else Seq(Token(SigUSD, 2000L))), liq = rule,
        extra = payload(None)))
      val vault = c.vault(if (isErg) erg("7.35") else 735L)
      val back = if (isErg) borrowerPart(c.f, c.bond, erg("2.65"), defaultCollateral)
        else borrowerPart(c.f, c.bond, erg("9.999"), defaultCollateral :+ Token(SigUSD, 1265L))
      Seq(0, Length, 9999).foreach { after =>
        val at = c.maturity + after
        c.ok(at, vault, Some(back))
        c.no(at, c.whole, None)
        c.no(at, vault, None)
        c.no(at, vault, Some(back.subValue(1L)))
        c.no(at, vault, Some(back.setTokens(back.tokens.drop(1): _*)))
        c.no(at, vault, Some(back.setTokens((back.tokens.head - 1L) +: back.tokens.drop(1): _*)))
        c.no(at, if (isErg) vault.subValue(1L) else c.vault(734L), Some(back))
        c.no(at, vault.setTokens(vault.tokens :+ Token(stableToken, 1L): _*), Some(back))
        // A buyer at the auction's price would leave the tokens out, and there is no auction.
        val price = if (isErg) erg("21") else 2100L
        c.no(at, vault, Some(c.back(price)))
      }
      if (!isErg) c.no(c.maturity, vault, Some(back.setTokens(defaultCollateral.head, Token(SigUSD, 1264L))))
    }
  }

  property("covered: one raw unit short of the debt is an auction, and dust needs no output for the borrower") {
    everywhere { (ctx, kind, rule, payload) =>
      val isErg = kind == ErgBond
      def of(held: Long, nano: Long, others: Seq[Token] = Nil): Case = live(flow(ctx, kind,
        collateralValue = if (isErg) held else nano, collateral = others ++ (if (isErg) Nil else Seq(Token(SigUSD, held))),
        liq = rule, extra = payload(None)))
      val debt = if (isErg) erg("7.35") else 735L

      val exact = of(debt, minBox)
      exact.ok(exact.maturity, exact.vault(debt), None)
      // Tokens are never dust: whoever settles cannot leave the borrower's output out and keep them.
      val beside = of(debt, minBox, defaultCollateral)
      beside.no(beside.maturity, beside.vault(debt), None)
      beside.ok(beside.maturity, beside.vault(debt), Some(borrowerPart(beside.f, beside.bond, minBox, defaultCollateral)))
      // With an unpriced token beside it, one unit less has to be sold.
      val under = of(debt - 1L, erg("1"), defaultCollateral)
      ruleAt(under.f, under.bond, under.maturity) shouldBe a[OnSale]
      under.no(under.maturity, under.whole, None)
      under.no(under.maturity, under.vault(debt - 1L, erg("0.5")), Some(borrowerPart(under.f, under.bond, minBox, defaultCollateral)))

      // Up to 0.001 ERG over stays with the vault; from there the borrower has an output.
      val (dust, due) = if (isErg) (of(debt + minBox - 1L, 0L), of(debt + minBox, 0L)) else (of(debt, 2 * minBox - 1L), of(debt, 2 * minBox))
      dust.ok(dust.maturity, dust.whole, None)
      dust.no(dust.maturity, dust.whole.subValue(1L), None)
      due.no(due.maturity, due.whole, None)
      due.ok(due.maturity, due.vault(debt), Some(borrowerPart(due.f, due.bond, minBox)))
      // One raw SigUSD over is never dust.
      if (!isErg) {
        val cent = of(debt + 1L, minBox)
        cent.no(cent.maturity, cent.whole, None)
        cent.ok(cent.maturity, cent.vault(debt), Some(cent.back(1L)))
      }
    }
  }

  property("auction: near its end, less than 0.001 ERG over the debt needs no output but is still paid, to the lender") {
    withCtx { ctx =>
      for ((name, rule, payload) <- rulesOf(ctx)) withClue(s"$name: ") {
        // 0.5 ERG falls by 0.000677 a block: 0.525 owed, and one block's worth over it at the last.
        val c = live(flow(ctx, ErgBond, collateralValue = erg("0.1"), repayment = erg("0.5"), liq = rule, extra = payload(None)))
        val s = ruleAt(c.f, c.bond, c.maturity + Length - 1).asInstanceOf[OnSale]
        s shouldBe OnSale(525677084L, 525000000L, c.maturity.toLong + Length)
        c.ok(c.maturity + Length - 1, c.vault(s.price), None)
        c.no(c.maturity + Length - 1, c.vault(s.price - 1L), None)
        c.no(c.maturity + Length - 1, c.vault(s.debt), None)
      }
    }
  }

  property("nothing to sell: collateral that is only too little currency goes to the lender at once") {
    everywhere { (ctx, kind, rule, payload) =>
      val isErg = kind == ErgBond
      def of(nano: Long, tokens: Seq[Token]) = live(flow(ctx, kind, collateralValue = nano, collateral = tokens, liq = rule, extra = payload(None)))
      val c = if (isErg) of(erg("7"), Nil) else of(minBox, Seq(Token(SigUSD, 700L)))
      c.no(c.maturity - 1, c.whole, None)
      c.ok(c.maturity, c.whole, None)
      c.no(c.maturity, c.whole.subValue(1L), None)
      // Anything beside it is worth offering first.
      val more = if (isErg) of(erg("7"), Seq(Token(stableToken, 1L))) else of(minBox + 1L, Seq(Token(SigUSD, 700L)))
      more.no(more.maturity, more.whole, None)
      more.ok(more.maturity + Length, more.whole, None)
    }
  }

  property("the vault takes its currency as one entry: many small ones would make a box no share vault can pull") {
    withCtx { ctx =>
      // The node allows a box to list one token id many times. The SDK does not, so the bond's script is run alone.
      def pieces(t: Token, n: Int): Seq[Token] = Seq.fill(n - 1)(Token(t.id, 1L)) :+ Token(t.id, t.amount - n + 1L)
      def cut(v: UTXO, n: Int): UTXO = v.setTokens(v.tokens.head +: pieces(v.tokens(1), n): _*)
      def judged(c: Case, at: Int, vault: UTXO, back: Option[UTXO], data: Seq[InputUTXO] = Nil): Unit = {
        scriptAllows(c.tx(at, vault, back, data), 0) shouldBe true
        Seq(2, 80).foreach(n => withClue(s"$n entries: ")(scriptAllows(c.tx(at, cut(vault, n), back, data), 0) shouldBe false))
      }
      for ((name, rule, payload) <- rulesOf(ctx)) withClue(s"$name: ") {
        val sale = shortOf(ctx, TokenBond, rule, payload(None))
        val s = ruleAt(sale.f, sale.bond, sale.maturity).asInstanceOf[OnSale]
        judged(sale, sale.maturity, sale.vault(s.debt), Some(sale.back(s.due)))
        val split = live(flow(ctx, TokenBond, collateral = Seq(Token(SigUSD, 2000L)), liq = rule, extra = payload(None)))
        judged(split, split.maturity, split.vault(735L), Some(borrowerPart(split.f, split.bond, erg("9.999"), Seq(Token(SigUSD, 1265L)))))
      }
      val before = oracleCase(ctx, ErgBond, erg("2"), Seq(Token(SigUSD, 799L)), erg("4"))
      val (vault, back) = early(before)
      judged(before, before.f.height, vault, back, Seq(oracleBox(before.f)))
      // What 80 entries would do: the vault itself fits, and a share vault holding the same tokens does not.
      val large = cut(vault.setTokens(Token(before.f.asset, 2L), Token(SigUSD, 735L)), 80)
      val shareVault = large.setContract(exchange(ctx).dutchVault)
      inputAt(large, ctx, 0).bytes.length should be <= 4096
      inputAt(shareVault, ctx, 0).bytes.length should be > 4096
    }
  }

  // ═══ SEVERAL BONDS, EXTREME AMOUNTS ═══════════════════════════════════════

  property("two bonds of one borrower need two vaults and two payments") {
    everywhere { (ctx, kind, rule, payload) =>
      val cases = Seq(erg("5"), erg("5") + 1L).map(v => live(flow(ctx, kind, collateralValue = v, liq = rule, extra = payload(None))))
      val at = cases.head.maturity
      val s = ruleAt(cases.head.f, cases.head.bond, at).asInstanceOf[OnSale]
      val outs = cases.flatMap(c => Seq(c.vault(s.debt), c.back(s.due)))
      def both(index: Seq[(Int, Int)], outputs: Seq[UTXO]): UnsignedTransaction = {
        val ins = cases.zip(index).map { case (c, (v, b)) => c.bond.withCtxVar(0.toByte, liqVar(rule))
          .withCtxVar(1.toByte, ErgoValue.of(v)).withCtxVar(2.toByte, ErgoValue.of(b)) }
        buildAt(ctx, at, ins :+ funding(ctx, executor(ctx), 7, 3 * slack, Seq(Token(SigUSD, 100000L))), outputs, executor(ctx).getAddress)
      }
      accepts(executor(ctx), both(Seq(0 -> 1, 2 -> 3), outs))
      rejectsAtSigning(executor(ctx), both(Seq(0 -> 1, 2 -> 1), outs))
      rejectsAtSigning(executor(ctx), both(Seq(0 -> 1, 0 -> 3), outs))
      rejectsAtSigning(executor(ctx), both(Seq(0 -> 3, 2 -> 1), outs))
    }
  }

  property("the smallest repayment and one too large to price still settle") {
    everywhere { (ctx, kind, rule, payload) =>
      if (kind == TokenBond) {
        // $0.01 repaid: the debt rounds up to $0.02, and the opening is $0.03.
        val tiny = live(flow(ctx, kind, repayment = 1L, principalAssets = Seq(Token(SigUSD, 1L)), liq = rule, extra = payload(None)))
        ruleAt(tiny.f, tiny.bond, tiny.maturity) shouldBe OnSale(3L, 2L, tiny.maturity.toLong + Length)
        tiny.ok(tiny.maturity, tiny.vault(2L), Some(tiny.back(1L)))
        tiny.no(tiny.maturity, tiny.vault(1L), Some(tiny.back(2L)))
      }
      val huge = live(flow(ctx, kind, repayment = Long.MaxValue, liq = rule, extra = payload(Some(Long.MaxValue))))
      huge.no(huge.maturity + Length - 1, huge.whole, None)
      huge.ok(huge.maturity + Length, huge.whole, None)
    }
  }

  // ═══ BEFORE MATURITY: THE ORACLE ══════════════════════════════════════════

  private def oracleCase(ctx: BlockchainContext, kind: Kind, nano: Long, tokens: Seq[Token], repayment: Long,
                         extra: Seq[Long] = Seq(15000L, 30L)): Case =
    live(flow(ctx, kind, collateralValue = nano, collateral = tokens, repayment = repayment,
      principalValue = if (kind == ErgBond) repayment else 0L, principalAssets = if (kind == ErgBond) Nil else Seq(Token(SigUSD, repayment)),
      extra = extra, liq = scripts(ctx).oracle))

  /** The settlement the client works out for `c` now, as outputs. */
  private def early(c: Case, price: Long = oracleRate): (UTXO, Option[UTXO]) = {
    val s = ruleAt(c.f, c.bond, c.f.height, Some(price)).asInstanceOf[SettleNow]
    (vaultBox(c.f, c.bond.id, s.vaultErg, s.proceeds, 1.toByte), s.back.map { case (v, ts) => borrowerPart(c.f, c.bond, math.max(v, minBox), ts) })
  }

  property("oracle: a SigUSD loan's lender gets ERG worth 105% of the repayment and the borrower the rest") {
    withCtx { ctx =>
      // $8 repaid at 0.5 ERG per USD: 150% is 6 ERG, and $8.40 is 4.2 ERG.
      val c = oracleCase(ctx, TokenBond, erg("5.999999999"), Seq(Token(collateralToken, 100L)), 800L)
      val data = Seq(oracleBox(c.f))
      val vault = vaultBox(c.f, c.bond.id, erg("4.2"), Nil, 1.toByte)
      val back = borrowerPart(c.f, c.bond, erg("1.799999999"), defaultCollateral)
      early(c) shouldBe (vault, Some(back))
      c.ok(c.f.height, vault, Some(back), data)
      c.no(c.f.height, vault.subValue(1L), Some(back), data)
      c.no(c.f.height, vault, Some(back.subValue(1L)), data)
      c.no(c.f.height, vault, Some(back.setTokens()), data)
      c.no(c.f.height, vault, Some(back.setTokens(Token(collateralToken, 99L))), data)
      c.no(c.f.height, vault, Some(back.setContract(otherTree(ctx))), data)
      c.no(c.f.height, vault, Some(back.withRegNum(4, bytesValue(originOrderId))), data)
      c.no(c.f.height, vault, None, data)
      c.no(c.f.height, c.whole, None, data)
      // No sale before maturity, at any price.
      c.no(c.f.height, c.vault(840L), Some(c.back(5000L)), data)
      // At a price that does not divide, the lender's ERG rounds up: 840 * 500000001 / 100.
      val (v, b) = early(c, 500000001L)
      v.value shouldBe 4200000009L
      c.ok(c.f.height, v, b, Seq(oracleBox(c.f, price = 500000001L)))
      c.no(c.f.height, v.subValue(1L), b.map(_.addValue(1L)), Seq(oracleBox(c.f, price = 500000001L)))
      // The price the script reads is the oracle's: at 0.51 the same split leaves the lender short.
      c.no(c.f.height, vault, Some(back), Seq(oracleBox(c.f, price = 510000000L)))
    }
  }

  property("oracle: an ERG loan's lender gets ERG first, then SigUSD for the rest, rounded up") {
    withCtx { ctx =>
      // 4 ERG repaid, 4.2 owed. 2 ERG and $7.99 at 0.5 is 5.995 ERG, under 150%: 2 ERG and $4.40 to the lender.
      val c = oracleCase(ctx, ErgBond, erg("2"), Seq(Token(SigUSD, 799L), Token(collateralToken, 100L)), erg("4"))
      val data = Seq(oracleBox(c.f))
      val vault = vaultBox(c.f, c.bond.id, erg("2"), Seq(Token(SigUSD, 440L)), 1.toByte)
      val back = borrowerPart(c.f, c.bond, minBox, Seq(Token(SigUSD, 359L), Token(collateralToken, 100L)))
      early(c) shouldBe (vault, Some(back))
      c.ok(c.f.height, vault, Some(back), data)
      c.no(c.f.height, vault.setTokens(Token(c.f.asset, 2L), Token(SigUSD, 439L)), Some(back), data)
      c.no(c.f.height, vault, Some(back.setTokens(Token(SigUSD, 358L), Token(collateralToken, 100L))), data)
      c.no(c.f.height, vault.subValue(1L), Some(back.addValue(1L)), data)
      // The same value in the other mix is not the split: the lender's own currency comes first.
      val swapped = vaultBox(c.f, c.bond.id, erg("0.205"), Seq(Token(SigUSD, 799L)), 1.toByte)
      c.no(c.f.height, swapped, Some(borrowerPart(c.f, c.bond, erg("1.795"), defaultCollateral)), data)
      // At a price that does not divide, the lender's SigUSD rounds up.
      val odd = 499999999L
      val (v, b) = early(c, odd)
      v.tokens(1).amount shouldBe 441L
      c.ok(c.f.height, v, b, Seq(oracleBox(c.f, price = odd)))
      c.no(c.f.height, vault, Some(back), Seq(oracleBox(c.f, price = odd)))
    }
  }

  property("oracle: collateral worth less than the debt goes whole to the lender, unpriced tokens too") {
    withCtx { ctx =>
      // $8 repaid: the split needs 4.2 ERG.
      val covers = oracleCase(ctx, TokenBond, erg("4.2"), Nil, 800L)
      val (vault, none) = early(covers)
      none shouldBe None
      covers.ok(covers.f.height, vault, None, Seq(oracleBox(covers.f)))
      val withTokens = oracleCase(ctx, TokenBond, erg("4.2"), defaultCollateral, 800L)
      withTokens.no(withTokens.f.height, withTokens.whole, None, Seq(oracleBox(withTokens.f)))
      val short = oracleCase(ctx, TokenBond, erg("4.199999999"), defaultCollateral, 800L)
      val data = Seq(oracleBox(short.f))
      short.ok(short.f.height, short.whole, None, data)
      short.no(short.f.height, short.whole.subValue(1L), None, data)
      short.no(short.f.height, short.whole.setTokens(Token(short.f.asset, 2L)), None, data)
      short.no(short.f.height, vaultBox(short.f, short.bond.id, short.nano - minBox, Nil, 1.toByte),
        Some(borrowerPart(short.f, short.bond, minBox, defaultCollateral)), data)
    }
  }

  property("oracle: SigUSD collateral pays a SigUSD loan before its ERG does, which then leaves only the vault's 0.001 ERG") {
    withCtx { ctx =>
      // $4 and 3.9 ERG ($7.80) against $8: 147.5%. The lender gets $4 and 2.2 ERG for the other $4.40.
      val mixed = oracleCase(ctx, TokenBond, erg("3.9"), Seq(Token(SigUSD, 400L)), 800L)
      early(mixed) shouldBe (vaultBox(mixed.f, mixed.bond.id, erg("2.2"), Seq(Token(SigUSD, 400L)), 1.toByte),
        Some(borrowerPart(mixed.f, mixed.bond, erg("1.7"))))
      // $11.90 alone covers it: the ERG goes back but for the vault's box.
      val stable = oracleCase(ctx, TokenBond, erg("0.02"), Seq(Token(SigUSD, 1190L)), 800L)
      early(stable) shouldBe (vaultBox(stable.f, stable.bond.id, minBox, Seq(Token(SigUSD, 840L)), 1.toByte),
        Some(borrowerPart(stable.f, stable.bond, erg("0.019"), Seq(Token(SigUSD, 350L)))))
      for (c <- Seq(mixed, stable)) {
        val (vault, back) = early(c)
        val data = Seq(oracleBox(c.f))
        c.ok(c.f.height, vault, back, data)
        c.no(c.f.height, vault, back.map(_.subValue(1L)), data)
        c.no(c.f.height, vault.setTokens(vault.tokens.head, vault.tokens(1) - 1L), back, data)
        c.no(c.f.height, vault.setTokens(vault.tokens :+ Token(stableToken, 1L): _*), back, data)
      }
    }
  }

  property("oracle: strictly below the borrower's ratio only, at any data-input position") {
    withCtx { ctx =>
      val below = oracleCase(ctx, TokenBond, 5999999999L, Nil, 800L)
      val (vault, back) = early(below)
      val (oracle, decoy) = (oracleBox(below.f), inputAt(UTXO(Contract.SIGMA_TRUE, minBox), ctx, 21))
      Seq(Seq(oracle), Seq(decoy, oracle), Seq(oracle, decoy)).foreach(data => below.ok(below.f.height, vault, back, data))
      Seq(6000000000L, 6000000001L).foreach { nano =>
        val healthy = oracleCase(ctx, TokenBond, nano, Nil, 800L)
        val (v, b) = (vaultBox(healthy.f, healthy.bond.id, erg("4.2"), Nil, 1.toByte), Some(borrowerPart(healthy.f, healthy.bond, nano - erg("4.2"))))
        healthy.no(healthy.f.height, v, b, Seq(oracleBox(healthy.f)))
        healthy.no(healthy.f.height, healthy.whole, None, Seq(oracleBox(healthy.f)))
      }
    }
  }

  property("oracle: stale, future, missing, ambiguous or malformed data never liquidates before maturity") {
    withCtx { ctx =>
      for (kind <- kinds) {
        val c = if (kind == TokenBond) oracleCase(ctx, kind, erg("5"), Nil, 800L)
          else oracleCase(ctx, kind, erg("2"), Seq(Token(SigUSD, 700L)), erg("4"))
        val h = c.f.height
        val (vault, back) = early(c)
        // Both shapes: a price read as zero must open neither the split nor the whole.
        def no(data: Seq[InputUTXO]): Unit = { c.no(h, vault, back, data); c.no(h, c.whole, None, data) }
        c.ok(h, vault, back, Seq(oracleBox(c.f, created = h - 30)))
        no(Seq(oracleBox(c.f, created = h - 31)))
        no(Seq(oracleBox(c.f, created = h + 1)))
        no(Nil)
        no(Seq(oracleBox(c.f, nft = otherBondAsset)))
        no(Seq(oracleBox(c.f, amount = 2L)))
        no(Seq(oracleBox(c.f), inputAt(oracleBox(c.f).toUTXO, ctx, 21)))
        Seq(0L, -1L, Long.MinValue).foreach(price => no(Seq(oracleBox(c.f, price = price))))
        no(Seq(oracleBox(c.f, epoch = -1)))
      }
    }
  }

  property("oracle: missing or invalid terms block early liquidation but not the auction at maturity") {
    withCtx { ctx =>
      Seq(Seq.empty[Long], Seq(40000L), Seq(0L, 30L), Seq(-1L, 30L), Seq(40000L, 0L), Seq(40000L, 100001L)).foreach { extra =>
        withClue(s"$extra: ") {
          val c = oracleCase(ctx, TokenBond, erg("5"), defaultCollateral, 800L, extra)
          val split = (vaultBox(c.f, c.bond.id, erg("4.2"), Nil, 1.toByte), Some(borrowerPart(c.f, c.bond, erg("0.8"), defaultCollateral)))
          for (at <- Seq(c.f.height, c.maturity - 1)) {
            val data = Seq(oracleBox(c.f, created = at))
            c.no(at, split._1, split._2, data)
            c.no(at, c.whole, None, data)
          }
          c.ok(c.maturity, c.vault(840L), Some(c.back(1560L)))
          c.ok(c.maturity + Length, c.whole, None)
        }
      }
    }
  }

  property("oracle: from maturity the split at the oracle's price is closed, whatever the ratio") {
    withCtx { ctx =>
      val c = oracleCase(ctx, TokenBond, erg("5"), defaultCollateral, 800L)
      val (vault, back) = early(c)
      c.ok(c.maturity - 1, vault, back, Seq(oracleBox(c.f, created = c.maturity - 1)))
      c.no(c.maturity, vault, back, Seq(oracleBox(c.f, created = c.maturity)))
    }
  }

  property("oracle: recollateralizing up to the ratio stops a liquidation that was open, and buys no second dodge") {
    withCtx { ctx =>
      def grown(nano: Long): (Case, Case, Int) = {
        val c = oracleCase(ctx, TokenBond, nano, Nil, 800L)
        val at = c.f.height + recollateralizeWait
        val next = accepts(c.f.owner, recollateralizeTx(c.f, c.bond, c.bond.toUTXO.addValue(1L), at))
        (c, Case(c.f, spendOutput(next, 0)), at)
      }
      def split(c: Case, at: Int) = c.tx(at, vaultBox(c.f, c.bond.id, erg("4.2"), Nil, 1.toByte),
        Some(borrowerPart(c.f, c.bond, c.nano - erg("4.2"))), Seq(oracleBox(c.f, created = at - 1)))
      // One nanoERG lifts it to exactly the ratio, which is not below it.
      val (open, closed, at) = grown(5999999999L)
      accepts(executor(ctx), split(open, at))
      rejectsAtSigning(executor(ctx), split(closed, at))
      // Still below: the box moved and voided one liquidation, but it cannot move again before the next.
      val (_, dodged, then) = grown(5999999998L)
      rejectsAtSigning(dodged.f.owner, recollateralizeTx(dodged.f, dodged.bond, dodged.bond.toUTXO.addValue(1L), then + 1))
      accepts(executor(ctx), split(dodged, then + 1))
    }
  }

  // ═══ THE CLIENT'S READING ═════════════════════════════════════════════════

  for (kind <- kinds) property(s"$kind: what the client works out, the contracts accept, and one unit less they refuse") {
    withCtx { ctx =>
      val random = new Random(20261224L)
      def pick(n: Long): Long = (random.nextDouble() * n).toLong
      var seen = Set.empty[String]
      for (i <- 1 to 45; (name, rule, payload) <- rulesOf(ctx)) {
        val repayment = if (kind == ErgBond) erg("0.1") + pick(erg("9")) else 10L + pick(900L)
        val opening = if (random.nextBoolean()) Some(pick(120000L)) else None
        val tokens = (if (random.nextBoolean()) Seq(Token(collateralToken, 1L + pick(100L))) else Nil) ++
          (if (random.nextBoolean()) Seq(Token(SigUSD, 1L + pick(2500L))) else Nil)
        val f = flow(ctx, kind, collateralValue = minBox + pick(if (random.nextBoolean()) erg("15") else erg("0.01")), collateral = tokens,
          repayment = repayment, liq = rule, principalValue = if (kind == ErgBond) minBox else 0L,
          extra = if (name == "oracle rule") Seq(15000L + pick(20000L), 30L) ++ opening.toSeq.flatMap(o => Seq(0L, o)) else payload(opening))
        val c = live(f)
        val price = 100000000L + pick(900000000L)
        val before = name == "oracle rule" && random.nextBoolean()
        val at = if (before) f.height else c.maturity + pick(1600L).toInt
        val protocol = new StandardProtocol(ZcStandardSpecBase.compiled(ctx))
        val data = Seq(oracleBox(f, price, created = at))
        withClue(s"case $i, $name, $kind, repayment $repayment, ${c.nano} nanoERG, $tokens, $opening, price $price, at $at: ") {
          protocol.liquidationOf(protocol.asBond(c.bond).get, at.toLong, Some(price)) match {
            case Left(_) =>
              seen += "closed"
              c.no(at, c.whole, None, data)
            case Right(s: OnSale) =>
              seen += "sale"
              val dust = if (c.isErg) s.due < minBox else s.due == 0L
              if (dust) c.ok(at, c.vault(s.price), None, data)
              else {
                c.ok(at, c.vault(s.debt), Some(c.back(s.due)), data)
                c.no(at, c.vault(s.debt), Some(c.back(s.due - 1L)), data)
              }
              c.no(at, c.vault(s.debt - 1L), Some(c.back(s.due + 1L)), data)
              c.no(at, c.whole, None, data)
            case Right(s: SettleNow) =>
              seen += (if (s.whole) "whole" else if (s.back.isEmpty) "dust" else if (before) "early split" else "split")
              // Conserved: together the two sides get the collateral, the whole collateral and nothing else.
              val rest = s.back.getOrElse(0L -> Nil)
              s.vaultErg + rest._1 shouldBe c.nano
              (s.proceeds ++ rest._2).groupBy(_.id).mapValues(_.map(_.amount).sum).toMap shouldBe c.collateral.map(t => t.id -> t.amount).toMap
              val vault = vaultBox(f, c.bond.id, s.vaultErg, s.proceeds, 1.toByte)
              val back = s.back.map { case (v, ts) => borrowerPart(f, c.bond, math.max(v, minBox), ts) }
              c.ok(at, vault, back, data)
              c.no(at, vault.subValue(1L), back, data)
              s.back.filter(_._1 > minBox).foreach { case (v, ts) => c.no(at, vault, Some(borrowerPart(f, c.bond, v - 1L, ts)), data) }
              if (!s.whole) c.no(at, vault.setTokens(vault.tokens.head), Some(borrowerPart(f, c.bond, minBox)), data)
          }
        }
      }
      info(s"seen: ${seen.toSeq.sorted.mkString(", ")}")
      seen should contain allOf ("sale", "whole", "split", "early split", "closed")
    }
  }
}
