package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.SalePricing
import org.scalatest.propspec.AnyPropSpec

import scala.util.Random

/**
 * ZC_Standard_AuctionLiquidation and ZC_Standard_ERG_SigUSD_Liquidation, run by the bond: when a loan is settled, and what
 * kind of vault it goes to. ZcStandardVaultSaleSpec covers the sale that may follow. Amounts are written out where a reader
 * can check them.
 */
class ZcStandardLiquidationSpec extends AnyPropSpec with VaultSaleSupport {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val kinds = Seq[Kind](ErgBond, TokenBond)
  private val oracleRate = 500000000L

  private def erg(s: String): Long = (BigDecimal(s) * BigDecimal(1000000000L)).toLongExact

  /** A live bond on one of the two rules. */
  private case class Case(f: Flow, bond: InputUTXO) {
    val isErg: Boolean = f.kind == ErgBond
    val maturity: Int = f.maturity.toInt
    val nano: Long = bond.value - f.fee
    val debt: Long = SalePricing.debt(f.data.head).toLong

    /** A plain vault holding `n` of the loan's currency; a token vault keeps 0.001 ERG beside it. */
    def vault(n: Long, value: Long = minBox): UTXO =
      if (isErg) vaultBox(f, bond.id, n, Seq.empty, 1.toByte) else vaultBox(f, bond.id, value, Seq(Token(SigUSD, n)), 1.toByte)
    def whole: UTXO = proceedsBox(f, bond)
    def selling(start: Long, at: Int): UTXO = sellingBox(f, bond, start, at)
    /** Vaults are stamped at the height that makes them, unless a spec stamps them itself. */
    def tx(height: Int, vault: UTXO, back: Option[UTXO], data: Seq[InputUTXO] = Nil, by: ErgoProver = null,
           index: Option[Int] = Some(1)): UnsignedTransaction =
      settleTx(f, bond, height, if (vault.creationHeight.isDefined) vault else vault.setCreationHeight(height), back, data,
        Seq(Token(SigUSD, 100000L), Token(stableToken, 5L)), by, index)
    def ok(height: Int, vault: UTXO, back: Option[UTXO] = None, data: Seq[InputUTXO] = Nil): SignedTransaction =
      accepts(executor(f.ctx), tx(height, vault, back, data))
    def no(height: Int, vault: UTXO, back: Option[UTXO] = None, data: Seq[InputUTXO] = Nil, index: Option[Int] = Some(1)): Unit =
      rejectsAtSigning(executor(f.ctx), tx(height, vault, back, data, index = index))
    /** Every shape of settlement but `but`, none of which may pass at `height`. */
    def nothing(height: Int, data: Seq[InputUTXO] = Nil): Unit = {
      no(height, whole, None, data)
      Seq(18000L, 30000L, 60000L).foreach(s => no(height, selling(s, height), None, data))
      no(height, vault(debt), Some(borrowerPart(f, bond, minBox, bond.tokens.drop(1))), data)
    }
  }

  private def live(f: Flow): Case = Case(f, spendOutput(filled(f), 1))

  private def rulesOf(ctx: BlockchainContext): Seq[(String, Contract, Option[Long] => Seq[Long])] = Seq(
    ("auction rule", scripts(ctx).auction, _.toSeq),
    // The fill guard's minimum sits between the oracle terms and the start price. It is large here so that reading it
    // as the start would show.
    ("oracle rule", scripts(ctx).oracle, o => Seq(15000L, 30L) ++ o.toSeq.flatMap(x => Seq(55000L, x))))

  /** Collateral that does not cover the debt in the loan's own currency: 5 ERG or $4, and 100 unpriced tokens. */
  private def shortOf(ctx: BlockchainContext, kind: Kind, rule: Contract, payload: Seq[Long]): Case = live(flow(ctx, kind,
    collateralValue = erg("5"), collateral = defaultCollateral ++ (if (kind == ErgBond) Nil else Seq(Token(SigUSD, 400L))),
    liq = rule, extra = payload))

  /** Runs `check` for both rules in both markets. */
  private def everywhere(check: (BlockchainContext, Kind, Contract, Option[Long] => Seq[Long]) => Unit): Unit =
    withCtx { ctx =>
      for (kind <- kinds; (name, rule, payload) <- rulesOf(ctx)) withClue(s"$name, $kind: ")(check(ctx, kind, rule, payload))
    }

  // ═══ FROM MATURITY: THE SALE ══════════════════════════════════════════════

  property("sale: from maturity anyone puts all the collateral on sale from 300%, with no buyer, and nothing else passes") {
    everywhere { (ctx, kind, rule, payload) =>
      val c = shortOf(ctx, kind, rule, payload(None))
      Seq(0, 1, 5000).foreach { after =>
        val at = c.maturity + after
        c.ok(at, c.selling(30000L, at))
        // Neither handed to the lender whole, nor sold for the debt by the bond itself.
        c.no(at, c.whole)
        c.no(at, c.vault(c.debt))
        c.no(at, c.vault(c.debt), Some(borrowerPart(c.f, c.bond, erg("20"), Seq(Token(SigUSD, 5000L)))))
      }
    }
  }

  property("sale: before maturity nothing can be sold, split or taken") {
    withCtx { ctx =>
      for (kind <- kinds) {
        val rich = live(flow(ctx, kind, collateral = Seq(Token(SigUSD, 2000L))))
        val poor = shortOf(ctx, kind, scripts(ctx).auction, Nil)
        val oracle = Seq(oracleBox(rich.f, created = rich.maturity - 1))
        for (c <- Seq(rich, poor); at <- Seq(c.f.height, c.maturity - 1)) c.nothing(at, oracle)
      }
    }
  }

  property("sale: every register, the stamp and all the collateral are pinned") {
    everywhere { (ctx, kind, rule, payload) =>
      val c = shortOf(ctx, kind, rule, payload(None))
      val at = c.maturity + 20
      val box = c.selling(30000L, at)
      c.ok(at, box)
      // The rule, by hash: this is what keeps the sender from naming their own.
      c.no(at, box.withRegNum(6, bytesValue(alwaysTrue(ctx).hashedValueBytes)))
      c.no(at, box.setRegs(box.registers.take(2) :+ ErgoValue.of(1L): _*))
      c.no(at, box.setRegs(box.registers.take(4): _*))
      val own = if (kind == ErgBond) erg("5") else 400L
      val terms = Seq(c.f.data.head, 30000L, at.toLong, Whole, own)
      box.registers(3) shouldBe longsValue(terms: _*)
      for (i <- terms.indices if i != 2; by <- Seq(-1L, 1L)) c.no(at, box.withRegNum(7, longsValue(terms.updated(i, terms(i) + by): _*)))
      c.no(at, box.withRegNum(7, longsValue(terms.init: _*)))
      c.no(at, box.withRegNum(7, longsValue(terms :+ 0L: _*)))
      val currency = if (kind == ErgBond) Array.emptyByteArray else SigUSD.getBytes
      c.no(at, box.withRegNum(8, bytesValue(hashOf(otherTree(ctx)) ++ currency)))
      c.no(at, box.withRegNum(8, bytesValue(hashOf(borrowerTree(ctx)) ++ stableToken.getBytes)))
      c.no(at, box.withRegNum(8, bytesValue(hashOf(borrowerTree(ctx)) ++ (if (kind == ErgBond) SigUSD.getBytes else Array.emptyByteArray))))
      // The clock starts within 8 blocks, and the box is stamped within 15.
      def started(began: Int, stamp: Int): UTXO = box.withRegNum(7, longsValue(terms.updated(2, began.toLong): _*)).setCreationHeight(stamp)
      Seq(at - 8, at).foreach(b => c.ok(at, started(b, at)))
      Seq(at - 9, at + 1).foreach(b => c.no(at, started(b, at)))
      c.ok(at, started(at, at - 15))
      c.no(at, started(at, at - 16))
      // All of the collateral, in the bond's own order.
      c.no(at, box.subValue(1L))
      c.no(at, box.setTokens(box.tokens.init: _*))
      c.no(at, box.setTokens(box.tokens.init :+ (box.tokens.last - 1L): _*))
      c.no(at, box.setTokens(box.tokens :+ Token(stableToken, 1L): _*))
      // The host's own checks still hold.
      Seq(box.setContract(otherTree(ctx)), box.withRegNum(5, ErgoValue.of(0.toByte)), box.withRegNum(4, bytesValue(originOrderId)))
        .foreach(v => c.no(at, v))
    }
  }

  property("sale: the start price is the borrower's within 300% to 600%, and no value stops a liquidation") {
    everywhere { (ctx, kind, rule, payload) =>
      Seq(None -> 30000L, Some(0L) -> 30000L, Some(Long.MinValue) -> 30000L, Some(29999L) -> 30000L, Some(30001L) -> 30001L,
        Some(60000L) -> 60000L, Some(60001L) -> 60000L, Some(Long.MaxValue) -> 60000L).foreach { case (asked, bps) =>
        withClue(s"$asked: ") {
          val c = shortOf(ctx, kind, rule, payload(asked))
          c.ok(c.maturity, c.selling(bps, c.maturity))
          c.no(c.maturity, c.selling(bps - 1L, c.maturity))
          c.no(c.maturity, c.selling(bps + 1L, c.maturity))
        }
      }
    }
  }

  // ═══ NO SALE NEEDED ═══════════════════════════════════════════════════════

  property("covered: collateral holding 110% in the loan's currency is split at once into a plain vault, and never sold") {
    everywhere { (ctx, kind, rule, payload) =>
      // 10 ERG against 7.7, or $20 against $7.70, with 100 unpriced tokens beside it.
      val isErg = kind == ErgBond
      val c = live(flow(ctx, kind, collateral = defaultCollateral ++ (if (isErg) Nil else Seq(Token(SigUSD, 2000L))), liq = rule,
        extra = payload(None)))
      c.debt shouldBe (if (isErg) erg("7.7") else 770L)
      val vault = c.vault(c.debt)
      val back = if (isErg) borrowerPart(c.f, c.bond, erg("2.3"), defaultCollateral)
        else borrowerPart(c.f, c.bond, erg("9.999"), defaultCollateral :+ Token(SigUSD, 1230L))
      Seq(0, 9999).foreach { after =>
        val at = c.maturity + after
        c.ok(at, vault, Some(back))
        c.no(at, c.whole)
        c.no(at, c.selling(30000L, at))
        c.no(at, vault)
        c.no(at, vault, Some(back.subValue(1L)))
        c.no(at, vault, Some(back.setTokens(back.tokens.drop(1): _*)))
        c.no(at, vault, Some(back.setTokens((back.tokens.head - 1L) +: back.tokens.drop(1): _*)))
        c.no(at, if (isErg) vault.subValue(1L) else c.vault(769L), Some(back))
        if (!isErg) c.no(at, c.vault(770L, minBox - 1L), Some(back))
        c.no(at, vault.setTokens(vault.tokens :+ Token(stableToken, 1L): _*), Some(back))
        // The borrower's part goes to their script, tagged, in an output of its own.
        Seq(back.setContract(otherTree(ctx)), back.withRegNum(4, bytesValue(originOrderId)), back.withRegNum(4, ErgoValue.of(1L)))
          .foreach(b => c.no(at, vault, Some(b)))
        Seq(None, Some(0), Some(2), Some(-1), Some(99)).foreach(i => c.no(at, vault, Some(back), index = i))
        c.ok(at, vault.setCreationHeight(at - 15), Some(back))
        c.no(at, vault.setCreationHeight(at - 16), Some(back))
      }
      if (!isErg) c.no(c.maturity, vault, Some(back.setTokens(defaultCollateral.head, Token(SigUSD, 1229L))))
    }
  }

  property("covered: the lender's part is the loan's own currency, and one output never counts for both sides") {
    everywhere { (ctx, kind, rule, payload) =>
      val isErg = kind == ErgBond
      val own = if (isErg) Nil else Seq(Token(SigUSD, 2000L))
      val c = live(flow(ctx, kind, collateral = own, liq = rule, extra = payload(None)))
      val back = if (isErg) borrowerPart(c.f, c.bond, erg("2.3")) else borrowerPart(c.f, c.bond, erg("9.999"), Seq(Token(SigUSD, 1230L)))
      val at = c.maturity
      def paying(vault: UTXO) = settleTx(c.f, c.bond, at, vault.setCreationHeight(at), Some(back), funds = Seq(Token(stableToken, 5000L), Token(SigUSD, 100000L)))
      accepts(executor(ctx), paying(c.vault(c.debt)))
      if (!isErg) {
        // As much of a worthless token as the debt has cents.
        rejectsAtSigning(executor(ctx), paying(c.vault(c.debt).setTokens(Token(c.f.asset, 2L), Token(stableToken, c.debt))))
        rejectsAtSigning(executor(ctx), paying(c.vault(c.debt).setTokens(Token(c.f.asset, 2L))))
      }
      // A borrower whose script is the vault's: the lender's output is also at their script, with their tag.
      val made = inputAt(c.f.bond.withRegNum(5, bytesValue(scripts(ctx).vault.hashedPropBytes)), ctx, 31)
      val both = if (isErg) vaultBox(c.f, made.id, erg("7.7"), Seq.empty, 1.toByte) else vaultBox(c.f, made.id, erg("9.999"), Seq(Token(SigUSD, 1230L)), 1.toByte)
      def named(i: Int, outs: Seq[UTXO]) = buildAt(ctx, at, Seq(liquidationInput(c.f, made).withCtxVar(2.toByte, ErgoValue.of(i)), funding(ctx, executor(ctx), 7, 10 * slack)),
        outs.map(_.setCreationHeight(at)), executor(ctx).getAddress)
      val rest = both.setTokens(own.map(_ => Token(SigUSD, 1230L)): _*).setRegs(bytesValue(made.id.getBytes)).setValue(if (isErg) erg("2.3") else erg("9.999"))
      val vault = if (isErg) both else both.setValue(minBox).setTokens(both.tokens.head, Token(SigUSD, 770L))
      accepts(executor(ctx), named(1, Seq(vault, rest)))
      rejectsAtSigning(executor(ctx), named(0, Seq(both)))
    }
  }

  property("covered: one raw unit short of 110% is a sale, and dust needs no output for the borrower") {
    everywhere { (ctx, kind, rule, payload) =>
      val isErg = kind == ErgBond
      def of(held: Long, nano: Long, others: Seq[Token] = Nil): Case = live(flow(ctx, kind,
        collateralValue = if (isErg) held else nano, collateral = others ++ (if (isErg) Nil else Seq(Token(SigUSD, held))),
        liq = rule, extra = payload(None)))
      val debt = if (isErg) erg("7.7") else 770L

      val exact = of(debt, minBox)
      exact.ok(exact.maturity, exact.vault(debt))
      // Tokens are never dust: whoever settles cannot leave the borrower's output out and keep them.
      val beside = of(debt, minBox, defaultCollateral)
      beside.no(beside.maturity, beside.vault(debt))
      beside.ok(beside.maturity, beside.vault(debt), Some(borrowerPart(beside.f, beside.bond, minBox, defaultCollateral)))
      // With an unpriced token beside it, one unit less has to be sold.
      val under = of(debt - 1L, erg("1"), defaultCollateral)
      under.ok(under.maturity, under.selling(30000L, under.maturity))
      under.no(under.maturity, under.whole)
      under.no(under.maturity, under.vault(debt - 1L, erg("0.5")), Some(borrowerPart(under.f, under.bond, minBox, defaultCollateral)))

      // Up to 0.001 ERG over stays with the vault; from there the borrower has an output.
      val (dust, due) = if (isErg) (of(debt + minBox - 1L, 0L), of(debt + minBox, 0L)) else (of(debt, 2 * minBox - 1L), of(debt, 2 * minBox))
      dust.ok(dust.maturity, dust.whole)
      dust.no(dust.maturity, dust.whole.subValue(1L))
      due.no(due.maturity, due.whole)
      due.ok(due.maturity, due.vault(debt), Some(borrowerPart(due.f, due.bond, minBox)))
      // One raw SigUSD over is never dust.
      if (!isErg) {
        val cent = of(debt + 1L, minBox)
        cent.no(cent.maturity, cent.whole)
        cent.ok(cent.maturity, cent.vault(debt), Some(borrowerPart(cent.f, cent.bond, minBox, Seq(Token(SigUSD, 1L)))))
      }
    }
  }

  property("nothing to sell: collateral that is only too little currency goes to the lender at once") {
    everywhere { (ctx, kind, rule, payload) =>
      val isErg = kind == ErgBond
      def of(nano: Long, tokens: Seq[Token]) = live(flow(ctx, kind, collateralValue = nano, collateral = tokens, liq = rule, extra = payload(None)))
      val c = if (isErg) of(erg("7"), Nil) else of(minBox, Seq(Token(SigUSD, 700L)))
      c.no(c.maturity - 1, c.whole)
      c.ok(c.maturity, c.whole)
      c.ok(c.maturity, c.whole.setCreationHeight(c.maturity - 15))
      c.no(c.maturity, c.whole.setCreationHeight(c.maturity - 16))
      c.no(c.maturity, c.whole.subValue(1L))
      c.no(c.maturity, c.selling(30000L, c.maturity))
      // Anything beside it is worth offering.
      val more = if (isErg) of(erg("7"), Seq(Token(stableToken, 1L))) else of(minBox + 1L, Seq(Token(SigUSD, 700L)))
      more.no(more.maturity, more.whole)
      more.ok(more.maturity, more.selling(30000L, more.maturity))
    }
  }

  property("a split vault takes its currency as one entry: many small ones would make a box no share vault can pull") {
    withCtx { ctx =>
      // The node allows a box to list one token id many times. The SDK does not, so the bond's script is run alone.
      def pieces(t: Token, n: Int): Seq[Token] = Seq.fill(n - 1)(Token(t.id, 1L)) :+ Token(t.id, t.amount - n + 1L)
      def cut(v: UTXO, n: Int): UTXO = v.setTokens(v.tokens.head +: pieces(v.tokens(1), n): _*)
      for ((name, rule, payload) <- rulesOf(ctx)) withClue(s"$name: ") {
        val c = live(flow(ctx, TokenBond, collateral = Seq(Token(SigUSD, 2000L)), liq = rule, extra = payload(None)))
        val back = Some(borrowerPart(c.f, c.bond, erg("9.999"), Seq(Token(SigUSD, 1230L))))
        scriptAllows(c.tx(c.maturity, c.vault(770L), back), 0) shouldBe true
        Seq(2, 80).foreach(n => withClue(s"$n entries: ")(scriptAllows(c.tx(c.maturity, cut(c.vault(770L), n), back), 0) shouldBe false))
        // What 80 entries would do: the vault itself fits, and a share vault holding the same tokens does not.
        val large = cut(c.vault(770L), 80)
        inputAt(large, ctx, 0).bytes.length should be <= 4096
        inputAt(large.setContract(exchange(ctx).dutchVault), ctx, 0).bytes.length should be > 4096
      }
    }
  }

  // ═══ WHO DECIDES WHAT THE VAULT DOES ══════════════════════════════════════

  property("R6: every liquidation expression in the repository refuses a vault that names a rule it did not choose") {
    withCtx { ctx =>
      // The folder is read, so that a new expression cannot be added without being tried here.
      val sources = new java.io.File("contracts/bonds/liquidations").list().toSeq.sorted
      sources shouldBe Seq("ZC_Standard_AuctionLiquidation.ergo", "ZC_Standard_ERG_SigUSD_Liquidation.ergo", "ZC_Standard_VaultSale.ergo")
      val hostile = bytesValue(alwaysTrue(ctx).hashedValueBytes)
      val junk = Seq[Seq[ErgoValue[_]]](Seq(hostile), Seq(ErgoValue.of(1)), Seq(bytesValue(Array.emptyByteArray)), Seq(bytesValue(saleRule(ctx).hashedValueBytes)))
      for (kind <- kinds; (name, rule, payload) <- rulesOf(ctx)) withClue(s"$name, $kind: ") {
        val isErg = kind == ErgBond
        def tries(c: Case, plain: UTXO, back: Option[UTXO]): Unit = {
          c.ok(c.maturity, plain, back)
          junk.foreach(r => c.no(c.maturity, plain.setRegs(plain.registers ++ r: _*), back))
          val full = c.selling(30000L, c.maturity).registers
          c.no(c.maturity, plain.setRegs(full: _*), back)
        }
        val own = if (isErg) Nil else Seq(Token(SigUSD, 770L))
        val split = live(flow(ctx, kind, collateralValue = if (isErg) erg("7.7") else minBox, collateral = defaultCollateral ++ own, liq = rule, extra = payload(None)))
        tries(split, split.vault(split.debt), Some(borrowerPart(split.f, split.bond, minBox, defaultCollateral)))
        val poor = live(flow(ctx, kind, collateralValue = if (isErg) erg("7") else minBox, collateral = own.map(_ - 70L), liq = rule, extra = payload(None)))
        tries(poor, poor.whole, None)
        val sale = shortOf(ctx, kind, rule, payload(None))
        val good = sale.selling(30000L, sale.maturity)
        sale.ok(sale.maturity, good)
        sale.no(sale.maturity, good.withRegNum(6, hostile))
        sale.no(sale.maturity, good.setRegs(good.registers.take(2): _*))
      }
    }
  }

  // ═══ SEVERAL BONDS, EXTREME AMOUNTS ═══════════════════════════════════════

  property("two bonds of one borrower need two vaults, and two payments when both are split") {
    everywhere { (ctx, kind, rule, payload) =>
      val isErg = kind == ErgBond
      def pair(own: Boolean) = Seq(0L, 1L).map(i => live(flow(ctx, kind, collateralValue = i + (if (own || !isErg) erg("10") else erg("5")),
        collateral = defaultCollateral ++ (if (isErg || !own) Nil else Seq(Token(SigUSD, 2000L))), liq = rule, extra = payload(None))))
      def both(cases: Seq[Case], vaults: Seq[Int], backs: Seq[Int], outs: Seq[UTXO]): UnsignedTransaction = {
        val ins = cases.indices.map { i =>
          val in = cases(i).bond.withCtxVar(0.toByte, liqVar(rule)).withCtxVar(1.toByte, ErgoValue.of(vaults(i)))
          backs.lift(i).fold(in)(b => in.withCtxVar(2.toByte, ErgoValue.of(b)))
        }
        buildAt(ctx, cases.head.maturity, ins :+ funding(ctx, executor(ctx), 7, 3 * slack), outs, executor(ctx).getAddress)
      }
      val covered = pair(own = true)
      val at = covered.head.maturity
      val outs = covered.map(c => c.vault(c.debt).setCreationHeight(at)) ++ covered.map(c =>
        if (isErg) borrowerPart(c.f, c.bond, c.nano - c.debt, defaultCollateral)
        else borrowerPart(c.f, c.bond, c.nano - minBox, defaultCollateral :+ Token(SigUSD, 1230L)))
      accepts(executor(ctx), both(covered, Seq(0, 1), Seq(2, 3), outs))
      rejectsAtSigning(executor(ctx), both(covered, Seq(0, 1), Seq(2, 2), outs))
      rejectsAtSigning(executor(ctx), both(covered, Seq(0, 0), Seq(2, 3), outs))
      val short = pair(own = false)
      val sales = short.map(_.selling(30000L, at))
      accepts(executor(ctx), both(short, Seq(0, 1), Nil, sales))
      rejectsAtSigning(executor(ctx), both(short, Seq(0, 0), Nil, sales))
      rejectsAtSigning(executor(ctx), both(short, Seq(1, 0), Nil, sales))
    }
  }

  property("the smallest repayment and one too large to price still settle") {
    everywhere { (ctx, kind, rule, payload) =>
      if (kind == TokenBond) {
        val tiny = live(flow(ctx, kind, repayment = 1L, principalAssets = Seq(Token(SigUSD, 1L)), liq = rule, extra = payload(None)))
        tiny.debt shouldBe 2L
        tiny.ok(tiny.maturity, tiny.selling(30000L, tiny.maturity))
        val two = live(flow(ctx, kind, repayment = 1L, principalAssets = Seq(Token(SigUSD, 1L)), collateral = Seq(Token(SigUSD, 2L)),
          collateralValue = minBox, liq = rule, extra = payload(None)))
        two.ok(two.maturity, two.vault(2L))
      }
      val huge = live(flow(ctx, kind, repayment = Long.MaxValue, liq = rule, extra = payload(Some(Long.MaxValue))))
      huge.no(huge.maturity, huge.whole)
      huge.ok(huge.maturity, huge.selling(60000L, huge.maturity))
    }
  }

  // ═══ BEFORE MATURITY: THE ORACLE ══════════════════════════════════════════

  private def oracleCase(ctx: BlockchainContext, kind: Kind, nano: Long, tokens: Seq[Token], repayment: Long,
                         extra: Seq[Long] = Seq(15000L, 30L)): Case =
    live(flow(ctx, kind, collateralValue = nano, collateral = tokens, repayment = repayment,
      principalValue = if (kind == ErgBond) repayment else 0L, principalAssets = if (kind == ErgBond) Nil else Seq(Token(SigUSD, repayment)),
      extra = extra, liq = scripts(ctx).oracle))

  property("oracle: under its ratio a loan goes on sale from 1.2 times that ratio, in both markets") {
    withCtx { ctx =>
      // $8 repaid at 0.5 ERG per USD: 150% is 6 ERG. And 4 ERG repaid against 2 ERG and $7.99, 5.995 ERG in all.
      val usd = oracleCase(ctx, TokenBond, erg("5.999999999"), Nil, 800L)
      val nano = oracleCase(ctx, ErgBond, erg("2"), Seq(Token(SigUSD, 799L)), erg("4"))
      for (c <- Seq(usd, nano)) withClue(s"${c.f.kind}: ") {
        val at = c.f.height
        val data = Seq(oracleBox(c.f))
        c.ok(at, c.selling(18000L, at), None, data)
        Seq(17999L, 18001L, 30000L).foreach(s => c.no(at, c.selling(s, at), None, data))
        c.no(at, c.whole, None, data)
        c.no(at, c.selling(18000L, at).subValue(1L), None, data)
      }
    }
  }

  property("oracle: the start of an early sale is capped at 600%, and is 300% at least beside a token no oracle prices") {
    withCtx { ctx =>
      val odd = Seq(Token(collateralToken, 100L))
      for ((ratio, tokens, start) <- Seq((13000L, Nil, 15600L), (13001L, Nil, 15601L), (20000L, Nil, 24000L), (49999L, Nil, 59998L), (50000L, Nil, 60000L),
        (90000L, Nil, 60000L), (Long.MaxValue, Nil, 60000L), (13000L, odd, 30000L), (24999L, odd, 30000L), (25010L, odd, 30012L), (40000L, odd, 48000L), (90000L, odd, 60000L))) {
        withClue(s"ratio $ratio, $tokens: ") {
          SalePricing.earlyStart(ratio, tokens.nonEmpty) shouldBe start
          // 1.6 ERG is $3.20 against $8, under every ratio here that a sale is tried at.
          val c = oracleCase(ctx, TokenBond, erg("1.6"), tokens, 800L, Seq(ratio, 30L))
          val at = c.f.height
          c.ok(at, c.selling(start, at), None, Seq(oracleBox(c.f)))
          c.no(at, c.selling(start - 1L, at), None, Seq(oracleBox(c.f)))
          c.no(at, c.selling(start + 1L, at), None, Seq(oracleBox(c.f)))
        }
      }
      // SigUSD beside an ERG loan is priced, so it does not raise the start. What a borrower asked for at maturity does not either.
      val priced = oracleCase(ctx, ErgBond, erg("2"), Seq(Token(SigUSD, 700L)), erg("4"), Seq(15000L, 30L, 16000L, 60000L))
      priced.ok(priced.f.height, priced.selling(18000L, priced.f.height), None, Seq(oracleBox(priced.f)))
      priced.no(priced.f.height, priced.selling(60000L, priced.f.height), None, Seq(oracleBox(priced.f)))
    }
  }

  property("oracle: no amount comes from the oracle's price, so a borrower cannot pay a SigUSD loan in ERG at $1") {
    withCtx { ctx =>
      // The finding of 30 December 2026: $6.03 owed, 10 ERG or $20 behind it, and the loan's own ratio set to exactly that.
      val c = live(flow(ctx, TokenBond, extra = Seq(33167L, 30L), liq = scripts(ctx).oracle, repayment = 603L, collateral = Nil))
      val (at, price) = (c.f.height + 8, 501050000L)
      val data = Seq(oracleBox(c.f, price, created = at))
      // What passed before: the lender paid 105% of the debt in ERG at the oracle's price, the rest to the borrower.
      for (cents <- Seq(634L, 664L)) {
        val owed = cents * price / 100L
        rejectsAtSigning(c.f.owner, c.tx(at, vaultBox(c.f, c.bond.id, owed, Seq.empty, 1.toByte),
          Some(borrowerPart(c.f, c.bond, c.nano - owed)), data, by = c.f.owner))
      }
      // Now they can only put it on sale, and get it back for 110% in SigUSD.
      val start = SalePricing.earlyStart(33167L, unpriced = false)
      start shouldBe 39800L
      val sale = onSale(c.f, spendOutput(accepts(c.f.owner, c.tx(at, c.selling(start, at), None, data, by = c.f.owner)), 0), start, at, c.bond.id)
      rejectsAtSigning(c.f.owner, sale.tx(at + 1, Whole, sale.sold(at + 1, 663L), Some(sale.back(at + 1, Whole, 0L)), by = c.f.owner))
      val done = accepts(c.f.owner, sale.tx(at + 1, Whole, sale.sold(at + 1, 664L), Some(sale.back(at + 1, Whole, 0L)), by = c.f.owner))
      done.getOutputsToSpend.get(0).getTokens.get(1).getValue.longValue shouldBe 664L
    }
  }

  property("oracle: collateral with 110% in the loan's own currency is split early too, and currency alone goes to the lender") {
    withCtx { ctx =>
      // $11.90 against $8, whose ratio is 150%, beside 0.02 ERG: the lender gets $8.80.
      val c = oracleCase(ctx, TokenBond, erg("0.02"), Seq(Token(SigUSD, 1190L)), 800L)
      val (at, data) = (c.f.height, Seq(oracleBox(c.f)))
      val back = borrowerPart(c.f, c.bond, erg("0.019"), Seq(Token(SigUSD, 310L)))
      c.ok(at, c.vault(880L), Some(back), data)
      c.no(at, c.vault(879L), Some(back), data)
      c.no(at, c.vault(880L), Some(back.setTokens(Token(SigUSD, 309L))), data)
      c.no(at, c.selling(18000L, at), None, data)
      c.no(at, c.whole, None, data)
      // $8.70 and nothing else is short of $8.80, with nothing to sell.
      val poor = oracleCase(ctx, TokenBond, minBox, Seq(Token(SigUSD, 870L)), 800L)
      poor.ok(at, poor.whole, None, data)
      poor.no(at, poor.selling(18000L, at), None, data)
    }
  }

  property("oracle: strictly below the borrower's ratio only, at any data-input position") {
    withCtx { ctx =>
      val below = oracleCase(ctx, TokenBond, 5999999999L, Nil, 800L)
      val at = below.f.height
      val (oracle, decoy) = (oracleBox(below.f), inputAt(UTXO(Contract.SIGMA_TRUE, minBox), ctx, 21))
      Seq(Seq(oracle), Seq(decoy, oracle), Seq(oracle, decoy)).foreach(data => below.ok(at, below.selling(18000L, at), None, data))
      Seq(6000000000L, 6000000001L).foreach { nano =>
        val healthy = oracleCase(ctx, TokenBond, nano, Nil, 800L)
        healthy.nothing(at, Seq(oracleBox(healthy.f)))
      }
      // The same in ERG, where the SigUSD is what the price moves: 2 ERG and $8 are 6 ERG, 150% of 4.
      val even = oracleCase(ctx, ErgBond, erg("2"), Seq(Token(SigUSD, 800L)), erg("4"))
      even.nothing(at, Seq(oracleBox(even.f)))
      even.ok(at, even.selling(18000L, at), None, Seq(oracleBox(even.f, price = 499999999L)))
    }
  }

  property("oracle: stale, future, missing, ambiguous or malformed data never liquidates before maturity") {
    withCtx { ctx =>
      for (kind <- kinds) withClue(s"$kind: ") {
        val c = if (kind == TokenBond) oracleCase(ctx, kind, erg("5"), Nil, 800L)
          else oracleCase(ctx, kind, erg("2"), Seq(Token(SigUSD, 700L)), erg("4"))
        val h = c.f.height
        def no(data: Seq[InputUTXO]): Unit = c.nothing(h, data)
        c.ok(h, c.selling(18000L, h), None, Seq(oracleBox(c.f, created = h - 30)))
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

  property("oracle: missing or invalid terms block an early sale but not the one at maturity") {
    withCtx { ctx =>
      Seq(Seq.empty[Long], Seq(40000L), Seq(0L, 30L), Seq(-1L, 30L), Seq(40000L, 0L), Seq(40000L, 100001L)).foreach { extra =>
        withClue(s"$extra: ") {
          val c = oracleCase(ctx, TokenBond, erg("5"), defaultCollateral, 800L, extra)
          for (at <- Seq(c.f.height, c.maturity - 1)) {
            c.nothing(at, Seq(oracleBox(c.f, created = at)))
            c.no(at, c.selling(48000L, at), None, Seq(oracleBox(c.f, created = at)))
          }
          c.ok(c.maturity, c.selling(30000L, c.maturity))
        }
      }
      // The longest age it takes.
      val old = oracleCase(ctx, TokenBond, erg("5"), Nil, 800L, Seq(15000L, 100000L))
      old.ok(old.f.height, old.selling(18000L, old.f.height), None, Seq(oracleBox(old.f, created = old.f.height - 100000)))
    }
  }

  property("oracle: from maturity the loan sells on maturity's terms, whatever its ratio and with no oracle") {
    withCtx { ctx =>
      val c = oracleCase(ctx, TokenBond, erg("5"), Nil, 800L)
      val last = c.maturity - 1
      c.ok(last, c.selling(18000L, last), None, Seq(oracleBox(c.f, created = last)))
      c.no(last, c.selling(30000L, last), None, Seq(oracleBox(c.f, created = last)))
      c.no(c.maturity, c.selling(18000L, c.maturity), None, Seq(oracleBox(c.f, created = c.maturity)))
      c.ok(c.maturity, c.selling(30000L, c.maturity))
    }
  }

  property("oracle: recollateralizing up to the ratio stops a sale that was open, and buys no second dodge") {
    withCtx { ctx =>
      def grown(nano: Long): (Case, Case, Int) = {
        val c = oracleCase(ctx, TokenBond, nano, Nil, 800L)
        val at = c.f.height + recollateralizeWait
        val next = accepts(c.f.owner, recollateralizeTx(c.f, c.bond, c.bond.toUTXO.addValue(1L), at))
        (c, Case(c.f, spendOutput(next, 0)), at)
      }
      def sale(c: Case, at: Int) = c.tx(at, c.selling(18000L, at), None, Seq(oracleBox(c.f, created = at - 1)))
      // One nanoERG lifts it to exactly the ratio, which is not below it.
      val (open, closed, at) = grown(5999999999L)
      accepts(executor(ctx), sale(open, at))
      rejectsAtSigning(executor(ctx), sale(closed, at))
      // Still below: the box moved and voided one liquidation, but it cannot move again before the next.
      val (_, dodged, then) = grown(5999999998L)
      rejectsAtSigning(dodged.f.owner, recollateralizeTx(dodged.f, dodged.bond, dodged.bond.toUTXO.addValue(1L), then + 1))
      accepts(executor(ctx), sale(dodged, then + 1))
    }
  }

  // ═══ FROM LOAN TO CLAIM ═══════════════════════════════════════════════════

  property("a whole default: started, sold in parts by the real rules, and claimed with the bond unit") {
    everywhere { (ctx, kind, rule, payload) =>
      val isErg = kind == ErgBond
      val f = flow(ctx, kind, collateralValue = if (isErg) erg("1") else erg("20"), collateral = Seq(Token(collateralToken, 100000L)), liq = rule, extra = payload(None))
      val fill = filled(f)
      val c = Case(f, spendOutput(fill, 1))
      val at = c.maturity
      val s0 = onSale(f, spendOutput(c.ok(at, c.selling(30000L, at)), 0), 30000L, at, c.bond.id)
      val s1 = s0.then(s0.ok(at + 30, Whole * 7 / 10, s0.next(at + 30, Whole * 7 / 10)), Whole * 7 / 10)
      // The holder may not cut it short.
      rejectsAtSigning(f.holder, standardClaimTx(f, s1.in, spendOutput(fill, 0)))
      val s2 = s1.then(s1.ok(at + 70, Whole / 2, s1.next(at + 70, Whole / 2)), Whole / 2)
      val end = Whole / 2 - (BigInt(s2.debt - s2.held) * Whole / (s2.price(at + 80) - s2.c)).toLong - 1L
      val done = s2.ok(at + 80, end, s2.sold(at + 80), Some(s2.back(at + 80, end)))
      val got = accepts(f.holder, standardClaimTx(f, spendOutput(done, 0), spendOutput(fill, 0)))
      val paid = got.getOutputsToSpend.get(0)
      if (isErg) paid.getValue.longValue shouldBe erg("7.7") else paid.getTokens.get(0).getValue.longValue shouldBe 770L
    }
  }

  for (kind <- kinds) property(s"$kind: random loans, prices, heights and purchases leave the lender 110% in the loan's currency, or everything") {
    withCtx { ctx =>
      val random = new Random(20261230L)
      def pick(n: Long): Long = (random.nextDouble() * n).toLong
      var seen = Map.empty[String, Int].withDefaultValue(0)
      for (i <- 1 to 40; (name, rule, payload) <- rulesOf(ctx)) {
        val repayment = if (kind == ErgBond) erg("0.1") + pick(erg("9")) else 10L + pick(900L)
        val asked = if (random.nextBoolean()) Some(pick(80000L)) else None
        val tokens = (if (random.nextBoolean()) Seq(Token(collateralToken, 1L + pick(100L))) else Nil) ++
          (if (random.nextBoolean()) Seq(Token(SigUSD, 1L + pick(2500L))) else Nil)
        val ratio = 11000L + pick(40000L)
        val f = flow(ctx, kind, collateralValue = minBox + (if (random.nextInt(4) == 0) 0L else pick(if (random.nextBoolean()) erg("15") else erg("0.01"))), collateral = tokens,
          repayment = repayment, liq = rule, principalValue = if (kind == ErgBond) minBox else 0L,
          extra = if (name == "oracle rule") Seq(ratio, 30L) ++ asked.toSeq.flatMap(o => Seq(0L, o)) else payload(asked))
        val c = live(f)
        val price = 100000000L + pick(900000000L)
        val before = name == "oracle rule" && random.nextBoolean()
        val at = if (before) f.height else c.maturity + pick(1600L).toInt
        val data = Seq(oracleBox(f, price, created = at))
        withClue(s"case $i, $name, $kind, repayment $repayment, ${c.nano} nanoERG, $tokens, $asked, ratio $ratio, price $price, at $at: ") {
          val usd = tokens.filter(_.id == SigUSD).map(t => BigInt(t.amount)).sum
          val value = BigInt(c.nano) * 100 + usd * price
          val under = value * 10000 < BigInt(repayment) * (if (kind == ErgBond) 100 else price) * ratio
          val start = if (before) SalePricing.earlyStart(ratio, tokens.exists(_.id == collateralToken))
            else asked.getOrElse(30000L).max(30000L).min(60000L)
          if (before && !under) { seen += "closed" -> (seen("closed") + 1); c.nothing(at, data); c.no(at, c.selling(start, at), None, data) }
          else settledBy(f, c.bond, start) match {
            case Split(ergs, proceeds, back) =>
              seen += "split" -> (seen("split") + 1)
              val vault = vaultBox(f, c.bond.id, ergs, proceeds, 1.toByte)
              val part = back.map { case (v, ts) => borrowerPart(f, c.bond, math.max(v, minBox), ts) }
              c.ok(at, vault, part, data)
              c.no(at, vault.subValue(1L), part, data)
              c.no(at, c.selling(start, at), None, data)
              back.filter(_._1 > minBox).foreach { case (v, ts) => c.no(at, vault, Some(borrowerPart(f, c.bond, v - 1L, ts)), data) }
            case Everything =>
              seen += "whole" -> (seen("whole") + 1)
              c.ok(at, c.whole, None, data)
              c.no(at, c.selling(start, at), None, data)
            case Sells(from) =>
              seen += "sale" -> (seen("sale") + 1)
              c.no(at, c.whole, None, data)
              var s = onSale(f, spendOutput(c.ok(at, c.selling(from, at), None, data), 0), from, at, c.bond.id)
              // Up to two parts, then either the rest at a later height, or the holder at 110%.
              var h = at
              for (_ <- 1 to 2) {
                h += 1 + random.nextInt(60)
                val after = s.left - 10000000L - pick(s.left / 2)
                if (after > 0 && s.held + s.cost(h, after) < s.debt) s = s.then(s.ok(h, after, s.next(h, after)), after)
              }
              h += random.nextInt(160)
              val over = s.held + s.cost(h, 0L) - s.debt
              over should be >= 0L
              val dust = if (s.erg) over < minBox else over == 0L
              val done = s.ok(h, 0L, if (dust) s.sold(h, s.debt + over) else s.sold(h), if (dust) None else Some(s.back(h, 0L)))
              val got = done.getOutputsToSpend.get(0)
              (if (s.erg) got.getValue.longValue else got.getTokens.get(1).getValue.longValue) should be >= s.debt
              val holder = s.copy(asset = f.asset)
              if (s.price(h) == BigInt(s.debt)) accepts(lender(ctx), holder.collect(h)) else rejectsAtSigning(lender(ctx), holder.collect(h))
          }
        }
      }
      info(s"seen: ${seen.toSeq.sorted.mkString(", ")}")
      seen.keySet should contain allOf ("sale", "whole", "split", "closed")
    }
  }
}
