package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{Market => StdMarket}
import org.scalatest.propspec.AnyPropSpec
import sigma.ast.{BoolToSigmaProp, ByteArrayConstant, EQ, ErgoTree}

import scala.util.Try

/** Regressions from the second review (2026-12-25): loans a borrower could make that nobody can liquidate. */
class ZcSecondReviewSpec extends AnyPropSpec with VaultSaleSupport {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val kinds = Seq[Kind](ErgBond, TokenBond)
  private val MaxBox = 4096

  /** A script of exactly `size` bytes. What it says does not matter: only that a box paying it must hold all of it. */
  private def scriptOf(size: Int): Contract = {
    def of(pad: Int) = Contract(ErgoTree.fromProposition(ErgoTree.defaultHeaderWithVersion(0),
      BoolToSigmaProp(EQ(ByteArrayConstant(Array.fill(pad)(7.toByte)), ByteArrayConstant(Array[Byte](1))))))
    val tree = of(size - (of(1000).propBytes.length - 1000))
    tree.propBytes.length shouldBe size
    tree
  }

  private def tokens(n: Int): Seq[Token] = (1 to n).map(i => Token(ErgoId.create(f"$i%02x" * 32), 1000000L))

  private def bytesOf(box: UTXO, ctx: BlockchainContext): Int = inputAt(box, ctx, 0).bytes.length

  /** The base's flow with `script` as the borrower. */
  private def borrowedBy(f: Flow, script: Contract, priced: Boolean = false): Flow = {
    val hash = bytesValue(hashOf(script))
    val fixed = f.order.withRegNum(6, hash)
    val order = if (!priced) fixed else {
      val m = if (f.kind == ErgBond) StdMarket.Erg else StdMarket.SigUsd
      val policies = ErgoValue.of(sigma.Colls.fromArray(Array(alwaysTrue(f.ctx).hashedValueBytes, Array.emptyByteArray)
        .map(sigma.Colls.fromArray(_)))(sigma.collRType(sigma.ByteType)),
        ErgoType.collType(org.ergoplatform.appkit.scalaapi.scalaByteType))
      fixed.setContract(ZcStandardSpecBase.compiled(f.ctx).market(m).pricedOrder).withRegNum(8, policies).withRegNum(9, longsValue())
    }
    val made = inputAt(order, f.ctx, 0)
    val in = if (priced) made.withCtxVar(2.toByte, liqVar(alwaysTrue(f.ctx))) else made
    f.copy(order = order, orderIn = in, unit = f.unit.setTokens(Token(in.id, 1L)),
      bond = f.bond.setTokens(Token(in.id, 2L) +: f.collateral: _*).withRegNum(4, bytesValue(in.id.getBytes)).withRegNum(5, hash),
      principal = f.principal.setContract(script).withRegNum(4, bytesValue(in.id.getBytes)))
  }

  for (kind <- kinds; priced <- Seq(false, true)) property(
    s"$kind priced=$priced order: the borrower's script is at most as long as the bond's, so a settlement can always pay it") {
    withCtx { ctx =>
      val limit = bondOf(ctx, kind).propBytes.length
      def fill(size: Int) = { val f = borrowedBy(flow(ctx, kind), scriptOf(size), priced); (f, standardFillTx(f)) }
      val (f, tx) = fill(limit)
      accepts(f.holder, tx)
      val (over, refused) = fill(limit + 1)
      rejectsAtSigning(over.holder, refused)
    }
  }

  property("every token market's order holds the borrower's script to its own bond's length") {
    withCtx { ctx =>
      val s = ZcStandardSpecBase.compiled(ctx)
      StdMarket.all.filterNot(_.hasOracle).foreach { m =>
        withClue(s"$m: ") {
          def fill(size: Int): Flow = {
            val lent = Seq(Token(m.token.get, 600L))
            val f0 = flow(ctx, TokenBond, principalAssets = lent)
            borrowedBy(f0.copy(order = f0.order.setContract(s.loan(m).order), bond = f0.bond.setContract(s.loan(m).bond)), scriptOf(size))
          }
          val limit = s.loan(m).bond.propBytes.length
          val (at, over) = (fill(limit), fill(limit + 1))
          accepts(at.holder, standardFillTx(at))
          rejectsAtSigning(over.holder, standardFillTx(over))
        }
      }
    }
  }

  for (kind <- kinds) property(s"$kind: with a longer script, a bond holding its debt could never settle; at the limit every split fits") {
    withCtx { ctx =>
      for ((name, rule, payload) <- Seq(("auction", scripts(ctx).auction, Seq.empty[Long]), ("oracle", scripts(ctx).oracle, Seq(15000L, 30L))))
        withClue(s"$name: ") {
          val own = if (kind == ErgBond) Nil else Seq(Token(SigUSD, 2000L))
          def bondWith(script: Contract, n: Int): (Flow, InputUTXO, UTXO, UTXO) = {
            val f = borrowedBy(flow(ctx, kind, collateral = tokens(n) ++ own, liq = rule, extra = payload), script)
            val bond = inputAt(f.bond, ctx, 31)
            val Split(ergs, proceeds, Some((nano, rest))) = settledBy(f, bond, 30000L)
            (f, bond, vaultBox(f, bond.id, ergs, proceeds, 1.toByte), tagged(script, nano, bond.id, rest))
          }
          // 3,600 bytes: the loan can be paid out, and the bond made, but nothing can give the collateral back.
          val (f, bond, vault, back) = bondWith(scriptOf(3600), 15)
          bytesOf(f.principal, ctx) should be <= MaxBox
          bytesOf(f.bond, ctx) should be <= MaxBox
          val late = f.maturity.toInt + 100000
          val stamped = vault.setCreationHeight(late)
          accepts(executor(ctx), settleTx(f, bond, late, stamped, Some(back)))
          bytesOf(back, ctx) should be > MaxBox // a node refuses that output
          rejectsAtSigning(executor(ctx), settleTx(f, bond, late, proceedsBox(f, bond).setCreationHeight(late), None))
          rejectsAtSigning(executor(ctx), settleTx(f, bond, late, sellingBox(f, bond, 30000L, late), None))
          rejectsAtSigning(executor(ctx), settleTx(f, bond, late, stamped, None))
          // At the limit: the most tokens a bond can hold, and the borrower's box is still smaller than the bond.
          val script = scriptOf(bondOf(ctx, kind).propBytes.length)
          val most = (1 to 100).takeWhile(n => bytesOf(bondWith(script, n)._1.bond, ctx) <= MaxBox).last
          val (g, held, paid, largest) = bondWith(script, most)
          most should be > 30
          // A node also wants 360 nanoERG a byte. Whoever settles may add it: the rule sets only the least the borrower gets.
          val valued = largest.setValue(math.max(largest.value, 360L * MaxBox))
          bytesOf(valued, ctx) should be < bytesOf(g.bond, ctx)
          valued.value should be >= 360L * bytesOf(valued, ctx)
          accepts(executor(ctx), settleTx(g, held, g.maturity.toInt, paid.setCreationHeight(g.maturity.toInt), Some(valued)))
          // The order that carries this much fits its own box too.
          bytesOf(g.order, ctx) should be <= MaxBox
        }
    }
  }

  for (kind <- kinds) property(s"$kind: at the longest script and with the most tokens a bond holds, every box of a sale fits too") {
    withCtx { ctx =>
      val script = scriptOf(bondOf(ctx, kind).propBytes.length)
      // None of it is the loan's currency, so the vault and the borrower's box each gain an entry for it on the way.
      def bondWith(n: Int): (Flow, InputUTXO) = {
        val f = borrowedBy(flow(ctx, kind, collateralValue = if (kind == ErgBond) minBox else 14L * Parameters.OneErg,
          collateral = (1 to n).map(i => Token(ErgoId.create(f"$i%02x" * 32), Long.MaxValue)), liq = scripts(ctx).auction, extra = Nil), script)
        (f, inputAt(f.bond, ctx, 31))
      }
      val most = (1 to 100).takeWhile(n => bytesOf(bondWith(n)._1.bond, ctx) <= MaxBox).last
      for (n <- Seq(30, most)) withClue(s"$n tokens: ") {
        val (f, bond) = bondWith(n)
        val at = f.maturity.toInt
        val made = accepts(executor(ctx), settleTx(f, bond, at, sellingBox(f, bond, 60000L, at).setRegs(
          proceedsBox(f, bond).registers ++ saleRegs(ctx, f.data.head, 30000L, at.toLong, if (kind == ErgBond) minBox else 0L,
            f.principalToken.fold(Array.emptyByteArray)(_.getBytes), borrower = script): _*), None))
        val vault = spendOutput(made, 0)
        val sale = onSale(f, vault, 30000L, at, bond.id).copy(borrower = script)
        val next = sale.next(at + 30, Whole * 7 / 10)
        val part = sale.ok(at + 30, Whole * 7 / 10, next.setValue(math.max(next.value, 360L * MaxBox)))
        val later = sale.copy(raised = 0L, real = null)
        val back = later.back(at + 60, 1L)
        val end = later.ok(at + 60, 1L, later.sold(at + 60), Some(back.setValue(math.max(back.value, 360L * MaxBox))))
        val sizes = Seq(bond, vault, spendOutput(part, 0), spendOutput(end, 0), spendOutput(end, 1)).map(_.bytes.length)
        info(s"$n tokens, bytes: bond ${sizes.head}, on sale ${sizes(1)}, after a part ${sizes(2)}, sold ${sizes(3)}, borrower's ${sizes(4)}")
        sizes.tail.foreach(_ should be <= sizes.head)
      }
    }
  }

  property("policy: collateral lists each token once, since common wallet software cannot spend a box that repeats one") {
    withCtx { ctx =>
      val twice = Seq(Token(SigUSD, 60L), Token(SigUSD, 60L))
      for (kind <- kinds) withClue(s"$kind: ") {
        // Judged alone, with the policy as the whole script of a box shaped like an offer.
        def judged(collateral: Seq[Token]): Boolean = {
          val f = flow(ctx, kind, collateral = collateral, extra = Seq(13000L, 30L), liq = scripts(ctx).oracle)
          val shell = inputAt(UTXO(marketOf(ctx, kind).policy, 100 * minBox, Nil, Seq(bytesValue(hashOf(lenderTree(ctx))),
            longsValue(0L, 1L, 100000L, batchingFee, batchingFee, 13000L, ctx.getHeight + 5000L, 1L, 30L, 0L, 0L))), ctx, 5)
          scriptAllows(buildAt(ctx, f.height, Seq(shell, funding(ctx, f.holder, 1, slack, Seq(Token(f.asset, 2L)) ++ f.collateral)),
            Seq(UTXO(lenderTree(ctx), minBox), f.bond), f.holder.getAddress, dataInputs = Seq(oracleBox(f))), 0)
        }
        judged(Seq(Token(SigUSD, 120L))) shouldBe true
        judged(defaultCollateral ++ Seq(Token(SigUSD, 120L), Token(stableToken, 1L))) shouldBe true
        judged(twice) shouldBe false
        judged(Seq(Token(stableToken, 5L), Token(SigUSD, 120L), Token(stableToken, 5L))) shouldBe false
      }
      // Why: the rule lets anyone put such a bond's collateral on sale, but the SDK refuses to sign it.
      val f = flow(ctx, ErgBond, collateralValue = minBox, collateral = twice, liq = scripts(ctx).auction, extra = Nil)
      val bond = inputAt(f.bond, ctx, 31)
      val tx = settleTx(f, bond, f.maturity.toInt, sellingBox(f, bond, 30000L, f.maturity.toInt), None)
      scriptAllows(tx, 0) shouldBe true
      Try(executor(ctx).sign(tx)).isFailure shouldBe true
    }
  }

  for (kind <- kinds; priced <- Seq(false, true)) property(
    s"$kind priced=$priced order: fills take at most 30 distinct collateral tokens, while cancel and refund stay open (SF-06)") {
    withCtx { ctx =>
      def make(coll: Seq[Token]): Flow = borrowedBy(flow(ctx, kind, collateral = coll), borrowerTree(ctx), priced)

      val atLimit = make(tokens(30))
      val signed30 = accepts(atLimit.holder, standardFillTx(atLimit))
      info(s"$kind priced=$priced fill with 30 tokens: cost ${signed30.getCost}")

      val overLimit = make(tokens(31))
      scriptAllows(standardFillTx(overLimit), 0) shouldBe false
      rejectsAtSigning(overLimit.holder, standardFillTx(overLimit))

      // Duplicate collateral token IDs are rejected by the order script itself (not just SDK signing).
      val single = make(Seq(Token(SigUSD, 120L)))
      scriptAllows(standardFillTx(single), 0) shouldBe true
      for (dup <- Seq(
        Seq(Token(SigUSD, 60L), Token(SigUSD, 60L)),
        Seq(Token(stableToken, 5L), Token(SigUSD, 120L), Token(stableToken, 5L))
      )) {
        val f = make(dup)
        scriptAllows(standardFillTx(f), 0) shouldBe false
      }

      // Cancel and expiry refund stay open for orders that cannot fill (>30 or duplicate tokens).
      val cancelOver = buildAt(ctx, overLimit.height,
        Seq(overLimit.orderIn, funding(ctx, overLimit.owner, 2)),
        Seq(UTXO(borrowerTree(ctx), overLimit.order.value, overLimit.order.tokens)), overLimit.owner.getAddress)
      accepts(overLimit.owner, cancelOver)

      val refundOver = buildAt(ctx, overLimit.expiry.toInt,
        Seq(overLimit.orderIn.withCtxVar(0.toByte, ErgoValue.of(0)), funding(ctx, executor(ctx), 9)),
        Seq(tagged(borrowerTree(ctx), overLimit.order.value - overLimit.expiryFee, overLimit.orderIn.id, overLimit.order.tokens)),
        executor(ctx).getAddress)
      accepts(executor(ctx), refundOver)

      val dupOrder = make(Seq(Token(SigUSD, 60L), Token(SigUSD, 60L)))
      val cancelDup = buildAt(ctx, dupOrder.height,
        Seq(dupOrder.orderIn, funding(ctx, dupOrder.owner, 2)),
        Seq(UTXO(borrowerTree(ctx), dupOrder.order.value, dupOrder.order.tokens)), dupOrder.owner.getAddress)
      scriptAllows(cancelDup, 0) shouldBe true
    }
  }

  property("non-oracle token market order: fills take at most 30 distinct collateral tokens (SF-06)") {
    withCtx { ctx =>
      val s = ZcStandardSpecBase.compiled(ctx)
      val m = StdMarket.Lit
      def make(coll: Seq[Token]): Flow = {
        val lent = Seq(Token(m.token.get, 600L))
        val f0 = flow(ctx, TokenBond, collateral = coll, principalAssets = lent)
        borrowedBy(f0.copy(order = f0.order.setContract(s.loan(m).order), bond = f0.bond.setContract(s.loan(m).bond)), borrowerTree(ctx))
      }
      accepts(lender(ctx), standardFillTx(make(tokens(30))))
      val over = make(tokens(31))
      scriptAllows(standardFillTx(over), 0) shouldBe false
      rejectsAtSigning(over.holder, standardFillTx(over))
      scriptAllows(standardFillTx(make(Seq(Token(SigUSD, 60L), Token(SigUSD, 60L)))), 0) shouldBe false
    }
  }
}
