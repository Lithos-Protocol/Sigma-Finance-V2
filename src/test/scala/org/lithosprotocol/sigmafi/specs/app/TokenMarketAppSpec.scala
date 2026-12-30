package org.lithosprotocol.sigmafi
package specs.app

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, TxBuilder, UTXO}
import org.lithosprotocol.sigmafi.standard._
import org.scalatest.LoneElement._
import org.scalatest.propspec.AnyPropSpec

import scala.util.Try

/**
 * Loans in the markets without a price oracle, through the CLI's own commands, with every transaction signed. SigRSV has
 * no decimals and LIT has nine, the two ends of what a market's amounts can be; the short lifecycle runs in all ten.
 */
class TokenMarketAppSpec extends AnyPropSpec with SeriesAppSupport {
  /** Blocks until a sale from 300% is down to 110%. */
  private val Unsold = 92
  private val markets = Market.all.filterNot(_.hasOracle)
  private val ends = Seq[Market](Market.SigRsv, Market.Lit)

  private def id(m: Market): ErgoId = m.token.get

  private def world(ctx: BlockchainContext, m: Market): SeriesWorld = {
    val w = funded(ctx)
    Seq(borrower(ctx), lender(ctx), executor(ctx), other(ctx)).foreach(p => w.fund(p, erg("5"), Token(id(m), whole(m, 100000))))
    w
  }

  private def whole(m: Market, n: Long): Long = n * BigInt(10).pow(m.decimals).toLong

  /** 100 borrowed and 120 repaid, on 5 ERG and 50 tokens nothing prices. */
  private def order(m: Market, w: SeriesWorld, collateral: String = s"--collateral-erg 5 --collateral-token $collateralToken:50",
                    extra: String = ""): String =
    s"create-order --market $m --principal 100 --repayment 120 --maturity ${w.h + 1000} --exact-maturity $collateral $extra"

  private def bond(m: Market, w: SeriesWorld, collateral: String = s"--collateral-erg 5 --collateral-token $collateralToken:50"): StdBond = {
    val posted = w.cli(borrower(w.ctx), order(m, w, collateral)).head
    protocol.asBond(w.cli(lender(w.ctx), s"fill-order ${posted.id}")(1)).get
  }

  // ═══ THE LOAN ═════════════════════════════════════════════════════════════

  property("every token market: an order is found, filled, repaid and claimed in its own token") {
    withCtx { ctx =>
      markets.foreach { m =>
        withClue(s"$m: ") {
          val w = world(ctx, m)
          val (b, l) = (borrower(ctx), lender(ctx))
          val (b0, l0) = (w.balance(b, m), w.balance(l, m))
          val live = bond(m, w)
          live.market shouldBe m
          w.as(l).originVerified(live) shouldBe true
          w.as(l).bondMetadataIssues(live.asset) shouldBe empty
          w.balance(b, m) - b0 shouldBe whole(m, 100)
          w.cli(b, s"repay ${live.box.id}")
          w.as(l).settlements().loneElement.proceeds shouldBe Seq(Token(id(m), whole(m, 120)))
          w.cli(l, s"claim ${live.asset}")
          w.balance(l, m) - l0 shouldBe whole(m, 20)
          w.tokens(b)(collateralToken) shouldBe 4000L
        }
      }
    }
  }

  for (m <- ends) property(s"$m: an on-close order, and an expired one a batcher returns") {
    withCtx { ctx =>
      val w = world(ctx, m)
      val (b, l) = (borrower(ctx), lender(ctx))
      val onClose = w.cli(b, s"create-order --market $m --principal 100 --repayment 120 --duration 500 --collateral-erg 5").head
      protocol.asBond(w.cli(l, s"fill-order ${onClose.id}")(1)).get.maturity shouldBe w.h + 500L
      val stale = w.cli(b, order(m, w, extra = "--expires-in 50")).head
      w.at(w.h + 50)
      w.works should contain(s"refund-order ${stale.id}")
      w.runBatch().map(_._2) shouldBe Seq(true)
      w.as(l).orders() shouldBe empty
    }
  }

  for (m <- ends) property(s"$m: both sides are told what a loan without an oracle means, and amounts keep the token's decimals") {
    withCtx { ctx =>
      val w = world(ctx, m)
      val said = w.notes(borrower(ctx), order(m, w)).mkString("\n")
      said should include(s"borrow: 100 $m; repay 120 $m")
      said should include(s"132 $m (the repayment and a 10% charge)")
      said should include("raise --auction-opening")
      w.notes(borrower(ctx), order(m, w, extra = "--auction-opening 300")).mkString should not include "raise --auction-opening"
      said should include(s"you must hold $m again before maturity")
      said should include("must release it before maturity")
      said should not include "oracle price"
      val posted = w.cli(borrower(ctx), order(m, w)).head
      val lending = w.notes(lender(ctx), s"fill-order ${posted.id}").mkString("\n")
      lending should include("never triggers a liquidation")
      lending should include(s"cannot measure in $m")
      w.prints(lender(ctx), "orders") should include(s"borrow:      100 $m; repay 120 $m")
      val finer = "0." + "0" * m.decimals + "1"
      w.no(borrower(ctx), order(m, w).replace("--principal 100", s"--principal $finer")) should include(s"at most ${m.decimals} decimals")
    }
  }

  // ═══ DEFAULT ══════════════════════════════════════════════════════════════

  for (m <- ends) property(s"$m default: the collateral sells for a falling price in the token; the lender gets 110% and the borrower the rest") {
    withCtx { ctx =>
      val w = world(ctx, m)
      val (b, l, o) = (borrower(ctx), lender(ctx), other(ctx))
      val live = bond(m, w)
      // A crash in the only price there is changes nothing before maturity.
      w.at(live.maturity.toInt - 1, price * 1000)
      w.works.exists(_.contains(live.box.id.toString)) shouldBe false
      w.no(o, s"liquidate ${live.box.id}") should include("can be liquidated from then on")
      w.at(live.maturity.toInt)
      w.runBatch().map(_._2) shouldBe Seq(true)
      w.at(live.maturity.toInt + 40)
      // 300% of 120, less a third.
      val (now, debt) = (whole(m, 240), whole(m, 132))
      val (b0, o0, l0, e0) = (w.balance(b, m), w.balance(o, m), w.balance(l, m), w.nano(b))
      w.cli(o, s"buy-lot ${live.asset} --percent 25")
      o0 - w.balance(o, m) shouldBe now / 4
      w.tokens(o)(collateralToken) shouldBe 4012L // 12 of 50, rounded for the vault
      w.cli(o, s"buy-lot ${live.asset}")
      o0 - w.balance(o, m) shouldBe debt
      // 60 paid for a quarter and 72 for 30% of the lot: the borrower keeps 45% of the ERG and of the tokens.
      w.tokens(b)(collateralToken) shouldBe 3950L + 23L
      (w.nano(b) - e0) should (be >= erg("2.24") and be <= erg("2.26"))
      w.balance(b, m) shouldBe b0
      w.cli(l, s"claim ${live.asset}")
      w.balance(l, m) - l0 shouldBe debt
    }
  }

  for (m <- ends) property(s"$m default: unsold collateral goes to the lender, and collateral holding the debt is split at once") {
    withCtx { ctx =>
      val w = world(ctx, m)
      val unsold = bond(m, w)
      val b0 = w.balance(borrower(ctx), m)
      val covered = bond(m, w, s"--collateral-erg 1 --collateral-token ${id(m)}:${whole(m, 200)}")
      w.at(covered.maturity.toInt)
      w.works should contain allOf (s"liquidate ${covered.box.id}", s"liquidate ${unsold.box.id}")
      w.cli(executor(ctx), s"liquidate ${covered.box.id} ${unsold.box.id}")
      // 100 borrowed, 200 pledged, and 200 less 132 returned.
      w.balance(borrower(ctx), m) - b0 shouldBe whole(m, 100 - 200 + 68)
      w.as(executor(ctx)).settlementsOf(covered.asset).loneElement.proceeds shouldBe Seq(Token(id(m), whole(m, 132)))
      w.at(unsold.maturity.toInt + Unsold - 1)
      w.no(lender(ctx), s"claim ${unsold.asset}") should include("is on sale")
      w.at(unsold.maturity.toInt + Unsold)
      w.cli(lender(ctx), s"claim ${unsold.asset}")
      w.tokens(lender(ctx))(collateralToken) shouldBe 4050L
    }
  }

  property("a token with no decimals rounds the charge up: 1 SigRSV owed becomes 2, and the notes say so") {
    withCtx { ctx =>
      val m = Market.SigRsv
      val w = world(ctx, m)
      val line = s"create-order --market $m --principal 1 --repayment 1 --duration 100 --collateral-erg 5"
      w.notes(borrower(ctx), line).mkString should include("2 SigRSV (the repayment and a 10% charge, rounded up)")
      val live = protocol.asBond(w.cli(lender(ctx), s"fill-order ${w.cli(borrower(ctx), line).head.id}")(1)).get
      w.at(live.maturity.toInt)
      w.cli(other(ctx), s"liquidate ${live.box.id}")
      w.cli(other(ctx), s"buy-lot ${live.asset}")
      w.as(lender(ctx)).settlements().loneElement.proceeds shouldBe Seq(Token(id(m), 2L))
    }
  }

  // ═══ RESALE ═══════════════════════════════════════════════════════════════

  for (m <- ends; paid <- Seq(m, Market.Erg, Market.SigUsd)) property(s"$m: a bond is resold for $paid, and its buyer collects the loan") {
    withCtx { ctx =>
      val w = world(ctx, m)
      val (b, l, o) = (borrower(ctx), lender(ctx), other(ctx))
      val live = bond(m, w)
      val total = Units.parse("10", paid, "")
      val ask = w.cli(l, s"sell ${live.asset} --amount 1 --market $paid --price 10").head
      val shown = w.prints(o, "asks")
      shown should include(s"it repays 120 $m before height ${live.maturity}")
      shown should include(s"no oracle prices $m")
      // A share of face compares the price with the repayment, so it needs both in one currency.
      shown.contains("of face") shouldBe (paid == m)
      val l0 = w.balance(l, paid)
      w.cli(o, s"buy ${ask.id}")
      w.balance(l, paid) - l0 shouldBe total
      w.cli(b, s"repay ${live.box.id}")
      val o0 = w.balance(o, m)
      w.cli(o, s"claim ${live.asset}")
      w.balance(o, m) - o0 shouldBe whole(m, 120)
    }
  }

  for (m <- ends) property(s"$m: shares sell in part for the token, the rest is cancelled or returned, and all claim the repayment") {
    withCtx { ctx =>
      val w = world(ctx, m)
      val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
      val live = bond(m, w)
      val request = w.cli(l, s"fractionalize ${live.asset} --auction-opening 120 --auction-floor 90").head
      w.works should contain(s"mint-shares ${request.id}")
      w.cli(e, s"mint-shares ${request.id}")
      w.as(e).shareMetadataIssues(request.id) shouldBe empty
      val ask = w.cli(l, s"sell ${request.id} --amount 50000000 --market $m --price 55 --expires-in 100").head
      val l0 = w.balance(l, m)
      w.cli(o, s"buy ${ask.id} --amount 20000000")
      w.balance(l, m) - l0 shouldBe whole(m, 22)
      val rest = w.as(e).asks().loneElement
      rest.token.amount shouldBe 30000000L
      w.at(w.h + 100)
      w.runBatch().map(_._2) shouldBe Seq(true)
      w.tokens(l)(request.id) shouldBe 80000000L
      w.cli(b, s"repay ${live.box.id}")
      w.cli(e, s"pull ${w.as(e).shareVault(request.id).get.box.id}")
      val o0 = w.balance(o, m)
      w.cli(o, s"claim-shares ${request.id}")
      w.balance(o, m) - o0 shouldBe whole(m, 24)
    }
  }

  // ═══ AUCTION VAULTS ═══════════════════════════════════════════════════════

  /** A bond's shares, minted by a batcher to the lender. */
  private def shares(w: SeriesWorld, live: StdBond, vault: String): ErgoId = {
    val request = w.cli(lender(w.ctx), s"fractionalize ${live.asset} --vault $vault --auction-opening 120 --auction-floor 60 --auction-length 100 --auction-expiry 200").head
    w.works should contain(s"mint-shares ${request.id}")
    w.cli(executor(w.ctx), s"mint-shares ${request.id}")
    val v = w.as(executor(w.ctx)).shareVault(request.id).get
    w.as(executor(w.ctx)).shareVerified(v) shouldBe true
    v.currencyToken shouldBe live.market.token
    request.id
  }

  for (m <- ends; vault <- Seq("selective", "dutch")) property(
    s"$m $vault vault: collateral nobody bought at 110% sells for less in the vault, and holders claim the token") {
    withCtx { ctx =>
      val w = world(ctx, m)
      val (l, e, o) = (lender(ctx), executor(ctx), other(ctx))
      val live = bond(m, w)
      val id0 = shares(w, live, vault)
      def held: StdShareVault = w.as(e).shareVault(id0).get
      w.at(live.maturity.toInt)
      w.cli(e, s"liquidate ${live.box.id}")
      w.at(live.maturity.toInt + Unsold)
      w.cli(e, s"pull ${held.box.id}")
      // 50 raw units of a token are under the selective threshold of 100, so both vaults auction.
      held.state shouldBe Some(1.toByte)
      w.no(l, s"claim-shares $id0 --amount 1000") should include("claims wait for it")
      w.prints(l, "shares") should include(s"AUCTION OPEN: 100% of the lot is left and costs 144 $m now")
      w.at(w.now + 100)
      val o0 = w.balance(o, m)
      w.cli(o, s"buy-lot ${held.box.id}")
      o0 - w.balance(o, m) shouldBe whole(m, 72)
      w.tokens(o)(collateralToken) shouldBe 4050L
      val l0 = w.balance(l, m)
      w.cli(l, s"claim-shares $id0 --amount 25000000")
      w.balance(l, m) - l0 shouldBe whole(m, 18)
      w.cli(l, s"claim-shares $id0")
      w.balance(l, m) - l0 shouldBe whole(m, 72)
      w.as(e).shareVaults() shouldBe empty
    }
  }

  for (m <- ends) property(s"$m vault: a repaid loan, or one whose collateral sold at maturity, opens no auction") {
    withCtx { ctx =>
      for (defaulted <- Seq(false, true)) withClue(s"defaulted=$defaulted: ") {
        val w = world(ctx, m)
        val (l, e) = (lender(ctx), executor(ctx))
        val live = bond(m, w)
        val id0 = shares(w, live, "dutch")
        if (defaulted) {
          w.at(live.maturity.toInt + 1000)
          w.cli(other(ctx), s"liquidate ${live.box.id}")
          w.cli(other(ctx), s"buy-lot ${live.asset}")
        }
        else w.cli(borrower(ctx), s"repay ${live.box.id}")
        val v = w.as(e).shareVault(id0).get
        w.works should contain(s"pull ${v.box.id}")
        w.cli(e, s"pull ${v.box.id}")
        w.as(e).shareVault(id0).get.auctionOpen shouldBe false
        val l0 = w.balance(l, m)
        w.cli(l, s"claim-shares $id0")
        w.balance(l, m) - l0 shouldBe whole(m, if (defaulted) 132 else 120)
      }
    }
  }

  for (m <- ends) property(s"$m vault: a lot nobody buys is paid in kind after the expiry, and a mint still works once the bond settled") {
    withCtx { ctx =>
      val w = world(ctx, m)
      val (l, e) = (lender(ctx), executor(ctx))
      val live = bond(m, w)
      val request = w.cli(l, s"fractionalize ${live.asset} --dutch --auction-opening 120 --auction-floor 70 --auction-length 100 --auction-expiry 200").head
      w.at(live.maturity.toInt)
      w.cli(e, s"liquidate ${live.box.id}")
      w.cli(e, s"mint-shares ${request.id}")
      w.at(live.maturity.toInt + Unsold)
      w.cli(e, s"pull ${w.as(e).shareVault(request.id).get.box.id}")
      w.at(w.now + 200)
      val t0 = w.tokens(l)(collateralToken)
      w.cli(l, s"claim-shares ${request.id} --amount 50000000")
      w.tokens(l)(collateralToken) - t0 shouldBe 25L
    }
  }

  // ═══ WHAT THESE MARKETS DO NOT HAVE ═══════════════════════════════════════

  property("everything that needs an oracle is refused by name, and nothing is built") {
    withCtx { ctx =>
      for (m <- ends) withClue(s"$m: ") {
        val w = world(ctx, m)
        val (b, l) = (borrower(ctx), lender(ctx))
        Seq("--liquidation oracle --ratio 150", "--ratio 150", "--fill-ratio 150", "--no-fill-guard", "--oracle-age 30", "--allow-liquidatable")
          .foreach(x => w.no(b, order(m, w, extra = x)) should include(s"no oracle prices $m"))
        Seq("--yield 10", "--window 30:100", "--curve 5:100").foreach(x =>
          w.no(b, order(m, w, extra = x)) should include("fixed principal and repayment"))
        w.no(l, s"create-offer --market $m --capital 100 --yield 5 --collateral-floor 150") should include("has no price oracle")
        w.no(l, s"sell-lot --market $m --token $collateralToken:5 --opening 10 --floor 5") should include("has no price oracle")
        w.no(l, s"create-series --market $m --capital 100 --term 4000 --collateral-floor 130") should include("has none")
        val live = bond(m, w)
        for (paid <- Seq(m, Market.Erg); x <- Seq("--yield 5", "--price 5 --min-cover 150"))
          w.no(l, s"sell ${live.asset} --amount 1 --market $paid $x") should include("fixed price only")
        w.no(l, s"fractionalize ${live.asset} --vault plain") should include("selective or dutch")
        // The app holds the same lines for a caller that is not the CLI.
        val direct = loan(m, whole(m, 100), whole(m, 120), collateral = Nil) _
        refused(w.as(b).createOrder(direct(w).copy(rule = OracleChoice(15000L, 30L)))) should include(s"no oracle prices $m")
        refused(w.as(b).createOrder(direct(w).copy(price = Some(YieldOrderPrice(500L))))) should include("no yield")
        refused(protocol.market(m)) should include("has no price oracle")
      }
    }
  }

  property("a hand-made order or bond on the oracle rule or a guard is never priced as SigUSD: not filled, and liquidated from maturity only") {
    withCtx { ctx =>
      val m = Market.Rsn
      val w = world(ctx, m)
      val c = protocol.contracts
      def made(rule: Contract, extra: Seq[org.ergoplatform.appkit.ErgoValue[_]]): InputUTXO = w.seedFrom(borrower(ctx),
        UTXO(protocol.loan(m).order, erg("5") + erg("0.005"), Seq(Token(collateralToken, 50L)), Seq(
          longsValue(120000L, 0L, MinBox, w.h + 1000L, w.h + 500L, erg("0.005"), 0L, 15000L, 60L, 15000L),
          tokensValue(Seq(Token(id(m), 100000L))), bytesValue(hashOf(scriptOf(borrower(ctx)).ergoTree)),
          bytesValue(rule.hashedValueBytes)) ++ extra))
      w.no(lender(ctx), s"fill-order ${made(c.oracleRule, Nil).id}") should include("names the oracle rule")
      Market.withOracle.foreach(g => w.no(lender(ctx),
        s"fill-order ${made(c.auctionRule, Seq(bytesValue(protocol.market(g).fillGuard.hashedValueBytes))).id}") should include("fill guard"))

      // 5 ERG against 120 RSN: far under 150% if RSN were read as SigUSD.
      val box = w.bond(m, ErgoId.create("e7" * 32), erg("5"), Seq(Token(collateralToken, 50L)), 1200000L, c.oracleRule,
        start = w.h - 100L, maturity = w.h + 100L, moved = w.h - 100, payload = Seq(15000L, 60L, 0L, 40000L), principal = 100000L)
      val live = protocol.asBond(box).get
      protocol.cover(live, price) shouldBe None
      protocol.ratioBps(live, price) shouldBe None
      protocol.ownRatio(live) shouldBe None
      protocol.belowOwnRatio(live, price) shouldBe false
      protocol.reserveOverLimit(live, price) shouldBe false
      StandardProtocol.crossingPrice(m, erg("5"), Nil, 1200000L, 15000L) shouldBe None
      w.no(executor(ctx), s"liquidate ${box.id}") should include(s"no oracle prices $m")
      w.works.exists(_.contains(box.id.toString)) shouldBe false
      val shown = w.prints(executor(ctx), "bonds")
      shown should include("on sale from maturity only")
      shown should not include "ratio now"

      // The contract agrees: with a fresh oracle as data input, the same transaction is refused before maturity and signed after it.
      val oracle = w.as(executor(ctx)).oracle().get.box
      def taken(at: Int): Try[SignedTransaction] = {
        // On sale from the oracle rule's own index of the start price, 400%.
        val vault = UTXO(c.vault, erg("5"), box.tokens, Seq(bytesValue(box.id.getBytes), ErgoValue.of(1.toByte), bytesValue(c.saleRule.hashedValueBytes),
          longsValue(1200000L, 40000L, at.toLong, SalePricing.Whole, 0L), bytesValue(live.borrowerHash ++ id(m).getBytes)), Some(at))
        val in = box.withCtxVar(0.toByte, bytesValue(c.oracleRule.valueBytes)).withCtxVar(1.toByte, intValue(0))
        val tx = TxBuilder(ctx).setInputs(in).setDataInputs(oracle).setOutputs(vault)
          .setPreHeader(ctx.createPreHeader().height(at).build()).buildTx(Parameters.MinFee, executor(ctx).getAddress, Nil)
        Try(executor(ctx).sign(tx))
      }
      taken(w.h + 1).isFailure shouldBe true
      taken(live.maturity.toInt - 1).isFailure shouldBe true
      taken(live.maturity.toInt).isSuccess shouldBe true

      w.at(live.maturity.toInt)
      protocol.liquidationOf(live, live.maturity, None) shouldBe Right(StartSale(40000L))
      w.cli(other(ctx), s"liquidate ${box.id}")
      w.cli(other(ctx), s"buy-lot ${live.asset}")
    }
  }

  property("listings, a batch and a lend offer work beside open token orders, bonds and asks") {
    withCtx { ctx =>
      val w = world(ctx, Market.Lit)
      val l = lender(ctx)
      val live = bond(Market.Lit, w)
      w.cli(borrower(ctx), order(Market.Lit, w))
      w.cli(l, s"sell ${live.asset} --amount 1 --market LIT --price 10")
      w.cli(other(ctx), "create-offer --capital 20 --yield 0.01 --collateral-floor 130 --oracle-age 60 --max-blocks 5000")
      // The offer lends ERG, and no lend offer buys a LIT loan.
      w.works shouldBe empty
      Seq("orders", "bonds", "asks", "offers", "info").foreach(c => w.prints(l, c) should not be empty)
      w.prints(l, "info") should include("Bond (LIT)")
    }
  }
}
