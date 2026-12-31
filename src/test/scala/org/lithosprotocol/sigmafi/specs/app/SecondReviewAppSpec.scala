package org.lithosprotocol.sigmafi
package specs.app

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard._
import org.scalatest.propspec.AnyPropSpec
import sigma.ast.{BoolToSigmaProp, ByteArrayConstant, EQ, ErgoTree}

/** Regressions from the second review (2026-12-25): boxes strangers post that the client must read as the contracts do. */
class SecondReviewAppSpec extends AnyPropSpec with SeriesAppSupport {

  private val offerLine = "create-offer --capital 20 --yield 0.01 --collateral-floor 130 --oracle-age 60 --max-blocks 5000"
  private def orderLine(w: SeriesWorld) = "create-order --principal 5 --repayment 6 --collateral-erg 9 " +
    s"--maturity ${w.h + 1000} --exact-maturity --liquidation oracle --ratio 140 --oracle-age 60"

  /** `box` with one register replaced, posted by its owner `by`. */
  private def forged(w: SeriesWorld, by: ErgoProver, box: InputUTXO, register: Int, value: ErgoValue[_]): InputUTXO =
    w.seedFrom(by, box.toUTXO.withRegNum(register, value))

  // ═══ THE BATCH SCAN ═══════════════════════════════════════════════════════

  property("batch: one malformed offer or order cannot stop the scan for everyone else") {
    withCtx { ctx =>
      Seq[(String, SeriesWorld => Any)](
        "an offer whose share terms are too short" -> (w => forged(w, other(ctx), w.cli(other(ctx), offerLine).head, 7, longsValue(1L))),
        "an on-close order whose duration overflows" -> { w =>
          val order = w.cli(borrower(ctx), "create-order --principal 5 --repayment 6 --collateral-erg 9 --duration 1000").head
          val terms = longsReg(order, 4).get
          forged(w, borrower(ctx), order, 4, longsValue(terms.updated(3, Long.MaxValue): _*))
        }).foreach { case (what, post) =>
        withClue(s"$what: ") {
          val w = funded(ctx)
          val (offer, order) = (w.cli(lender(ctx), offerLine).head, w.cli(borrower(ctx), orderLine(w)).head)
          w.works shouldBe Seq(s"match-offer ${offer.id} --order ${order.id}")
          post(w)
          w.works.count(_ == s"match-offer ${offer.id} --order ${order.id}") should be <= 1
          w.works.exists(_.endsWith(s"--order ${order.id}")) shouldBe true
        }
      }
    }
  }

  property("batch: an offer this client cannot serve (an unknown policy or share mint, a continuation too large) never takes a source from one it can serve") {
    withCtx { ctx =>
      val unknown = bytesValue(Array.fill(32)(5.toByte))
      Seq[(String, (SeriesWorld, InputUTXO) => InputUTXO)](
        "policy" -> ((w, box) => forged(w, other(ctx), box, 6, bytesValue(Array.fill(64)(5.toByte)))),
        "continuation too large" -> { (w, box) =>
          val short = box.toUTXO.withRegNum(7, longsValue(1000L, 2000000L, 2000000L))
            .withRegNum(9, bytesValue(protocol.contracts.fractionalMint.hashedPropBytes))
          def of(n: Int) = short.withRegNum(8, textsValue("a", "x" * n, "0"))
          // The box fits in 4,096 bytes, and the 32 bytes a fill adds to its R6 do not.
          val n = (1000 to 2000).takeWhile(i => of(i).toDummyInput(ctx).bytes.length <= 4090).last
          w.seedFrom(other(ctx), of(n))
        },
        "mint" -> { (w, box) =>
          w.seedFrom(other(ctx), box.toUTXO.withRegNum(7, longsValue(1000L, 2000000L, 2000000L)).withRegNum(8, textsValue("a", "b", "0"))
            .withRegNum(9, unknown))
        }).foreach { case (what, change) =>
        withClue(s"$what: ") {
          val w = funded(ctx)
          val order = w.cli(borrower(ctx), orderLine(w)).head
          // Offers are taken by fee, highest first, so the one nobody can serve comes first.
          val rich = w.cli(other(ctx), s"$offerLine --batcher-fee 0.02").head
          val bad = change(w, rich)
          w.cli(other(ctx), s"cancel-offer ${rich.id}")
          val good = w.cli(lender(ctx), offerLine).head
          w.works shouldBe Seq(s"match-offer ${good.id} --order ${order.id}")
          w.no(executor(ctx), s"match-offer ${bad.id} --order ${order.id}") should include(if (what.startsWith("cont")) "4096-byte box limit" else "does not know")
          w.runBatch().map(_._2) shouldBe Seq(true)
        }
      }
    }
  }

  // ═══ LOANS NOBODY COULD SETTLE ════════════════════════════════════════════

  property("an order whose collateral repeats a token is not filled by hand, by an offer or by a batch, nor its bond's claim bought") {
    withCtx { ctx =>
      val w = funded(ctx)
      val twice = Seq(Token(SigUsd, 60L), Token(SigUsd, 60L))
      val order = w.cli(borrower(ctx), orderLine(w)).head
      w.chain.unspent.remove(order.id.toString)
      val bad = w.seedFrom(borrower(ctx), order.toUTXO.setTokens(twice: _*))
      val offer = w.cli(other(ctx), offerLine).head
      w.no(lender(ctx), s"fill-order ${bad.id}") should include("lists a token twice")
      w.no(executor(ctx), s"match-offer ${offer.id} --order ${bad.id}") should include("lists a token twice")
      w.works shouldBe empty

      val live = protocol.asBond(w.cli(lender(ctx), s"fill-order ${w.cli(borrower(ctx), orderLine(w)).head.id}")(1)).get
      w.chain.unspent.remove(live.box.id.toString)
      val odd = protocol.asBond(w.seedFrom(borrower(ctx), live.box.toUTXO.setTokens(live.box.tokens.head +: twice: _*))).get
      val ask = w.cli(lender(ctx), s"sell ${live.asset} --amount 1 --price 1").head
      w.no(other(ctx), s"buy ${ask.id}") should include("lists a token twice")
      w.no(executor(ctx), s"match-offer ${offer.id} --ask ${ask.id}") should include("lists a token twice")
      val pool = w.pool(open(w, Scene(Market.Erg)))
      w.as(executor(ctx)).purchaseRefusal(pool, odd.copy(maturity = pool.terms.maturity), erg("5"), 0L, primary = false,
        w.as(executor(ctx)).oracle()).get should include("lists a token twice")
      w.no(borrower(ctx), orderLine(w) + s" --collateral-token $SigUsd:5 --collateral-token $SigUsd:5") should include("list each collateral token once")
    }
  }

  property("an order with over 30 collateral tokens is refused on fill-order and skipped by batch, and negative oracle epochs are ignored (SF-05, SF-06)") {
    withCtx { ctx =>
      val w = funded(ctx)
      val order = w.cli(borrower(ctx), orderLine(w)).head
      w.chain.unspent.remove(order.id.toString)
      val many = (1 to 31).map(i => Token(ErgoId.create(f"$i%02x" * 32), 10L))
      val bad = w.seedFrom(borrower(ctx), order.toUTXO.setTokens(many: _*))
      w.no(lender(ctx), s"fill-order ${bad.id}") should include("over the 30")
      w.works shouldBe empty

      // Negative oracle epoch is rejected by protocol.asOracle; epoch 0 is accepted.
      val liveOracle = w.as(lender(ctx)).oracle().get
      val negEpoch = liveOracle.box.toUTXO.withRegNum(5, ErgoValue.of(-1))
      val zeroEpoch = liveOracle.box.toUTXO.withRegNum(5, ErgoValue.of(0))
      protocol.asOracle(Seq(negEpoch.toDummyInput(ctx))) shouldBe None
      protocol.asOracle(Seq(zeroEpoch.toDummyInput(ctx))).map(_.epoch) shouldBe Some(0)
    }
  }

  property("an order whose borrower's script is longer than the bond's is not filled, and neither an offer nor a series waits on it") {
    withCtx { ctx =>
      val limit = protocol.longestBorrower(Market.Erg)
      (limit, protocol.longestBorrower(Market.Lit)) shouldBe ((1545, 1577))
      def script(size: Int): Contract = {
        def of(pad: Int) = Contract(ErgoTree.fromProposition(ErgoTree.defaultHeaderWithVersion(0),
          BoolToSigmaProp(EQ(ByteArrayConstant(Array.fill(pad)(7.toByte)), ByteArrayConstant(Array[Byte](1))))))
        of(size - (of(1000).propBytes.length - 1000))
      }
      val w = funded(ctx)
      val s = Scene(Market.Erg)
      val id = open(w, s)
      val order = w.cli(borrower(ctx), s.order(5, "5.15", 9, w.pool(id).terms.maturity)).head
      w.works shouldBe Seq(s"lend-series $id --order ${order.id}")
      val offer = w.cli(other(ctx), offerLine).head
      w.chain.unspent.remove(order.id.toString)
      def posted(size: Int): InputUTXO = w.seedDisclosing(borrower(ctx), order.toUTXO.withRegNum(6, bytesValue(hashOf(script(size).ergoTree))), script(size))
      val long = posted(limit + 1)
      Seq(s"fill-order ${long.id}" -> lender(ctx), s"match-offer ${offer.id} --order ${long.id}" -> executor(ctx),
        s"lend-series $id --order ${long.id}" -> executor(ctx)).foreach { case (line, who) =>
        w.no(who, line) should include(s"${limit + 1} bytes, over the $limit")
      }
      w.works shouldBe empty
      w.cli(lender(ctx), s"fill-order ${posted(limit).id}")
    }
  }

  // ═══ AN ORACLE RULE THAT NEVER FIRES ══════════════════════════════════════

  property("a ratio or oracle age the rule rejects protects nobody: no fill, no early liquidation, and the listing says so") {
    withCtx { ctx =>
      Seq(Seq(14000L, 0L), Seq(14000L, 100001L), Seq(0L, 60L), Seq(-1L, 60L)).foreach { extra =>
        withClue(s"$extra: ") {
          val w = funded(ctx)
          val order = w.cli(borrower(ctx), orderLine(w) + " --no-fill-guard").head
          val terms = longsReg(order, 4).get.toSeq
          val bad = forged(w, borrower(ctx), order, 4, longsValue(terms.take(7) ++ extra: _*))
          w.no(lender(ctx), s"fill-order ${bad.id}") should include("could never liquidate before maturity")
          w.prints(lender(ctx), "orders") should include("on sale from maturity only")

          // Far below its ratio, with a fresh oracle: the contract refuses, so the client must not offer it as work.
          val box = w.bond(Market.Erg, ErgoId.create("e7" * 32), erg("1"), Nil, erg("6"), protocol.contracts.oracleRule,
            start = w.h - 100L, maturity = w.h + 1000L, moved = w.h - 100, payload = extra)
          w.no(executor(ctx), s"liquidate ${box.id}") should include("can be liquidated from maturity")
          w.works.exists(_.contains(box.id.toString)) shouldBe false
          w.prints(executor(ctx), "bonds --liquidatable") should not include box.id.toString
        }
      }
    }
  }

  // ═══ WARNINGS THAT zcs1 REQUIRES ══════════════════════════════════════════

  property("buying a claim on a loan without an oracle, whole or in shares, gives the lender's warnings") {
    withCtx { ctx =>
      val m = Market.Rsn
      val w = funded(ctx)
      Seq(borrower(ctx), lender(ctx), other(ctx)).foreach(p => w.fund(p, erg("5"), Token(m.token.get, 1000000L)))
      val posted = w.cli(borrower(ctx), s"create-order --market $m --principal 100 --repayment 120 --duration 1000 --collateral-erg 5").head
      val live = protocol.asBond(w.cli(lender(ctx), s"fill-order ${posted.id}")(1)).get
      def warned(ask: InputUTXO): Unit = {
        val said = w.notes(other(ctx), s"buy ${ask.id}").mkString("\n")
        said should include("never triggers a liquidation")
        said should include("if nobody buys the collateral after a default, you get it instead of RSN")
        said should include("if unpaid: 132 RSN")
      }
      // Paid in ERG, so the ask's own market has an oracle and the loan's does not.
      val whole = w.cli(lender(ctx), s"sell ${live.asset} --amount 1 --price 1").head
      warned(whole)
      w.cli(lender(ctx), s"cancel-ask ${whole.id}")
      val request = w.cli(lender(ctx), s"fractionalize ${live.asset} --auction-opening 120 --auction-floor 90").head
      w.cli(executor(ctx), s"mint-shares ${request.id}")
      warned(w.cli(lender(ctx), s"sell ${request.id} --amount 1000000 --market $m --price 1").head)
      // An ERG loan has an oracle, and gives none of this.
      val order = w.cli(borrower(ctx), orderLine(w)).head
      val erg0 = protocol.asBond(w.cli(lender(ctx), s"fill-order ${order.id}")(1)).get
      val ask = w.cli(lender(ctx), s"sell ${erg0.asset} --amount 1 --price 5").head
      w.notes(other(ctx), s"buy ${ask.id}").mkString should not include "never triggers"
    }
  }

  property("splitting a bond of a market without an oracle into Selective or Dutch shares gives one warning, and nothing else does") {
    withCtx { ctx =>
      val warning = "WARNING: Auctions on token loans may not clear effectively"
      val prices = "--auction-opening 120 --auction-floor 90"
      Seq(Market.Rsn, Market.Lit, Market.Erg, Market.SigUsd).foreach { m =>
        val w = funded(ctx)
        m.token.foreach(id => Seq(borrower(ctx), lender(ctx)).foreach(p => w.fund(p, erg("5"), Token(id, 1000000000000L))))
        val order = w.cli(borrower(ctx), s"create-order --market $m --principal 1 --repayment 1.2 --duration 1000 --collateral-erg 5").head
        val live = protocol.asBond(w.cli(lender(ctx), s"fill-order ${order.id}")(1)).get
        live.market shouldBe m
        def given(notes: Seq[String]): Seq[String] = notes.filter(_.contains("Auctions on token loans"))
        val expected = if (m.hasOracle) Seq.empty else Seq(warning)
        Seq("", "--vault selective", "--vault dutch", "--dutch").foreach { vault =>
          withClue(s"$m '$vault': ")(given(w.notes(lender(ctx), s"fractionalize ${live.asset} $vault $prices")) shouldBe expected)
        }
        // The CLI writes no plain vault, so this asks the app for one.
        val plain = w.as(lender(ctx)).fractionalize(live.asset.toString, ShareTerms(pullFee = 5000000L, mintFee = 5000000L))
        withClue(s"$m plain: ")(given(plain.notes) shouldBe empty)
        // It refuses nothing: both requests are signed, and stay in the bond's market.
        val kind = if (m == Market.Rsn || m == Market.Erg) "dutch" else "selective"
        val request = w.cli(lender(ctx), s"fractionalize ${live.asset} --vault $kind $prices").head
        protocol.asShareRequest(request).get.dutch shouldBe Some(m)
      }
      // The only other command that commits to a share mint has no token market.
      val w = funded(ctx)
      w.no(lender(ctx), s"create-offer --market ${Market.Rsn} --capital 20 --yield 0.01 --collateral-floor 130 --oracle-age 60 " +
        s"--max-blocks 5000 --deliver-shares $prices") should include("has no price oracle")
    }
  }

  property("a claim on a bond whose liquidation rule this client does not know is flagged and not bought, whole or in shares") {
    withCtx { ctx =>
      val w = funded(ctx)
      val order = w.cli(borrower(ctx), orderLine(w)).head
      val live = protocol.asBond(w.cli(lender(ctx), s"fill-order ${order.id}")(1)).get
      // The order takes any rule's hash, so a genuine bond may name one that hands the collateral to anybody.
      w.chain.unspent.remove(live.box.id.toString)
      val odd = forged(w, borrower(ctx), live.box, 8, bytesValue(Array.fill(32)(5.toByte)))
      w.as(other(ctx)).originVerified(protocol.asBond(odd).get) shouldBe true
      val whole = w.cli(lender(ctx), s"sell ${live.asset} --amount 1 --price 1").head
      w.prints(other(ctx), "asks") should include("liquidation: UNKNOWN")
      w.no(other(ctx), s"buy ${whole.id}") should include("liquidation expression this client does not know")
      w.cli(lender(ctx), s"cancel-ask ${whole.id}")
      val request = w.cli(lender(ctx), s"fractionalize ${live.asset} --auction-opening 120 --auction-floor 90").head
      w.cli(executor(ctx), s"mint-shares ${request.id}")
      val part = w.cli(lender(ctx), s"sell ${request.id} --amount 1000000 --price 1").head
      w.no(other(ctx), s"buy ${part.id}") should include("liquidation expression this client does not know")
    }
  }

  // ═══ SERIES, SHARES ═══════════════════════════════════════════════════════

  property("series: a deposit is refused while some of the series' loans cannot be found at all") {
    withCtx { ctx =>
      val w = funded(ctx)
      val s = Scene(Market.Erg)
      val id = open(w, s)
      val order = w.cli(borrower(ctx), s.order(5, "5.15", 9, w.pool(id).terms.maturity)).head
      w.cli(executor(ctx), s"lend-series $id --order ${order.id}")
      w.notes(other(ctx), s"deposit-series $id --amount 3") should not be empty
      // The index has the pool but not yet the slot.
      w.chain.unspent.remove(w.loans(id).head.slot.box.id.toString)
      w.pool(id).count shouldBe 1L
      Seq("", " --queue").foreach(q => w.no(other(ctx), s"deposit-series $id --amount 3$q") should include("cannot be read"))
      w.notes(other(ctx), s"deposit-series $id --amount 3 --allow-unswept").mkString should include("still count in full")
    }
  }

  property("shares: a hand-made vault with an auction of no length does not break the listing") {
    withCtx { ctx =>
      val w = funded(ctx)
      val share = ErgoId.create("d7" * 32)
      w.seed(UTXO(protocol.contracts.dutchVault, MinBox, Seq(Token(share, 1001L), Token(collateralToken, 5L)), Seq(
        bytesValue(Array.fill(32)(3.toByte)), longsValue(1000L, 1000L, 2000000L), ErgoValue.of(1.toByte),
        longsValue(erg("1"), 12000L, 9000L, 0L, 0L, 100L, w.h.toLong), bytesValue(Array.emptyByteArray))))
      w.prints(executor(ctx), "shares") should include(share.toString)
    }
  }
}
