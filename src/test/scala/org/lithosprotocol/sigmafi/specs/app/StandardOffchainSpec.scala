package org.lithosprotocol.sigmafi
package specs.app

import io.circe.Json
import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.app._
import org.lithosprotocol.sigmafi.standard._
import org.ergoplatform.appkit.{ErgoProver, Parameters}
import org.ergoplatform.appkit.impl.InputBoxImpl
import org.ergoplatform.sdk.ErgoId
import org.scalatest.LoneElement
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, Token, UTXO}

import scala.collection.mutable

/** The zcs1 off-chain rules (docs/ZC_STANDARD_OFFCHAIN.md) as the CLI's app follows them, end to end. */
class StandardOffchainSpec extends AnyPropSpec with StandardSpecSupport with LoneElement {

  private val fee = erg("0.005")
  private def tree(p: ErgoProver): Contract = Contract.fromAddress(p.getAddress)

  private def offerSpec(w: World, capital: Long = erg("20")): OfferSpec =
    OfferSpec(Market.Erg, capital, 0L, yieldBps = 1000L, minBlocks = 1L, maxBlocks = 262800L, batcherFee = fee,
      feeReserve = reserve, floorBps = 13000L, maxAge = 30L, expiry = w.h + 500L, minPrice = 1L,
      auctionFloorBps = 0L, auctionExpiry = 0L, delivery = None)

  private def oracleLoan(w: World, tokens: Long, repayment: Long = erg("6")): StdLoan =
    loan(repayment = repayment, collateral = Seq(Token(collateralToken, tokens)), rule = OracleChoice(15000L, 60L))(w)

  /** A lend offer owned by `owner` that expires at `expiry` (default: the current height, so it is expired). */
  private def expiredOffer(w: World, owner: ErgoProver, value: Long = erg("2"), expiry: Option[Long] = None): UTXO =
    UTXO(protocol.market(Market.Erg).offer, value, Seq.empty,
      Seq(bytesValue(hashOf(tree(owner).ergoTree)),
        longsValue(0L, 1L, 262800L, fee, reserve, 13000L, expiry.getOrElse(w.h.toLong), 1L, 30L, 0L, 0L),
        bytesValue(StandardProtocol.offerRules(protocol.market(Market.Erg).policy, None)), longsValue(), textsValue(), bytesValue(Array.empty[Byte])))

  private def text(box: org.lithosprotocol.sigmafi.mutations.InputUTXO, r: Int): Option[String] = bytesReg(box, r).map(StandardMetadata.text)

  // ═══ SCRIPT DISCLOSURE ════════════════════════════════════════════════════

  property("disclosure: a fill into a share request puts the owner's tree in var 64 of INPUTS(0); a wallet's own boxes need none") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (b, e, o) = (borrower(ctx), executor(ctx), other(ctx))
      w.fund(b, erg("40"), Token(collateralToken, 100L))
      w.fund(e, erg("1"))
      w.fund(o, erg("30"))
      w.oracle(500000000L, w.h)

      // The borrower posts from its own address: the order's creating transaction spends from it, so no var 64.
      val posted = w.run(b, w.app(b).createOrder(oracleLoan(w, 50L)))
      w.disclosed(posted.getId, e) shouldBe empty
      w.run(o, w.app(o).createOffer(offerSpec(w).copy(delivery = Some(OfferDelivery(ShareTerms(pullFee = fee, mintFee = fee))))))

      // The fill names the owner in the request's R7 and the continuation's R4, and pays it nothing.
      val order = w.app(e).orders().loneElement
      val prepared = w.app(e).matchOrder(w.app(e).offers().loneElement.box.id.toString, order.box.id.toString)
      prepared.notes.exists(_.contains("discloses 1 script")) shouldBe true
      val filled = w.run(e, prepared)
      w.disclosed(filled.getId, e) shouldBe Seq(tree(o).ergoTree.bytes.toSeq)

      // A batcher that has never seen the owner finds it there, in one lookup, and mints to it.
      val req = w.app(e).shareRequests().loneElement
      w.run(e, w.app(e).mintShares(req.box.id.toString))
      w.tokens(o).get(req.shareId) shouldBe Some(StandardMetadata.ShareCount)

      // The continuation was made by the fill too, so its next fill finds the owner the same way.
      w.run(b, w.app(b).createOrder(oracleLoan(w, 40L)))
      val second = w.app(e).orders().loneElement
      val again = w.run(e, w.app(e).matchOrder(w.app(e).offers().loneElement.box.id.toString, second.box.id.toString))
      w.disclosed(again.getId, e) shouldBe Seq(tree(o).ergoTree.bytes.toSeq)
    }
  }

  property("disclosure: a box whose creating transaction hides the script it names is passed over and refused; disclosed, it is served") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (l, e, o) = (lender(ctx), executor(ctx), other(ctx))
      w.fund(e, erg("1"))
      // Owned by `o` but funded by `l`: nothing in the creating transaction is o's script.
      val hidden = w.seedFrom(l, expiredOffer(w, o))
      val scan = w.app(e).batchScan()
      scan.work.map(_.command) should not contain s"refund-offer ${hidden.id}"
      scan.skipped.loneElement should (include(hidden.id.toString) and include("does not disclose its owner's script"))
      refused(w.app(e).refundOffer(hidden.id.toString)) should include("does not disclose")
      // The owner's own wallet knows its script, so the owner can still act on it.
      w.app(o).refundOffer(hidden.id.toString).tx.getOutputs.get(0).getErgoTree shouldBe tree(o).ergoTree

      // The same offer, disclosing the owner in var 64.
      val open = w.seedDisclosing(l, expiredOffer(w, o, erg("3")), tree(o))
      w.app(e).batchScan().work.map(_.command) should contain(s"refund-offer ${open.id}")
      val o0 = w.nano(o)
      w.run(e, w.app(e).refundOffer(open.id.toString))
      w.nano(o) shouldBe o0 + erg("3") - fee

      // Dust continuation offer whose value < MinBox + batcherFee refunds full value (zero fee) via refundOffer and pack.
      val dust = w.seedDisclosing(l, expiredOffer(w, o, 3000000L), tree(o))
      w.app(e).batchScan().work.map(_.command) should not contain s"refund-offer ${dust.id}"
      val o1 = w.nano(o)
      w.run(e, w.app(e).refundOffer(dust.id.toString))
      w.nano(o) shouldBe o1 + 3000000L
      val dust2 = w.seedDisclosing(l, expiredOffer(w, o, 3000000L), tree(o))
      val o2 = w.nano(o)
      w.run(e, w.app(e).pack(Seq(dust2.id.toString)))
      w.nano(o) shouldBe o2 + 3000000L

      // Low-value / post-rent expired lot whose value < MinBox + refundFee refunds full value (zero fee) via refundLot and pack.
      def lowLot(tokens: Seq[Token]): UTXO =
        UTXO(protocol.market(Market.Erg).lotAuction, 2500000L, tokens,
          Seq(bytesValue(hashOf(tree(o).ergoTree)), longsValue(erg("5"), erg("2"), w.h - 20L, w.h - 10L, w.h.toLong, fee)))
      w.fund(l, erg("1"), Token(collateralToken, 20L))
      val lot1 = w.seedDisclosing(l, lowLot(Seq(Token(collateralToken, 10L))), tree(o))
      w.app(e).batchScan().work.map(_.command) should not contain s"refund-lot ${lot1.id}"
      val o3 = w.nano(o)
      w.run(e, w.app(e).refundLot(lot1.id.toString))
      w.nano(o) shouldBe o3 + 2500000L
      w.tokens(o).get(collateralToken) shouldBe Some(10L)
      val lot2 = w.seedDisclosing(l, lowLot(Seq(Token(collateralToken, 10L))), tree(o))
      val o4 = w.nano(o)
      w.run(e, w.app(e).pack(Seq(lot2.id.toString)))
      w.nano(o) shouldBe o4 + 2500000L
      w.tokens(o).get(collateralToken) shouldBe Some(20L)
    }
  }

  // ═══ TOKEN METADATA ═══════════════════════════════════════════════════════

  property("metadata: a fill's bond unit carries the zcs1 name, description and decimals, and the check passes") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (b, l) = (borrower(ctx), lender(ctx))
      w.fund(b, erg("20"), Token(collateralToken, 100L))
      w.fund(l, erg("20"))
      val bond = w.liveBond(loan()(w), l)
      val maturity = w.h + 1000L
      val unit = w.app(l).walletBoxes.find(_.tokens.exists(_.id == bond.asset)).get
      text(unit, 4) shouldBe Some("ZC Bond Unit")
      text(unit, 5) shouldBe Some(s"""{"zcs":1,"type":"bond unit","market":"ERG","principal":5,"repayment":6,""" +
        s""""start":${w.h},"maturity":$maturity,"rule":"maturity","note":"Verify on chain."}""")
      text(unit, 6) shouldBe Some("0")
      w.app(l).bondMetadataIssues(bond.asset) shouldBe empty
    }
  }

  property("metadata: the template writes compact JSON with SigUSD amounts, oracle ratios and Dutch auctions exactly") {
    val asset = ErgoId.create("3fa2c1" + "00" * 29)
    val facts = StandardMetadata.BondFacts(Market.SigUsd, asset, 10000L, 10550L, 1712000L, 1749600L,
      StandardMetadata.ruleText(Some(OracleRatio(protocol.contracts.oracleRule)),
        Seq(15000L, 60L), Array.fill(32)(0.toByte)))
    val terms = """"principal":100,"repayment":105.5,"start":1712000,"maturity":1749600,"rule":"oracle","ratio":150"""
    val note = """"note":"Verify on chain.""""
    val unit = StandardMetadata.bond(facts)
    unit shouldBe Seq("ZC Bond Unit", s"""{"zcs":1,"type":"bond unit","market":"SigUSD",$terms,$note}""", "0")
    val shares = StandardMetadata.shares(Market.SigUsd, None, Some(facts))
    shares shouldBe Seq("ZC Bond Shares",
      s"""{"zcs":1,"type":"shares","shares":100,"bond":"3fa2c1","market":"SigUSD",$terms,$note}""", "6")
    // Dutch auction shares take the same name; the description's type and auction tell them apart.
    val auction = Some(AuctionTerms(12000L, 9050L, 720L, 720L, StandardProtocol.DutchThreshold))
    val sale = """"auction":{"from":120,"to":90.5,"blocks":720,"expiry":720}"""
    val dutch = StandardMetadata.shares(Market.SigUsd, auction, Some(facts))
    dutch shouldBe Seq("ZC Bond Shares",
      s"""{"zcs":1,"type":"auction shares","shares":100,"bond":"3fa2c1","market":"SigUSD",$terms,$sale,$note}""", "6")
    // Selective shares carry the threshold under which their auction runs.
    val selective = StandardMetadata.shares(Market.SigUsd, Some(AuctionTerms(12000L, 9050L, 720L, 2160L, 100L)), Some(facts))
    selective(1) shouldBe s"""{"zcs":1,"type":"selective shares","shares":100,"bond":"3fa2c1","market":"SigUSD",$terms,""" +
      s""""auction":{"from":120,"to":90.5,"blocks":720,"expiry":2160,"threshold":100},$note}"""
    io.circe.parser.parse(selective(1)).isRight shouldBe true
    // Without the bond, as an offer writes them: the market and where they came from.
    val viaOffer = StandardMetadata.shares(Market.Erg, None, None)
    viaOffer shouldBe Seq("ZC Bond Shares", s"""{"zcs":1,"type":"shares","shares":100,"market":"ERG","via":"lend offer",$note}""", "6")
    val dutchViaOffer = StandardMetadata.shares(Market.SigUsd, auction, None)
    dutchViaOffer shouldBe Seq("ZC Bond Shares",
      s"""{"zcs":1,"type":"auction shares","shares":100,"market":"SigUSD","via":"lend offer",$sale,$note}""", "6")
    StandardMetadata.json(StandardMetadata.ruleText(None, Seq.empty, Array.fill(32)(0xab.toByte))) shouldBe
      """{"rule":"other","ruleHash":"abababab"}"""
    // Every description is valid JSON a wallet can parse.
    Seq(unit, shares, dutch, viaOffer, dutchViaOffer).foreach(m => io.circe.parser.parse(m(1)).isRight shouldBe true)
    io.circe.parser.parse(dutch(1)).toOption.flatMap(_.hcursor.downField("auction").get[BigDecimal]("to").toOption) shouldBe
      Some(BigDecimal("90.5"))
  }

  property("metadata: tokens made under the old names still check as zcs1, and a new name on other terms does not") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (b, l) = (borrower(ctx), lender(ctx))
      w.fund(b, erg("20"), Token(collateralToken, 100L))
      w.fund(l, erg("20"))
      val bond = w.liveBond(loan()(w), l)
      val app = w.app(l)
      val facts = app.bondFacts(bond.asset).get
      val id = bond.asset.toString.take(6)
      val now = StandardMetadata.bond(facts)
      // The fill as another client could have made it, its unit named `text`.
      val (order, txId) = w.chain.spent(bond.asset.toString)
      val made = w.chain.txs(txId)
      def unit(text: Seq[String]): Seq[String] = {
        val box = UTXO(tree(l), MinBox, Seq(Token(bond.asset, 1L)), text.map(utf8Value))
          .toInput(ctx, ErgoId.create(txId), 0.toShort).input.asInstanceOf[InputBoxImpl].getErgoBox
        w.chain.txs(txId) = FakeTx(made.inputs, box +: made.outputs.tail)
        w.app(l).bondMetadataIssues(bond.asset)
      }
      unit(now) shouldBe empty
      unit(s"ZCS-Bond-Unit-$id" +: now.tail) shouldBe empty
      unit("ZCS-Bond-Unit-000000" +: now.tail).loneElement should include("its name is")
      unit("ZC Bond Units" +: now.tail).loneElement should include("its name is")
      unit(now.updated(1, now(1).replace("\"repayment\":6", "\"repayment\":60"))).loneElement should include("its description is")

      def shares(text: Seq[String]): Seq[String] = {
        val box = UTXO(protocol.contracts.fractionalMint, erg("0.02"), Seq(Token(bond.asset, 1L)),
          text.map(utf8Value) ++ Seq(bytesValue(hashOf(tree(l).ergoTree)), longsValue(StandardMetadata.ShareCount, fee, fee), textsValue(text: _*)))
        app.requestMetadataIssues(protocol.asShareRequest(w.seed(box)).get)
      }
      val named = StandardMetadata.shares(Market.Erg, None, Some(facts))
      val generic = StandardMetadata.shares(Market.Erg, None, None)
      Seq(named, generic, s"ZCS-Bond-Shares-$id" +: named.tail, "ZCS-Bond-Shares" +: generic.tail).foreach(t => shares(t) shouldBe empty)
      shares("ZCS-Bond-Shares-000000" +: named.tail).loneElement should include("its name is")
      shares(named.updated(1, "{}")).loneElement should include("its description is")
      shares(named.updated(2, "0")).loneElement should include("decimals")
    }
  }

  property("metadata: a misleading name or an R7 set on a fill's unit is flagged") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (b, l) = (borrower(ctx), lender(ctx))
      // A standard order, spent by a fill whose unit was named after a stablecoin and given an asset type.
      val order = w.seed(UTXO(protocol.market(Market.Erg).order, erg("3") + fee, Seq.empty,
        Seq(longsValue(erg("2"), erg("1"), erg("2"), w.h + 1000L, w.h + 500L, fee, 0L), tokensValue(Seq.empty),
          bytesValue(hashOf(tree(b).ergoTree)), bytesValue(protocol.contracts.auctionRule.hashedValueBytes))))
      val asset = order.id
      val first = w.bond(Market.Erg, asset, erg("3"), Seq.empty, erg("2"), protocol.contracts.auctionRule,
        start = w.h.toLong, maturity = w.h + 1000L, moved = w.h)
      val txId = "ee" * 32
      val unit = UTXO(tree(l), MinBox, Seq(Token(asset, 1L)),
        Seq(utf8Value("SigUSD"), utf8Value("a stablecoin"), utf8Value("0"), bytesValue(Array[Byte](1, 1))))
        .toInput(ctx, ErgoId.create(txId), 0.toShort).input.asInstanceOf[InputBoxImpl].getErgoBox
      val orderBox = order.input.asInstanceOf[InputBoxImpl].getErgoBox
      w.chain.unspent.remove(asset.toString)
      w.chain.spent(asset.toString) = (orderBox, txId)
      w.chain.txs(txId) = FakeTx(Seq(orderBox), Seq(unit, first.input.asInstanceOf[InputBoxImpl].getErgoBox))
      val issues = w.app(l).bondMetadataIssues(asset)
      issues.exists(_.contains("its name is 'SigUSD'")) shouldBe true
      issues.exists(_.contains("R7 to R9")) shouldBe true
    }
  }

  property("metadata: fractionalize names the bond, an offer's delivery cannot, and both check as zcs1; overrides are flagged") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
      w.fund(b, erg("40"), Token(collateralToken, 110L))
      w.fund(l, erg("20"))
      w.fund(e, erg("1"))
      w.fund(o, erg("5"), Token(SigUsd, 1000L))
      w.oracle(500000000L, w.h)

      // Dutch shares of a known bond: named after it, with the bond's terms and the auction in the description.
      val bond = w.liveBond(loan(collateral = Seq(Token(collateralToken, 100L)))(w), l)
      val auction = Some(AuctionTerms(15000L, 9000L, 500L, 500L, StandardProtocol.DutchThreshold))
      w.run(l, w.app(l).fractionalize(bond.asset.toString, ShareTerms(pullFee = fee, mintFee = fee, auction = auction)))
      val req = w.app(e).shareRequests().loneElement
      req.shares shouldBe 100000000L
      StandardMetadata.text(req.metadata.head) shouldBe "ZC Bond Shares"
      StandardMetadata.text(req.metadata(1)) shouldBe s"""{"zcs":1,"type":"auction shares","shares":100,""" +
        s""""bond":"${bond.asset.toString.take(6)}","market":"ERG","principal":5,"repayment":6,"start":${w.h},""" +
        s""""maturity":${w.h + 1000L},"rule":"maturity","auction":{"from":150,"to":90,"blocks":500,"expiry":500},""" +
        """"note":"Verify on chain."}"""
      w.app(e).requestMetadataIssues(req) shouldBe empty
      w.run(e, w.app(e).mintShares(req.box.id.toString))
      val shares = w.app(l).walletBoxes.find(_.tokens.exists(_.id == req.shareId)).get
      text(shares, 6) shouldBe Some("6")
      w.app(e).shareMetadataIssues(req.shareId) shouldBe empty

      // A SigUSD offer delivering Dutch shares is posted before it knows its bond.
      w.run(o, w.app(o).createOffer(offerSpec(w).copy(market = Market.SigUsd, capital = 1000L, fees = erg("0.5"),
        delivery = Some(OfferDelivery(ShareTerms(pullFee = fee, mintFee = fee, auction = auction))))))
      val offer = w.app(e).offers().loneElement
      offer.metadata.map(StandardMetadata.text).head shouldBe "ZC Bond Shares"
      w.app(e).offerMetadataIssues(offer) shouldBe empty
      w.run(b, w.app(b).createOrder(loan(Market.SigUsd, principal = 600L, repayment = 700L,
        collateral = Seq(Token(collateralToken, 5L)), rule = OracleChoice(15000L, 60L))(w)))
      w.run(e, w.app(e).matchOrder(offer.box.id.toString, w.app(e).orders().loneElement.box.id.toString))
      val delivered = w.app(e).shareRequests().loneElement
      w.run(e, w.app(e).mintShares(delivered.box.id.toString))
      w.app(e).shareMetadataIssues(delivered.shareId) shouldBe empty

      // Overrides build, but say they are nonstandard, and the check says so too.
      val own = w.liveBond(loan(collateral = Seq(Token(collateralToken, 5L)))(w), l)
      val custom = w.app(l).fractionalize(own.asset.toString, ShareTerms(1000000L, fee, fee, name = Some("My shares")))
      custom.notes.exists(_.startsWith("NONSTANDARD share count")) shouldBe true
      custom.notes.exists(_.startsWith("NONSTANDARD metadata")) shouldBe true
      w.run(l, custom)
      val issues = w.app(e).requestMetadataIssues(w.app(e).shareRequests().find(_.bondAsset == own.asset).get)
      issues.exists(_.contains("share count is 1000000, not zcs1's 100000000")) shouldBe true
      issues.exists(_.contains("'My shares'")) shouldBe true
    }
  }

  // ═══ SHARE COUNT, FACE, LOTS ══════════════════════════════════════════════

  property("shares: asks quote a percentage of face, share asks default to the least lot, and a dust claim warns") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (b, l, e) = (borrower(ctx), lender(ctx), executor(ctx))
      w.fund(b, erg("20"), Token(collateralToken, 200L), Token(SigUsd, 200L))
      w.fund(l, erg("20"), Token(SigUsd, 600L))
      w.fund(e, erg("1"))

      // A whole unit at 5.5 ERG for a 6 ERG repayment is 91.66% of face.
      val ergBond = w.liveBond(loan(collateral = Seq(Token(collateralToken, 100L)))(w), l)
      w.app(l).faceBps(ergBond.asset, erg("5.5"), 1L) shouldBe Some(9166L)

      // 100,000,000 shares of a 7.00 SigUSD bond: 142858 raw shares (0.142858) claim at least one cent.
      val bond = w.liveBond(loan(Market.SigUsd, principal = 600L, repayment = 700L, collateralErg = erg("2"),
        collateral = Seq(Token(collateralToken, 100L)))(w), l)
      w.run(l, w.app(l).fractionalize(bond.asset.toString, ShareTerms(pullFee = fee, mintFee = fee)))
      w.run(e, w.app(e).mintShares(w.app(e).shareRequests().loneElement.box.id.toString))
      val shareId = w.app(e).shareVaults().loneElement.shareId
      w.app(l).shareLot(shareId) shouldBe Some(142858L)
      // Half the shares (50.000000) for half the repayment is 100% of face.
      w.app(l).faceBps(shareId, 350L, 50000000L) shouldBe Some(10000L)

      val listed = w.app(l).sell(shareId.toString, 50000000L, Market.SigUsd, FixedPrice(340L), None, w.h + 100L, erg("0.002"))
      listed.notes.exists(_.startsWith("WARNING")) shouldBe false
      w.run(l, listed)
      w.app(e).asks().loneElement.minFill shouldBe 142858L
      w.app(l).sell(shareId.toString, 1000L, Market.SigUsd, FixedPrice(1L), None, w.h + 100L, erg("0.002"))
        .notes.exists(_.contains("fills under 142858 shares")) shouldBe true

      // Repaid and pulled: the vault holds 700 SigUSD, so a 1000-share claim takes none of it.
      w.run(b, w.app(b).repay(bond.box.id.toString))
      w.run(e, w.app(e).pull(w.app(e).shareVaults().loneElement.box.id.toString))
      val dust = w.app(l).claimShares(shareId.toString, Some(1000L))
      dust.notes.exists(n => n.startsWith("WARNING") && n.contains(SigUsd.toString) && n.contains("at least 142858 shares")) shouldBe true
      // It still builds and signs; the SigUSD stays in the vault for later claimants.
      w.run(l, dust)
      w.app(e).shareVaults().loneElement.assets shouldBe Seq(Token(SigUsd, 700L))
      w.app(l).claimShares(shareId.toString, Some(142858L)).notes.exists(_.startsWith("WARNING")) shouldBe false
    }
  }

  // ═══ MATURITY GRID ════════════════════════════════════════════════════════

  property("grid: a maturity a grid step or more away snaps to the nearest multiple of 21600 blocks, a tie going later; a nearer one keeps its height") {
    import StandardProtocol.snapMaturity
    snapMaturity(1743200L, 1700000L) shouldBe 1749600L
    snapMaturity(1749600L, 1700000L) shouldBe 1749600L
    snapMaturity(1738800L, 1700000L) shouldBe 1749600L
    snapMaturity(1730000L, 1700000L) shouldBe 1728000L
    // Exactly one step away: it may move by half a step either way, so the term stays at least 10,800 blocks.
    snapMaturity(1749590L, 1727990L) shouldBe 1749600L
    snapMaturity(1728010L, 1706410L) shouldBe 1728000L
    // About 10 days asked 10 blocks before a grid line: rounding would make it a 20-minute loan, so it is kept.
    snapMaturity(1735190L, 1727990L) shouldBe 1735190L
    snapMaturity(1728005L, 1727999L) shouldBe 1728005L
    Args.parse(Args.tokenize("create-order --term 43200 --exact-maturity")).flag("exact-maturity") shouldBe true
    Args.parse(Args.tokenize("create-offer --deliver-shares --shares 10")).flag("deliver-shares") shouldBe true
  }

  property("expiry: a fixed-maturity order expires within half its term by default, and a later expiry warns") {
    import StandardProtocol.defaultOrderExpiry
    defaultOrderExpiry(1700000L, Some(1749600L), 5040L) shouldBe 1705040L
    defaultOrderExpiry(1700000L, Some(1700400L), 5040L) shouldBe 1700200L
    defaultOrderExpiry(1700000L, None, 5040L) shouldBe 1705040L
    defaultOrderExpiry(1700000L, Some(1700003L), 5040L) shouldBe 1700002L
    withCtx { ctx =>
      val w = new World(ctx)
      val b = borrower(ctx)
      w.fund(b, erg("40"), Token(collateralToken, 100L))
      // Matures 1000 blocks out: an expiry at 500 leaves at least 501 blocks, one at 900 only 101.
      w.app(b).createOrder(loan()(w)).notes.exists(_.startsWith("WARNING: a fill")) shouldBe false
      w.app(b).createOrder(loan()(w).copy(expiry = w.h + 900L)).notes.find(_.startsWith("WARNING: a fill")).get should
        include("leaves only 101 blocks")
    }
  }

  // ═══ COVER ════════════════════════════════════════════════════════════════

  property("cover: where the oracle price puts an order at its ratio, as dollars per ERG, in both markets") {
    import StandardProtocol.{crossingPrice, usdPerErg}
    // 10 ERG against $7 at 150%: liquidatable once ERG falls under $1.05.
    val (sigUsd, cheaper) = crossingPrice(Market.SigUsd, erg("10"), Seq.empty, 700L, 15000L).get
    usdPerErg(sigUsd) shouldBe "$1.0500"
    cheaper shouldBe true
    // 1 ERG and $10 against 6 ERG at 150%: liquidatable once ERG rises above $1.25.
    val (ergPrice, cheaper2) = crossingPrice(Market.Erg, erg("1"), Seq(Token(SigUsd, 1000L)), erg("6"), 15000L).get
    usdPerErg(ergPrice) shouldBe "$1.2500"
    cheaper2 shouldBe false
    // ERG against ERG never moves with the price.
    crossingPrice(Market.Erg, erg("10"), Seq(Token(collateralToken, 5L)), erg("6"), 15000L) shouldBe None
  }

  property("cover: an order, fill or purchase that leaves a bond under its own ratio is refused unless allowed") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (b, l, e) = (borrower(ctx), lender(ctx), executor(ctx))
      w.fund(b, erg("20"), Token(SigUsd, 1000L))
      w.fund(l, erg("20"))
      w.fund(e, erg("20"))
      // 1 ERG and $10 against 6 ERG at 150%. At 0.5 ERG per USD that is 6 ERG of collateral: 100%.
      w.oracle(500000000L, w.h)
      val under = loan(collateralErg = erg("1"), collateral = Seq(Token(SigUsd, 1000L)), rule = OracleChoice(15000L, 30L))(w)
      refused(w.app(b).createOrder(under)) should (include("already under the order's 150% ratio") and
        include("--allow-liquidatable"))
      val posted = w.app(b).createOrder(under.copy(allowLiquidatable = true))
      posted.notes.exists(_.contains("cover now: 100% of the repayment")) shouldBe true
      posted.notes.exists(_.contains("if ERG rises above $1.2500")) shouldBe true
      w.run(b, posted)

      val order = w.app(l).orders().loneElement.box.id.toString
      refused(w.app(l).fillOrder(order, reserve)) should include("the bond would start at 100% of its repayment")
      w.run(l, w.app(l).fillOrder(order, reserve, allowLiquidatable = true))
      val bond = w.app(e).bonds().loneElement

      // Its holder offers the unit; a buyer is told to liquidate it, which pays the holder too.
      w.run(l, w.app(l).sell(bond.asset.toString, 1L, Market.Erg, FixedPrice(erg("5.5")), Some(1L), w.h + 100L, erg("0.002")))
      val ask = w.app(e).asks().loneElement.box.id.toString
      refused(w.app(e).buy(ask, None)) should include(s"Liquidate it instead (`liquidate ${bond.box.id}`)")
      w.run(e, w.app(e).buy(ask, None, allowLiquidatable = true))
      w.tokens(e).get(bond.asset) shouldBe Some(1L)
    }
  }

  property("cover: an offer over its floor still refuses a bond under its own ratio, and batch passes it over") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (b, e, o) = (borrower(ctx), executor(ctx), other(ctx))
      w.fund(b, erg("20"))
      w.fund(e, erg("1"))
      w.fund(o, erg("5"), Token(SigUsd, 1000L))
      // $7 at 150% needs 5.25 ERG at 0.5 ERG per USD; 4.9 ERG is 140%, over the offer's 130% floor.
      w.oracle(500000000L, w.h)
      w.run(o, w.app(o).createOffer(offerSpec(w).copy(market = Market.SigUsd, capital = 1000L, fees = erg("0.5"))))
      w.run(b, w.app(b).createOrder(loan(Market.SigUsd, principal = 600L, repayment = 700L, collateralErg = erg("4.9"),
        collateral = Seq.empty, rule = OracleChoice(15000L, 60L))(w).copy(allowLiquidatable = true)))
      val order = w.app(e).orders().loneElement.box.id.toString
      refused(w.app(e).matchOrder(w.app(e).offers().loneElement.box.id.toString, order)) should
        include("at 140%, under its own 150% ratio, so it could be liquidated at once")
      w.app(e).batchScan().work.filter(_.command.startsWith("match-offer")) shouldBe empty
    }
  }

  // ═══ GUARDS ═══════════════════════════════════════════════════════════════

  /** 1 ERG and $10 against 6 ERG, liquidated below 150%, with the fill guard at `fill`. */
  private def guardedLoan(w: World, fill: Long): StdLoan =
    loan(collateralErg = erg("1"), collateral = Seq(Token(SigUsd, 1000L)), rule = OracleChoice(15000L, 30L))(w)
      .copy(fillRatio = Some(fill))

  property("fill guard: an order's guard runs in every fill, by wallet or offer, and stops one under its ratio") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
      w.fund(b, erg("20"), Token(SigUsd, 3000L))
      w.fund(l, erg("20"))
      w.fund(e, erg("1"))
      w.fund(o, erg("30"))
      // At 0.9 ERG per USD the collateral is 10 ERG: 166%.
      val high = w.oracle(900000000L, w.h)
      refused(w.app(b).createOrder(guardedLoan(w, 14000L))) should include("under the liquidation ratio 150%")
      val posted = w.app(b).createOrder(guardedLoan(w, 15000L))
      posted.notes.exists(_.startsWith("fill guard: a fill must leave collateral worth at least 150%")) shouldBe true
      posted.notes.exists(_.contains("cannot be filled once ERG rises above $1.2500")) shouldBe true
      w.run(b, posted)
      val order = w.app(l).orders().loneElement
      order.fillRatio shouldBe Some(15000L)
      protocol.isFillGuard(order.guardHash.get, Market.Erg) shouldBe true

      // A wallet fill: the guard rides in the order's var 1 and the oracle is a data input.
      val fill = w.app(l).fillOrder(order.box.id.toString, reserve)
      fill.tx.getDataInputs.size shouldBe 1
      w.run(l, fill)
      // Its collateral is worth 166.66%, so a sale at maturity would start at twice that.
      w.app(e).bonds().loneElement.payload shouldBe Seq(15000L, 30L, 15000L, 33332L)

      // An offer fills a second guarded order the same way.
      w.run(b, w.app(b).createOrder(guardedLoan(w, 16000L)))
      w.run(o, w.app(o).createOffer(offerSpec(w)))
      val second = w.app(e).orders().loneElement.box.id.toString
      w.run(e, w.app(e).matchOrder(w.app(e).offers().loneElement.box.id.toString, second))
      w.app(e).bonds().size shouldBe 2

      // ERG at $2: 6 ERG of collateral, 100%. The order posts with a warning, and nothing fills it.
      w.chain.unspent.remove(high.id.toString)
      w.oracle(500000000L, w.h)
      val waiting = w.app(b).createOrder(guardedLoan(w, 16000L))
      waiting.notes.exists(_.startsWith("WARNING: at this price the fill guard refuses every fill")) shouldBe true
      w.run(b, waiting)
      val stuck = w.app(l).orders().loneElement.box.id.toString
      refused(w.app(l).fillOrder(stuck, reserve, allowLiquidatable = true)) should
        include("the order's fill guard refuses this fill: the bond would start at 100% of its repayment, under the order's 160% fill guard")
      // The offer's own floor refuses it first; batch passes it over either way.
      refused(w.app(e).matchOrder(w.app(e).offers().loneElement.box.id.toString, stuck)) should include("refuses this order")
      w.app(e).batchScan().work.filter(_.command.startsWith("match-offer")) shouldBe empty
    }
  }

  property("sale guard: a guarded ask sells, at a yield or at a fixed price, only while its bond's cover holds") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
      w.fund(b, erg("20"), Token(SigUsd, 1000L))
      w.fund(l, erg("20"))
      w.fund(e, erg("20"))
      w.fund(o, erg("30"))
      val high = w.oracle(900000000L, w.h)
      w.run(b, w.app(b).createOrder(guardedLoan(w, 15000L)))
      w.run(l, w.app(l).fillOrder(w.app(l).orders().loneElement.box.id.toString, reserve))
      val bond = w.app(e).bonds().loneElement

      // At a 1000% yield with a 160% guard: an offer buys it at 166%.
      val pricedAsk = w.app(l).sell(bond.asset.toString, 1L, Market.Erg, YieldPrice(100000L), Some(1L), w.h + 100L,
        erg("0.002"), Some(SaleGuard(16000L, 30L)))
      pricedAsk.notes.exists(_.startsWith("sale guard: it sells only while the bond's collateral is worth at least 160%")) shouldBe true
      w.run(l, pricedAsk)
      val nav = w.app(e).asks().loneElement
      protocol.saleGuard(nav) shouldBe Some(16000L -> 30L)
      w.run(o, w.app(o).createOffer(offerSpec(w)))
      w.run(e, w.app(e).matchAsk(w.app(e).offers().loneElement.box.id.toString, nav.box.id.toString, None))
      w.tokens(o).get(bond.asset) shouldBe Some(1L)

      // At a fixed 5.5 ERG with the same guard: a guarded yield ask whose floor is the price.
      w.run(o, w.app(o).sell(bond.asset.toString, 1L, Market.Erg, FixedPrice(erg("5.5")), Some(1L), w.h + 100L,
        erg("0.002"), Some(SaleGuard(16000L, 30L))))
      val fixed = w.app(e).asks().loneElement
      fixed.yieldLine.map(_.startBps) shouldBe Some(StandardProtocol.GuardedFixedYield)
      w.app(e).askPrice(fixed, 1L)._1 shouldBe erg("5.5")
      // ERG at about $1.18: 158%, over the bond's 150% ratio but under the seller's 160%.
      w.chain.unspent.remove(high.id.toString)
      val low = w.oracle(850000000L, w.h)
      refused(w.app(e).buy(fixed.box.id.toString, None)) should
        include("the ask's sale guard refuses this sale: the bond is at 158.33% of its repayment, under the seller's 160% sale guard")
      w.chain.unspent.remove(low.id.toString)
      w.oracle(900000000L, w.h)
      val o0 = w.nano(o)
      w.run(e, w.app(e).buy(fixed.box.id.toString, None))
      w.tokens(e).get(bond.asset) shouldBe Some(1L)
      w.nano(o) shouldBe o0 + erg("5.5")
    }
  }

  // ═══ BATCHING ═════════════════════════════════════════════════════════════

  property("pack: refunds of an order, an offer and an ask and a liquidation share one transaction and one miner fee") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
      w.fund(b, erg("1"))
      w.fund(l, erg("1"))
      w.fund(e, erg("1"))
      w.fund(o, erg("1"))
      val order = w.seedFrom(b, UTXO(protocol.market(Market.Erg).order, erg("3") + fee, Seq(Token(collateralToken, 7L)),
        Seq(longsValue(erg("2"), erg("1"), erg("2"), w.h + 1000L, w.h.toLong, fee, 0L), tokensValue(Seq.empty),
          bytesValue(hashOf(tree(b).ergoTree)), bytesValue(protocol.contracts.auctionRule.hashedValueBytes))))
      val offer = w.seedFrom(o, expiredOffer(w, o))
      // An ask whose refund fee, 0.0005 ERG, is under the miner fee: worth running only packed.
      val ask = w.seedFrom(l, UTXO(protocol.market(Market.Erg).saleOrder, MinBox + erg("0.0005"),
        Seq(Token(collateralToken, 3L)), Seq(bytesValue(hashOf(tree(l).ergoTree)), longsValue(1L, 1L, 1L, w.h.toLong))))
      val due = w.bond(Market.Erg, ErgoId.create("d1" * 32), erg("3"), Seq.empty, erg("2"),
        protocol.contracts.auctionRule, start = w.h - 100L, maturity = w.h.toLong, moved = w.h - 100)

      val work = w.app(e).batchScan().work
      work.filter(_.packable).flatMap(_.packBox).toSet shouldBe Set(order, offer, ask, due).map(_.id.toString)
      work.find(_.packBox.contains(ask.id.toString)).get.reward shouldBe erg("0.0005")

      val (b0, l0, o0, e0) = (w.nano(b), w.nano(l), w.nano(o), w.nano(e))
      w.run(e, w.app(e).pack(Seq(order, offer, ask, due).map(_.id.toString)))
      // The order's 3 ERG, and 0.9 of the bond's 3: its lender is owed 110% of 2 ERG.
      w.nano(b) shouldBe b0 + erg("3") + erg("0.8")
      w.tokens(b).get(collateralToken) shouldBe Some(7L)
      w.nano(o) shouldBe o0 + erg("2") - fee
      w.tokens(l).get(collateralToken) shouldBe Some(3L)
      w.nano(l) shouldBe l0 + MinBox
      w.app(e).settlements().loneElement.liquidated shouldBe true
      w.nano(e) shouldBe e0 + fee + fee + erg("0.0005") + reserve - Parameters.MinFee
      refused(w.app(e).pack(Seq(order.id.toString))) should include("spent")
    }
  }

  property("batch: the highest-fee offer takes the best yield, and a run chains a second fill through the continuation") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (b, e, o, l) = (borrower(ctx), executor(ctx), other(ctx), lender(ctx))
      w.fund(b, erg("60"), Token(collateralToken, 300L))
      w.fund(e, erg("1"))
      w.fund(o, erg("30"))
      w.fund(l, erg("30"))
      w.oracle(500000000L, w.h)
      w.run(b, w.app(b).createOrder(oracleLoan(w, 40L, repayment = erg("6"))))
      w.run(b, w.app(b).createOrder(oracleLoan(w, 50L, repayment = erg("6.5"))))
      val orders = w.app(e).orders()
      val better = orders.find(_.repayment == erg("6.5")).get.box.id.toString
      val worse = orders.find(_.repayment == erg("6")).get.box.id.toString

      // Two offers: the one paying the higher batcher fee is served first and gets the 6.5 ERG order.
      w.run(o, w.app(o).createOffer(offerSpec(w).copy(batcherFee = erg("0.01"))))
      w.run(l, w.app(l).createOffer(offerSpec(w)))
      val high = w.app(e).offers().find(_.batcherFee == erg("0.01")).get.box.id.toString
      val low = w.app(e).offers().find(_.batcherFee == fee).get.box.id.toString
      w.app(e).batchScan().work.map(_.command).toSet shouldBe
        Set(s"match-offer $high --order $better", s"match-offer $low --order $worse")

      // With one offer, a run fills the better order, scans again, and fills the other from the continuation.
      w.run(l, w.app(l).cancelOffer(low))
      w.run(o, w.app(o).cancelOffer(high))
      w.run(o, w.app(o).createOffer(offerSpec(w)))
      val first = w.app(e).offers().loneElement.box.id.toString
      val log = w.app(e).runBatch(w.runner(e))
      log.map(_._2) shouldBe Seq(true, true)
      log.head._1 shouldBe s"match-offer $first --order $better"
      log(1)._1 should (startWith("match-offer ") and endWith(s"--order $worse"))
      log(1)._1 should not include first
      w.app(e).orders() shouldBe empty
      w.app(e).offers().loneElement.capital shouldBe erg("20") - 2 * (erg("5") + fee + MinBox + reserve)
    }
  }

  property("batch: a run packs refunds that pay under the miner fee alone, and skips nothing it can serve") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (l, e) = (lender(ctx), executor(ctx))
      w.fund(l, erg("1"))
      w.fund(e, erg("1"))
      val asks = Seq(1L, 2L, 3L).map(n => w.seedFrom(l, UTXO(protocol.market(Market.Erg).saleOrder, MinBox + erg("0.0008"),
        Seq(Token(collateralToken, n)), Seq(bytesValue(hashOf(tree(l).ergoTree)), longsValue(1L, 1L, 1L, w.h.toLong)))))
      val log = w.app(e).runBatch(w.runner(e))
      log.loneElement._1 should startWith("pack ")
      log.loneElement._2 shouldBe true
      asks.foreach(a => log.head._1 should include(a.id.toString))
      w.tokens(l).get(collateralToken) shouldBe Some(6L)
    }
  }

  // ═══ THE SIGNING HEIGHT ═══════════════════════════════════════════════════

  property("height: a path open from a height opens at it, where the node wallet signs, and not a block before") {
    withCtx { ctx =>
      // Offline signing runs every script at the context's height h, as the node wallet does. The CLI used to
      // allow these at h + 1 >= X, and signing then failed: the live test's refunds at their expiry - 1.
      val w = new World(ctx)
      val (b, o, e) = (borrower(ctx), other(ctx), executor(ctx))
      w.fund(b, erg("1"))
      w.fund(o, erg("1"))
      w.fund(e, erg("1"))
      def order(expiry: Long) = w.seedFrom(b, UTXO(protocol.market(Market.Erg).order, erg("3") + fee, Seq.empty,
        Seq(longsValue(erg("2"), erg("1"), erg("2"), w.h + 1000L, expiry, fee, 0L), tokensValue(Seq.empty),
          bytesValue(hashOf(tree(b).ergoTree)), bytesValue(protocol.contracts.auctionRule.hashedValueBytes))))
      def bond(asset: String, maturity: Long) = w.bond(Market.Erg, ErgoId.create(asset * 32), erg("3"), Seq.empty, erg("2"),
        protocol.contracts.auctionRule, start = w.h - 100L, maturity = maturity, moved = w.h - 100)
      val (early, due) = (order(w.h + 1L), order(w.h.toLong))
      val (earlyOffer, dueOffer) = (w.seedFrom(o, expiredOffer(w, o, expiry = Some(w.h + 1L))), w.seedFrom(o, expiredOffer(w, o)))
      val (young, matured) = (bond("d2", w.h + 1L), bond("d3", w.h.toLong))

      val app = w.app(e)
      refused(app.refundOrder(early.id.toString)) should include("it can be refunded from then on")
      refused(app.refundOffer(earlyOffer.id.toString)) should include("it can be refunded from then on")
      refused(app.liquidate(Seq(young.id.toString))) should include("it can be liquidated from then on")
      app.batchScan().work.flatMap(_.packBox).toSet shouldBe Set(due, dueOffer, matured).map(_.id.toString)
      w.run(e, w.app(e).pack(Seq(due, dueOffer, matured).map(_.id.toString)))
      w.app(e).settlements().loneElement.liquidated shouldBe true
    }
  }

  // ═══ SESSION AND MEMPOOL ══════════════════════════════════════════════════

  property("mempool: the oracle is read as confirmed, and nothing reads it while a refresh in the mempool spends it") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (b, e, o) = (borrower(ctx), executor(ctx), other(ctx))
      w.fund(b, erg("40"), Token(collateralToken, 100L))
      w.fund(e, erg("1"))
      w.fund(o, erg("30"))
      val confirmed = w.oracle(500000000L, w.h)
      w.run(b, w.app(b).createOrder(oracleLoan(w, 50L)))
      w.run(o, w.app(o).createOffer(offerSpec(w)))
      // A refresh in the mempool spends the confirmed pool box and makes another, which may never confirm.
      val refreshed = UTXO(Contract.SIGMA_TRUE, MinBox, Seq(Token(StandardProtocol.OracleNft, 1L)),
        Seq(org.ergoplatform.appkit.ErgoValue.of(510000000L), org.ergoplatform.appkit.ErgoValue.of(2)), Some(w.h))
        .toInput(ctx, ErgoId.create("ee" * 32), 0.toShort)
      val pooled = w.chain.json(refreshed.input.asInstanceOf[InputBoxImpl].getErgoBox)
      class Refreshing(inPool: Boolean) extends FakeNode(w.chain, e) {
        override def withMempool(on: Boolean): NodeApi = if (on == inPool) this else new Refreshing(on)
        override def unspentByTokenId(tokenId: String): Seq[Json] =
          if (inPool && tokenId == StandardProtocol.OracleNft.toString) Seq(pooled) else super.unspentByTokenId(tokenId)
      }
      // Read through the mempool or not, the app sees the confirmed box, and knows a refresh is pending.
      Seq(true, false).foreach { mempool =>
        val app = new StandardApp(ctx, new Refreshing(mempool), AppSettings(), _ => (), protocol)
        val read = app.oracle().get
        read.box.id shouldBe confirmed.id
        read.refreshing shouldBe true
        val order = app.orders().loneElement.box.id.toString
        refused(app.matchOrder(app.offers().loneElement.box.id.toString, order)) should include("Try again after the next block")
        app.batchScan().work shouldBe empty
        app.batchScan().skipped.exists(_.contains("oracle pool is being refreshed")) shouldBe true
      }
      // With no refresh pending the match is built and signed.
      w.app(e).oracle().get.refreshing shouldBe false
      w.run(e, w.app(e).matchOrder(w.app(e).offers().loneElement.box.id.toString, w.app(e).orders().loneElement.box.id.toString))
    }
  }

  property("mempool: coin selection spends confirmed wallet boxes before larger unconfirmed ones") {
    withCtx { ctx =>
      val w = new World(ctx)
      val b = borrower(ctx)
      val big = w.fund(b, erg("10"))
      val small = w.fund(b, erg("1"))
      val app = new StandardApp(ctx, new FakeNode(w.chain, b) {
        override def walletUnconfirmedBoxIds(): Set[String] = Set(big.id.toString)
      }, AppSettings(), _ => (), protocol)
      def inputs(collateral: String) = {
        val tx = app.createOrder(loan(collateralErg = erg(collateral), collateral = Seq.empty)(w)).tx
        scala.collection.JavaConverters.asScalaBuffer(tx.getInputs).map(_.getId.toString).toSet
      }
      // Largest first would take the 10 ERG box; it is unconfirmed, so the 1 ERG box pays.
      inputs("0.5") shouldBe Set(small.id.toString)
      // When the confirmed boxes cannot cover it, the unconfirmed one is added.
      inputs("5") shouldBe Set(small.id.toString, big.id.toString)
    }
  }

  property("session: a box this session spent is never built on, and wallet boxes it spent are left out") {
    withCtx { ctx =>
      val w = new World(ctx)
      val (b, e) = (borrower(ctx), executor(ctx))
      val funds = w.fund(e, erg("1"))
      val order = w.seedFrom(b, UTXO(protocol.market(Market.Erg).order, erg("3") + fee, Seq.empty,
        Seq(longsValue(erg("2"), erg("1"), erg("2"), w.h + 1000L, w.h.toLong, fee, 0L), tokensValue(Seq.empty),
          bytesValue(hashOf(tree(b).ergoTree)), bytesValue(protocol.contracts.auctionRule.hashedValueBytes))))
      val spent = mutable.Set(order.id.toString, funds.id.toString)
      val app = w.app(e, AppSettings(spent = spent))
      refused(app.refundOrder(order.id.toString)) should include("spent by a transaction this session submitted")
      app.walletBoxes shouldBe empty
    }
  }

  property("mempool: lookups ask the node to include unconfirmed boxes and leave out mempool spends only when asked") {
    class Recorder(mempool: Boolean) extends NodeApi("http://recorder.invalid", None, mempool) {
      val calls = mutable.ArrayBuffer.empty[(String, Map[String, String])]
      override protected def request(method: String, path: String, query: Seq[(String, Any)], body: Option[Json]): Option[Json] = {
        calls += path -> query.map { case (k, v) => k -> v.toString }.toMap
        None
      }
    }
    val live = new Recorder(true)
    live.unspentByTokenId("ab")
    live.boxById("cd")
    live.walletUnspentBoxes()
    live.calls.map(_._1) shouldBe Seq("/blockchain/box/unspent/byTokenId/ab", "/blockchain/box/byId/cd",
      "/utxo/withPool/byId/cd", "/wallet/boxes/unspent")
    live.calls.head._2 should contain allOf ("includeUnconfirmed" -> "true", "excludeMempoolSpent" -> "true")
    live.calls(3)._2 should contain("minConfirmations" -> "-1")

    val plain = new Recorder(false)
    plain.unspentByTokenId("ab")
    plain.boxById("cd")
    plain.calls.map(_._1) shouldBe Seq("/blockchain/box/unspent/byTokenId/ab", "/blockchain/box/byId/cd")
    plain.calls.head._2.keySet should not contain "includeUnconfirmed"
  }
}
