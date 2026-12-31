package org.lithosprotocol.sigmafi
package specs.app

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.app.NodeJson
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard._
import org.scalatest.LoneElement._
import org.scalatest.propspec.AnyPropSpec

import scala.util.{Random, Try}

/**
 * Defaults as people meet them, from the order to the claim, through the CLI's own commands: a lender holding the unit,
 * share holders and a series, each in both markets, with every transaction signed.
 */
class StandardLiquidationAppSpec extends AnyPropSpec with SeriesAppSupport {
  private val nft = ErgoId.create("ab" * 32)

  /** 5 lent and 6 repaid in either market (500 and 600 SigUSD), maturing 1000 blocks on. */
  private case class Loan(m: Market) {
    val s: Scene = Scene(m)
    val face: Long = s.raw(6)
    val debt: Long = face * 110 / 100
    def order(w: SeriesWorld, collateral: String, extra: String): String =
      s"create-order --market $m --principal ${s.money(5)} --repayment ${s.money(6)} --maturity ${w.h + 1000} --exact-maturity " +
        s"$collateral $extra"
    /** Posted by the borrower and filled by the lender from the wallet. */
    def bond(w: SeriesWorld, collateral: String, extra: String = ""): StdBond = {
      val posted = w.cli(borrower(w.ctx), order(w, collateral, extra)).head
      protocol.asBond(w.cli(lender(w.ctx), s"fill-order ${posted.id} --allow-liquidatable")(1)).get
    }
    /** Collateral with too little of the loan's own currency to pay it: the other market's, and test tokens. */
    val foreign: String = if (s.erg) s"--collateral-erg 1 --collateral-token $SigUsd:2000 --collateral-token $collateralToken:50"
      else s"--collateral-erg 400 --collateral-token $collateralToken:50"
    val own: Long = if (s.erg) erg("1") else 0L
    /** Collateral with enough of it. */
    val enough: String = if (s.erg) s"--collateral-erg 10 --collateral-token $collateralToken:50"
      else s"--collateral-erg 1 --collateral-token $SigUsd:100000 --collateral-token $collateralToken:50"
  }

  private def saleOf(w: SeriesWorld, bond: StdBond): LoanSale = w.as(executor(w.ctx)).settlementsOf(bond.asset).loneElement.sale.get
  private def vaultOf(w: SeriesWorld, bond: StdBond): StdSettlement = w.as(executor(w.ctx)).settlementsOf(bond.asset).loneElement
  private val fee = Parameters.MinFee

  for (m <- Market.withOracle; lag <- Seq(0, 7)) property(s"$m maturity: a batcher starts the sale, three people buy parts, the lender gets 110% and the borrower the rest" +
    (if (lag == 0) "" else s" (each transaction lands $lag blocks late)")) {
    withCtx { ctx =>
      val w = funded(ctx, lag)
      val loan = Loan(m)
      import loan.{debt, face, own}
      val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
      val bond = loan.bond(w, loan.foreign, "--auction-opening 400")
      val id = bond.box.id
      w.no(o, s"buy-lot $id") should include("nothing is for sale yet")
      w.no(e, s"liquidate $id") should include("can be liquidated from then on")

      val start = bond.maturity.toInt
      w.at(start)
      w.no(o, s"buy-lot ${bond.asset}") should include(s"`liquidate $id` starts the sale")
      w.prints(e, "bonds --liquidatable") should include("anyone may put its collateral on sale from 400% of the repayment")
      val e0 = w.nano(e)
      w.works should contain(s"liquidate $id")
      w.runBatch().map(_._2) shouldBe Seq(true)
      w.nano(e) - e0 shouldBe bond.feeReserve - fee
      val sale = saleOf(w, bond)
      (sale.start, sale.began, sale.left, sale.own, sale.repayment) shouldBe ((40000L, start.toLong, SalePricing.Whole, own, face))
      sale.missing shouldBe debt - own
      // Nobody but a buyer has anything to do now.
      w.works.exists(_.contains(bond.asset.toString)) shouldBe false
      w.no(l, s"claim ${bond.asset}") should include("is on sale")
      // Whoever buys the claim now is told what it stands for.
      val ask = w.cli(l, s"sell ${bond.asset} --amount 1 --market $m --price ${loan.s.money(1)}").head
      w.notes(o, s"buy ${ask.id}").exists(n => n.startsWith("WARNING: the loan was not repaid") && n.contains("ends the sale")) shouldBe true
      w.cli(l, s"cancel-ask ${ask.id}")
      w.prints(b, "sales --mine") should include("you are its borrower")
      w.prints(l, "claims") should include("is on sale")

      // A quarter, 30 blocks in: the whole lot then costs 300%. 50 tokens cannot be divided by four, so 38 stay.
      w.at(start + 30)
      val whole = face * 3 - own
      val (o0, t0) = (w.balance(o, m), w.tokens(o)(collateralToken))
      w.cli(o, s"buy-lot ${bond.asset} --percent 25")
      w.tokens(o)(collateralToken) - t0 shouldBe 12L
      val first = (whole + 3) / 4
      o0 - w.balance(o, m) shouldBe first + (if (loan.s.erg) fee else 0L)
      saleOf(w, bond).left shouldBe 750000000L
      saleOf(w, bond).held shouldBe own + first

      // The vault has moved. Its old id, the bond's and the asset's all still find it.
      w.at(start + 45)
      val paid = if (loan.s.erg) erg("0.7") else 7000L
      w.no(e, s"buy-lot $id --pay ${if (loan.s.erg) "0.0001" else "0.01"}") should include("at least 0.01% of the lot")
      val e1 = w.balance(e, m)
      w.cli(e, s"buy-lot ${sale.box.id} --pay ${Units.amount(paid, m).split(" ").head}")
      (e1 - w.balance(e, m) - (if (loan.s.erg) fee else 0L)) should (be <= paid and be >= paid - 20L)

      // The last one pays what is missing and not a unit more. The borrower's part comes in the same transaction.
      w.at(start + 70)
      val now = saleOf(w, bond)
      val (b0, bErg, bTok, o1) = (w.balance(b, m), w.nano(b), w.tokens(b)(collateralToken), w.balance(o, m))
      w.cli(o, s"buy-lot ${bond.asset}")
      // An ERG buyer also funds the box that carries the borrower's tokens.
      (o1 - w.balance(o, m) - (if (loan.s.erg) fee + MinBox else 0L)) shouldBe now.missing
      val vault = vaultOf(w, bond)
      vault.state shouldBe PlainVault
      (if (loan.s.erg) vault.box.value else vault.proceeds.loneElement.amount) shouldBe debt
      w.tokens(b)(collateralToken) should be > bTok
      if (!loan.s.erg) w.nano(b) should be > bErg
      w.balance(b, m) - b0 should be >= 0L

      val l0 = w.balance(l, m)
      w.cli(l, s"claim ${bond.asset}")
      w.balance(l, m) - l0 should (be >= debt - fee and be <= debt + MinBox)
      w.as(e).settlements() shouldBe empty
      w.no(o, s"buy-lot ${bond.asset}") should include("names nothing for sale")
      w.no(o, s"buy-lot $id") should include("nothing is left for sale")
    }
  }

  for (m <- Market.withOracle) property(s"$m before maturity: a fresh oracle puts the collateral on sale from 1.2 times the ratio, and decides no amount") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(m)
      val (b, o) = (borrower(ctx), other(ctx))
      // 150%: 1 ERG and $16 against 6 ERG, or 450 ERG against $600, at 0.5 ERG per USD.
      val collateral = if (loan.s.erg) s"--collateral-erg 1 --collateral-token $SigUsd:1600" else "--collateral-erg 450"
      val bond = loan.bond(w, collateral, "--liquidation oracle --ratio 150 --oracle-age 60")
      w.works.exists(_.contains(bond.box.id.toString)) shouldBe false
      // The other currency loses a fifth.
      w.at(w.now + 5, if (loan.s.erg) price * 4 / 5 else price * 5 / 4)
      w.works should contain(s"liquidate ${bond.box.id}")
      w.runBatch().map(_._2) shouldBe Seq(true)
      saleOf(w, bond).start shouldBe 18000L
      // The price passes on from the oracle's: the sale reads none.
      w.at(w.now + 20, price * 3)
      w.cli(o, s"buy-lot ${bond.asset} --percent 40")
      val (b0, e0) = (w.balance(b, m), w.nano(b))
      w.cli(o, s"buy-lot ${bond.asset} --all")
      vaultOf(w, bond).state shouldBe PlainVault
      // All of it was sold above the debt, so the borrower gets the difference in the loan's currency.
      val over = w.balance(b, m) - b0
      over should be > 0L
      if (!loan.s.erg) w.nano(b) - e0 shouldBe MinBox
    }
  }

  property("an early sale with a token no oracle prices starts at 300%, or at 1.2 times a higher ratio") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(Market.Erg)
      for ((ratio, start) <- Seq(150 -> 30000L, 300 -> 36000L, 500 -> 60000L)) {
        val bond = loan.bond(w, s"--collateral-erg 1 --collateral-token $SigUsd:900 --collateral-token $collateralToken:50",
          s"--liquidation oracle --ratio $ratio --oracle-age 60 --no-fill-guard --allow-liquidatable")
        w.cli(executor(ctx), s"liquidate ${bond.box.id}")
        withClue(s"$ratio%: ")(saleOf(w, bond).start shouldBe start)
      }
      w.no(borrower(ctx), loan.order(w, loan.foreign, "--liquidation oracle --ratio 500.01 --no-fill-guard --allow-liquidatable")) should include("at most 500%")
    }
  }

  for (m <- Market.withOracle) property(s"$m unsold: from the block the price is 110% the holder may collect, and not a block before; a buyer still can too") {
    withCtx { ctx =>
      val loan = Loan(m)
      for (buyer <- Seq(false, true)) {
        val w = funded(ctx)
        val (l, o) = (lender(ctx), other(ctx))
        // Without the option the ERG loan would start higher: its collateral is worth more than 150%.
        val bond = loan.bond(w, loan.foreign, "--auction-opening 300")
        val start = bond.maturity.toInt
        w.at(start)
        w.cli(o, s"liquidate ${bond.box.id}")
        w.cli(o, s"buy-lot ${bond.asset} --percent 10")
        val sale = saleOf(w, bond)
        sale.collectableFrom shouldBe start + 92
        w.at(start + 91)
        w.no(l, s"claim ${bond.asset}") should include(s"from height ${start + 92}")
        w.at(start + 92)
        w.prints(l, "claims") should include("Collect it as it is, or leave it on sale")
        if (buyer) {
          w.cli(o, s"buy-lot ${bond.asset}")
          vaultOf(w, bond).state shouldBe PlainVault
        }
        val (l0, t0) = (w.balance(l, m), w.tokens(l)(collateralToken))
        w.notes(l, s"claim ${bond.asset}").exists(_.contains("this ends the sale")) shouldBe !buyer
        w.cli(l, s"claim ${bond.asset}")
        w.tokens(l)(collateralToken) - t0 shouldBe (if (buyer) 0L else 45L)
        val got = w.balance(l, m) - l0 + (if (loan.s.erg) fee else 0L)
        got shouldBe (if (buyer) loan.debt else sale.held)
      }
    }
  }

  for (m <- Market.withOracle) property(s"$m maturity: collateral holding 110% in the loan's currency is divided at once, and too little of nothing else goes whole") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(m)
      val (b, e) = (borrower(ctx), executor(ctx))
      val bond = loan.bond(w, loan.enough)
      val thin = loan.bond(w, if (loan.s.erg) "--collateral-erg 2" else s"--collateral-erg 0.001 --collateral-token $SigUsd:20000")
      w.at(bond.maturity.toInt)
      w.no(other(ctx), s"buy-lot ${bond.box.id}") should include("needs no buyer")
      val (b0, t0) = (w.balance(b, m), w.tokens(b)(collateralToken))
      w.runBatch().map(_._2) shouldBe Seq(true) // both in one pack
      w.balance(b, m) - b0 shouldBe (if (loan.s.erg) erg("10") else 100000L) - loan.debt
      w.tokens(b)(collateralToken) - t0 shouldBe 50L
      def held(x: StdBond) = { val v = vaultOf(w, x); v.state shouldBe PlainVault; if (loan.s.erg) v.box.value else v.proceeds.loneElement.amount }
      held(bond) shouldBe loan.debt
      held(thin) shouldBe (if (loan.s.erg) erg("2") else 20000L)
      w.no(e, s"buy-lot ${thin.asset}") should include("nothing for sale")
    }
  }

  property("the borrower buys everything back for what is owed, whatever the price, and loses 10%") {
    withCtx { ctx =>
      for (after <- Seq(0, 40, 200)) {
        val w = funded(ctx)
        val loan = Loan(Market.Erg)
        val b = borrower(ctx)
        val bond = loan.bond(w, s"--collateral-erg 0.1 --collateral-token $collateralToken:50")
        w.at(bond.maturity.toInt)
        w.cli(executor(ctx), s"liquidate ${bond.box.id}")
        w.at(bond.maturity.toInt + after)
        val before = w.nano(b)
        // Above 110% part of the lot comes from the sale's end, in the borrower's own box. At it the purchase takes everything.
        w.notes(b, s"buy-lot ${bond.asset}").exists(_.contains("which is you")) shouldBe after < 92
        w.cli(b, s"buy-lot ${bond.asset}")
        before - w.nano(b) shouldBe erg("6.6") - erg("0.1") + fee
        w.tokens(b)(collateralToken) shouldBe 4000L
      }
    }
  }

  property("an NFT stays until someone takes everything left, and the buyer is told") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(Market.Erg)
      val (b, o) = (borrower(ctx), other(ctx))
      w.fund(b, erg("1"), Token(nft, 1L))
      val collateral = s"--collateral-erg 1 --collateral-token $nft:1 --collateral-token $collateralToken:500"
      w.notes(b, loan.order(w, collateral, "")) should contain("WARNING: an NFT sells only as a whole. You may get much less than it is worth")
      val one = loan.bond(w, collateral)
      w.at(one.maturity.toInt)
      w.cli(o, s"liquidate ${one.box.id}")
      w.at(w.now + 20)
      w.notes(o, s"buy-lot ${one.asset} --percent 20").exists(n => n.startsWith("NOTE: not divided") && n.contains(nft.toString)) shouldBe true
      w.cli(o, s"buy-lot ${one.asset} --percent 20")
      w.tokens(o).contains(nft) shouldBe false
      w.notes(o, s"buy-lot ${one.asset} --all").exists(_.startsWith("NOTE: not divided")) shouldBe false
      w.cli(o, s"buy-lot ${one.asset} --all")
      w.tokens(o)(nft) shouldBe 1L
    }
  }

  property("buy-lot takes one of its options at a time, in the loan's own units, and refuses what is not for sale") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(Market.SigUsd)
      val o = other(ctx)
      val bond = loan.bond(w, loan.foreign)
      w.at(bond.maturity.toInt)
      w.cli(o, s"liquidate ${bond.box.id}")
      w.no(o, s"buy-lot ${bond.asset} --percent 10 --all") should include("one of")
      w.no(o, s"buy-lot ${bond.asset} --percent 101") should include("0.01% to 100%")
      w.no(o, s"buy-lot ${bond.asset} --percent 0") should include("0.01% to 100%")
      w.no(o, s"buy-lot ${bond.asset} --pay 1.234") should include("at most 2 decimals")
      w.no(o, s"buy-lot ${"77" * 32}") should include("names nothing for sale")
      w.no(o, s"liquidate ${bond.box.id}") should include("already spent")
    }
  }

  // ═══ VAULTS THIS CLIENT DID NOT MAKE ══════════════════════════════════════

  property("a vault on sale by a rule or on terms this client cannot read is collected by its last resort alone") {
    withCtx { ctx =>
      val w = funded(ctx)
      val (l, o) = (lender(ctx), other(ctx))
      val bond = Loan(Market.Erg).bond(w, Loan(Market.Erg).foreign)
      w.at(bond.maturity.toInt)
      w.cli(o, s"liquidate ${bond.box.id}")
      val real = vaultOf(w, bond).box
      val terms = Seq(erg("6"), 30000L, w.now.toLong, SalePricing.Whole, erg("1"))
      def with6to8(rule: Array[Byte], longs: Seq[Long], owner: Array[Byte]) = {
        w.chain.unspent.filter(_._2.additionalTokens.toArray.exists(t => t._2 == 2L && t._1.toArray.sameElements(bond.asset.getBytes)))
          .keys.toSeq.foreach(w.chain.unspent.remove)
        w.seed(UTXO(protocol.contracts.vault, real.value, real.tokens, real.registers.take(2) ++
          Seq(bytesValue(rule), longsValue(longs: _*), bytesValue(owner)), Some(w.now)))
        vaultOf(w, bond)
      }
      val (rule, owner) = (protocol.contracts.saleRule.hashedValueBytes, real.registers(4).getValue.asInstanceOf[sigma.Coll[Byte]].toArray)
      with6to8(rule, terms, owner).state shouldBe a[SellingVault]
      for ((r, t, own) <- Seq((Array.fill(32)(7.toByte), terms, owner), (rule, terms.updated(1, 60001L), owner), (rule, terms.updated(3, 0L), owner),
        (rule, terms.take(4), owner), (rule, terms.updated(0, Long.MaxValue), owner), (rule, terms, owner.take(20)), (rule, terms, owner ++ Array.fill(32)(9.toByte))))
        with6to8(r, t, own).state shouldBe UnknownSale
      with6to8(Array.fill(32)(7.toByte), terms, owner)
      w.no(o, s"buy-lot ${bond.asset}") should include("does not know")
      w.no(l, s"claim ${bond.asset}") should include(s"from height ${w.now + 21601}")
      w.at(w.now + 21600)
      w.no(l, s"claim ${bond.asset}") should include("does not know")
      w.at(w.now + 1)
      w.cli(l, s"claim ${bond.asset}")
      w.tokens(l)(collateralToken) shouldBe 4050L
    }
  }

  property("a repayment is plain whatever its R6 holds, and loans settled in the vault of earlier clients are still claimed") {
    withCtx { ctx =>
      val w = funded(ctx)
      val l = lender(ctx)
      def settled(asset: ErgoId, vault: Contract, path: Byte, more: Seq[ErgoValue[_]]): StdSettlement = {
        w.fund(l, erg("0.01"), Token(asset, 1L))
        w.seed(UTXO(vault, erg("3"), Seq(Token(asset, 2L), Token(collateralToken, 5L)),
          Seq(bytesValue(Array.fill(32)(3.toByte)), ErgoValue.of(path)) ++ more, Some(w.now)))
        w.as(l).settlementsOf(asset).loneElement
      }
      val earlier = Contract(NodeJson.tree(StandardPins.EarlierVault))
      val cases = Seq(
        settled(ErgoId.create("a1" * 32), protocol.contracts.vault, 0, Seq(ErgoValue.of(5L))),
        settled(ErgoId.create("a2" * 32), protocol.contracts.vault, 0, Seq(bytesValue(protocol.contracts.saleRule.hashedValueBytes))),
        settled(ErgoId.create("a3" * 32), earlier, 0, Nil),
        settled(ErgoId.create("a4" * 32), earlier, 1, Seq(bytesValue(protocol.contracts.saleRule.hashedValueBytes))))
      cases.foreach { v =>
        v.state shouldBe PlainVault
        val before = w.nano(l)
        w.prints(l, "claims") should include(s"Claim with: claim ${v.asset}")
        w.cli(l, s"claim ${v.asset}")
        w.nano(l) - before shouldBe erg("3") - fee
      }
    }
  }

  // ═══ RANDOM SALES ═════════════════════════════════════════════════════════

  property("random loans, prices, heights and purchases: every step signs, the lender gets 110% or all there is, and parts never cost less") {
    withCtx { ctx =>
      val random = new Random(20261230L)
      var (ended, collected, parts) = (0, 0, 0)
      for (run <- 1 to 100) {
        val w = funded(ctx)
        val m = Market.withOracle(random.nextInt(2))
        val (l, o, e, b) = (lender(ctx), other(ctx), executor(ctx), borrower(ctx))
        val erg1 = m == Market.Erg
        // From one cent, or a tenth of an ERG, up. Tokens from one unit to many.
        val repayment = if (erg1) erg("0.1") + (random.nextLong() & 0xFFFFFFFFFL) else 1L + random.nextInt(if (random.nextBoolean()) 20 else 200000)
        val tokens = Seq(Token(collateralToken, 1L + random.nextInt(if (random.nextBoolean()) 3 else 900))) ++
          (if (erg1) Seq(Token(SigUsd, 1L + random.nextInt(5000))) else if (random.nextBoolean()) Seq(Token(SigUsd, math.max(1L, repayment / 3))) else Nil)
        val collateral = random.shuffle(tokens)
        val nano = MinBox + (if (erg1) math.min(repayment / 2, (random.nextInt(1000) * repayment) / 1000) else if (random.nextInt(3) == 0) 0L else random.nextInt(2000000000).toLong)
        val opening = 30000L + random.nextInt(30001)
        val asset = ErgoId.create(f"$run%064x")
        w.fund(l, erg("0.01"), Token(asset, 1L))
        val made = w.bond(m, asset, nano, collateral, repayment, protocol.contracts.auctionRule, w.h - 500L, w.h.toLong, w.h - 500, Seq(opening),
          principal = math.max(1L, repayment / 2))
        val bond = protocol.asBond(made).get
        withClue(s"run $run, $m, repayment $repayment, collateral $nano and ${collateral.map(_.amount)}, from $opening: ") {
          w.cli(e, s"liquidate ${bond.box.id}")
          def vault = vaultOf(w, bond)
          var (paid, sold) = (BigInt(0), 0L)
          var steps = 0
          while (vault.sale.isDefined && steps < 6 && !(vault.collectable(w.now) && random.nextInt(3) == 0)) {
            steps += 1
            w.at(w.now + random.nextInt(60))
            val s = vault.sale.get
            val line = random.nextInt(5) match {
              case 0 if random.nextBoolean() => if (random.nextBoolean()) "" else " --all"
              case 1 | 2 => s" --pay ${Units.amount(1L + (random.nextDouble() * s.debt * (if (random.nextInt(3) == 0) 1.3 else 0.2)).toLong, m).split(" ").head}"
              case _ => s" --percent ${BigDecimal(1 + random.nextInt(if (random.nextInt(3) == 0) 9999 else 1500)) / 100}"
            }
            val buyer = if (random.nextInt(4) == 0) b else o
            Try(w.cli(buyer, s"buy-lot ${bond.asset}$line")) match {
              case scala.util.Success(_) =>
                parts += 1
                vault.sale.foreach { n =>
                  n.held should be < n.debt
                  // What was sold cost at least its share of the least price: the debt less what the lot held itself.
                  BigInt(n.held - n.own) * SalePricing.Whole should be >= BigInt(n.debt - n.own) * (SalePricing.Whole - n.left)
                }
              case scala.util.Failure(x: org.lithosprotocol.sigmafi.app.CliError) => x.message should include("at least 0.01%")
              case scala.util.Failure(x) => throw x
            }
          }
          val last = vault
          val held = if (erg1) last.box.value else last.proceeds.filter(t => m.token.contains(t.id)).map(_.amount).sum
          last.sale match {
            case None =>
              ended += 1
              BigInt(held) should be >= SalePricing.debt(repayment)
            case Some(s) =>
              collected += 1
              w.at(math.max(w.now.toLong, s.collectableFrom).toInt)
          }
          w.cli(l, s"claim ${bond.asset}")
          w.as(e).settlementsOf(bond.asset) shouldBe empty
        }
      }
      info(s"$parts purchases; $ended sales ended, $collected collected at 110%")
      ended should be > 10
      collected should be > 5
    }
  }

  // ═══ SHARE VAULTS ═════════════════════════════════════════════════════════

  for (m <- Market.withOracle; vault <- Seq("selective", "dutch")) property(
    s"$m $vault shares of a bond whose sale paid the debt: a vault holding only currency") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(m)
      val (l, e, o) = (lender(ctx), executor(ctx), other(ctx))
      val bond = loan.bond(w, loan.foreign)
      val request = w.cli(l, s"fractionalize ${bond.asset} --vault $vault").head
      w.cli(e, s"mint-shares ${request.id}")
      def held: StdShareVault = w.as(e).shareVault(request.id).get
      // The same terms as a series' own auction.
      held.auction shouldBe Seq(loan.face, 11000L, 8000L, 60L, 180L, if (vault == "dutch") Long.MaxValue else 100L, 0L)
      w.at(bond.maturity.toInt)
      w.cli(o, s"liquidate ${bond.box.id}")
      w.no(e, s"pull ${held.box.id}") should include("is on sale")
      w.works.exists(_.startsWith("pull")) shouldBe false
      w.at(w.now + 50)
      w.cli(o, s"buy-lot ${bond.asset}")
      w.works should contain(s"pull ${held.box.id}")
      w.cli(e, s"pull ${held.box.id}")
      held.held should be >= loan.debt
      val part = held.n / 4
      // ERG alone, or SigUSD beside an ERG box minimum: nothing worth an auction, so holders claim at once.
      held.state shouldBe Some(2.toByte)
      val l0 = w.balance(l, m)
      w.cli(l, s"claim-shares ${request.id} --amount $part")
      w.balance(l, m) - l0 should be >= loan.debt / 4 - fee
      w.cli(l, s"claim-shares ${request.id}")
      w.balance(l, m) - l0 should be >= loan.debt - 2 * fee
      w.as(e).shareVaults() shouldBe empty
    }
  }

  for (m <- Market.withOracle) property(s"$m Dutch shares of a bond nobody bought out: a batcher pulls it at 110%, and the vault sells the rest in parts, down to 80%") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(m)
      val (l, e, o) = (lender(ctx), executor(ctx), other(ctx))
      val bond = loan.bond(w, loan.foreign)
      val request = w.cli(l, s"fractionalize ${bond.asset} --vault dutch").head
      w.cli(e, s"mint-shares ${request.id}")
      def held: StdShareVault = w.as(e).shareVault(request.id).get
      w.at(bond.maturity.toInt)
      w.runBatch() // starts the sale
      w.cli(o, s"buy-lot ${bond.asset} --percent 10")
      w.unsold(bond.asset, early = 1)
      w.works.exists(_.startsWith("pull")) shouldBe false
      w.unsold(bond.asset)
      w.works should contain(s"pull ${held.box.id}")
      w.runBatch().map(_._2) shouldBe Seq(true)
      held.state shouldBe Some(1.toByte)
      val cash = held.held
      (held.left, held.heldAtStart, held.auctionStart) shouldBe ((SalePricing.Whole, cash, w.now.toLong))
      val missing = loan.debt - cash
      held.price(w.now) shouldBe missing
      // Half of it now, by the shares' own id, which does not change.
      w.prints(o, "sales") should include(s"buy-lot ${request.id}")
      val o0 = w.balance(o, m)
      w.cli(o, s"buy-lot ${request.id} --percent 50")
      o0 - w.balance(o, m) should be >= missing / 2
      held.state shouldBe Some(1.toByte)
      w.no(l, s"claim-shares ${request.id} --amount 5") should include("claims wait for it")
      // The rest at the floor: 80/110 of half.
      w.at(w.now + 100)
      val (left, before) = (held.held, w.balance(o, m))
      w.cli(o, s"buy-lot ${request.id}")
      held.state shouldBe Some(2.toByte)
      held.assets.filterNot(t => m.token.contains(t.id)) shouldBe empty
      BigInt(held.held - left) * 220 should be >= BigInt(missing) * 80
      (before - w.balance(o, m)) should be <= missing / 2 * 80 / 110 + 2 * MinBox
      w.cli(l, s"claim-shares ${request.id}")
      w.as(e).shareVaults() shouldBe empty
    }
  }

  property("Selective shares after an unfinished sale: the floor held in cash sells only an NFT, whole, and the rest is paid in kind") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(Market.Erg)
      val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
      w.fund(b, erg("1"), Token(nft, 1L))
      val bond = loan.bond(w, s"--collateral-erg 5 --collateral-token $nft:1 --collateral-token $collateralToken:900")
      val request = w.cli(l, s"fractionalize ${bond.asset}").head
      w.cli(e, s"mint-shares ${request.id}")
      def held: StdShareVault = w.as(e).shareVault(request.id).get
      w.at(bond.maturity.toInt)
      w.cli(e, s"liquidate ${bond.box.id}")
      w.at(w.now + 92)
      w.cli(e, s"pull ${held.box.id}")
      held.state shouldBe Some(4.toByte)
      held.excess shouldBe true
      w.no(o, s"buy-lot ${request.id} --percent 50") should include("sells its items together")
      w.at(w.now + 60)
      // From 110% of the repayment, halved once.
      held.price(w.now) shouldBe erg("3.3")
      val o0 = w.nano(o)
      w.notes(o, s"buy-lot ${request.id}").exists(n => n.startsWith("stays in the vault") && n.contains(collateralToken.toString)) shouldBe true
      w.cli(o, s"buy-lot ${request.id}")
      o0 - w.nano(o) shouldBe erg("3.3") + fee
      w.tokens(o)(nft) shouldBe 1L
      held.state shouldBe Some(2.toByte)
      held.assets shouldBe Seq(Token(collateralToken, 900L))
    }
  }

  // ═══ LEND OFFERS AND SERIES ═══════════════════════════════════════════════

  for (m <- Market.withOracle) property(s"$m a lend offer funds a loan on the new rules, and refuses one it could be drained through") {
    withCtx { ctx =>
      val w = funded(ctx)
      val loan = Loan(m)
      val (b, e, o) = (borrower(ctx), executor(ctx), other(ctx))
      def offer(reserve: String, fees: Int = 2) = w.cli(o, s"create-offer --market $m --capital ${loan.s.money(20)} ${if (loan.s.erg) "" else s"--fees $fees"} " +
        s"--yield 0.01 --collateral-floor 130 --oracle-age 60 --max-blocks 5000 --fee-reserve $reserve").head
      val good = offer("0.05")
      def order(ratio: Int) = w.cli(b, loan.order(w, if (loan.s.erg) "--collateral-erg 9" else "--collateral-erg 450",
        s"--liquidation oracle --ratio $ratio --oracle-age 60 --no-fill-guard --allow-liquidatable")).head
      // At 160% of its own it could be put on sale in the block that makes it.
      w.no(e, s"match-offer ${good.id} --order ${order(160).id}") should include("under its own 160% ratio")
      // The limit on the reserve stays at 5% though the charge is 10%.
      val padded = offer(if (loan.s.erg) "0.31" else "16", fees = 100)
      w.no(e, s"match-offer ${padded.id} --order ${order(150).id}") should include("worth more than 5% of its")
      w.cli(e, s"match-offer ${good.id} --order ${order(150).id}")
      w.as(e).bonds().loneElement.repayment shouldBe loan.face
    }
  }

  for (m <- Market.withOracle) property(s"$m the same request has the same outcome for its borrower, filled by a person or by a series") {
    withCtx { ctx =>
      val outcomes = for (series <- Seq(false, true)) yield {
        val w = funded(ctx)
        val s = Scene(m)
        val (b, l, e, o) = (borrower(ctx), lender(ctx), executor(ctx), other(ctx))
        val id = open(w, s)
        val before = w.pool(id).cash
        val maturity = w.pool(id).terms.maturity
        val back = Units.amount(s.raw(5) * 105 / 100, m).split(" ").head
        val order = w.cli(b, s.order(5, back, if (s.erg) 1 else 600, maturity, if (s.erg) s"--collateral-token $SigUsd:1700" else "")).head
        val bond = if (series) { w.cli(e, s"lend-series $id --order ${order.id}"); w.loans(id).loneElement.state.asInstanceOf[LivePosition].bond }
          else protocol.asBond(w.cli(l, s"fill-order ${order.id}")(1)).get
        val at0 = (w.nano(b), w.tokens(b).getOrElse(SigUsd, 0L))
        w.at(maturity.toInt)
        w.works should contain(s"liquidate ${bond.box.id}")
        w.cli(e, s"liquidate ${bond.box.id}")
        if (series) w.no(e, s"pull-slot ${w.loans(id).loneElement.slot.box.id}") should include("is on sale")
        w.at(maturity.toInt + 40)
        w.cli(o, s"buy-lot ${bond.asset} --percent 20")
        w.cli(o, s"buy-lot ${bond.asset}")
        if (series) {
          w.works.filter(_.startsWith("pull-slot")).loneElement
          w.cli(e, s"pull-slot ${w.loans(id).loneElement.slot.box.id}")
          w.loans(id).loneElement.state shouldBe CashPosition
          w.loans(id).loneElement.slot.held should be >= bond.repayment * 110 / 100 - (if (s.erg) MinBox else 0L)
          w.cli(e, s"sweep-series $id")
          w.pool(id).empty shouldBe true
          w.pool(id).cash should be > before
        }
        (w.nano(b) - at0._1, w.tokens(b).getOrElse(SigUsd, 0L) - at0._2)
      }
      outcomes.distinct.size shouldBe 1
    }
  }
}
