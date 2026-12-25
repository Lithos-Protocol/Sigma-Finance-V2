package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{Market => StdMarket, StandardPins}
import org.scalatest.propspec.AnyPropSpec
import sigma.Coll
import sigma.ast.SCollection.SByteArray

/** The contracts of the markets without an oracle: which token each is compiled for, and that no other will do. */
class ZcTokenMarketSpec extends AnyPropSpec with ZcStandardSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase.{compiled => standard}

  private val markets = StdMarket.all.filterNot(_.hasOracle)

  /** Written out again, so a slip in one list shows. Names and decimals as the issuing boxes have them. */
  private val expected = Seq(
    ("RSN", 3, "8b08cdd5449a9592a9e79711d7d79249d7a03c535d17efaee83e216e80a44c4b"),
    ("LIT", 9, "c1980d829988229516430a47a5eca376060b6ce859616db0936e78ab25cb6de7"),
    ("CYPX", 4, "01dce8a5632d19799950ff90bca3b5d0ca3ebfa8aaafd06f0cc6dd1e97150e7f"),
    ("SigRSV", 0, "003bd19d0187117f130b62e1bcab0939929ff5c7709f843c5c4dd158949285d0"),
    ("rsBTC", 8, "7a51950e5f548549ec1aa63ffdc38279505b11e7e803d01bcf8347e0123c88b0"),
    ("rsFIRO", 8, "581d7df25808881b2b8b9b4e03e2f637c46a94f74a69a5da36434125bacb4e08"),
    ("rsADA", 6, "e023c5f382b6e96fbd878f6811aac73345489032157ad5affb84aefd4956c297"),
    ("HNS", 6, "edaa0362f492cbb7c284a76d1bab12ff3468061e00b73db4a3f2cebc5aec77b3"),
    ("MEOW", 2, "d4f0192622b440afc09711aa0545eacd04d78ad3f8a063523f451e10d3d0e6ef"),
    ("QUACKS", 6, "089990451bb430f05a85f4ef3bcb6ebf852b3d6ee68d86d78658b9ccef20074f"))

  property("the ten markets have their tokens' ids and decimals, and only ERG and SigUSD have an oracle") {
    markets.map(m => (m.name, m.decimals, m.token.get.toString)) shouldBe expected
    StdMarket.withOracle shouldBe Seq(StdMarket.Erg, StdMarket.SigUsd)
    StdMarket.all.map(_.token).distinct.size shouldBe 12
    StdMarket.all.map(_.name.toLowerCase).distinct.size shouldBe 12
    StdMarket.all.foreach { m =>
      StdMarket.named(m.name.toLowerCase) shouldBe Some(m)
      StdMarket.of(m.token) shouldBe Some(m)
    }
  }

  property("each market's four trees pin its own token and bond, share SigUSD's templates, and nothing else is compiled for it") {
    withCtx { ctx =>
      val s = standard(ctx)
      def pins(holder: Contract, bytes: Array[Byte]): Boolean = holder.ergoTree.constants.exists(c =>
        c.tpe == SByteArray && c.value.asInstanceOf[Coll[Byte]].toArray.sameElements(bytes))
      val base = s.loan(StdMarket.SigUsd)
      markets.foreach { m =>
        withClue(s"$m: ") {
          val c = s.loan(m)
          Seq(c.bond -> base.bond, c.order -> base.order, c.saleOrder -> base.saleOrder, c.dutchMint -> base.dutchMint).foreach { case (mine, usd) =>
            pins(mine, m.tokenBytes) shouldBe true
            pins(mine, StdMarket.SigUsd.tokenBytes) shouldBe false
            mine.ergoTree.template.toSeq shouldBe usd.ergoTree.template.toSeq
          }
          pins(c.order, c.bond.hashedPropBytes) shouldBe true
          pins(c.bond, s.vault.hashedPropBytes) shouldBe true
          pins(c.dutchMint, c.bond.hashedPropBytes) shouldBe true
          pins(c.dutchMint, s.dutchVault.hashedPropBytes) shouldBe true
        }
      }
      val entries = StandardPins.load.entries
      entries.map(_.contract.ergoTreeHex).distinct.size shouldBe entries.size
      markets.foreach(m => entries.filter(_.market.contains(m)).map(_.name) shouldBe Seq("Bond", "Order", "SaleOrder", "DutchAuctionMint"))
    }
  }

  // ═══ ONE TOKEN PER MARKET ═════════════════════════════════════════════════

  /** The base's SigUSD flow moved to market `m`; `lent` is what the order names as principal. */
  private def flowIn(ctx: BlockchainContext, m: StdMarket, lent: StdMarket, bondIn: StdMarket): Flow = {
    val s = standard(ctx)
    val principal = Seq(Token(lent.token.get, 600L))
    val f = flow(ctx, TokenBond, principalAssets = principal)
    val in = inputAt(f.order.setContract(s.loan(m).order), ctx, 0)
    f.copy(orderIn = in, unit = f.unit.setTokens(Token(in.id, 1L)),
      bond = f.bond.setContract(s.loan(bondIn).bond).setTokens(Token(in.id, 2L) +: f.collateral: _*).withRegNum(4, bytesValue(in.id.getBytes)),
      principal = f.principal.withRegNum(4, bytesValue(in.id.getBytes)))
  }

  property("an order lends only its market's token, and makes only its market's bond") {
    withCtx { ctx =>
      markets.zip(markets.tail :+ StdMarket.SigUsd).foreach { case (m, another) =>
        withClue(s"$m, $another: ") {
          val f = flowIn(ctx, m, m, m)
          accepts(f.holder, standardFillTx(f))
          val foreignToken = flowIn(ctx, m, another, m)
          rejectsAtSigning(foreignToken.holder, standardFillTx(foreignToken))
          val foreignBond = flowIn(ctx, m, m, another)
          rejectsAtSigning(foreignBond.holder, standardFillTx(foreignBond))
        }
      }
    }
  }

  property("a bond is repaid only in its market's token, in full, before maturity") {
    withCtx { ctx =>
      markets.zip(markets.tail :+ StdMarket.SigUsd).foreach { case (m, another) =>
        withClue(s"$m, $another: ") {
          val f = flowIn(ctx, m, m, m)
          val bond = repayInput(spendOutput(filled(f), 1))
          def tx(paid: Seq[Token], height: Int = -1) = standardRepayTx(f, bond, height = height, funds = Seq(Token(m.token.get, 700L), Token(another.token.get, 700L)),
            settle = vaultBox(f, bond.id, minBox + f.fee, paid, 0.toByte))
          accepts(f.owner, tx(Seq(Token(m.token.get, 700L))))
          rejectsAtSigning(f.owner, tx(Seq(Token(another.token.get, 700L))))
          rejectsAtSigning(f.owner, tx(Seq(Token(m.token.get, 699L))))
          rejectsAtSigning(f.owner, tx(Seq(Token(m.token.get, 700L)), f.maturity.toInt))
        }
      }
    }
  }

  property("a share mint takes only a bond of its own market, and makes only a vault that auctions for its token") {
    withCtx { ctx =>
      val s = standard(ctx)
      markets.zip(markets.tail :+ StdMarket.SigUsd).foreach { case (m, another) =>
        withClue(s"$m, $another: ") {
          val fill = filled(flowIn(ctx, m, m, m))
          val (unit, bond) = (spendOutput(fill, 0), spendOutput(fill, 1))
          val asset = bond.tokens.head.id
          def tx(mint: StdMarket, currency: StdMarket, repayment: Long = 700L) = {
            val request = inputAt(UTXO(s.loan(mint).dutchMint, 2 * minBox + 4000000L, Seq(Token(asset, 1L)),
              eip4() ++ Seq(bytesValue(hashOf(lenderTree(ctx))), longsValue(1000L, 2000000L, 2000000L, 12000L, 9000L, 100L, 200L, 100L),
                textsValue("n", "d", "0"))), ctx, 0).withCtxVar(0.toByte, ErgoValue.of(0))
            val text = Seq("n", "d", "0").map(t => bytesValue(t.getBytes("UTF-8")))
            val shares = UTXO(lenderTree(ctx), minBox, Seq(Token(request.id, 1000L)), text)
            val vault = UTXO(s.dutchVault, minBox + 2000000L, Seq(Token(request.id, 1001L), Token(asset, 1L)),
              Seq(bytesValue(asset.getBytes), longsValue(1000L, 1000L, 2000000L), ErgoValue.of(0.toByte),
                longsValue(repayment, 12000L, 9000L, 100L, 200L, 100L, 0L), bytesValue(currency.tokenBytes)))
            build(ctx, Seq(request, funding(ctx, executor(ctx), 9)), Seq(shares, vault), executor(ctx).getAddress, Seq(bond))
          }
          unit.tokens.head shouldBe Token(asset, 1L)
          accepts(executor(ctx), tx(m, m))
          rejectsAtSigning(executor(ctx), tx(another, another))
          rejectsAtSigning(executor(ctx), tx(m, another))
          rejectsAtSigning(executor(ctx), tx(m, StdMarket.Erg))
          rejectsAtSigning(executor(ctx), tx(m, m, 699L))
        }
      }
    }
  }

  property("an ask is paid only in its market's token, at its price") {
    withCtx { ctx =>
      val forSale = originOrderId
      markets.zip(markets.tail :+ StdMarket.SigUsd).foreach { case (m, another) =>
        withClue(s"$m, $another: ") {
          val ask: InputUTXO = inputAt(UTXO(standard(ctx).loan(m).saleOrder, minBox, Seq(Token(new org.ergoplatform.sdk.ErgoId(forSale), 1L)),
            Seq(bytesValue(hashOf(otherTree(ctx))), longsValue(5L, 1L, 1L, ctx.getHeight + 100L))), ctx, 0).withCtxVar(0.toByte, ErgoValue.of(0))
          def tx(paid: Token) = buildAt(ctx, ctx.getHeight + 1, Seq(ask, funding(ctx, executor(ctx), 9, slack,
            Seq(Token(m.token.get, 10L), Token(another.token.get, 10L)))),
            Seq(UTXO(otherTree(ctx), minBox, Seq(paid), Seq(bytesValue(ask.id.getBytes), ErgoValue.of(1L)))), executor(ctx).getAddress)
          accepts(executor(ctx), tx(Token(m.token.get, 5L)))
          rejectsAtSigning(executor(ctx), tx(Token(m.token.get, 4L)))
          rejectsAtSigning(executor(ctx), tx(Token(another.token.get, 5L)))
        }
      }
    }
  }
}
