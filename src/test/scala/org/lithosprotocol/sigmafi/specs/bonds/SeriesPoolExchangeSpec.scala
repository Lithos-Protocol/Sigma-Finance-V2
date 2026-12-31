package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.app.NodeJson
import org.lithosprotocol.sigmafi.mutations.{Contract, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{SeriesPoolCompiler, SeriesPoolContracts}
import scala.io.Source

class SeriesPoolExchangeSpec extends SeriesPoolExchangeChecks(SeriesPoolContracts)

abstract class SeriesPoolExchangeChecks(compiler: SeriesPoolCompiler) extends SeriesPoolSuite(compiler) {
  import BondSpecBase._

  // Public ErgoDEX native-pair tree from box 730d34e5a5a74ad10dab2f5be7ec46968b5ad7643d7fecf297977955a3ab1690.
  // Synthetic AMM identity, liquidity and fee numerator. Only the pool script is reused.
  private lazy val amm = {
    val source = Source.fromResource("series-pools/ergodex-native.hex")
    try Contract(NodeJson.tree(source.mkString.trim)) finally source.close()
  }

  for (kind <- kinds) {
    property(s"$kind newly issued series units swap on an ERG/token AMM and redeem from the buyer's wallet") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val g = genesis(w)
        val mint = accepts(w.runner, g.tx())
        val units = output(mint, 0)
        val pool = output(mint, 1)
        val y = units.tokens.head.amount
        val x = 10000000000L
        val dx = 1000000000L
        val fee = 997
        val ids = Seq(Token(ErgoId.create("a1" * 32), 1L), Token(ErgoId.create("a2" * 32), Long.MaxValue - 1000000L))
        def pair(nano: Long, shares: Long): UTXO =
          UTXO(amm, nano, ids :+ Token(g.input.id, shares), Seq(org.ergoplatform.appkit.ErgoValue.of(fee)))

        val maker = lender(ctx)
        val seed = accepts(maker, buildAt(ctx, w.h + 1, Seq(units, funding(ctx, maker, 4, x * 2, ids)),
          Seq(pair(x, y)), maker.getAddress))
        val buyer = other(ctx)
        val dy = (BigInt(y) * fee * dx / (BigInt(x) * 1000 + fee * dx)).toLong
        def swap(out: Long) = buildAt(ctx, w.h + 2, Seq(output(seed, 0), funding(ctx, buyer, 5)),
          Seq(pair(x + dx, y - out), UTXO(otherTree(ctx), minBox, Seq(Token(g.input.id, out)))), buyer.getAddress)
        val trade = accepts(buyer, swap(dy))
        val bought = output(trade, 1)
        rejectsAtSigning(buyer, swap(dy + 1))
        bought.tokens shouldBe Seq(Token(g.input.id, dy))

        // The buyer sells half back before maturity. Only the AMM and wallet are spent.
        val sold = dy / 2
        val held = dy - sold
        val proceeds = (BigInt(x + dx) * fee * sold / (BigInt(y - dy) * 1000 + fee * sold)).toLong
        def sell(out: Long) = buildAt(ctx, w.h + 3, Seq(output(trade, 0), bought, funding(ctx, buyer, 6)),
          Seq(pair(x + dx - out, y - held), UTXO(otherTree(ctx), minBox + out, Seq(Token(g.input.id, held)))),
          buyer.getAddress)
        val wallet = output(accepts(buyer, sell(proceeds)), 1)
        rejectsAtSigning(buyer, sell(proceeds + 1))
        wallet.tokens shouldBe Seq(Token(g.input.id, held))
        wallet.value shouldBe minBox + proceeds

        val cash = (BigInt(w.seed) * held / y).toLong
        val nano = (BigInt(pool.value - minBox) * held / y).toLong
        val remaining = w.pool(w.seed - cash, y - held, id = g.input.id, marker = pool.tokens(1).id,
          nano = pool.value - nano)
        val payout = UTXO(otherTree(ctx), minBox + nano, w.currency(cash))
        val spend = at(op(pool, w.p.depositRedeem), 4, 0)
        def redeem(h: Int) = buildAt(ctx, h, Seq(spend, wallet), Seq(remaining, payout), buyer.getAddress)
        rejectsAtSigning(buyer, redeem(maturity - 1))
        val redeemed = output(accepts(buyer, redeem(maturity)), 1)
        redeemed.tokens shouldBe w.currency(cash)
        redeemed.value shouldBe minBox + nano
      }
    }
  }
}
