package org.lithosprotocol.sigmafi
package specs.app

import io.circe.Json
import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.app._
import org.lithosprotocol.sigmafi.mutations.{Contract, Token, UTXO}
import org.lithosprotocol.sigmafi.standard._
import org.scalatest.propspec.AnyPropSpec

/**
 * The warning that a loan's collateral would probably find no buyer at its maturity auction, from pool boxes as mainnet held
 * them on 29 December 2026. Loans are worth about 100 ERG with 150% collateral unless a case says otherwise.
 */
class AuctionCheckSpec extends AnyPropSpec with SeriesAppSupport {
  private val MayNotSell = "WARNING: This collateral may not sell at auction"
  private val Unchecked = "WARNING: Could not check whether this collateral would sell at auction"

  private def id(m: Market): ErgoId = m.token.get
  private val (rsn, lit, meow, hns) = (id(Market.Rsn), id(Market.Lit), id(Market.Meow), id(Market.Hns))
  private val Lp = 9000000000000000000L

  private def pool(tree: String, n: Int, fee: Int, x: Token, y: Token): UTXO =
    UTXO(Contract(NodeJson.tree(tree)), erg("1"), Seq(Token(nft(n), 1L), Token(nft(n + 100), Lp), x, y), Seq(ErgoValue.of(fee)))
  private def ergPool(tree: String, n: Int, fee: Int, value: Long, y: Token): UTXO =
    UTXO(Contract(NodeJson.tree(tree)), value, Seq(Token(nft(n), 1L), Token(nft(n + 100), Lp), y), Seq(ErgoValue.of(fee)))
  private def nft(n: Int): ErgoId = ErgoId.create(f"$n%064x")

  private val usdPool = ergPool(DexPools.ErgoDexErg, 1, 995, 160041016433276L, Token(SigUsd, 2447143L))
  private val rsnPool = ergPool(DexPools.ErgoDexErg, 2, 990, 186313133426837L, Token(rsn, 7462301126L))
  private val usdRsnPool = pool(DexPools.ErgoDexToken, 3, 990, Token(SigUsd, 466L), Token(rsn, 1245286L))
  private val meowPool = ergPool(DexPools.MewErg, 4, 9900, 23162959534154L, Token(meow, 564179194L))
  private val hnsPool = pool(DexPools.MewToken, 5, 9900, Token(meow, 193436907L), Token(hns, 925284271020L))
  private val ergoDex = Seq(usdPool, rsnPool, usdRsnPool)

  /** A LithosDex V1 pool: only its NFT matters, not its script. `x` is None beside ERG. */
  private def lithosDex(name: String, value: Long, x: Option[Token], y: Token, fees: Seq[Long], pending: Seq[Long]): UTXO =
    UTXO(Contract.SIGMA_TRUE, value, (Token(ErgoId.create(name), 1L) +: x.toSeq) ++ Seq(y, Token(nft(200), 999L)),
      Seq(ErgoValue.of(5L), longs(fees), longs(pending)))
  private def longs(values: Seq[Long]): ErgoValue[_] = Protocol.longsValue(values: _*)
  private val litPool = lithosDex("c0b21ac51481a5d242809d9b1e189a8baf3803fe347ca01833c1aeb380e6eb29", 2405505235128L, None,
    Token(lit, 870067308018231L), Seq(9985L, 15L, 15L), Seq(1000000000L, 1000000000L))
  private val litRsnPool = lithosDex("5495181954aa2c6766ea8e8ed7aeba6283469163660d962570fbf62d660d8fd0", 6300000000L,
    Some(Token(lit, 215204532486841L)), Token(rsn, 24419209L), Seq(9970L, 100L, 100L), Seq(1000000000L, 1000L))

  // About 100 ERG in each currency, before the 5%
  private val (usd100, rsn100, meow100, hns100) = (1529L, 4005242L, 2435694L, 11650000000L)
  private def half(n: Long): Long = n * 3 / 2

  private def world(ctx: BlockchainContext, pools: Seq[UTXO]): SeriesWorld = {
    val w = funded(ctx)
    Seq(borrower(ctx), lender(ctx), other(ctx)).foreach(p =>
      w.fund(p, erg("2000"), Seq(SigUsd, rsn, meow, hns, lit).map(Token(_, 1000000000000000L)): _*))
    pools.foreach(w.seed)
    w
  }
  private def said(p: Prepared): Seq[String] = p.notes.filter(_.contains("sell at auction"))

  /** What the borrower is told when posting and the lender when filling, both signed. */
  private def told(w: SeriesWorld, m: Market, owed: Long, collateralErg: Long, collateral: Token*): Seq[String] = {
    val (b, l) = (borrower(w.ctx), lender(w.ctx))
    val order = w.as(b).createOrder(loan(m, owed, owed, collateralErg, collateral)(w))
    val posted = w.run(b, order).getOutputsToSpend.get(0).getId.toString
    val fill = w.as(l).fillOrder(posted, reserve)
    w.run(l, fill)
    withClue("both sides: ")(said(fill) shouldBe said(order))
    said(order)
  }

  property("collateral that one transaction can sell draws no warning") {
    withCtx { ctx =>
      val w = world(ctx, ergoDex ++ Seq(meowPool, hnsPool))
      val thin = erg("0.01")
      Seq[(String, Market, Long, Long, Seq[Token])](
        ("ERG by SigUSD", Market.Erg, erg("100"), thin, Seq(Token(SigUsd, half(usd100)))),
        ("ERG by RSN", Market.Erg, erg("100"), thin, Seq(Token(rsn, half(rsn100)))),
        ("SigUSD by ERG", Market.SigUsd, usd100, erg("150"), Seq.empty),
        ("ERG by HNS, two swaps", Market.Erg, erg("100"), thin, Seq(Token(hns, half(hns100)))),
        ("MEOW by RSN", Market.Meow, meow100, thin, Seq(Token(rsn, half(rsn100)))),
        ("RSN by MEOW", Market.Rsn, rsn100, thin, Seq(Token(meow, half(meow100)))),
        ("HNS by ERG, two swaps", Market.Hns, hns100, erg("150"), Seq.empty),
        ("HNS by RSN, three swaps", Market.Hns, hns100, thin, Seq(Token(rsn, half(rsn100)))),
        ("HNS by MEOW, directly", Market.Hns, hns100, thin, Seq(Token(meow, half(meow100)))),
        ("a worthless token beside a good one", Market.Erg, erg("100"), thin, Seq(Token(collateralToken, 5L), Token(rsn, half(rsn100))))
      ).foreach { case (name, m, owed, nano, tokens) => withClue(s"$name: ")(told(w, m, owed, nano, tokens: _*) shouldBe empty) }
    }
  }

  property("collateral that no one transaction can sell for the debt draws the exact warning, on both sides") {
    withCtx { ctx =>
      val thin = erg("0.01")
      val w = world(ctx, ergoDex)
      Seq[(String, Market, Long, Long, Seq[Token])](
        ("SigUSD by RSN: two pools that must stand first, and a direct one too shallow", Market.SigUsd, usd100, thin, Seq(Token(rsn, half(rsn100)))),
        ("RSN by SigUSD", Market.Rsn, rsn100, thin, Seq(Token(SigUsd, half(usd100)))),
        ("a token with no pool", Market.Erg, erg("100"), thin, Seq(Token(collateralToken, 100L))),
        ("a loan too large for its pool", Market.Rsn, 5000000000L, erg("1900"), Seq(Token(SigUsd, 1000000L))),
        ("worth less than the debt", Market.Erg, erg("100"), thin, Seq(Token(rsn, rsn100)))
      ).foreach { case (name, m, owed, nano, tokens) => withClue(s"$name: ")(told(w, m, owed, nano, tokens: _*) shouldBe Seq(MayNotSell)) }
      // 96,000 of the pool's 160,041 ERG is all that 150% of 160,000 ERG in SigUSD would bring
      val deep = Token(SigUsd, half(2447143L))
      val check = new AuctionCheck(DexPools.shared(w.seed(usdPool)).toSeq)
      check.sells(Market.Erg, erg("160000"), thin, Seq(deep), reserve) shouldBe false
      check.sells(Market.Erg, erg("80000"), thin, Seq(deep), reserve) shouldBe true
    }
  }

  property("collateral that needs no buyer draws no warning, whatever the pools, and they are not read") {
    withCtx { ctx =>
      val w = world(ctx, Seq.empty)
      told(w, Market.Rsn, 1000L, erg("0.01"), Token(rsn, 1050L)) shouldBe empty
      told(w, Market.Erg, erg("10"), erg("10.5"), Token(collateralToken, 1L)) shouldBe empty
      told(w, Market.Erg, erg("10"), erg("5")) shouldBe empty
      told(w, Market.Rsn, 1000L, Protocol.MinBox, Token(rsn, 900L)) shouldBe empty
      // One unit short of the debt, beside something to sell
      w.seed(usdPool)
      told(w, Market.Rsn, 1000L, erg("0.01"), Token(rsn, 1049L), Token(collateralToken, 1L)) shouldBe Seq(MayNotSell)
    }
  }

  property("a failed pool read says so in the exact words, and the order, the fill and the purchase still go through") {
    withCtx { ctx =>
      val w = world(ctx, ergoDex)
      def blind(p: ErgoProver): StandardApp = new StandardApp(ctx, new FakeNode(w.chain, p) {
        override def unspentByErgoTree(treeHex: String): Seq[Json] = throw NodeError(503, "/blockchain/box/unspent/byErgoTree", "busy")
      }, AppSettings(), _ => (), protocol)
      val (b, l, o) = (borrower(ctx), lender(ctx), other(ctx))
      val order = blind(b).createOrder(loan(Market.Erg, erg("10"), erg("10"), erg("0.01"), Seq(Token(rsn, half(rsn100))))(w))
      said(order) shouldBe Seq(Unchecked)
      val posted = w.run(b, order).getOutputsToSpend.get(0).getId.toString
      val fill = blind(l).fillOrder(posted, reserve)
      said(fill) shouldBe Seq(Unchecked)
      w.run(l, fill)
      val ask = w.cli(l, s"sell $posted --amount 1 --price 9").head
      val buy = blind(o).buy(ask.id.toString, None)
      said(buy) shouldBe Seq(Unchecked)
      w.run(o, buy)
      w.tokens(o)(ErgoId.create(posted)) shouldBe 1L
    }
  }

  property("a node that lists no pools at all, as one without the index does, is a failed read") {
    withCtx { ctx =>
      told(world(ctx, Seq.empty), Market.Erg, erg("10"), erg("0.01"), Token(rsn, half(rsn100))) shouldBe Seq(Unchecked)
    }
  }

  property("buying a bond unit or its shares from an ask warns, and says nothing where the collateral sells") {
    withCtx { ctx =>
      val w = world(ctx, ergoDex)
      val (b, l, o, x) = (borrower(ctx), lender(ctx), other(ctx), executor(ctx))
      def bond(tokens: Token*): StdBond = w.liveBond(loan(Market.Erg, erg("10"), erg("10"), erg("0.01"), tokens)(w), l)
      def offered(token: ErgoId, n: Long): Seq[String] = {
        val ask = w.cli(l, s"sell $token --amount $n --price 5").head
        w.notes(o, s"buy ${ask.id}").filter(_.contains("sell at auction"))
      }
      offered(bond(Token(rsn, rsn100)).asset, 1L) shouldBe empty
      offered(bond(Token(collateralToken, 100L)).asset, 1L) shouldBe Seq(MayNotSell)
      val split = bond(Token(collateralToken, 99L))
      val request = w.cli(l, s"fractionalize ${split.asset} --auction-opening 120 --auction-floor 90").head
      w.cli(x, s"mint-shares ${request.id}")
      offered(request.id, 50000000L) shouldBe Seq(MayNotSell)
      // Neither a series unit nor any other token names one bond
      offered(collateralToken, 1L) shouldBe empty
    }
  }

  property("LithosDex V1 pools count, one to a transaction, and a direct pool sells what two of them could not") {
    withCtx { ctx =>
      val thin = erg("0.02")
      val lit10 = 3617000000000L // about 10 ERG
      val rsn10 = rsn100 / 10
      told(world(ctx, Seq(litPool)), Market.Erg, erg("10"), thin, Token(lit, half(lit10))) shouldBe empty
      told(world(ctx, Seq(litPool)), Market.Lit, lit10, erg("15")) shouldBe empty
      told(world(ctx, Seq(litPool, rsnPool)), Market.Lit, lit10, thin, Token(rsn, half(rsn10))) shouldBe Seq(MayNotSell)
      told(world(ctx, Seq(litPool, rsnPool, litRsnPool)), Market.Lit, lit10, thin, Token(rsn, half(rsn10))) shouldBe empty
      told(world(ctx, Seq(litPool, usdPool)), Market.Lit, lit10, thin, Token(SigUsd, half(usd100 / 10))) shouldBe Seq(MayNotSell)
    }
  }

  property("a batcher has to be left its margin: the fee reserve and the collateral's ERG count toward it") {
    val direct = new AuctionCheck(Seq(DexPool("a", Some(rsn), meow, 1000000000L, 1000000000L, 990L, 1000L, first = true)))
    def sells(nano: Long, fees: Long): Boolean = direct.sells(Market.Meow, 1000L, nano, Seq(Token(rsn, 2000L)), fees)
    sells(1000000L, 12000000L) shouldBe true
    sells(1000000L, 11999999L) shouldBe false
    val erg1 = new AuctionCheck(Seq(DexPool("b", None, rsn, 1000000000000L, 1000000000L, 990L, 1000L, first = true)))
    val got = (BigInt(990L * 1000000L) * 1000000000000L / (1000000000L * 1000L + 990L * 1000000L)).toLong
    def lent(repayment: Long, onHand: Long): Boolean = erg1.sells(Market.Erg, repayment, onHand, Seq(Token(rsn, 1000000L)), 0L)
    lent(1000000000L, 1050000000L + 11000000L - got) shouldBe true
    lent(1000000000L, 1050000000L + 11000000L - got - 1L) shouldBe false
  }

  property("a swap's cost is the least input that buys the amount, in every kind of pool and both ways") {
    withCtx { ctx =>
      val w = new World(ctx)
      val pools = (ergoDex ++ Seq(meowPool, hnsPool)).map(u => DexPools.shared(w.seed(u)).get) ++
        DexPools.LithosDex.flatMap { case (nft, x, y) => Seq(litPool, litRsnPool).flatMap(u => DexPools.lithosDex(w.seed(u), nft, x, y)) } :+
        DexPool("steep", Some(rsn), lit, 5000000L, 7000000L, 9000L, 10000L, first = true, sideX = 6000L, sideY = 1L) :+
        DexPool("steep ERG", None, lit, 50000000L, 7000000L, 9000L, 10000L, first = true, sideX = 6000L, sideY = 1L)
      pools.size shouldBe 9
      for (p <- pools; (paid, other) <- Seq((p.x, p.heldY), (Option(p.y), p.heldX - 10000001L)); part <- Seq(1000000L, 9973L, 7L, 2L)) {
        val want = (BigInt(other) / part).max(1)
        val cost = p.cost(paid, want).get
        withClue(s"${p.id} $want for $cost: ") {
          p.out(paid, cost).exists(_ >= want) shouldBe true
          p.out(paid, cost - 1).forall(_ < want) shouldBe true
        }
      }
    }
  }

  property("a box is a pool only with a single NFT, its contract's tokens and a possible fee") {
    withCtx { ctx =>
      val w = new World(ctx)
      def read(u: UTXO): Option[DexPool] = DexPools.shared(w.seed(u))
      read(rsnPool).map(p => (p.x, p.y, p.heldX, p.heldY, p.first)) shouldBe Some((None, rsn, 186313133426837L, 7462301126L, true))
      read(hnsPool).map(p => (p.x, p.y, p.heldX, p.heldY, p.first)) shouldBe Some((Some(meow), hns, 193436907L, 925284271020L, false))
      read(rsnPool.copy(tokens = Token(nft(2), 2L) +: rsnPool.tokens.tail)) shouldBe None
      read(rsnPool.copy(tokens = rsnPool.tokens :+ Token(lit, 1L))) shouldBe None
      read(rsnPool.copy(tokens = rsnPool.tokens.take(2))) shouldBe None
      Seq[ErgoValue[_]](ErgoValue.of(1001), ErgoValue.of(0), ErgoValue.of(990L)).foreach(fee => read(rsnPool.copy(registers = Seq(fee))) shouldBe None)
      read(rsnPool.copy(registers = Seq.empty)) shouldBe None
      read(rsnPool.copy(contract = Contract.SIGMA_TRUE)) shouldBe None
      val (nftId, x, y) = DexPools.LithosDex.head
      def v1(u: UTXO): Option[DexPool] = DexPools.lithosDex(w.seed(u), nftId, x, y)
      v1(litPool).map(p => (p.heldX, p.heldY)) shouldBe Some((2404505235128L, 870066308018231L))
      v1(litRsnPool) shouldBe None
      v1(litPool.copy(registers = litPool.registers.take(2))) shouldBe None
      v1(litPool.copy(tokens = litPool.tokens.updated(1, Token(rsn, 5L)))) shouldBe None
    }
  }

  property("an ERG pool keeps its box minimum, and a pool never gives up a whole side") {
    val p = DexPool("a", None, rsn, 1000000000L, 1000L, 1000L, 1000L, first = true)
    p.out(Some(rsn), 1000000000L) shouldBe None
    p.cost(Some(rsn), 990000000L) shouldBe None
    p.cost(Some(rsn), 989999999L) should not be empty
    p.cost(None, 1000L) shouldBe None
    p.out(None, 0L) shouldBe None
  }
}
