package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}

/**
 * Checks of the series contracts that another contract, or the wallet that balances a transaction, would also catch.
 * Each script is run alone on a transaction it accepts and on the same one with a single thing wrong, so the refusal
 * can only be its own. SeriesLithosOrderSpec does the same for the protected order.
 */
class SeriesChecksSpec extends SeriesSuite {
  import BondSpecBase._
  import ZcStandardSpecBase.SigUSD

  private def yes(what: String, tx: UnsignedTransaction, input: Int): Unit = withClue(s"$what: ")(scriptAllows(tx, input) shouldBe true)
  private def no(what: String, tx: UnsignedTransaction, input: Int): Unit = withClue(s"$what: ")(scriptAllows(tx, input) shouldBe false)

  // ═══ POOL MINT ════════════════════════════════════════════════════════════

  /** The mint of `w`'s request after `edit`, with its units renamed to the edited box. `foreign` is brought by the runner. */
  private def mint(w: World, edit: UTXO => UTXO = identity, issue: UTXO => UTXO = identity, pool: UTXO => UTXO = identity,
                   extra: ErgoId => Seq[UTXO] = _ => Nil, foreign: Seq[Token] = Nil, seed: Long = -1L): UnsignedTransaction = {
    val g = genesis(w, seed)
    val in = inputAt(edit(g.input.toUTXO), w.ctx, 0)
    def renamed(u: UTXO): UTXO = u.setTokens(u.tokens.map(t => if (t.id == g.input.id) Token(in.id, t.amount) else t): _*)
    buildAt(w.ctx, w.ctx.getHeight + 1, Seq(in, funding(w.ctx, w.runner, 9, slack, foreign)),
      Seq(issue(renamed(g.issue)), pool(renamed(g.initial))) ++ extra(in.id), w.runner.getAddress)
  }
  /** The request's R8: the mint fee, the ERG reserve and the terms. */
  private def config(w: World, fee: Long = batchingFee, reserve: Long = -1L): ErgoValue[_] =
    longsValue(Seq(fee, if (reserve >= 0L) reserve else if (w.erg) 0L else w.buffer) ++ w.terms: _*)

  for (kind <- kinds) property(s"$kind mint: the request holds exactly what it promises, and all of it reaches the pool or its creator") {
    withCtx { ctx =>
      val w = World(ctx, kind)
      yes("as posted", mint(w), 0)
      yes("the runner brings more", mint(w, foreign = Seq(Token(stableToken, 5L))), 0)
      no("a token the request does not account for", mint(w, edit = _.addToken(Token(stableToken, 1L))), 0)
      no("a foreign token in the pool", mint(w, pool = _.addToken(Token(stableToken, 1L)), foreign = Seq(Token(stableToken, 1L))), 0)
      val cut = batchingFee - minFee
      yes("the smallest fee", mint(w, edit = _.subValue(cut).withRegNum(8, config(w, minFee))), 0)
      no("a smaller fee", mint(w, edit = _.subValue(cut + 1L).withRegNum(8, config(w, minFee - 1L))), 0)
      if (w.erg) no("an ERG reserve beside an ERG seed", mint(w, edit = _.withRegNum(8, config(w, reserve = 1L))), 0)
      else {
        // The reserve plus the fee and one box minimum is the request's whole value, so nothing is left to the runner.
        no("more ERG than it promises", mint(w, edit = _.addValue(1L)), 0)
        def reserve(n: Long) = mint(w, edit = _.setValue(batchingFee + minBox + n).withRegNum(8, config(w, reserve = n)))
        yes("the smallest ERG reserve", reserve(minBox), 0)
        no("a smaller ERG reserve", reserve(minBox - 1L), 0)
        val fake = Token(stableToken, w.seed)
        no("a seed in another token", mint(w, edit = r => r.setTokens(r.tokens.head, fake), pool = p => p.setTokens(p.tokens.init :+ fake: _*)), 0)
      }
    }
  }

  for (kind <- kinds) property(s"$kind mint: the units, their name and the creator are the request's, and nobody but the creator cancels") {
    withCtx { ctx =>
      val w = World(ctx, kind)
      no("a unit kept back from the creator", mint(w, issue = i => i.setTokens(i.tokens.head - 1L),
        extra = id => Seq(UTXO(otherTree(ctx), minBox, Seq(Token(id, 1L))))), 0)
      no("an underfunded issue", mint(w, issue = _.setValue(minBox - 1L)), 0)
      no("a fourth metadata item", mint(w, edit = _.withRegNum(9, textsValue("ZC Pooled Bond Series", "Series LP", if (w.erg) "9" else "8", "more"))), 0)
      no("bytes after the four hashes", mint(w, edit = r => r.withRegNum(7, bytesValue(r.parseCollReg[Byte](3).toArray :+ 0.toByte))), 0)
      // The largest supply leaves the pool its majority of units.
      val most = maxShares / w.units
      yes("the largest seed", mint(w, seed = most), 0)
      no("a larger seed", mint(w, seed = most + 1L), 0)
      // A request that names the mint itself as creator is not its own consent.
      val self = inputAt(genesis(w).input.toUTXO.withRegNum(7, bytesValue(w.c.mint.hashedPropBytes ++ w.rules().bytes)), ctx, 0)
      no("a request that is its own creator", buildAt(ctx, w.h, Seq(self, funding(ctx, w.runner, 9)),
        Seq(UTXO(contractOf(w.runner), minBox)), w.runner.getAddress), 0)
    }
  }

  for (kind <- kinds) property(s"$kind mint: the terms' upper bounds, each at its edge") {
    withCtx { ctx =>
      def terms(edit: Vector[Long] => Vector[Long]): UnsignedTransaction = mint(World(ctx, kind, edit))
      def edge(term: Int, last: Long): Unit = {
        yes(s"term $term = $last", terms(_.updated(term, last)), 0)
        no(s"term $term = ${last + 1L}", terms(_.updated(term, last + 1L)), 0)
      }
      edge(2, Int.MaxValue.toLong)
      edge(5, 1000000L)
      edge(8, 100000L)
      // The shortest loan must fit between the cutoff and maturity.
      edge(1, maturity.toLong - World(ctx, kind).cutoff)
      // A kink at 100% would divide by zero in the curve.
      yes("kink at 99.99%", terms(_.updated(9, 9999L).updated(12, 10000L)), 0)
      no("kink at 100%", terms(_.updated(9, 10000L).updated(12, 10000L)), 0)
    }
  }

  // ═══ POOL INTENT ══════════════════════════════════════════════════════════

  for (kind <- kinds) property(s"$kind intent: it is spent only beside its own series' pool, holding only what it says") {
    withCtx { ctx =>
      val w = World(ctx, kind)
      def used(order: InputUTXO, pool: InputUTXO = w.poolIn()): UnsignedTransaction = buildAt(ctx, w.h,
        Seq(pool, order, funding(ctx, w.runner, 9)), Seq(UTXO(contractOf(w.runner), minBox)), w.runner.getAddress)
      def edited(order: InputUTXO, edit: UTXO => UTXO): InputUTXO = inputAt(edit(order.toUTXO), ctx, 2)
      def named(values: Long*): UTXO => UTXO = _.withRegNum(6, longsValue(values: _*))
      val later = maturity.toLong
      for ((what, action) <- Seq("deposit" -> 0L, "redemption" -> 1L, "early redemption" -> 2L)) withClue(s"$what: ") {
        val order = w.intent(action, minBox, 2)
        val good = Seq(action, 1L, minFee, later)
        yes("as posted", used(order), 1)
        val pool = w.pool()
        no("a pool under another script", used(order, w.poolIn(pool.setContract(otherTree(ctx)))), 1)
        no("another series' pool", used(order, w.poolIn(w.pool(id = otherBondAsset))), 1)
        no("a token it does not name", used(edited(order, _.addToken(Token(stableToken, 1L)))), 1)
        if (order.tokens.nonEmpty) no("another token in place of its own", used(edited(order, _.setTokens(Token(stableToken, minBox)))), 1)
        no("five terms", used(edited(order, named(good :+ 0L: _*))), 1)
        no("a smaller fee", used(edited(order, named(good.updated(2, minFee - 1L): _*))), 1)
        no("a negative minimum", used(edited(order, named(good.updated(1, -1L): _*))), 1)
        no("an unknown action", used(edited(order, named(good.updated(0, 3L): _*))), 1)
        val spare = order.value - minBox
        yes("the largest fee it can pay", used(edited(w.intent(1L, 5L, 2), named(1L, 1L, minFee, later))), 1)
        no("a fee into its box minimum", used(edited(order, named(good.updated(2, spare + 1L): _*))), 1)
        // From its expiry on it goes back whole.
        def refund(tokens: Seq[Token]) = buildAt(ctx, maturity + 5000, Seq(at(order, 0, 0), funding(ctx, w.runner, 9)),
          Seq(tagged(lenderTree(ctx), order.value - minFee, order.id, tokens)), w.runner.getAddress)
        yes("refunded", refund(order.tokens), 0)
        if (order.tokens.nonEmpty) no("refunded short of a token", refund(Seq(order.tokens.head - 1L)), 0)
        // An order that names its own script as owner is not its own consent.
        val self = edited(order, _.withRegNum(4, bytesValue(w.c.intent.hashedPropBytes)))
        no("its own owner", buildAt(ctx, w.h, Seq(self, funding(ctx, w.runner, 9)), Seq(UTXO(contractOf(w.runner), minBox)), w.runner.getAddress), 0)
      }
      if (w.erg) no("an ERG deposit of nothing", used(edited(w.intent(0L, minBox, 2), _.setValue(minFee + minBox))), 1)
    }
  }

  // ═══ BUY SECONDARY ════════════════════════════════════════════════════════

  /**
   * A purchase by a series whose collateral policy and pricing rule accept everything, so only the operation is left to
   * refuse. `order` is the box the bond claims to come from; the bond, the ask and the slot are named after it.
   */
  private def bought(w: World, order: UTXO => UTXO = identity, units: Long = 1L, start: Int = w0, height: Int = w0,
                     oracle: Flow => InputUTXO = oracleBox(_), pool: UTXO => UTXO = identity): UnsignedTransaction = {
    import w.ctx
    val l = Listing(w, w.terms(4))
    val (from, now) = (if (start == w0) w.h else start, if (height == w0) w.h else height)
    val origin = inputAt(order(l.f.order), ctx, 0)
    val bond = inputAt(l.f.bond.setTokens(Token(origin.id, 2L) +: l.f.collateral: _*).withRegNum(4, bytesValue(origin.id.getBytes)), ctx, 31)
    val ask = at(inputAt(l.raw.toUTXO.setTokens(Token(origin.id, units)), ctx, 2), 0, 0)
    val in = w.poolIn(w.pool(policy = alwaysTrue(ctx)))
    val base = w.purchase(in, w.c.buySecondary, alwaysTrue(ctx)).withCtxVar(4, bytesValue(origin.bytes))
    val spend = Seq(2 -> 1, 3 -> 0, 5 -> 1, 6 -> 2, 7 -> 0).foldLeft(base) { case (b, (k, v)) => at(b, k, v) }
    val slot = w.slotFor(l.f, in, l.price, from, primary = false).setTokens(Token(origin.id, 1L), Token(markerId, 1L))
    buildAt(ctx, now, Seq(spend, ask, funding(ctx, w.runner, 9)), Seq(l.payout.withRegNum(4, bytesValue(ask.id.getBytes)), slot,
      pool(w.bought(in, l.f.data.head, l.price, from, w.costOf(l.price, primary = false)))), w.runner.getAddress, Seq(bond, oracle(l.f)))
  }
  private val w0 = -1

  for (kind <- kinds) property(s"$kind secondary: only a standard order vouches for a bond, whatever the series' own rules accept") {
    withCtx { ctx =>
      val w = World(ctx, kind, otherPricing = Some(alwaysTrue(ctx)))
      yes("a fixed order's bond", bought(w), 0)
      yes("a priced order's bond", bought(w, order = _.setContract(w.zc.pricedOrder)), 0)
      // Anyone can spend a box under their own script, mint its id and put two units under the bond's script.
      no("a bond from any other box", bought(w, order = _.setContract(otherTree(ctx))), 0)
      no("two units for sale", bought(w, units = 2L), 0)
      no("a slot stamped in the future", bought(w, start = w.h + 1), 0)
      val short = World(ctx, kind, _.updated(1, maturity.toLong - w.h), Some(alwaysTrue(ctx)))
      yes("the shortest term left", bought(short), 0)
      no("one block less", bought(short, height = w.h + 1), 0)
      if (!w.erg) no("currency beyond the price", bought(w, pool = p => p.setTokens(p.tokens.init :+ (p.tokens.last - 1L): _*)), 0)
    }
  }

  for (kind <- kinds) property(s"$kind secondary: the lending cap and the reserve cover hold under any pricing rule and policy") {
    withCtx { ctx =>
      def under(term: Int, v: Long) = bought(World(ctx, kind, _.updated(term, v), Some(alwaysTrue(ctx))))
      // 30% of the series is lent by this purchase, a little more in ERG once its fees are paid.
      yes("under the cap", under(12, 3100L), 0)
      no("over the cap", under(12, 2900L), 0)
      yes("a floor over the debt and the reserve", under(5, 13000L), 0)
      no("a floor that leaves the reserve out", under(5, 10500L), 0)
    }
  }

  property("secondary: a SigUSD series reads its costs from one fresh, genuine oracle, whatever its policy reads") {
    withCtx { ctx =>
      val w = World(ctx, TokenBond, otherPricing = Some(alwaysTrue(ctx)))
      def read(oracle: Flow => InputUTXO) = bought(w, oracle = oracle)
      yes("as old as it may be", read(f => oracleBox(f, created = w.h - 30)), 0)
      no("one block older", read(f => oracleBox(f, created = w.h - 31)), 0)
      no("from the future", read(f => oracleBox(f, created = w.h + 1)), 0)
      no("another token", read(f => oracleBox(f, nft = otherBondAsset)), 0)
      no("two of the NFT", read(f => oracleBox(f, amount = 2L)), 0)
      yes("epoch 0", read(f => oracleBox(f, epoch = 0)), 0)
      no("a negative epoch", read(f => oracleBox(f, epoch = -1)), 0)
    }
  }

  // ═══ DEPOSITS AND REDEMPTIONS ═════════════════════════════════════════════

  for (kind <- kinds) property(s"$kind a batched deposit: the units go to the depositor, and the pool gives and takes no more than the batch") {
    withCtx { ctx =>
      val w = World(ctx, kind)
      val pool = w.poolIn()
      val amount = if (w.erg) 100000000L else 10L
      val units = w.sharesFor(pool, amount, w.h)
      val cost = w.contribution(pool, units)
      def deposit(out: UTXO => UTXO = identity, next: UTXO => UTXO = identity): UnsignedTransaction = {
        val order = w.intent(0L, amount, 2, spare = cost)
        val after = pool.toUTXO.addValue(if (w.erg) amount else cost)
          .setTokens((Seq(pool.tokens.head - units, pool.tokens(1)) ++ w.currency(w.cash(pool) + amount)): _*)
        buildAt(ctx, w.h, Seq(at(at(op(pool, w.c.depositRedeem), 4, 1), 5, w.h), order, funding(ctx, w.runner, 9, slack, Seq(Token(stableToken, units)))),
          Seq(out(tagged(lenderTree(ctx), minBox, order.id, Seq(Token(lpId, units)))), next(after)), w.runner.getAddress)
      }
      yes("as priced", deposit(), 0)
      no("paid in a worthless token", deposit(out = _.setTokens(Token(stableToken, units))), 0)
      no("one unit more leaves the pool", deposit(next = p => p.setTokens((p.tokens.head - 1L) +: p.tokens.tail: _*)), 0)
      if (!w.erg) no("one nanoERG less joins it", deposit(next = _.subValue(1L)), 0)
    }
  }

  /** Redeems `orders` from `in` at maturity, paying each its part; `less` nanoERG and `lessTokens` more leave with the runner. */
  private def redeemed(w: World, in: InputUTXO, orders: Seq[InputUTXO], height: Int = maturity, less: Long = 0L,
                       lessTokens: Long = 0L, own: Seq[Token] = Nil): UnsignedTransaction = {
    import w.ctx
    def part(x: Long, u: Long): Long = (BigInt(x) * u / w.supply(in)).toLong
    val parts = orders.map(_.tokens.head.amount)
    val nano = parts.map(part(in.value - minBox, _))
    val tokens = parts.map(u => if (w.erg) 0L else part(w.cash(in), u))
    val outs = orders.indices.map(i => tagged(lenderTree(ctx), nano(i) + orders(i).value - orders(i).parseCollReg[Long](2)(2), orders(i).id, w.currency(tokens(i))))
    val next = in.toUTXO.subValue(nano.sum + less).setTokens((Seq(in.tokens.head + parts.sum, in.tokens(1)) ++
      (if (w.erg) Nil else w.currency(w.cash(in) - tokens.sum - lessTokens))): _*)
    buildAt(ctx, height, (at(op(in, w.c.depositRedeem), 4, orders.size) +: orders) :+ funding(ctx, w.runner, 9, slack, own), outs :+ next, w.runner.getAddress)
  }

  for (kind <- kinds) property(s"$kind a batched redemption: the pool checks every order itself, not trusting the order's own script") {
    withCtx { ctx =>
      val w = World(ctx, kind)
      val pool = w.poolIn()
      val units = w.supply(pool) / 4
      def order(edit: UTXO => UTXO): InputUTXO = inputAt(edit(w.intent(1L, units, 2).toUTXO), ctx, 2)
      def named(values: Long*): UTXO => UTXO = _.withRegNum(6, longsValue(values: _*))
      val later = maturity + 5000L
      yes("as posted", redeemed(w, pool, Seq(order(identity))), 0)
      yes("in the last block before its expiry", redeemed(w, pool, Seq(order(named(1L, 1L, minFee, maturity + 1L)))), 0)
      no("at its expiry", redeemed(w, pool, Seq(order(named(1L, 1L, minFee, maturity.toLong)))), 0)
      no("a deposit order", redeemed(w, pool, Seq(order(named(0L, 1L, minFee, later)))), 0)
      no("an unknown action", redeemed(w, pool, Seq(order(named(3L, 1L, minFee, later)))), 0)
      no("five terms", redeemed(w, pool, Seq(order(named(1L, 1L, minFee, later, 0L)))), 0)
      no("a negative minimum", redeemed(w, pool, Seq(order(named(1L, -1L, minFee, later)))), 0)
      no("a smaller fee", redeemed(w, pool, Seq(order(named(1L, 1L, minFee - 1L, later)))), 0)
      no("a fee into the order's box minimum", redeemed(w, pool, Seq(order(named(1L, 1L, minFee + 1L, later)))), 0)
      // The runner's own units cover what the pool counts, and the order's owner would be paid for a worthless token.
      no("an order holding another token", redeemed(w, pool, Seq(order(_.setTokens(Token(stableToken, units)))), own = Seq(Token(lpId, units))), 0)
    }
  }

  for (kind <- kinds) property(s"$kind redemptions: what rounding leaves stays in the pool, and the last units close it for good") {
    withCtx { ctx =>
      val w = World(ctx, kind)
      // A pool whose cash does not divide evenly, and two equal orders whose floors together lose one unit of it.
      val odd = w.poolIn(w.pool(w.seed + 7L))
      def lost(x: Long, u: Long): Boolean = BigInt(x) * 2 * u / w.supply(odd) > 2 * (BigInt(x) * u / w.supply(odd))
      val from = w.supply(odd) / 4
      def pair(x: Long): Seq[InputUTXO] = {
        val u = Iterator.iterate(from)(_ + 1L).take(100000).find(lost(x, _)).get
        Seq(w.intent(1L, u, 2), w.intent(1L, u, 3))
      }
      yes("two orders", redeemed(w, odd, pair(odd.value - minBox)), 0)
      no("the lost nanoERG taken", redeemed(w, odd, pair(odd.value - minBox), less = 1L), 0)
      if (!w.erg) {
        yes("two orders, by currency", redeemed(w, odd, pair(w.cash(odd))), 0)
        no("the lost currency taken", redeemed(w, odd, pair(w.cash(odd)), lessTokens = 1L), 0)
      }

      val pool = w.poolIn()
      val all = w.supply(pool)
      def direct(u: Long) = buildAt(ctx, maturity, Seq(at(op(pool, w.c.depositRedeem), 4, 0), funding(ctx, w.runner, 9, slack, Seq(Token(lpId, all)))),
        Seq(pool.toUTXO.subValue((BigInt(pool.value - minBox) * u / all).toLong).setTokens((Seq(pool.tokens.head + u, pool.tokens(1)) ++
          (if (w.erg) Nil else w.currency(w.cash(pool) - (BigInt(w.cash(pool)) * u / all).toLong))): _*)), w.runner.getAddress)
      yes("all units but one", direct(all - 1L), 0)
      no("every unit, leaving an empty pool behind", direct(all), 0)
      no("no units at all", direct(0L), 0)
      def closed(kept: Long) = buildAt(ctx, maturity, Seq(op(pool, w.c.depositRedeem), funding(ctx, w.runner, 9, slack, Seq(Token(lpId, all)))),
        Seq(UTXO(contractOf(w.runner), pool.value, pool.tokens.drop(2))), w.runner.getAddress,
        burn = Seq(Token(lpId, issued - kept), Token(markerId, Long.MaxValue)))
      yes("closed", closed(0L), 0)
      no("closed with a unit left alive", closed(1L), 0)
    }
  }
}
