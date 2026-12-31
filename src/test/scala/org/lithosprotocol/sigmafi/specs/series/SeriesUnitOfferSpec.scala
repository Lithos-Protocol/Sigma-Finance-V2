package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}

/**
 * Lend offers buying units of a series pool: ZC_Standard_LendOffer with ZC_Series_UnitClaim. Accepted purchases are signed
 * whole, from an ordinary sale order. Refusals run the offer's script alone, on a transaction it accepts with one thing wrong.
 */
class SeriesUnitOfferSpec extends SeriesSuite {
  import BondSpecBase._
  import ZcStandardSpecBase.{OracleNFT, SigUSD}

  private val RentAge = 1051200

  /** One loan of the pool: the slot that holds its unit, and its bond. */
  private case class Loan(slot: InputUTXO, bond: InputUTXO, price: Long) {
    def terms: Seq[Long] = slot.parseCollReg[Long](4).toArray.toSeq
    def face: Long = terms.head
    def asset: ErgoId = bond.tokens.head.id
  }

  private def yes(what: String, tx: UnsignedTransaction): Unit = withClue(s"$what: ")(scriptAllows(tx, 1) shouldBe true)
  private def no(what: String, tx: UnsignedTransaction): Unit = withClue(s"$what: ")(scriptAllows(tx, 1) shouldBe false)
  private def signed(id: ErgoId): BigInt = BigInt(id.getBytes)
  private def byAsset(ls: Seq[Loan]): Seq[Loan] = ls.sortBy(l => signed(l.asset))
  private def byBox(ls: Seq[InputUTXO]): Seq[InputUTXO] = ls.sortBy(b => signed(b.id))

  /** A minted series with `n` open loans, all bought at the world's height, and offers and asks around it. */
  private case class Book(w: World, n: Int, twins: Boolean = false) {
    import w.{ctx, erg, zc, c, terms => t}
    val minting: InputUTXO = genesis(w).input
    val lp: ErgoId = minting.id
    val marker: ErgoId = minting.tokens.head.id
    val supply: Long = w.seed * w.units
    val held: UTXO = w.pool(id = lp, marker = marker)
    val loans: Seq[Loan] = byAsset((0 until n).map(i => loan(i, if (twins) 0L else i.toLong)))

    def loan(i: Int, more: Long): Loan = {
      val face = (if (erg) repaymentErg else 700L) + more
      val f = moveFill(w.order(face = face, collateralValue = 30L * Parameters.OneErg + i), w.h)
      val slot = w.slotFor(f, inputAt(held, ctx, 1), w.basicPrice, w.h, primary = true)
      Loan(inputAt(slot, ctx, 100 + i), inputAt(f.bond, ctx, 400 + i), w.basicPrice)
    }
    /** The pool counting `ls`, with `cash` of its currency and `nano` ERG when it lends SigUSD. */
    def poolBox(ls: Seq[Loan] = loans, cash: Long = w.seed, nano: Long = 2000000000L): UTXO =
      w.pool(cash, supply, Seq(ls.size.toLong, ls.map(_.face).sum, ls.map(_.price).sum, ls.map(_.terms(10)).sum, ls.map(_.terms(11)).sum),
        nano, id = lp, marker = marker)

    /** What ZC_Series_UnitClaim's documentation says the units repay, the pool holding `cash`. */
    def claimOf(counted: Seq[Loan], cash: Long = w.seed): Long =
      cash + counted.map(l => l.face + (if (erg) l.terms(11) + 2 * minBox else 0L)).sum

    /** Enough for every unit. */
    val tokenCapital: Long = 60000L + 1000L * n
    /** The offer's R5. SigUSD capital and budgets fit any purchase here. */
    val offerTerms: Vector[Long] = Vector(0L, 1L, 1000000L, batchingFee, t(4), 13000L, maturity + 10000L, 1L, 30L, 0L, 0L) ++
      (if (erg) Nil else Seq(tokenCapital, 10L * Parameters.OneErg - minBox - batchingFee, 100L, 1000000000L))
    def offerBox(terms: Seq[Long] = offerTerms, rules: Array[Byte] = offerRules(zc.policy, c.unitClaim)): UTXO =
      UTXO(zc.offer, if (erg) (300L + 10L * n) * Parameters.OneErg else 10L * Parameters.OneErg, if (erg) Nil else Seq(Token(SigUSD, tokenCapital)),
        Seq(bytesValue(hashOf(lenderTree(ctx))), longsValue(terms: _*), bytesValue(rules), longsValue(), textsValue(), bytesValue(Array.emptyByteArray)))

    /** The most a yield of nothing pays for `units` of a claim on `repayment`. */
    def fair(repayment: Long, units: Long = supply): Long =
      (BigInt(repayment) * units / supply).toLong - (if (erg) batchingFee else 0L)
    def oracle(height: Int, price: Long = w.rate, epoch: Int = 1, created: Int = -1, nft: ErgoId = OracleNFT): InputUTXO =
      inputAt(UTXO(Contract.SIGMA_TRUE, minBox, Seq(Token(nft, 1L)), Seq(ErgoValue.of(price), ErgoValue.of(epoch)),
        Some(if (created < 0) height else created)), ctx, 20)

    /**
     * An offer at input 1 buying `units` for `paid` from a sale order of `listed` units at input 0. Data inputs: the pool, the
     * oracle, the counted slots, their bonds, the other slots. Outputs: payout, delivery, offer, and what is left of the ask.
     * `later` moves the pool's dates and everything around it on by that many blocks, as renewals do.
     */
    def buy(counted: Seq[Loan] = loans, others: Seq[InputUTXO] = Nil, pool: UTXO = poolBox(), claim: Long = -1L, paid: Long = -1L,
            units: Long = supply, listed: Long = -1L, height: Int = w.cutoff, later: Int = 0, price: InputUTXO = null, offer: UTXO = offerBox(),
            request: Array[Byte] = minting.bytes, size: Option[Int] = None, longs: Seq[Long] => Seq[Long] = identity, rule: Contract = c.unitClaim,
            slots: Seq[InputUTXO] => Seq[InputUTXO] = identity, bonds: Seq[InputUTXO] => Seq[InputUTXO] = identity,
            delivery: UTXO => UTXO = identity, next: UTXO => UTXO = identity, payout: UTXO => UTXO = identity,
            sold: ErgoId = lp): UnsignedTransaction = {
      val now = height + later
      val dates = pool.parseCollReg[Long](1).toArray.toSeq
      val dated = if (later == 0) pool else pool.withRegNum(5, longsValue(dates.updated(2, dates(2) + later).updated(6, dates(6) + later): _*))
      val whole = if (claim < 0L) claimOf(counted) else claim
      val cost = if (paid < 0L) fair(whole, units) else paid
      val amount = if (listed < 0L) units else listed
      val ask = inputAt(UTXO(zc.saleOrder, 3 * minBox, Seq(Token(sold, amount)), Seq(bytesValue(hashOf(otherTree(ctx))),
        longsValue(cost, units, 1L, maturity + 10000L + later))), ctx, 2)
      val lender = if (later == 0) offer else offer.withRegNum(5, longsValue(offer.parseCollReg[Long](1).toArray.toSeq.updated(6, maturity + 10000L + later): _*))
      val lent = inputAt(lender, ctx, 1)
      val fee = if (erg) offer.parseCollReg[Long](1)(3) else (BigInt(offerTerms(14)) * cost / offerTerms(11)).toLong
      val spent = offerSuccessor(lender, lent.id).subValue(fee + minBox + (if (erg) cost else minBox))
      val left = if (erg) spent else spent.setTokens((if (cost == tokenCapital) Nil else Seq(Token(SigUSD, tokenCapital - cost))): _*)
      val rest = if (amount == units) None else Some(ask.toUTXO.setTokens(Token(sold, amount - units)).withRegNum(6, bytesValue(ask.id.getBytes)))
      val spend = Seq(0 -> 2, 2 -> 0, 3 -> 0, 5 -> 1, 7 -> 0, 9 -> size.getOrElse(counted.size))
        .foldLeft(lent) { case (b, (id, v)) => at(b, id, v) }.withCtxVar(1, liqVar(rule)).withCtxVar(4, bytesValue(request))
        .withCtxVar(8, longsValue(longs(Seq(whole, supply, maturity.toLong + later)): _*))
      val paidTo = UTXO(otherTree(ctx), if (erg) cost else minBox, w.currency(cost), Seq(bytesValue(ask.id.getBytes), ErgoValue.of(units)))
      val delivered = UTXO(lenderTree(ctx), minBox, Seq(Token(sold, units)), Seq(emptyBytes, emptyBytes, emptyBytes, bytesValue(lent.id.getBytes)))
      buildAt(ctx, now, Seq(rest.foldLeft(at(ask, 0, 0))((a, _) => at(a, 1, 3)), spend, funding(ctx, w.runner, 9, slack, w.currency(5L))),
        Seq(payout(paidTo), delivery(delivered), next(left)) ++ rest, w.runner.getAddress,
        dataInputs = Seq(inputAt(dated, ctx, 50), Option(price).getOrElse(oracle(now))) ++ slots(counted.map(_.slot)) ++
          bonds(counted.map(_.bond)) ++ others)
    }
  }
  private def book(kind: Kind, n: Int, edit: World => World = identity, twins: Boolean = false)(f: Book => Unit): Unit =
    withCtx(ctx => f(Book(edit(World(ctx, kind, sellable)), n, twins)))
  /** The auction an offer asks of a pool, which leaves nothing to choose but its prices: the mint allows no longer one. */
  private val sellable: Vector[Long] => Vector[Long] = _.updated(18, 60L).updated(19, 90L).updated(20, 90L)
  private def also(edit: Vector[Long] => Vector[Long]): World => World = w => w.copy(edit = w.edit andThen edit)
  /** A pool with nothing left to refill, so its SigUSD counts in full. */
  private val full: World => World = w => if (w.erg) w else also(_.updated(25, 0L))(w)

  // ═══ PURCHASES ════════════════════════════════════════════════════════════

  for (kind <- kinds) property(s"$kind units: an offer buys all or part of an ordinary ask at its own yield, and the units reach its owner") {
    book(kind, 3) { b =>
      import b._
      val tx = accepts(w.runner, buy())
      val delivered = output(tx, 1)
      (delivered.input.getErgoTree, delivered.tokens) shouldBe ((lenderTree(w.ctx).ergoTree, Seq(Token(lp, supply))))
      output(tx, 2).input.getErgoTree shouldBe w.zc.offer.ergoTree
      accepts(w.runner, buy(units = supply / 4, listed = supply / 2))
      // Again from the continuation the first purchase left.
      accepts(w.runner, buy(offer = output(tx, 2).toUTXO.setValue(offerBox().value).setTokens(offerBox().tokens: _*)))
      accepts(w.runner, buy(counted = Nil, pool = poolBox(Nil)))
      // The yield test is exact for a part of the units, and at the longest term an offer allows.
      val left = maturity - w.cutoff
      val part = supply / 3
      val paid = fair(claimOf(loans), part) * 9 / 10
      val cost = BigInt(paid) + (if (w.erg) batchingFee else 0L)
      val most = ((BigInt(claimOf(loans)) * part - cost * supply) * yearBps / (cost * supply * left)).toLong
      def at(bps: Long) = buy(units = part, paid = paid, offer = offerBox(offerTerms.updated(0, bps).updated(2, left.toLong)))
      yes("the highest yield", at(most))
      no("a basis point more", at(most + 1L))
      no("a term over the offer's", buy(offer = offerBox(offerTerms.updated(2, left - 1L))))
    }
  }

  for (kind <- kinds) property(s"$kind units: the offer's shell holds for units as it does for shares") {
    book(kind, 1) { b =>
      import b._
      yes("as built", buy())
      no("to someone else", buy(delivery = _.setContract(otherTree(w.ctx))))
      no("without the offer's tag", buy(delivery = _.withRegNum(7, bytesValue(lp.getBytes))))
      no("fewer units than the payout names", buy(paid = fair(claimOf(loans)) * 9 / 10, delivery = d => d.setTokens(Token(lp, supply - 1L))))
      no("a payout to another script", buy(payout = _.setContract(lenderTree(w.ctx))))
      no("a changed rule in the continuation", buy(next = o => o.withRegNum(6, bytesValue(offerRules(w.zc.policy) ++ o.parseCollReg[Byte](2).drop(64)))))
      no("a changed policy in the continuation", buy(next = o => o.withRegNum(6, bytesValue(o.parseCollReg[Byte](2).updated(0, 7.toByte)))))
      no("a nanoERG more taken", buy(next = _.subValue(1L)))
      // Shares-only and delivery terms do not touch units: they go straight to the owner.
      val minted = offerBox().withRegNum(7, longsValue(1000L, minFee, minFee)).withRegNum(8, textsValue("a", "b", "2")).withRegNum(9, bytesValue(lp.getBytes))
      yes("an offer that turns bond units into shares", buy(offer = minted))
    }
  }

  for (kind <- kinds) property(s"$kind units: only an offer that names the rule buys them, and only by that rule") {
    book(kind, 1) { b =>
      import b._
      no("units not allowed", buy(offer = offerBox(rules = offerRules(w.zc.policy))))
      no("the policy in the rule's place", buy(rule = w.zc.policy))
      val open = alwaysTrue(w.ctx)
      no("a rule the offer does not name", buy(rule = open))
      no("the offer's policy run on units", buy(rule = open, offer = offerBox(rules = offerRules(open, w.c.unitClaim))))
      yes("whatever rule its lender named", buy(rule = open, offer = offerBox(rules = offerRules(w.zc.policy, open))))
      no("a rule alone in R6", buy(offer = offerBox(rules = w.c.unitClaim.hashedValueBytes)))
    }
  }

  // ═══ THE POOL ═════════════════════════════════════════════════════════════

  for (kind <- kinds) property(s"$kind units: only the genuine pool of a standard series counts") {
    book(kind, 1, full) { b =>
      import b._
      val own = poolBox()
      no("a token that is not the pool's", buy(sold = ZcStandardSpecBase.SigUSD))
      no("a pool under another script", buy(pool = own.setContract(otherTree(w.ctx))))
      // Units bought up to all in circulation, so that the price stays in reach of the yield test.
      def keeps(units: Long) = buy(pool = own.setTokens(Token(lp, units) +: own.tokens.tail: _*), units = maxShares, listed = maxShares,
        longs = _.updated(1, issued - units), paid = fair(claimOf(loans)) * 99 / 100)
      yes("a bare majority of the units in the pool", keeps(maxShares + 1L))
      no("half of them", keeps(maxShares))
      no("another slot token than the request's", buy(pool = own.setTokens(own.tokens.updated(1, Token(markerId, own.tokens(1).amount)): _*),
        slots = _.map(s => inputAt(s.toUTXO.setTokens(s.tokens.head, Token(markerId, 1L)), w.ctx, 90))))
      val terms = own.parseCollReg[Long](1).toArray.toSeq
      Seq(0, 1, 3, 5, 16, 21, 28).foreach(i => no(s"another term $i", buy(pool = own.withRegNum(5, longsValue(terms.updated(i, terms(i) + 1L): _*)))))
      yes("other dates, as after a renewal", buy(pool = own.withRegNum(5, longsValue(terms.updated(22, 5L).updated(29, 5L): _*))))
      val pins = own.parseCollReg[Byte](2)
      (0 until 5).foreach(i => no(s"another rule or tree, pin $i", buy(pool = own.withRegNum(6, bytesValue(pins.updated(32 * i, (pins(32 * i) ^ 1).toByte))))))

      // The request, whose bytes hash to the unit id. Another request makes another unit token.
      def minted(edit: UTXO => UTXO, later: Int = 0): UnsignedTransaction = {
        val r = inputAt(edit(minting.toUTXO), w.ctx, 0)
        buy(request = r.bytes, sold = r.id, pool = own.setTokens(Token(r.id, own.tokens.head.amount) +: own.tokens.tail: _*).setCreationHeight(w.cutoff + 2), later = later)
      }
      yes("a request like it", minted(_.addValue(1L)))
      no("units no series mint made", minted(_.setContract(otherTree(w.ctx))))
      no("another request's bytes", buy(request = inputAt(minting.toUTXO.addValue(1L), w.ctx, 0).bytes))
      // Some four years of renewals on.
      val on = RentAge
      yes("a request a block under the storage-rent age", minted(_.setCreationHeight(w.cutoff + 1), on))
      no("a request at the storage-rent age", minted(_.setCreationHeight(w.cutoff), on))
      val young = inputAt(minting.toUTXO.setCreationHeight(w.cutoff + 1), w.ctx, 0)
      def agedPool(made: Int) = buy(request = young.bytes, sold = young.id, later = on,
        pool = own.setTokens(Token(young.id, own.tokens.head.amount) +: own.tokens.tail: _*).setCreationHeight(made))
      yes("a pool a block under the storage-rent age", agedPool(w.cutoff + 1))
      no("a pool at the storage-rent age", agedPool(w.cutoff))
    }
  }

  for (kind <- kinds) property(s"$kind units: from the deposit cutoff to maturity, whatever terms the lender set") {
    book(kind, 1, full) { b =>
      import b._
      no("before the cutoff", buy(height = w.cutoff - 1))
      yes("at the cutoff", buy(height = w.cutoff))
      yes("a block before maturity", buy(height = maturity - 1))
      val open = offerBox(offerTerms.updated(1, -100L))
      no("at maturity", buy(height = maturity, offer = open))
      no("after it", buy(height = maturity + 5, offer = open))
      no("before the cutoff, by a later maturity in the claim", buy(longs = _.updated(2, maturity + 1L)))
      no("an earlier maturity in the claim", buy(longs = _.updated(2, maturity - 1L)))
    }
  }

  // The pool lends on after the purchase. One person could otherwise mint a pool, sell its units to offers, borrow it empty,
  // default, and buy the collateral back for a nanoERG (audit of 27 December 2026, U1).
  for (kind <- kinds) property(s"$kind units: only a pool whose own terms protect its later loans is bought from") {
    // Over the least the mint allows, so that one under it can be tried.
    val reserve = 2 * batchingFee
    def pool(edit: Vector[Long] => Vector[Long], offer: Vector[Long] => Vector[Long] = identity): Boolean = {
      var bought = false
      withCtx { ctx =>
        val b = Book(also(t => edit(t.updated(4, reserve)))(full(World(ctx, kind, sellable))), 0)
        accepts(b.w.runner, genesis(b.w).tx()) // The mint allows every one of these pools.
        // The offer's own terms stay, whatever the pool's are.
        bought = scriptAllows(b.buy(offer = b.offerBox(offer(b.offerTerms.updated(4, reserve)))), 1)
      }
      bought
    }
    pool(identity) shouldBe true
    val limits = Seq((4, reserve, "reserve"), (5, 13000L, "collateral floor"), (8, 30L, "oracle age"), (16, 11000L, "opening price"),
      (17, 8000L, "floor price"), (18, 60L, "halving"), (19, 90L, "hold"), (20, 90L, "fallback"))
    limits.foreach { case (i, least, name) =>
      withClue(s"$name at its limit: ")(pool(_.updated(i, least)) shouldBe true)
      withClue(s"$name under it: ")(pool(_.updated(i, least - 1L)) shouldBe false)
    }
    // A slower fall within the same hold is as good.
    pool(_.updated(18, 90L)) shouldBe true
    // The pool lends on prices this old itself, however old a price the offer takes.
    pool(_.updated(8, 720L)) shouldBe true
    pool(_.updated(8, 721L)) shouldBe false
    // The first three follow the offer. The auction's limits hold for every offer.
    pool(_.updated(5, 12999L), _.updated(5, 12999L)) shouldBe true
    pool(_.updated(8, 29L), _.updated(8, 29L)) shouldBe true
    pool(_.updated(4, reserve - 1L), _.updated(4, reserve - 1L)) shouldBe true
    pool(_.updated(16, 0L).updated(17, 0L), _.updated(5, 1L).updated(8, 1L).updated(4, 1L)) shouldBe false

    // The highest value the mint takes for each term, too: an auction nobody can afford protects as little as one that gives the
    // lot away (audit of 30 December 2026, F1). The rest make a pool dear, slow or strict, and lose its holders nothing.
    val gap = { val t = withCtx(ctx => World(ctx, kind).terms); t(2) - t(6) }
    val refused = Seq((16, 11001L, "opening"), (16, 1000000L, "opening"), (8, 100000L, "oracle age"))
    refused.foreach { case (i, most, name) => withClue(s"$name of $most: ")(pool(_.updated(i, most)) shouldBe false) }
    withClue("opening and floor at 100 times the loan: ")(pool(_.updated(16, 1000000L).updated(17, 1000000L)) shouldBe false)
    Seq((17, 11000L, "floor"), (18, 90L, "halving"), (1, gap, "shortest loan"), (3, 1000000000L, "fill fee"), (4, 1000000000L, "reserve"), (5, 1000000L, "collateral floor"),
      (7, Long.MaxValue, "smallest loan"), (11, 1000000L, "highest rate"), (12, 10000L, "lending cap"), (13, Long.MaxValue, "smallest deposit"), (14, 1000000000L, "pull fee"),
      (15, 1000000000L, "sweep fee"), (21, 30L, "tokens"), (23, 1000000000000L, "loan charge"), (24, 5000L, "liquidation charge"))
      .foreach { case (i, most, name) => withClue(s"$name of $most: ")(pool(_.updated(i, most)) shouldBe true) }
  }

  // Whoever misses the window of a renewing pool stays for a cycle, whose length the seller chose (fresh audit, F1).
  for (kind <- kinds) property(s"$kind units: a pool that renews must fit one more cycle in the lender's longest term") {
    book(kind, 0, w => also(t => t.updated(27, 2 * (t(2) - t(6))).updated(28, 720L))(full(w))) { b =>
      import b._
      val claim = claimOf(Nil) - (if (w.erg) w.terms(15) else 0L)
      val next = maturity + w.terms(27) - w.cutoff
      def longest(blocks: Long, height: Int = w.cutoff) = buy(claim = claim, height = height, offer = offerBox(offerTerms.updated(2, blocks)))
      yes("exactly", longest(next))
      no("a block over", longest(next - 1L))
      yes("a block later", longest(next - 1L, w.cutoff + 1))
      // The first maturity alone is well within it.
      no("the next maturity only", longest(maturity.toLong - w.cutoff))
    }
    book(kind, 0, full) { b =>
      import b._
      yes("one that ends needs only its maturity", buy(offer = offerBox(offerTerms.updated(2, maturity.toLong - w.cutoff))))
    }
  }

  for (kind <- kinds) property(s"$kind units: a pool that renews counts without the fee its window may cost, and then repays the claim") {
    book(kind, 0, w => also(t => t.updated(27, 2 * (t(2) - t(6))).updated(28, 720L))(full(w))) { b =>
      import b._
      accepts(w.runner, genesis(w).tx())
      val fee = if (w.erg) w.terms(15) else 0L
      val claim = claimOf(Nil) - fee
      yes("all but the fee", buy(claim = claim))
      no("one more", buy(claim = claim + 1L))
      // Whoever opens the window takes the whole fee before anybody redeems.
      val in = poolBox()
      val opened = output(accepts(w.runner, buildAt(w.ctx, maturity, Seq(at(op(inputAt(in, w.ctx, 0), w.c.renew), 4, 0), funding(w.ctx, w.runner, 9)),
        Seq(in.subValue(w.terms(15)).withRegNum(5, longsValue(w.terms.updated(29, maturity + 720L): _*))), w.runner.getAddress)), 0)
      w.cash(opened) shouldBe claim
    }
  }

  // ═══ THE CLAIM ════════════════════════════════════════════════════════════

  for (kind <- kinds) property(s"$kind units: the claim is the pool's cash and the loans counted, to the unit") {
    book(kind, 4, full) { b =>
      import b._
      val whole = claimOf(loans)
      yes("all of it", buy(claim = whole))
      no("one more", buy(claim = whole + 1L))
      yes("less of it", buy(claim = whole - 5L))
      no("fewer units in circulation", buy(longs = _.updated(1, supply - 1L)))
      no("more units in circulation", buy(longs = _.updated(1, supply + 1L)))
      // Loans left out count as nothing, and must still be shown.
      val (some, rest) = (loans.take(2), loans.drop(2))
      yes("two of four", buy(some, byBox(rest.map(_.slot))))
      no("two of four at more", buy(some, byBox(rest.map(_.slot)), claim = claimOf(some) + 1L))
      no("a loan not shown", buy(loans.take(3)))
      no("none shown", buy(Nil))
      yes("none counted", buy(Nil, byBox(loans.map(_.slot))))
      no("out of order", buy(some, byBox(rest.map(_.slot)).reverse))
      if (!w.erg) {
        yes("a pool with no SigUSD", buy(pool = poolBox(cash = 0L), claim = claimOf(loans, 0L)))
        no("its ERG named as SigUSD", buy(pool = poolBox(cash = 0L), claim = claimOf(loans, 1L)))
      }
    }
  }

  for (kind <- kinds) property(s"$kind units: no loan counts twice, and none stands in for another") {
    book(kind, 3, full) { b =>
      import b._
      val Seq(x, y, z) = loans
      no("one loan twice", buy(Seq(x, y, y)))
      no("counted in the wrong order", buy(Seq(y, x, z)))
      // A loan repaid and swept in this block is still readable, and its cash is in the pool. It cannot hide a bad one.
      val after = poolBox(Seq(x, y), cash = w.seed + z.face)
      val honest = claimOf(Seq(x), w.seed + z.face)
      yes("the swept pool, one loan bad", buy(Seq(x), Seq(y.slot), pool = after, claim = honest))
      no("the swept loan counted, the bad one missing", buy(byAsset(Seq(x, z)), pool = after, claim = honest))
      no("the swept loan counted, the bad one shown", buy(byAsset(Seq(x, z)), Seq(y.slot), pool = after, claim = honest))
      // Each total alone gives such a swap away.
      val t = y.terms
      Seq(0 -> "face", 1 -> "price", 10 -> "slope").foreach { case (i, name) =>
        val near = y.copy(slot = inputAt(y.slot.toUTXO.withRegNum(8, longsValue(t.updated(i, t(i) + 1L): _*)), w.ctx, 91))
        no(s"a loan that differs only in its $name", buy(Seq(x, near, z), claim = claimOf(loans) - 10L))
      }
      no("a pool that counts one more", buy(pool = poolBox().withRegNum(4, longsValue(poolBox().parseCollReg[Long](0).toArray.toSeq.updated(0, 4L): _*))))
      no("a pool that counts one less", buy(pool = poolBox().withRegNum(4, longsValue(poolBox().parseCollReg[Long](0).toArray.toSeq.updated(0, 2L): _*))))
      no("a negative count", buy(Nil, byBox(loans.map(_.slot)), size = Some(-1)))
    }
    // The slot shown for a loan left out must be the pool's own.
    book(kind, 2, full) { b =>
      import b._
      val foreign = inputAt(loans(1).slot.toUTXO.setTokens(loans(1).slot.tokens.head, Token(markerId, 1L)), w.ctx, 92)
      no("a hand-made slot shown", buy(loans.take(1), Seq(foreign)))
      no("a hand-made slot counted", buy(Seq(loans.head, loans(1).copy(slot = foreign))))
    }
    // One slot shown twice for two equal loans.
    book(kind, 3, full, twins = true) { b =>
      import b._
      val Seq(x, y, z) = loans
      yes("two equal loans left out", buy(Seq(x), byBox(Seq(y.slot, z.slot))))
      no("one of them shown twice", buy(Seq(x), Seq(y.slot, y.slot)))
    }
  }

  // ═══ THE LOANS ════════════════════════════════════════════════════════════

  for (kind <- kinds) property(s"$kind units: a loan counts only while its bond is live") {
    book(kind, 2, full) { b =>
      import b._
      val Seq(x, y) = loans
      def second(edit: UTXO => UTXO) = buy(bonds = s => Seq(s.head, inputAt(edit(s(1).toUTXO), w.ctx, 93)))
      yes("both live", second(identity))
      val vault = ZcStandardSpecBase.compiled(w.ctx).vault
      no("the second paid to the vault", second(_.setContract(vault)))
      no("the first paid to the vault", buy(bonds = s => inputAt(s.head.toUTXO.setContract(vault), w.ctx, 93) +: s.tail))
      no("both paid to the vault", buy(bonds = _.zipWithIndex.map { case (s, i) => inputAt(s.toUTXO.setContract(vault), w.ctx, 93 + i) }))
      no("one unit of two", second(o => o.setTokens(Token(y.asset, 1L) +: o.tokens.tail: _*)))
      no("another loan's bond", buy(bonds = s => Seq(s.head, s.head)))
      no("a bond missing", buy(bonds = _.take(1)))
      // A pulled slot holds its own token first and no bond unit.
      val sold = inputAt(w.settled(Auction, y.face, 0L, w.h.toLong, y.bond.tokens.tail, y.price, marker = marker)
        .withRegNum(8, longsValue(y.terms: _*)), w.ctx, 94)
      yes("one in auction, shown", buy(Seq(x), Seq(sold)))
      no("one in auction, counted", buy(Seq(x, y.copy(slot = sold))))
    }
  }

  for (kind <- kinds) property(s"$kind units: each counted loan is as well covered as a bond the offer buys") {
    book(kind, 2, full) { b =>
      import b._
      val y = loans(1)
      def second(edit: UTXO => UTXO, price: InputUTXO = null, offer: UTXO = offerBox()) =
        buy(bonds = s => Seq(s.head, inputAt(edit(s(1).toUTXO), w.ctx, 93)), price = price, offer = offer)
      // Its own ratio is 150%, on ERG alone: in ERG 150% of the face, in SigUSD the same at the oracle price.
      val fee = w.terms(4)
      val least = if (w.erg) ceilDiv(BigInt(y.face) * 3, 2) else ceilDiv(BigInt(y.face) * 3 * w.rate, 200)
      yes("at its own ratio", second(_.setValue(least + fee)))
      no("a nanoERG under it", second(_.setValue(least + fee - 1L)))
      val dollars = 100L
      val swapped = least - w.rate * dollars / 100
      yes("SigUSD collateral at the oracle price", second(o => o.setValue(swapped + fee).setTokens(o.tokens.head, Token(SigUSD, dollars))))
      no("a cent less", second(o => o.setValue(swapped + fee).setTokens(o.tokens.head, Token(SigUSD, dollars - 1L))))
      val data = y.bond.parseCollReg[Long](2).toArray.toSeq
      def payload(i: Int, v: Long) = second(_.withRegNum(6, longsValue(data.updated(i, v): _*)))
      yes("a ratio at the lender's floor", payload(7, 13000L))
      no("a ratio under it", payload(7, 12999L))
      yes("the lender's oracle age", payload(8, 30L))
      no("a shorter one", payload(8, 29L))
      val made = y.bond.parseCollReg[Long](5).toArray.toSeq
      def reserve(n: Long, offer: UTXO = offerBox()) = second(o => o.setValue(o.value - fee + n).withRegNum(9, longsValue(made.updated(0, n): _*)), offer = offer)
      no("a reserve under the lender's", reserve(fee - 1L))
      // The rule's charge is 5% of the repayment.
      val charge = if (w.erg) y.face / 20 else (BigInt(y.face) * w.rate / 2000).toLong
      yes("a reserve worth the 5% charge", reserve(charge))
      no("a larger one", reserve(charge + 1L))
    }
  }

  for (kind <- kinds) property(s"$kind units: the oracle is the real one, and as fresh as the lender asks") {
    book(kind, 1, full) { b =>
      import b._
      val now = w.cutoff
      yes("30 blocks old", buy(price = oracle(now, created = now - 30)))
      no("31 blocks old", buy(price = oracle(now, created = now - 31)))
      no("from the future", buy(price = oracle(now, created = now + 1)))
      no("another token", buy(price = oracle(now, nft = markerId)))
      no("a price of nothing", buy(price = oracle(now, price = 0L)))
      yes("epoch 0", buy(price = oracle(now, epoch = 0)))
      no("a negative epoch", buy(price = oracle(now, epoch = -1)))
      if (!w.erg) no("a price at which the loan is short", buy(price = oracle(now, price = w.rate * 100)))
    }
  }

  property("SigUSD units: what the pool may still pay for ERG is left out, until it buys no more") {
    book(TokenBond, 1) { b =>
      import b._
      // The world's target is 1 ERG and its premium 2%: at $2 an ERG, half an ERG short costs $1.02.
      val short = poolBox(nano = minBox + Parameters.OneErg / 2)
      val whole = claimOf(loans)
      yes("less the refill", buy(pool = short, claim = whole - 102L))
      no("a cent more", buy(pool = short, claim = whole - 101L))
      no("a price under zero, which would add the refill", buy(Nil, pool = poolBox(Nil, nano = minBox + Parameters.OneErg / 2),
        claim = claimOf(Nil) + 50L, price = oracle(w.cutoff, price = -w.rate)))
      yes("at the target", buy(pool = poolBox(nano = minBox + Parameters.OneErg), claim = whole))
      no("a refill of a cent", buy(pool = poolBox(nano = minBox + Parameters.OneErg - 5000000L), claim = whole))
      val last = maturity - w.terms(1).toInt
      no("a block before it stops buying", buy(pool = short, claim = whole, height = last - 1))
      yes("once it buys no more", buy(pool = short, claim = whole, height = last))
    }
  }

  // ═══ WHY A UNIT IS A FIXED CLAIM ══════════════════════════════════════════

  for (kind <- kinds) property(s"$kind units: after the cutoff no pool operation without a default lowers what a unit repays") {
    withCtx { ctx =>
      val w = full(World(ctx, kind))
      val random = new scala.util.Random(20261227L)
      /** Per unit, exactly: the pool's cash, and for each loan its face and what a sweep returns beside it. */
      def repays(in: InputUTXO): (BigInt, BigInt) = {
        val s = w.state(in)
        (BigInt(w.cash(in)) + s(1) + (if (w.erg) s(4) + 2 * minBox * s.head else 0L), BigInt(w.supply(in)))
      }
      var pool = w.poolIn()
      var open = Seq.empty[Position]
      var height = w.cutoff
      def step(what: String, next: InputUTXO): Unit = {
        val ((a, m), (c, n)) = (repays(pool), repays(next))
        withClue(s"$what at $height: ")(c * m should be >= a * n)
        pool = next
      }
      // Deposits are closed, so what is left is lending, repayment, sweeping and gifts of ERG.
      rejectsAtSigning(w.runner, w.deposit(pool, w.seed / 10, 1000L, height))
      (1 to 12).foreach { i =>
        height += 40 + random.nextInt(400)
        if (open.isEmpty || random.nextBoolean()) {
          val price = w.basicPrice / (2 + random.nextInt(4))
          val f = moveFill(w.order(price, w.minimumFace(pool, price, height), collateralValue = 14L * Parameters.OneErg + i, expiry = maturity), height)
          val signed = accepts(w.runner, w.fill(f, pool))
          val p = Position(f, output(signed, 0), output(signed, 1), output(signed, 3), price)
          step("a loan", p.pool)
          open :+= p
        } else {
          val p = open(random.nextInt(open.size))
          step("a repayment", w.collect(pool, p, w.repay(p, height), height))
          open = open.filterNot(_ == p)
        }
      }
      open.foreach(p => step("a repayment", w.collect(pool, p, w.repay(p, height), height)))
      w.state(pool).head shouldBe 0L
    }
  }

  // ═══ COST ═════════════════════════════════════════════════════════════════

  for (kind <- kinds) property(s"$kind units: pools of 10, 50 and 200 loans fit one transaction") {
    Seq(10, 50, 200).foreach { n =>
      book(kind, n) { b =>
        val tx = accepts(b.w.runner, b.buy())
        info(s"$kind, $n loans: cost ${tx.getCost}, ${tx.toBytes.length} bytes")
        tx.getCost should be < 1000000
        tx.toBytes.length should be < 98304
      }
    }
  }
}
