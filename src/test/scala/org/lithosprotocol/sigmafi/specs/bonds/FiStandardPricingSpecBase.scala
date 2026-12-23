package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.app.Protocol
import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import sigma.Colls
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

import scala.collection.JavaConverters._
import scala.util.Try

/**
 * A second statement of the pricing formulas, written from their prose and apart from `FiStandardPricing`, so that the
 * specs do not check the contracts against the builders' own arithmetic alone. `FiStandardContractSetSpec` compares the two.
 * Amounts are in the bond's repayment asset: nanoERG or raw SigUSD.
 */
object FiStandardFormulas {
  val Year: BigInt = BigInt(10000L) * 262800L

  /** Repayment and unpaid coupons. */
  def owed(repayment: Long, coupon: Long, count: Long, paid: Long): BigInt = BigInt(repayment) + BigInt(coupon) * (count - paid)

  /** The most `cost` with (owed) * B * span >= cost * (B * span + rate * blocks): the offer's side, rounded down. */
  def mostCost(owedAll: BigInt, rate: BigInt, span: BigInt, blocks: Long): BigInt =
    owedAll * Year * span / (Year * span + rate * blocks)

  /** The least principal with the same terms: the order's side, rounded up. */
  def leastPrincipal(owedAll: BigInt, rate: BigInt, span: BigInt, blocks: Long): BigInt = {
    val d = Year * span + rate * blocks
    (owedAll * Year * span + d - 1) / d
  }

  /** (rate, span) of an offer's yield curve at `blocks`; never below `floorBps`. */
  def required(floorBps: Long, curve: Seq[(Long, Long)], blocks: Long): (BigInt, BigInt) = {
    val below = curve.count(_._2 <= blocks)
    val (rate, span) =
      if (curve.isEmpty) (BigInt(floorBps), BigInt(1))
      else if (below == 0) (BigInt(curve.head._1), BigInt(1))
      else if (below == curve.size) (BigInt(curve.last._1), BigInt(1))
      else {
        val ((y1, d1), (y2, d2)) = (curve(below - 1), curve(below))
        val l = BigInt(d2) - d1
        (BigInt(y1) * l + (BigInt(y2) - y1) * (blocks - d1), l)
      }
    (rate.max(BigInt(floorBps) * span), span)
  }

  /** Accrued interest rounded up to one raw unit. `terms` is the bond's R6. */
  def accrued(start: Long, terms: Seq[Long], paid: Long, h: Long): Long = {
    val (c, n, offset, p) = (terms(7), terms(8), terms(9), terms(10))
    def due(k: Long): Long = start + offset + k * p
    val until = math.min(h, due(n - 1))
    val span = if (paid == 0L && h < due(0)) offset else p
    val elapsed = math.max(0L, span - (due(paid) - until))
    ((BigInt(c) * elapsed + span - 1) / span).toLong
  }
}

/**
 * The FI contracts, each compiled against the others' hashes: pot, bond, both orders, offer, ask pricing. With no
 * `potEdits` and no edits asked for, each is the fixture the other FI specs run, compiled from its file. `edits` replace
 * one clause of a contract's own text (`FiStandardSpecBase.edited` fails when the text is not there). With `potEdits` the
 * pot itself is a mutant, and every contract that pins it, directly or through the bond, is compiled again for it.
 */
class FiStandardContractSet(potEdits: Seq[(String, String)]) {
  import FiStandardMarketSpecBase.{AccruedAskPath, compiled => markets0, offerFor => compileOffer, orderFor, pricedOrderFor}

  private val built = scala.collection.mutable.Map.empty[(String, Boolean, Seq[(String, String)]), Contract]
  /** The fixture, when nothing is changed; otherwise one compilation per set, contract, market and edits. */
  private def one(name: String, erg: Boolean, edits: Seq[(String, String)], fixture: => Contract)(make: => Contract): Contract =
    if (potEdits.isEmpty && edits.isEmpty) fixture
    else built.synchronized(built.getOrElseUpdate((name, erg, edits), make))

  private def token(erg: Boolean): Array[Byte] = if (erg) Array.emptyByteArray else ZcStandardSpecBase.SigUSD.getBytes
  private def market(ctx: BlockchainContext, erg: Boolean): FiStandardMarketSpecBase.Market = if (erg) markets0(ctx).erg else markets0(ctx).token

  def pot(ctx: BlockchainContext, edits: (String, String)*): Contract =
    one("pot", erg = true, edits, FiStandardSpecBase.compiled(ctx).couponVault)(FiStandardSpecBase.potVariant(ctx, potEdits ++ edits: _*))

  def bond(ctx: BlockchainContext, erg: Boolean, edits: (String, String)*): Contract =
    one("bond", erg, edits, { val f = FiStandardSpecBase.compiled(ctx); if (erg) f.ergBond else f.tokenBond })(
      FiStandardSpecBase.bondVariant(ctx, token(erg), pot(ctx), edits: _*))

  def order(ctx: BlockchainContext, erg: Boolean, edits: (String, String)*): Contract =
    one("order", erg, edits, market(ctx, erg).order)(orderFor(ctx, bond(ctx, erg), token(erg), edits: _*))

  def pricedOrder(ctx: BlockchainContext, erg: Boolean, edits: (String, String)*): Contract =
    one("priced order", erg, edits, market(ctx, erg).pricedOrder)(pricedOrderFor(ctx, bond(ctx, erg), token(erg), edits: _*))

  /** The offer pins the share mint only to refuse it as an owner; with `potEdits` it still names the standard market's. */
  def offer(ctx: BlockchainContext, erg: Boolean, edits: (String, String)*): Contract =
    one("offer", erg, edits, market(ctx, erg).offer)(compileOffer(ctx, token(erg), order(ctx, erg), bond(ctx, erg), edits: _*))

  /** The offer pinning `named`, a mutant, as the plain order. */
  def offerBehind(ctx: BlockchainContext, erg: Boolean, named: Contract, edits: (String, String)*): Contract =
    built.synchronized(built.getOrElseUpdate(("offer behind " + named.hashedPropBytesHex, erg, edits),
      compileOffer(ctx, token(erg), named, bond(ctx, erg), edits: _*)))

  def ask(ctx: BlockchainContext, erg: Boolean, edits: (String, String)*): Contract =
    one("ask", erg, edits, market(ctx, erg).accruedAsk)(FiStandardSpecBase.variant(ctx, s"ask|$erg|${bond(ctx, erg).hashedPropBytesHex}",
      FiStandardSpecBase.edited(ScriptGenerator.mkScript(AccruedAskPath), edits),
      "CONST_REPAYMENT_TOKEN" -> Colls.fromArray(token(erg)), "CONST_BOND_HASH" -> Colls.fromArray(bond(ctx, erg).hashedPropBytes),
      "CONST_COUPON_VAULT_HASH" -> Colls.fromArray(pot(ctx).hashedPropBytes)))

  /** The fixture sets of the base traits, holding this set's contracts. */
  def fixtures(ctx: BlockchainContext): FiStandardSpecBase.Fi =
    FiStandardSpecBase.compiled(ctx).copy(couponVault = pot(ctx), ergBond = bond(ctx, erg = true), tokenBond = bond(ctx, erg = false))
  def markets(ctx: BlockchainContext): FiStandardMarketSpecBase.Markets = {
    def own(erg: Boolean): FiStandardMarketSpecBase.Market =
      market(ctx, erg).copy(order = order(ctx, erg), pricedOrder = pricedOrder(ctx, erg), offer = offer(ctx, erg), accruedAsk = ask(ctx, erg))
    markets0(ctx).copy(erg = own(erg = true), token = own(erg = false))
  }

  /** Runs the expression in var 2 and nothing else: a pricing expression without the ask around it. */
  def bare(ctx: BlockchainContext): Contract = FiStandardSpecBase.variant(ctx, "expression in var 2", "{ executeFromVar[SigmaProp](2) }")
}

/** The standard contracts. */
object FiStandardContractSet extends FiStandardContractSet(Nil) {
  // One clause each, taken out of the text it is in.
  val NoCap: (String, String) = "cost.toBigInt * 10000L.toBigInt <=\n                        borrower(0).toBigInt * (10000L.toBigInt - terms(9).toBigInt) &&" -> "true &&"
  /** The orders' rule that a loan is at most its repayment. */
  val NoPrincipalCap: (String, String) = "principalCapped &&\n" -> "true &&\n"
  /** The priced order's rule that its pricing expression is the yield expression of its own market. */
  val AnyPricing: (String, String) = "pricing == CONST_PRICING_HASH &&" -> "true &&"
  /** The offer's minimum fill measured on the price alone. */
  val MinimumOnPrice: (String, String) = "cost.toBigInt * 10000L.toBigInt >= original" -> "price.toBigInt * 10000L.toBigInt >= original"
  val FeeMayBeZero: (String, String) = "batcherFee >= 100000000L else batcherFee >= 1L)" -> "batcherFee >= 100000000L else batcherFee >= 0L)"
  /** The offer's refusal of a unit whose last paid coupon is not due yet. */
  val NoAhead: (String, String) = "HEIGHT.toLong >= firstDue + (lender(3) - 1L) * period &&" -> "true &&"
  /** The ask's rule that a listing is older than the pot shown. */
  val NoAskBeforePot: (String, String) =
    "(uncollected == 0L.toBigInt || pots.forall { (b: Box) => SELF.creationInfo._1 < b.creationInfo._1 }) &&\n" -> "true &&\n"
  /** The ask counting what the pot shown holds, instead of the coupons the bond shown counts as paid. */
  val PricedByBalance: (String, String) =
    """borrower(7).toBigInt * pots.fold(0L, { (a: Long, b: Box) =>
            a + max(0L, paid - b.R5[Long].get)
        }).toBigInt""" -> """pots.fold(0L, { (a: Long, b: Box) =>
            val held = if (repaysERG) max(0L, b.value - 1000000L)
                else if (b.tokens.size > 1 && b.tokens(1)._1 == CONST_REPAYMENT_TOKEN) b.tokens(1)._2
                else 0L
            a + (if (b.R5[Long].get >= paid) 0L else held)
        }).toBigInt"""
  /** The orders' size bound, and the bond's bound on top-ups. */
  val NoSizeBound: (String, String) = " && bond.bytesWithoutRef.size <= 4040 &&" -> " &&"
  val NoTopUpBound: (String, String) = " && next.bytesWithoutRef.size <= 4053 &&" -> " &&"
  /** The exit from a breach during call protection. */
  val NoExit: (String, String) = "(!early || deadline > 0L) &&" -> "!early &&"
}

/** The same contracts with the claim wait taken out of the pot and nothing put in its place: every attack it closes signs here. */
object FiStandardWithoutClaimWait extends FiStandardContractSet(Seq("SELF.creationInfo._1 < HEIGHT - 15 &&" -> "true &&"))

/** A bond's whole life through the contracts of a [[FiStandardContractSet]]: fill, Pay, claim, breach, sale, repayment. */
trait FiStandardPricingSpecBase extends FiStandardMarketSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardFormulas._

  private var set: FiStandardContractSet = FiStandardContractSet
  /** The contracts a test runs against. */
  protected def contracts: FiStandardContractSet = set
  /** `body` against the set whose pot has lost the claim wait: what the wait closes signs here. */
  protected def withoutClaimWait[A](body: => A): A = {
    set = FiStandardWithoutClaimWait
    try body finally set = FiStandardContractSet
  }

  protected val kinds: Seq[Kind] = Seq(TokenBond, ErgBond)
  protected val Year: BigInt = FiStandardFormulas.Year

  override protected def fi(ctx: BlockchainContext): FiStandardSpecBase.Fi = contracts.fixtures(ctx)
  override protected def mk(ctx: BlockchainContext): FiStandardMarketSpecBase.Markets = contracts.markets(ctx)

  protected def bondWith(w: W, edits: (String, String)*): Contract = contracts.bond(w.ctx, w.erg, edits: _*)
  protected def orderWith(w: W, edits: (String, String)*): Contract = contracts.order(w.ctx, w.erg, edits: _*)
  protected def pricedOrderWith(w: W, edits: (String, String)*): Contract = contracts.pricedOrder(w.ctx, w.erg, edits: _*)
  protected def offerWith(w: W, edits: (String, String)*): Contract = contracts.offer(w.ctx, w.erg, edits: _*)
  protected def askWith(w: W, edits: (String, String)*): Contract = contracts.ask(w.ctx, w.erg, edits: _*)
  protected def yieldLine(w: W): Contract = fiMarket(w).yieldOrder

  // ─── outcomes ─────────────────────────────────────────────────────────────

  private def chain(e: Throwable): Seq[Throwable] = Iterator.iterate(e)(_.getCause).takeWhile(_ != null).take(12).toSeq

  /** Whether the contracts sign it. The transaction itself must build. */
  protected def signs(p: ErgoProver, t: Tx): Boolean = Try(p.sign(t.unsigned)).isSuccess

  /** How a refused transaction was refused: true when some script evaluated to false, false when evaluation threw. */
  private def toFalse(e: Throwable): Boolean = chain(e).exists(x => Option(x.getMessage).exists(_.toLowerCase.contains("reduced to false")))

  /** Refused by a script that evaluated to false, not by an exception. */
  protected def refusal(p: ErgoProver, t: => Tx): Unit = {
    val e = no(p, t)
    withClue(s"refused by an exception: ${chain(e).map(_.toString).mkString(" <- ")}\n")(toFalse(e) shouldBe true)
  }

  /** Refused by an exception thrown in a script; its text. */
  protected def throwing(p: ErgoProver, t: => Tx): String = {
    val e = no(p, t)
    withClue("evaluated to false")(toFalse(e) shouldBe false)
    chain(e).map(_.toString).mkString(" <- ")
  }

  /** Node output rules broken by a transaction every contract signs. */
  protected def broken(p: ErgoProver, t: Tx): Seq[String] = nodeRules(t, accepts(p, t.unsigned))

  // ─── worlds ───────────────────────────────────────────────────────────────

  private var usdPrincipal: Long = 600L
  override protected def loanTokens(w: W): Seq[Token] = if (w.erg) Seq.empty else Seq(Token(SigUSD, usdPrincipal))

  /** `body` with the loan of `w` set to `p`, in its own repayment asset. */
  protected def lending[A](w: W, p: Long)(body: W => A): A =
    if (w.erg) body(withTerm(w, 1, p))
    else {
      val old = usdPrincipal
      usdPrincipal = p
      try body(w) finally usdPrincipal = old
    }

  /** `w` with a call protection of `n` blocks, R6(15). */
  protected def protectedFor(w: W, n: Long): W = w.copy(terms = w.terms.take(15) :+ n)
  protected def dueOf(w: W, k: Long): Int = (w.start + w.terms(9) + k * w.terms(10)).toInt
  /** The most an offer at 0 bps pays: the repayment less the batcher's fee, 0.1 ERG or 1 raw SigUSD. */
  protected def topOf(w: W): Long = w.repayment - (if (w.erg) 100000000L else 1L)
  /** One coupon, due after almost a year, worth 20% of the repayment. */
  protected def oneCoupon(ctx: BlockchainContext, kind: Kind): W = {
    val b = world(ctx, kind)
    withTerms(maturingAt(b, b.start + 262800L), 7 -> b.repayment / 5L, 8 -> 1L, 9 -> 261800L, 10 -> 261800L)
  }

  // ─── bonds of an exact size ───────────────────────────────────────────────

  /** What a box's transaction id and index add to its bytes without them, which is what the scripts measure. */
  protected val RefBytes: Int = 33
  /** The most bytes a bond has when it is filled, reference included. */
  protected val AtFill: Int = FiStandardPricing.MaxFillBytes + RefBytes
  /** A Long whose register encoding takes `n` bytes. */
  protected def longOf(n: Int): Long = if (n <= 1) 0L else 1L << (7 * (n - 1) - 1)
  protected def junkId(i: Int): ErgoId = ErgoId.create("%064x".format(1000 + i))
  /** `n` collateral tokens of `amount` units, tokens anyone can mint; an ERG bond's first is its SigUSD. */
  protected def junkTokens(kind: Kind, n: Int, amount: Long = 1L): Seq[Token] =
    (1 to n).map(i => if (kind == ErgBond && i == 1) Token(SigUSD, 1000L) else Token(junkId(i), amount))
  /** R6 from index 15: the call protection, then 48 values taking `size` bytes. */
  protected def payloadOf(size: Int, protection: Long = 0L): Seq[Long] =
    protection +: (0 until 48).map(i => longOf(size / 48 + (if (i < size % 48) 1 else 0)))
  /** A world of `make(collateral, payload)` whose box, as `size` measures it, is exactly `target` bytes. */
  protected def tuned(kind: Kind, target: Int, protection: Long = 0L)(make: (Seq[Token], Seq[Long]) => W)(size: W => Int): W = {
    val found = for (n <- (12 to 26).iterator; need = target - size(make(junkTokens(kind, n), payloadOf(48, protection))) if need >= 0 && need <= 48 * 9)
      yield make(junkTokens(kind, n), payloadOf(48 + need, protection))
    val w = found.next()
    size(w) shouldBe target
    w
  }

  // ─── a bond's life ────────────────────────────────────────────────────────

  protected def claimedOf(pot: InputUTXO): Long = pot.registers(1).getValue.asInstanceOf[Long]
  protected def stampOf(b: InputUTXO): Int = b.input.getCreationHeight

  /** A bond, its pot and its unit box, as the last transaction left them; `origin` is the order's bytes, `at` the last height. */
  protected case class Live(w: W, origin: Array[Byte], bond: InputUTXO, pot: Option[InputUTXO], unit: InputUTXO, at: Int) {
    def asset: ErgoId = bond.tokens.head.id
    def paid: Long = r9(bond)(3)
    /** Coupons a claim would pay now: 0 when the pot already counts every coupon paid. */
    def waiting: Long = pot.filter(claimedOf(_) < paid).map(uncollected(w, _)).getOrElse(0L)
    def data: Seq[InputUTXO] = bond +: pot.toSeq
  }

  /** Filled from the FI order. */
  protected def born(w: W): Live = {
    val f = fillOf(w)
    val s = ok(lender(w.ctx), fiFillTx(f))
    Live(w, f.orderIn.bytes, spendOutput(s, 1), None, spendOutput(s, 0), f.height)
  }

  /** The bond of `l` moved to `script`: the same box under another bond text. */
  protected def under(l: Live, script: Contract): Live =
    l.copy(bond = inputAt(l.bond.toUTXO.setContract(script).setCreationHeight(stampOf(l.bond)), l.w.ctx, 0))

  /** The next coupon paid at `h`; `extra` nanoERG more go into the pot, or `more` of the repayment asset. */
  protected def payAt(l: Live, h: Int, extra: Long = 0L, more: Long = 0L): Live = {
    val base = l.pot.map(p => potNext(l.w, p, l.w.coupon + more)).getOrElse(potBox(l.w, nft = l.bond.id, asset = l.asset, coupons = l.w.coupon + more))
    val s = ok(borrower(l.w.ctx), payTx(l.w, l.bond, h, pots = l.pot.toSeq, pot = base.addValue(extra)))
    l.copy(bond = spendOutput(s, 0), pot = Some(spendOutput(s, 1)), at = h)
  }

  /** Coupons paid as early as the bond allows until `k` are paid. */
  protected def paidUp(l: Live, k: Long): Live =
    if (l.paid >= k) l else paidUp(payAt(l, math.max(l.at + 1, dueOf(l.w, l.paid) - l.w.terms(10).toInt)), k)

  /** `l` with `k` coupons paid, its bond and pot built directly rather than through `k` Pays; the pot counts `claimed`. */
  protected def stateAt(l: Live, k: Long, claimed: Long = 0L): Live =
    if (k == 0L) l
    else {
      val b = l.bond.toUTXO.withRegNum(4, bytesValue(potNft.getBytes)).withRegNum(9, longsValue(r9(l.bond).updated(3, k): _*))
      l.copy(bond = inputAt(b.setCreationHeight(l.w.start), l.w.ctx, 0),
        pot = Some(potIn(l.w, potBox(l.w, claimed = claimed, coupons = (k - claimed) * l.w.coupon, asset = l.asset), l.w.start)))
    }

  /** The holder's claim of the pot of `l` at `h`, showing `shown`, by default the bond as it is. */
  protected def claimOf(l: Live, h: Int, shown: InputUTXO = null): Tx =
    potClaimTx(l.w, l.pot.get, Seq(if (shown != null) shown else l.bond), h, home = l.unit, extraIns = Seq(wallet(l.w.ctx, lender(l.w.ctx), 9, h)))

  /** The unit holder collects the pot at `asked`, or as soon after it as the claim wait allows. */
  protected def collect(l: Live, asked: Int): Live = {
    val h = if (contracts eq FiStandardContractSet) math.max(asked, claimableAt(l.pot.get)) else asked
    val s = ok(lender(l.w.ctx), claimOf(l, h))
    l.copy(pot = Some(spendOutput(s, 0)), unit = spendOutput(s, 1), at = h)
  }

  /**
   * The pot of `l`, moved at `made`, pays nothing in that block nor within 16 blocks of its stamp, whichever of `shown` is shown;
   * then it pays. A stamp may lie up to 15 blocks under `made`.
   */
  protected def claimWaits(l: Live, made: Int, shown: InputUTXO*): Unit = {
    val from = claimableAt(l.pot.get)
    from should be > made
    for (b <- shown :+ l.bond; h <- Seq(made, from - 1).distinct)
      withClue(s"claim ${h - made} blocks after the pot moved, bond paid=${r9(b)(3)}: ")(refusal(lender(l.w.ctx), claimOf(l, h, b)))
    ok(lender(l.w.ctx), claimOf(l, from))
  }

  protected def breach(l: Live, h: Int, k: Long): Live =
    l.copy(bond = spendOutput(ok(executor(l.w.ctx), recordTx(l.w, l.bond, h, k)), 0), at = h)
  protected def cure(l: Live, h: Int): Live =
    l.copy(bond = spendOutput(ok(borrower(l.w.ctx), cureTx(l.w, l.bond, h)), 0), at = h)
  protected def liquidating(l: Live, h: Int): Tx = fiLiquidateTx(l.w, l.bond, h, pots = l.pot.toSeq)

  /** Accrued interest on bond box `b` at `h`. */
  protected def accruedOn(b: InputUTXO, h: Int): Long = accrued(r9(b)(1), r6(b), r9(b)(3), h)

  /** A repayment of R and the accrued interest, whatever a call protection asks for on top. */
  protected def repayAccrued(l: Live, h: Int, payerCreated: Int = -1): Tx = fiRepayTx(l.w, l.bond, h, pots = l.pot.toSeq, payerCreated = payerCreated,
    settle = onTop(paying(l.w, l.bond, r6(l.bond).head + accruedOn(l.bond, h)), l.pot.toSeq))

  /** The repayment of `l` at `h` paying the settlement exactly `coinPaid` (the pot and the reserve on top), funded without limit. */
  protected def repayWith(l: Live, h: Int, coinPaid: Long, back: UTXO = null, payer: ErgoProver = null): Tx = {
    val p = if (payer != null) payer else borrower(l.w.ctx)
    fiRepayTx(l.w, l.bond, h, pots = l.pot.toSeq, settle = onTop(paying(l.w, l.bond, coinPaid), l.pot.toSeq), back = back, payer = payer,
      extraIns = Seq(if (l.w.erg) wallet(l.w.ctx, p, 19, h, value = 100000L * Parameters.OneErg)
        else wallet(l.w.ctx, p, 19, h, Seq(Token(SigUSD, Long.MaxValue / 2L)))))
  }

  /** What the bond asks at `h` beyond the pot and the reserve: `least` signs and one raw unit under it does not. */
  protected def owes(l: Live, h: Int, least: Long): Unit = withClue(s"${l.w.kind} H=S+${h - l.w.start} paid=${l.paid} least=$least: ") {
    withClue("at it: ")(ok(borrower(l.w.ctx), repayWith(l, h, least)))
    withClue("one under: ")(refusal(borrower(l.w.ctx), repayWith(l, h, least - 1L)))
  }

  /** What the outputs of `s` at the key of `p` hold in nanoERG and raw SigUSD. */
  protected def atKey(s: SignedTransaction, p: ErgoProver): (Long, Long) = {
    val outs = s.getOutputsToSpend.asScala.filter(_.getErgoTree == contractOf(p).ergoTree)
    (outs.map(_.getValue.longValue).sum, outs.flatMap(_.getTokens.asScala).filter(_.getId == SigUSD).map(_.getValue.longValue).sum)
  }

  /** The unit holder burns the 3 units beside the settled vault: what the vault gave, in nanoERG and raw SigUSD. */
  protected def cashIn(l: Live, settled: SignedTransaction, holder: ErgoProver, unitBox: InputUTXO, h: Int): (Long, Long) = {
    val vault = spendOutput(settled, 0)
    val s = ok(holder, txAt(l.w.ctx, h, Seq(vault, unitBox, wallet(l.w.ctx, holder, 12, h - 1)), Seq(UTXO(contractOf(holder), minBox)),
      holder.getAddress, burn = Seq(Token(l.asset, 3L))))
    val (e, u) = atKey(s, holder)
    // Its own two boxes went in; the miner fee is added back.
    (e - unitBox.value - slack + Parameters.MinFee, u)
  }

  // ─── the priced ask ───────────────────────────────────────────────────────

  /** A clean price under the repayment. */
  protected def cleanOf(w: W): Long = if (w.erg) 3500000000L else 650L
  /** Clean + accrued + uncollected. */
  protected def priceAt(l: Live, h: Int, clean: Long = -1L): Long =
    (if (clean < 0L) cleanOf(l.w) else clean) + l.waiting + accrued(l.w.start, l.w.terms, l.paid, h)

  /** The stamp of an ask older than any pot: before the start. Tests of the creation-height rule give their own stamps. */
  protected def listedAt(w: W): Int = w.start - 30

  /** `other`'s ask for one unit. `shell` defaults to the market's ZC priced ask. */
  protected def askBox(l: Live, clean: Long = -1L, terms: Seq[Long] = null, units: Long = 1L, shell: Contract = null,
                       pricing: Contract = null): UTXO = {
    val w = l.w
    UTXO(if (shell != null) shell else marketOf(w.ctx, w.kind).pricedAsk, minBox, Seq(Token(l.asset, units)),
      Seq(bytesValue(hashOf(otherTree(w.ctx))),
        longsValue((if (terms != null) terms
          else Seq(if (clean < 0L) cleanOf(w) else clean, 1L, 1L, w.maturity + 100000L, w.maturity)): _*),
        bytesValue((if (pricing != null) pricing else askWith(w)).hashedValueBytes), bytesValue(Array.emptyByteArray)), Some(listedAt(w)))
  }

  protected def askInput(l: Live, box: UTXO, pricing: Contract = null, payout: Int = 0, index: Int = 2): InputUTXO =
    inputAt(box, l.w.ctx, index).withCtxVar(0.toByte, ErgoValue.of(payout))
      .withCtxVar(2.toByte, liqVar(if (pricing != null) pricing else askWith(l.w)))

  protected def purse(w: W, p: ErgoProver, h: Int, index: Int = 7): InputUTXO =
    wallet(w.ctx, p, index, h - 5, if (w.erg) Seq.empty else Seq(Token(SigUSD, 100000L)), 100L * Parameters.OneErg)

  /** A stranger buys the unit at `price` with `data` shown. Outputs: 0 payout, 1 the unit at the buyer's key. */
  protected def buy(l: Live, h: Int, price: Long, data: Seq[InputUTXO] = null, box: UTXO = null, pricing: Contract = null,
                    payout: InputUTXO => UTXO = null, extraIns: Seq[InputUTXO] = Seq.empty, extraOuts: Seq[UTXO] = Seq.empty): Tx = {
    val (w, ctx, me) = (l.w, l.w.ctx, executor(l.w.ctx))
    val sold = if (box != null) box else askBox(l)
    val in = askInput(l, sold, pricing)
    txAt(ctx, h, Seq(in) ++ extraIns :+ purse(w, me, h),
      Seq(if (payout != null) payout(in) else payoutBox(w, in.id, price, sold.tokens.head.amount), UTXO(contractOf(me), minBox, sold.tokens)) ++ extraOuts,
      me.getAddress, if (data != null) data else l.data)
  }

  protected def bareBox(l: Live): UTXO = askBox(l, shell = contracts.bare(l.w.ctx))

  /** Accepted at exactly `price` and refused one raw unit under it, in the ask and by the expression alone. */
  protected def edge(l: Live, h: Int, price: Long, clue: String = ""): Unit =
    withClue(s"$clue ${l.w.kind} H=S+${h - l.w.start} paid=${l.paid} waiting=${l.waiting} price=$price: ") {
      val me = executor(l.w.ctx)
      withClue("at the price: ")(ok(me, buy(l, h, price)))
      withClue("one under: ")(refusal(me, buy(l, h, price - 1L)))
      withClue("expression alone, at the price: ")(ok(me, buy(l, h, price, box = bareBox(l))))
      withClue("expression alone, one under: ")(refusal(me, buy(l, h, price - 1L, box = bareBox(l))))
    }

  /** Refused whatever is paid: by the expression, not the ask around it. */
  protected def shut(l: Live, h: Int, clue: String = ""): Unit = withClue(s"$clue ${l.w.kind} H=S+${h - l.w.start} paid=${l.paid}: ") {
    refusal(executor(l.w.ctx), buy(l, h, priceAt(l, h) + 1000L))
    refusal(executor(l.w.ctx), buy(l, h, priceAt(l, h) + 1000L, box = bareBox(l)))
  }

  // ─── the lend offer ───────────────────────────────────────────────────────

  /** An offer of `t` at the script `contract`. An ERG offer holds 1000 ERG. */
  protected def offerOf(w: W, t: OTerms = OTerms(), contract: Contract = null, bounds: Bounds = null, policy: Contract = null): UTXO = {
    val o = fiOffer(w, t, bounds, policy).setContract(if (contract != null) contract else offerWith(w))
    if (w.erg) o.setValue(1000L * Parameters.OneErg) else o
  }

  /** `other`'s key box holding the unit, with the seller's hash in R4: the least an offer accepts as a sale. */
  protected def keySale(l: Live, stamp: Int): UTXO = UTXO(otherTree(l.w.ctx), minBox, Seq(Token(l.asset, 1L)),
    Seq(bytesValue(hashOf(otherTree(l.w.ctx)))), Some(stamp))
  /** A fixed-price sale order for the unit, listed at `stamp`. */
  protected def listed(l: Live, stamp: Int): UTXO = saleBox(l.w, l.asset, 1L).setCreationHeight(stamp)

  /**
   * The offer buys the unit of `l` from the ask `sale`. Inputs: 0 the ask, 1 the offer. Outputs: 0 payout, 1 delivery,
   * 2 continuation. Data inputs: the bond (var 3 names it), then `data`.
   */
  protected def offerBuys(l: Live, offer: UTXO, h: Int, paid: Long, data: Seq[InputUTXO] = Seq.empty, sale: UTXO = null,
                          policy: Contract = null, extraIns: Seq[InputUTXO] = Seq.empty, extraOuts: Seq[UTXO] = Seq.empty): Tx = {
    val (w, ctx) = (l.w, l.w.ctx)
    val askIn = if (sale != null) askInput(l, sale)
      else inputAt((if (h < ctx.getHeight + 5000) saleBox(w, l.asset, 1L)
        else saleBox(w, l.asset, 1L).withRegNum(5, longsValue(1L, 1L, 1L, h + 100L))).setCreationHeight(listedAt(w)), ctx, 2).withCtxVar(0.toByte, ErgoValue.of(0))
    val in = offerIn(offer, ctx, policy, 2)
      .withCtxVar(2.toByte, ErgoValue.of(0)).withCtxVar(3.toByte, ErgoValue.of(0)).withCtxVar(4.toByte, bytesValue(l.origin))
      .withCtxVar(5.toByte, ErgoValue.of(1)).withCtxVar(7.toByte, ErgoValue.of(0))
    txAt(ctx, h, Seq(askIn, in) ++ extraIns ++ gas(w), Seq(payoutBox(w, askIn.id, paid),
      offerDelivery(UTXO(lenderTree(ctx), minBox, Seq(Token(l.asset, 1L))), in.id),
      continuationOf(w, offer, in.id, ergOutOf(w, offer, paid, primary = false), paid)) ++ extraOuts, executor(ctx).getAddress, l.bond +: data)
  }

  // ─── the priced order ─────────────────────────────────────────────────────

  /** The priced order's R8: the hash of the pricing expression and that of the guard, empty for none. */
  protected def policiesValue(pricing: Array[Byte], guard: Array[Byte]): ErgoValue[_] =
    ErgoValue.of(Colls.fromArray(Array(pricing, guard).map(Colls.fromArray(_)))(sigma.collRType(sigma.ByteType)),
      ErgoType.collType(org.ergoplatform.appkit.scalaapi.scalaByteType))

  /**
   * A fill of the priced order of `w`, whose terms hold the borrower's least principal, lending `amount`. The guard is the
   * always-true expression on a covenant order, none otherwise. `ran` is what the filler puts in var 2 in place of `pricing`.
   */
  protected def pricedFill(w: W, amount: Long, payload: Seq[Long], pricing: Contract = null, guard: Contract = null,
                           order: Contract = null, noGuard: Boolean = false, ran: Contract = null, noVar: Boolean = false): FiFill = {
    val ctx = w.ctx
    val named = if (noGuard) null else namedGuard(w, guard)
    val expr = if (pricing != null) pricing else yieldLine(w)
    val base = fillOf(w)
    val box = base.order.setRegs(base.order.registers.take(4): _*).setContract(if (order != null) order else pricedOrderWith(w))
      .withRegNum(8, policiesValue(expr.hashedValueBytes, if (named != null) named.hashedValueBytes else Array.emptyByteArray))
      .withRegNum(9, longsValue(payload: _*))
    val raw = inputAt(box, ctx, 0)
    val withGuard = if (named != null) raw.withCtxVar(1.toByte, liqVar(named)) else raw
    val in = if (noVar) withGuard else withGuard.withCtxVar(2.toByte, liqVar(if (ran != null) ran else expr))
    val terms = if (w.erg) w.terms.updated(1, amount) else w.terms
    val tokens = if (w.erg) Seq.empty else Seq(Token(SigUSD, amount))
    base.copy(order = box, orderIn = in, guard = null,
      fund = wallet(ctx, lender(ctx), 1, created(w), tokens, terms(1) + batchingFee + slack),
      unit = base.unit.setTokens(Token(in.id, 1L)),
      bond = base.bond.setTokens(Token(in.id, 2L) +: w.collateral: _*).withRegNum(4, bytesValue(in.id.getBytes))
        .withRegNum(6, longsValue(terms: _*)).withRegNum(7, Protocol.tokensValue(tokens)),
      principal = base.principal.setValue(terms(1) + w.terms(5)).setTokens(tokens: _*).withRegNum(4, bytesValue(in.id.getBytes)))
  }
}
