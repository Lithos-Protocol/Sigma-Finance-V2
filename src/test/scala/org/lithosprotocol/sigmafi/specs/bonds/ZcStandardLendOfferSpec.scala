package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.standard.SalePricing
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

/**
 * ZC_Standard_LendOffer and ZC_Standard_ERG_SigUSD_CollateralPolicy. The lender owns the offer, the
 * executor is the batcher, `other` sells. Most cases run an always-true policy so that they test the
 * offer alone; the policy has its own section.
 */
class ZcStandardLendOfferSpec extends AnyPropSpec with VaultSaleSupport {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val kinds: Seq[Kind] = Seq(ErgBond, TokenBond)
  private val year: BigInt = BigInt(2628000000L)
  private val ergCapital: Long = 20L * Parameters.OneErg
  private val tokenCapital: Long = 1000L
  private val pullFee: Long = 2000000L
  private val mintFee: Long = 2000000L
  private val metadata: Seq[String] = Seq("Bond shares", "Shares of one bond", "2")

  /** The offer's R5. `expiry` < 0 means 5000 blocks above the mocked height. */
  private case class Terms(yieldBps: Long = 0L, minBlocks: Long = 1L, maxBlocks: Long = 100000L,
                           batcherFee: Long = batchingFee, reserve: Long = batchingFee, floorBps: Long = 13000L,
                           expiry: Long = -1L, minFill: Long = 1L, maxAge: Long = 30L,
                           auctionFloor: Long = 0L, auctionExpiry: Long = 1000000L,
                           minFillBps: Long = 100L, rewardBudget: Long = 200000000L,
                           curve: Seq[(Long, Long)] = Seq.empty)

  private def offerBox(ctx: BlockchainContext, kind: Kind, t: Terms = Terms(), policy: Contract = null,
                       fractional: Seq[Long] = Seq.empty, mint: Array[Byte] = Array.empty[Byte]): UTXO = {
    val expiry = if (t.expiry < 0L) ctx.getHeight + 5000L else t.expiry
    val budget = if (kind == ErgBond) Seq.empty else
      Seq(tokenCapital, Parameters.OneErg - minBox - t.batcherFee, t.minFillBps, t.rewardBudget)
    val terms = Seq(t.yieldBps, t.minBlocks, t.maxBlocks, t.batcherFee, t.reserve, t.floorBps, expiry, t.minFill,
      t.maxAge, t.auctionFloor, t.auctionExpiry) ++ budget ++ t.curve.flatMap { case (y, d) => Seq(y, d) }
    val regs = Seq(bytesValue(hashOf(lenderTree(ctx))), longsValue(terms: _*),
      bytesValue(offerRules(policyOf(ctx, policy))),
      longsValue(fractional: _*), if (fractional.isEmpty) textsValue() else textsValue(metadata: _*), bytesValue(mint))
    if (kind == ErgBond) UTXO(marketOf(ctx, kind).offer, ergCapital, Seq.empty[Token], regs)
    else UTXO(marketOf(ctx, kind).offer, Parameters.OneErg, Seq(Token(SigUSD, tokenCapital)), regs)
  }

  private def termsOf(offer: UTXO): Seq[Long] = offer.parseCollReg[Long](1).toSeq
  private def policyOf(ctx: BlockchainContext, policy: Contract): Contract = if (policy == null) alwaysTrue(ctx) else policy

  /** What a fill leaves: `ergOut` nanoERG and `price` raw repayment units out of the box. */
  private def continuation(ctx: BlockchainContext, kind: Kind, offer: UTXO, ergOut: Long, price: Long): UTXO = {
    val next = offerSuccessor(offer.setValue(offer.value - ergOut), inputAt(offer, ctx, 1).id)
    if (kind == ErgBond) next
    else {
      val left = offer.tokens.head.amount - price
      if (left == 0L) next.setTokens() else next.setTokens(Token(SigUSD, left))
    }
  }

  /** Fee, delivery funding, reserve, and the ERG price or the nanoERG beside a token principal. */
  private def feeOf(kind: Kind, offer: UTXO, price: Long): Long =
    if (kind == ErgBond) termsOf(offer)(3) else (BigInt(termsOf(offer)(14)) * price / termsOf(offer)(11)).toLong

  private def ergOut(kind: Kind, offer: UTXO, delivery: Long, reserve: Long, price: Long, beside: Long): Long =
    feeOf(kind, offer, price) + delivery + reserve + (if (kind == ErgBond) price else beside)

  // ═══ NEW BOND ═════════════════════════════════════════════════════════════

  private def priceOf(f: Flow): Long = if (f.kind == ErgBond) f.data(1) else 600L

  /** Outputs: 0 delivery, 1 bond, 2 principal, 3 continuation. Vars: 0 continuation index, 1 policy. */
  private def newBondTx(f: Flow, offer: UTXO, policy: Contract = null, delivery: UTXO = null, next: UTXO = null,
                        bond: UTXO = null, offerIn: InputUTXO = null, extra: Seq[InputUTXO] = Seq.empty,
                        data: Seq[InputUTXO] = Seq.empty, height: Int = -1): UnsignedTransaction = {
    val ctx = f.ctx
    val in = if (offerIn != null) offerIn else inputAt(offer, ctx, 1)
      .withCtxVar(0.toByte, ErgoValue.of(3)).withCtxVar(1.toByte, liqVar(policyOf(ctx, policy)))
    val deliveryOut = offerDelivery(if (delivery == null) f.unit else delivery, in.id,
      fractional = offer.parseCollReg[Long](3).nonEmpty)
    val funded = if (termsOf(offer).isEmpty || offer.parseCollReg[Long](3).isEmpty) minBox
      else 2L * minBox + pullFee + mintFee
    val nextOut = if (next != null) next else continuation(ctx, f.kind, offer,
      ergOut(f.kind, offer, funded, f.fee, priceOf(f), f.data(1)), priceOf(f))
    buildAt(ctx, if (height < 0) f.height else height, Seq(f.orderIn, in) ++ extra,
      Seq(deliveryOut, if (bond == null) f.bond else bond, f.principal, nextOut), executor(ctx).getAddress,
      dataInputs = data)
  }

  /** The highest yield the offer can demand and still pay `cost` for `units` of `whole` of a bond. */
  private def maxYield(repayment: Long, cost: Long, blocks: Long, units: Long = 1L, whole: Long = 1L): Long =
    ((BigInt(repayment) * units * year - BigInt(cost) * whole * year) / (BigInt(cost) * whole * blocks)).toLong

  for (kind <- kinds) {
    property(s"$kind new bond: an offer fills a standard order and the bond unit reaches its owner") {
      withCtx { ctx =>
        val f = flow(ctx, kind)
        val offer = offerBox(ctx, kind)
        val tx = accepts(executor(ctx), newBondTx(f, offer))
        tx.getOutputsToSpend.get(0).getErgoTree shouldBe lenderTree(ctx).ergoTree
        tx.getOutputsToSpend.get(0).getTokens.get(0).getId shouldBe f.asset
        tx.getOutputsToSpend.get(3).getErgoTree shouldBe marketOf(ctx, kind).offer.ergoTree
      }
    }

    property(s"$kind new bond: the yield test is exact, and the ERG batcher fee counts against it") {
      withCtx { ctx =>
        val f = flow(ctx, kind)
        val cost = if (kind == ErgBond) priceOf(f) + batchingFee else priceOf(f)
        val y = maxYield(f.data(0), cost, f.maturity - f.height)
        accepts(executor(ctx), newBondTx(f, offerBox(ctx, kind, Terms(yieldBps = y))))
        rejectsAtSigning(executor(ctx), newBondTx(f, offerBox(ctx, kind, Terms(yieldBps = y + 1L))))
      }
    }
  }

  property("curve: a segment's yield is exact, the ends are flat, and R5(0) is a floor under every point") {
    withCtx { ctx =>
      val f = flow(ctx, ErgBond)
      val d = f.maturity - f.height
      val y = maxYield(f.data(0), priceOf(f) + batchingFee, d)
      def fills(t: Terms): Unit = accepts(executor(ctx), newBondTx(f, offerBox(ctx, ErgBond, t)))
      def refuses(t: Terms): Unit = rejectsAtSigning(executor(ctx), newBondTx(f, offerBox(ctx, ErgBond, t),
        extra = Seq(funding(ctx, executor(ctx), 9))))
      // One point is flat everywhere; on a segment the bond sits at its midpoint, exactly y; one bps more refuses.
      fills(Terms(curve = Seq(y -> 1L)))
      refuses(Terms(curve = Seq((y + 1L) -> 1L)))
      fills(Terms(curve = Seq((y - 100L) -> (d - 100L), (y + 100L) -> (d + 100L))))
      refuses(Terms(curve = Seq((y - 99L) -> (d - 100L), (y + 101L) -> (d + 100L))))
      // At a breakpoint exactly, that point's yield.
      fills(Terms(curve = Seq(0L -> (d - 10L), y -> d, (y + 9000L) -> (d + 10L))))
      refuses(Terms(curve = Seq(0L -> (d - 10L), (y + 1L) -> d, (y + 9000L) -> (d + 10L))))
      // Below the first point, the first point's yield; above the last, the last's.
      fills(Terms(curve = Seq(y -> (d + 400L), (y + 9000L) -> (d + 500L))))
      refuses(Terms(curve = Seq((y + 1L) -> (d + 400L), 0L -> (d + 500L))))
      fills(Terms(curve = Seq((y + 9000L) -> (d - 500L), y -> (d - 400L))))
      refuses(Terms(curve = Seq(0L -> (d - 500L), (y + 1L) -> (d - 400L))))
      // R5(0) is a hard floor: a low curve cannot undercut it.
      fills(Terms(yieldBps = y, curve = Seq(0L -> 1L)))
      refuses(Terms(yieldBps = y + 1L, curve = Seq(0L -> 1L, 0L -> (d + 100L))))
      // Points must strictly increase in blocks left; up to 20 points, in pairs.
      refuses(Terms(curve = Seq(y -> (d + 100L), y -> (d - 100L))))
      refuses(Terms(curve = Seq(y -> d, y -> d)))
      val twenty = (1 to 20).map(i => y -> (i.toLong * 100L))
      fills(Terms(curve = twenty))
      refuses(Terms(curve = twenty :+ (y -> 2100L)))
      val odd = offerBox(ctx, ErgBond, Terms(curve = Seq(y -> 1L)))
      rejectsAtSigning(executor(ctx), newBondTx(f, odd.withRegNum(5, longsValue(termsOf(odd) :+ 5L: _*)),
        extra = Seq(funding(ctx, executor(ctx), 9))))
    }
  }

  property("new bond: maturity window, minimum fill, exact reserve and the order's own checks") {
    withCtx { ctx =>
      val f = flow(ctx, ErgBond)
      val blocks = f.maturity - f.height
      accepts(executor(ctx), newBondTx(f, offerBox(ctx, ErgBond, Terms(minBlocks = blocks, maxBlocks = blocks))))
      // The batcher fee has the 0.002 ERG floor every standard batching fee shares.
      accepts(executor(ctx), newBondTx(f, offerBox(ctx, ErgBond, Terms(batcherFee = 2000000L))))
      Seq(Terms(minBlocks = blocks + 1L), Terms(maxBlocks = blocks - 1L), Terms(minFill = priceOf(f) + 1L),
        Terms(reserve = batchingFee + 1L), Terms(yieldBps = -1L), Terms(batcherFee = -1L),
        Terms(batcherFee = 1999999L)).foreach { t =>
        // The executor's box keeps every variant buildable, so only the offer can refuse it.
        rejectsAtSigning(executor(ctx), newBondTx(f, offerBox(ctx, ErgBond, t), extra = Seq(funding(ctx, executor(ctx), 9))))
      }
      // The offer never fills an order that is not the standard order for its asset. The executor
      // brings the SigUSD principal so the transaction builds and only the offer can refuse it.
      val tokenFlow = flow(ctx, TokenBond)
      val ergOffer = offerBox(ctx, ErgBond)
      rejectsAtSigning(executor(ctx), newBondTx(tokenFlow, ergOffer, next = ergOffer.subValue(10L * minBox),
        extra = Seq(funding(ctx, executor(ctx), 9, slack, Seq(Token(SigUSD, 600L))))))
    }
  }

  property("new bond: only the fee, delivery, reserve and price leave, to a continuation that keeps every term") {
    withCtx { ctx =>
      kinds.foreach { kind =>
        val f = flow(ctx, kind)
        val offer = offerBox(ctx, kind)
        val next = continuation(ctx, kind, offer, ergOut(kind, offer, minBox, f.fee, priceOf(f), f.data(1)), priceOf(f))
        accepts(executor(ctx), newBondTx(f, offer, next = next))
        val keptTokens = if (kind == TokenBond) Seq(next.setTokens(Token(SigUSD, tokenCapital - priceOf(f) - 1L))) else Nil
        (Seq(next.subValue(1L), next.setContract(otherTree(ctx)), next.withRegNum(4, bytesValue(hashOf(otherTree(ctx)))),
          next.withRegNum(5, longsValue(1L, 1L, 100000L, batchingFee, batchingFee, 13000L, ctx.getHeight + 5000L, 1L, 30L, 0L, 1000000L)),
          next.withRegNum(6, bytesValue(offerRules(neverTrue(ctx)))), next.withRegNum(7, longsValue(1000L, pullFee, mintFee)),
          next.withRegNum(9, bytesValue(hashOf(otherTree(ctx))))) ++ keptTokens).foreach { bad =>
          rejectsAtSigning(executor(ctx), newBondTx(f, offer, next = bad))
        }
        // The unit itself, with its box minimum, to the owner only.
        Seq(f.unit.setContract(otherTree(ctx)), f.unit.subValue(1L)).foreach { bad =>
          rejectsAtSigning(executor(ctx), newBondTx(f, offer, delivery = bad))
        }
      }
    }
  }

  property("new bond: the policy expression is the one in R6, and it runs") {
    withCtx { ctx =>
      val f = flow(ctx, ErgBond)
      rejectsAtSigning(executor(ctx), newBondTx(f, offerBox(ctx, ErgBond), policy = neverTrue(ctx)))
      rejectsAtSigning(executor(ctx), newBondTx(f, offerBox(ctx, ErgBond, policy = neverTrue(ctx)), policy = neverTrue(ctx)))
    }
  }

  property("new bond: only one offer may take part in a fill") {
    withCtx { ctx =>
      val f = flow(ctx, ErgBond)
      val offer = offerBox(ctx, ErgBond)
      val second = inputAt(offer.addValue(1L), ctx, 5)
        .withCtxVar(0.toByte, ErgoValue.of(3)).withCtxVar(1.toByte, liqVar(alwaysTrue(ctx)))
      rejectsAtSigning(executor(ctx), newBondTx(f, offer, extra = Seq(second)))
    }
  }

  // ═══ DELIVERY INTO A MINT ═════════════════════════════════════════════════

  /** A mint request as the offer must deliver it: R4-R6 the bond asset's EIP-4, R7 owner, R8 offer R7, R9 offer R8. */
  private def requestBox(ctx: BlockchainContext, mint: Contract, asset: ErgoId, longs: Seq[Long],
                         owner: Contract = null, value: Long = 2L * minBox + pullFee + mintFee): UTXO =
    UTXO(mint, value, Seq(Token(asset, 1L)),
      eip4() ++ Seq(bytesValue(hashOf(if (owner == null) lenderTree(ctx) else owner)), longsValue(longs: _*),
        textsValue(metadata: _*)))

  property("delivery: a fill can put the unit into the standard or the Dutch mint the lender names, and a batcher mints") {
    withCtx { ctx =>
      val standard = Seq(1000L, pullFee, mintFee)
      val dutch = Seq(1000L, pullFee, mintFee, 15000L, 11000L, 500L, 500L, 100L)
      Seq(scripts(ctx).fractionalMint -> standard, marketOf(ctx, ErgBond).dutchMint -> dutch).foreach { case (mint, longs) =>
        val f = flow(ctx, ErgBond)
        val offer = offerBox(ctx, ErgBond, fractional = longs, mint = hashOf(mint))
        val request = requestBox(ctx, mint, f.asset, longs)
        val tx = accepts(executor(ctx), newBondTx(f, offer, delivery = request))
        val delivered = spendOutput(tx, 0)
        // Any batcher now runs the mint for the mint fee, with the bond's state box as data for the Dutch mint.
        val shares = UTXO(lenderTree(ctx), minBox, Seq(Token(delivered.id, 1000L)),
          Seq(textsValueItem(0), textsValueItem(1), textsValueItem(2)))
        val isDutch = longs.size == 8
        // Registers are dense, so a Dutch vault carrying R7 and R8 also carries an R6. The mint does not
        // read it and the vault ignores it until the pull sets the state.
        val vault = if (isDutch)
          UTXO(exchange(ctx).dutchVault, delivered.value - mintFee - minBox,
            Seq(Token(delivered.id, 1001L), Token(f.asset, 1L)),
            Seq(bytesValue(f.asset.getBytes), longsValue(1000L, 1000L, pullFee), ErgoValue.of(0.toByte),
              longsValue(f.data(0), 15000L, 11000L, 500L, 500L, 100L, 0L), bytesValue(Array.empty[Byte])))
        else UTXO(scripts(ctx).fractionalVault, delivered.value - mintFee - minBox,
            Seq(Token(delivered.id, 1001L), Token(f.asset, 1L)),
            Seq(bytesValue(f.asset.getBytes), longsValue(1000L, 1000L, pullFee)))
        val in = if (isDutch) delivered.withCtxVar(0.toByte, ErgoValue.of(0)) else delivered
        accepts(executor(ctx), build(ctx, Seq(in), Seq(shares, vault), executor(ctx).getAddress,
          dataInputs = if (isDutch) Seq(spendOutput(tx, 1)) else Seq.empty))
      }
    }
  }

  private def textsValueItem(i: Int): ErgoValue[_] = utf8(metadata(i))

  property("delivery: the request must name the owner, both term sets and the mint script, and be funded") {
    withCtx { ctx =>
      val longs = Seq(1000L, pullFee, mintFee)
      val mint = scripts(ctx).fractionalMint
      val f = flow(ctx, ErgBond)
      val offer = offerBox(ctx, ErgBond, fractional = longs, mint = hashOf(mint))
      val request = requestBox(ctx, mint, f.asset, longs)
      accepts(executor(ctx), newBondTx(f, offer, delivery = request))
      Seq(request.setContract(marketOf(ctx, ErgBond).dutchMint), request.subValue(1L),
        request.withRegNum(7, bytesValue(hashOf(otherTree(ctx)))), request.withRegNum(8, longsValue(999L, pullFee, mintFee)),
        request.withRegNum(9, textsValue("Renamed", metadata(1), metadata(2)))).foreach { bad =>
        rejectsAtSigning(executor(ctx), newBondTx(f, offer, delivery = bad))
      }
      // A plain delivery from an offer that asked for shares is refused too.
      rejectsAtSigning(executor(ctx), newBondTx(f, offer, delivery = f.unit.addValue(2L * minBox + pullFee + mintFee)))
    }
  }

  // ═══ EXISTING BOND OR SHARES, FROM AN ASK ═════════════════════════════════

  /** A live bond, 300 blocks into its term, and the box that minted its asset. */
  private case class Live(f: Flow, state: InputUTXO, height: Int, fill: SignedTransaction) {
    def blocks: Long = f.maturity - height
  }

  /** The order's id is the bond asset, and it depends on every order register, the rule included. */
  private def liveFlow(ctx: BlockchainContext, kind: Kind, liq: Contract): Flow =
    if (liq == null) flow(ctx, kind) else flow(ctx, kind, extra = Seq(14000L, 30L), liq = liq)

  private def live(ctx: BlockchainContext, kind: Kind, unit: UTXO = null, liq: Contract = null): Live = {
    val f = liveFlow(ctx, kind, liq)
    val fill = accepts(f.holder, standardFillTx(f, unit = unit))
    Live(f, spendOutput(fill, 1), f.height + 300, fill)
  }

  private def saleBox(ctx: BlockchainContext, kind: Kind, token: ErgoId, amount: Long, price: Long,
                      per: Long = 1L): UTXO =
    UTXO(marketOf(ctx, kind).saleOrder, minBox, Seq(Token(token, amount)),
      Seq(bytesValue(hashOf(otherTree(ctx))), longsValue(price, per, 1L, ctx.getHeight + 5000L)))

  private def payoutBox(ctx: BlockchainContext, kind: Kind, askId: ErgoId, units: Long, paid: Long): UTXO = {
    val regs = Seq(bytesValue(askId.getBytes), ErgoValue.of(units))
    if (kind == ErgBond) UTXO(otherTree(ctx), paid, Seq.empty[Token], regs)
    else UTXO(otherTree(ctx), minBox, Seq(Token(SigUSD, paid)), regs)
  }

  /**
   * The offer buys `units` of the ask's token at `price` per unit. Inputs: 0 the ask, 1 the offer.
   * Outputs: 0 payout, 1 delivery, 2 offer continuation, then the ask's continuation if any is left.
   */
  private def buyTx(l: Live, offer: UTXO, ask: UTXO, units: Long, paid: Long, request: InputUTXO = null,
                    origin: Array[Byte] = null, state: InputUTXO = null, delivery: UTXO = null,
                    payout: UTXO = null, askNext: UTXO = null, policy: Contract = null,
                    data: Seq[InputUTXO] = Seq.empty, height: Int = -1,
                    askVars: Seq[(Byte, ErgoValue[_])] = Seq.empty, offerNext: UTXO = null): UnsignedTransaction = {
    val ctx = l.f.ctx
    val kind = l.f.kind
    val askIn = inputAt(ask, ctx, 2)
    val token = ask.tokens.head.id
    val left = ask.tokens.head.amount - units
    val nextAsk = if (askNext != null) askNext else if (left > 0L) ask.setTokens(Token(token, left))
      .withRegNum(if (ask.contract.ergoTree == marketOf(ctx, kind).pricedAsk.ergoTree) 8 else 6,
        bytesValue(askIn.id.getBytes)) else null
    val askBase = askVars.foldLeft(askIn.withCtxVar(0.toByte, ErgoValue.of(0))) { case (in, (k, v)) => in.withCtxVar(k, v) }
    val askWithVars = if (nextAsk == null) askBase else askBase.withCtxVar(1.toByte, ErgoValue.of(3))
    val base = inputAt(offer, ctx, 1)
      .withCtxVar(0.toByte, ErgoValue.of(2)).withCtxVar(1.toByte, liqVar(policyOf(ctx, policy)))
      .withCtxVar(2.toByte, ErgoValue.of(0)).withCtxVar(3.toByte, ErgoValue.of(0))
      .withCtxVar(4.toByte, bytesValue(if (origin == null) l.f.orderIn.bytes else origin))
      .withCtxVar(5.toByte, ErgoValue.of(1)).withCtxVar(7.toByte, ErgoValue.of(0))
    val offerIn = if (request == null) base else base.withCtxVar(6.toByte, bytesValue(request.bytes))
    val pay = if (payout == null) payoutBox(ctx, kind, askIn.id, units, paid) else payout
    val rawDelivery = if (delivery == null) UTXO(lenderTree(ctx), minBox, Seq(Token(token, units))) else delivery
    val deliver = offerDelivery(rawDelivery, offerIn.id,
      fractional = request == null && offer.parseCollReg[Long](3).nonEmpty)
    val next = if (offerNext != null) offerNext else
      continuation(ctx, kind, offer, ergOut(kind, offer, minBox, 0L, paid, minBox), paid)
    buildAt(ctx, if (height < 0) l.height else height, Seq(askWithVars, offerIn),
      Seq(pay, deliver, next) ++ Option(nextAsk).toSeq, executor(ctx).getAddress,
      dataInputs = Seq(if (state == null) l.state else state) ++ data)
  }

  /** A sale price that clears a 0 bps offer: just under the repayment, less the ERG fee. */
  private def unitPrice(kind: Kind): Long = if (kind == ErgBond) 6500000000L else 650L

  for (kind <- kinds) {
    property(s"$kind existing bond: an offer buys a verified bond unit from a sale order, with an exact yield") {
      withCtx { ctx =>
        val l = live(ctx, kind)
        val price = unitPrice(kind)
        val ask = saleBox(ctx, kind, l.f.asset, 1L, price)
        accepts(executor(ctx), buyTx(l, offerBox(ctx, kind), ask, 1L, price))
        val cost = if (kind == ErgBond) price + batchingFee else price
        val y = maxYield(l.f.data(0), cost, l.blocks)
        accepts(executor(ctx), buyTx(l, offerBox(ctx, kind, Terms(yieldBps = y)), ask, 1L, price))
        rejectsAtSigning(executor(ctx), buyTx(l, offerBox(ctx, kind, Terms(yieldBps = y + 1L)), ask, 1L, price))
      }
    }
  }

  for (kind <- kinds) property(s"$kind existing bond: each link from the ask to the order is the offer's own check, whatever the ask allows") {
    withCtx { ctx =>
      val l = live(ctx, kind)
      val (f, offer, price) = (l.f, offerBox(ctx, kind), unitPrice(kind))
      val ask = saleBox(ctx, kind, f.asset, 1L, price)
      val askId = inputAt(ask, ctx, 2).id
      val pay = payoutBox(ctx, kind, askId, 1L, price)
      // The offer is input 1. Its script is run alone, so the ask cannot refuse in its place.
      def ok(tx: UnsignedTransaction): Boolean = scriptAllows(tx, 1)
      def no(why: String, tx: UnsignedTransaction): Unit = withClue(s"$why: ")(ok(tx) shouldBe false)
      val spare = Seq(Token(f.asset, 1L))
      ok(buyTx(l, offer, ask, 1L, price)) shouldBe true
      // Only the committed policy runs, for a new bond and for one bought: a batcher's own would allow anything.
      val strict = offerBox(ctx, kind, policy = neverTrue(ctx))
      no("another policy", buyTx(l, strict, ask, 1L, price))
      scriptAllows(newBondTx(f, offer), 1) shouldBe true
      withClue("another policy, new bond: ")(scriptAllows(newBondTx(f, strict), 1) shouldBe false)
      withClue("a unit of something else: ")(scriptAllows(newBondTx(f, offer, delivery = f.unit.setTokens(Token(collateralToken, 1L)),
        extra = Seq(funding(ctx, executor(ctx), 9, slack, Seq(Token(collateralToken, 1L))))), 1) shouldBe false)
      no("paid to another script", buyTx(l, offer, ask, 1L, price, payout = pay.setContract(contractOf(executor(ctx)))))
      no("another ask's tag", buyTx(l, offer, ask, 1L, price, payout = pay.withRegNum(4, bytesValue(originOrderId))))
      no("the payout names more units", buyTx(l, offer, ask, 1L, price, payout = pay.withRegNum(5, ErgoValue.of(2L))))
      no("another order's bytes", buyTx(l, offer, ask, 1L, price, origin = inputAt(f.order.addValue(1L), ctx, 0).bytes))
      no("a settled bond", buyTx(l, offer, ask, 1L, price, state = inputAt(l.state.toUTXO.setContract(scripts(ctx).vault), ctx, 31)))
      no("a bond look-alike", buyTx(l, offer, ask, 1L, price, state = inputAt(l.state.toUTXO.setContract(otherTree(ctx)), ctx, 31)))
      no("a box with one unit", buyTx(l, offer, ask, 1L, price, state = inputAt(l.state.toUTXO.setTokens(spare ++ f.collateral: _*), ctx, 31)))
      // A bond asset minted by a box that was no order, with everything else in place.
      def minted(order: UTXO): UnsignedTransaction = {
        val fake = inputAt(order, ctx, 0)
        buyTx(l, offer, saleBox(ctx, kind, fake.id, 1L, price), 1L, price, origin = fake.bytes,
          state = inputAt(l.state.toUTXO.setTokens(Token(fake.id, 2L) +: f.collateral: _*), ctx, 31))
      }
      ok(minted(f.order.addValue(1L))) shouldBe true
      no("an asset no order minted", minted(f.order.setContract(otherTree(ctx))))
      val next = continuation(ctx, kind, offer, ergOut(kind, offer, minBox, 0L, price, minBox), price)
      ok(buyTx(l, offer, ask, 1L, price, offerNext = next)) shouldBe true
      no("share metadata changed", buyTx(l, offer, ask, 1L, price, offerNext = next.withRegNum(8, textsValue("x"))))
      no("an old continuation's tag", buyTx(l, offer, ask, 1L, price, offerNext = next.withRegNum(6, bytesValue(
        next.parseCollReg[Byte](2).take(64) ++ originOrderId))))
    }
  }

  property("existing bond: a refreshed bond is still its asset's state box, so an offer buys its unit as before") {
    withCtx { ctx =>
      for (kind <- kinds) {
        val f = flow(ctx, kind, fixedMaturity = ctx.getHeight.toLong + 700000L)
        val fill = accepts(f.holder, standardFillTx(f))
        val bond = spendOutput(fill, 1)
        val at = f.height + 525601
        val refreshed = spendOutput(accepts(executor(ctx), buildAt(ctx, at, Seq(bond.withCtxVar(9.toByte, ErgoValue.of(0))),
          Seq(bond.toUTXO.subValue(10000000L).setCreationHeight(at - 60)), executor(ctx).getAddress)), 0)
        val l = Live(f, refreshed, at + 5, fill)
        val price = unitPrice(kind)
        val ask = saleBox(ctx, kind, f.asset, 1L, price).withRegNum(5, longsValue(price, 1L, 1L, at + 1000L))
        accepts(executor(ctx), buyTx(l, offerBox(ctx, kind, Terms(expiry = at + 1000L, maxBlocks = 1000000L)), ask, 1L, price))
      }
    }
  }

  property("existing bond: the origin must hash to the asset and be a standard order, and the bond must be live") {
    withCtx { ctx =>
      val l = live(ctx, ErgBond)
      val price = unitPrice(ErgBond)
      val offer = offerBox(ctx, ErgBond)
      val ask = saleBox(ctx, ErgBond, l.f.asset, 1L, price)
      accepts(executor(ctx), buyTx(l, offer, ask, 1L, price))
      // Bytes of some other box: they do not hash to the asset id.
      rejectsAtSigning(executor(ctx), buyTx(l, offer, ask, 1L, price, origin = l.state.bytes))
      // A settled bond is not bought: its 2 units sit in the vault.
      val vault = spendOutput(accepts(l.f.owner, standardRepayTx(l.f, repayInput(l.state))), 0)
      rejectsAtSigning(executor(ctx), buyTx(l, offer, ask, 1L, price, state = vault))
      // A hand-made asset: minted by a box that is not an order, with a hand-made "bond" holding 2 units.
      val fakeOrigin = inputAt(UTXO(otherTree(ctx), minBox), ctx, 11)
      val fake = fakeOrigin.id
      val fakeState = inputAt(l.state.toUTXO.setTokens(Token(fake, 2L) +: l.state.tokens.drop(1): _*), ctx, 12)
      val fakeAsk = saleBox(ctx, ErgBond, fake, 1L, price)
      rejectsAtSigning(executor(ctx), buyTx(l, offer, fakeAsk, 1L, price, origin = fakeOrigin.bytes, state = fakeState))
      // Past the offer's maturity window.
      rejectsAtSigning(executor(ctx), buyTx(l, offerBox(ctx, ErgBond, Terms(maxBlocks = l.blocks - 1L)), ask, 1L, price))
    }
  }

  for (kind <- kinds) {
    property(s"$kind existing bond and shares: liquidation reserve must meet the offer's R5(4) floor") {
      withCtx { ctx =>
        def liveWithFee(fee: Long, unit: UTXO = null): Live = {
          val f = flow(ctx, kind, fee = fee)
          val fill = accepts(f.holder, standardFillTx(f, unit = unit))
          Live(f, spendOutput(fill, 1), f.height + 300, fill)
        }
        val price = unitPrice(kind)
        // Whole-bond secondary buy: fee == reserve and fee > reserve accept; 0 and reserve - 1 reject.
        Seq(batchingFee, batchingFee + 1000000L).foreach { fee =>
          val l = liveWithFee(fee)
          accepts(executor(ctx), buyTx(l, offerBox(ctx, kind, Terms(reserve = batchingFee)),
            saleBox(ctx, kind, l.f.asset, 1L, price), 1L, price))
        }
        Seq(0L, batchingFee - 1L).foreach { fee =>
          val l = liveWithFee(fee)
          val ask = saleBox(ctx, kind, l.f.asset, 1L, price)
          rejectsAtSigning(executor(ctx), buyTx(l, offerBox(ctx, kind, Terms(reserve = batchingFee)), ask, 1L, price))
          // Same bond succeeds when the offer itself allows fee == 0, proving rejection is at lender(0) >= terms(4).
          accepts(executor(ctx), buyTx(l, offerBox(ctx, kind, Terms(reserve = 0L)), ask, 1L, price))
        }
        // Secondary Dutch shares backed by a 0-reserve bond are rejected too.
        val zeroFlow = flow(ctx, kind, fee = 0L)
        val zeroLive = liveWithFee(0L, unit = requestBox(ctx, shareMint(ctx, kind), zeroFlow.asset, shareLongs(1000L)))
        val zeroWrapped = Wrapped(zeroLive, spendOutput(zeroLive.fill, 0), 1000L)
        val paid = if (kind == ErgBond) 195000000L else 20L
        rejectsAtSigning(executor(ctx), shareBuy(zeroWrapped, offerBox(ctx, kind, Terms(reserve = batchingFee)), 30L, paid))
        accepts(executor(ctx), shareBuy(zeroWrapped, offerBox(ctx, kind, Terms(reserve = 0L)), 30L, paid))
      }
    }
  }

  property("existing bond: the ask convention, with the payout paying for exactly the units delivered") {
    withCtx { ctx =>
      val l = live(ctx, ErgBond)
      val price = unitPrice(ErgBond)
      val offer = offerBox(ctx, ErgBond)
      val ask = saleBox(ctx, ErgBond, l.f.asset, 1L, price)
      val askId = inputAt(ask, ctx, 2).id
      val pay = payoutBox(ctx, ErgBond, askId, 1L, price)
      Seq(pay.setContract(lenderTree(ctx)), pay.withRegNum(4, bytesValue(originOrderId)),
        pay.withRegNum(5, ErgoValue.of(2L))).foreach { bad =>
        rejectsAtSigning(executor(ctx), buyTx(l, offer, ask, 1L, price, payout = bad))
      }
      // The delivery goes to the owner.
      rejectsAtSigning(executor(ctx), buyTx(l, offer, ask, 1L, price,
        delivery = UTXO(otherTree(ctx), minBox, Seq(Token(l.f.asset, 1L)))))
    }
  }

  // ─── shares ───────────────────────────────────────────────────────────────

  private case class Wrapped(l: Live, request: InputUTXO, shares: Long) {
    def shareId: ErgoId = request.id
  }

  /** The share mint offers buy from: the market's Dutch-pair mint. */
  private def shareMint(ctx: BlockchainContext, kind: Kind): Contract = marketOf(ctx, kind).dutchMint

  /** Selective request terms for `n` shares: 150% falling to 100% over 300 blocks, held until 500, threshold 100. */
  private def shareLongs(n: Long): Seq[Long] = Seq(n, pullFee, mintFee, 15000L, 10000L, 300L, 500L, 100L)

  /** A bond whose unit went into a mint request at the fill; the request's id is the share id. */
  private def wrapped(ctx: BlockchainContext, kind: Kind, mint: Contract, longs: Seq[Long],
                      liq: Contract = null): Wrapped = {
    val probe = liveFlow(ctx, kind, liq)
    val l = live(ctx, kind, unit = requestBox(ctx, mint, probe.asset, longs), liq = liq)
    Wrapped(l, spendOutput(l.fill, 0), longs.head)
  }

  private def shareBuy(w: Wrapped, offer: UTXO, units: Long, paid: Long, askAmount: Long = 100L,
                       delivered: Long = -1L): UnsignedTransaction = {
    val ctx = w.l.f.ctx
    // The ask's own limit is tiny, so the offer's yield decides each case.
    val ask = saleBox(ctx, w.l.f.kind, w.shareId, askAmount, 1L, per = 1000L)
    val give = if (delivered < 0L) units else delivered
    buyTx(w.l, offer, ask, units, paid, request = w.request,
      delivery = UTXO(lenderTree(ctx), minBox, Seq(Token(w.shareId, give))))
  }

  property("token budgets: minimum fill uses original capital, with an enforced 1% floor") {
    withCtx { ctx =>
      val w = wrapped(ctx, TokenBond, shareMint(ctx, TokenBond), shareLongs(1000L))
      // The larger reward budget makes a 0.9% fill pay over 0.002 ERG, isolating the size check.
      val o = offerBox(ctx, TokenBond, Terms(rewardBudget = 300000000L))
      accepts(executor(ctx), shareBuy(w, o, 15L, 10L))
      rejectsAtSigning(executor(ctx), shareBuy(w, o, 14L, 9L))
      rejectsAtSigning(executor(ctx), shareBuy(w, offerBox(ctx, TokenBond, Terms(minFillBps = 99L)), 30L, 20L))
      rejectsAtSigning(executor(ctx), shareBuy(w, offerBox(ctx, TokenBond, Terms(minFillBps = 10001L)), 30L, 20L))
      val first = accepts(executor(ctx), shareBuy(w, o, 750L, 500L, askAmount = 1000L))
      val rest = spendOutput(first, 2).toUTXO
      val second = accepts(executor(ctx), shareBuy(w, rest, 15L, 10L))
      val last = spendOutput(second, 2)
      termsOf(rest).drop(11) shouldBe termsOf(o).drop(11)
      last.parseCollReg[Long](1).toSeq shouldBe termsOf(o)
      // The 1% fill still pays 1% of the original reward budget, after half the capital was spent.
      rest.value - last.value shouldBe 3000000L + 2L * minBox
      rejectsAtSigning(executor(ctx), shareBuy(w, rest, 14L, 9L))
    }
  }

  property("token budgets: all ERG outflow fits the exact pro rata cap, and budget terms cannot change") {
    withCtx { ctx =>
      val w = wrapped(ctx, TokenBond, shareMint(ctx, TokenBond), shareLongs(1000L))
      val base = offerBox(ctx, TokenBond)
      // A 1% fill releases 0.002 reward + two 0.001 box allowances = exactly 1% of 0.4 ERG.
      val terms = termsOf(base).updated(12, 400000000L)
      val o = base.withRegNum(5, longsValue(terms: _*))
      val tx = accepts(executor(ctx), shareBuy(w, o, 15L, 10L))
      val next = spendOutput(tx, 2).toUTXO
      o.value - next.value shouldBe 4000000L
      rejectsAtSigning(executor(ctx), shareBuy(w,
        o.withRegNum(5, longsValue(terms.updated(12, 399999999L): _*)), 15L, 10L))
      val ask = saleBox(ctx, TokenBond, w.shareId, 100L, 1L, per = 1000L)
      (11 to 14).foreach { i =>
        // The new fields, like every other offer term, are immutable through its continuation.
        val changed = next.withRegNum(5, longsValue(terms.updated(i, terms(i) + 1L): _*))
        rejectsAtSigning(executor(ctx), buyTx(w.l, o, ask, 15L, 10L, request = w.request, offerNext = changed))
      }
    }
  }

  property("token rewards: undersized calculated fees reject instead of rounding up; splitting earns no extra reward") {
    withCtx { ctx =>
      val w = wrapped(ctx, TokenBond, shareMint(ctx, TokenBond), shareLongs(1000L))
      val small = offerBox(ctx, TokenBond, Terms(rewardBudget = 100000000L))
      rejectsAtSigning(executor(ctx), shareBuy(w, small, 15L, 10L))
      accepts(executor(ctx), shareBuy(w, small, 30L, 20L))
      val o = offerBox(ctx, TokenBond, Terms(rewardBudget = 200000099L))
      val whole = accepts(executor(ctx), shareBuy(w, o, 50L, 30L))
      val first = accepts(executor(ctx), shareBuy(w, o, 20L, 11L))
      val rest = spendOutput(first, 2).toUTXO
      val second = accepts(executor(ctx), shareBuy(w, rest, 30L, 19L))
      val wholeFee = o.value - spendOutput(whole, 2).value - 2L * minBox
      val splitFee = o.value - spendOutput(second, 2).value - 4L * minBox
      splitFee should be <= wholeFee
      splitFee shouldBe feeOf(TokenBond, o, 11L) + feeOf(TokenBond, o, 19L)
    }
  }

  for (kind <- kinds) {
    property(s"$kind shares: Selective shares are bought pro rata to the repayment, with an exact yield") {
      withCtx { ctx =>
        val w = wrapped(ctx, kind, shareMint(ctx, kind), shareLongs(1000L))
        val units = 30L
        val paid = if (kind == ErgBond) 195000000L else 20L
        accepts(executor(ctx), shareBuy(w, offerBox(ctx, kind), units, paid))
        val cost = if (kind == ErgBond) paid + batchingFee else paid
        val y = maxYield(w.l.f.data(0), cost, w.l.blocks, units, 1000L)
        accepts(executor(ctx), shareBuy(w, offerBox(ctx, kind, Terms(yieldBps = y)), units, paid))
        rejectsAtSigning(executor(ctx), shareBuy(w, offerBox(ctx, kind, Terms(yieldBps = y + 1L)), units, paid))
      }
    }
  }

  property("shares: an offer is never charged for shares it did not receive") {
    withCtx { ctx =>
      val w = wrapped(ctx, ErgBond, shareMint(ctx, ErgBond), shareLongs(1000L))
      val offer = offerBox(ctx, ErgBond)
      accepts(executor(ctx), shareBuy(w, offer, 30L, 195000000L))
      // The ask sells 30 and states 30, but only 29 reach the offer.
      rejectsAtSigning(executor(ctx), shareBuy(w, offer, 30L, 195000000L, delivered = 29L))
      // More shares than the bond has.
      val all = wrapped(ctx, ErgBond, shareMint(ctx, ErgBond), shareLongs(10L))
      rejectsAtSigning(executor(ctx), shareBuy(all, offer, 11L, 7700000000L, askAmount = 11L))
    }
  }

  property("shares: only Dutch-pair shares are bought, within the lender's floor and expiry bounds") {
    withCtx { ctx =>
      val dutch = marketOf(ctx, ErgBond).dutchMint
      // Falls for 300 blocks and holds until 500: the offer bounds the 500, the holders' longest wait.
      val w = wrapped(ctx, ErgBond, dutch, Seq(1000L, pullFee, mintFee, 15000L, 10000L, 300L, 500L, Long.MaxValue))
      def offer(floor: Long, expiry: Long): UTXO = offerBox(ctx, ErgBond, Terms(auctionFloor = floor, auctionExpiry = expiry))
      accepts(executor(ctx), shareBuy(w, offer(10000L, 500L), 30L, 195000000L))
      accepts(executor(ctx), shareBuy(w, offer(0L, 1000000L), 30L, 195000000L))
      Seq(offer(10001L, 500L), offer(10000L, 499L), offer(10000L, 300L), offer(0L, 0L)).foreach { o =>
        rejectsAtSigning(executor(ctx), shareBuy(w, o, 30L, 195000000L))
      }
      // Plain fractional shares pay a liquidated bond's collateral in kind: no offer buys them, at any bounds.
      val plain = wrapped(ctx, ErgBond, scripts(ctx).fractionalMint, Seq(1000L, pullFee, mintFee))
      rejectsAtSigning(executor(ctx), shareBuy(plain, offer(0L, 1000000L), 30L, 195000000L))
      // A request under a script that is not the Dutch mint.
      val neither = wrapped(ctx, ErgBond, otherTree(ctx), shareLongs(1000L))
      rejectsAtSigning(executor(ctx), shareBuy(neither, offer(0L, 1000000L), 30L, 195000000L))
      // The Dutch mint compiled for the other repayment asset is not this offer's.
      val tokenDutch = wrapped(ctx, ErgBond, marketOf(ctx, TokenBond).dutchMint, shareLongs(1000L))
      rejectsAtSigning(executor(ctx), shareBuy(tokenDutch, offer(0L, 1000000L), 30L, 195000000L))
    }
  }

  // ─── from a yield ask ─────────────────────────────────────────────────────

  /** The buyer yield of the yield asks below, in bps per 262800 blocks: 1000%, flat. */
  private val askYield: Long = 100000L

  /** A yield ask for `amount` of `token`, `whole` of which make one bond, at a flat `askYield` around `at`. */
  private def pricedAskBox(ctx: BlockchainContext, kind: Kind, token: ErgoId, amount: Long, whole: Long,
                           asset: ErgoId, at: Long): UTXO =
    UTXO(marketOf(ctx, kind).pricedAsk, minBox, Seq(Token(token, amount)),
      Seq(bytesValue(hashOf(otherTree(ctx))),
        longsValue(1L, 1000000000L, 1L, ctx.getHeight + 5000L, whole, at - 10L, askYield, at + 10L, askYield),
        bytesValue(marketOf(ctx, kind).yieldPricing.hashedValueBytes), bytesValue(asset.getBytes)))

  /** The yield price of `sold` of `whole` at the live bond's height, rounded up as the expression requires. */
  private def yieldPrice(l: Live, sold: Long, whole: Long): Long =
    ceilDiv(BigInt(sold) * l.f.data(0) * year, BigInt(whole) * (year + BigInt(askYield) * l.blocks))

  for (kind <- kinds) {
    property(s"$kind from a yield ask: an offer buys a unit and shares, each side running its own expression") {
      withCtx { ctx =>
        val policy = marketOf(ctx, kind).policy
        val offer = offerBox(ctx, kind, policy = policy)
        val askVars = Seq[(Byte, ErgoValue[_])](2.toByte -> liqVar(marketOf(ctx, kind).yieldPricing), 3.toByte -> ErgoValue.of(0))
        // A whole unit: the ask's pricing expression and the offer's policy share the state box.
        val l = live(ctx, kind, liq = oracleRuleOf(ctx, kind))
        val unitAsk = pricedAskBox(ctx, kind, l.f.asset, 1L, 1L, l.f.asset, l.height)
        val unitPrice = yieldPrice(l, 1L, 1L)
        def unitTx(paid: Long): UnsignedTransaction = buyTx(l, offer, unitAsk, 1L, paid, policy = policy,
          askVars = askVars, data = Seq(oracleBox(l.f, created = l.height)))
        accepts(executor(ctx), unitTx(unitPrice))
        rejectsAtSigning(executor(ctx), unitTx(unitPrice - 1L))
        // 30 of 1000 shares: the offer also reads the mint request's bytes. The heaviest match there is.
        val w = wrapped(ctx, kind, shareMint(ctx, kind), shareLongs(1000L), liq = oracleRuleOf(ctx, kind))
        val shareAsk = pricedAskBox(ctx, kind, w.shareId, 100L, 1000L, w.l.f.asset, w.l.height)
        val sharePrice = yieldPrice(w.l, 30L, 1000L)
        def shareTx(paid: Long): UnsignedTransaction = buyTx(w.l, offer, shareAsk, 30L, paid, request = w.request,
          policy = policy, askVars = askVars, data = Seq(oracleBox(w.l.f, created = w.l.height)))
        accepts(executor(ctx), shareTx(sharePrice))
        rejectsAtSigning(executor(ctx), shareTx(sharePrice - 1L))
      }
    }
  }

  // ═══ COLLATERAL POLICY ════════════════════════════════════════════════════

  /** A new-bond fill under the real policy, with the bond on the oracle rule and one fresh oracle. */
  private def policyTx(ctx: BlockchainContext, kind: Kind, floor: Long = 13000L, maxAge: Long = 30L,
                       extra: Seq[Long] = Seq(14000L, 30L), liq: Contract = null, created: Int = -1,
                       oracle: Boolean = true, price: Long = 500000000L, repayment: Long = -1L,
                       collateral: Seq[Token] = defaultCollateral): UnsignedTransaction = {
    val f = flow(ctx, kind, collateral = collateral, extra = extra, liq = if (liq == null) oracleRuleOf(ctx, kind) else liq, repayment = repayment)
    val policy = marketOf(ctx, kind).policy
    newBondTx(f, offerBox(ctx, kind, Terms(floorBps = floor, maxAge = maxAge), policy = policy), policy = policy,
      data = if (oracle) Seq(oracleBox(f, price, created = if (created < 0) f.height else created)) else Seq.empty)
  }

  property("policy: collateral must cover the bond's own ratio now, and that ratio the lender's floor") {
    withCtx { ctx =>
      // ERG: 10 ERG of collateral against a 7 ERG repayment is 142.857%.
      accepts(executor(ctx), policyTx(ctx, ErgBond, floor = 14285L, extra = Seq(14285L, 30L)))
      // At its own ratio it is not liquidatable. A hair above it is, at once, for 105% at a price that may lag.
      rejectsAtSigning(executor(ctx), policyTx(ctx, ErgBond, floor = 13000L, extra = Seq(14286L, 30L)))
      rejectsAtSigning(executor(ctx), policyTx(ctx, ErgBond, floor = 13000L, extra = Seq(1000000L, 30L)))
      rejectsAtSigning(executor(ctx), policyTx(ctx, ErgBond, floor = 14286L, extra = Seq(14285L, 30L)))
      // SigUSD: 10 ERG at 0.5 ERG per USD is $20 against 700 raw SigUSD ($7): 285.714%.
      accepts(executor(ctx), policyTx(ctx, TokenBond, floor = 28571L, extra = Seq(28571L, 30L)))
      rejectsAtSigning(executor(ctx), policyTx(ctx, TokenBond, floor = 13000L, extra = Seq(28572L, 30L)))
    }
  }

  property("policy: a borrower cannot take a loan and liquidate it in the same block") {
    withCtx { ctx =>
      for (kind <- Seq[Kind](ErgBond, TokenBond); ratio <- Seq(13000L, 14285L, 20000L, 28571L, 30000L, 500000L)) withClue(s"$kind $ratio: ") {
        val f = flow(ctx, kind, extra = Seq(ratio, 30L), liq = oracleRuleOf(ctx, kind))
        val bond = spendOutput(filled(f), 1)
        val protocol = new org.lithosprotocol.sigmafi.standard.StandardProtocol(ZcStandardSpecBase.compiled(ctx))
        val liquidatable = protocol.belowOwnRatio(protocol.asBond(bond).get, 500000000L)
        if (liquidatable) rejectsAtSigning(executor(ctx), policyTx(ctx, kind, extra = Seq(ratio, 30L)))
        else {
          accepts(executor(ctx), policyTx(ctx, kind, extra = Seq(ratio, 30L)))
          val start = SalePricing.earlyStart(ratio, unpriced = true)
          // 10 ERG covers 110% of 7 ERG by itself, so that loan would be split. The other would go on sale.
          val (vault, back) = settledBy(f, bond, start) match {
            case Split(ergs, proceeds, Some((nano, rest))) => (vaultBox(f, bond.id, ergs, proceeds, 1.toByte).setCreationHeight(f.height), Some(borrowerPart(f, bond, nano, rest)))
            case _ => (sellingBox(f, bond, start, f.height), None)
          }
          rejectsAtSigning(executor(ctx), settleTx(f, bond, f.height, vault, back, Seq(oracleBox(f))))
          // The refusal is the ratio's: with a dollar at 50 ERG the same settlement passes.
          if (kind == TokenBond) accepts(executor(ctx), settleTx(f, bond, f.height, vault, back, Seq(oracleBox(f, 50000000000L))))
        }
      }
    }
  }

  property("policy: a SigUSD borrower who liquidates their own loan after one small oracle move pays 110% in SigUSD, not ERG at $1") {
    withCtx { ctx =>
      // The record of 30 December 2026: SigUSD trades over $1, so ERG at the oracle's price is a cheap way to pay for it.
      val (price0, price1) = (500000000L, 501050000L) // ERG down 0.21%, the median update
      // $6.00 lent, $6.03 owed, 10 ERG = $20 of collateral: 331.67%. The borrower names 33167 as their own ratio.
      val f = flow(ctx, TokenBond, extra = Seq(33167L, 30L), liq = oracleRuleOf(ctx, TokenBond), repayment = 603L)
      val policy = marketOf(ctx, TokenBond).policy
      val fill = accepts(executor(ctx), newBondTx(f, offerBox(ctx, TokenBond, Terms(floorBps = 15000L), policy = policy), policy = policy,
        data = Seq(oracleBox(f, price0, created = f.height))))
      val bond = spendOutput(fill, 1)
      val nano = bond.value - f.fee
      val at = f.height + 8
      val data = Seq(oracleBox(f, price1, created = at))
      for (cents <- Seq(634L, 664L)) {
        val owed = cents * price1 / 100L
        rejectsAtSigning(f.owner, settleTx(f, bond, at, vaultBox(f, bond.id, owed, Seq.empty, 1.toByte).setCreationHeight(at),
          Some(borrowerPart(f, bond, nano - owed, bond.tokens.drop(1))), data, by = f.owner))
      }
      val start = SalePricing.earlyStart(33167L, unpriced = true)
      val sale = onSale(f, spendOutput(accepts(f.owner, settleTx(f, bond, at, sellingBox(f, bond, start, at), None, data, by = f.owner)), 0), start, at, bond.id)
      rejectsAtSigning(f.owner, sale.tx(at, Whole, sale.sold(at, 663L), Some(sale.back(at, Whole, 0L)), by = f.owner))
      accepts(f.owner, sale.tx(at, Whole, sale.sold(at, 664L), Some(sale.back(at, Whole, 0L)), by = f.owner))
    }
  }

  property("policy: the fee reserve may be worth at most the rule's 5% charge") {
    withCtx { ctx =>
      // The specs' reserve is 0.005 ERG: 5% of 0.1 ERG, or of $0.20 at 0.5 ERG per USD.
      batchingFee shouldBe 5000000L
      // Judged alone, with the policy as the whole script of a box shaped like an offer, so no yield or price test interferes.
      def judged(kind: Kind, repayment: Long, price: Long = 500000000L): UnsignedTransaction = {
        val f = flow(ctx, kind, extra = Seq(13000L, 30L), liq = oracleRuleOf(ctx, kind), repayment = repayment)
        val offer = offerBox(ctx, kind, Terms(floorBps = 13000L), policy = marketOf(ctx, kind).policy)
        val shell = inputAt(UTXO(marketOf(ctx, kind).policy, 100 * minBox, offer.tokens.take(0), offer.registers), ctx, 5)
        buildAt(ctx, f.height, Seq(shell, funding(ctx, f.holder, 1, slack, Seq(Token(f.asset, 2L)) ++ f.collateral)),
          Seq(UTXO(lenderTree(ctx), minBox), f.bond), f.holder.getAddress, dataInputs = Seq(oracleBox(f, price)))
      }
      accepts(lender(ctx), judged(ErgBond, 100000000L))
      rejectsAtSigning(lender(ctx), judged(ErgBond, 99999999L))
      accepts(lender(ctx), judged(TokenBond, 20L))
      rejectsAtSigning(lender(ctx), judged(TokenBond, 19L))
      // ERG worth twice as much in dollars doubles the smallest loan.
      accepts(lender(ctx), judged(TokenBond, 40L, 250000000L))
      rejectsAtSigning(lender(ctx), judged(TokenBond, 39L, 250000000L))
    }
  }

  property("policy: the bond's own rule must be the oracle rule, fire at the floor, and accept the lender's oracle age") {
    withCtx { ctx =>
      accepts(executor(ctx), policyTx(ctx, ErgBond, floor = 13000L, extra = Seq(13000L, 30L)))
      Seq(Seq(12999L, 30L), Seq(14000L, 29L), Seq(14000L, 100001L), Seq(14000L)).foreach { extra =>
        rejectsAtSigning(executor(ctx), policyTx(ctx, ErgBond, extra = extra))
      }
      accepts(executor(ctx), policyTx(ctx, ErgBond, extra = Seq(14000L, 100000L)))
      rejectsAtSigning(executor(ctx), policyTx(ctx, ErgBond, liq = scripts(ctx).auction))
      rejectsAtSigning(executor(ctx), policyTx(ctx, ErgBond, liq = alwaysTrue(ctx)))
    }
  }

  property("policy: the oracle must be present, unique and within the lender's age") {
    withCtx { ctx =>
      val f = flow(ctx, ErgBond)
      accepts(executor(ctx), policyTx(ctx, ErgBond, created = f.height - 30))
      rejectsAtSigning(executor(ctx), policyTx(ctx, ErgBond, created = f.height - 31))
      rejectsAtSigning(executor(ctx), policyTx(ctx, ErgBond, created = f.height + 1))
      rejectsAtSigning(executor(ctx), policyTx(ctx, ErgBond, oracle = false))
      Seq(0L, 100001L).foreach(age => rejectsAtSigning(executor(ctx), policyTx(ctx, ErgBond, maxAge = age, extra = Seq(14000L, 100000L))))
    }
  }

  property("policy: a bond may carry 30 collateral tokens, so a share vault can always pull what it leaves") {
    withCtx { ctx =>
      def many(n: Int): Seq[Token] = (1 to n).map(i => Token(ErgoId.create(f"$i%02x" * 32), Long.MaxValue))
      for (kind <- Seq[Kind](ErgBond, TokenBond)) {
        accepts(executor(ctx), policyTx(ctx, kind, collateral = many(30)))
        rejectsAtSigning(executor(ctx), policyTx(ctx, kind, collateral = many(31)))
        // The largest share vault such a bond can leave behind.
        val share = UTXO(exchange(ctx).dutchVault, minBox, Token(ErgoId.create("fe" * 32), Long.MaxValue) +: many(30),
          Seq(bytesValue(Array.fill[Byte](32)(1)), longsValue(1000000000L, 1000000000L, 1000000000L), ErgoValue.of(1.toByte),
            longsValue(Long.MaxValue, 1000000L, 1000000L, 1000000L, 1000000L, Long.MaxValue, Int.MaxValue.toLong), bytesValue(Array.fill[Byte](32)(1))))
        inputAt(share, ctx, 0).bytes.length should be <= 4096
      }
    }
  }

  property("policy: an existing bond is judged from its state box") {
    withCtx { ctx =>
      val f = flow(ctx, ErgBond, extra = Seq(14285L, 30L), liq = oracleRuleOf(ctx, ErgBond))
      val fill = accepts(f.holder, standardFillTx(f))
      val l = Live(f, spendOutput(fill, 1), f.height + 5, fill)
      val policy = marketOf(ctx, ErgBond).policy
      val ask = saleBox(ctx, ErgBond, f.asset, 1L, unitPrice(ErgBond))
      def buy(floor: Long): UnsignedTransaction = buyTx(l, offerBox(ctx, ErgBond, Terms(floorBps = floor), policy = policy),
        ask, 1L, unitPrice(ErgBond), policy = policy, data = Seq(oracleBox(f, created = l.height)))
      accepts(executor(ctx), buy(14285L))
      rejectsAtSigning(executor(ctx), buy(14286L))
    }
  }

  // ═══ EXPIRY REFUND AND CANCEL ═════════════════════════════════════════════

  private def refundTx(ctx: BlockchainContext, offers: Seq[(UTXO, Int)], outs: Seq[UTXO], height: Int,
                       indices: Seq[Int] = null): UnsignedTransaction = {
    val ins = offers.zipWithIndex.map { case ((box, slot), i) =>
      inputAt(box, ctx, slot).withCtxVar(0.toByte, ErgoValue.of(if (indices == null) i else indices(i)))
    }
    buildAt(ctx, height, ins :+ funding(ctx, executor(ctx), 9), outs, executor(ctx).getAddress)
  }

  property("refund: from expiry on anyone returns an offer to its owner, tagged, less the batcher fee") {
    withCtx { ctx =>
      val expiry = ctx.getHeight + 50
      kinds.foreach { kind =>
        val offer = offerBox(ctx, kind, Terms(expiry = expiry))
        val id = inputAt(offer, ctx, 1).id
        val refund = tagged(lenderTree(ctx), offer.value - batchingFee, id, offer.tokens)
        accepts(executor(ctx), refundTx(ctx, Seq(offer -> 1), Seq(refund), expiry))
        rejectsAtSigning(executor(ctx), refundTx(ctx, Seq(offer -> 1), Seq(refund), expiry - 1))
        val keptToken = if (kind == TokenBond) Seq(refund.setTokens(Token(SigUSD, tokenCapital - 1L))) else Nil
        (Seq(refund.subValue(1L), refund.setContract(otherTree(ctx)), refund.withRegNum(4, bytesValue(originOrderId)),
          refund.setRegs()) ++ keptToken).foreach { bad =>
          rejectsAtSigning(executor(ctx), refundTx(ctx, Seq(offer -> 1), Seq(bad), expiry))
        }
      }
      // Two offers in one transaction, each to its own tagged output; one output cannot serve both.
      val a = offerBox(ctx, ErgBond, Terms(expiry = expiry))
      val b = offerBox(ctx, ErgBond, Terms(expiry = expiry)).addValue(Parameters.OneErg)
      val ra = tagged(lenderTree(ctx), a.value - batchingFee, inputAt(a, ctx, 1).id)
      val rb = tagged(lenderTree(ctx), b.value - batchingFee, inputAt(b, ctx, 2).id)
      accepts(executor(ctx), refundTx(ctx, Seq(a -> 1, b -> 2), Seq(ra, rb), expiry))
      rejectsAtSigning(executor(ctx), refundTx(ctx, Seq(a -> 1, b -> 2), Seq(rb), expiry, indices = Seq(0, 0)))
      // The 0.002 ERG floor binds fills only: an offer below it never fills, but can still be refunded.
      val low = offerBox(ctx, ErgBond, Terms(expiry = expiry, batcherFee = minBox))
      accepts(executor(ctx), refundTx(ctx, Seq(low -> 1),
        Seq(tagged(lenderTree(ctx), low.value - minBox, inputAt(low, ctx, 1).id)), expiry))
      // Expiry refund fee must lie in [0, SELF.value - minBox].
      val zeroFee = offerBox(ctx, ErgBond, Terms(expiry = expiry, batcherFee = 0L))
      accepts(executor(ctx), refundTx(ctx, Seq(zeroFee -> 1),
        Seq(tagged(lenderTree(ctx), zeroFee.value, inputAt(zeroFee, ctx, 1).id)), expiry))
      val maxFee = offerBox(ctx, ErgBond, Terms(expiry = expiry, batcherFee = ergCapital - minBox))
      accepts(executor(ctx), refundTx(ctx, Seq(maxFee -> 1),
        Seq(tagged(lenderTree(ctx), minBox, inputAt(maxFee, ctx, 1).id)), expiry))
      val negFee = offerBox(ctx, ErgBond, Terms(expiry = expiry, batcherFee = -1L))
      rejectsAtSigning(executor(ctx), refundTx(ctx, Seq(negFee -> 1),
        Seq(tagged(lenderTree(ctx), negFee.value + 1L, inputAt(negFee, ctx, 1).id)), expiry))
      val hugeFee = offerBox(ctx, ErgBond, Terms(expiry = expiry, batcherFee = ergCapital - minBox + 1L))
      rejectsAtSigning(executor(ctx), refundTx(ctx, Seq(hugeFee -> 1),
        Seq(tagged(lenderTree(ctx), minBox, inputAt(hugeFee, ctx, 1).id)), expiry))
      // A partially-filled ERG continuation below minBox + batcherFee still refunds whole with zero fee deducted.
      val dustCont = offerBox(ctx, ErgBond, Terms(expiry = expiry, batcherFee = 5000000L)).setValue(3000000L)
      accepts(executor(ctx), refundTx(ctx, Seq(dustCont -> 1),
        Seq(tagged(lenderTree(ctx), 3000000L, inputAt(dustCont, ctx, 1).id)), expiry))
      rejectsAtSigning(executor(ctx), refundTx(ctx, Seq(dustCont -> 1),
        Seq(tagged(lenderTree(ctx), 2999999L, inputAt(dustCont, ctx, 1).id)), expiry))
      // A fill at expiry is refused: the box can only be refunded.
      val f = flow(ctx, ErgBond)
      rejectsAtSigning(executor(ctx), newBondTx(f, offerBox(ctx, ErgBond, Terms(expiry = f.height)), height = f.height))
    }
  }

  for (kind <- kinds) property(s"$kind origin: an offer relies on an order only while it is under the storage-rent age of 1051200 blocks") {
    withCtx { ctx =>
      val created = flow(ctx, kind).orderIn.input.getCreationHeight
      def newBond(age: Int): (Flow, UTXO) = {
        val h = created + age
        moveFill(flow(ctx, kind, expiry = h + 500L, fixedMaturity = h + 2000L), h) -> offerBox(ctx, kind, Terms(expiry = h + 500L))
      }
      val (young, forYoung) = newBond(1051199)
      accepts(executor(ctx), newBondTx(young, forYoung))
      val (old, forOld) = newBond(1051200)
      accepts(old.holder, standardFillTx(old)) // The order itself still fills, so only the offer refuses.
      rejectsAtSigning(executor(ctx), newBondTx(old, forOld))

      val f = flow(ctx, kind, fixedMaturity = created + 1060000L)
      val fill = accepts(f.holder, standardFillTx(f))
      val price = unitPrice(kind)
      def buy(age: Int): UnsignedTransaction = {
        val h = created + age
        buyTx(Live(f, spendOutput(fill, 1), h, fill), offerBox(ctx, kind, Terms(expiry = h + 500L)),
          saleBox(ctx, kind, f.asset, 1L, price).withRegNum(5, longsValue(price, 1L, 1L, h + 500L)), 1L, price)
      }
      accepts(executor(ctx), buy(1051199))
      rejectsAtSigning(executor(ctx), buy(1051200))
    }
  }

  property("cancel: the owner takes an offer back at any height and nobody else can") {
    withCtx { ctx =>
      val offer = offerBox(ctx, TokenBond)
      def cancel(by: ErgoProver): UnsignedTransaction =
        build(ctx, Seq(inputAt(offer, ctx, 1), funding(ctx, by, 9)),
          Seq(UTXO(contractOf(by), offer.value, offer.tokens)), by.getAddress)
      accepts(lender(ctx), cancel(lender(ctx)))
      rejectsAtSigning(executor(ctx), cancel(executor(ctx)))
    }
  }
}
