package org.lithosprotocol.sigmafi
package specs.bonds

import org.lithosprotocol.sigmafi.app.Protocol
import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

/**
 * The coupon pot when the bond's circulating unit is held by a contract, its "home": every contract of this repo that
 * can hold a unit and that someone other than the unit's owner can spend. FiStandardPotSpec holds the claim rule
 * itself; this spec runs it against the real homes.
 *
 * Where a stranger's spend re-creates the home, an ERG pot's coupons may only go into the re-created home, all
 * of them. Where it moves the unit out of the home, or the home's token list is fixed, there is no
 * claim, and the coupons wait in the pot for the unit's holder. Of the FI share vault, FiStandardShareVaultSpec holds
 * the vault's own rules; here are two of them in one transaction.
 */
class FiStandardPotHomeSpec extends AnyPropSpec with FiStandardSharesSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardSpecBase.PotFloor

  private val kinds = Seq[Kind](TokenBond, ErgBond)
  private val open: Contract = Contract.SIGMA_TRUE
  private val shareId: ErgoId = ErgoId.create("cc" * 32)
  private val outerAsset: ErgoId = ErgoId.create("0a" * 32)
  private val zcFee: Long = 2000000L
  private val one: Seq[Token] = Seq(Token(bondAsset, 1L))

  /** A bond of 700000 blocks with every coupon paid, at a height where its claims are open and a box from its start refreshes. */
  private def long(ctx: BlockchainContext, kind: Kind): W = world(ctx, kind, life = 700000L)
  private def heightOf(w: W): Int = w.start + RefreshAge + 1

  private def live(w: W, asset: ErgoId = bondAsset, nft: ErgoId = potNft, index: Int = 3): InputUTXO =
    inputAt(fiBox(w, paid = 3L, nft = nft, tokens = Token(asset, 2L) +: w.collateral), w.ctx, index)
  private def potOf(w: W, coupons: Long, asset: ErgoId = bondAsset, nft: ErgoId = potNft, c: Contract = null, index: Int = 1): InputUTXO =
    potIn(w, potBox(w, nft = nft, asset = asset, coupons = coupons, contract = c), w.start, index)

  // ═══ SPENDS OPEN TO A STRANGER ════════════════════════════════════════════

  /**
   * A spend of a home that the executor may send. `tx` takes the inputs and outputs to add beside it and the nanoERG
   * to put in the home's successor, which exists if `recreated`.
   */
  private case class Open(name: String, recreated: Boolean, tx: (Seq[InputUTXO], Seq[UTXO], Long) => Tx)

  private def openTo(w: W): Seq[Open] = {
    val ctx = w.ctx
    val h = heightOf(w)
    val me = executor(ctx)
    val fees = wallet(ctx, me, 7, h - 100)
    val seller = bytesValue(hashOf(lenderTree(ctx)))
    def home(u: UTXO, created: Int = -1): InputUTXO = inputAt(u.setCreationHeight(if (created < 0) h - 200 else created), ctx, 9, "fb" * 32)
    def out(u: UTXO, erg: Long, stamp: Int = h): UTXO = u.addValue(erg).setCreationHeight(stamp)
    def spend(ins: Seq[InputUTXO], outs: Seq[UTXO], burn: Seq[Token] = Nil): (Seq[InputUTXO], Seq[UTXO], Long) => Tx = (moreIns, moreOuts, erg) =>
      txAt(ctx, h, ins ++ moreIns :+ fees, (outs.head.addValue(erg) +: outs.drop(1)) ++ moreOuts, me.getAddress, Seq(live(w)), burn)
    def refund(ask: InputUTXO): UTXO = UTXO(lenderTree(ctx), math.max(ask.value, minBox), one, Seq(bytesValue(ask.id.getBytes)))

    val expired = longsValue(1L, 1L, 1L, (h - 1).toLong)
    val sale = home(UTXO(exchange(ctx).token.saleOrder, 3000000L, one, Seq(seller, expired)))
    val priced = home(UTXO(exchange(ctx).token.pricedAsk, 3000000L, one,
      Seq(seller, expired, bytesValue(alwaysTrue(ctx).hashedValueBytes), bytesValue(Array.emptyByteArray))))
    val lot = home(UTXO(exchange(ctx).token.lotAuction, 3000000L, one, Seq(seller, longsValue(5L, 1L, 1L, 2L, (h - 1).toLong, 0L))))

    val supply = longsValue(1000L, 1000L, zcFee)
    val reserve = Token(shareId, 1001L)
    val zc = home(UTXO(scripts(ctx).fractionalVault, 200000000L, reserve +: one, Seq(bytesValue(bondAsset.getBytes), supply)), w.start)
    val auction = longsValue(4000000000L, 20000L, 15000L, 500L, 500L, Long.MaxValue, 0L)
    val dutch = home(UTXO(exchange(ctx).dutchVault, 200000000L, reserve +: one,
      Seq(bytesValue(bondAsset.getBytes), supply, ErgoValue.of(0.toByte), auction, bytesValue(Array.emptyByteArray))), w.start)
    val settlement = inputAt(UTXO(scripts(ctx).vault, 4000000000L, Seq(Token(bondAsset, 2L)),
      Seq(bytesValue(originOrderId), ErgoValue.of(0.toByte)), Some(h - 200)), ctx, 31)
    def pulled(v: InputUTXO, regs: Seq[ErgoValue[_]]): UTXO = UTXO(v.contract, v.value + settlement.value - zcFee, Seq(reserve), regs)
    val request = home(UTXO(scripts(ctx).fractionalMint, 2L * minBox + 2L * zcFee, one,
      eip4() ++ Seq(seller, longsValue(1000L, zcFee, zcFee), textsValue(shareMeta: _*))))
    val fiRequest = home(requestBox(w))
    def vars0(b: InputUTXO, i: Int): InputUTXO = b.withCtxVar(i.toByte, int(0))

    // Another ZC bond, and another FI bond at a coupon date below its ratio, each with the unit among its collateral.
    val zcBond = home(UTXO(scripts(ctx).ergBond, 3000000000L, Seq(Token(outerAsset, 2L)) ++ one,
      Seq(bytesValue(outerAsset.getBytes), bytesValue(hashOf(otherTree(ctx))), longsValue(4000000000L, 3000000000L, 4000000000L, w.maturity, w.maturity, 0L, 0L),
        Protocol.tokensValue(Seq.empty), bytesValue(scripts(ctx).maturity.hashedValueBytes), longsValue(batchingFee, w.start.toLong, h + 5000L))), w.start)
    val ow = outer(ctx, h)
    val fiBond = fiIn(ow, fiBox(ow, tokens = Token(outerAsset, 2L) +: (ow.collateral ++ one)))

    Seq(
      Open("the refund of an expired sale order", false, spend(Seq(vars0(sale, 0)), Seq(refund(sale)))),
      Open("the refund of an expired priced ask", false, spend(Seq(vars0(priced, 0)), Seq(refund(priced)))),
      Open("the return of an unsold auction lot", false, spend(Seq(vars0(lot, 0)), Seq(refund(lot)))),
      Open("a ZC fractional vault's refresh", true, spend(Seq(vars0(zc, 9)), Seq(zc.toUTXO.setCreationHeight(h)))),
      Open("a ZC fractional vault's pull of the settlement", false, spend(Seq(vars0(zc, 0), settlement),
        Seq(pulled(zc, zc.registers :+ ErgoValue.of(0.toByte))), Seq(Token(bondAsset, 3L)))),
      Open("a Dutch auction vault's refresh", true, spend(Seq(vars0(dutch, 9)), Seq(dutch.toUTXO.setCreationHeight(h)))),
      Open("a Dutch auction vault's pull of the settlement", false, spend(Seq(vars0(dutch, 0), settlement), Seq(pulled(dutch, dutch.registers)),
        Seq(Token(bondAsset, 3L)))),
      Open("a ZC share mint from its request", false, spend(Seq(request), Seq(shareBox(w, request.id),
        UTXO(scripts(ctx).fractionalVault, minBox + zcFee, Seq(Token(request.id, 1001L)) ++ one, Seq(bytesValue(bondAsset.getBytes), supply))))),
      Open("an FI share mint from its request", false, spend(Seq(fiRequest), Seq(shareBox(w, fiRequest.id), freshVault(w, fiRequest)))),
      Open("the refresh of a ZC bond holding the unit as collateral", true, spend(Seq(vars0(zcBond, 9)), Seq(zcBond.toUTXO.setCreationHeight(h - 60)))),
      Open("a Record breach of an FI bond holding the unit as collateral", true, (ins, outs, erg) =>
        recordTx(ow, fiBond, h, 0L, next = recorded(ow, fiBond, h, 0L).addValue(erg), extraIns = ins, extraOuts = outs,
          data = Seq(oracle(ctx, ow.slump, h - 5), live(w)))))
  }

  /** An FI ERG bond whose first coupon date is 5 blocks before `h`. */
  private def outer(ctx: BlockchainContext, h: Int): W = {
    val w = world(ctx, ErgBond)
    val s = h - 5 - firstOffset
    w.copy(start = s, maturity = s + 2000L)
  }

  for (kind <- kinds) {
    property(s"claim ($kind): whoever runs a spend that a home leaves open to anyone keeps no coupon of its unit") {
      withCtx { ctx =>
        val w = long(ctx, kind)
        val p = potOf(w, 3L * w.coupon)
        openTo(w).foreach { o =>
          withClue(s"${o.name}: ") {
            ok(executor(ctx), o.tx(Nil, Nil, 0L))
            // Signed with the pot at an always-true script, so the pot's own rule refuses it.
            poolRefuses(executor(ctx), w, p)(q => o.tx(Seq(q), Seq(claimedPot(q, 3L)), 0L))
          }
        }
        // The unit's holder, with the unit in a key box, collects all of it.
        ok(lender(ctx), potClaimTx(w, p, Seq(live(w)), heightOf(w)))
      }
    }
  }

  property("claim (ErgBond): where the spend re-creates the home all of the coupons go into it, and one nanoERG short is refused") {
    withCtx { ctx =>
      val w = long(ctx, ErgBond)
      val p = potOf(w, Parameters.OneErg)
      val whole = Parameters.OneErg
      val again = openTo(w).filter(_.recreated)
      again.size shouldBe 4
      again.foreach { o =>
        withClue(s"${o.name}: ") {
          ok(executor(ctx), o.tx(Seq(p), Seq(claimedPot(p, 3L)), whole))
          no(executor(ctx), o.tx(Seq(p), Seq(claimedPot(p, 3L)), whole - 1L))
        }
      }
    }
  }

  for (kind <- kinds) {
    property(s"claim ($kind): a second box at the home's script, holding the coupons for the sender, is no payout, whether the home is re-created or its unit burns") {
      withCtx { ctx =>
        val w = long(ctx, kind)
        val p = potOf(w, 3L * w.coupon)
        // The sender's own share vault at the ZC vault script, naming the bond asset, the pot's coupons in it.
        val mine = ErgoId.create("a7" * 32)
        val h = heightOf(w)
        val fund = inputAt(UTXO(contractOf(executor(ctx)), 5L * minBox, Seq(Token(mine, 1001L)), Seq.empty, Some(h - 100)), ctx, 13)
        val mirror = UTXO(scripts(ctx).fractionalVault, minBox, Seq(Token(mine, 1001L)), Seq(bytesValue(bondAsset.getBytes), longsValue(1000L, 1000L, zcFee)))
        openTo(w).filter(_.name.startsWith("a ZC fractional vault's")).foreach { o =>
          withClue(s"${o.name}: ")(poolRefuses(executor(ctx), w, p)(q => o.tx(Seq(q, fund), Seq(claimedPot(q, 3L), onTop(mirror, Seq(q))), 0L)))
        }
      }
    }

    property(s"settle ($kind): an expired listing refunded in the same transaction, 3 units in and 3 out, frees no coupon: a liquidation sweeps them, a settlement box's refresh leaves the pot alone") {
      withCtx { ctx =>
        val w = long(ctx, kind)
        val me = executor(ctx)
        def ask(h: Int): InputUTXO = inputAt(UTXO(exchange(ctx).token.saleOrder, 3000000L, one,
          Seq(bytesValue(hashOf(lenderTree(ctx))), longsValue(1L, 1L, 1L, (h - 1).toLong)), Some(h - 200)), ctx, 9).withCtxVar(0.toByte, int(1))
        def refund(a: InputUTXO): UTXO = UTXO(lenderTree(ctx), a.value, one, Seq(bytesValue(a.id.getBytes)))
        val b = fiIn(w, fiBox(w, paid = 3L))
        val m = w.maturity.toInt
        val (am, p) = (ask(m), potOf(w, 3L * w.coupon))
        ok(me, fiLiquidateTx(w, b, m, pots = Seq(p), extraIns = Seq(am), extraOuts = Seq(refund(am))))
        no(me, fiLiquidateTx(w, b, m, pots = Seq(p), extraIns = Seq(am), extraOuts = Seq(refund(am)), out = proceeds(w, b)))
        // The settlement box refreshed, beside a pot its bond left out.
        val h = heightOf(w)
        val vault = inputAt(settled(w, b, 5L * minBox, Seq(Token(bondAsset, 2L)), 0.toByte).setCreationHeight(w.start), ctx, 31).withCtxVar(9.toByte, int(0))
        val a = ask(h)
        def refresh(ins: Seq[InputUTXO], outs: Seq[UTXO]): Tx = txAt(ctx, h, Seq(vault, a) ++ ins :+ wallet(ctx, me, 7, h - 100),
          Seq(vault.toUTXO.setCreationHeight(h), refund(a)) ++ outs, me.getAddress, Seq(live(w)))
        ok(me, refresh(Nil, Nil))
        poolRefuses(me, w, p)(q => refresh(Seq(q), Seq(claimedPot(q, 3L))))
      }
    }
  }

  // ═══ PURCHASES ════════════════════════════════════════════════════════════

  /** A listing of the unit at `script`, payable in nanoERG, and the purchase of it by `other`. */
  private case class Listing(name: String, script: Contract, regs: Contract => Seq[ErgoValue[_]], sold: Boolean, vs: Seq[(Int, ErgoValue[_])])
  private val price: Long = Parameters.OneErg
  private def listings(ctx: BlockchainContext, h: Int): Seq[Listing] = {
    def seller(c: Contract) = bytesValue(hashOf(c))
    val m = exchange(ctx).erg
    Seq(
      Listing("a sale order", m.saleOrder, c => Seq(seller(c), longsValue(price, 1L, 1L, h + 1000L)), true, Seq(0 -> int(0))),
      Listing("a priced ask", m.pricedAsk, c => Seq(seller(c), longsValue(price, 1L, 1L, h + 1000L), bytesValue(alwaysTrue(ctx).hashedValueBytes),
        bytesValue(Array.emptyByteArray)), true, Seq(0 -> int(0), 2 -> liqVar(alwaysTrue(ctx)))),
      Listing("an auction lot", m.lotAuction, c => Seq(seller(c), longsValue(price, price, h - 10L, h + 500L, h + 1000L, 0L)), false, Seq(0 -> int(0))))
  }
  private def listed(w: W, l: Listing, by: Contract): UTXO = UTXO(l.script, 3000000L, one, l.regs(by))
  /** The buyer pays the seller; `outs` are what the buyer does with the unit. */
  private def buyTx(w: W, l: Listing, in: InputUTXO, h: Int, outs: Seq[UTXO], ins: Seq[InputUTXO] = Nil): Tx = {
    val ctx = w.ctx
    val payout = UTXO(lenderTree(ctx), price + in.value, Seq.empty, bytesValue(in.id.getBytes) +: (if (l.sold) Seq(ErgoValue.of(1L)) else Nil))
    txAt(ctx, h, (vars(in, l.vs) +: ins) :+ wallet(ctx, other(ctx), 11, h - 5), payout +: outs, other(ctx).getAddress, Seq(live(w)))
  }

  for (kind <- kinds) {
    property(s"purchase ($kind): a buyer who lists the unit again for themselves in the purchase gets no coupon with it, from any kind of listing") {
      withCtx { ctx =>
        val w = long(ctx, kind)
        val h = heightOf(w)
        val p = potOf(w, 3L * w.coupon)
        val free = FiStandardSpecBase.potVariant(ctx, "p.R4[Coll[Byte]].get == h.R4[Coll[Byte]].get &&" -> "true &&")
        listings(ctx, h).foreach { l =>
          withClue(s"${l.name}: ") {
            val in = inputAt(listed(w, l, lenderTree(ctx)).setCreationHeight(h - 100), ctx, 9)
            val mine = listed(w, l, otherTree(ctx))
            ok(other(ctx), buyTx(w, l, in, h, Seq(mine)))
            def beside(q: InputUTXO): Tx = buyTx(w, l, in, h, Seq(onTop(mine, Seq(q)), claimedPot(q, 3L)), Seq(q))
            no(other(ctx), beside(p))
            // Only the rule that a contract home keeps its R4 refuses it.
            ok(other(ctx), beside(potOf(w, 3L * w.coupon, c = free)))
          }
        }
      }
    }
  }

  property("purchase (ErgBond): a buyer who lists the unit again under the seller's R4 moves the coupons there, on terms of the buyer's own; the same buyer could claim them a block later") {
    withCtx { ctx =>
      val w = long(ctx, ErgBond)
      val h = heightOf(w)
      val p = potOf(w, 3L * w.coupon)
      val l = listings(ctx, h).head
      val in = inputAt(listed(w, l, lenderTree(ctx)).setCreationHeight(h - 100), ctx, 9)
      // The pot compares the home's script, its R4 and its unit, not its price. The seller was paid in full, and what
      // was uncollected goes with a sold unit in any case.
      val cheap = listed(w, l, lenderTree(ctx)).withRegNum(5, longsValue(1L, 1L, 1L, h + 1000L))
      val bought = ok(other(ctx), buyTx(w, l, in, h, Seq(cheap.addValue(3L * w.coupon), claimedPot(p, 3L)), Seq(p)))
      spendOutput(bought, 1).value shouldBe cheap.value + 3L * w.coupon
      // The plain way: the unit into the buyer's key box, then a claim.
      val plain = ok(other(ctx), buyTx(w, l, in, h, Seq(UTXO(otherTree(ctx), minBox, one))))
      ok(other(ctx), potClaimTx(w, p, Seq(live(w)), h + 1, home = spendOutput(plain, 1), by = other(ctx)))
      // Without paying the seller there is no purchase, so no claim either.
      no(other(ctx), txAt(ctx, h, Seq(vars(in, l.vs), p, wallet(ctx, other(ctx), 11, h - 5)),
        Seq(UTXO(lenderTree(ctx), minBox, Seq.empty, Seq(bytesValue(in.id.getBytes), ErgoValue.of(1L))), cheap.addValue(3L * w.coupon), claimedPot(p, 3L)),
        other(ctx).getAddress, Seq(live(w))))
    }
  }

  for (kind <- kinds) {
    property(s"listing ($kind): the seller cancels and then claims; a token claimed into a listing stops its sale until it is cancelled") {
      withCtx { ctx =>
        val w = long(ctx, kind)
        val h = heightOf(w)
        val p = potOf(w, 3L * w.coupon)
        val l = listings(ctx, h).head
        val in = inputAt(listed(w, l, lenderTree(ctx)).setCreationHeight(h - 100), ctx, 9)
        val key = wallet(ctx, lender(ctx), 11, h - 5)
        val cancelled = ok(lender(ctx), txAt(ctx, h, Seq(in, key), Seq(UTXO(lenderTree(ctx), 3000000L, one)), lender(ctx).getAddress))
        ok(lender(ctx), potClaimTx(w, p, Seq(live(w)), h + 1, home = spendOutput(cancelled, 0)))
        // Cancelling and claiming at once: the unit leaves its contract home, so there is no claim.
        no(lender(ctx), txAt(ctx, h, Seq(in, p, key), Seq(UTXO(lenderTree(ctx), 3000000L, one), claimedPot(p, 3L)), lender(ctx).getAddress, Seq(live(w))))
        // The seller may claim into the listing. An order sells one token only, so the coupon token stops it.
        val into = ok(lender(ctx), txAt(ctx, h, Seq(in, p, key), Seq(onTop(in.toUTXO, Seq(p)), claimedPot(p, 3L)), lender(ctx).getAddress, Seq(live(w))))
        val full = spendOutput(into, 0)
        val buy = buyTx(w, l, full, h + 1, Seq(UTXO(otherTree(ctx), minBox, one)))
        if (w.erg) ok(other(ctx), buy) else no(other(ctx), buy)
        ok(lender(ctx), txAt(ctx, h + 1, Seq(full, key), Seq(UTXO(lenderTree(ctx), full.value, full.tokens)), lender(ctx).getAddress))
      }
    }
  }

  // ═══ HOMES THAT CANNOT CLAIM ══════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"wrapped unit ($kind): its coupons wait in the pot until the unit is unwrapped") {
      withCtx { ctx =>
        val w = long(ctx, kind)
        val h = heightOf(w)
        val p = potOf(w, 3L * w.coupon)
        val wraps = compiledWrap(ctx)
        val vault = inputAt(UTXO(wraps, 5L * minBox, Seq(Token(shareId, 2L)) ++ one, Seq.empty, Some(h - 100)), ctx, 9)
        val receipt = wallet(ctx, lender(ctx), 11, h - 50, Seq(Token(shareId, 1L)))
        def unwrap(ins: Seq[InputUTXO], outs: Seq[UTXO]): Tx = txAt(ctx, h, Seq(vault, receipt) ++ ins, UTXO(lenderTree(ctx), 4L * minBox, one) +: outs,
          lender(ctx).getAddress, Seq(live(w)), burn = Seq(Token(shareId, 3L)))
        val out = ok(lender(ctx), unwrap(Nil, Nil))
        poolRefuses(lender(ctx), w, p)(q => unwrap(Seq(q), Seq(claimedPot(q, 3L))))
        ok(lender(ctx), potClaimTx(w, p, Seq(live(w)), h + 1, home = spendOutput(out, 0)))
      }
    }
  }
  private def compiledWrap(ctx: BlockchainContext): Contract = ZcStandardSpecBase.compiled(ctx).wrapVault

  // ═══ KINDS OF HOME ════════════════════════════════════════════════════════

  /** `{ pk }` compiled for the lender's key: 37 bytes, not the 36-byte key script. */
  private def compiledKey(ctx: BlockchainContext): Contract =
    FiStandardSpecBase.variant(ctx, "compiled key", "{ pk }", "pk" -> lender(ctx).getAddress.getPublicKey)
  /** The lender's and `other`'s keys together. */
  private def twoOfTwo(ctx: BlockchainContext): Contract = FiStandardSpecBase.variant(ctx, "two of two", "{ pkA && pkB }",
    "pkA" -> lender(ctx).getAddress.getPublicKey, "pkB" -> other(ctx).getAddress.getPublicKey)
  private def both(ctx: BlockchainContext): ErgoProver = ctx.newProverBuilder()
    .withDLogSecret(java.math.BigInteger.valueOf(2002L)).withDLogSecret(java.math.BigInteger.valueOf(4004L)).build()

  /** The unit at `home`, `age` blocks old, claims into its re-created box. `regs` are the home's registers. */
  private def claimAt(w: W, home: Contract, age: Int, p: InputUTXO, regs: Seq[ErgoValue[_]] = Seq(bytesValue(originOrderId))): Tx = {
    val h = w.start + 1200000
    val u = inputAt(UTXO(home, minBox * 5L, one, regs, Some(h - age)), w.ctx, 8)
    val fees = inputAt(UTXO(open, 10000000L, Seq.empty, Seq.empty, Some(h - age)), w.ctx, 37)
    txAt(w.ctx, h, Seq(p, u, fees), Seq(claimedPot(p, 3L), onTop(u.toUTXO, Seq(p)).subValue(PotFloor).setCreationHeight(h)), other(w.ctx).getAddress, Seq(live(w)))
  }

  for (kind <- kinds) {
    property(s"claim ($kind): homes at a compiled key and at two keys collect while under 1051200 blocks old, and collect nothing from that age on") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val p = potOf(w, 3L * w.coupon)
        val ageless = potOf(w, 3L * w.coupon, c = FiStandardSpecBase.potVariant(ctx, "h.creationInfo._1 > HEIGHT - 1051200 &&" -> ""))
        compiledKey(ctx).propBytes.length shouldBe 37
        Seq(lender(ctx) -> compiledKey(ctx), both(ctx) -> twoOfTwo(ctx)).foreach { case (by, home) =>
          ok(by, claimAt(w, home, 1051199, p))
          no(by, claimAt(w, home, 1051200, p))
          ok(by, claimAt(w, home, 1051200, ageless))
        }
        // Such a home needs an R4 of its own to claim: a unit sent there without one waits until it is moved.
        no(lender(ctx), claimAt(w, compiledKey(ctx), 100, p, regs = Seq.empty))
      }
    }
  }

  property("claim: only R4 of a contract home is read, and nothing of a key home's registers") {
    withCtx { ctx =>
      val w = world(ctx)
      val p = potOf(w, 3L * w.coupon)
      val r4 = bytesValue(originOrderId)
      Seq("R4 alone" -> Seq(r4), "R5 bytes" -> Seq(r4, bytesValue(originOrderId)), "R5 a Long" -> Seq(r4, ErgoValue.of(Long.MinValue))).foreach { case (name, regs) =>
        withClue(s"$name: ")(ok(executor(ctx), claimAt(w, open, 100, p, regs)))
      }
      val h = w.due(0) + 50
      Seq(Seq.empty[ErgoValue[_]], Seq(ErgoValue.of(7L)), Seq(r4, r4)).foreach { regs =>
        ok(lender(ctx), potClaimTx(w, p, Seq(live(w)), h, home = inputAt(UTXO(lenderTree(ctx), 5L * minBox, one, regs, Some(h - 50)), ctx, 8)))
      }
    }
  }

  // ═══ ONE HOME, THE UNITS OF TWO BONDS ═════════════════════════════════════
  // One output is the payout of one pot only, so a home holding two units claims their pots one at a time.

  private val twoUnits: Seq[Token] = Seq(Token(bondAsset, 1L), Token(otherBondAsset, 1L))
  private def second(w: W, coupons: Long, c: Contract): InputUTXO =
    potOf(w, coupons, asset = otherBondAsset, nft = otherNft, index = 2, c = c)
  private def lives(w: W): Seq[InputUTXO] = Seq(live(w), live(w, asset = otherBondAsset, nft = otherNft, index = 4))
  private val OnePayout = "}.size <= 1 &&" -> "}.size <= 2 &&"

  for (kind <- kinds) {
    property(s"two units at one contract home ($kind): no output is the payout of both pots, whatever it holds; each pot alone is claimed") {
      withCtx { ctx =>
        val w = long(ctx, kind)
        val h = heightOf(w)
        val home = inputAt(UTXO(open, 5L * minBox, twoUnits, Seq(bytesValue(originOrderId)), Some(h - 100)), ctx, 8)
        def tx(c: Contract, paid: Long, one: Boolean = false): Tx = {
          val pots = Seq(potOf(w, 3L * w.coupon, c = c)) ++ (if (one) Nil else Seq(second(w, 2L * w.coupon, c)))
          txAt(ctx, h, (home +: pots) :+ wallet(ctx, executor(ctx), 7, h - 5),
            (if (w.erg) home.toUTXO.addValue(paid) else home.toUTXO.setTokens(twoUnits :+ Token(SigUSD, paid): _*)) +: pots.map(claimedPot(_, 3L)),
            executor(ctx).getAddress, lives(w))
        }
        val real = fi(ctx).couponVault
        no(executor(ctx), tx(real, 3L * w.coupon))
        no(executor(ctx), tx(real, 5L * w.coupon))
        ok(executor(ctx), tx(real, 3L * w.coupon, one = true))
        // The rule, alone: without it one payout the size of the larger pot answers both.
        ok(executor(ctx), tx(FiStandardSpecBase.potVariant(ctx, OnePayout), 3L * w.coupon))
        // The smaller pot, in a transaction of its own.
        val small = second(w, 2L * w.coupon, real)
        ok(executor(ctx), txAt(ctx, h, Seq(home, small, wallet(ctx, executor(ctx), 7, h - 5)),
          Seq(onTop(home.toUTXO, Seq(small)).subValue(PotFloor), claimedPot(small, 3L)), executor(ctx).getAddress, lives(w)))
      }
    }

    property(s"two contract homes at one script ($kind): merged into one output they collect nothing; kept apart both collect in one transaction") {
      withCtx { ctx =>
        val w = long(ctx, kind)
        val h = heightOf(w)
        val homes = twoUnits.zip(Seq(8, 9)).map { case (t, i) => inputAt(UTXO(open, 5L * minBox, Seq(t), Seq(bytesValue(originOrderId)), Some(h - 100)), ctx, i) }
        def tx(c: Contract, outs: Seq[InputUTXO] => Seq[UTXO]): Tx = {
          val pots = Seq(potOf(w, 3L * w.coupon, c = c), second(w, 2L * w.coupon, c))
          txAt(ctx, h, (homes ++ pots) :+ wallet(ctx, executor(ctx), 7, h - 5), outs(pots) ++ pots.map(claimedPot(_, 3L)),
            executor(ctx).getAddress, lives(w))
        }
        val merged = (pots: Seq[InputUTXO]) => Seq(onTop(homes.head.toUTXO.setTokens(twoUnits: _*), pots.take(1)))
        val apart = (pots: Seq[InputUTXO]) => homes.zip(pots).map { case (b, p) => onTop(b.toUTXO, Seq(p)) }
        no(executor(ctx), tx(fi(ctx).couponVault, merged))
        ok(executor(ctx), tx(fi(ctx).couponVault, apart))
        ok(executor(ctx), tx(FiStandardSpecBase.potVariant(ctx, OnePayout), merged))
      }
    }
  }

  property("two units as collateral of one bond: whoever records its breach claims one pot into the bond, never two on one payout") {
    withCtx { ctx =>
      val w = long(ctx, ErgBond)
      val h = heightOf(w)
      val ow = outer(ctx, h)
      val b = fiIn(ow, fiBox(ow, tokens = Token(outerAsset, 2L) +: (ow.collateral ++ twoUnits)))
      def record(c: Contract, both: Boolean): Tx = {
        val pots = Seq(potOf(w, 3L * w.coupon, c = c)) ++ (if (both) Seq(second(w, 2L * w.coupon, c)) else Nil)
        recordTx(ow, b, h, 0L, next = recorded(ow, b, h, 0L).addValue(3L * w.coupon),
          extraIns = pots, extraOuts = pots.map(claimedPot(_, 3L)), data = oracle(ctx, ow.slump, h - 5) +: lives(w))
      }
      ok(executor(ctx), record(fi(ctx).couponVault, both = false))
      no(executor(ctx), record(fi(ctx).couponVault, both = true))
      ok(executor(ctx), record(FiStandardSpecBase.potVariant(ctx, OnePayout), both = true))
    }
  }

  property("two units as collateral of one bond: its borrower, adding coupon tokens as collateral, cannot answer two token pots with one payout") {
    withCtx { ctx =>
      val w = long(ctx, TokenBond)
      val h = heightOf(w)
      val base = outer(ctx, h)
      val ow = base.copy(collateral = Seq(Token(collateralToken, 100L), Token(SigUSD, 1000L)) ++ twoUnits)
      val b = fiIn(ow, fiBox(ow, tokens = Token(outerAsset, 2L) +: ow.collateral))
      def grow(c: Contract, both: Boolean): Tx = {
        val pots = Seq(potOf(w, 3L * w.coupon, c = c)) ++ (if (both) Seq(second(w, 2L * w.coupon, c)) else Nil)
        val u = regrown(ow, b, h)
        val next = u.setTokens(u.tokens.map(t => if (t.id == SigUSD) Token(SigUSD, t.amount + 3L * w.coupon) else t): _*)
        txAt(ctx, h, Seq(vars(b, Seq(3 -> int(0)))) ++ pots :+ wallet(ctx, borrower(ctx), 6, h), next +: pots.map(claimedPot(_, 3L)),
          borrower(ctx).getAddress, lives(w))
      }
      ok(borrower(ctx), grow(fi(ctx).couponVault, both = false))
      no(borrower(ctx), grow(fi(ctx).couponVault, both = true))
      ok(borrower(ctx), grow(FiStandardSpecBase.potVariant(ctx, OnePayout), both = true))
    }
  }

  // ═══ TWO FI SHARE VAULTS ══════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"two FI share vaults ($kind): each absorbs its own pot into its own output in one transaction; one output never answers both pots") {
      withCtx { ctx =>
        val w = long(ctx, kind)
        val h = heightOf(w)
        def vault(asset: ErgoId, share: ErgoId, index: Int): InputUTXO =
          vaultBox(ctx, minBox + pullFee, Seq(Token(share, N + 1L), Token(asset, 1L)), h - 100, asset = asset, c = fvOf(w), index = index)
        val (vx, vy) = (vault(bondAsset, handShare, 30), vault(otherBondAsset, ErgoId.create("5b" * 32), 32))
        val (px, py) = (potOf(w, 300L * w.coupon), second(w, 200L * w.coupon, null))
        def tx(outX: UTXO, outY: UTXO, indexY: Int = 1, data: Seq[InputUTXO] = lives(w)): Tx =
          txAt(ctx, h, Seq(vx.withCtxVar(0.toByte, int(0)), vy.withCtxVar(0.toByte, int(indexY)), px, py, wallet(ctx, executor(ctx), 7, h - 5)),
            Seq(outX, outY) ++ Seq(px, py).map(claimedPot(_, 3L)), executor(ctx).getAddress, data)
        val (ax, ay) = (absorbed(vx, px), absorbed(vy, py))
        val s = ok(executor(ctx), tx(ax, ay))
        println(s"FICOST|two FI share vaults absorb in one transaction, $kind=${s.getCost}")
        ok(executor(ctx), tx(ax, ay, data = lives(w).reverse))
        // Vault Y's coupons kept by the sender, or put into vault X's successor.
        val bare = vy.toUTXO.setCreationHeight(h)
        no(executor(ctx), tx(ax, bare))
        val both = if (w.erg) ax.addValue(200L * w.coupon) else ax.setTokens(ax.tokens.init :+ Token(SigUSD, 500L * w.coupon): _*)
        no(executor(ctx), tx(both, bare))
        // One output named by both vaults, holding both units and all the coupons.
        val merged = both.setTokens((both.tokens.take(2) :+ Token(otherBondAsset, 1L)) ++ both.tokens.drop(2): _*)
        no(executor(ctx), tx(merged, bare.setTokens(bare.tokens.take(1): _*), indexY = 0))
        // Each needs its own bond among the data inputs.
        lives(w).foreach(d => no(executor(ctx), tx(ax, ay, data = Seq(d))))
      }
    }
  }

  property("an FI share vault that pulled two bond units among the collateral: a refresh takes in one of their pots, never two on one output") {
    withCtx { ctx =>
      val w = long(ctx, ErgBond)
      val h = heightOf(w)
      val v = vaultBox(ctx, 200000000L, Token(shareId, N + 1L) +: twoUnits, w.start, path = Some(1.toByte), asset = outerAsset, c = fvOf(w))
      def tx(c: Contract, both: Boolean): Tx = {
        val pots = potOf(w, 3L * w.coupon, c = c) +: (if (both) Seq(second(w, 2L * w.coupon, c)) else Nil)
        txAt(ctx, h, (v.withCtxVar(9.toByte, int(0)) +: pots) :+ wallet(ctx, executor(ctx), 7, h - 100),
          v.toUTXO.addValue(3L * w.coupon).setCreationHeight(h) +: pots.map(claimedPot(_, 3L)), executor(ctx).getAddress, lives(w))
      }
      ok(executor(ctx), tx(fi(ctx).couponVault, both = false))
      no(executor(ctx), tx(fi(ctx).couponVault, both = true))
      ok(executor(ctx), tx(FiStandardSpecBase.potVariant(ctx, OnePayout), both = true))
    }
  }

  // ═══ A BOND WITH A POT OF ITS OWN AS THE HOME ═════════════════════════════

  private val outerNft: ErgoId = ErgoId.create("e2" * 32)

  for (kind <- kinds) {
    property(s"claim ($kind): a bond holding the unit as collateral gains the whole payout, and one unit short is refused") {
      withCtx { ctx =>
        val w = long(ctx, kind)
        val h = heightOf(w)
        val base = outer(ctx, h)
        val ow = base.copy(collateral = Seq(Token(collateralToken, 100L), Token(SigUSD, 1000L)) ++ one)
        val b = fiIn(ow, fiBox(ow, tokens = Token(outerAsset, 2L) +: ow.collateral))
        // 0.1 ERG, or 1000 raw SigUSD; the outer borrower's Recollateralize adds the payout and nothing else.
        val n = if (w.erg) w.coupon else 1000L
        def grow(more: Long, c: Contract = null): Tx = {
          val p = potOf(w, n, c = c)
          val same = succ(b, r9(b).updated(6, h.toLong), h)
          val next = if (w.erg) same.addValue(more)
            else same.setTokens(same.tokens.map(t => if (t.id == SigUSD) Token(SigUSD, t.amount + more) else t): _*)
          txAt(ctx, h, Seq(vars(b, Seq(3 -> int(0))), p, wallet(ctx, borrower(ctx), 6, h, borrowerFunds)), Seq(next, claimedPot(p, 3L)),
            borrower(ctx).getAddress, Seq(live(w)))
        }
        ok(borrower(ctx), grow(n))
        no(borrower(ctx), grow(n - 1L))
        // Only the pot's payout rule refuses it.
        val rule = if (w.erg) "p.value >= h.value + payErg &&" -> "true &&" else "coinIn(p) >= coinIn(h) + payTok" -> "true"
        ok(borrower(ctx), grow(n - 1L, FiStandardSpecBase.potVariant(ctx, rule)))
      }
    }
  }

  property("a bond holding another bond's unit as collateral: its spend carries its own pot and claims the other bond's pot into it, at a Record breach, a Pay and a Recollateralize") {
    withCtx { ctx =>
      val h = heightOf(long(ctx, ErgBond))
      val base = outer(ctx, h)
      val ow = base.copy(collateral = Seq(Token(collateralToken, 100L), Token(SigUSD, 1000L)) ++ one)
      val b = fiIn(ow, fiBox(ow, paid = 1L, nft = outerNft, tokens = Token(outerAsset, 2L) +: ow.collateral))
      val own = potIn(ow, potBox(ow, nft = outerNft, asset = outerAsset), ow.start, index = 5)
      val carried = potNext(ow, own)
      val oracleBox = oracle(ctx, ow.slump, h - 5)

      // An ERG bond's coupons go into the outer bond's nanoERG: a stranger's Record breach and the outer borrower's Pay.
      val ew = long(ctx, ErgBond)
      val ep = potOf(ew, 3L * ew.coupon)
      val whole = 3L * ew.coupon
      def record(paid: Long, ownOut: Seq[UTXO] = Seq(carried), burn: Seq[Token] = Nil): Tx =
        recordTx(ow, b, h, 0L, next = recorded(ow, b, h, 0L).addValue(paid), extraIns = Seq(own, ep),
          extraOuts = ownOut :+ claimedPot(ep, 3L), data = Seq(oracleBox, live(ew)), burn = burn)
      val s = ok(executor(ctx), record(whole))
      spendOutput(s, 0).value shouldBe b.value + whole
      spendOutput(s, 1).tokens shouldBe own.tokens
      spendOutput(s, 1).value shouldBe own.value
      spendOutput(s, 2).value shouldBe PotFloor
      no(executor(ctx), record(whole - 1L))
      no(executor(ctx), record(whole, ownOut = Seq(carried.subValue(1L))))
      no(executor(ctx), record(whole, ownOut = Nil, burn = own.tokens.take(1)))
      def pay(paidIn: Long, coupon: Long): Tx = payTx(ow, b, h, next = paid(ow, b, h).addValue(paidIn), pot = potNext(ow, own, coupon),
        pots = Seq(own), extraIns = Seq(ep), extraOuts = Seq(claimedPot(ep, 3L)), data = Seq(live(ew)))
      ok(borrower(ctx), pay(whole, ow.coupon))
      no(borrower(ctx), pay(whole - 1L, ow.coupon))
      no(borrower(ctx), pay(whole, ow.coupon - 1L))

      // A SigUSD bond's coupons go into the outer bond's SigUSD collateral: its borrower's Recollateralize.
      val tw = long(ctx, TokenBond)
      val tp = potOf(tw, 3L * tw.coupon)
      def grow(more: Long): Tx = {
        val u = regrown(ow, b, h)
        txAt(ctx, h, Seq(vars(b, Seq(3 -> int(0))), own, tp, wallet(ctx, borrower(ctx), 6, h, borrowerFunds)),
          Seq(u.setTokens(u.tokens.map(t => if (t.id == SigUSD) Token(SigUSD, t.amount + more) else t): _*), carried, claimedPot(tp, 3L)),
          borrower(ctx).getAddress, Seq(live(tw)))
      }
      ok(borrower(ctx), grow(3L * tw.coupon))
      no(borrower(ctx), grow(3L * tw.coupon - 1L))
    }
  }
}
