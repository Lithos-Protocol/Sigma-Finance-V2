package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

import scala.collection.JavaConverters._

/**
 * One coupon followed across several contracts, each compiled from its file: a unit as the collateral of another bond,
 * two bonds settled in one transaction, a unit in a share vault, in an auction lot and in a sale order. Boxes made by a
 * signed transaction are found by their script and the token they hold.
 */
class FiStandardRoutesSpec extends AnyPropSpec with FiStandardSharesSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val kinds = Seq[Kind](TokenBond, ErgBond)
  /** The outer bond's asset and its pot's NFT, where one bond's unit is the collateral of another. */
  private val outerAsset: ErgoId = ErgoId.create("0a" * 32)
  private val outerNft: ErgoId = ErgoId.create("e2" * 32)
  private val oneUnit = Token(bondAsset, 1L)

  /** The nanoERG and raw SigUSD that the outputs of `s` at `to` hold, change included. */
  private def got(s: SignedTransaction, to: Contract): (Long, Long) = {
    val outs = s.getOutputsToSpend.asScala.filter(_.getErgoTree == to.ergoTree)
    (outs.map(_.getValue.longValue).sum,
      outs.flatMap(_.getTokens.asScala).filter(_.getId == SigUSD).map(_.getValue.longValue).sum)
  }

  /** The one output of `s` at `at` holding token `id`. */
  private def outOf(s: SignedTransaction, at: Contract, id: ErgoId): InputUTXO = {
    val outs = s.getOutputsToSpend.asScala
    val found = outs.indices.filter(i => outs(i).getErgoTree == at.ergoTree && outs(i).getTokens.asScala.exists(_.getId == id))
    withClue(s"outputs at that script holding $id: ")(found.size shouldBe 1)
    spendOutput(s, found.head)
  }
  private def settlementOf(s: SignedTransaction, ctx: BlockchainContext, asset: ErgoId = bondAsset): InputUTXO =
    outOf(s, scripts(ctx).vault, asset)

  private def addSigUsd(u: UTXO, d: Long): UTXO =
    u.setTokens(u.tokens.map(t => if (t.id == SigUSD) Token(SigUSD, t.amount + d) else t): _*)

  /** The bond of `w` and its pot after its first Pay: coupon 0 is in the pot. */
  private def paidOnce(w: W): (InputUTXO, InputUTXO) = {
    val b = fiIn(w, fiBox(w))
    val s = ok(borrower(w.ctx), payTx(w, b, w.due(0) - 10))
    (outOf(s, w.bond, bondAsset), outOf(s, fi(w.ctx).couponVault, b.id))
  }

  /** A bond with one unit of `bondAsset` in its collateral, one coupon paid, and its own pot. */
  private def outer(ctx: BlockchainContext, kind: Kind, life: Long = 700L): (W, InputUTXO, InputUTXO) = {
    val base = world(ctx, kind, life = life)
    val w = base.copy(collateral = base.collateral :+ oneUnit)
    val b = inputAt(fiBox(w, paid = 1L, nft = outerNft, tokens = Token(outerAsset, 2L) +: w.collateral), ctx, 21)
    (w, b, potIn(w, potBox(w, nft = outerNft, asset = outerAsset), w.start, index = 22))
  }

  /** `by`, whose key box `home` holds the unit, claims `coupons`, all the pot holds. */
  private def claimsWhole(w: W, bond: InputUTXO, pot: InputUTXO, home: InputUTXO, by: ErgoProver, h: Int, coupons: Long): Unit = {
    val s = ok(by, potClaimTx(w, pot, Seq(bond), h, home = home, by = by, extraIns = Seq(wallet(w.ctx, by, 39, h)),
      outs = Seq(UTXO(contractOf(by), minBox, home.tokens),
        UTXO(contractOf(by), if (w.erg) coupons else minBox, if (w.erg) Nil else Seq(Token(SigUSD, coupons))))))
    uncollected(w, pot) shouldBe coupons
    uncollected(w, outOf(s, pot.contract, pot.tokens.head.id)) shouldBe 0L
  }

  // ═══ A UNIT AS THE COLLATERAL OF ANOTHER BOND, AND TWO BONDS IN ONE TRANSACTION ═══

  for (innerKind <- kinds; outerKind <- kinds) {
    property(s"unit as collateral ($innerKind unit in $outerKind collateral): the outer bond is liquidated, its lender burns the outer units, and then claims the inner coupon whole") {
      withCtx { ctx =>
        val w = world(ctx, innerKind)
        val (ib, ip) = paidOnce(w)
        val (ow, ob, op) = outer(ctx, outerKind)
        val h = ow.maturity.toInt
        val settled = settlementOf(ok(executor(ctx), fiLiquidateTx(ow, ob, h, pots = Seq(op))), ctx, outerAsset)
        // The inner pot cannot be claimed beside the outer liquidation: the unit leaves its home's script.
        poolRefuses(executor(ctx), w, ip)(q => fiLiquidateTx(ow, ob, h, pots = Seq(op), data = Seq(ib),
          extraIns = Seq(q, wallet(ctx, executor(ctx), 37, h)), extraOuts = Seq(claimedPot(q, 1L))))
        val held = wallet(ctx, lender(ctx), 8, h, Seq(Token(outerAsset, 1L)))
        val burn = ok(lender(ctx), txAt(ctx, h + 1, Seq(settled, held), Seq(UTXO(lenderTree(ctx), minBox * 2, Seq(oneUnit)),
          UTXO(lenderTree(ctx), settled.value, settled.tokens.filterNot(t => t.id == outerAsset || t.id == bondAsset))),
          lender(ctx).getAddress, burn = Seq(Token(outerAsset, 3L))))
        claimsWhole(w, ib, ip, outOf(burn, lenderTree(ctx), bondAsset), lender(ctx), h + 2, w.coupon)
      }
    }

    property(s"unit as collateral ($innerKind unit in $outerKind collateral): the inner bond is repaid first, then the outer; the outer borrower burns the inner units for the repayment and the coupon") {
      withCtx { ctx =>
        val w = world(ctx, innerKind)
        val (ib, ip) = paidOnce(w)
        val (ow, ob, op) = outer(ctx, outerKind, life = 2000L)
        val h = w.due(0) + 5
        val settled = settlementOf(ok(borrower(ctx), fiRepayTx(w, ib, h, pots = Seq(ip))), ctx)
        settled.value shouldBe repaid(w, ib, h).value + ip.value
        sigUsd(settled.tokens) shouldBe (if (w.erg) 0L else owedAt(ib, h) + w.coupon)
        val back = outOf(ok(borrower(ctx), fiRepayTx(ow, ob, h + 1, pots = Seq(op))), borrowerTree(ctx), bondAsset)
        val s = ok(borrower(ctx), txAt(ctx, h + 2, Seq(settled, back, wallet(ctx, borrower(ctx), 9, h)),
          Seq(UTXO(borrowerTree(ctx), settled.value, settled.tokens.drop(1))), borrower(ctx).getAddress,
          burn = Seq(Token(bondAsset, 3L))))
        got(s, borrowerTree(ctx)) shouldBe ((settled.value + back.value + slack - Parameters.MinFee,
          sigUsd(settled.tokens) + sigUsd(back.tokens)))
      }
    }

    property(s"two bonds of one borrower ($innerKind and $outerKind) repaid in one transaction, both pots swept: nothing moves from one settlement to the other, and each has its own return box") {
      withCtx { ctx =>
        val w = world(ctx, innerKind)
        val (b1, p1) = paidOnce(w)
        val w2 = world(ctx, outerKind)
        val b2 = inputAt(fiBox(w2, paid = 1L, nft = outerNft, tokens = Token(outerAsset, 2L) +: w2.collateral), ctx, 21)
        val p2 = potIn(w2, potBox(w2, nft = outerNft, asset = outerAsset), w2.start, index = 22)
        val h = w.due(0) + 5
        val s1 = onTop(repaid(w, b1, h), Seq(p1))
        val s2 = onTop(repaid(w2, b2, h), Seq(p2))
        def tx(a: UTXO, b: UTXO, return2: Int = 3): Tx = txAt(ctx, h, Seq(vars(b1, Seq(1 -> int(0), 2 -> int(1))), p1,
          vars(b2, Seq(1 -> int(2), 2 -> int(return2))), p2, wallet(ctx, borrower(ctx), 6, h, borrowerFunds)),
          Seq(a, returned(w, b1), b, returned(w2, b2)), borrower(ctx).getAddress, burn = Seq(p1.tokens.head, p2.tokens.head))
        ok(borrower(ctx), tx(s1, s2))
        // One nanoERG, or one raw SigUSD of two token bonds, moved between the settlements.
        no(borrower(ctx), tx(s1.subValue(1L), s2.addValue(1L)))
        no(borrower(ctx), tx(s1.addValue(1L), s2.subValue(1L)))
        if (!w.erg && !w2.erg) {
          no(borrower(ctx), tx(addSigUsd(s1, -1L), addSigUsd(s2, 1L)))
          no(borrower(ctx), tx(addSigUsd(s1, 1L), addSigUsd(s2, -1L)))
        }
        // The second bond naming the first one's return box.
        no(borrower(ctx), tx(s1, s2, return2 = 1))
      }
    }
  }

  for (kind <- kinds) property(s"a bond and the bond holding its unit ($kind) liquidated in one transaction, both pots swept: neither settlement answers for the other") {
    withCtx { ctx =>
      val w = world(ctx, kind)
      val (ib, ip) = paidOnce(w)
      val (ow, ob, op) = outer(ctx, kind, life = 2000L)
      val h = w.maturity.toInt
      val s1 = onTop(proceeds(w, ib), Seq(ip))
      val s2 = onTop(proceeds(ow, ob), Seq(op))
      def tx(a: UTXO, b: UTXO, second: Int = 1): Tx = txAt(ctx, h, Seq(vars(ib, Seq(0 -> liqVar(fi(ctx).payout), 1 -> int(0))), ip,
        vars(ob, Seq(0 -> liqVar(fi(ctx).payout), 1 -> int(second))), op), Seq(a, b), lender(ctx).getAddress,
        burn = Seq(ip.tokens.head, op.tokens.head))
      ok(lender(ctx), tx(s1, s2))
      no(lender(ctx), tx(s1.subValue(1L), s2))
      no(lender(ctx), tx(s1, s2.subValue(1L)))
      // The second bond naming the first one's settlement.
      no(lender(ctx), tx(s1, s2, second = 0))
    }
  }

  property("known and pinned: a borrower whose bond holds another bond's unit as collateral can cure a breach by claiming that unit's coupons into his bond; the bond gains all of them and he keeps nothing") {
    withCtx { ctx =>
      val iw = world(ctx, ErgBond, life = 5000L)
      val ib = inputAt(fiBox(iw, paid = 3L), ctx, 3)
      val ip = potIn(iw, potBox(iw, coupons = 3L * iw.coupon), iw.start)
      val base = world(ctx, TokenBond)
      val ow = base.copy(collateral = base.collateral :+ oneUnit)
      val h = ow.due(0) + 5
      val b = inputAt(fiBox(ow, last = 0L, deadline = h + 60L, tokens = Token(outerAsset, 2L) +: ow.collateral), ctx, 21)
      val plain = succ(b, r9(b).updated(5, 0L), h)
      val gain = 3L * iw.coupon
      def tx(next: UTXO, claim: Boolean): Tx = cureTx(ow, b, h, next = next, extraIns = if (claim) Seq(ip) else Nil,
        extraOuts = if (claim) Seq(claimedPot(ip, 3L)) else Nil, data = Seq(oracle(ctx, ow.slump, h - 5), ib))
      // One nanoERG added does not restore the cover; the coupons do.
      no(borrower(ctx), tx(plain.addValue(1L), claim = false))
      val s = ok(borrower(ctx), tx(plain.addValue(gain), claim = true))
      outOf(s, ow.bond, outerAsset).value shouldBe b.value + gain
      // The borrower's own box pays the miner fee and gets nothing.
      got(s, borrowerTree(ctx))._1 shouldBe slack - Parameters.MinFee
      no(borrower(ctx), tx(plain.addValue(gain - 1L), claim = true))
    }
  }

  // ═══ A UNIT IN A SHARE VAULT ═══

  for (kind <- kinds) {
    property(s"whoever sends a claim into a share vault ($kind), the borrower included, keeps nothing; a payout one unit short is refused") {
      withCtx { ctx =>
        val base = world(ctx, kind)
        // 1000 raw SigUSD a coupon, 0.1 ERG for the ERG bond.
        val w = if (base.erg) base else base.copy(terms = base.terms.updated(7, 1000L))
        val m = minted(w, w.start, w.start + 1)
        val (b, p) = paidOnce(w)
        // The first height the pot opens at, 16 blocks after the borrower's own Pay.
        val h = claimableAt(p)
        val whole = if (w.erg) m.vault.toUTXO.addValue(w.coupon) else m.vault.toUTXO.setTokens(m.vault.tokens :+ Token(SigUSD, w.coupon): _*)
        Seq(borrower(ctx), executor(ctx)).foreach { by =>
          def tx(next: UTXO): Tx = absorbTx(w, m.vault, p, Seq(b), h, by = by, next = next.copy(creationHeight = None))
          // The sender's own box pays the miner fee and gets nothing.
          got(ok(by, tx(whole)), contractOf(by)) shouldBe ((slack - Parameters.MinFee, 0L))
          no(by, tx(if (w.erg) whole.subValue(1L) else addSigUsd(whole, -1L)))
        }
      }
    }

    property(s"share vault ($kind): a stranger's collect spends the pot once per coupon paid; the borrower's Pay or repayment, built again on the new pot, signs") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val m = minted(w, w.start, w.start + 1)
        val (b, p) = paidOnce(w)
        val nft = p.tokens.head.id
        val h = w.due(1) - 5
        // The Pay as the borrower had it ready, on the pot the collect then spends.
        ok(borrower(ctx), payTx(w, b, h, pots = Seq(p)))
        val s = ok(executor(ctx), absorbTx(w, m.vault, p, Seq(b), h))
        val (v1, p1) = (outOf(s, m.vault.contract, bondAsset), outOf(s, p.contract, nft))
        // Past the new pot's own 16 blocks as before them: no coupon has been paid since.
        no(executor(ctx), absorbTx(w, v1, p1, Seq(b), claimableAt(p1)))
        ok(borrower(ctx), fiRepayTx(w, b, h + 1, pots = Seq(p1)))
        // Once the next coupon is in, the vault collects again.
        val again = ok(borrower(ctx), payTx(w, b, h + 1, pots = Seq(p1)))
        val p2 = outOf(again, p.contract, nft)
        ok(executor(ctx), absorbTx(w, v1, p2, Seq(outOf(again, w.bond, bondAsset)), claimableAt(p2)))
      }
    }
  }

  property("share vault that pulled another bond's unit (ErgBond): a share claim beside that unit's pot cannot count the coupon as its payout; the last claimant ends with the unit and claims the coupon whole") {
    withCtx { ctx =>
      val w = world(ctx, ErgBond)
      val (ib, ip) = paidOnce(w)
      val (ow, ob, op) = outer(ctx, ErgBond)
      val req = requestIn(ow, ow.start, outerAsset)
      val mint = ok(executor(ctx), mintTx(ow, req, ow.start + 1, vault = freshVault(ow, req, outerAsset)))
      val shareId = req.id
      val created = outOf(mint, fvOf(ow), shareId)
      val h = ow.maturity.toInt
      val settled = settlementOf(ok(executor(ctx), fiLiquidateTx(ow, ob, h, pots = Seq(op))), ctx, outerAsset)
      val v = outOf(ok(executor(ctx), pullTx(ow, created, settled, h, burn = Seq(Token(outerAsset, 3L)))), fvOf(ow), shareId)
      val split = ok(lender(ctx), splitTx(ow, outOf(mint, lenderTree(ctx), shareId),
        Seq(other(ctx) -> 300L, lender(ctx) -> 700L), h + 1))
      val held = outOf(split, otherTree(ctx), shareId)
      val alone = ok(other(ctx), partialTx(ow, v, held, 300L, other(ctx), h + 2))

      val paidErg = part(v.value, 300L, N)
      val paidUsd = part(sigUsd(v.tokens), 300L, N)
      val gain = w.coupon
      // The share claim with the inner pot claimed beside it, the vault going on with `left` nanoERG.
      def beside(left: Long): Tx = {
        val pay = tagged(otherTree(ctx), paidErg, v.id, Seq(Token(SigUSD, paidUsd)))
        val next = UTXO(v.contract, left, addSigUsd(v.toUTXO, -paidUsd).tokens,
          Seq(v.registers.head, longsValue(N, 700L, pullFee)) ++ v.registers.drop(2))
        txAt(ctx, h + 2, Seq(v.withCtxVar(0.toByte, int(1)).withCtxVar(1.toByte, int(0)), held, ip, wallet(ctx, other(ctx), 9, h + 2)),
          Seq(pay, next, claimedPot(ip, 1L)), other(ctx).getAddress, Seq(ib), burn = Seq(Token(shareId, 300L)))
      }
      no(other(ctx), beside(v.value - paidErg + gain))
      no(other(ctx), beside(v.value + gain - 1L))
      ok(other(ctx), beside(v.value + gain))

      // Without the pot: the last claimant takes the vault whole, the unit with it.
      val last = ok(lender(ctx), finalTx(ow, outOf(alone, fvOf(ow), shareId), outOf(split, lenderTree(ctx), shareId), lender(ctx), h + 3))
      val apart = ok(lender(ctx), txAt(ctx, h + 4, Seq(outOf(last, lenderTree(ctx), bondAsset)),
        Seq(UTXO(lenderTree(ctx), minBox, Seq(oneUnit))), lender(ctx).getAddress))
      claimsWhole(w, ib, ip, outOf(apart, lenderTree(ctx), bondAsset), lender(ctx), h + 5, w.coupon)
    }
  }

  for (kind <- kinds; repay <- Seq(true, false)) property(s"ZC share vault holding an FI unit ($kind, ${if (repay) "repaid" else "liquidated"}): the swept coupon is pulled and shared pro rata, after 400 of the 1000 shares sold through a sale order") {
    withCtx { ctx =>
      val w = world(ctx, kind)
      val (b, p) = paidOnce(w)
      val share = ErgoId.create("5b" * 32)
      val fee = 2000000L
      val v = inputAt(UTXO(scripts(ctx).fractionalVault, minBox + fee, Seq(Token(share, 1001L), oneUnit),
        Seq(bytesValue(bondAsset.getBytes), longsValue(1000L, 1000L, fee)), Some(w.start)), ctx, 30)
      val h = if (repay) w.due(0) + 5 else w.maturity.toInt
      val settled = settlementOf(if (repay) ok(borrower(ctx), fiRepayTx(w, b, h, pots = Seq(p)))
        else ok(executor(ctx), fiLiquidateTx(w, b, h, pots = Seq(p))), ctx)
      val bare = if (repay) repaid(w, b, h) else proceeds(w, b)
      settled.value shouldBe bare.value + p.value
      sigUsd(settled.tokens) shouldBe sigUsd(bare.tokens) + sigUsd(p.tokens)
      val next = UTXO(v.contract, v.value + settled.value - fee, v.tokens.head +: settled.tokens.drop(1),
        v.registers :+ settled.registers(1))
      val pulled = outOf(ok(executor(ctx), txAt(ctx, h, Seq(v.withCtxVar(0.toByte, int(0)), settled, wallet(ctx, executor(ctx), 7, h)),
        Seq(next), executor(ctx).getAddress, burn = Seq(Token(bondAsset, 3L)))), v.contract, share)

      // 400 of the lender's 1000 shares are sold to `other` through a sale order, at 10000 nanoERG a share.
      val ask = inputAt(UTXO(exchange(ctx).erg.saleOrder, 3000000L, Seq(Token(share, 400L)), Seq(bytesValue(hashOf(lenderTree(ctx))),
        longsValue(10000L, 1L, 1L, h + 50L)), Some(h)), ctx, 9).withCtxVar(0.toByte, int(0))
      val buy = ok(other(ctx), txAt(ctx, h + 1, Seq(ask, wallet(ctx, other(ctx), 11, h)), Seq(UTXO(lenderTree(ctx), 4000000L, Seq.empty,
        Seq(bytesValue(ask.id.getBytes), ErgoValue.of(400L))), UTXO(otherTree(ctx), minBox, Seq(Token(share, 400L)))), other(ctx).getAddress))

      val erg = part(pulled.value, 400L, 1000L)
      val assets = pulled.tokens.drop(1)
      val paid = assets.map(t => Token(t.id, part(t.amount, 400L, 1000L))).filter(_.amount > 0L)
      val left = assets.map(t => Token(t.id, t.amount - part(t.amount, 400L, 1000L))).filter(_.amount > 0L)
      val claim = ok(other(ctx), txAt(ctx, h + 2, Seq(pulled.withCtxVar(0.toByte, int(1)).withCtxVar(1.toByte, int(0)),
        outOf(buy, otherTree(ctx), share), wallet(ctx, other(ctx), 12, h + 2)),
        Seq(tagged(otherTree(ctx), erg, pulled.id, paid), UTXO(pulled.contract, pulled.value - erg, pulled.tokens.head +: left,
          Seq(pulled.registers.head, longsValue(1000L, 600L, fee), pulled.registers(2)))), other(ctx).getAddress,
        burn = Seq(Token(share, 400L))))
      val rest = outOf(claim, v.contract, share)
      val last = ok(lender(ctx), txAt(ctx, h + 3, Seq(rest.withCtxVar(1.toByte, int(0)),
        wallet(ctx, lender(ctx), 13, h, Seq(Token(share, 600L)))),
        Seq(tagged(lenderTree(ctx), rest.value, rest.id, rest.tokens.drop(1))), lender(ctx).getAddress, burn = Seq(Token(share, 1601L))))
      // The two claims together paid out everything the settlement brought, the coupon included; the rest is what the
      // claimants' own boxes brought: two wallets less the miner fees, and the nanoERG of the bought shares' box.
      val (ergOne, usdOne) = got(claim, otherTree(ctx))
      val (ergTwo, usdTwo) = got(last, lenderTree(ctx))
      ergOne + ergTwo - 2L * (slack - Parameters.MinFee) - minBox shouldBe v.value + settled.value - fee
      usdOne + usdTwo shouldBe sigUsd(settled.tokens)
    }
  }

  // ═══ A UNIT IN AN AUCTION LOT AND IN A SALE ORDER ═══

  for (kind <- kinds) property(s"auction lot ($kind): the key that buys the unit, or that gets it back unsold, claims the whole coupon") {
    withCtx { ctx =>
      val w = world(ctx, kind)
      val (b, p) = paidOnce(w)
      val h = w.due(0) + 50
      def lot(expiry: Long): InputUTXO = inputAt(UTXO(exchange(ctx).erg.lotAuction, 3000000L, Seq(oneUnit), Seq(bytesValue(hashOf(lenderTree(ctx))),
        longsValue(1000000000L, 1000000000L, h - 10L, h - 5L, expiry, 0L)), Some(h - 20)), ctx, 9).withCtxVar(0.toByte, int(0))
      val open = lot(h + 100L)
      val buy = ok(other(ctx), txAt(ctx, h, Seq(open, wallet(ctx, other(ctx), 11, h)), Seq(UTXO(lenderTree(ctx), 1003000000L, Seq.empty,
        Seq(bytesValue(open.id.getBytes))), UTXO(otherTree(ctx), minBox, Seq(oneUnit))), other(ctx).getAddress))
      claimsWhole(w, b, p, outOf(buy, otherTree(ctx), bondAsset), other(ctx), h + 1, w.coupon)
      val expired = lot(h.toLong)
      val back = ok(executor(ctx), txAt(ctx, h, Seq(expired, wallet(ctx, executor(ctx), 11, h)), Seq(UTXO(lenderTree(ctx), 3000000L, Seq(oneUnit),
        Seq(bytesValue(expired.id.getBytes)))), executor(ctx).getAddress))
      claimsWhole(w, b, p, outOf(back, lenderTree(ctx), bondAsset), lender(ctx), h + 1, w.coupon)
    }
  }

  property("known and pinned: an ERG coupon claimed into the seller's own ERG sale order goes to whoever refunds the order after it expires") {
    withCtx { ctx =>
      val w = world(ctx, ErgBond)
      val (b, p) = paidOnce(w)
      val h = w.due(0) + 50
      // Funded with 3000000 nanoERG: 1000000 returns to the seller, 2000000 is the refund fee.
      val ask = inputAt(UTXO(exchange(ctx).erg.saleOrder, 3000000L, Seq(oneUnit), Seq(bytesValue(hashOf(lenderTree(ctx))),
        longsValue(4000000000L, 1L, 1L, h + 5L)), Some(h - 20)), ctx, 9)
      val into = ok(lender(ctx), txAt(ctx, h, Seq(ask, p, wallet(ctx, lender(ctx), 11, h - 5)),
        Seq(ask.toUTXO.addValue(w.coupon), claimedPot(p, 1L)), lender(ctx).getAddress, Seq(b)))
      val full = outOf(into, ask.contract, bondAsset).withCtxVar(0.toByte, int(0))
      val s = ok(executor(ctx), txAt(ctx, h + 6, Seq(full, wallet(ctx, executor(ctx), 7, h)),
        Seq(UTXO(lenderTree(ctx), minBox, Seq(oneUnit), Seq(bytesValue(full.id.getBytes)))), executor(ctx).getAddress))
      got(s, contractOf(executor(ctx)))._1 shouldBe slack - Parameters.MinFee + 2000000L + w.coupon
      got(s, lenderTree(ctx))._1 shouldBe minBox
    }
  }
}
