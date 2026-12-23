package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

import scala.collection.JavaConverters._

/**
 * FI_Standard_CouponVault as the coupon pot of one bond: what a spend beside the bond must keep (carry), what a
 * settlement must take (sweep), and who may collect the coupons and when (claim).
 *
 * Bonds here are boxes built with coupon 0 paid and R4 naming `potNft`, except where a chain starts at the first
 * Pay. The default pot holds one coupon, unclaimed. The bond's own rules about the pot are in FiStandardBondSpec.
 *
 * One rule, one test (`rule`): the pot refuses `bad`, accepts `good`, which differs from it in one thing, and the
 * pot compiled without the rule accepts `bad`. So that rule, and nothing unrelated, refused it. A rule whose
 * absence only shuts out honest spends is shown the other way round (`needed`): the pot accepts `good`, and
 * without the rule refuses it.
 */
class FiStandardPotSpec extends AnyPropSpec with FiStandardSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardSpecBase.PotFloor

  private val kinds = Seq[Kind](TokenBond, ErgBond)
  private val junk: ErgoId = ErgoId.create("c3" * 32)
  private val open: Contract = Contract.SIGMA_TRUE

  private def pot(ctx: BlockchainContext): Contract = fi(ctx).couponVault

  // ─── boxes ────────────────────────────────────────────────────────────────

  /** The bond with coupon 0 paid; as a data input unless given another index. */
  private def bond(w: W, paid: Long = 1L, last: Long = -1L, deadline: Long = 0L, index: Int = 3): InputUTXO =
    inputAt(fiBox(w, paid, last, deadline), w.ctx, index)

  /** The bond's pot at script `c` (default the real one), created at coupon 0's Pay. */
  private def potAt(w: W, c: Contract = null, claimed: Long = 0L, coupons: Long = -1L, extraErg: Long = 0L,
                    created: Int = -1): InputUTXO =
    potIn(w, potBox(w, claimed = claimed, coupons = coupons, extraErg = extraErg, contract = c),
      if (created < 0) w.due(0) - 10 else created)

  /** A height at which no claim window is open: 50 blocks after coupon 0's due height. */
  private def calmAt(w: W): Int = w.due(0) + 50
  /** A height at which checkpoint 0 records. */
  private def recordAt(w: W): Int = w.due(0) + 5

  /** A box holding `tokens` and the registers of the bond with coupon 0 paid, R4 naming `r4`, at any script. */
  private def look(w: W, contract: Contract, tokens: Seq[Token], r4: ErgoId = potNft, index: Int = 4): InputUTXO =
    inputAt(fiBox(w, paid = 1L, nft = r4, tokens = tokens).setContract(contract), w.ctx, index, "ef" * 32)

  private def units(n: Long, asset: ErgoId = bondAsset): Seq[Token] = Seq(Token(asset, n))

  /** The pot without its coupons, the floor and the NFT kept. */
  private def stripped(w: W, p: InputUTXO): UTXO = potNext(w, p, -uncollected(w, p))

  private def withR(u: UTXO, i: Int, v: ErgoValue[_]): UTXO = u.setRegs(u.registers.updated(i - 4, v): _*)

  // ─── transactions ─────────────────────────────────────────────────────────

  /** A stranger's Record breach beside the pot, `outs` in the pot's place. */
  private def recordWith(w: W, p: InputUTXO, outs: Seq[UTXO], extraIns: Seq[InputUTXO] = Seq.empty,
                         burnNft: Boolean = false, by: ErgoProver = null): Tx =
    recordTx(w, bond(w, index = 0), recordAt(w), 0L, by = by, extraOuts = outs, extraIns = p +: extraIns,
      burn = if (burnNft) Seq(p.tokens.head) else Seq.empty)

  /** The settlement holding everything the pot holds on top of `u`. */
  private def withPot(w: W, u: UTXO, p: InputUTXO): UTXO = onTop(u, Seq(p))

  /** The bond with coupon 0 paid, spent, its pot script the one `p` is at. */
  private def bondOver(w: W, p: InputUTXO): InputUTXO =
    if (p.contract.ergoTreeHex == pot(w.ctx).ergoTreeHex) bond(w, index = 0)
    else inputAt(fiBox(w, paid = 1L).setContract(FiStandardSpecBase.bondVariant(w.ctx, repaymentBytes(w), p.contract)), w.ctx, 0)

  /** A repayment that spends the pot, its NFT burned; `settle` defaults to the repayment plus the whole pot. */
  private def sweepTx(w: W, p: InputUTXO, h: Int, settle: UTXO = null, burnNft: Boolean = true,
                      extraOuts: Seq[UTXO] = Seq.empty, extraIns: Seq[InputUTXO] = Seq.empty, b0: InputUTXO = null): Tx = {
    val b = if (b0 == null) bondOver(w, p) else b0
    txAt(w.ctx, h, Seq(vars(b, Seq(1 -> int(0), 2 -> int(1))), p, wallet(w.ctx, borrower(w.ctx), 6, h, borrowerFunds)) ++ extraIns,
      Seq(if (settle == null) withPot(w, repaid(w, b, h), p) else settle, returned(w, b)) ++ extraOuts,
      borrower(w.ctx).getAddress, burn = if (burnNft) Seq(p.tokens.head) else Seq.empty)
  }

  /**
   * The pot swept beside a box at an always-true script that holds the 2 units and names it, so the pot's own rules
   * alone are left to refuse.
   */
  private def looseSweep(w: W, p: InputUTXO, outs: Seq[UTXO], extraIns: Seq[InputUTXO] = Seq.empty): Tx =
    txAt(w.ctx, calmAt(w), Seq(look(w, open, units(2L)), p, wallet(w.ctx, borrower(w.ctx), 6, calmAt(w), borrowerFunds)) ++ extraIns,
      outs, borrower(w.ctx).getAddress, burn = Seq(p.tokens.head))

  private def claim(w: W, c: Contract, data: Seq[InputUTXO] = null, h: Int = -1): Tx =
    potClaimTx(w, potAt(w, c), if (data == null) Seq(bond(w)) else data, if (h < 0) calmAt(w) else h)

  /** A home at an always-true script holding the unit, R4 the lender's script hash, and its successor. */
  private def homeBox(w: W): UTXO =
    UTXO(open, minBox * 5L, units(1L), Seq(bytesValue(hashOf(lenderTree(w.ctx)))))
  private def homeNext(w: W, p: InputUTXO, lessErg: Long = 0L, lessTok: Long = 0L, script: Contract = open,
                       r4: Array[Byte] = null, unit: Boolean = true, coupons: Boolean = true): UTXO = {
    val t = if (coupons) sigUsd(p.tokens) - lessTok else 0L
    UTXO(script, homeBox(w).value + (if (coupons) p.value - math.min(p.value, PotFloor) - lessErg else 0L),
      (if (unit) units(1L) else Nil) ++ (if (t > 0L) Seq(Token(SigUSD, t)) else Nil),
      Seq(bytesValue(if (r4 != null) r4 else hashOf(lenderTree(w.ctx)))))
  }
  /** Anyone (the executor) claims for the unit at the always-true home. */
  private def homeClaim(w: W, c: Contract, outs: InputUTXO => Seq[UTXO], homeCreated: Int = -1, h0: Int = -1,
                        coupons: Long = -1L): Tx = {
    val h = if (h0 < 0) calmAt(w) else h0
    val p = potAt(w, c, coupons = coupons)
    potClaimTx(w, p, Seq(bond(w)), h, by = executor(w.ctx), outs = outs(p),
      home = inputAt(homeBox(w).setCreationHeight(if (homeCreated < 0) h - 100 else homeCreated), w.ctx, 8, "fa" * 32),
      extraIns = Seq(wallet(w.ctx, executor(w.ctx), 11, h - 5)))
  }

  // ─── one rule at a time ───────────────────────────────────────────────────

  private type Build = (W, Contract) => Tx

  private def rule(title: String, kind: Kind, by: BlockchainContext => ErgoProver, edits: (String, String)*)
                  (good: Build)(bad: Build): Unit =
    property(title) {
      withCtx { ctx =>
        val w = world(ctx, kind)
        no(by(ctx), bad(w, pot(ctx)))
        ok(by(ctx), good(w, pot(ctx)))
        ok(by(ctx), bad(w, FiStandardSpecBase.potVariant(ctx, edits: _*)))
      }
    }

  private def needed(title: String, kind: Kind, by: BlockchainContext => ErgoProver, edits: (String, String)*)
                    (good: Build): Unit =
    property(title) {
      withCtx { ctx =>
        val w = world(ctx, kind)
        ok(by(ctx), good(w, pot(ctx)))
        no(by(ctx), good(w, FiStandardSpecBase.potVariant(ctx, edits: _*)))
      }
    }

  private val stranger: BlockchainContext => ErgoProver = executor(_)
  private val holder: BlockchainContext => ErgoProver = lender(_)
  private val payer: BlockchainContext => ErgoProver = borrower(_)

  // ═══ A POT'S LIFE ═════════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"pot ($kind): paid, claimed, paid again and swept at repayment; the holder ends with every coupon") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val first = ok(borrower(ctx), payTx(w, fiIn(w, fiBox(w)), w.due(0) - 10))
        val (b1, p1) = (spendOutput(first, 0), spendOutput(first, 1))
        uncollected(w, p1) shouldBe w.coupon
        // The holder claims coupon 0: the pot keeps its NFT and 1000000 nanoERG and counts the claim.
        val c1 = ok(lender(ctx), potClaimTx(w, p1, Seq(b1), claimableAt(p1)))
        val q1 = spendOutput(c1, 0)
        q1.tokens shouldBe Seq(Token(p1.tokens.head.id, 1L))
        q1.value shouldBe PotFloor
        q1.registers shouldBe potRegs(w, claimed = 1L)
        // Nothing new is there until the next Pay, the new pot's own 16 blocks past.
        no(lender(ctx), potClaimTx(w, q1, Seq(b1), claimableAt(q1)))
        // Coupons 1 and 2 go into the same pot; one claim takes both.
        val second = ok(borrower(ctx), payTx(w, b1, w.due(1) - 10, pots = Seq(q1)))
        val third = ok(borrower(ctx), payTx(w, spendOutput(second, 0), w.due(2) - 10, pots = Seq(spendOutput(second, 1))))
        val (b3, p3) = (spendOutput(third, 0), spendOutput(third, 1))
        uncollected(w, p3) shouldBe 2L * w.coupon
        val c3 = spendOutput(ok(lender(ctx), potClaimTx(w, p3, Seq(b3), claimableAt(p3))), 0)
        c3.registers shouldBe potRegs(w, claimed = 3L)
        // Repaid with two coupons unclaimed: they are in the settlement on top of the repayment, and the holder of
        // the unit takes them with it.
        val settled = ok(borrower(ctx), sweepTx(w, p3, w.due(2) + 5, b0 = b3))
        val vault = spendOutput(settled, 0)
        if (w.erg) vault.value shouldBe w.repayment + batchingFee + PotFloor + 2L * w.coupon
        else sigUsd(vault.tokens) shouldBe w.repayment + 2L * w.coupon
        ok(lender(ctx), burnUnitsTx(w, vault, w.due(2) + 6, w.due(2)))
      }
    }
  }

  property("cost: first Pay, later Pay, claim at a key home and at a contract home") {
    withCtx { ctx =>
      for (kind <- kinds) {
        val w = world(ctx, kind)
        val first = ok(borrower(ctx), payTx(w, fiIn(w, fiBox(w)), w.due(0) - 10))
        val later = ok(borrower(ctx), payTx(w, spendOutput(first, 0), w.due(1) - 10, pots = Seq(spendOutput(first, 1))))
        val key = ok(lender(ctx), claim(w, pot(ctx)))
        val home = ok(executor(ctx), homeClaim(w, pot(ctx), p => Seq(homeNext(w, p))))
        val swept = ok(borrower(ctx), sweepTx(w, potAt(w), calmAt(w)))
        println(s"FICOST|pot $kind|first Pay=${first.getCost}|later Pay=${later.getCost}|claim, key home=${key.getCost}|" +
          s"claim, contract home=${home.getCost}|repayment with sweep=${swept.getCost}")
        println(s"FISIZE|pot $kind|tree=${pot(ctx).propBytes.length}|box, 1 coupon=${outBytes(first, 1)}|box, 2 coupons=${outBytes(later, 1)}")
        Seq(first, later, key, home, swept).foreach(_.getCost should be < 100000)
      }
    }
  }

  // ═══ CARRY ════════════════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"carry ($kind): every path that re-creates the bond carries the pot whole, and none can empty it") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = recordAt(w)
        val b = bond(w, index = 0)
        val breached = bond(w, last = 0L, deadline = h + 50L, index = 0)
        val p = potAt(w)
        val lw = world(ctx, kind, life = 700000L)
        val rh = lw.start + RefreshAge + 1
        val old = potAt(lw, created = lw.start)
        val lb = bond(lw, paid = 3L, index = 0)
        Seq[(String, ErgoProver, InputUTXO, Seq[UTXO] => Tx)](
          ("Record breach", executor(ctx), p, o => recordTx(w, b, h, 0L, extraIns = Seq(p), extraOuts = o)),
          ("Cure", borrower(ctx), p, o => cureTx(w, breached, h, extraIns = Seq(p), extraOuts = o)),
          ("Recollateralize", borrower(ctx), p, o => recollatTx(w, b, h, extraIns = Seq(p), extraOuts = o)),
          ("Refresh", executor(ctx), old, o => refreshTx(lw, lb, rh, extraIns = Seq(old), extraOuts = o))
        ).foreach { case (name, by, q, tx) =>
          withClue(s"$name: ") {
            // A Refresh stamps the bond in the past; the pot beside it stays within 15 blocks of HEIGHT.
            val next = spendOutput(ok(by, tx(Seq(potNext(w, q)))), 1)
            (next.value, next.tokens, next.registers) shouldBe ((q.value, q.tokens, q.registers))
            no(by, tx(Seq(stripped(w, q))))
            no(by, tx(Seq(potNext(w, q, -1L))))
            no(by, tx(Seq.empty))
          }
        }
        // A carrier may add of the coupon asset or nanoERG.
        ok(borrower(ctx), recollatTx(w, b, h, extraIns = Seq(p), extraOuts = Seq(potNext(w, p, 1L).addValue(5L))))
        // A Pay's own coupon goes on top; the pot's rule alone holds what was there before.
        ok(borrower(ctx), payTx(w, b, h, pots = Seq(p)))
        no(borrower(ctx), payTx(w, b, h, pots = Seq(p), pot = potNext(w, p, -1L)))
      }
    }
  }

  rule("carry: the successor's R4 is the bond asset, so nobody re-keys the pot to a token of their own", TokenBond, stranger,
    "n.R4[Coll[Byte]].get == asset && n.R6" -> "n.R6")(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(potNext(w, p))) })(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(withR(potNext(w, p), 4, bytesValue(otherBondAsset.getBytes)))) })

  property("carry: a pot re-keyed to another token could be emptied by whoever holds 2 of it") {
    withCtx { ctx =>
      val w = world(ctx)
      val me = executor(ctx)
      // The pot without its R4 rule: re-keyed beside a Record breach, then swept into a vault of the other token.
      val m = FiStandardSpecBase.potVariant(ctx, "n.R4[Coll[Byte]].get == asset && n.R6" -> "n.R6")
      val p = potAt(w, m)
      val rekeyed = spendOutput(ok(me, recordWith(w, p, Seq(withR(potNext(w, p), 4, bytesValue(otherBondAsset.getBytes))))), 1)
      val h = w.due(0) + 20
      def take(q: InputUTXO, extra: Seq[Token]): Tx = txAt(ctx, h,
        Seq(q, look(w, open, units(2L, otherBondAsset)), wallet(ctx, me, 11, h - 5)),
        Seq(UTXO(scripts(ctx).vault, minBox + q.value, units(2L, otherBondAsset) ++ extra,
          Seq(bytesValue(otherNft.getBytes), ErgoValue.of(1.toByte)))), me.getAddress, burn = Seq(q.tokens.head))
      ok(me, take(rekeyed, Seq(Token(SigUSD, w.coupon))))
      // The real pot is never re-keyed, and as it stands the other token opens nothing.
      no(me, take(potAt(w), Seq(Token(SigUSD, w.coupon))))
    }
  }

  for ((name, v) <- Seq("lowered" -> 0L, "raised" -> 5L))
    rule(s"carry: the count of claimed coupons, R5, cannot be $name", TokenBond, stranger,
      "shaped(n) && n.R5[Long].get == claimed &&" -> "shaped(n) &&")(
      (w, c) => { val p = potAt(w, c, claimed = 1L); recordWith(w, p, Seq(potNext(w, p))) })(
      (w, c) => { val p = potAt(w, c, claimed = 1L); recordWith(w, p, Seq(withR(potNext(w, p), 5, ErgoValue.of(v)))) })

  rule("carry: the coupon token's id, R6, cannot change", TokenBond, stranger, "n.R6[Coll[Byte]].get == coin &&" -> "")(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(potNext(w, p))) })(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(withR(potNext(w, p), 6, bytesValue(junk.getBytes)))) })

  rule("carry: no R7 may be added", TokenBond, stranger, "n.R7[Coll[Byte]].isDefined == false &&" -> "true &&")(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(potNext(w, p))) })(
    (w, c) => { val p = potAt(w, c); val u = potNext(w, p); recordWith(w, p, Seq(u.setRegs(u.registers :+ bytesValue(Array.fill[Byte](64)(7)): _*))) })

  private def carryStamped(back: Int): Build = (w, c) => {
    val p = potAt(w, c)
    val h = w.start + 300
    recollatTx(w, bond(w, index = 0), h, extraIns = Seq(p), extraOuts = Seq(potNext(w, p).setCreationHeight(h - back)), payerCreated = h - 100)
  }
  rule("carry: the successor is stamped at HEIGHT - 15 or later", TokenBond, payer, "n.creationInfo._1 >= HEIGHT - 15 &&" -> "true &&")(
    carryStamped(15))(carryStamped(16))

  private def withJunk(w: W): InputUTXO = wallet(w.ctx, executor(w.ctx), 12, w.due(0) - 60, Seq(Token(junk, 5L), Token(SigUSD, 5L)))
  rule("carry: no token but the NFT and the coupon token may be added", TokenBond, stranger,
    "(n.tokens.size == 1 || (n.tokens.size == 2 && coin.size > 0 && n.tokens(1)._1 == coin))" -> "true")(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(potNext(w, p)), Seq(withJunk(w))) })(
    (w, c) => { val p = potAt(w, c); val u = potNext(w, p); recordWith(w, p, Seq(u.setTokens(u.tokens :+ Token(junk, 1L): _*)), Seq(withJunk(w))) })
  rule("carry: an empty token pot takes on no token but the coupon token", TokenBond, stranger, " && n.tokens(1)._1 == coin))" -> "))")(
    (w, c) => { val p = potAt(w, c, claimed = 1L, coupons = 0L); recordWith(w, p, Seq(potNext(w, p, 1L)), Seq(withJunk(w))) })(
    (w, c) => { val p = potAt(w, c, claimed = 1L, coupons = 0L); val u = potNext(w, p); recordWith(w, p, Seq(u.setTokens(u.tokens :+ Token(junk, 1L): _*)), Seq(withJunk(w))) })
  property("carry: an ERG pot takes on no token at all") {
    withCtx { ctx =>
      val w = world(ctx, ErgBond)
      val p = potAt(w)
      ok(executor(ctx), recordWith(w, p, Seq(potNext(w, p)), Seq(withJunk(w))))
      Seq(junk, SigUSD).foreach(t => withClue(s"$t: ")(no(executor(ctx),
        recordWith(w, p, Seq({ val u = potNext(w, p); u.setTokens(u.tokens :+ Token(t, 1L): _*) }), Seq(withJunk(w))))))
    }
  }

  rule("carry: the nanoERG of an ERG pot cannot fall", ErgBond, stranger,
    "n.value >= SELF.value && coinIn(n) >= coinIn(SELF)" -> "coinIn(n) >= coinIn(SELF)")(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(potNext(w, p))) })(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(potNext(w, p, -1L))) })
  rule("carry: the coupon tokens of a token pot cannot fall", TokenBond, stranger,
    "n.value >= SELF.value && coinIn(n) >= coinIn(SELF)" -> "n.value >= SELF.value")(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(potNext(w, p))) })(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(potNext(w, p, -1L))) })
  rule("carry: the successor is at the pot script", TokenBond, stranger,
    "n.propositionBytes == SELF.propositionBytes && n.tokens(0)._2 == 1L" -> "n.tokens(0)._2 == 1L")(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(potNext(w, p))) })(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(potNext(w, p).setContract(open))) })

  // ═══ SWEEP OR CARRY ═══════════════════════════════════════════════════════
  // A settlement is told apart by an output at the bond vault script whose tokens(0) is exactly 2 units.

  private def vaultOut(w: W, tokens: Seq[Token]): UTXO =
    UTXO(scripts(w.ctx).vault, minBox, tokens, Seq(bytesValue(potNft.getBytes), ErgoValue.of(0.toByte)))

  needed("sweep or carry: the re-created bond holds 2 units but is no settlement, so the pot beside it is carried", TokenBond, stranger,
    "OUTPUTS.exists { (p: Box) =>\n        blake2b256(p.propositionBytes) == CONST_VAULT_HASH &&" -> "OUTPUTS.exists { (p: Box) =>\n       ")(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(potNext(w, p))) })
  needed("sweep or carry: an output at the vault script holding no token is no settlement", TokenBond, stranger,
    "blake2b256(p.propositionBytes) == CONST_VAULT_HASH && p.tokens.size > 0 &&\n        p.tokens(0)" ->
      "blake2b256(p.propositionBytes) == CONST_VAULT_HASH &&\n        p.tokens(0)")(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(vaultOut(w, Seq.empty), potNext(w, p))) })
  needed("sweep or carry: an output at the vault script holding 2 of another token is no settlement", TokenBond, stranger,
    "p.tokens.size > 0 &&\n        p.tokens(0)._1 == asset &&" -> "p.tokens.size > 0 &&\n       ")(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(vaultOut(w, units(2L, otherBondAsset)), potNext(w, p)),
      Seq(wallet(w.ctx, executor(w.ctx), 12, w.due(0) - 60, units(2L, otherBondAsset)))) })
  needed("sweep or carry: an output at the vault script holding the 1 circulating unit is no settlement", TokenBond, holder,
    "p.tokens(0)._1 == asset && p.tokens(0)._2 == 2L\n    }" -> "p.tokens(0)._1 == asset\n    }")(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(vaultOut(w, units(1L)), potNext(w, p)),
      Seq(unit(w.ctx, w.due(0) - 60)), by = lender(w.ctx)) })

  property("sweep or carry: beside a bond that does not settle, no look-alike settlement lets the pot's NFT burn") {
    withCtx { ctx =>
      for (kind <- kinds) {
        val w = world(ctx, kind)
        val p = potAt(w)
        ok(executor(ctx), recordWith(w, p, Seq(potNext(w, p))))
        no(executor(ctx), recordWith(w, p, Seq.empty, burnNft = true))
        no(executor(ctx), recordWith(w, p, Seq(withPot(w, vaultOut(w, Seq.empty), p)), burnNft = true))
        no(executor(ctx), recordWith(w, p, Seq(withPot(w, vaultOut(w, units(2L, otherBondAsset)), p)),
          Seq(wallet(ctx, executor(ctx), 12, w.due(0) - 60, units(2L, otherBondAsset))), burnNft = true))
        no(lender(ctx), recordWith(w, p, Seq(withPot(w, vaultOut(w, units(1L)), p)),
          Seq(unit(ctx, w.due(0) - 60)), burnNft = true, by = lender(ctx)))
      }
    }
  }

  // ═══ SWEEP ════════════════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"sweep ($kind): a repayment puts the pot's whole content in the settlement, nothing unclaimed or something a carrier added included") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = calmAt(w)
        Seq("one coupon" -> potAt(w), "nothing uncollected" -> potAt(w, claimed = 1L, coupons = 0L),
          "3 ERG more" -> potAt(w, extraErg = 3000000000L), "7 more of the coupon asset" -> potAt(w, coupons = w.coupon + 7L)
        ).foreach { case (name, p) =>
          withClue(s"$name: ")(ok(borrower(ctx), sweepTx(w, p, h)))
        }
        // The claim windows are a claim's: a repayment settles inside each.
        ok(borrower(ctx), sweepTx(w, potAt(w), w.due(1) + grace - 1))
        ok(borrower(ctx), sweepTx(w, potAt(w), w.due(0) + 99, b0 = bond(w, last = 0L, deadline = w.due(0) + 100L, index = 0)))
        ok(borrower(ctx), sweepTx(w, potAt(w, coupons = 3L * w.coupon), w.maturity.toInt - 1, b0 = bond(w, paid = 3L, index = 0)))
      }
    }
  }

  property("sweep: an ERG bond's liquidation puts the pot's nanoERG in the settlement") {
    withCtx { ctx =>
      val w = world(ctx, ErgBond)
      val h = w.due(1) + grace
      val b = bond(w, index = 0)
      // 5 ERG added by a carrier: the pot is worth more than the bond's collateral, so leaving it out shows.
      val p = potAt(w, extraErg = 5000000000L)
      def tx(out: UTXO): Tx = txAt(ctx, h, Seq(vars(b, Seq(0 -> liqVar(fi(ctx).payout), 1 -> int(0))), p), Seq(out),
        executor(ctx).getAddress, burn = Seq(p.tokens.head))
      ok(executor(ctx), tx(withPot(w, proceeds(w, b), p)))
      no(executor(ctx), tx(proceeds(w, b)))
    }
  }

  rule("sweep: the pot's NFT is burned", TokenBond, payer, "sigmaProp(nftLeft == 0L && OUTPUTS.exists" -> "sigmaProp(OUTPUTS.exists")(
    (w, c) => sweepTx(w, potAt(w, c), calmAt(w)))((w, c) => sweepTx(w, potAt(w, c), calmAt(w), burnNft = false))

  rule("sweep: the settlement holds at least the pot's nanoERG", ErgBond, payer,
    "p.value >= SELF.value && coinIn(p) >= coinIn(SELF)" -> "coinIn(p) >= coinIn(SELF)")(
    (w, c) => { val p = potAt(w, c); looseSweep(w, p, Seq(withPot(w, vaultOut(w, units(2L)), p).setValue(p.value))) }) {
    (w, c) => { val p = potAt(w, c); looseSweep(w, p, Seq(withPot(w, vaultOut(w, units(2L)), p).setValue(p.value - 1L))) }
  }
  rule("sweep: the settlement holds at least the pot's coupon tokens", TokenBond, payer,
    "p.value >= SELF.value && coinIn(p) >= coinIn(SELF)" -> "p.value >= SELF.value")(
    (w, c) => { val p = potAt(w, c); looseSweep(w, p, Seq(withPot(w, vaultOut(w, units(2L)), p))) }) {
    (w, c) => { val p = potAt(w, c); looseSweep(w, p, Seq(vaultOut(w, units(2L) :+ Token(SigUSD, w.coupon - 1L)).addValue(p.value))) }
  }

  /** Two outputs at the vault script: the settlement without the pot's coupons, and `side` holding them. */
  private def splitSweep(side: Seq[Token], extra: W => InputUTXO): Build = (w, c) => {
    val p = potAt(w, c)
    looseSweep(w, p, Seq(vaultOut(w, units(2L)), withPot(w, vaultOut(w, side), p)), Seq(extra(w)))
  }
  private val whole: Build = (w, c) => { val p = potAt(w, c); looseSweep(w, p, Seq(withPot(w, vaultOut(w, units(2L)), p))) }
  private val Content = "p.tokens(0)._1 == asset && p.tokens(0)._2 == 2L &&\n            p.value"
  rule("sweep: the coupons go to the settlement, not to a vault-script box holding 2 of another token", TokenBond, payer,
    Content -> "p.tokens(0)._2 == 2L &&\n            p.value")(whole)(
    splitSweep(units(2L, otherBondAsset), w => wallet(w.ctx, borrower(w.ctx), 12, w.due(0), units(2L, otherBondAsset))))
  rule("sweep: the coupons go to the settlement, not to a vault-script box holding the 1 circulating unit", TokenBond, payer,
    Content -> "p.tokens(0)._1 == asset &&\n            p.value")(whole)(
    splitSweep(units(1L), w => unit(w.ctx, w.due(0), holder = borrower(w.ctx))))
  needed("sweep: a vault-script output holding no token may stand before the settlement", TokenBond, payer,
    "CONST_VAULT_HASH && p.tokens.size > 0 &&\n            p.tokens(0)" -> "CONST_VAULT_HASH &&\n            p.tokens(0)")(
    (w, c) => {
      val p = potAt(w, c)
      val (b, h) = (bondOver(w, p), calmAt(w))
      txAt(w.ctx, h, Seq(vars(b, Seq(1 -> int(1), 2 -> int(2))), p, wallet(w.ctx, borrower(w.ctx), 6, h, borrowerFunds)),
        Seq(vaultOut(w, Seq.empty), withPot(w, repaid(w, b, h), p), returned(w, b)), borrower(w.ctx).getAddress, burn = Seq(p.tokens.head))
    })

  for (kind <- kinds) {
    property(s"sweep ($kind): a box at the bond script with 2 units, the pot's NFT in R4 and terms of its own cannot take the coupons") {
      withCtx { ctx =>
        // What someone who came by the 2 units could build: the genuine script, an always-true R8, a past maturity.
        val w = world(ctx, kind)
        val h = w.start + 1100000
        val me = executor(ctx)
        val any = alwaysTrue(ctx)
        val fake = vars(inputAt(fiBox(w, tokens = units(2L), liq = any, nft = potNft, stamp = h - 10,
          r9 = Seq(batchingFee, 0L, 1L, 1L, -1L, 0L, 0L)), ctx, 4, "ef" * 32), Seq(0 -> liqVar(any), 1 -> int(0)))
        def tx(c: Contract, coupons: Boolean): Tx = {
          val p = potAt(w, c)
          val bare = settled(w, fake, minBox, units(2L), 1.toByte)
          txAt(ctx, h, Seq(fake, p, wallet(ctx, me, 11, h - 5)), Seq(if (coupons) withPot(w, bare, p) else bare), me.getAddress,
            burn = Seq(p.tokens.head))
        }
        no(me, tx(pot(ctx), coupons = false))
        // Into the settlement script they may go: only the holder of the circulating unit opens it.
        ok(me, tx(pot(ctx), coupons = true))
        ok(me, tx(FiStandardSpecBase.potVariant(ctx,
          "p.value >= SELF.value && coinIn(p) >= coinIn(SELF)" -> "true"), coupons = false))
      }
    }
  }

  // ═══ CLAIM: WHO AND WHERE TO ══════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"claim ($kind): at a key home the key signs and the outputs are free; without its signature nothing moves") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        ok(lender(ctx), claim(w, pot(ctx)))
        no(borrower(ctx), potClaimTx(w, potAt(w), Seq(bond(w)), calmAt(w), home = unit(ctx, w.due(0)), by = borrower(ctx)))
        no(executor(ctx), potClaimTx(w, potAt(w), Seq(bond(w)), calmAt(w), home = unit(ctx, w.due(0)), by = executor(ctx)))
        // Whoever bought the unit holds the claim.
        ok(other(ctx), potClaimTx(w, potAt(w), Seq(bond(w)), calmAt(w), by = other(ctx)))
      }
    }

    property(s"claim ($kind): at a contract home anyone sends it; the home gains the whole payout, and one unit short is refused") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        Seq(1L, 201L, 100000L).foreach { n =>
          withClue(s"$n uncollected: ") {
            def tx(less: Long): Tx = homeClaim(w, pot(ctx),
              p => Seq(if (w.erg) homeNext(w, p, lessErg = less) else homeNext(w, p, lessTok = less)), coupons = n)
            ok(executor(ctx), tx(0L))
            no(executor(ctx), tx(1L))
          }
        }
      }
    }
  }

  property("claim: nanoERG a carrier added to a token bond's pot goes to a contract home with the coupons, and 1 nanoERG short is refused") {
    withCtx { ctx =>
      val w = world(ctx, TokenBond)
      val h = calmAt(w)
      val added = 7000000L
      val p = potAt(w, coupons = 1000L, extraErg = added)
      // The home holds none of the coupon token, or some of it ahead of the unit.
      Seq(0L, 40L).foreach { had =>
        withClue(s"home holding $had raw SigUSD: ") {
          val home = homeBox(w).setTokens((if (had > 0L) Seq(Token(SigUSD, had)) else Nil) ++ units(1L): _*)
          def tx(lessErg: Long, lessTok: Long): Tx = potClaimTx(w, p, Seq(bond(w)), h, by = executor(ctx),
            outs = Seq(home.setTokens(Seq(Token(SigUSD, had + 1000L - lessTok)) ++ units(1L): _*).addValue(added - lessErg)),
            home = inputAt(home.setCreationHeight(h - 100), ctx, 8, "fa" * 32), extraIns = Seq(wallet(ctx, executor(ctx), 11, h - 5)))
          ok(executor(ctx), tx(0L, 0L))
          no(executor(ctx), tx(1L, 0L))
          no(executor(ctx), tx(0L, 1L))
        }
      }
    }
  }

  private val AtHome = "p.propositionBytes == home && units(p) == 1L &&"
  private val good: Build = (w, c) => homeClaim(w, c, p => Seq(homeNext(w, p)))
  rule("claim: a contract home's payout stays at the home's script", TokenBond, stranger, AtHome -> "units(p) == 1L &&")(good)(
    (w, c) => homeClaim(w, c, p => Seq(homeNext(w, p, script = contractOf(executor(w.ctx))))))
  rule("claim: a contract home's payout is in the box that holds the unit", TokenBond, stranger, AtHome -> "p.propositionBytes == home &&")(good)(
    (w, c) => homeClaim(w, c, p => Seq(homeNext(w, p, coupons = false), homeNext(w, p, unit = false))))
  rule("claim: a contract home keeps its R4, so its unit is not re-listed for someone else in the claim", TokenBond, stranger,
    "p.R4[Coll[Byte]].get == h.R4[Coll[Byte]].get &&" -> "true &&")(good)(
    (w, c) => homeClaim(w, c, p => Seq(homeNext(w, p, r4 = hashOf(contractOf(executor(w.ctx)))))))
  rule("claim: a contract home gains the whole nanoERG payout", ErgBond, stranger, "p.value >= h.value + payErg &&" -> "true &&")(good)(
    (w, c) => homeClaim(w, c, p => Seq(homeNext(w, p, lessErg = 1L))))
  rule("claim: a contract home gains all of the coupon tokens", TokenBond, stranger,
    "p.value >= h.value + payErg &&\n                    coinIn(p) >= coinIn(h) + payTok" -> "p.value >= h.value + payErg")(good)(
    (w, c) => homeClaim(w, c, p => Seq(homeNext(w, p, lessTok = 1L))))
  rule("claim: a home 1051200 blocks old collects nothing", TokenBond, stranger, "h.creationInfo._1 > HEIGHT - 1051200 &&" -> "")(
    (w, c) => homeClaim(w, c, p => Seq(homeNext(w, p)), h0 = w.start + 1100000, homeCreated = w.start + 1100000 - 1051199))(
    (w, c) => homeClaim(w, c, p => Seq(homeNext(w, p)), h0 = w.start + 1100000, homeCreated = w.start + 1100000 - 1051200))
  property("claim: a key home 1051200 blocks old collects nothing, one a block younger does") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = w.start + 1100000
      ok(lender(ctx), potClaimTx(w, potAt(w), Seq(bond(w)), h, home = unit(ctx, h - 1051199)))
      no(lender(ctx), potClaimTx(w, potAt(w), Seq(bond(w)), h, home = unit(ctx, h - 1051200)))
    }
  }

  property("claim: a home whose R4 is missing or no Coll[Byte] cannot claim; only the 36-byte key script counts as a key") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = calmAt(w)
      val p = potAt(w)
      def tx(regs: Seq[ErgoValue[_]]): Tx = potClaimTx(w, p, Seq(bond(w)), h, by = executor(ctx), outs = Seq(homeNext(w, p).setRegs(regs: _*)),
        home = inputAt(homeBox(w).setRegs(regs: _*).setCreationHeight(h - 100), ctx, 8, "fa" * 32), extraIns = Seq(wallet(ctx, executor(ctx), 11, h - 5)))
      ok(executor(ctx), tx(homeBox(w).registers))
      no(executor(ctx), tx(Seq.empty))
      no(executor(ctx), tx(Seq(ErgoValue.of(7L))))
    }
  }

  rule("claim: a second box holding 2 units beside the home is refused", TokenBond, holder, "shown == 1L && left" -> "left")(
    (w, c) => claim(w, c))(
    (w, c) => potClaimTx(w, potAt(w, c), Seq(bond(w)), calmAt(w), burn = units(2L),
      extraIns = Seq(look(w, open, units(2L), r4 = otherNft))))
  rule("claim: the unit is not burned", TokenBond, holder, "left == 1L && homes" -> "homes")(
    (w, c) => claim(w, c))(
    (w, c) => potClaimTx(w, potAt(w, c), Seq(bond(w)), calmAt(w), outs = Seq.empty, burn = units(1L)))

  property("claim: another bond's unit, 2 units, another token, or the unit shown only as a data input collects nothing") {
    withCtx { ctx =>
      for (kind <- kinds) {
        val w = world(ctx, kind)
        val (h, p, d) = (calmAt(w), potAt(w), Seq(bond(w)))
        ok(lender(ctx), potClaimTx(w, p, d, h, home = unit(ctx, h - 50)))
        no(lender(ctx), potClaimTx(w, p, d, h, home = unit(ctx, h - 50, asset = otherBondAsset)))
        no(lender(ctx), potClaimTx(w, p, d, h, home = unit(ctx, h - 50, amount = 2L)))
        no(lender(ctx), potClaimTx(w, p, d, h, home = unit(ctx, h - 50, asset = collateralToken)))
        no(lender(ctx), potClaimTx(w, p, d :+ unit(ctx, h - 50), h, home = wallet(ctx, lender(ctx), 9, h - 50)))
      }
    }
  }

  property("claim: anyone refunding an expired sale order takes no coupon; back in the seller's key box the unit collects") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = calmAt(w)
      val ask = inputAt(UTXO(exchange(ctx).token.saleOrder, 3000000L, units(1L),
        Seq(bytesValue(hashOf(lenderTree(ctx))), longsValue(1L, 1L, 1L, (h - 1).toLong)), Some(h - 100)), ctx, 9)
        .withCtxVar(0.toByte, int(0))
      val fees = wallet(ctx, executor(ctx), 7, h)
      val refund = UTXO(lenderTree(ctx), minBox, units(1L), Seq(bytesValue(ask.id.getBytes)))
      ok(executor(ctx), txAt(ctx, h, Seq(ask, fees), Seq(refund), executor(ctx).getAddress))
      def beside(q: InputUTXO): Tx = txAt(ctx, h, Seq(ask, q, fees), Seq(refund, claimedPot(q, 1L)), executor(ctx).getAddress, Seq(bond(w)))
      poolRefuses(executor(ctx), w, potAt(w))(beside)
      ok(lender(ctx), claim(w, pot(ctx)))
    }
  }

  property("claim: beside a ZC fractional vault's refresh the refresher keeps nothing of an ERG pot and none of the vault's value; a token pot has no room there") {
    withCtx { ctx =>
      def at(w: W): (InputUTXO, Seq[InputUTXO], Int) = {
        val h = w.start + RefreshAge + 1
        val home = inputAt(UTXO(scripts(ctx).fractionalVault, 200000000L, Seq(Token(ErgoId.create("cc" * 32), 1001L), Token(bondAsset, 1L)),
          Seq(bytesValue(bondAsset.getBytes), longsValue(1000L, 1000L, 2000000L)), Some(w.start)), ctx, 9).withCtxVar(9.toByte, int(0))
        (home, Seq(bond(w, paid = 3L)), h)
      }
      def refresh(w: W, q: InputUTXO, value: Long): Tx = {
        val (home, data, h) = at(w)
        txAt(ctx, h, Seq(home, q, wallet(ctx, executor(ctx), 7, h - 100)),
          Seq(home.toUTXO.setValue(value).setCreationHeight(h), claimedPot(q, 3L)), executor(ctx).getAddress, data)
      }
      val ew = world(ctx, ErgBond, life = 700000L)
      val p = potAt(ew, coupons = Parameters.OneErg)
      val whole = 200000000L + Parameters.OneErg
      ok(executor(ctx), refresh(ew, p, whole))
      no(executor(ctx), refresh(ew, p, whole - 1L))
      // The vault's own refresh bounty is not on offer beside a pot.
      no(executor(ctx), refresh(ew, p, whole - Bounty))
      // The vault keeps its token list exactly while it holds the unit, so the SigUSD could only leave it: the pot refuses.
      poolRefuses(executor(ctx), world(ctx, life = 700000L), potAt(world(ctx, life = 700000L)))(q => refresh(world(ctx, life = 700000L), q, 200000000L))
    }
  }

  for (kind <- kinds) {
    property(s"claim ($kind): a buyer who lists the unit again for themselves in the purchase does not take its coupons with it") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = calmAt(w)
        val me = other(ctx)
        val price = Parameters.OneErg
        val listing = longsValue(price, 1L, 1L, (h + 1000).toLong)
        def ask(seller: Contract): UTXO = UTXO(exchange(ctx).erg.saleOrder, 3000000L, units(1L), Seq(bytesValue(hashOf(seller)), listing))
        val listed = inputAt(ask(lenderTree(ctx)).setCreationHeight(h - 100), ctx, 9).withCtxVar(0.toByte, int(0))
        val payout = UTXO(lenderTree(ctx), price, Seq.empty, Seq(bytesValue(listed.id.getBytes), ErgoValue.of(1L)))
        val funds = wallet(ctx, me, 11, h - 5)
        ok(me, txAt(ctx, h, Seq(listed, funds), Seq(payout, ask(contractOf(me))), me.getAddress))
        // The pot beside the purchase, its coupons in the buyer's new listing.
        def buy(q: InputUTXO): Tx = txAt(ctx, h, Seq(listed, q, funds), Seq(payout, claimedPot(q, 1L),
          withPot(w, ask(contractOf(me)), q)), me.getAddress, Seq(bond(w)))
        no(me, buy(potAt(w)))
        // Only the pot's rule that a contract home keeps its R4 stands in the way.
        ok(me, buy(potAt(w, FiStandardSpecBase.potVariant(ctx, "p.R4[Coll[Byte]].get == h.R4[Coll[Byte]].get &&" -> "true &&"))))
      }
    }
  }

  property("claim: a paid coupon is never the borrower's, nor a stranger's, at any height; the unit holder's claim still signs") {
    withCtx { ctx =>
      for (kind <- kinds) {
        val w = world(ctx, kind)
        val p = potAt(w)
        (calmAt(w) +: (0 +: LongAfter).map(w.maturity.toInt + _)).foreach { h =>
          withClue(s"height $h: ") {
            poolRefuses(borrower(ctx), w, p)(q => takeTx(w, q, h))
            poolRefuses(executor(ctx), w, p)(q => takeTx(w, q, h, by = executor(ctx)))
            ok(lender(ctx), potClaimTx(w, p, Seq(bond(w)), h, home = unit(ctx, h - 50)))
          }
        }
      }
    }
  }

  // ═══ CLAIM: WHAT IS LEFT ══════════════════════════════════════════════════

  rule("claim: something new must have been paid since the last claim", TokenBond, holder, "open(d) && paidNow > claimed &&" -> "open(d) &&")(
    (w, c) => claim(w, c))(
    (w, c) => potClaimTx(w, potAt(w, c, claimed = 1L), Seq(bond(w)), calmAt(w)))
  rule("claim: all the coupon tokens leave at once", TokenBond, holder, "n.tokens.size == 1 && n.value == kept" -> "n.value == kept")(
    (w, c) => claim(w, c))(
    (w, c) => { val p = potAt(w, c); val q = claimedPot(p, 1L); potClaimTx(w, p, Seq(bond(w)), calmAt(w), potOut = q.setTokens(q.tokens :+ Token(SigUSD, 1L): _*)) })
  for ((name, d) <- Seq("more" -> 1L, "less" -> -1L))
    rule(s"claim: exactly 1000000 nanoERG stays, not 1 nanoERG $name", ErgBond, holder, "n.value == kept && n.R5" -> "n.R5")(
      (w, c) => claim(w, c))(
      (w, c) => { val p = potAt(w, c); potClaimTx(w, p, Seq(bond(w)), calmAt(w), potOut = claimedPot(p, 1L).addValue(d)) })
  for ((name, v) <- Seq("fewer" -> 0L, "more" -> 2L))
    rule(s"claim: R5 becomes the bond's count of paid coupons, not $name", TokenBond, holder, "n.value == kept && n.R5[Long].get == paidNow" -> "n.value == kept")(
      (w, c) => claim(w, c))(
      (w, c) => { val p = potAt(w, c); potClaimTx(w, p, Seq(bond(w)), calmAt(w), potOut = claimedPot(p, v)) })

  property("claim: the successor keeps the pot's script, R4 and R6, takes no R7 and is stamped at HEIGHT - 15 or later") {
    withCtx { ctx =>
      val w = world(ctx)
      val (p, h) = (potAt(w), calmAt(w))
      val next = claimedPot(p, 1L)
      def tx(u: UTXO): Tx = potClaimTx(w, p, Seq(bond(w)), h, potOut = u, home = unit(ctx, h - 100))
      ok(lender(ctx), tx(next.setCreationHeight(h - 15)))
      Seq("script" -> next.setContract(lenderTree(ctx)), "R4" -> withR(next, 4, bytesValue(otherBondAsset.getBytes)),
        "R6" -> withR(next, 6, bytesValue(junk.getBytes)), "R7" -> next.setRegs(next.registers :+ bytesValue(Array(1.toByte)): _*),
        "stamp" -> next.setCreationHeight(h - 16)).foreach { case (name, bad) => withClue(name)(no(lender(ctx), tx(bad))) }
      // The NFT cannot be burned, nor kept by the holder.
      no(lender(ctx), potClaimTx(w, p, Seq(bond(w)), h, potOut = UTXO(lenderTree(ctx), minBox), burn = Seq(p.tokens.head)))
      no(lender(ctx), potClaimTx(w, p, Seq(bond(w)), h, potOut = UTXO(lenderTree(ctx), minBox, Seq(p.tokens.head))))
    }
  }

  property("claim: an ERG pot worth less than 1000000 nanoERG keeps all its nanoERG") {
    withCtx { ctx =>
      val w = world(ctx, ErgBond)
      val thin = potIn(w, potBox(w, coupons = 0L).setValue(600000L), w.due(0) - 10)
      ok(lender(ctx), potClaimTx(w, thin, Seq(bond(w)), calmAt(w)))
      no(lender(ctx), potClaimTx(w, thin, Seq(bond(w)), calmAt(w), potOut = claimedPot(thin, 1L).subValue(1L)))
    }
  }

  // ═══ CLAIM WINDOWS ════════════════════════════════════════════════════════

  /** Claims against bond `d` sign at `open` and are refused at `shut`. */
  private def windows(w: W, d: InputUTXO, open: Seq[Int], shut: Seq[Int], c: Contract = null): Unit = {
    def tx(h: Int): Tx = potClaimTx(w, potAt(w, c), Seq(d), h, home = unit(w.ctx, h - 50))
    shut.foreach(h => withClue(s"shut at ${h - w.start} from the start: ")(no(lender(w.ctx), tx(h))))
    open.foreach(h => withClue(s"open at ${h - w.start} from the start: ")(ok(lender(w.ctx), tx(h))))
  }
  private def termed(w: W, i: Int, v: Long): W = w.copy(terms = w.terms.updated(i, v))

  property("claim window, coupon: shut in the last grace / 2 blocks before the next unpaid coupon is missed") {
    withCtx { ctx =>
      for (kind <- kinds) {
        val w = world(ctx, kind)
        val miss = w.due(1) + grace
        windows(w, bond(w), Seq(miss - grace / 2 - 1, miss, miss + 1), Seq(miss - grace / 2, miss - 1))
      }
    }
  }
  property("claim window, cure: shut in the last half of the cure window before an open breach's deadline") {
    withCtx { ctx =>
      val w = world(ctx)
      val d = w.due(0) + 100
      windows(w, bond(w, last = 0L, deadline = d.toLong), Seq(d - cureBlocks / 2 - 1, d, d + 1), Seq(d - cureBlocks / 2, d - 1))
      // No breach open: the same heights are open.
      windows(w, bond(w), Seq(d - cureBlocks / 2, d - 1), Seq.empty)
    }
  }
  property("claim window, maturity: shut in the last 720 blocks before maturity") {
    withCtx { ctx =>
      val w = world(ctx)
      val m = w.maturity.toInt
      windows(w, bond(w, paid = 3L), Seq(m - 721, m, m + 1), Seq(m - 720, m - 1))
    }
  }

  private val CouponWindow = "(paid < count && h >= miss - q && h < miss) ||"
  private val CureWindow = "(deadline > 0L && h >= deadline - c && h < deadline) ||"
  private val MaturityWindow = "(h >= maturity - 720L && h < maturity))"
  private def claimAt(h: W => Int, d: W => InputUTXO): Build = (w, c) => potClaimTx(w, potAt(w, c), Seq(d(w)), h(w), home = unit(w.ctx, h(w) - 50))
  private def miss1(w: W): Int = w.due(1) + grace
  private def cureEnd(w: W): Int = w.due(0) + 100
  private def breached(w: W): InputUTXO = bond(w, last = 0L, deadline = cureEnd(w).toLong)
  private def allPaid(w: W): InputUTXO = bond(w, paid = 3L)

  rule("claim window, coupon: the block before the miss is shut, the miss itself open", TokenBond, holder, CouponWindow -> "")(
    claimAt(miss1(_), bond(_)))(claimAt(miss1(_) - 1, bond(_)))
  needed("claim window, coupon: it opens no earlier than grace / 2 blocks before the miss", TokenBond, holder, "h >= miss - q && h < miss" -> "h < miss")(
    claimAt(miss1(_) - grace / 2 - 1, bond(_)))
  needed("claim window, coupon: with every coupon paid there is none", TokenBond, holder, "(paid < count && h >= miss - q" -> "(h >= miss - q")(
    claimAt(w => w.due(3) + grace - 1, allPaid))
  rule("claim window, cure: the block before the deadline is shut, the deadline itself open", TokenBond, holder, CureWindow -> "")(
    claimAt(cureEnd, breached))(claimAt(cureEnd(_) - 1, breached))
  needed("claim window, cure: it opens no earlier than half the cure window before the deadline", TokenBond, holder,
    "h >= deadline - c && h < deadline" -> "h < deadline")(claimAt(cureEnd(_) - cureBlocks / 2 - 1, breached))
  rule("claim window, maturity: the block before maturity is shut, maturity itself open", TokenBond, holder,
    CureWindow + "\n                " + MaturityWindow -> CureWindow.stripSuffix(" ||").concat(")"))(
    claimAt(_.maturity.toInt, allPaid))(claimAt(_.maturity.toInt - 1, allPaid))
  needed("claim window, maturity: it opens no earlier than 720 blocks before maturity", TokenBond, holder,
    "h >= maturity - 720L && h < maturity" -> "h < maturity")(claimAt(_.maturity.toInt - 721, allPaid))
  // Coupon 1 missed, then a window that would otherwise be shut: 100 blocks before maturity.
  needed("claim window: none is shut while the bond is liquidatable, when no payment of the borrower's is left to void", TokenBond, holder,
    "liquidatable || !(" -> "!(")(claimAt(_.maturity.toInt - 100, bond(_)))
  needed("claim window: from maturity on a later cure deadline shuts nothing", TokenBond, holder,
    "val liquidatable = h >= maturity || " -> "val liquidatable = ")(claimAt(_.maturity.toInt + 10,
      w => bond(w, paid = 3L, last = 0L, deadline = w.maturity + 50L)))
  needed("claim window: while a coupon is missed the maturity window is open", TokenBond, holder,
    "h >= maturity || paid < missed || (deadline" -> "h >= maturity || (deadline")(claimAt(_.maturity.toInt - 100, bond(_)))
  needed("claim window: from an open breach's deadline the maturity window is open", TokenBond, holder,
    "paid < missed || (deadline > 0L && h >= deadline)" -> "paid < missed")(claimAt(_.maturity.toInt - 100,
      w => bond(w, paid = 3L, last = 0L, deadline = w.maturity - 100L)))
  rule("claim window: with no breach open nothing is past a deadline", TokenBond, holder, "(deadline > 0L && h >= deadline)" -> "(h >= deadline)")(
    claimAt(miss1(_), bond(_)))(claimAt(miss1(_) - 1, bond(_)))

  property("claim window lengths: coupon at least 2 and at most 720 blocks, cure at most 720") {
    withCtx { ctx =>
      val base = world(ctx, life = 6000L)
      Seq(-5L -> 2, 0L -> 2, 1L -> 2, 5L -> 2, 6L -> 3, 1440L -> 720, 2000L -> 720).foreach { case (g, q) =>
        withClue(s"grace $g: ") {
          val w = termed(base, 11, g)
          val miss = w.due(1) + math.max(g, 0L).toInt
          windows(w, bond(w), Seq(miss - q - 1, miss), Seq(miss - q, miss - 1))
        }
      }
      Seq(1L -> 0, 3L -> 1, 1440L -> 720, 3000L -> 720).foreach { case (n, c) =>
        withClue(s"cure window $n: ") {
          val w = termed(base, 13, n)
          val d = w.start + 3000
          windows(w, bond(w, paid = 3L, last = 0L, deadline = d.toLong), Seq(d - c - 1, d), if (c > 0) Seq(d - c, d - 1) else Seq.empty)
        }
      }
    }
  }

  property("claim window: the pot reckons a coupon's miss height as the bond does, terms out of range included") {
    withCtx { ctx =>
      val base = world(ctx)
      val far = base.copy(maturity = 2100000000L)
      val g = 1000000000
      // (terms, coupons paid, the height the next unpaid coupon is missed): the block before it the bond takes a
      // Pay and the pot no claim; from it on the pot takes a claim and the bond no Pay.
      Seq[(String, W, Int, Int)](
        ("as listed", base, 1, base.due(1) + grace),
        ("coupon 2", base, 2, base.due(2) + grace),
        ("first offset -5 reads 0", termed(base, 9, -5L), 1, base.start + period + grace),
        ("period 0 reads 1", termed(base, 10, 0L), 2, base.due(0) + 2 + grace),
        ("period -7 reads 1", termed(base, 10, -7L), 1, base.due(0) + 1 + grace),
        ("grace -5 reads 0", termed(base, 11, -5L), 1, base.due(1)),
        ("first offset over 1000000000", termed(far, 9, 3000000000L), 1, base.start + g + period + grace),
        ("period over 1000000000", termed(far, 10, 3000000000L), 1, base.due(0) + g + grace),
        ("grace over 1000000000", termed(far, 11, 3000000000L), 1, base.due(1) + g)
      ).foreach { case (name, w, n, miss) =>
        withClue(s"$name: ") {
          val d = bond(w, paid = n.toLong, index = 0)
          ok(borrower(ctx), payTx(w, d, miss - 1))
          no(borrower(ctx), payTx(w, d, miss))
          windows(w, bond(w, paid = n.toLong), Seq(miss), Seq(miss - 1))
        }
      }
    }
  }

  // ═══ WHICH BOX IS THE BOND ════════════════════════════════════════════════

  rule("the bond: the lender's box holding 1 unit is not it", TokenBond, holder, "b.tokens(0)._2 == 2L &&\n        blake2b256(b" -> "blake2b256(b")(
    (w, c) => claim(w, c, Seq(look(w, w.bond, units(2L)))))(
    (w, c) => claim(w, c, Seq(look(w, w.bond, units(1L)))))
  rule("the bond: a box holding 2 of another token is not it", TokenBond, holder, "b.tokens(0)._1 == asset && b.tokens(0)._2 == 2L" -> "b.tokens(0)._2 == 2L")(
    (w, c) => claim(w, c, Seq(look(w, w.bond, units(2L)))))(
    (w, c) => claim(w, c, Seq(look(w, w.bond, units(2L, otherBondAsset)))))
  rule("the bond: a box at the bond vault script is not it, whatever its R4 names", TokenBond, holder,
    "blake2b256(b.propositionBytes) != CONST_VAULT_HASH &&" -> "true &&")(
    (w, c) => claim(w, c, Seq(look(w, w.bond, units(2L)))))(
    (w, c) => claim(w, c, Seq(look(w, scripts(w.ctx).vault, units(2L)))))
  rule("the bond: a bond naming another pot is not it", TokenBond, holder, "b.R4[Coll[Byte]].getOrElse(asset) == nft" -> "true")(
    (w, c) => claim(w, c, Seq(look(w, w.bond, w.tokens))))(
    (w, c) => claim(w, c, Seq(look(w, w.bond, w.tokens, r4 = otherNft))))
  needed("the bond: boxes holding no token are passed over", TokenBond, stranger, "b.tokens.size > 0 && b.tokens(0)._1 == asset" -> "b.tokens(0)._1 == asset")(
    (w, c) => { val p = potAt(w, c); recordWith(w, p, Seq(potNext(w, p))) })
  rule("the bond: a claim shows exactly one", TokenBond, holder, "bonds.size == 1 && shown" -> "shown")(
    (w, c) => claim(w, c))(
    (w, c) => claim(w, c, Seq(bond(w), look(w, open, units(2L)))))
  rule("a pot-script box with a third token has no path", TokenBond, holder, "nft == asset || SELF.tokens.size > 2" -> "nft == asset")(
    (w, c) => claim(w, c))(
    (w, c) => { val u = potBox(w, contract = c); val p = potIn(w, u.setTokens(u.tokens :+ Token(junk, 5L): _*), w.due(0) - 10)
      potClaimTx(w, p, Seq(bond(w)), calmAt(w)) })
  rule("a pot-script box holding the unit where the NFT belongs has no path", TokenBond, stranger, "nft == asset || SELF.tokens.size > 2" -> "SELF.tokens.size > 2")(
    // The twin holds an NFT, and its bond has a coupon paid.
    (w, c) => homeClaim(w, c, p => Seq(homeNext(w, p))))(
    (w, c) => {
      val h = calmAt(w)
      val stuck = potIn(w, UTXO(c, PotFloor, units(1L), potRegs(w, claimed = -1L)), h - 16)
      txAt(w.ctx, h, Seq(stuck, wallet(w.ctx, executor(w.ctx), 11, h - 5)), Seq(stuck.toUTXO.withRegNum(5, ErgoValue.of(0L))),
        executor(w.ctx).getAddress, Seq(inputAt(fiBox(w), w.ctx, 3)))
    })

  property("a hand-made box at the pot script without a pot's registers opens to nobody, a borrower's script hash and a release height among them") {
    withCtx { ctx =>
      val w = world(ctx)
      val asset = bytesValue(bondAsset.getBytes)
      Seq("a borrower's hash and a height" -> Seq(asset, bytesValue(hashOf(borrowerTree(ctx))), ErgoValue.of(0L)), "R4 alone" -> Seq(asset),
        "no register" -> Seq.empty[ErgoValue[_]]).foreach { case (name, regs) =>
        val box = potIn(w, potBox(w).setRegs(regs: _*), w.start)
        (calmAt(w) +: LongAfter.map(w.maturity.toInt + _)).foreach { h =>
          withClue(s"$name, height $h: ") {
            poolRefuses(borrower(ctx), w, box)(q => takeTx(w, q, h))
            poolRefuses(lender(ctx), w, box)(q => potClaimTx(w, q, Seq(bond(w)), h, home = unit(ctx, w.start), potOut = claimedPot(potAt(w), 1L)))
          }
        }
      }
    }
  }

  /** Boxes that resemble the bond, none of which is it. */
  private def lookAlikes(w: W): Seq[(String, InputUTXO)] = Seq(
    "the lender's box holding 1 unit" -> unit(w.ctx, w.due(0), index = 9),
    "1 unit at the bond script, naming the pot" -> look(w, w.bond, units(1L)),
    "2 units of another token, naming the pot" -> look(w, open, units(2L, otherBondAsset)),
    "2 units of another token at the bond script" -> look(w, w.bond, units(2L, otherBondAsset)),
    "the settlement of the bond" -> inputAt(settled(w, bond(w), 5L * minBox, w.tokens, 1.toByte).setCreationHeight(w.start), w.ctx, 4, "ef" * 32),
    "a settlement box naming the pot" -> look(w, scripts(w.ctx).vault, units(2L)),
    "the bond before its first Pay" -> inputAt(fiBox(w), w.ctx, 4, "ef" * 32),
    "a bond naming another pot" -> look(w, w.bond, w.tokens, r4 = otherNft),
    "another bond" -> look(w, w.bond, units(2L, otherBondAsset), r4 = otherNft),
    "a second pot of this asset" -> potIn(w, potBox(w, nft = otherNft), w.start, index = 14),
    "another bond's pot" -> potIn(w, potBox(w, nft = otherNft, asset = otherBondAsset), w.start, index = 14))

  for (kind <- kinds) {
    property(s"the bond ($kind): shown as a data input in its place, no look-alike opens a claim") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        ok(lender(ctx), claim(w, pot(ctx)))
        lookAlikes(w).foreach { case (name, box) =>
          withClue(s"$name: ") {
            def tx(q: InputUTXO): Tx = potClaimTx(w, q, Seq(box), calmAt(w), potOut = claimedPot(q, 1L), home = unit(ctx, w.due(0)))
            poolRefuses(lender(ctx), w, potAt(w))(tx)
            // Beside the bond a look-alike changes nothing.
            ok(lender(ctx), potClaimTx(w, potAt(w), Seq(box, bond(w)), calmAt(w), potOut = claimedPot(potAt(w), 1L)))
          }
        }
        no(lender(ctx), potClaimTx(w, potAt(w), Seq.empty, calmAt(w)))
        no(lender(ctx), potClaimTx(w, potAt(w), Seq(oracle(ctx, w.calm, w.due(0))), calmAt(w), potOut = claimedPot(potAt(w), 1L)))
      }
    }

    property(s"the bond ($kind): spent in its place, no look-alike lets the pot be carried or swept") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val h = calmAt(w)
        val p = potAt(w)
        // Every box is moved to an always-true script where its own script would refuse; only the pot is left to refuse.
        def beside(q: InputUTXO, box: InputUTXO, outs: Seq[UTXO], burnNft: Boolean): Tx = txAt(ctx, h, Seq(q, box, wallet(ctx, me, 11, h - 5)),
          outs, me.getAddress, burn = if (burnNft) Seq(q.tokens.head) else Seq.empty)
        val genuine = look(w, open, units(2L))
        ok(me, beside(p, genuine, Seq(genuine.toUTXO, potNext(w, p)), burnNft = false))
        lookAlikes(w).filterNot(_._1 == "a settlement box naming the pot").foreach { case (name, b0) =>
          val box = opened(w, b0, index = 4)
          withClue(s"$name: ") {
            poolRefuses(me, w, p)(q => beside(q, box, Seq(box.toUTXO, potNext(w, p).setContract(q.contract)), burnNft = false))
            poolRefuses(me, w, p)(q => beside(q, box, Seq(withPot(w, UTXO(scripts(ctx).vault, minBox, box.tokens), q)), burnNft = true))
          }
        }
      }
    }

    property(s"the bond ($kind): a hand-made box holding the 2 units and naming the pot moves no coupon but to the unit's holder") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val me = executor(ctx)
        val h = calmAt(w)
        val p = potAt(w)
        // At any script, or at the bond script with terms of its own (liquidatable from the start).
        val any = alwaysTrue(ctx)
        val fakes = Seq("any script" -> look(w, open, units(2L)), "the bond script" -> inputAt(fiBox(w, tokens = units(2L), liq = any,
          nft = potNft, r9 = Seq(batchingFee, 0L, 1L, 1L, -1L, 0L, 0L)), ctx, 4, "ef" * 32))
        fakes.foreach { case (name, fake) =>
          withClue(s"at $name: ") {
            // As a data input it opens a claim, and the claim pays only the unit's holder.
            ok(lender(ctx), potClaimTx(w, p, Seq(fake), h))
            no(me, potClaimTx(w, p, Seq(fake), h, home = unit(ctx, h - 50), by = me))
            poolRefuses(me, w, p)(q => txAt(ctx, h, Seq(q, wallet(ctx, me, 11, h - 5)), Seq(claimedPot(q, 1L)), me.getAddress, Seq(fake)))
            // Beside the genuine bond there are two: refused.
            no(lender(ctx), potClaimTx(w, p, Seq(bond(w), fake), h))
          }
        }
        // Spent, it carries the pot whole or sweeps it whole into the settlement script.
        val fake = fakes.head._2
        def spend(q: InputUTXO, outs: Seq[UTXO], burnNft: Boolean): Tx = txAt(ctx, h, Seq(fake, q, wallet(ctx, me, 11, h - 5)), outs,
          me.getAddress, burn = if (burnNft) Seq(q.tokens.head) else Seq.empty)
        ok(me, spend(p, Seq(fake.toUTXO, potNext(w, p)), burnNft = false))
        poolRefuses(me, w, p)(q => spend(q, Seq(fake.toUTXO, stripped(w, p).setContract(q.contract)), burnNft = false))
        ok(me, spend(p, Seq(withPot(w, vaultOut(w, units(2L)), p)), burnNft = true))
        poolRefuses(me, w, p)(q => spend(q, Seq(vaultOut(w, units(2L))), burnNft = true))
        poolRefuses(me, w, p)(q => spend(q, Seq(withPot(w, vaultOut(w, units(2L)).setContract(open), q)), burnNft = true))
      }
    }
  }

  property("the settlement box: refreshed beside the pot, it neither carries nor empties it") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = w.start + 600000
      val fees = wallet(ctx, executor(ctx), 7, h - 60)
      Seq("its own R4" -> ErgoId.create("77" * 32), "R4 naming the pot" -> potNft).foreach { case (name, id) =>
        withClue(s"$name: ") {
          val vault = inputAt(UTXO(scripts(ctx).vault, 5L * minBox, units(2L) :+ Token(SigUSD, 800L),
            Seq(bytesValue(id.getBytes), ErgoValue.of(0.toByte)), Some(w.start)), ctx, 31).withCtxVar(9.toByte, int(0))
          val next = vault.toUTXO.setCreationHeight(h)
          val p = potAt(w, created = h - 100)
          poolRefuses(executor(ctx), w, p)(q => txAt(ctx, h, Seq(vault, q, fees), Seq(next, potNext(w, q)), executor(ctx).getAddress))
          poolRefuses(executor(ctx), w, p)(q => txAt(ctx, h, Seq(vault, q, fees), Seq(next), executor(ctx).getAddress, burn = Seq(q.tokens.head)))
        }
      }
    }
  }

  property("a second pot or another bond's pot beside the bond is neither carried nor swept") {
    withCtx { ctx =>
      for (kind <- kinds) {
        val w = world(ctx, kind)
        val h = calmAt(w)
        val own = potAt(w)
        ok(borrower(ctx), recollatTx(w, bond(w, index = 0), h, extraIns = Seq(own), extraOuts = Seq(potNext(w, own))))
        ok(borrower(ctx), sweepTx(w, own, h))
        Seq("a second pot" -> bondAsset, "another bond's pot" -> otherBondAsset).foreach { case (name, asset) =>
          val q = potIn(w, potBox(w, nft = otherNft, asset = asset), w.start, index = 14)
          withClue(s"$name: ") {
            poolRefuses(borrower(ctx), w, q)(x => recollatTx(w, bond(w, index = 0), h, extraIns = Seq(x), extraOuts = Seq(potNext(w, x))))
            // The bond wants its own pot; beside a box that wants none, the pot's own rule refuses.
            no(borrower(ctx), sweepTx(w, q, h))
            poolRefuses(borrower(ctx), w, q)(x => looseSweep(w, x, Seq(withPot(w, vaultOut(w, units(2L)), x))))
            // The unit holder cannot claim it either, though it names the asset.
            no(lender(ctx), potClaimTx(w, q, Seq(bond(w)), h))
          }
        }
      }
    }
  }

  // ═══ AN EMPTY POT ═════════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"an empty pot ($kind) is paid into, carried and swept; there is nothing to claim until the next Pay") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = recordAt(w)
        val empty = potAt(w, claimed = 1L, coupons = 0L)
        empty.tokens.size shouldBe 1
        val payed = ok(borrower(ctx), payTx(w, bond(w, index = 0), h, pots = Seq(empty)))
        uncollected(w, spendOutput(payed, 1)) shouldBe w.coupon
        ok(executor(ctx), recordWith(w, empty, Seq(potNext(w, empty))))
        ok(borrower(ctx), sweepTx(w, empty, h))
        no(lender(ctx), potClaimTx(w, empty, Seq(bond(w)), h))
        ok(lender(ctx), potClaimTx(w, spendOutput(payed, 1), Seq(spendOutput(payed, 0)), claimableAt(spendOutput(payed, 1))))
        // Liquidated with nothing uncollected.
        val m = w.due(1) + grace
        val b = bond(w, index = 0)
        ok(executor(ctx), txAt(ctx, m, Seq(vars(b, Seq(0 -> liqVar(fi(ctx).payout), 1 -> int(0))), empty),
          Seq(withPot(w, proceeds(w, b), empty)), executor(ctx).getAddress, burn = Seq(empty.tokens.head)))
      }
    }
  }

  property("one claim serves one pot: two bonds' pots in one transaction each need their own unit") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = calmAt(w)
      val p1 = potAt(w)
      val p2 = potIn(w, potBox(w, nft = otherNft, asset = otherBondAsset), w.due(0) - 10, index = 2)
      val d2 = look(w, w.bond, units(2L, otherBondAsset), r4 = otherNft)
      def tx(held: Seq[Token]): Tx = txAt(ctx, h, Seq(p1, p2, wallet(ctx, lender(ctx), 8, h - 50, held)),
        Seq(claimedPot(p1, 1L), claimedPot(p2, 1L), UTXO(lenderTree(ctx), minBox, held)), lender(ctx).getAddress, Seq(bond(w), d2))
      ok(lender(ctx), tx(units(1L) ++ units(1L, otherBondAsset)))
      no(lender(ctx), tx(units(1L)))
      no(lender(ctx), tx(units(1L, otherBondAsset)))
    }
  }
}
