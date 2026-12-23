package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

/**
 * FI_Standard_FractionalVault beside the boxes it reads: Absorb, which takes the coupons of the bond's pot into the
 * vault with the live bond as a data input, and Pull, which takes in the settled bond. FiStandardSharesSpec runs the
 * vault's whole life; FiStandardPotHomeSpec holds what the pot asks of a vault it pays.
 *
 * One rule, one test (`rule`): the vault refuses `bad`, accepts `good`, which differs from it in one thing, and the
 * vault compiled without the rule accepts `bad`. A rule whose absence only shuts out honest spends is shown the other
 * way round (`needed`): the vault accepts `good`, and without the rule refuses it. In those tests the vault pins an
 * always-true script as its pot's and, unless said otherwise, as the settlement's, so only the vault's own rules are
 * left to refuse. The remaining tests run the real contracts.
 */
class FiStandardShareVaultSpec extends AnyPropSpec with FiStandardSharesSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._
  import FiStandardSpecBase.PotFloor

  private val kinds = Seq[Kind](TokenBond, ErgBond)
  private val open: Contract = Contract.SIGMA_TRUE
  private val junkId: ErgoId = ErgoId.create("c3" * 32)
  private val otherShare: ErgoId = ErgoId.create("5b" * 32)
  /** A share token the attacker minted, all 2N+1 units theirs. */
  private val attShare: ErgoId = ErgoId.create("a7" * 32)

  // ─── boxes ────────────────────────────────────────────────────────────────

  /** 50 blocks after coupon 0's due height: no claim window is open, and coupon 1 is not missed. */
  private def calm(w: W): Int = w.due(0) + 50

  /** The live bond with coupon 0 paid, a data input. */
  private def bond(w: W, paid: Long = 1L, index: Int = 3): InputUTXO = inputAt(fiBox(w, paid), w.ctx, index)
  /** Its pot, one coupon in it, at `c` (default the real script). */
  private def pot(w: W, c: Contract = null, coupons: Long = -1L, nft: ErgoId = potNft, asset: ErgoId = bondAsset, index: Int = 1): InputUTXO =
    potIn(w, potBox(w, nft = nft, coupons = coupons, asset = asset, contract = c), w.start, index)
  /** The vault holding the unit, and `coupons` raw SigUSD taken in before. */
  private def holding(w: W, c: Contract = null, coupons: Long = 0L, asset: ErgoId = bondAsset, share: ErgoId = handShare,
                      created: Int = -1, index: Int = 30): InputUTXO =
    vaultBox(w.ctx, minBox + pullFee, Seq(Token(share, N + 1L), Token(asset, 1L)) ++ (if (coupons > 0L) Seq(Token(SigUSD, coupons)) else Nil),
      if (created < 0) w.start else created, asset = asset, c = if (c == null) fvOf(w) else c, index = index)
  /** A repaid bond's settlement: the repayment in the bond's asset. */
  private def settlementIn(w: W, c: Contract = null, units: Seq[Token] = Seq(Token(bondAsset, 2L)), more: Seq[Token] = Nil,
                         created: Int = -1): InputUTXO =
    inputAt(UTXO(if (c == null) scripts(w.ctx).vault else c, 4000000000L, units ++ (if (w.erg) Nil else Seq(Token(SigUSD, 800L))) ++ more,
      Seq(bytesValue(potNft.getBytes), ErgoValue.of(0.toByte)), Some(if (created < 0) w.start else created)), w.ctx, 31, "bd" * 32)

  private def swapToken(u: UTXO, i: Int, t: Token): UTXO = u.setTokens(u.tokens.updated(i, t): _*)

  // ─── one rule at a time ───────────────────────────────────────────────────

  private type Build = (W, Contract) => Tx

  /**
   * The world, the vault under test, and the vault compiled without the rule. The second is compiled only when used, so
   * a rule missing from the file fails on the spend it lets through.
   */
  private def variants(ctx: BlockchainContext, kind: Kind, settled: Contract, edits: Seq[(String, String)]): (W, Contract, () => Contract) = {
    val w = world(ctx, kind)
    (w, FiStandardSharesSpecBase.vaultFor(ctx, w.erg, open, settled), () => FiStandardSharesSpecBase.vaultFor(ctx, w.erg, open, settled, edits))
  }

  private def rule(title: String, kind: Kind, settled: Contract, edits: (String, String)*)(good: Build)(bad: Build): Unit =
    property(title) {
      withCtx { ctx =>
        val (w, vault, without) = variants(ctx, kind, settled, edits)
        no(executor(ctx), bad(w, vault))
        ok(executor(ctx), good(w, vault))
        ok(executor(ctx), bad(w, without()))
      }
    }

  private def needed(title: String, kind: Kind, settled: Contract, edits: (String, String)*)(good: Build): Unit =
    property(title) {
      withCtx { ctx =>
        val (w, vault, without) = variants(ctx, kind, settled, edits)
        ok(executor(ctx), good(w, vault))
        no(executor(ctx), good(w, without()))
      }
    }

  /** An absorb by the executor beside a pot at the always-true script. */
  private def absorbing(next: UTXO => UTXO = identity, data: W => Seq[InputUTXO] = w => Seq(bond(w)), pots: W => Seq[InputUTXO] = null,
                        potOuts: InputUTXO => Seq[UTXO] = null, held: Long = 0L, extraIns: W => Seq[InputUTXO] = _ => Nil, h: W => Int = calm): Build =
    (w, c) => {
      val (v, p) = (holding(w, c, coupons = held), pot(w, open))
      absorbTx(w, v, p, data(w), h(w), next = next(absorbed(v, p)), pots = if (pots == null) null else pots(w),
        potOuts = if (potOuts == null) null else potOuts(p), extraIns = extraIns(w), callerTokens = Seq(Token(junkId, 10L), Token(SigUSD, 100L)),
        walletCreated = w.start)
    }

  // ═══ ABSORB: THE BOND ═════════════════════════════════════════════════════

  /** A box with the bond's registers, R4 naming the pot, at any script. */
  private def look(w: W, c: Contract, tokens: Seq[Token], nft: ErgoId = potNft, index: Int = 4): InputUTXO =
    inputAt(fiBox(w, paid = 1L, nft = nft, tokens = tokens).setContract(c), w.ctx, index, "ef" * 32)
  private def two(id: ErgoId): Seq[Token] = Seq(Token(id, 2L))

  needed("absorb, the bond: a data input holding no token is passed over", TokenBond, open,
    "d.tokens.size > 0 && d.tokens(0)._1 == bondAsset" -> "d.tokens(0)._1 == bondAsset")(
    absorbing(data = w => Seq(wallet(w.ctx, lender(w.ctx), 5, w.start), bond(w))))

  rule("absorb, the bond: a box at the bond script holding 2 of another token is not it", TokenBond, open,
    "d.tokens(0)._1 == bondAsset && d.tokens(0)._2 == 2L" -> "d.tokens(0)._2 == 2L")(
    absorbing(data = w => Seq(look(w, w.bond, two(bondAsset)))))(absorbing(data = w => Seq(look(w, w.bond, two(otherBondAsset)))))

  rule("absorb, the bond: a box at the bond script holding 1 unit is not it", TokenBond, open,
    " && d.tokens(0)._2 == 2L &&" -> " &&")(
    absorbing(data = w => Seq(look(w, w.bond, two(bondAsset)))))(absorbing(data = w => Seq(look(w, w.bond, Seq(Token(bondAsset, 1L))))))

  rule("absorb, the bond: a box at another script holding the 2 units and naming the pot is not it", TokenBond, open,
    " &&\n                        blake2b256(d.propositionBytes) == CONST_BOND_HASH" -> "")(
    absorbing(data = w => Seq(look(w, w.bond, two(bondAsset)))))(absorbing(data = w => Seq(look(w, open, two(bondAsset)))))

  rule("absorb, the bond: exactly one data input is it", TokenBond, open, "bonds.size == 1 && pots" -> "pots")(
    absorbing(data = w => Seq(bond(w))))(absorbing(data = w => Seq(bond(w), bond(w, index = 5))))

  // ═══ ABSORB: THE POT ══════════════════════════════════════════════════════

  needed("absorb, the pot: an input at the pot script holding no token is passed over", TokenBond, open,
    "b.tokens.size > 0 && blake2b256(b.propositionBytes) == CONST_COUPON_VAULT_HASH" -> "blake2b256(b.propositionBytes) == CONST_COUPON_VAULT_HASH")(
    absorbing(extraIns = w => Seq(inputAt(UTXO(open, minBox, Seq.empty, Seq.empty, Some(w.start)), w.ctx, 12))))

  rule("absorb, the pot: a box at another script holding its NFT is not it", TokenBond, open,
    "blake2b256(b.propositionBytes) == CONST_COUPON_VAULT_HASH &&" -> "")(
    absorbing(pots = w => Seq(pot(w, open))))(absorbing(pots = w => Seq(pot(w, contractOf(executor(w.ctx))))))

  rule("absorb, the pot: a box at the pot script holding another NFT than the bond's R4 names is not it", TokenBond, open,
    "d.R4[Coll[Byte]].get == b.tokens(0)._1" -> "true")(
    absorbing(pots = w => Seq(pot(w, open)), potOuts = _ => Nil))(absorbing(pots = w => Seq(pot(w, open, nft = otherNft)), potOuts = _ => Nil))

  rule("absorb, the pot: it is in the transaction, so nobody re-creates the vault for nothing", TokenBond, open, "pots.size == 1 && " -> "")(
    absorbing(next = u => u.setTokens(u.tokens.take(2): _*), potOuts = _ => Nil))(
    absorbing(next = u => u.setTokens(u.tokens.take(2): _*), pots = _ => Nil, potOuts = _ => Nil))

  rule("absorb, the pot: one input is it, not two", TokenBond, open, "pots.size == 1" -> "pots.size >= 1")(
    absorbing(pots = w => Seq(pot(w, open), pot(w, open, nft = otherNft, index = 2))))(
    absorbing(pots = w => Seq(pot(w, open), pot(w, open, index = 2))))

  // ═══ ABSORB: THE SUCCESSOR ════════════════════════════════════════════════

  rule("absorb: the successor has no R6, the mark of a pulled vault", TokenBond, open, "next.R6[Byte].isDefined == false &&\n                        next.value" -> "next.value")(
    absorbing())(absorbing(next = u => u.setRegs(u.registers :+ ErgoValue.of(0.toByte): _*)))

  for (kind <- kinds) rule(s"absorb ($kind): the vault's nanoERG cannot fall", kind, open, "next.value >= SELF.value &&" -> "")(
    absorbing(next = u => u.setValue(minBox + pullFee)))(absorbing(next = u => u.setValue(minBox + pullFee - 1L)))

  rule("absorb: the vault's coupon tokens cannot fall", TokenBond, open, "&&\n                        inCoupon(next) >= inCoupon(SELF)" -> "")(
    absorbing(held = 60L, next = swapToken(_, 2, Token(SigUSD, 60L))))(absorbing(held = 60L, next = swapToken(_, 2, Token(SigUSD, 59L))))

  rule("absorb: the share reserve stays whole", TokenBond, open, "next.tokens(0) == SELF.tokens(0) && next" -> "next")(
    absorbing())(absorbing(next = swapToken(_, 0, Token(handShare, N))))

  rule("absorb: the bond unit stays in the vault", TokenBond, open, " && next.tokens(1) == (bondAsset, 1L)" -> "")(
    absorbing())(absorbing(next = u => u.setTokens(u.tokens(0), u.tokens(2))))

  rule("absorb: the third token is the coupon token", TokenBond, open, " && next.tokens(2)._1 == coupon" -> "")(
    absorbing())(absorbing(next = swapToken(_, 2, Token(junkId, 1L))))

  rule("absorb: there is no fourth token", TokenBond, open, "next.tokens.size == 3 && next.tokens(2)" -> "next.tokens(2)")(
    absorbing())(absorbing(next = u => u.setTokens(u.tokens :+ Token(junkId, 1L): _*)))

  rule("absorb: the ERG vault takes on no token at all", ErgBond, open, " && next.tokens(2)._1 == coupon" -> "")(
    absorbing())(absorbing(next = u => u.setTokens(u.tokens :+ Token(SigUSD, 1L): _*)))

  // ═══ PULL ═════════════════════════════════════════════════════════════════

  /** A pull by the executor of the settlement `src`, at the always-true script unless said otherwise. */
  private def pulling(next: UTXO => UTXO = identity, src: W => InputUTXO = w => settlementIn(w, open), burn: Long = 3L, held: Long = 60L,
                      extraIns: W => Seq[InputUTXO] = _ => Nil, h: W => Int = calm): Build =
    (w, c) => {
      val (v, s) = (holding(w, c, coupons = if (w.erg) 0L else held), src(w))
      pullTx(w, v, s, h(w), out = next(pulledBox(v, s)), extraIns = extraIns(w) :+
        wallet(w.ctx, executor(w.ctx), 7, w.start, Seq(Token(junkId, 10L), Token(SigUSD, 100L))), burn = Seq(Token(bondAsset, burn)))
    }

  rule("pull, the settlement: a box at another script holding the 2 units is not it", TokenBond, null,
    "blake2b256(b.propositionBytes) == CONST_VAULT_HASH &&" -> "")(
    pulling(src = w => settlementIn(w)))(pulling(src = w => settlementIn(w, open)))

  rule("pull, the settlement: a box at the bond vault script holding 1 unit is not it", TokenBond, open, "b.tokens(0) == (bondAsset, 2L) &&" -> "true &&")(
    pulling())(pulling(src = w => settlementIn(w, open, units = Seq(Token(bondAsset, 1L))), burn = 2L))

  rule("pull: at most one other input holds the bond asset", TokenBond, open, "sources.size > 1 || " -> "")(
    pulling(extraIns = w => Seq(wallet(w.ctx, executor(w.ctx), 12, w.start))))(
    pulling(extraIns = w => Seq(wallet(w.ctx, executor(w.ctx), 12, w.start, Seq(Token(bondAsset, 1L)))), burn = 4L))

  for (kind <- kinds) rule(s"pull ($kind): the puller keeps the pull fee and not a nanoERG more", kind, open,
    "next.value >= SELF.value - pullFee + b.value &&" -> "true &&")(pulling())(pulling(next = _.subValue(1L)))

  rule("pull: the settlement's path goes to R6", TokenBond, open, "next.R6[Byte].get == b.R5[Byte].get &&" -> "true &&")(
    pulling())(pulling(next = _.withRegNum(6, ErgoValue.of(1.toByte))))

  /** The whole of the successor's token rule. */
  private val Exact = Seq(
    "next.tokens == SELF.tokens.slice(0, 1)",
    "                            .append(Coll((coupon, inCoupon(SELF) + inCoupon(b)))",
    "                                .filter { (t: (Coll[Byte], Long)) => t._2 > 0L })",
    "                            .append(b.tokens.slice(1, b.tokens.size)",
    "                                .filter { (t: (Coll[Byte], Long)) => t._1 != coupon })").mkString("\n") -> "true"
  rule("pull: the coupon entry is the vault's and the settlement's sum, not one less", TokenBond, open, Exact)(
    pulling())(pulling(next = swapToken(_, 1, Token(SigUSD, 859L))))
  rule("pull: the share reserve stays whole", TokenBond, open, Exact)(pulling())(pulling(next = swapToken(_, 0, Token(handShare, N))))
  rule("pull: no token of the settlement is left out", TokenBond, open, Exact)(
    pulling(src = w => settlementIn(w, open, more = Seq(Token(collateralToken, 100L)))))(
    pulling(src = w => settlementIn(w, open, more = Seq(Token(collateralToken, 100L))), next = u => u.setTokens(u.tokens.init: _*)))
  rule("pull: no other token is added", TokenBond, open, Exact)(pulling())(pulling(next = u => u.setTokens(u.tokens :+ Token(junkId, 1L): _*)))

  needed("pull: with no repayment token on either side there is no coupon entry", ErgBond, open,
    "\n                                .filter { (t: (Coll[Byte], Long)) => t._2 > 0L })" -> ")")(pulling())
  needed("pull: the settlement's repayment token is in the coupon entry alone", TokenBond, open,
    "\n                                .filter { (t: (Coll[Byte], Long)) => t._1 != coupon })" -> ")")(pulling())

  property("pull: the units burn; the settlement cannot be refreshed in the pull instead, and the unit kept") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = w.start + RefreshAge + 1
      val burnRule = "numTokenInOutputs(bondAsset) == 0L &&" -> "true &&"
      def tx(c: Contract, refresh: Boolean): Tx = {
        val (v, s) = (holding(w, c), settlementIn(w))
        val funds = wallet(ctx, executor(ctx), 7, w.start, Seq(Token(SigUSD, 1000L)))
        if (refresh) pullTx(w, v, s.withCtxVar(9.toByte, int(1)), h, out = pulledBox(v, s), extraIns = Seq(funds),
          extraOuts = Seq(s.toUTXO.setCreationHeight(h)), burn = Nil)
        else pullTx(w, v, s, h, extraIns = Seq(funds))
      }
      no(executor(ctx), tx(fvOf(w), refresh = true))
      ok(executor(ctx), tx(fvOf(w), refresh = false))
      ok(executor(ctx), tx(FiStandardSharesSpecBase.vaultFor(ctx, erg = false, edits = Seq(burnRule)), refresh = true))
    }
  }

  property("a vault that has pulled takes in nothing more: no second settlement, and no pot") {
    withCtx { ctx =>
      val w = world(ctx)
      def tx(c: Contract, tokens: Seq[Token], burn: Long): Tx = {
        val v = vaultBox(ctx, minBox + pullFee, Token(handShare, N + 1L) +: tokens, w.start, c = c)
        pullTx(w, v, settlementIn(w, open), calm(w), burn = Seq(Token(bondAsset, burn)))
      }
      val real = FiStandardSharesSpecBase.vaultFor(ctx, erg = false, pot = open, settled = open)
      no(executor(ctx), tx(real, Seq(Token(SigUSD, 60L)), 2L))
      ok(executor(ctx), tx(real, Seq(Token(bondAsset, 1L), Token(SigUSD, 60L)), 3L))
      ok(executor(ctx), tx(FiStandardSharesSpecBase.vaultFor(ctx, erg = false, pot = open, settled = open, edits = Seq("!holding || " -> "")),
        Seq(Token(SigUSD, 60L)), 2L))
      // A pot beside it, the sender's own unit in the successor or left out of it.
      val pulled = vaultBox(ctx, minBox + pullFee, Seq(Token(handShare, N + 1L), Token(SigUSD, 60L)), w.start, path = Some(0.toByte), c = real)
      val p = pot(w, open)
      def absorb(v: InputUTXO, tokens: Seq[Token], extra: Seq[InputUTXO]): Tx = absorbTx(w, v, p, Seq(bond(w)), calm(w),
        next = v.toUTXO.setCreationHeight(calm(w)).setTokens(Token(handShare, N + 1L) +: tokens: _*), potOuts = Nil, extraIns = extra)
      val mine = unit(ctx, w.start, holder = executor(ctx), index = 6)
      no(executor(ctx), absorb(pulled, Seq(Token(SigUSD, 60L)), Nil))
      no(executor(ctx), absorb(pulled, Seq(Token(bondAsset, 1L), Token(SigUSD, 60L)), Seq(mine)))
      ok(executor(ctx), absorb(holding(w, real, coupons = 60L), Seq(Token(bondAsset, 1L), Token(SigUSD, 60L)), Nil))
    }
  }

  // ═══ WHAT BOTH KEEP ═══════════════════════════════════════════════════════

  /** Every box is created at the start height, so this height leaves room for a stamp 1000 blocks back. */
  private def late(w: W): Int = w.start + 1010
  for ((name, build) <- Seq[(String, ((UTXO => UTXO), W => Int) => Build)](
    ("absorb", (f, h) => absorbing(next = f, h = h)), ("pull", (f, h) => pulling(next = f, h = h)))) {
    rule(s"$name: the successor is at the vault script", TokenBond, open, "next.propositionBytes == SELF.propositionBytes &&\n                    next.creationInfo" -> "next.creationInfo")(
      build(identity, calm))(build(_.setContract(open), calm))
    property(s"$name: the successor is stamped within 999 blocks of HEIGHT") {
      withCtx { ctx =>
        val (w, real, unstamped) = variants(ctx, TokenBond, open, Seq("next.creationInfo._1 > HEIGHT - 1000 &&\n                    next.R7" -> "next.R7"))
        def at(c: Contract, back: Int): Tx = build(_.setCreationHeight(late(w) - back), late)(w, c)
        no(executor(ctx), at(real, 1000))
        ok(executor(ctx), at(real, 999))
        ok(executor(ctx), at(unstamped(), 1000))
      }
    }
    rule(s"$name: the bond asset in R4 is kept", TokenBond, open, "next.R4[Coll[Byte]].get == bondAsset &&\n                    next.R5[Coll[Long]].get == supply\n" -> "next.R5[Coll[Long]].get == supply\n")(
      build(identity, calm))(build(_.withRegNum(4, bytesValue(otherBondAsset.getBytes)), calm))
    for ((what, regs) <- Seq("the share count" -> longsValue(N - 1L, N, pullFee), "the outstanding shares" -> longsValue(N, N - 1L, pullFee),
      "the pull fee" -> longsValue(N, N, pullFee + 1L)))
      rule(s"$name: R5 keeps $what", TokenBond, open, " &&\n                    next.R5[Coll[Long]].get == supply\n" -> "\n")(
        build(identity, calm))(build(_.withRegNum(5, regs), calm))
  }
  rule("pull: the successor has no R7", TokenBond, open, "next.R7[Coll[Byte]].isDefined == false &&\n                    next.R4" -> "next.R4")(
    pulling())(pulling(next = u => u.setRegs(u.registers :+ bytesValue(Array.fill(1000)(7.toByte)): _*)))

  // ═══ LOOK-ALIKES ══════════════════════════════════════════════════════════

  /** A share vault its maker opens at will: a share of their own, the bond asset named in R4. */
  private def forgedVault(w: W, c: Contract, tokens: Seq[Token]): InputUTXO =
    inputAt(UTXO(c, 5L * minBox, Token(attShare, N + 1L) +: tokens, Seq(bytesValue(bondAsset.getBytes), longsValue(N, N, pullFee)), Some(w.start)), w.ctx, 6, "ef" * 32)
  private def forgedPot(w: W, c: Contract, tokens: Seq[Token]): InputUTXO =
    inputAt(UTXO(c, PotFloor, tokens, potRegs(w), Some(w.start)), w.ctx, 6, "ef" * 32)

  for (kind <- kinds) {
    property(s"absorb ($kind): no look-alike in the live bond's place among the data inputs is taken for it") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val otherMarket = if (w.erg) fi(ctx).tokenBond else fi(ctx).ergBond
        val looks = Seq(
          "the lender's box holding 1 unit" -> unit(ctx, w.start, index = 5),
          "1 unit at the bond script, with the bond's registers" -> look(w, w.bond, Seq(Token(bondAsset, 1L))),
          "2 units of another token at the bond script, naming the pot" -> look(w, w.bond, two(otherBondAsset)),
          "2 units of another token at an always-true script" -> look(w, open, two(otherBondAsset)),
          "the 2 units at an always-true script, with the bond's registers" -> look(w, open, two(bondAsset)),
          "the 2 units at the other market's bond script" -> look(w, otherMarket, two(bondAsset)),
          "the 2 units in the settlement box, naming the pot" -> settlementIn(w),
          "another bond's settlement box" -> settlementIn(w, units = two(otherBondAsset)),
          "the bond script with made-up registers, naming another pot" -> look(w, w.bond, two(bondAsset), nft = otherNft),
          "this bond before its first Pay" -> inputAt(fiBox(w), ctx, 4),
          "another bond" -> look(w, w.bond, two(otherBondAsset), nft = otherNft),
          "the pot itself" -> pot(w, index = 5),
          "a second pot of this asset" -> pot(w, nft = otherNft, index = 5),
          "another bond's pot" -> pot(w, nft = otherNft, asset = otherBondAsset, index = 5),
          "a forged share vault holding a unit" -> forgedVault(w, fvOf(w), Seq(Token(bondAsset, 1L))))
        val alone = FiStandardSharesSpecBase.vaultFor(ctx, w.erg, pot = open)
        def real(data: Seq[InputUTXO]): Tx = absorbTx(w, holding(w), pot(w), data, calm(w), potOuts = Seq(claimedPot(pot(w), 1L)))
        def vaultOnly(data: Seq[InputUTXO]): Tx =
          absorbTx(w, holding(w, alone), pot(w, open), data, calm(w), potOuts = Seq(claimedPot(pot(w, open), 1L)))
        ok(executor(ctx), real(Seq(bond(w))))
        ok(executor(ctx), vaultOnly(Seq(bond(w))))
        no(executor(ctx), real(Nil)).getMessage should include("reduced to false")
        no(executor(ctx), vaultOnly(Nil)).getMessage should include("reduced to false")
        looks.foreach { case (name, l) =>
          withClue(s"$name: ") {
            no(executor(ctx), real(Seq(l)))
            no(executor(ctx), vaultOnly(Seq(l)))
            // In front of the real bond it changes nothing for the vault, but for a second box naming 2 units at the bond script.
            if (!name.startsWith("the bond script") && !name.startsWith("this bond")) ok(executor(ctx), vaultOnly(Seq(l, bond(w))))
          }
        }
      }
    }

    property(s"absorb ($kind): no look-alike in the pot's place among the inputs is taken for it") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = calm(w)
        val me = contractOf(executor(ctx))
        // The vault pins an always-true script as the pot's, so nothing but the vault refuses.
        val v = holding(w, FiStandardSharesSpecBase.vaultFor(ctx, w.erg, pot = open))
        def tx(l: InputUTXO): Tx = absorbTx(w, v, l, Seq(bond(w)), h, potOuts = Nil)
        ok(executor(ctx), tx(pot(w, open)))
        Seq("the pot's NFT and coupons in a key box" -> pot(w, me),
          "a second pot of this asset" -> pot(w, open, nft = otherNft),
          "another bond's pot" -> pot(w, open, nft = otherNft, asset = otherBondAsset),
          "a unit of the bond asset at the pot script" -> forgedPot(w, open, Seq(Token(bondAsset, 1L))),
          "2 units of another token at the pot script" -> forgedPot(w, open, two(otherBondAsset)),
          "a box with a pot's registers and no token" -> forgedPot(w, open, Nil),
          "the holder's own unit" -> unit(ctx, w.start, holder = executor(ctx), index = 6),
          "another bond's settlement, at the pot script" -> settlementIn(w, open, units = two(otherBondAsset)),
          "a forged share vault, at the pot script" -> forgedVault(w, open, Nil)
        ).foreach { case (name, l) => withClue(s"$name: ")(no(executor(ctx), tx(l))) }
        // The real contracts: pots made by hand at the pot script.
        def real(l: InputUTXO): Tx = absorbTx(w, holding(w), l, Seq(bond(w)), h)
        ok(executor(ctx), real(pot(w)))
        no(executor(ctx), real(pot(w, nft = otherNft)))
        no(executor(ctx), real(pot(w, nft = otherNft, asset = otherBondAsset)))
      }
    }

    property(s"pull ($kind): no look-alike in the settlement's place among the inputs is taken for it") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = calm(w)
        // Every unit of the bond asset burns, and the successor takes the rest of what `s` holds behind its first token.
        def tx(c: Contract, s: InputUTXO): Tx = {
          val next = pulledBox(holding(w, c), s)
          pullTx(w, holding(w, c), s, h, out = next.setTokens(next.tokens.filterNot(_.id == bondAsset): _*),
            extraIns = Seq(wallet(ctx, executor(ctx), 7, w.start)), burn = Seq(Token(bondAsset, 1L + sumOf(s.tokens, bondAsset))))
        }
        ok(executor(ctx), tx(fvOf(w), settlementIn(w)))
        // At other scripts, beside the real vault.
        Seq("the 2 units in a key box with a settlement's registers" -> settlementIn(w, contractOf(executor(ctx))),
          "the 2 units at an always-true script" -> settlementIn(w, open),
          "the holder's own unit" -> unit(ctx, w.start, holder = executor(ctx), index = 6)
        ).foreach { case (name, l) =>
          val s = inputAt(l.toUTXO.setRegs(bytesValue(potNft.getBytes), ErgoValue.of(0.toByte)).setCreationHeight(w.start), ctx, 6, "ef" * 32)
          withClue(s"$name: ")(no(executor(ctx), tx(fvOf(w), s)))
        }
        // At the script the vault pins, here an always-true one, holding something else than the 2 units at tokens(0).
        val pinned = FiStandardSharesSpecBase.vaultFor(ctx, w.erg, settled = open)
        ok(executor(ctx), tx(pinned, settlementIn(w, open)))
        Seq("1 unit" -> Seq(Token(bondAsset, 1L)),
          "another bond's 2 units, this unit behind them" -> (two(otherBondAsset) :+ Token(bondAsset, 1L)),
          "another bond's 2 units" -> two(otherBondAsset),
          "a pot's NFT, the 2 units behind it" -> (Token(otherNft, 1L) +: two(bondAsset)),
          "a forged share vault's reserve and a unit" -> Seq(Token(attShare, N + 1L), Token(bondAsset, 1L))
        ).foreach { case (name, ts) => withClue(s"$name: ")(no(executor(ctx), tx(pinned, settlementIn(w, open, units = ts)))) }
        // The live bond is no settlement either: neither script signs.
        no(executor(ctx), tx(fvOf(w), inputAt(fiBox(w).setCreationHeight(w.start), ctx, 0)))
      }
    }

    property(s"mirror ($kind): a second box at the vault script with a reserve of the sender's own takes nothing, neither at an absorb nor at a pull") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = calm(w)
        def mirror(value: Long, tokens: Seq[Token]): UTXO =
          UTXO(fvOf(w), value, Token(attShare, N + 1L) +: tokens, Seq(bytesValue(bondAsset.getBytes), longsValue(N, N, pullFee)))
        val (v, p, s) = (holding(w), pot(w), settlementIn(w))
        val mine = Token(attShare, N + 1L)
        def absorb(next: UTXO, m: UTXO, index: Int = 0): Tx =
          absorbTx(w, v, p, Seq(bond(w)), h, next = next, extraOuts = Seq(m), callerTokens = Seq(mine), index = index)
        val whole = absorbed(v, p)
        val kept = v.toUTXO.setCreationHeight(h)
        ok(executor(ctx), absorb(whole, mirror(minBox, Nil)))
        // The coupons in the mirror, the vault itself re-created without them, or in the mirror with the unit.
        no(executor(ctx), absorb(kept, mirror(minBox + w.coupon, if (w.erg) Nil else Seq(Token(SigUSD, w.coupon)))))
        no(executor(ctx), absorb(whole.setTokens(whole.tokens.filterNot(_.id == bondAsset): _*), mirror(minBox, Seq(Token(bondAsset, 1L)))))
        no(executor(ctx), absorb(kept.setTokens(kept.tokens.take(1): _*), mirror(whole.value, whole.tokens.drop(1)), index = 2))
        def pull(short: Long, m: UTXO): Tx = pullTx(w, v, s, h, out = pulledBox(v, s, keep = pullFee + short),
          extraIns = Seq(wallet(ctx, executor(ctx), 7, w.start, Seq(mine))), extraOuts = Seq(m))
        ok(executor(ctx), pull(0L, mirror(minBox, Nil)))
        no(executor(ctx), pull(1L, mirror(minBox, Nil)))
        no(executor(ctx), pull(1000000000L, mirror(1000000000L, Nil)))
      }
    }
  }

  // ═══ ABSORB, ON THE REAL CONTRACTS ════════════════════════════════════════

  property("absorb: nanoERG a carrier added to a token bond's pot goes to the vault with the coupons, and 1 nanoERG short is refused") {
    withCtx { ctx =>
      val w = world(ctx, TokenBond)
      val h = calm(w)
      val v = holding(w, coupons = 600L)
      val p = potIn(w, potBox(w, coupons = 1000L, extraErg = 7000000L), w.start)
      val e = absorbed(v, p)
      e.value shouldBe v.value + 7000000L
      e.tokens shouldBe v.tokens.take(2) :+ Token(SigUSD, 1600L)
      ok(executor(ctx), absorbTx(w, v, p, Seq(bond(w)), h, next = e))
      no(executor(ctx), absorbTx(w, v, p, Seq(bond(w)), h, next = e.subValue(1L)))
      no(executor(ctx), absorbTx(w, v, p, Seq(bond(w)), h, next = swapToken(e, 2, Token(SigUSD, 1599L))))
    }
  }

  for (kind <- kinds) {
    property(s"absorb ($kind): whoever sends it keeps none of the coupons; all of them are the vault's, and one unit short is refused") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = calm(w)
        val v = holding(w, coupons = if (w.erg) 0L else 600L)
        // The coupons uncollected.
        Seq(1L, 199L, 200L, 399L, 100000L).foreach { n =>
          withClue(s"$n uncollected: ") {
            val p = pot(w, coupons = n)
            val e = absorbed(v, p)
            if (w.erg) e.value shouldBe v.value + n
            else { e.value shouldBe v.value; e.tokens shouldBe v.tokens.take(2) :+ Token(SigUSD, 600L + n) }
            val s = ok(executor(ctx), absorbTx(w, v, p, Seq(bond(w)), h))
            spendOutput(s, 1).value shouldBe PotFloor
            spendOutput(s, 1).tokens shouldBe Seq(Token(potNft, 1L))
            no(executor(ctx), absorbTx(w, v, p, Seq(bond(w)), h, next = if (w.erg) e.subValue(1L) else swapToken(e, 2, Token(SigUSD, 600L + n - 1L))))
            // More than all of it may go in.
            ok(executor(ctx), absorbTx(w, v, p, Seq(bond(w)), h, callerTokens = Seq(Token(SigUSD, 5L)),
              next = if (w.erg) e.addValue(5L) else swapToken(e, 2, Token(SigUSD, 600L + n + 5L))))
          }
        }
      }
    }

    property(s"absorb ($kind): once per coupon paid; again only after the next Pay") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val m = minted(w, w.start, w.start + 1)
        val pay0 = ok(borrower(ctx), payTx(w, fiIn(w, fiBox(w)), w.due(0) - 10))
        val (b0, p0) = (spendOutput(pay0, 0), spendOutput(pay0, 1))
        val a0 = ok(executor(ctx), absorbTx(w, m.vault, p0, Seq(b0), claimableAt(p0)))
        val (v1, p1) = (spendOutput(a0, 0), spendOutput(a0, 1))
        // The new pot's own 16 blocks have passed too: only the coupon count refuses.
        val h = claimableAt(p1)
        no(executor(ctx), absorbTx(w, v1, p1, Seq(b0), h))
        val pay1 = ok(borrower(ctx), payTx(w, b0, h, pots = Seq(p1)))
        val p2 = spendOutput(pay1, 1)
        ok(executor(ctx), absorbTx(w, v1, p2, Seq(spendOutput(pay1, 0)), claimableAt(p2)))
      }
    }

    property(s"absorb ($kind): shut where the pot shuts a claim, and open again at the miss") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val miss = w.due(1) + grace
        Seq(miss - 16 -> true, miss - 15 -> false, miss - 1 -> false, miss -> true).foreach { case (h, opens) =>
          withClue(s"${h - miss} blocks from the miss: ") {
            val tx = absorbTx(w, holding(w), pot(w), Seq(bond(w)), h)
            if (opens) ok(executor(ctx), tx) else no(executor(ctx), tx)
          }
        }
      }
    }

    property(s"absorb ($kind): a vault 1051200 or more blocks old takes in no coupon until it is refreshed; its pull still passes") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = 1200000
        def aged(age: Int): InputUTXO = holding(w, created = h - age)
        val p = potIn(w, potBox(w), h - 100)
        no(executor(ctx), absorbTx(w, aged(1051200), p, Seq(bond(w)), h))
        ok(executor(ctx), absorbTx(w, aged(1051199), p, Seq(bond(w)), h))
        val old = aged(1051200)
        val refreshed = spendOutput(ok(executor(ctx), txAt(ctx, h, Seq(old.withCtxVar(9.toByte, int(0)), wallet(ctx, executor(ctx), 7, h - 2000)),
          Seq(old.toUTXO.setCreationHeight(h)), executor(ctx).getAddress)), 0)
        ok(executor(ctx), absorbTx(w, refreshed, p, Seq(bond(w)), h + 1))
        ok(executor(ctx), pullTx(w, old, settlementIn(w, created = h - 800), h))
      }
    }
  }

  property("absorb: shares burned beside it select the claims, which refuse while the unit is held") {
    withCtx { ctx =>
      val w = world(ctx)
      val v = holding(w)
      def tx(burn: Seq[Token]): Tx = absorbTx(w, v, pot(w), Seq(bond(w)), calm(w), by = lender(ctx),
        extraIns = Seq(wallet(ctx, lender(ctx), 12, w.start, Seq(Token(handShare, N)))), burn = burn)
      ok(lender(ctx), tx(Nil))
      no(lender(ctx), tx(Seq(Token(handShare, 1L))))
    }
  }

  property("absorb: the successor index names an output") {
    withCtx { ctx =>
      val w = world(ctx)
      ok(executor(ctx), absorbTx(w, holding(w), pot(w), Seq(bond(w)), calm(w)))
      Seq(-1, 1, 9).foreach(i => no(executor(ctx), absorbTx(w, holding(w), pot(w), Seq(bond(w)), calm(w), index = i)))
    }
  }

  property("absorb: beside another vault's final claim, neither pays for the other") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = calm(w)
      val (vx, p) = (holding(w), pot(w))
      val vy = holding(w, asset = otherBondAsset, share = otherShare, index = 32).withCtxVar(1.toByte, int(2))
      val shares = wallet(ctx, lender(ctx), 11, w.start, Seq(Token(otherShare, N)))
      def tx(paid: Long): Tx = absorbTx(w, vx, p, Seq(bond(w)), h, by = lender(ctx), extraIns = Seq(vy, shares),
        extraOuts = Seq(tagged(lenderTree(ctx), paid, vy.id, Seq(Token(otherBondAsset, 1L)))), burn = Seq(Token(otherShare, 2L * N + 1L)))
      ok(lender(ctx), tx(vy.value))
      no(lender(ctx), tx(vy.value - 1L))
    }
  }

  property("a unit of the other market's bond: its vault absorbs nothing, and gets every coupon with the settlement") {
    withCtx { ctx =>
      // A SigUSD bond's unit in the ERG vault, and an ERG bond's in the SigUSD vault.
      for (kind <- kinds) withClue(s"$kind: ") {
        val w = world(ctx, kind)
        val wrong = holding(w, if (w.erg) shares(ctx).vault else shares(ctx).ergVault)
        val h = calm(w)
        val payout = if (w.erg) wrong.toUTXO.addValue(w.coupon) else wrong.toUTXO.setTokens(wrong.tokens :+ Token(SigUSD, w.coupon): _*)
        no(executor(ctx), absorbTx(w, wrong, pot(w), Seq(bond(w)), h, next = payout.setCreationHeight(h)))
        ok(executor(ctx), absorbTx(w, holding(w), pot(w), Seq(bond(w)), h))
        val src = spendOutput(ok(borrower(ctx), fiRepayTx(w, bond(w, index = 0), h, pots = Seq(pot(w)))), 0)
        val pv = spendOutput(ok(executor(ctx), pullTx(w, wrong, src, h)), 0)
        pv.value shouldBe wrong.value + src.value - pullFee
        // The repayment with its accrued interest, in the bond's asset.
        val owed = owedAt(bond(w), h)
        owed should be > w.repayment
        if (w.erg) src.value shouldBe owed + batchingFee + PotFloor + w.coupon
        else pv.tokens shouldBe Seq(Token(handShare, N + 1L), Token(SigUSD, owed + w.coupon))
        val short = pulledBox(wrong, src)
        no(executor(ctx), pullTx(w, wrong, src, h, out = if (w.erg) short.subValue(1L) else swapToken(short, 1, Token(SigUSD, owed))))
      }
    }
  }

  // ═══ THE PULL NEEDS NO WAIT ═══════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"pull ($kind): accepted in the block the settlement is created; a borrower who pays, repays and pulls at one height strands no coupon") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = w.due(1) - 10
        val m = minted(w, w.start, w.start + 1)
        val pay0 = ok(borrower(ctx), payTx(w, fiIn(w, fiBox(w)), w.due(0) - 10))
        val pay1 = ok(borrower(ctx), payTx(w, spendOutput(pay0, 0), h, pots = Seq(spendOutput(pay0, 1))))
        val (b, p) = (spendOutput(pay1, 0), spendOutput(pay1, 1))
        // The pot cannot be left out of the settlement.
        no(borrower(ctx), fiRepayTx(w, b, h, pots = Nil))
        val src = spendOutput(ok(borrower(ctx), fiRepayTx(w, b, h, pots = Seq(p))), 0)
        src.input.getCreationHeight shouldBe h
        val pv = spendOutput(ok(borrower(ctx), pullTx(w, m.vault, src, h, by = borrower(ctx))), 0)
        if (w.erg) pv.value shouldBe m.vault.value - pullFee + batchingFee + PotFloor + w.repayment + 2L * w.coupon
        else pv.tokens shouldBe Seq(Token(m.shareId, N + 1L), Token(SigUSD, w.repayment + 2L * w.coupon))
        // A wait would not change what is pulled.
        spendOutput(ok(executor(ctx), pullTx(w, m.vault, src, h + 720)), 0).tokens shouldBe pv.tokens
      }
    }

    property(s"pull ($kind): a pot left out of a settlement 1000000 blocks after the start is out of reach from the settlement on, before the pull as after it") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val l = w.start + 1000000
        val (b, p) = (bond(w, index = 0), pot(w))
        no(executor(ctx), fiLiquidateTx(w, b, l - 1, pots = Nil))
        // Until the settlement an absorb takes it in.
        ok(executor(ctx), absorbTx(w, holding(w), p, Seq(bond(w)), l))
        val src = spendOutput(ok(executor(ctx), fiLiquidateTx(w, b, l, pots = Nil)), 0)
        Seq(l, l + 719, l + 720).foreach { h =>
          withClue(s"${h - l} blocks after the settlement: ") {
            // Beside the settlement as a data input, or spent in the pull.
            no(executor(ctx), absorbTx(w, holding(w), p, Seq(src), h, potOuts = Seq(claimedPot(p, 1L))))
            no(executor(ctx), pullTx(w, holding(w), src, h, extraIns = Seq(p, wallet(ctx, executor(ctx), 7, h)), extraOuts = Seq(claimedPot(p, 1L))))
            Seq(borrower(ctx), lender(ctx), other(ctx)).foreach(who => poolRefuses(who, w, p)(q => takeTx(w, q, h, by = who)))
            ok(executor(ctx), pullTx(w, holding(w), src, h))
          }
        }
      }
    }

    property(s"pull ($kind): sent ahead of a holder of every share, it leaves them the settlement less the pull fee") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = calm(w)
        val m = minted(w, w.start, w.start + 1)
        val src = spendOutput(ok(borrower(ctx), fiRepayTx(w, bond(w, index = 0), h, pots = Seq(pot(w)))), 0)
        // First: the unit back, then the whole settlement with it.
        val back = spendOutput(ok(lender(ctx), finalTx(w, m.vault, m.held, lender(ctx), h)), 0)
        back.tokens shouldBe Seq(Token(bondAsset, 1L))
        back.value shouldBe m.vault.value
        // Second: what the pull brought.
        val pv = spendOutput(ok(executor(ctx), pullTx(w, m.vault, src, h)), 0)
        val got = spendOutput(ok(lender(ctx), finalTx(w, pv, m.held, lender(ctx), h)), 0)
        got.value shouldBe back.value + src.value - pullFee
        got.tokens shouldBe src.tokens.drop(1)
      }
    }
  }

  property("pull: a settlement refreshed after two years is pulled at once, whatever height the refresh stamped") {
    withCtx { ctx =>
      val w = world(ctx)
      val h = w.start + RefreshAge + 1
      val old = settlementIn(w)
      def renewed(stamp: Int): InputUTXO = spendOutput(ok(executor(ctx), txAt(ctx, h, Seq(old.withCtxVar(9.toByte, int(0))),
        Seq(old.toUTXO.subValue(Bounty).setCreationHeight(stamp)), executor(ctx).getAddress)), 0)
      Seq(h - 999, h).foreach(s => ok(executor(ctx), pullTx(w, holding(w), renewed(s), h)))
    }
  }

  // ═══ ABSENT BOXES ═════════════════════════════════════════════════════════

  for (kind <- kinds) {
    property(s"no pot ($kind): a bond that paid nothing is settled, pulled and claimed with no pot and no data input; there is nothing to absorb") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = w.due(0) - 20
        val m = minted(w, w.start, w.start + 1)
        val unpaid = fiIn(w, fiBox(w))
        val r = no(executor(ctx), absorbTx(w, m.vault, pot(w), Seq(unpaid), h, pots = Nil, potOuts = Nil, next = m.vault.toUTXO.setCreationHeight(h)))
        r.getMessage should include("reduced to false")
        no(executor(ctx), absorbTx(w, m.vault, pot(w), Seq(unpaid), h))
        ok(lender(ctx), finalTx(w, m.vault, m.held, lender(ctx), h))
        Seq(spendOutput(ok(borrower(ctx), fiRepayTx(w, unpaid, h)), 0) -> h,
          spendOutput(ok(executor(ctx), fiLiquidateTx(w, unpaid, w.due(0) + grace)), 0) -> (w.due(0) + grace)).foreach { case (src, at) =>
          val pv = spendOutput(ok(executor(ctx), pullTx(w, m.vault, src, at)), 0)
          val part = ok(lender(ctx), partialTx(w, pv, m.held, 250L, lender(ctx), at))
          spendOutput(part, 0).value shouldBe pv.value / 4L
          ok(lender(ctx), finalTx(w, pv, m.held, lender(ctx), at))
        }
      }
    }

    property(s"empty pot ($kind): absorbed when a coupon count allows it, and swept, it adds no token entry") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = calm(w)
        val empty = pot(w, coupons = 0L)
        empty.tokens.size shouldBe 1
        // Built by hand, a coupon paid and not counted as claimed.
        val v1 = spendOutput(ok(executor(ctx), absorbTx(w, holding(w), empty, Seq(bond(w)), h)), 0)
        v1.tokens shouldBe holding(w).tokens
        v1.value shouldBe holding(w).value
        val held = holding(w, coupons = if (w.erg) 0L else 60L)
        spendOutput(ok(executor(ctx), absorbTx(w, held, empty, Seq(bond(w)), h)), 0).tokens shouldBe held.tokens
        // Emptied by an absorb, then swept.
        val a = ok(executor(ctx), absorbTx(w, holding(w), pot(w), Seq(bond(w)), h))
        val src = spendOutput(ok(borrower(ctx), fiRepayTx(w, bond(w, index = 0), h, pots = Seq(spendOutput(a, 1)))), 0)
        src.value shouldBe repaid(w, bond(w), h).value + PotFloor
        val pv = spendOutput(ok(executor(ctx), pullTx(w, spendOutput(a, 0), src, h)), 0)
        pv.tokens shouldBe Token(handShare, N + 1L) +: (if (w.erg) Nil else Seq(Token(SigUSD, owedAt(bond(w), h) + w.coupon)))
      }
    }

    property(s"data inputs ($kind): a pull, the claims and a refresh sign beside any data input, or none") {
      withCtx { ctx =>
        val w = world(ctx, kind)
        val h = w.start + RefreshAge + 1
        val pulledV = vaultBox(ctx, 200000000L, Seq(Token(handShare, N + 1L), Token(SigUSD, 860L)), w.start, path = Some(0.toByte), c = fvOf(w))
        val shares = wallet(ctx, lender(ctx), 12, w.start, Seq(Token(handShare, N)))
        Seq(Nil, Seq(wallet(ctx, other(ctx), 5, w.start)), Seq(bond(w))).foreach { data =>
          ok(executor(ctx), pullTx(w, holding(w), settlementIn(w), h, data = data))
          def refresh(v: InputUTXO): Tx = txAt(ctx, h, Seq(v.withCtxVar(9.toByte, int(0)), wallet(ctx, executor(ctx), 7, w.start)),
            Seq(v.toUTXO.setCreationHeight(h)), executor(ctx).getAddress, data)
          ok(executor(ctx), refresh(holding(w)))
          ok(executor(ctx), refresh(pulledV))
          ok(lender(ctx), txAt(ctx, h, Seq(pulledV.withCtxVar(1.toByte, int(0)), shares), Seq(tagged(lenderTree(ctx), pulledV.value, pulledV.id,
            pulledV.tokens.drop(1))), lender(ctx).getAddress, data, Seq(Token(handShare, 2L * N + 1L))))
        }
      }
    }
  }
}
