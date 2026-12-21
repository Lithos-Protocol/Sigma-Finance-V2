package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import sigma.Colls
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

/**
 * What another contract can decide about an FI bond, from one box given to it as a data input.
 *
 * Each "decidable" row below is proven by a small reader script compiled here and spent with the named box as
 * its data input: it accepts the true claim, and is refused on each wrong one. Where a claim needs more than the
 * data input, the extra is a serialized box in a context variable, proved by hashing it to a value on chain.
 *
 * {{{
 * State                    Box the reader needs                         Decidable
 * origin of the bond       state box (data input) + the order's bytes   yes: bytes hash to the asset id, the order
 *                          (context var)                                  script is the FI order, the order box was
 *                                                                         created fewer than 1051200 blocks before
 *                                                                         HEIGHT (an older one could have been spent
 *                                                                         under storage rent without its script), 2
 *                                                                         units under the FI bond script (live) or
 *                                                                         the ZC bond vault script (settled); the
 *                                                                         reader reports which
 * coupons paid             state box (bond, 2 units)                    yes: R9(3)
 * breach open              state box                                    yes: R9(5) > 0
 * liquidatable             state box, and the current height            yes: the bond's own rule, same block,
 *                                                                         and only while the bond can be spent at all
 *                                                                         (R9(0) within 0 and value - 1000000)
 * repaid or liquidated     settled bond vault (2 units)                 yes: R5
 * last coupon count        settled bond vault + the settled bond        yes: the bond's bytes hash to the vault's R4
 *                          box's bytes (context var)
 * share vault              FI_Standard_FractionalVault box (N+1 of      yes: the box holding N+1 of the share
 *                          the share) + the mint request's bytes        under the vault hash, N from the mint
 *                          (context var)                                  request's R8(0), authenticated as the
 *                                                                         share's origin; never from the vault's R5
 * vault holding / pulled   the same vault box                           yes: R6 absent / 0 repaid / 1 liquidated
 * shares outstanding       the same vault box                           yes: R5(1)
 * share origin             the vault box + the mint request's bytes     yes: bytes hash to the share id, the
 *                          (context var)                                  request script is the FI mint, and the
 *                                                                         request was created fewer than 1051200
 *                                                                         blocks before HEIGHT
 * coupon pools             any pool box                                 NO: a pool made by the bond's Pay and one
 *                                                                         made by hand are equal in script, value,
 *                                                                         tokens and registers, and several can be
 *                                                                         unspent at once
 * }}}
 *
 * The limit is on the coupon pools only: a reader can ask a pool for its script, its asset and what it holds, and a
 * forged pool answers the same. The fields that differ between the two (id, creation height, creating transaction)
 * do not say whether the bond's Pay made it. The bond's R9(3) says how many coupons were paid; nothing on chain says where
 * each of them is now.
 */
class FiVerifiabilitySpec extends AnyPropSpec with FiStandardMarketSpecBase with FiStandardSharesSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  // ─── the readers ──────────────────────────────────────────────────────────

  private def reader(ctx: BlockchainContext, src: String, consts: (String, Any)*): Contract =
    FiStandardSpecBase.synchronized {
      val b = consts.foldLeft(ConstantsBuilder.create()) { case (x, (k, v)) => x.item(k, v) }.build()
      Contract.fromErgoContract(ctx.compileContract(b, src))
    }

  /** A reader box spent at height `h` with `vs` as its context vars and `data` as data inputs. */
  private def readTx(ctx: BlockchainContext, c: Contract, h: Int, vs: Seq[(Int, ErgoValue[_])],
                     data: Seq[InputUTXO]): Tx = {
    val in = vars(inputAt(UTXO(c, minBox, Seq.empty, Seq.empty, Some(h - 50)), ctx, 30), vs)
    txAt(ctx, h, Seq(in, wallet(ctx, executor(ctx), 31, h - 50)), Seq(UTXO(contractOf(executor(ctx)), minBox)),
      executor(ctx).getAddress, data)
  }

  private def hashed(c: Contract): sigma.Coll[Byte] = Colls.fromArray(c.hashedPropBytes)
  private def lng(v: Long): ErgoValue[_] = ErgoValue.of(v)
  private def bool(v: Boolean): ErgoValue[_] = ErgoValue.of(v)

  private val OriginReader =
    """{
      |  // Decides "this asset is a genuine FI bond": the order's bytes in var 0, the state box as data input,
      |  // and in var 1 which kind of state box it is (true: live, at the FI bond script; false: settled, at
      |  // the ZC bond vault script).
      |  val state = CONTEXT.dataInputs(0)
      |  val bytes = getVar[Coll[Byte]](0).get
      |  val origin = Global.deserializeTo[Box](bytes)
      |  val at = blake2b256(state.propositionBytes)
      |  sigmaProp(
      |    blake2b256(bytes) == state.tokens(0)._1 &&
      |    blake2b256(origin.propositionBytes) == CONST_ORDER_HASH &&
      |    HEIGHT.toLong - origin.creationInfo._1.toLong < 1051200L &&
      |    (at == CONST_BOND_HASH || at == CONST_ZC_VAULT_HASH) &&
      |    state.tokens(0)._2 == 2L &&
      |    (at == CONST_BOND_HASH) == getVar[Boolean](1).get)
      |}""".stripMargin

  private val LiveReader =
    """{
      |  // Decides an FI bond's live state from ONE data input: the 2-unit box.
      |  val s = CONTEXT.dataInputs(0)
      |  val isLive = blake2b256(s.propositionBytes) == CONST_BOND_HASH &&
      |    s.tokens(0)._1 == CONST_ASSET && s.tokens(0)._2 == 2L
      |  val t = s.R6[Coll[Long]].get
      |  val l = s.R9[Coll[Long]].get
      |  val h = HEIGHT.toLong
      |  val firstDue = l(1) + t(9)
      |  val missed = if (h < firstDue + t(11)) 0L else min(t(8), (h - firstDue - t(11)) / t(10) + 1L)
      |  val liquidatable = l(0) >= 0L && l(0) <= s.value - 1000000L &&
      |    (h >= l(2) || l(3) < missed || (l(5) > 0L && h >= l(5)))
      |  sigmaProp(isLive && l(3) == getVar[Long](0).get && (l(5) > 0L) == getVar[Boolean](1).get &&
      |    liquidatable == getVar[Boolean](2).get)
      |}""".stripMargin

  private val SettledReader =
    """{
      |  // Decides a settled FI bond's outcome and its last coupon count: the vault as data input, the
      |  // settled bond box's bytes in var 0, proved by hashing to the vault's R4.
      |  val v = CONTEXT.dataInputs(0)
      |  val bytes = getVar[Coll[Byte]](0).get
      |  val bond = Global.deserializeTo[Box](bytes)
      |  sigmaProp(
      |    blake2b256(v.propositionBytes) == CONST_VAULT_HASH &&
      |    v.tokens(0)._1 == CONST_ASSET && v.tokens(0)._2 == 2L &&
      |    v.R5[Byte].get == getVar[Byte](1).get &&
      |    blake2b256(bytes) == v.R4[Coll[Byte]].get &&
      |    blake2b256(bond.propositionBytes) == CONST_BOND_HASH &&
      |    bond.R9[Coll[Long]].get(3) == getVar[Long](2).get)
      |}""".stripMargin

  private val ShareReader =
    """{
      |  // Decides a share's state from its vault box and the mint request's bytes: var 0 the request's bytes,
      |  // 1 the state (-1 holding the bond unit, 0 pulled and repaid, 1 pulled and liquidated), 2 the shares
      |  // outstanding. N is the request's R8(0), authenticated by hashing the request to the share id.
      |  val v = CONTEXT.dataInputs(0)
      |  val bytes = getVar[Coll[Byte]](0).get
      |  val request = Global.deserializeTo[Box](bytes)
      |  val n = request.R8[Coll[Long]].get(0)
      |  val pulled = v.R6[Byte].isDefined
      |  val holdsUnit = v.tokens.size > 1 && v.tokens(1)._1 == CONST_ASSET
      |  val state = if (pulled) v.R6[Byte].get.toInt else -1
      |  sigmaProp(
      |    blake2b256(v.propositionBytes) == CONST_VAULT_HASH &&
      |    blake2b256(bytes) == v.tokens(0)._1 &&
      |    blake2b256(request.propositionBytes) == CONST_MINT_HASH &&
      |    HEIGHT.toLong - request.creationInfo._1.toLong < 1051200L &&
      |    v.tokens(0)._2 == n + 1L &&
      |    v.R4[Coll[Byte]].get == CONST_ASSET &&
      |    holdsUnit == !pulled &&
      |    state == getVar[Int](1).get &&
      |    v.R5[Coll[Long]].get(1) == getVar[Long](2).get)
      |}""".stripMargin

  private val PoolReader =
    """{
      |  // All a contract can ask of a coupon pool: the pool script, the asset in R4, and what it holds.
      |  val p = CONTEXT.dataInputs(0)
      |  val held = p.tokens.fold(0L, { (z: Long, t: (Coll[Byte], Long)) => if (t._1 == CONST_COUPON_TOKEN) z + t._2 else z })
      |  sigmaProp(blake2b256(p.propositionBytes) == CONST_COUPON_VAULT_HASH &&
      |    p.R4[Coll[Byte]].get == CONST_ASSET && held == getVar[Long](0).get)
      |}""".stripMargin

  // ═══ ORIGIN ═══════════════════════════════════════════════════════════════

  property("a reader decides that an asset is a genuine FI bond, live or settled, from the order's bytes and the 2-unit state box") {
    withCtx { ctx =>
      val w = world(ctx)
      val f = fillOf(w)
      val fill = ok(lender(ctx), fiFillTx(f))
      val state = spendOutput(fill, 1)
      val r = reader(ctx, OriginReader, "CONST_ORDER_HASH" -> hashed(fiMarket(w).order), "CONST_BOND_HASH" -> hashed(w.bond),
        "CONST_ZC_VAULT_HASH" -> hashed(scripts(ctx).vault))
      def read(origin: Array[Byte], s: InputUTXO, live: Boolean = true, h: Int = f.height + 5): Tx =
        readTx(ctx, r, h, Seq(0 -> bytesValue(origin), 1 -> bool(live)), Seq(s))
      // The asset is the order's id, the bond came out of the order's fill and holds 2 units.
      state.tokens.head shouldBe Token(f.asset, 2L)
      ok(executor(ctx), read(f.orderIn.bytes, state))
      // The reader reports that the state box is live: the claim that it is settled is refused.
      no(executor(ctx), read(f.orderIn.bytes, state, live = false))
      // The state box's own bytes are not an order at the FI order script.
      no(executor(ctx), read(state.bytes, state))
      // A box at the order script that is not the asset's origin: its bytes do not hash to the asset id.
      val stranger = inputAt(UTXO(fiMarket(w).order, minBox, Seq.empty, Seq.empty, Some(f.height)), ctx, 17)
      no(executor(ctx), read(stranger.bytes, state))
      // The same bond holding one unit is not the state box.
      val one = inputAt(state.toUTXO.setTokens(Token(f.asset, 1L) +: state.tokens.drop(1): _*), ctx, 12)
      no(executor(ctx), read(f.orderIn.bytes, one))
      // A state box at neither the FI bond script nor the ZC bond vault script is refused.
      // Whichever kind the reader is told it is.
      val elsewhere = inputAt(state.toUTXO.setContract(otherTree(ctx)), ctx, 14)
      no(executor(ctx), read(f.orderIn.bytes, elsewhere, live = true))
      no(executor(ctx), read(f.orderIn.bytes, elsewhere, live = false))
      // A hand-made origin box not at the order script, named by a hand-made bond holding 2 units of its id.
      val handOrigin = inputAt(UTXO(otherTree(ctx), minBox), ctx, 11)
      def handState(origin: InputUTXO): InputUTXO =
        inputAt(state.toUTXO.setTokens(Token(origin.id, 2L) +: state.tokens.drop(1): _*), ctx, 13)
      no(executor(ctx), read(handOrigin.bytes, handState(handOrigin)))
      // The same box at the order script is accepted. On chain a token with its id exists only if the box was
      // spent as INPUTS(0); spent within 1051200 blocks of its creation, the order's script ran, and its fill
      // rules make this the bond's state box.
      val atOrder = inputAt(UTXO(fiMarket(w).order, minBox), ctx, 11)
      ok(executor(ctx), read(atOrder.bytes, handState(atOrder)))
      // A ZC order's bond: its asset is the ZC order's id, and its state box is at the ZC bond script. The ZC
      // order is not at the FI order script, so its bytes are refused there.
      val zc = flow(ctx, ErgBond, fixedMaturity = w.maturity, extra = w.terms.drop(7))
      val zcFill = accepts(zc.holder, standardFillTx(zc))
      no(executor(ctx), read(zc.orderIn.bytes, spendOutput(zcFill, 1)))
      // Even in an FI bond box, the ZC order's bytes are refused, by the order script alone.
      no(executor(ctx), read(zc.orderIn.bytes, handState(zc.orderIn)))
      // The order box must be younger than 1051200 blocks when it is read: an older one could have been spent
      // under storage rent without its script running.
      val born = f.orderIn.input.getCreationHeight
      ok(executor(ctx), read(f.orderIn.bytes, state, h = born + 1051199))
      no(executor(ctx), read(f.orderIn.bytes, state, h = born + 1051200))
      // A settled genuine bond: its 2 units sit in the ZC bond vault, and the reader reports that.
      val early = w.due(0) - 10
      val vault = spendOutput(ok(borrower(ctx), fiRepayTx(w, state, early)), 0)
      vault.tokens.head shouldBe Token(f.asset, 2L)
      ok(executor(ctx), read(f.orderIn.bytes, vault, live = false, h = early + 5))
      no(executor(ctx), read(f.orderIn.bytes, vault, live = true, h = early + 5))
      no(executor(ctx), read(f.orderIn.bytes, vault, live = false, h = born + 1051200))
    }
  }

  // ═══ LIVE STATE ═══════════════════════════════════════════════════════════

  property("a reader decides coupons paid, open breach and liquidatable from the state box, in the block the bond's own liquidation opens") {
    withCtx { ctx =>
      val w = world(ctx) // SigUSD bond: 3 coupons, first due at start + 200, grace 30
      val r = reader(ctx, LiveReader, "CONST_BOND_HASH" -> hashed(w.bond), "CONST_ASSET" -> Colls.fromArray(bondAsset.getBytes))
      def read(b: InputUTXO, h: Int, paid: Long, breach: Boolean, liq: Boolean): Tx =
        readTx(ctx, r, h, Seq(0 -> lng(paid), 1 -> bool(breach), 2 -> bool(liq)), Seq(b))
      val b0 = fiIn(w, fiBox(w))
      val early = w.due(0) - 10
      val miss = w.due(0) + grace
      // Before the first miss: 0 paid, no breach, not liquidatable. Each wrong claim is refused.
      ok(executor(ctx), read(b0, early, 0L, false, false))
      no(executor(ctx), read(b0, early, 1L, false, false))
      no(executor(ctx), read(b0, early, 0L, true, false))
      no(executor(ctx), read(b0, early, 0L, false, true))
      // A missed coupon: the reader's liquidatable flips in the block the bond's liquidation signs.
      ok(executor(ctx), read(b0, miss - 1, 0L, false, false))
      no(executor(ctx), read(b0, miss - 1, 0L, false, true))
      no(executor(ctx), fiLiquidateTx(w, b0, miss - 1))
      ok(executor(ctx), read(b0, miss, 0L, false, true))
      no(executor(ctx), read(b0, miss, 0L, false, false))
      ok(executor(ctx), fiLiquidateTx(w, b0, miss))
      // After a Pay the successor is the state box: 1 paid, and not liquidatable at that same height.
      val b1 = spendOutput(ok(borrower(ctx), payTx(w, b0, early)), 0)
      ok(executor(ctx), read(b1, miss, 1L, false, false))
      no(executor(ctx), read(b1, miss, 1L, false, true))
      no(executor(ctx), fiLiquidateTx(w, b1, miss))
      // A lapsed breach deadline. Coupon 0 is paid on this box, so only the breach can open liquidation here.
      val deadline = early + cureBlocks
      val breached = fiIn(w, fiBox(w, paid = 1L, last = 0L, deadline = deadline.toLong))
      ok(executor(ctx), read(breached, deadline - 1, 1L, true, false))
      no(executor(ctx), read(breached, deadline - 1, 1L, false, false))
      no(executor(ctx), read(breached, deadline - 1, 1L, true, true))
      no(executor(ctx), fiLiquidateTx(w, breached, deadline - 1))
      ok(executor(ctx), read(breached, deadline, 1L, true, true))
      no(executor(ctx), read(breached, deadline, 1L, true, false))
      ok(executor(ctx), fiLiquidateTx(w, breached, deadline))
      // Maturity: with every coupon paid, only the maturity height opens liquidation, in the block the bond's
      // own liquidation signs.
      val allPaid = fiIn(w, fiBox(w, paid = 3L))
      val mature = w.maturity.toInt
      ok(executor(ctx), read(allPaid, mature - 1, 3L, false, false))
      no(executor(ctx), read(allPaid, mature - 1, 3L, false, true))
      no(executor(ctx), fiLiquidateTx(w, allPaid, mature - 1))
      no(executor(ctx), read(allPaid, mature, 3L, false, false))
      ok(executor(ctx), read(allPaid, mature, 3L, false, true))
      ok(executor(ctx), fiLiquidateTx(w, allPaid, mature))
      // A box at the bond script holding 1 unit is not the state box.
      val fake = fiIn(w, fiBox(w, tokens = Token(bondAsset, 1L) +: w.collateral))
      ok(executor(ctx), read(b0, early, 0L, false, false))
      no(executor(ctx), read(fake, early, 0L, false, false))
      // 2 units of another asset are not the state box.
      no(executor(ctx), read(fiIn(w, fiBox(w, tokens = Token(handShare, 2L) +: w.collateral)), early, 0L, false, false))
      // A box at another script is not the state box.
      no(executor(ctx), read(fiIn(w, fiBox(w).setContract(otherTree(ctx))), early, 0L, false, false))
      // A bond whose reserve is more than its value less 1000000 refuses every path, liquidation included, so
      // it is not liquidatable even after maturity.
      val locked = fiIn(w, fiBox(w, value = batchingFee + 999999L))
      val lockedAt = mature + 5
      no(executor(ctx), read(locked, lockedAt, 0L, false, true))
      ok(executor(ctx), read(locked, lockedAt, 0L, false, false))
      no(executor(ctx), txAt(ctx, lockedAt,
        Seq(vars(locked, Seq(0 -> liqVar(fi(ctx).payout), 1 -> int(0))), wallet(ctx, executor(ctx), 31, lockedAt - 50)),
        Seq(proceeds(w, locked)), executor(ctx).getAddress))
      ok(executor(ctx), read(b0, lockedAt, 0L, false, true))
      ok(executor(ctx), fiLiquidateTx(w, b0, lockedAt))
    }
  }

  // ═══ SETTLED STATE ════════════════════════════════════════════════════════

  property("a reader decides repaid or liquidated from the settled vault, and the last coupon count from the settled bond box's bytes") {
    withCtx { ctx =>
      val w = world(ctx)
      val r = reader(ctx, SettledReader, "CONST_VAULT_HASH" -> hashed(scripts(ctx).vault),
        "CONST_BOND_HASH" -> hashed(w.bond), "CONST_ASSET" -> Colls.fromArray(bondAsset.getBytes))
      def read(vault: InputUTXO, bond: InputUTXO, h: Int, path: Byte, paid: Long): Tx =
        readTx(ctx, r, h, Seq(0 -> bytesValue(bond.bytes), 1 -> ErgoValue.of(path), 2 -> lng(paid)), Seq(vault))
      val b0 = fiIn(w, fiBox(w))
      val early = w.due(0) - 10
      // One coupon paid, then repaid early.
      val b1 = spendOutput(ok(borrower(ctx), payTx(w, b0, early)), 0)
      val repaidVault = spendOutput(ok(borrower(ctx), fiRepayTx(w, b1, early + 1)), 0)
      ok(executor(ctx), read(repaidVault, b1, early + 5, 0.toByte, 1L))
      no(executor(ctx), read(repaidVault, b1, early + 5, 1.toByte, 1L)) // not liquidated
      no(executor(ctx), read(repaidVault, b1, early + 5, 0.toByte, 0L)) // not 0 coupons
      no(executor(ctx), read(repaidVault, b0, early + 5, 0.toByte, 0L)) // an earlier bond box is not the one that settled
      // A box at another script holding the same tokens and registers is not the vault.
      no(executor(ctx), read(inputAt(repaidVault.toUTXO.setContract(otherTree(ctx)), ctx, 15), b1, early + 5, 0.toByte, 1L))
      // A vault holding 1 unit of the bond asset is not the settled box.
      val oneUnit = inputAt(repaidVault.toUTXO.setTokens(Token(bondAsset, 1L) +: repaidVault.tokens.drop(1): _*), ctx, 15)
      no(executor(ctx), read(oneUnit, b1, early + 5, 0.toByte, 1L))
      // No coupon paid, liquidated at the first miss.
      val miss = w.due(0) + grace
      val liqVault = spendOutput(ok(executor(ctx), fiLiquidateTx(w, b0, miss)), 0)
      ok(executor(ctx), read(liqVault, b0, miss + 5, 1.toByte, 0L))
      no(executor(ctx), read(liqVault, b0, miss + 5, 0.toByte, 0L)) // not repaid
      no(executor(ctx), read(liqVault, b0, miss + 5, 1.toByte, 1L)) // not 1 coupon
    }
  }

  // ═══ SHARE VAULT ══════════════════════════════════════════════════════════

  property("a reader decides a share's state box, holding or pulled, and the shares outstanding, before and after the pull and after a claim") {
    withCtx { ctx =>
      val w = world(ctx)
      val r = reader(ctx, ShareReader, "CONST_VAULT_HASH" -> hashed(fvOf(w)), "CONST_MINT_HASH" -> hashed(mintOf(w)),
        "CONST_ASSET" -> Colls.fromArray(bondAsset.getBytes))
      val m = minted(w, w.start, w.start + 1)
      val req = requestIn(w, w.start)
      req.id shouldBe m.shareId
      def read(v: InputUTXO, h: Int, request: InputUTXO, state: Int, outstanding: Long): Tx =
        readTx(ctx, r, h, Seq(0 -> bytesValue(request.bytes), 1 -> int(state), 2 -> lng(outstanding)), Seq(v))

      // Before the pull: it holds the bond unit, N+1 shares in the box, N outstanding.
      val h0 = w.start + 10
      ok(executor(ctx), read(m.vault, h0, req, -1, N))
      no(executor(ctx), read(m.vault, h0, req, 0, N))        // not pulled
      no(executor(ctx), read(m.vault, h0, req, 1, N))
      no(executor(ctx), read(m.vault, h0, req, -1, N - 1L))  // wrong outstanding
      // Another request at the mint script does not hash to this share's id: not this share's state box.
      no(executor(ctx), read(m.vault, h0, requestIn(w, w.start + 3, index = 43), -1, N))
      // A box at another script holding the same tokens and registers is not the vault.
      val handmade = vaultBox(ctx, m.vault.value, m.vault.tokens, h0, c = otherTree(ctx))
      no(executor(ctx), read(handmade, h0, req, -1, N))
      // A box that holds the share's units but not N+1 of them is not the state box.
      val short = vaultBox(ctx, m.vault.value, Token(m.shareId, N) +: m.vault.tokens.drop(1), h0)
      no(executor(ctx), read(short, h0, req, -1, N))
      // A vault for another bond asset is not this bond's state box.
      no(executor(ctx), read(vaultBox(ctx, m.vault.value, m.vault.tokens, h0, asset = handShare), h0, req, -1, N))
      // A box made by hand at the vault script, holding 1 share, with N = 0 in its own R5 and nothing
      // outstanding. N comes from the mint request, not from the box, so it does not look like the state box
      // of a share whose real vault still holds the bond unit.
      val forged = inputAt(UTXO(fvOf(w), m.vault.value, Seq(Token(m.shareId, 1L)),
        Seq(bytesValue(bondAsset.getBytes), longsValue(0L, 0L, pullFee), ErgoValue.of(0.toByte)), Some(h0)), ctx, 34)
      no(executor(ctx), read(forged, h0, req, 0, 0L))

      // Pulled after a repayment: R6 = 0, the unit gone from the box.
      val b0 = fiIn(w, fiBox(w))
      val settled0 = spendOutput(ok(borrower(ctx), fiRepayTx(w, b0, w.due(0) - 10)), 0)
      val settledAt = w.due(0) - 10
      val pull = ok(executor(ctx), pullTx(w, m.vault, settled0, settledAt + PullWait))
      val pv = spendOutput(pull, 0)
      val h1 = settledAt + PullWait + 1
      ok(executor(ctx), read(pv, h1, req, 0, N))
      no(executor(ctx), read(pv, h1, req, -1, N))            // no longer holding
      no(executor(ctx), read(pv, h1, req, 1, N))             // repaid, not liquidated
      no(executor(ctx), read(pv, h1, req, 0, N - 1L))

      // After a partial claim of 300 shares: still the state box, 700 outstanding.
      val split = ok(lender(ctx), splitTx(w, m.held, Seq(other(ctx) -> 300L, lender(ctx) -> 700L), h1))
      val claim = ok(other(ctx), partialTx(w, pv, spendOutput(split, 0), 300L, other(ctx), h1 + 1))
      val pv1 = spendOutput(claim, 1)
      ok(executor(ctx), read(pv1, h1 + 2, req, 0, 700L))
      no(executor(ctx), read(pv1, h1 + 2, req, 0, N))        // the old count
      no(executor(ctx), read(pv1, h1 + 2, req, 1, 700L))

      // Pulled after a liquidation: R6 = 1, on a vault of its own.
      val m2 = minted(w, w.start, w.start + 1, index = 41)
      val req2 = requestIn(w, w.start, index = 41)
      req2.id shouldBe m2.shareId
      val liqAt = w.due(0) + grace
      val bondBox = fiIn(w, fiBox(w))
      val settled1 = spendOutput(ok(executor(ctx), fiLiquidateTx(w, bondBox, liqAt)), 0)
      val pv2 = spendOutput(ok(executor(ctx), pullTx(w, m2.vault, settled1, liqAt + PullWait)), 0)
      ok(executor(ctx), read(pv2, liqAt + PullWait + 1, req2, 1, N))
      no(executor(ctx), read(pv2, liqAt + PullWait + 1, req2, 0, N))
      no(executor(ctx), read(pv2, liqAt + PullWait + 1, req2, -1, N))
    }
  }

  property("a reader decides where a share came from: the mint request's bytes hash to the share id, sit at the FI mint script and are younger than 1051200 blocks") {
    withCtx { ctx =>
      val w = world(ctx)
      val req = requestIn(w, w.start)
      val vault = spendOutput(ok(executor(ctx), mintTx(w, req, w.start + 1)), 1)
      val r = reader(ctx, ShareReader, "CONST_VAULT_HASH" -> hashed(fvOf(w)), "CONST_MINT_HASH" -> hashed(mintOf(w)),
        "CONST_ASSET" -> Colls.fromArray(bondAsset.getBytes))
      def read(bytes: Array[Byte], v: InputUTXO, h: Int = w.start + 10): Tx =
        readTx(ctx, r, h, Seq(0 -> bytesValue(bytes), 1 -> int(-1), 2 -> lng(N)), Seq(v))
      vault.tokens.head.id shouldBe req.id
      ok(executor(ctx), read(req.bytes, vault))
      // Another request at the mint script does not hash to the share id.
      no(executor(ctx), read(requestIn(w, w.start + 3, index = 43).bytes, vault))
      // A hand-made request at another script, and a vault that names it as the share: refused by the script alone,
      // and accepted when that box is at the mint script.
      def handVault(request: InputUTXO): InputUTXO =
        inputAt(vault.toUTXO.setTokens(Token(request.id, N + 1L) +: vault.tokens.drop(1): _*), ctx, 33)
      val handmade = inputAt(requestBox(w, mint = otherTree(ctx)), ctx, 42)
      no(executor(ctx), read(handmade.bytes, handVault(handmade)))
      val atMint = inputAt(requestBox(w), ctx, 42)
      ok(executor(ctx), read(atMint.bytes, handVault(atMint)))
      // The request must be younger than 1051200 blocks when it is read: an older one could have been spent
      // under storage rent without its script running.
      val born = req.input.getCreationHeight
      ok(executor(ctx), read(req.bytes, vault, h = born + 1051199))
      no(executor(ctx), read(req.bytes, vault, h = born + 1051200))
    }
  }

  // ═══ THE LIMIT: COUPON POOLS ══════════════════════════════════════════════

  property("a reader cannot tell a coupon pool the bond paid from one made by hand, nor know it has seen every pool") {
    withCtx { ctx =>
      val w = world(ctx)
      val r = reader(ctx, PoolReader, "CONST_COUPON_VAULT_HASH" -> hashed(fi(ctx).couponVault),
        "CONST_ASSET" -> Colls.fromArray(bondAsset.getBytes), "CONST_COUPON_TOKEN" -> Colls.fromArray(SigUSD.getBytes))
      def read(pool: InputUTXO, h: Int, held: Long): Tx = readTx(ctx, r, h, Seq(0 -> lng(held)), Seq(pool))
      val b0 = fiIn(w, fiBox(w))
      val early = w.due(0) - 10
      // Coupon 0, paid by the bond's own Pay: the pool is the Pay's output 1.
      val pay0 = ok(borrower(ctx), payTx(w, b0, early))
      val b1 = spendOutput(pay0, 0)
      val real = spendOutput(pay0, 1)
      // A box made by hand at the pool script, naming the same asset, holding the same amount. No bond paid it.
      val forged = vaultIn(w, early, index = 5)
      // Script, value, tokens and registers are equal. The id, creation height and creating transaction differ,
      // and none of them says whether the bond's Pay made the box.
      real.toUTXO.contract.propBytes.toSeq shouldBe forged.toUTXO.contract.propBytes.toSeq
      real.value shouldBe forged.value
      real.tokens shouldBe forged.tokens
      real.registers.map(_.getValue.toString) shouldBe forged.registers.map(_.getValue.toString)
      // The reader accepts both as "a pool of this bond holding one coupon", and refuses a wrong amount of either.
      ok(executor(ctx), read(real, early + 1, w.coupon))
      ok(executor(ctx), read(forged, early + 1, w.coupon))
      no(executor(ctx), read(real, early + 1, w.coupon + 1L))
      no(executor(ctx), read(forged, early + 1, w.coupon + 1L))
      // The unit holder can collect the forged pool too: a gift, but a contract adding up pools counts it.
      ok(lender(ctx), collectTx(w, Seq(forged), Seq(unit(ctx, early + 1)), early + 1))
      // Coupon 1, paid without spending the first pool: two pools of one bond are unspent at once.
      val pay1 = ok(borrower(ctx), payTx(w, b1, w.due(0) + 1))
      val b2 = spendOutput(pay1, 0)
      val second = spendOutput(pay1, 1)
      r9(b2)(3) shouldBe 2L
      // Shown either pool, the reader sees one coupon. The bond says two were paid. Nothing on chain tells the
      // reader whether the other coupon was collected or sits in a box it was not shown.
      ok(executor(ctx), read(real, w.due(0) + 2, w.coupon))
      ok(executor(ctx), read(second, w.due(0) + 2, w.coupon))
      no(executor(ctx), read(real, w.due(0) + 2, 2L * w.coupon))
      // Both are still collectable together by the unit holder: two coupons are really there.
      ok(lender(ctx), collectTx(w, Seq(real, second), Seq(unit(ctx, w.due(0) + 2)), w.due(0) + 2))
    }
  }
}
