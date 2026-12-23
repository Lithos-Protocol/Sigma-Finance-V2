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
 * coupons uncollected      state box (bond, 2 units) + its coupon pot   yes: the pot holds the NFT, of supply 1, that
 *                          (both data inputs) + the order's bytes        the bond's R4 names, under the pot script;
 *                          (context var)                                 what it holds in the repayment asset, less an
 *                                                                         ERG pot's 1000000 nanoERG, is uncollected. The
 *                                                                         order box must be under 1000000 blocks old.
 *                                                                         With no coupon paid there is no pot: 0
 * }}}
 *
 * The pot's reader finds both boxes by what they hold, never by position, and needs exactly one of each. It reports the
 * balance itself, which includes anything a carrier added; it never reports a count from a register. The order's age is
 * the limit on all of it: while the order box is under 1000000 blocks old, no box made from it can have reached the
 * storage-rent age (1051200), so the 2 units and the NFT are where the scripts put them. The age of the bond box itself
 * would prove nothing: whoever takes a box under storage rent can make a new one. A pot left out of a settlement cannot
 * be read, for the bond that names it is gone; nor can anyone collect from it, except in the block of that settlement,
 * where a claim can still be shown the bond it spent.
 *
 * A data input shows a state that existed at the start of the block or was created in it. It may already have been spent
 * in that block. A contract that pays on the answer must spend the box it relies on, or accept being one block behind.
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

  private val PotReader =
    """{
      |  // Decides how much of an FI bond's coupons is uncollected, in the repayment asset: var 0 the order's bytes,
      |  // var 1 the amount. The bond and its pot are data inputs, in any order and among any others.
      |  val bytes = getVar[Coll[Byte]](0).get
      |  val amount = getVar[Long](1).get
      |  val origin = Global.deserializeTo[Box](bytes)
      |  val asset = blake2b256(bytes)
      |  val coin = CONST_COIN
      |  val bonds = CONTEXT.dataInputs.filter { (b: Box) =>
      |    b.tokens.size > 0 && b.tokens(0)._1 == asset && b.tokens(0)._2 == 2L &&
      |    blake2b256(b.propositionBytes) == CONST_BOND_HASH
      |  }
      |  sigmaProp(
      |    blake2b256(origin.propositionBytes) == CONST_ORDER_HASH &&
      |    HEIGHT.toLong - origin.creationInfo._1.toLong < 1000000L &&
      |    bonds.size == 1 &&
      |    bonds.exists { (d: Box) =>
      |      val nft = d.R4[Coll[Byte]].get
      |      val pots = CONTEXT.dataInputs.filter { (p: Box) =>
      |        p.tokens.size > 0 && p.tokens(0)._1 == nft &&
      |        blake2b256(p.propositionBytes) == CONST_COUPON_VAULT_HASH
      |      }
      |      if (d.R9[Coll[Long]].get(3) < 1L) amount == 0L
      |      else nft != asset && pots.size == 1 && pots.exists { (p: Box) =>
      |        val held = if (coin.size == 0) max(0L, p.value - 1000000L)
      |          else p.tokens.fold(0L, { (z: Long, t: (Coll[Byte], Long)) => if (t._1 == coin) z + t._2 else z })
      |        held == amount
      |      }
      |    })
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
      val pull = ok(executor(ctx), pullTx(w, m.vault, settled0, settledAt))
      val pv = spendOutput(pull, 0)
      val h1 = settledAt + 1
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
      val pv2 = spendOutput(ok(executor(ctx), pullTx(w, m2.vault, settled1, liqAt)), 0)
      ok(executor(ctx), read(pv2, liqAt + 1, req2, 1, N))
      no(executor(ctx), read(pv2, liqAt + 1, req2, 0, N))
      no(executor(ctx), read(pv2, liqAt + 1, req2, -1, N))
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

  // ═══ UNCOLLECTED COUPONS ══════════════════════════════════════════════════

  private val kinds = Seq[Kind](TokenBond, ErgBond)

  private def potReader(w: W, edits: (String, String)*): Contract =
    FiStandardSpecBase.variant(w.ctx, s"pot reader|${w.erg}", FiStandardSpecBase.edited(PotReader, edits),
      "CONST_ORDER_HASH" -> hashed(fiMarket(w).order), "CONST_BOND_HASH" -> hashed(w.bond),
      "CONST_COUPON_VAULT_HASH" -> hashed(fi(w.ctx).couponVault), "CONST_COIN" -> Colls.fromArray(repaymentBytes(w)))

  /** A bond made by its order's fill, with coupon 0 paid: the order box, the bond, its pot, and the bond before the Pay. */
  private case class Paid(w: W, order: InputUTXO, bond: InputUTXO, pot: InputUTXO, before: InputUTXO) {
    val asset: ErgoId = bond.tokens.head.id
    val h: Int = w.due(0)
    def born: Int = order.input.getCreationHeight
  }
  private def paidBond(ctx: BlockchainContext, kind: Kind): Paid = {
    val w = world(ctx, kind)
    val f = fillOf(w)
    val before = spendOutput(ok(lender(ctx), fiFillTx(f)), 1)
    val pay = ok(borrower(ctx), payTx(w, before, w.due(0) - 10))
    Paid(w, f.orderIn, spendOutput(pay, 0), spendOutput(pay, 1), before)
  }
  private def readPot(x: Paid, c: Contract, amount: Long, data: Seq[InputUTXO], order: InputUTXO = null, h: Int = -1): Tx =
    readTx(x.w.ctx, c, if (h < 0) x.h else h, Seq(0 -> bytesValue((if (order == null) x.order else order).bytes), 1 -> lng(amount)), data)
  private def remade(x: Paid, u: UTXO, index: Int = 15): InputUTXO = inputAt(u.setCreationHeight(x.h - 5), x.w.ctx, index, "ce" * 32)

  for (kind <- kinds) {
    property(s"a reader decides how much of a bond's coupons is uncollected ($kind): none before the first Pay, each Pay's coupon, none after a claim") {
      withCtx { ctx =>
        val x = paidBond(ctx, kind)
        val w = x.w
        val r = potReader(w)
        def held(n: Long, data: Seq[InputUTXO], h: Int = -1): Unit = {
          ok(executor(ctx), readPot(x, r, n, data, h = h))
          Seq(n - 1L, n + 1L).foreach(m => no(executor(ctx), readPot(x, r, m, data, h = h)))
        }
        // No coupon paid: 0, with no pot to show.
        held(0L, Seq(x.before))
        held(w.coupon, Seq(x.bond, x.pot))
        // In any order and among other boxes, one that holds no token included.
        held(w.coupon, Seq(wallet(ctx, other(ctx), 16, x.h), x.pot, oracle(ctx, w.calm, x.h), x.bond))
        // A paid bond shown without its pot is no answer, 0 least of all.
        Seq(0L, w.coupon).foreach(n => no(executor(ctx), readPot(x, r, n, Seq(x.bond))))
        no(executor(ctx), readPot(x, r, w.coupon, Seq(x.pot)))
        no(executor(ctx), readPot(x, r, 0L, Seq.empty))
        // The second coupon, then the claim of both, then a third.
        val pay1 = ok(borrower(ctx), payTx(w, x.bond, w.due(0) + 1, pots = Seq(x.pot)))
        val (b2, p2) = (spendOutput(pay1, 0), spendOutput(pay1, 1))
        held(2L * w.coupon, Seq(b2, p2), h = w.due(0) + 2)
        val c = claimableAt(p2)
        val p3 = spendOutput(ok(lender(ctx), potClaimTx(w, p2, Seq(b2), c, home = unit(ctx, x.h - 50, asset = x.asset))), 0)
        held(0L, Seq(b2, p3), h = c + 1)
        // What a carrier added is there to collect, and is reported.
        held(w.coupon + 3L, Seq(x.bond, remade(x, potNext(w, x.pot, 3L))))
        // Settled, the bond is gone and there is nothing to read; the settlement holds the coupons.
        val vault = spendOutput(ok(borrower(ctx), fiRepayTx(w, b2, c + 2, pots = Seq(p3))), 0)
        Seq(0L, w.coupon).foreach(n => no(executor(ctx), readPot(x, r, n, Seq(vault, p3), h = c + 3)))
      }
    }

    property(s"a reader of uncollected coupons ($kind): no look-alike of the bond or of the pot is taken for it, and beside the real ones none changes the answer") {
      withCtx { ctx =>
        val x = paidBond(ctx, kind)
        val w = x.w
        val r = potReader(w)
        val any = Contract.SIGMA_TRUE
        val nft = x.pot.tokens.head.id
        def bondAs(c: Contract, tokens: Seq[Token], r4: ErgoId = nft): InputUTXO =
          remade(x, x.bond.toUTXO.setContract(c).setTokens(tokens: _*).withRegNum(4, bytesValue(r4.getBytes)))
        val two = Token(x.asset, 2L)
        val n = w.coupon
        ok(executor(ctx), readPot(x, r, n, Seq(x.bond, x.pot)))
        // In the bond's place.
        Seq("the lender's box holding 1 unit" -> unit(ctx, x.h, asset = x.asset),
          "1 unit at the bond script, naming the pot" -> bondAs(w.bond, Seq(Token(x.asset, 1L))),
          "2 units of another token, naming the pot" -> bondAs(any, Seq(Token(otherBondAsset, 2L))),
          "2 units of another token at the bond script, naming the pot" -> bondAs(w.bond, Seq(Token(otherBondAsset, 2L))),
          "the settlement of the bond" -> remade(x, settled(w, x.bond, 5L * minBox, x.bond.tokens, 1.toByte)),
          "a vault-script box holding 2 units, naming the pot" -> bondAs(scripts(ctx).vault, Seq(two)),
          "2 units at any script, naming the pot" -> bondAs(any, Seq(two)),
          "the bond naming another pot" -> bondAs(w.bond, x.bond.tokens, r4 = otherNft),
          "another bond" -> bondAs(w.bond, Seq(Token(otherBondAsset, 2L)), r4 = otherNft),
          "the bond before its first Pay" -> x.before
        ).foreach { case (name, box) =>
          withClue(s"$name: ") {
            no(executor(ctx), readPot(x, r, n, Seq(box, x.pot)))
            // Two boxes with the 2 units cannot both be unspent on chain; every other may stand beside the bond.
            if (!Seq("the bond naming another pot", "the bond before its first Pay").contains(name))
              ok(executor(ctx), readPot(x, r, n, Seq(box, x.bond, x.pot)))
          }
        }
        // In the pot's place: each holds more than the pot does.
        def potAs(id: ErgoId, asset: ErgoId, c: Contract = null): InputUTXO = remade(x, potBox(w, nft = id, asset = asset, coupons = 5L * n, contract = c))
        Seq("a second pot of this asset" -> potAs(otherNft, x.asset),
          "another bond's pot" -> potAs(otherNft, otherBondAsset),
          "the NFT at any script" -> potAs(nft, x.asset, any),
          "a box at the pot script holding the unit" -> potAs(x.asset, x.asset),
          "a box at the pot script holding coupons and no NFT" -> remade(x, UTXO(fi(ctx).couponVault, potErg(w, 5L * n),
            if (w.erg) Nil else Seq(Token(SigUSD, 5L * n)), potRegs(w, asset = x.asset)))
        ).foreach { case (name, box) =>
          withClue(s"$name: ") {
            Seq(n, 5L * n).foreach(m => no(executor(ctx), readPot(x, r, m, Seq(x.bond, box))))
            ok(executor(ctx), readPot(x, r, n, Seq(box, x.bond, x.pot)))
            no(executor(ctx), readPot(x, r, 6L * n, Seq(box, x.bond, x.pot)))
          }
        }
      }
    }
  }
  private def potErg(w: W, n: Long): Long = FiStandardSpecBase.PotFloor + (if (w.erg) n else 0L)

  // One condition, one test: the reader refuses `bad`, accepts `good`, and without the condition accepts `bad`.
  private type Read = (Paid, Contract) => Tx
  private val honest: Read = (x, c) => readPot(x, c, x.w.coupon, Seq(x.bond, x.pot))
  private def condition(title: String, edits: (String, String)*)(good: Read)(bad: Read): Unit =
    property(s"a reader of uncollected coupons: $title") {
      withCtx { ctx =>
        val x = paidBond(ctx, TokenBond)
        no(executor(ctx), bad(x, potReader(x.w)))
        ok(executor(ctx), good(x, potReader(x.w)))
        ok(executor(ctx), bad(x, potReader(x.w, edits: _*)))
      }
    }
  private def spare(title: String, edits: (String, String)*)(good: Read): Unit =
    property(s"a reader of uncollected coupons: $title") {
      withCtx { ctx =>
        val x = paidBond(ctx, TokenBond)
        ok(executor(ctx), good(x, potReader(x.w)))
        no(executor(ctx), good(x, potReader(x.w, edits: _*)))
      }
    }
  /** The bond and its pot as if `origin` had been the order: the asset is its id. */
  private def fromOrigin(x: Paid, origin: InputUTXO): Seq[InputUTXO] = Seq(
    remade(x, x.bond.toUTXO.setTokens(Token(origin.id, 2L) +: x.bond.tokens.drop(1): _*)),
    remade(x, x.pot.toUTXO.withRegNum(4, bytesValue(origin.id.getBytes)), index = 16))

  condition("the bytes in var 0 are a box at the FI order script", "blake2b256(origin.propositionBytes) == CONST_ORDER_HASH &&" -> "true &&")(honest)(
    (x, c) => { val hand = inputAt(UTXO(otherTree(x.w.ctx), minBox, Seq.empty, Seq.empty, Some(x.h - 20)), x.w.ctx, 11)
      readPot(x, c, x.w.coupon, fromOrigin(x, hand), order = hand) })
  condition("the order box is under 1000000 blocks old, so nothing made from it can have been taken under storage rent",
    "HEIGHT.toLong - origin.creationInfo._1.toLong < 1000000L &&" -> "true &&")(
    (x, c) => readPot(x, c, x.w.coupon, Seq(x.bond, x.pot), h = x.born + 999999))(
    (x, c) => readPot(x, c, x.w.coupon, Seq(x.bond, x.pot), h = x.born + 1000000))
  condition("the bond's asset is the order's id", "b.tokens(0)._1 == asset && b.tokens(0)._2 == 2L" -> "b.tokens(0)._2 == 2L")(honest)(
    (x, c) => readPot(x, c, x.w.coupon, Seq(remade(x, x.bond.toUTXO.setTokens(Token(otherBondAsset, 2L) +: x.bond.tokens.drop(1): _*)), x.pot)))
  condition("the bond holds exactly 2 units", "b.tokens(0)._2 == 2L &&" -> "true &&")(honest)(
    (x, c) => readPot(x, c, x.w.coupon, Seq(remade(x, x.bond.toUTXO.setTokens(Token(x.asset, 1L) +: x.bond.tokens.drop(1): _*)), x.pot)))
  condition("the bond is at the FI bond script", "b.tokens(0)._2 == 2L &&\n    blake2b256(b.propositionBytes) == CONST_BOND_HASH" -> "b.tokens(0)._2 == 2L")(honest)(
    (x, c) => readPot(x, c, x.w.coupon, Seq(remade(x, x.bond.toUTXO.setContract(Contract.SIGMA_TRUE)), x.pot)))
  condition("exactly one bond is shown", "bonds.size == 1 &&" -> "true &&")(honest)(
    (x, c) => readPot(x, c, x.w.coupon, Seq(x.bond, remade(x, x.bond.toUTXO.withRegNum(4, bytesValue(otherNft.getBytes))), x.pot)))
  condition("exactly one pot is shown", "pots.size == 1 &&" -> "true &&")(honest)(
    (x, c) => readPot(x, c, x.w.coupon, Seq(x.bond, x.pot, remade(x, potNext(x.w, x.pot, 5L)))))
  condition("the pot is the box holding the NFT the bond's R4 names", "p.tokens(0)._1 == nft &&" -> "true &&")(honest)(
    (x, c) => readPot(x, c, x.w.coupon, Seq(x.bond, remade(x, potBox(x.w, nft = otherNft, asset = x.asset)))))
  condition("the pot is at the pot script", "p.tokens(0)._1 == nft &&\n        blake2b256(p.propositionBytes) == CONST_COUPON_VAULT_HASH" -> "p.tokens(0)._1 == nft")(honest)(
    (x, c) => readPot(x, c, x.w.coupon, Seq(x.bond, remade(x, x.pot.toUTXO.setContract(Contract.SIGMA_TRUE)))))
  condition("the bond's R4 names a pot's NFT, not the bond asset", "nft != asset &&" -> "true &&")(honest)(
    (x, c) => readPot(x, c, x.w.coupon, Seq(remade(x, x.bond.toUTXO.withRegNum(4, bytesValue(x.asset.getBytes))),
      remade(x, potBox(x.w, nft = x.asset, asset = x.asset), index = 16))))
  condition("the amount is what the pot holds", "held == amount" -> "true")(honest)((x, c) => readPot(x, c, x.w.coupon + 1L, Seq(x.bond, x.pot)))
  condition("with no coupon paid the amount is 0", "amount == 0L" -> "true")(
    (x, c) => readPot(x, c, 0L, Seq(x.before)))((x, c) => readPot(x, c, x.w.coupon, Seq(x.before)))
  spare("with no coupon paid it needs no pot", "if (d.R9[Coll[Long]].get(3) < 1L) amount == 0L\n      else nft" -> "nft")((x, c) => readPot(x, c, 0L, Seq(x.before)))
  spare("a data input holding no token is passed over in the search for the bond", "b.tokens.size > 0 &&" -> "true &&")(
    (x, c) => readPot(x, c, x.w.coupon, Seq(wallet(x.w.ctx, other(x.w.ctx), 16, x.h), x.bond, x.pot)))
  spare("a data input holding no token is passed over in the search for the pot", "p.tokens.size > 0 &&" -> "true &&")(
    (x, c) => readPot(x, c, x.w.coupon, Seq(wallet(x.w.ctx, other(x.w.ctx), 16, x.h), x.bond, x.pot)))
}
