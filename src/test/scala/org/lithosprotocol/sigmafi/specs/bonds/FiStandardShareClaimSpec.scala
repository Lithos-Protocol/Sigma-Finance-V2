package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}

/**
 * The claims and the refresh of FI_Standard_FractionalVault, one rule at a time, and the bound of the pull fee. Each
 * test: the vault refuses `bad`, accepts `good`, which differs from it in one thing, and the vault compiled without the
 * rule accepts `bad`. No other contract is spent, but for the settlement in the last test.
 */
class FiStandardShareClaimSpec extends AnyPropSpec with FiStandardSharesSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val otherShare: ErgoId = ErgoId.create("5b" * 32)
  private type Build = (W, Contract) => Tx

  private def rule(title: String, edit: (String, String))(good: Build)(bad: Build): Unit =
    property(title) {
      withCtx { ctx =>
        val w = world(ctx)
        no(other(ctx), bad(w, fvOf(w)))
        ok(other(ctx), good(w, fvOf(w)))
        ok(other(ctx), bad(w, FiStandardSharesSpecBase.vaultFor(ctx, erg = false, edits = Seq(edit))))
      }
    }

  private val Value = 1000000000L
  /** A pulled vault of N outstanding shares: 1 ERG, 1000 raw SigUSD and 100 of a collateral token. */
  private def pulled(w: W, c: Contract, share: ErgoId = handShare, index: Int = 30, value: Long = Value): InputUTXO =
    vaultBox(w.ctx, value, Seq(Token(share, N + 1L), Token(SigUSD, 1000L), Token(collateralToken, 100L)), w.start,
      path = Some(0.toByte), c = c, index = index)
  private def held(w: W, n: Long, share: ErgoId = handShare, index: Int = 12): InputUTXO =
    wallet(w.ctx, other(w.ctx), index, w.start, Seq(Token(share, n)))
  private def h(w: W): Int = w.start + 100

  // ═══ PARTIAL CLAIM: 300 OF 1000 SHARES ════════════════════════════════════

  private def pay(w: W, v: InputUTXO): UTXO =
    tagged(otherTree(w.ctx), 300000000L, v.id, Seq(Token(SigUSD, 300L), Token(collateralToken, 30L)))
  private def rest(v: InputUTXO): UTXO =
    UTXO(v.contract, 700000000L, Seq(v.tokens.head, Token(SigUSD, 700L), Token(collateralToken, 70L)),
      Seq(bytesValue(bondAsset.getBytes), longsValue(N, 700L, pullFee), ErgoValue.of(0.toByte)))
  private def claim(payout: UTXO => UTXO = identity, next: UTXO => UTXO = identity): Build = (w, c) => {
    val v = pulled(w, c)
    partialTx(w, v, held(w, 1000L), 300L, other(w.ctx), h(w), payout = payout(pay(w, v)), next = next(rest(v)))
  }
  private def usd(i: Int, n: Long): UTXO => UTXO = u => u.setTokens(u.tokens.updated(i, Token(SigUSD, n)): _*)

  rule("partial claim: the continuation is at the vault script",
    "next.propositionBytes == SELF.propositionBytes &&\n                            next.creationInfo" -> "next.creationInfo")(
    claim())(claim(next = _.setContract(Contract.SIGMA_TRUE)))
  rule("partial claim: the continuation keeps the rest of the nanoERG", "next.value >= SELF.value - paidERG &&" -> "true &&")(
    claim())(claim(next = _.subValue(1L)))
  rule("partial claim: the continuation keeps the rest of each token",
    "next.tokens == SELF.tokens.slice(0, 1).append(retainedTokens) &&" -> "true &&")(claim())(claim(next = usd(1, 699L)))
  rule("partial claim: the continuation keeps the share reserve",
    "next.tokens == SELF.tokens.slice(0, 1).append(retainedTokens) &&" -> "true &&")(
    claim())(claim(next = u => u.setTokens(u.tokens.updated(0, Token(handShare, N)): _*)))
  for ((what, regs) <- Seq("the share count" -> longsValue(N - 1L, 700L, pullFee), "the shares left outstanding" -> longsValue(N, 699L, pullFee),
    "the pull fee" -> longsValue(N, 700L, 0L)))
    rule(s"partial claim: R5 states $what", "next.R5[Coll[Long]].get == Coll(supply(0), outstanding - burned, supply(2)) &&" -> "true &&")(
      claim())(claim(next = _.withRegNum(5, regs)))
  rule("partial claim: the bond asset in R4 is kept",
    "next.R4[Coll[Byte]].get == bondAsset &&\n                            next.R5[Coll[Long]].get == Coll(" -> "next.R5[Coll[Long]].get == Coll(")(
    claim())(claim(next = _.withRegNum(4, bytesValue(otherBondAsset.getBytes))))
  rule("partial claim: the settlement path in R6 is kept", " &&\n                            next.R6[Byte].get == SELF.R6[Byte].get" -> "")(
    claim())(claim(next = _.withRegNum(6, ErgoValue.of(1.toByte))))
  rule("partial claim: the payout is the whole pro-rata part of the nanoERG", "payout.value >= paidERG && payout" -> "payout")(
    claim())(claim(payout = _.subValue(1L)))
  rule("partial claim: the payout is the whole pro-rata part of each token",
    "payout.value >= paidERG && payout.tokens == paidTokens" -> "payout.value >= paidERG")(claim())(claim(payout = usd(0, 299L)))

  rule("partial claim: it cannot burn every outstanding share and leave the reserve", "burned >= outstanding ||" -> "")(claim())((w, c) => {
    val v = pulled(w, c)
    txAt(w.ctx, h(w), Seq(v.withCtxVar(0.toByte, int(1)).withCtxVar(1.toByte, int(0)), held(w, N)),
      Seq(tagged(otherTree(w.ctx), Value, v.id, v.tokens.drop(1)),
        UTXO(v.contract, minBox, v.tokens.take(1), Seq(v.registers.head, longsValue(N, 0L, pullFee), ErgoValue.of(0.toByte)))),
      other(w.ctx).getAddress, burn = Seq(Token(handShare, N)))
  })

  // ═══ ONE PAYOUT, ONE VAULT ════════════════════════════════════════════════

  /** Two like vaults claimed in one transaction: the second names output `i` as its payout, output 0 being the first's. */
  private def twoFinal(i: Int): Build = (w, c) => {
    val (v1, v2) = (pulled(w, c), pulled(w, c, otherShare, 31))
    txAt(w.ctx, h(w), Seq(v1.withCtxVar(1.toByte, int(0)), v2.withCtxVar(1.toByte, int(i)), held(w, N), held(w, N, otherShare, 13)),
      Seq(tagged(otherTree(w.ctx), Value, v1.id, v1.tokens.drop(1)), tagged(otherTree(w.ctx), Value, v2.id, v2.tokens.drop(1))),
      other(w.ctx).getAddress, burn = Seq(Token(handShare, 2L * N + 1L), Token(otherShare, 2L * N + 1L)))
  }
  rule("final claim: one payout answers one vault", "sigmaProp(payoutTagged && payout.value" -> "sigmaProp(payout.value")(twoFinal(1))(twoFinal(0))

  private def twoPartial(i: Int): Build = (w, c) => {
    val (v1, v2) = (pulled(w, c), pulled(w, c, otherShare, 31))
    txAt(w.ctx, h(w), Seq(v1.withCtxVar(0.toByte, int(2)).withCtxVar(1.toByte, int(0)), v2.withCtxVar(0.toByte, int(3)).withCtxVar(1.toByte, int(i)),
      held(w, N), held(w, N, otherShare, 13)), Seq(pay(w, v1), pay(w, v2), rest(v1), rest(v2)), other(w.ctx).getAddress,
      burn = Seq(Token(handShare, 300L), Token(otherShare, 300L)))
  }
  rule("partial claim: one payout answers one vault", "val paid = payoutTagged && " -> "val paid = ")(twoPartial(1))(twoPartial(0))

  // ═══ REFRESH ══════════════════════════════════════════════════════════════

  private def renew(next: UTXO => UTXO = identity, stamp: Int = 0): Build = (w, c) => {
    val at = w.start + RefreshAge + 1
    val v = pulled(w, c)
    txAt(w.ctx, at, Seq(v.withCtxVar(9.toByte, int(0)), wallet(w.ctx, other(w.ctx), 7, w.start)),
      Seq(next(v.toUTXO).setCreationHeight(at - stamp)), other(w.ctx).getAddress)
  }
  rule("refresh: the successor is at the vault script",
    "next.propositionBytes == SELF.propositionBytes &&\n                    next.value >= least" -> "next.value >= least")(
    renew())(renew(_.setContract(Contract.SIGMA_TRUE)))
  rule("refresh: the successor is stamped within 999 blocks of HEIGHT", "stamped > HEIGHT - 1000 && " -> "")(renew(stamp = 999))(renew(stamp = 1000))
  rule("refresh: the bond asset in R4 is kept", "next.R4[Coll[Byte]].get == bondAsset &&\n                    next.R5[Coll[Long]].get == supply &&" ->
    "next.R5[Coll[Long]].get == supply &&")(renew())(renew(_.withRegNum(4, bytesValue(otherBondAsset.getBytes))))
  rule("refresh: the shares in R5 are kept", "next.R5[Coll[Long]].get == supply &&\n                    pathKept" -> "pathKept")(
    renew())(renew(_.withRegNum(5, longsValue(N, N - 1L, pullFee))))
  rule("refresh: a pulled vault takes on no R7", " && next.R7[Coll[Byte]].isDefined == false\n                } else" -> "\n                } else")(
    renew())(renew(u => u.setRegs(u.registers :+ bytesValue(Array[Byte](1)): _*)))
  property("refresh: a vault holding the unit takes on no R6") {
    withCtx { ctx =>
      val w = world(ctx)
      val at = w.start + RefreshAge + 1
      def tx(c: Contract, more: Seq[ErgoValue[_]]): Tx = {
        val v = vaultBox(ctx, minBox + pullFee, Seq(Token(handShare, N + 1L), Token(bondAsset, 1L)), w.start, c = c)
        txAt(ctx, at, Seq(v.withCtxVar(9.toByte, int(0)), wallet(ctx, other(ctx), 7, w.start)),
          Seq(v.toUTXO.setRegs(v.registers ++ more: _*).setCreationHeight(at)), other(ctx).getAddress)
      }
      val path = Seq(ErgoValue.of(0.toByte))
      no(other(ctx), tx(fvOf(w), path))
      ok(other(ctx), tx(fvOf(w), Nil))
      ok(other(ctx), tx(FiStandardSharesSpecBase.vaultFor(ctx, erg = false, edits = Seq("} else next.R6[Byte].isDefined == false" -> "} else true")), path))
    }
  }

  // ═══ PULL FEE ═════════════════════════════════════════════════════════════

  /** The vault holds `value`, less than its pull fee once storage rent has been taken; the settlement holds 4 ERG. */
  private def pull(value: Long): Build = (w, c) => {
    val v = vaultBox(w.ctx, value, Seq(Token(handShare, N + 1L), Token(bondAsset, 1L)), w.start, c = c)
    pullTx(w, v, settledIn(w.ctx, w.start, Seq(Token(SigUSD, 800L)), 4000000000L, 0.toByte), h(w), by = other(w.ctx))
  }
  rule("pull: the fee comes out of the vault, never out of the settlement", "pullFee > SELF.value ||" -> "")(pull(pullFee))(pull(pullFee - 1L))
}
