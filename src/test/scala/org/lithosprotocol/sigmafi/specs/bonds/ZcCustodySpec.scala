package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.app.Protocol
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.scalatest.propspec.AnyPropSpec

/**
 * Boxes that hold other people's assets while anyone may move them: share vaults, mint requests, asks and every paid
 * refresh. One good transaction each, then one field changed at a time, judged by that box's script alone.
 */
class ZcCustodySpec extends AnyPropSpec with ZcStandardSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val share = ErgoId.create("5a" * 32)
  private val other32 = bytesValue(originOrderId)
  private val N = 1000L
  private val pullFee = 2000000L
  private def byte(n: Int): ErgoValue[_] = ErgoValue.of(n.toByte)

  /** The box under test is input 0. `spare` arrives beside it and what is left over goes to change. */
  private case class Move(ctx: BlockchainContext, in: InputUTXO, outputs: Seq[UTXO], height: Int, spare: Seq[Token] = Nil,
                          burn: Seq[Token] = Nil, data: Seq[InputUTXO] = Nil) {
    def allowed: Boolean = scriptAllows(buildAt(ctx, height, Seq(in, funding(ctx, executor(ctx), 9, 5 * slack, spare)), outputs,
      executor(ctx).getAddress, data, burn), 0)
    def out(i: Int, change: UTXO => UTXO): Move = copy(outputs = outputs.updated(i, change(outputs(i))))
    def vars(v: (Int, ErgoValue[_])*): Move = copy(in = in.setCtxVars(v.map { case (i, x) => ContextVar.of(i.toByte, x) }: _*))
  }
  private def yes(m: Move, why: String = "the good one"): Unit = withClue(s"$why: ")(m.allowed shouldBe true)
  private def no(m: Move, why: String): Unit = withClue(s"$why: ")(m.allowed shouldBe false)

  /** Every way to change output `i` that a third party could gain by, beyond its value. */
  private def spoiled(m: Move, i: Int, registers: Seq[(Int, ErgoValue[_])]): Unit = {
    no(m.out(i, _.setContract(otherTree(m.ctx))), "another script")
    val tokens = m.outputs(i).tokens
    if (tokens.nonEmpty) {
      no(m.out(i, _.setTokens(tokens.init: _*)), "a token left out")
      if (tokens.last.amount > 1L) no(m.out(i, _.setTokens(tokens.init :+ (tokens.last - 1L): _*)), "a token short")
    }
    no(m.copy(spare = m.spare :+ Token(stableToken, 1L)).out(i, _.setTokens(tokens :+ Token(stableToken, 1L): _*)), "a token slipped in")
    registers.foreach { case (r, v) => no(m.out(i, _.withRegNum(r, v)), s"R$r") }
  }

  // ═══ REFRESH ══════════════════════════════════════════════════════════════

  property("refresh: every box keeps its script, tokens and registers, its floor and its two-year wait") {
    withCtx { ctx =>
      val H = 600000
      val s = scripts(ctx)
      val f = flow(ctx, TokenBond)
      val asset = Token(f.asset, 1L)
      val terms = longsValue(700L, 12000L, 9000L, 100L, 200L, 100L, 0L)
      def bond = f.bond.withRegNum(9, longsValue(f.fee, 1L, H + 5000L))
      val cases = Seq[(String, UTXO, Long, Int, Seq[(Int, ErgoValue[_])])](
        ("bond", bond, f.fee + minBox, 60, Seq(4 -> other32, 5 -> other32, 6 -> longsValue(f.data.updated(0, 1L): _*),
          7 -> Protocol.tokensValue(Seq(Token(SigUSD, 1L))), 8 -> other32, 9 -> longsValue(0L, 1L, H + 5000L))),
        ("bond vault", UTXO(s.vault, slack, Seq(Token(f.asset, 2L), Token(SigUSD, 700L)), Seq(other32, byte(1))), minBox, 0,
          Seq(4 -> bytesValue(f.asset.getBytes), 5 -> byte(0))),
        ("share vault before its pull", UTXO(s.fractionalVault, slack, Seq(Token(share, N + 1L), asset),
          Seq(bytesValue(f.asset.getBytes), longsValue(N, N, pullFee))), minBox + pullFee, 0, Seq(4 -> other32, 5 -> longsValue(N, N - 1L, pullFee))),
        ("share vault after it", UTXO(s.fractionalVault, slack, Seq(Token(share, N + 1L), Token(SigUSD, 700L)),
          Seq(bytesValue(f.asset.getBytes), longsValue(N, N, pullFee), byte(1))), minBox, 0,
          Seq(4 -> other32, 5 -> longsValue(N, N - 1L, pullFee), 6 -> byte(0))),
        ("Dutch vault", UTXO(exchange(ctx).dutchVault, slack, Seq(Token(share, N + 1L), Token(collateralToken, 70L)),
          Seq(bytesValue(f.asset.getBytes), longsValue(N, N, pullFee), byte(1), terms, bytesValue(SigUSD.getBytes))), minBox, 0,
          Seq(4 -> other32, 5 -> longsValue(N, N - 1L, pullFee), 6 -> byte(2), 7 -> longsValue(700L, 12000L, 9000L, 100L, 200L, 100L, 5L), 8 -> other32)),
        ("wrap vault", UTXO(ZcStandardSpecBase.compiled(ctx).wrapVault, slack, Seq(Token(share, 2L), Token(collateralToken, 1L))), minBox, 0, Nil))
      cases.foreach { case (name, box, floor, back, registers) => withClue(s"$name: ") {
        def moved(value: Long, age: Int = 525601, stamp: Int = H - back, leaves: Long = -1L): Move = {
          val in = inputAt(box.setValue(value).setCreationHeight(H - age), ctx, 0).withCtxVar(9.toByte, ErgoValue.of(0))
          Move(ctx, in, Seq(box.setValue(if (leaves >= 0L) leaves else value - 10 * minBox).setCreationHeight(stamp)), H)
        }
        // A wrap vault is refreshed alone, so its cases are built without a second input.
        def ok(m: Move): Boolean = if (name != "wrap vault") m.allowed
          else scriptAllows(buildAt(ctx, H, Seq(m.in), m.outputs, executor(ctx).getAddress), 0)
        def refused(m: Move, why: String): Unit = withClue(s"$why: ")(ok(m) shouldBe false)
        val good = moved(slack)
        ok(good) shouldBe true
        refused(moved(slack, leaves = slack - 10 * minBox - 1L), "over the bounty")
        ok(moved(floor + 5 * minBox, leaves = floor)) shouldBe true
        refused(moved(floor + 5 * minBox, leaves = floor - 1L), "under its floor")
        refused(moved(slack, age = 525600), "a block early")
        ok(moved(slack, stamp = H - 999)) shouldBe true
        refused(moved(slack, stamp = H - 1000), "stamped too old")
        refused(moved(slack, stamp = H - back + 1), "stamped too young")
        if (name == "wrap vault") {
          // Its one input holds no spare token, so only what a refresher could take is tried.
          refused(good.out(0, _.setContract(otherTree(ctx))), "another script")
          refused(good.out(0, _.setTokens(Token(share, 2L))), "the wrapped token taken")
          refused(good.out(0, _.setTokens(Token(share, 1L), Token(collateralToken, 1L))), "a receipt taken")
          refused(good.out(0, _.setRegs(other32)), "a register added")
        } else {
          spoiled(good, 0, registers)
          if (box.registers.size < 6) refused(good.out(0, b => b.setRegs(b.registers :+ other32: _*)), "a register added")
        }
      } }
    }
  }

  // ═══ SHARE VAULTS ═════════════════════════════════════════════════════════

  for (dutch <- Seq(false, true)) property(s"${if (dutch) "Dutch" else "plain"} vault claims: the exact part of everything, and the vault goes on unchanged") {
    withCtx { ctx =>
      val h = ctx.getHeight + 10
      val asset = bytesValue(Array.fill[Byte](32)(4))
      val terms = longsValue(700L, 12000L, 9000L, 100L, 200L, 100L, 0L)
      def vault(outstanding: Long, value: Long, tokens: Seq[Token]): UTXO =
        UTXO(if (dutch) exchange(ctx).dutchVault else scripts(ctx).fractionalVault, value, Token(share, N + 1L) +: tokens,
          Seq(asset, longsValue(N, outstanding, pullFee), byte(if (dutch) 2 else 1)) ++ (if (dutch) Seq(terms, bytesValue(SigUSD.getBytes)) else Nil))
      val in = inputAt(vault(800L, slack, Seq(Token(SigUSD, 700L), Token(collateralToken, 99L))), ctx, 0)
        .withCtxVar(0.toByte, ErgoValue.of(1)).withCtxVar(1.toByte, ErgoValue.of(0))
      // 200 of 800 shares: a quarter of 20 ERG and $7, and 24 of 99 tokens.
      val partial = Move(ctx, in, Seq(tagged(otherTree(ctx), slack / 4, in.id, Seq(Token(SigUSD, 175L), Token(collateralToken, 24L))),
        vault(600L, slack * 3 / 4, Seq(Token(SigUSD, 525L), Token(collateralToken, 75L)))), h, Seq(Token(share, 800L)), Seq(Token(share, 200L)))
      yes(partial)
      no(partial.out(0, _.subValue(1L)), "one nanoERG short")
      no(partial.out(0, _.setTokens(Token(SigUSD, 174L), Token(collateralToken, 24L))), "one raw SigUSD short")
      no(partial.out(0, _.setTokens(Token(SigUSD, 175L))), "a token kept from the claimant")
      no(partial.out(0, _.withRegNum(4, other32)), "another vault's tag")
      no(partial.out(1, _.subValue(1L)), "the vault short")
      spoiled(partial, 1, Seq(4 -> other32, 5 -> longsValue(N, 601L, pullFee), 6 -> byte(0)) ++
        (if (dutch) Seq(7 -> longsValue(700L, 12000L, 9000L, 100L, 200L, 100L, 1L), 8 -> other32) else Nil))
      no(partial.copy(burn = Seq(Token(share, 199L))), "fewer shares burned than paid for")
      no(partial.vars(0 -> ErgoValue.of(1), 1 -> ErgoValue.of(1)), "one output as payout and vault")

      val all = Move(ctx, in, Seq(tagged(otherTree(ctx), slack, in.id, Seq(Token(SigUSD, 700L), Token(collateralToken, 99L)))), h,
        Seq(Token(share, 800L)), Seq(Token(share, 800L + N + 1L)))
      yes(all)
      no(all.out(0, _.subValue(1L)), "one nanoERG short")
      no(all.out(0, _.setTokens(Token(SigUSD, 699L), Token(collateralToken, 99L))), "one raw SigUSD short")
      no(all.out(0, _.withRegNum(4, other32)), "another vault's tag")
      // Every outstanding share, but not the reserve: neither a partial nor a final claim.
      no(all.copy(outputs = all.outputs :+ UTXO(otherTree(ctx), minBox, Seq(Token(share, N + 1L))), burn = Seq(Token(share, 800L))), "the reserve set free")
    }
  }

  // ═══ MINTS ════════════════════════════════════════════════════════════════

  for (dutch <- Seq(false, true)) property(s"${if (dutch) "Dutch" else "plain"} mint: exactly 2N+1 shares, N to the owner as committed, the rest and the unit locked") {
    withCtx { ctx =>
      val f = flow(ctx, ErgBond)
      val unit = Token(f.asset, 1L)
      val text = Seq("name", "about", "2").map(t => bytesValue(t.getBytes("UTF-8")))
      val auction = Seq(12000L, 9000L, 100L, 200L, 100L)
      def run(terms: Seq[Long] = Seq(N, pullFee, pullFee) ++ (if (dutch) auction else Nil), owner: Array[Byte] = hashOf(lenderTree(ctx)),
              held: Token = unit): Move = {
        val box = UTXO(if (dutch) marketOf(ctx, ErgBond).dutchMint else scripts(ctx).fractionalMint, 2 * minBox + 2 * pullFee, Seq(held),
          eip4() ++ Seq(bytesValue(owner), longsValue(terms: _*), textsValue("name", "about", "2")))
        val in = inputAt(box, ctx, 0).withCtxVar(0.toByte, ErgoValue.of(0))
        val n = terms.head
        val vault = UTXO(if (dutch) exchange(ctx).dutchVault else scripts(ctx).fractionalVault, minBox + terms(1), Seq(Token(in.id, n + 1L), held),
          Seq(bytesValue(f.asset.getBytes), longsValue(n, n, terms(1))) ++ (if (dutch) Seq(byte(0),
            longsValue((f.data.head +: terms.slice(3, 8)) :+ 0L: _*), bytesValue(Array.emptyByteArray)) else Nil))
        Move(ctx, in, Seq(UTXO(lenderTree(ctx), minBox, Seq(Token(in.id, n)), text), vault), f.height, Seq(Token(f.asset, 1L)),
          data = Seq(inputAt(f.bond, ctx, 31)))
      }
      val good = run()
      val id = good.in.id
      yes(good)
      def more(n: Long) = UTXO(otherTree(ctx), minBox, Seq(Token(id, n)))
      no(good.copy(outputs = good.outputs :+ more(1L)), "one share too many")
      no(good.out(0, _.setTokens(Token(id, N - 1L))).copy(outputs = good.out(0, _.setTokens(Token(id, N - 1L))).outputs :+ more(1L)), "one share kept from the owner")
      no(good.out(0, _.setContract(otherTree(ctx))), "shares to another script")
      no(good.out(0, _.subValue(1L)), "shares in too small a box")
      Seq(4, 5, 6).foreach(r => no(good.out(0, _.withRegNum(r, bytesValue("x".getBytes))), s"the share token's R$r"))
      no(good.out(1, _.subValue(1L)), "the vault short of its pull fee")
      spoiled(good, 1, Seq(4 -> other32, 5 -> longsValue(N, N - 1L, pullFee)) ++ (if (dutch) Seq(6 -> byte(1),
        7 -> longsValue((f.data.head +: auction) :+ 9L: _*), 8 -> bytesValue(SigUSD.getBytes)) else Nil))
      val terms = Seq(N, pullFee, pullFee) ++ (if (dutch) auction else Nil)
      Seq(1 -> (pullFee - 1L), 2 -> (pullFee - 1L)).foreach { case (i, v) => no(run(terms.updated(i, v)), s"term $i = $v") }
      yes(run(owner = hashOf(lenderTree(ctx)) ++ originOrderId), "an offer's tag after the owner")
      no(run(owner = hashOf(lenderTree(ctx)) :+ 1.toByte), "a record of 33 bytes")
      no(run(held = Token(f.asset, 2L)), "two units in the request")
      no(run(terms :+ 1L), "a term too many")
    }
  }

  // ═══ ASKS ═════════════════════════════════════════════════════════════════

  for (kind <- Seq[Kind](ErgBond, TokenBond); priced <- Seq(false, true)) property(
    s"$kind ${if (priced) "priced ask" else "sale order"}: a part sale pays the seller for its units and leaves the same ask") {
    withCtx { ctx =>
      val m = marketOf(ctx, kind)
      def ask(terms: Seq[Long] = Seq(3L, 1L, 2L, ctx.getHeight + 100L), tokens: Seq[Token] = Seq(Token(share, 10L))) =
        UTXO(if (priced) m.pricedAsk else m.saleOrder, 3 * minBox, tokens, Seq(bytesValue(hashOf(lenderTree(ctx))), longsValue(terms: _*)) ++
          (if (priced) Seq(bytesValue(alwaysTrue(ctx).hashedValueBytes), other32) else Nil))
      val tag = if (priced) 8 else 6
      def sale(box: UTXO, sold: Long = 4L, paid: Long = -1L): Move = {
        val base = inputAt(box, ctx, 0).withCtxVar(0.toByte, ErgoValue.of(0)).withCtxVar(1.toByte, ErgoValue.of(1))
        val in = if (priced) base.withCtxVar(2.toByte, liqVar(alwaysTrue(ctx))) else base
        val price = if (paid >= 0L) paid else sold * box.parseCollReg[Long](1)(0)
        val regs = Seq(bytesValue(in.id.getBytes), ErgoValue.of(sold))
        val pay = if (kind == ErgBond) UTXO(lenderTree(ctx), math.max(price, 0L), Nil, regs) else UTXO(lenderTree(ctx), minBox, Seq(Token(SigUSD, price)), regs)
        Move(ctx, in, Seq(pay, box.setTokens(Token(share, 10L - sold)).withRegNum(tag, bytesValue(in.id.getBytes))), ctx.getHeight + 10,
          Seq(Token(SigUSD, 500L), Token(collateralToken, 50L)))
      }
      // In ERG a price has to cover a box, so it is 0.001 ERG a unit there.
      val per = if (kind == ErgBond) minBox else 3L
      val box = ask(Seq(per, 1L, 2L, ctx.getHeight + 100L))
      val good = sale(box)
      yes(good)
      no(sale(box, paid = 4L * per - 1L), "one raw unit short")
      no(sale(box, sold = 1L), "under the minimum fill")
      no(good.out(0, _.setContract(otherTree(ctx))), "paid to another script")
      no(good.out(0, _.withRegNum(4, other32)), "another ask's tag")
      no(good.out(0, _.withRegNum(5, ErgoValue.of(3L))), "units the payout does not name")
      if (kind == TokenBond) no(good.out(0, _.setTokens(Token(collateralToken, 12L))), "paid in other money")
      no(good.out(1, _.subValue(1L)), "the ask's own ERG taken")
      no(good.out(1, _.setTokens(Token(share, 5L))), "one more unit taken than paid for")
      spoiled(good, 1, Seq(4 -> other32, 5 -> longsValue(1L, 1L, 2L, ctx.getHeight + 100L), tag -> other32) ++
        (if (priced) Seq(6 -> other32, 7 -> bytesValue(Array[Byte](1))) else Nil))
      no(good.copy(spare = good.spare :+ Token(stableToken, 9L)).out(1, _.setTokens(Token(stableToken, 6L))), "another token left in its place")
      no(good.vars((Seq(0 -> ErgoValue.of(1), 1 -> ErgoValue.of(1)) ++ (if (priced) Seq(2 -> liqVar(alwaysTrue(ctx))) else Nil)): _*), "one output as payout and ask")
      Seq(Seq(0L, 1L), Seq(-1L, 1L), Seq(per, 0L), Seq(per, -1L)).foreach(p =>
        no(sale(ask(p ++ Seq(2L, ctx.getHeight + 100L)), paid = 4L * per), s"a price of ${p.mkString("/")}"))
    }
  }
}
