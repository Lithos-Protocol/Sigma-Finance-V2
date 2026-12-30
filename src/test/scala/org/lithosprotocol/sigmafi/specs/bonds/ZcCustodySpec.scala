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
class ZcCustodySpec extends AnyPropSpec with VaultSaleSupport {
  import BondSpecBase._
  import ZcStandardSpecBase._

  private val share = ErgoId.create("5a" * 32)
  private val other32 = bytesValue(originOrderId)
  private val N = 1000L
  private val pullFee = 2000000L
  private def byte(n: Int): ErgoValue[_] = ErgoValue.of(n.toByte)

  /** The box under test is input 0. `spare` arrives beside it and what is left over goes to change. */
  private case class Move(ctx: BlockchainContext, in: InputUTXO, outputs: Seq[UTXO], height: Int, spare: Seq[Token] = Nil,
                          burn: Seq[Token] = Nil, data: Seq[InputUTXO] = Nil, beside: Seq[InputUTXO] = Nil) {
    def allowed: Boolean = scriptAllows(buildAt(ctx, height, (in +: beside) :+ funding(ctx, executor(ctx), 9, 5 * slack, spare), outputs,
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

  // ═══ RECOLLATERALIZE ══════════════════════════════════════════════════════

  for (kind <- Seq[Kind](ErgBond, TokenBond)) property(s"$kind recollateralize: more of one thing never lets another leave, and the terms stay") {
    withCtx { ctx =>
      val f = flow(ctx, kind)
      val in = inputAt(f.bond, ctx, 0).withCtxVar(3.toByte, ErgoValue.of(0))
      val at = f.height + 60
      // One more collateral token; the borrower's own box is among the inputs.
      val more = Move(ctx, in, Seq(f.bond.setTokens(f.bond.tokens.head, f.bond.tokens(1) + 5L).setCreationHeight(at)), at,
        Seq(Token(collateralToken, 5L)), beside = Seq(funding(ctx, borrower(ctx), 8)))
      yes(more)
      no(more.copy(beside = Nil), "without the borrower")
      no(more.out(0, _.subValue(1L)), "one nanoERG taken out")
      val erg = more.copy(outputs = Seq(f.bond.addValue(1L).setCreationHeight(at)))
      yes(erg, "one nanoERG added")
      no(erg.out(0, _.setTokens(f.bond.tokens.head, f.bond.tokens(1) - 1L)), "a token taken out for it")
      no(erg.copy(spare = Seq(Token(stableToken, 500L))).out(0, _.setTokens(f.bond.tokens.head, Token(stableToken, 500L))), "a token swapped for another")
      no(erg.out(0, _.setTokens(Token(f.asset, 1L), f.bond.tokens(1))), "a unit of the reserve taken")
      no(erg.out(0, _.setContract(otherTree(ctx))), "another script")
      Seq(4 -> other32, 5 -> other32, 6 -> longsValue(f.data.updated(0, 1L): _*), 7 -> Protocol.tokensValue(Seq(Token(stableToken, 1L))),
        8 -> other32, 9 -> longsValue(f.fee, f.start, f.maturity + 1L)).foreach { case (r, v) => no(erg.out(0, _.withRegNum(r, v)), s"R$r") }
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

  for (dutch <- Seq(false, true)) property(s"${if (dutch) "Dutch" else "plain"} vault pull: the whole settlement comes in, the units burn, and only the pull fee leaves") {
    withCtx { ctx =>
      val h = ctx.getHeight + 10
      val unit = ErgoId.create("4b" * 32)
      val auction = Seq(700L, 12000L, 9000L, 100L, 200L, 100L)
      // An auction that opens counts a whole lot and the $1 the vault holds.
      def terms(start: Long, of: Seq[Long] = auction) = longsValue((of :+ start) ++ (if (start > 0L) Seq(Whole, 100L) else Nil): _*)
      def regs(state: Int, start: Long) = Seq(bytesValue(unit.getBytes), longsValue(N, N, pullFee)) ++
        (if (dutch) Seq(byte(state), terms(start), bytesValue(SigUSD.getBytes)) else if (state >= 0) Seq(byte(state)) else Nil)
      val script = if (dutch) exchange(ctx).dutchVault else scripts(ctx).fractionalVault
      val proceeds = Seq(Token(SigUSD, 100L), Token(collateralToken, 500L), Token(secondCollateral, 7L))
      val in = inputAt(UTXO(script, 5 * minBox, Seq(Token(share, N + 1L), Token(unit, 1L)), regs(if (dutch) 0 else -1, 0L)), ctx, 0)
        .withCtxVar(0.toByte, ErgoValue.of(0))
      def source(box: UTXO => UTXO = identity) = inputAt(box(UTXO(scripts(ctx).vault, slack, Token(unit, 2L) +: proceeds, Seq(other32, byte(1)))), ctx, 3)
      // Dutch: $1 of the $7, so 7 units of a token are under the threshold of 100 and the lot goes to auction.
      val good = Move(ctx, in, Seq(UTXO(script, slack + 5 * minBox - pullFee, Token(share, N + 1L) +: proceeds, regs(1, h.toLong))), h,
        burn = Seq(Token(unit, 3L)), beside = Seq(source()))
      yes(good)
      no(good.out(0, _.subValue(1L)), "over the pull fee")
      spoiled(good, 0, Seq(4 -> other32, 5 -> longsValue(N, N - 1L, pullFee), 6 -> byte(0)) ++
        (if (dutch) Seq(7 -> terms(h.toLong, auction.updated(2, 0L)), 8 -> other32) else Nil))
      no(good.copy(outputs = good.outputs :+ UTXO(otherTree(ctx), minBox, Seq(Token(unit, 1L))), burn = Seq(Token(unit, 2L))), "a unit kept alive")
      no(good.copy(beside = Seq(source(_.setContract(otherTree(ctx))))), "from a box that is no bond vault")
      no(good.copy(beside = Nil, burn = Nil, spare = Token(unit, 1L) +: proceeds).out(0, _.subValue(0L)), "from no box at all")
      if (dutch) {
        no(good.out(0, _.withRegNum(7, terms(0L))), "an auction with no start")
        yes(good.out(0, _.withRegNum(7, terms(h - 8L))), "started eight blocks ago")
        no(good.out(0, _.withRegNum(7, terms(h - 9L))), "started nine blocks ago")
        no(good.out(0, _.withRegNum(6, byte(2)).withRegNum(7, terms(0L))), "the lot kept off the market")
      }
    }
  }

  property("Dutch vault sale: the buyer brings the currency, takes only the lot, and leaves the rest as it was") {
    withCtx { ctx =>
      val h = ctx.getHeight + 10
      def terms(threshold: Long, held: Long, left: Long) = longsValue(700L, 12000L, 9000L, 100L, 200L, threshold, h.toLong, left, held)
      def vault(state: Int, value: Long, tokens: Seq[Token], held: Long, left: Long) = UTXO(exchange(ctx).dutchVault, value, Token(share, N + 1L) +: tokens,
        Seq(other32, longsValue(N, N, pullFee), byte(state), terms(100L, held, left), bytesValue(SigUSD.getBytes)))
      def sale(state: Int, held: Long, after: Long, value: Long, kept: Seq[Token]): Move = {
        val in = inputAt(vault(state, slack, Seq(Token(SigUSD, held), Token(collateralToken, 500L), Token(secondCollateral, 7L)), held, Whole), ctx, 0)
          .withCtxVar(0.toByte, ErgoValue.of(0))
        Move(ctx, in, Seq(vault(2, value, Token(SigUSD, after) +: kept, held, 0L)), h, Seq(Token(SigUSD, 5000L), Token(stableToken, 5000L)))
      }
      val fat = Seq(Token(collateralToken, 500L))
      // The floor auction, at its start: everything for $8.40. The excess one: the 7 thin units for $8.40 more.
      Seq(("floor", sale(1, 100L, 840L, minBox, Nil), minBox, 100L), ("excess", sale(4, 650L, 1490L, slack, fat), slack, 650L)).foreach { case (name, good, value, held) =>
        withClue(s"$name: ") {
          yes(good)
          no(good.out(0, b => b.setTokens(b.tokens.updated(1, b.tokens(1) - 1L): _*)), "one raw SigUSD short")
          no(good.out(0, b => b.setTokens(b.tokens.updated(1, Token(stableToken, b.tokens(1).amount)): _*)), "other money")
          no(good.out(0, _.setValue(value - 1L)), "ERG that is not the lot's")
          spoiled(good, 0, Seq(4 -> bytesValue(Array[Byte](1)), 5 -> longsValue(N, N - 1L, pullFee), 6 -> byte(0), 7 -> terms(101L, held, 0L), 8 -> other32))
        }
      }
      no(sale(4, 650L, 1490L, slack, Nil), "the part that splits pro rata taken with the lot")
      no(sale(2, 100L, 840L, minBox, Nil), "nothing for sale any more")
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

  // ═══ NOBODY CONSENTS FOR THEMSELVES ═══════════════════════════════════════

  property("a box whose owner script is its own does not consent to its own release") {
    withCtx { ctx =>
      val s = ZcStandardSpecBase.compiled(ctx)
      val blank = bytesValue(Array.emptyByteArray)
      for (kind <- Seq[Kind](ErgBond, TokenBond)) {
        val m = marketOf(ctx, kind)
        Seq("sale order" -> m.saleOrder -> 4, "priced ask" -> m.pricedAsk -> 4, "lot" -> m.lotAuction -> 4, "offer" -> m.offer -> 4,
          "wrap request" -> s.wrapMint -> 4, "Dutch request" -> m.dutchMint -> 7, "share request" -> s.fractionalMint -> 7).foreach { case ((name, script), register) =>
          val box = UTXO(script, slack, Seq(Token(share, 1L)), Seq.fill(register - 4)(blank) :+ bytesValue(hashOf(script)))
          no(Move(ctx, inputAt(box, ctx, 0), Seq(UTXO(otherTree(ctx), minBox)), ctx.getHeight + 10), s"$kind $name")
        }
        // A bond's borrower may extinguish it with its unit; the unit's holder alone may not.
        val f = flow(ctx, kind)
        val bond = f.bond.withRegNum(5, bytesValue(hashOf(f.bond.contract)))
        no(Move(ctx, inputAt(bond, ctx, 0), Seq(UTXO(otherTree(ctx), minBox)), f.height, Seq(Token(f.asset, 1L)), Seq(Token(f.asset, 3L))), s"$kind bond")
      }
    }
  }

  // ═══ THE BOND ═════════════════════════════════════════════════════════════

  for (kind <- Seq[Kind](ErgBond, TokenBond)) property(s"$kind repayment: the full debt and the reserve reach the vault, whatever floor the order set") {
    withCtx { ctx =>
      // The floor is under an ERG loan's repayment, so only the repayment itself protects the lender.
      val f = flow(ctx, kind, ergFloor = minBox)
      def repay(fee: Long = f.fee, value: Long = f.bond.value, terms: Seq[Long] = f.data, more: Seq[Long] = Nil): Move = {
        val in = inputAt(f.bond.setValue(value).withRegNum(6, longsValue(terms: _*)).withRegNum(9, longsValue(Seq(fee, f.start, f.maturity) ++ more: _*)), ctx, 0)
          .withCtxVar(1.toByte, ErgoValue.of(0)).withCtxVar(2.toByte, ErgoValue.of(1))
        val paid = UTXO(scripts(ctx).vault, math.max(fee, 0L) + (if (kind == ErgBond) f.data(0) else minBox), Token(f.asset, 2L) +: repaymentAssets(f),
          Seq(bytesValue(in.id.getBytes), byte(0)))
        Move(ctx, in, Seq(paid, tagged(borrowerTree(ctx), value - fee, in.id, f.collateral)), (f.maturity - 1L).toInt, Seq(Token(SigUSD, 5000L)))
      }
      yes(repay())
      no(repay().out(0, _.subValue(1L)), "one nanoERG short")
      if (kind == TokenBond) no(repay().out(0, b => b.setTokens(b.tokens.head, b.tokens(1) - 1L)), "one raw unit short")
      no(repay(fee = -1L), "a negative reserve")
      yes(repay(fee = f.bond.value - minBox), "a reserve that leaves a box")
      no(repay(fee = f.bond.value - minBox + 1L), "a reserve that does not")
      // Bonds no order makes: terms and lender values of the wrong length, and a floor under nothing.
      yes(repay(terms = f.data.take(7) ++ Seq.fill(57)(1L)), "64 terms")
      no(repay(terms = f.data.take(7) ++ Seq.fill(58)(1L)), "65 terms")
      no(repay(terms = f.data.take(6)), "6 terms")
      no(repay(more = Seq(0L)), "four lender values")
      if (kind == TokenBond) no(repay(terms = f.data.updated(2, -5L)).out(0, _.setValue(f.fee - 1L)), "a negative floor, and the reserve short")
    }
  }

  property("bond paths: stray variables change nothing, and a successor takes no third unit and no second entry of its token") {
    withCtx { ctx =>
      val f = flow(ctx, TokenBond, collateral = Seq(Token(SigUSD, 300L)))
      val at = f.height + 60
      val in = inputAt(f.bond, ctx, 0)
      def grown(next: UTXO, vars: (Int, Int)*): Move = Move(ctx, in, Seq(next.setCreationHeight(at)), at, Seq(Token(SigUSD, 500L), Token(f.asset, 1L)),
        beside = Seq(funding(ctx, borrower(ctx), 8))).vars(((3 -> 0) +: vars).map { case (i, v) => i -> ErgoValue.of(v) }: _*)
      val more = f.bond.addValue(1L)
      yes(grown(more))
      yes(grown(more, 1 -> 0), "a settlement index beside a recollateralization")
      no(grown(more.setTokens(Token(f.asset, 3L), f.bond.tokens(1))), "the holder's unit locked in the bond")
      no(grown(more.setTokens(f.bond.tokens :+ Token(SigUSD, 5L): _*)), "its token listed twice")
      val g = flow(ctx, TokenBond, liq = alwaysTrue(ctx))
      val bond = inputAt(g.bond, ctx, 0)
      val taken = Move(ctx, bond, Seq(proceedsBox(g, bond)), g.maturity.toInt)
      yes(taken.vars(0 -> liqVar(g.liq), 1 -> ErgoValue.of(0)))
      yes(taken.vars(0 -> liqVar(g.liq), 1 -> ErgoValue.of(0), 3 -> ErgoValue.of(0)), "a successor index beside a liquidation")
    }
  }

  property("liquidation rules: a part named for the borrower changes nothing in a sale, and only ERG and SigUSD loans are priced early") {
    withCtx { ctx =>
      for ((name, rule, extra) <- Seq(("auction", scripts(ctx).auction, Nil), ("oracle", scripts(ctx).oracle, Seq(15000L, 30L)))) withClue(s"$name: ") {
        val f = flow(ctx, TokenBond, liq = rule, extra = extra)
        val in = inputAt(f.bond, ctx, 0)
        val at = f.maturity.toInt
        def sale(box: UTXO): Move = Move(ctx, in, Seq(box, tagged(borrowerTree(ctx), minBox, in.id)), at)
        val good = sale(sellingBox(f, in, 30000L, at))
        yes(good.vars(0 -> liqVar(rule), 1 -> ErgoValue.of(0)))
        // It neither helps nor lets anything be kept back.
        yes(good.vars(0 -> liqVar(rule), 1 -> ErgoValue.of(0), 2 -> ErgoValue.of(1)))
        no(sale(sellingBox(f, in, 30000L, at).subValue(minBox)).vars(0 -> liqVar(rule), 1 -> ErgoValue.of(0), 2 -> ErgoValue.of(1)), "a part kept back")
      }
      // 1 ERG against $7: far under 150%, and too little to split.
      def early(currency: ErgoId): Move = {
        val f = flow(ctx, TokenBond, collateralValue = Parameters.OneErg, liq = scripts(ctx).oracle, extra = Seq(15000L, 30L))
        val in = inputAt(f.bond.withRegNum(7, Protocol.tokensValue(Seq(Token(currency, 600L)))), ctx, 0)
        Move(ctx, in, Seq(sellingBox(f, in, 30000L, f.height).withRegNum(8, bytesValue(hashOf(borrowerTree(ctx)) ++ currency.getBytes))),
          f.height, data = Seq(oracleBox(f))).vars(0 -> liqVar(f.liq), 1 -> ErgoValue.of(0))
      }
      yes(early(SigUSD))
      no(early(stableToken), "a loan in a token no oracle prices")
    }
  }

  // ═══ MORE OF THE SHARE VAULTS ═════════════════════════════════════════════

  for (dutch <- Seq(false, true)) property(s"${if (dutch) "Dutch" else "plain"} vault: impossible share counts move nothing, and claims wait for the pull") {
    withCtx { ctx =>
      val h = ctx.getHeight + 10
      val unit = ErgoId.create("4b" * 32)
      val terms = Seq(700L, 12000L, 9000L, 100L, 200L, 100L)
      val script = if (dutch) exchange(ctx).dutchVault else scripts(ctx).fractionalVault
      def vault(n: Long, outstanding: Long, fee: Long, value: Long, tokens: Seq[Token], state: Int, reserve: Long = -1L, start: Long = 0L): UTXO =
        UTXO(script, value, Token(share, if (reserve < 0L) n + 1L else reserve) +: tokens, Seq(bytesValue(unit.getBytes), longsValue(n, outstanding, fee)) ++
          (if (dutch) Seq(byte(state), longsValue(terms :+ start: _*), bytesValue(SigUSD.getBytes)) else if (state >= 0) Seq(byte(state)) else Nil))
      // Any path refuses a vault whose counts cannot be; a refresh asks for nothing else.
      def refresh(n: Long, outstanding: Long, reserve: Long = -1L, edit: UTXO => UTXO = identity): Move = {
        val H = 600000
        val box = edit(vault(n, outstanding, pullFee, slack, Seq(Token(SigUSD, 700L)), 0, reserve))
        Move(ctx, inputAt(box.setCreationHeight(H - 525601), ctx, 0).withCtxVar(9.toByte, ErgoValue.of(0)), Seq(box.setCreationHeight(H)), H)
      }
      yes(refresh(1000000000L, 1000000000L), "the most shares")
      no(refresh(1000000001L, 1000000000L), "one more")
      no(refresh(N, N, reserve = N), "a reserve of N")
      no(refresh(N, 0L), "no shares outstanding")
      no(refresh(N, N + 1L), "more outstanding than were minted")
      yes(refresh(N, N), "as minted")
      no(refresh(N, N, edit = _.withRegNum(5, longsValue(N, N, pullFee, 0L))), "a fourth share term")
      if (dutch) no(refresh(N, N, edit = _.withRegNum(7, longsValue(terms ++ Seq(0L, 0L): _*))), "an eighth auction term")
      if (dutch) yes(refresh(N, N, edit = _.withRegNum(7, longsValue(terms ++ Seq(0L, 0L, 0L): _*))), "the two an auction adds")
      if (dutch) no(refresh(N, N, edit = _.withRegNum(7, longsValue(terms ++ Seq(0L, 0L, 0L, 0L): _*))), "a tenth")

      def source(tokens: Seq[Token], value: Long = slack) = inputAt(UTXO(scripts(ctx).vault, value, Token(unit, 2L) +: tokens, Seq(other32, byte(0))), ctx, 3)
      val paid = Seq(Token(SigUSD, 700L))
      def pull(fee: Long, leaves: Long): Move = Move(ctx, inputAt(vault(N, N, fee, 5 * minBox, Seq(Token(unit, 1L)), if (dutch) 0 else -1), ctx, 0)
        .withCtxVar(0.toByte, ErgoValue.of(0)), Seq(vault(N, N, fee, leaves, paid, 0)), h, burn = Seq(Token(unit, 3L)), beside = Seq(source(paid)))
      yes(pull(5 * minBox, slack), "a fee that is the whole vault")
      no(pull(5 * minBox + 1L, slack - 1L), "a fee that eats into the settlement")
      no(pull(-1L, slack + 5 * minBox + 1L), "a negative fee")
      val whole = pull(5 * minBox, slack)
      val held = whole.in.toUTXO
      def from(box: UTXO) = whole.copy(in = inputAt(box, ctx, 0).withCtxVar(0.toByte, ErgoValue.of(0)))
      yes(from(held), "the same pull")
      no(from(held.addToken(Token(stableToken, 9L))), "a second asset in the vault, for whoever pulls")
      no(whole.copy(beside = whole.beside :+ inputAt(UTXO(otherTree(ctx), minBox, Seq(Token(unit, 1L))), ctx, 4), burn = Seq(Token(unit, 4L))),
        "a unit from a second box")
      if (dutch) no(whole.out(0, _.withRegNum(7, longsValue(terms ++ Seq(0L, 0L): _*))), "an auction term added at the pull")

      def claim(burned: Long, assets: Seq[Token], state: Int, out: Seq[Token], kept: Seq[Token], left: Long): Move = {
        val in = inputAt(vault(N, 800L, pullFee, slack, assets, state), ctx, 0).withCtxVar(0.toByte, ErgoValue.of(1)).withCtxVar(1.toByte, ErgoValue.of(0))
        Move(ctx, in, Seq(tagged(otherTree(ctx), slack * burned / 800L, in.id, out), vault(N, 800L - burned, pullFee, left, kept, state)), h,
          Seq(Token(share, 800L)), Seq(Token(share, burned)))
      }
      yes(claim(200L, paid, 0, Seq(Token(SigUSD, 175L)), Seq(Token(SigUSD, 525L)), slack * 3 / 4))
      no(claim(200L, Seq(Token(unit, 1L)), 0, Nil, Seq(Token(unit, 1L)), slack * 3 / 4), "a part claimed before the bond settled")
      no(claim(800L, paid, 0, paid, Nil, minBox), "the last shares leaving an empty vault behind")
      if (!dutch) {
        // After the pull there is no second one, whoever brings a settlement of the same asset.
        val again = Move(ctx, inputAt(vault(N, N, pullFee, 5 * minBox, Seq(Token(stableToken, 9L)), 0), ctx, 0).withCtxVar(0.toByte, ErgoValue.of(0)),
          Seq(vault(N, N, pullFee, slack + 5 * minBox, paid, 0)), h, burn = Seq(Token(unit, 2L)), beside = Seq(source(paid)))
        no(again, "a second pull that takes what the vault holds")
      }
    }
  }

  property("Dutch vault auctions: opened only for thin items, never for free, and never a way to take currency out") {
    withCtx { ctx =>
      val h = ctx.getHeight + 10
      val unit = ErgoId.create("4b" * 32)
      def vault(state: Int, value: Long, tokens: Seq[Token], length: Long = 100L, start: Long = h.toLong, count: Seq[Long] = Nil) = UTXO(exchange(ctx).dutchVault, value,
        Token(share, N + 1L) +: tokens, Seq(bytesValue(unit.getBytes), longsValue(N, N, pullFee), byte(state),
          longsValue(Seq(700L, 12000L, 9000L, length, 200L, 100L, start) ++ count: _*), bytesValue(SigUSD.getBytes)))
      val fat = Seq(Token(SigUSD, 100L), Token(collateralToken, 500L))
      val source = inputAt(UTXO(scripts(ctx).vault, slack, Token(unit, 2L) +: fat, Seq(other32, byte(1))), ctx, 3)
      val pulled = Move(ctx, inputAt(vault(0, 5 * minBox, Seq(Token(unit, 1L)), start = 0L), ctx, 0).withCtxVar(0.toByte, ErgoValue.of(0)),
        Seq(vault(2, slack + 5 * minBox - pullFee, fat, start = 0L)), h, burn = Seq(Token(unit, 3L)), beside = Seq(source))
      yes(pulled, "every item splits, so holders are paid in kind")
      no(pulled.copy(outputs = Seq(vault(1, slack + 5 * minBox - pullFee, fat, count = Seq(Whole, 100L)))), "an auction nobody needs")

      def sale(state: Int, held: Long, after: Long, lot: Seq[Token] = Seq(Token(collateralToken, 7L)), value: Long = slack, leaves: Long = minBox,
               kept: Seq[Token] = Nil, length: Long = 100L): Move =
        Move(ctx, inputAt(vault(state, value, Token(SigUSD, held) +: lot, length, count = Seq(Whole, held)), ctx, 0).withCtxVar(0.toByte, ErgoValue.of(0)),
          Seq(vault(2, leaves, Token(SigUSD, after) +: kept, length, count = Seq(0L, held))), h, Seq(Token(SigUSD, 5000L)))
      yes(sale(1, 100L, 840L))
      no(sale(1, 100L, 100L, length = 0L), "an auction of no length, for nothing")
      no(sale(1, 100L, 99L), "currency taken out")
      no(sale(4, 650L, 649L, fat.tail :+ Token(secondCollateral, 7L), slack, slack, fat.tail), "currency taken out of an excess auction")
      // ERG too thin to split is part of an excess lot; more than that stays.
      yes(sale(4, 650L, 1490L, fat.tail :+ Token(secondCollateral, 7L), minBox + 50L, minBox, fat.tail), "thin ERG goes with the lot")
      no(sale(4, 650L, 1490L, fat.tail :+ Token(secondCollateral, 7L), minBox + 100L, minBox, fat.tail), "ERG that splits taken with it")
    }
  }

  // ═══ MORE OF THE MINTS ════════════════════════════════════════════════════

  for (dutch <- Seq(false, true)) property(s"${if (dutch) "Dutch" else "plain"} mint: fees and counts are bounded by the terms alone, not by what the request happens to hold") {
    withCtx { ctx =>
      val f = flow(ctx, ErgBond)
      val auction = if (dutch) Seq(12000L, 9000L, 100L, 200L, 100L) else Nil
      val text = Seq("name", "about", "2").map(t => bytesValue(t.getBytes("UTF-8")))
      val good = 2 * minBox + 2 * pullFee
      def run(n: Long = N, pull: Long = pullFee, mint: Long = pullFee, holds: Long = good, vault: Long = -1L, repayment: Long = f.data.head,
              state: InputUTXO = null, settled: Array[Byte] = null, ahead: Seq[Token] = Nil,
              also: Seq[Token] = Nil, texts: Seq[String] = Seq("name", "about", "2")): Move = {
        val box = UTXO(if (dutch) marketOf(ctx, ErgBond).dutchMint else scripts(ctx).fractionalMint, holds, Token(f.asset, 1L) +: also,
          eip4() ++ Seq(bytesValue(hashOf(lenderTree(ctx))), longsValue(Seq(n, pull, mint) ++ auction: _*), textsValue(texts: _*)))
        val base = inputAt(box, ctx, 0).withCtxVar(0.toByte, ErgoValue.of(0))
        val in = if (settled == null) base else base.withCtxVar(1.toByte, bytesValue(settled))
        val locked = UTXO(if (dutch) exchange(ctx).dutchVault else scripts(ctx).fractionalVault, if (vault < 0L) minBox + pull else vault,
          Seq(Token(in.id, n + 1L), Token(f.asset, 1L)), Seq(bytesValue(f.asset.getBytes), longsValue(n, n, pull)) ++
            (if (dutch) Seq(byte(0), longsValue((repayment +: auction) :+ 0L: _*), bytesValue(Array.emptyByteArray)) else Nil))
        val bond = f.bond.withRegNum(6, longsValue(f.data.updated(0, repayment): _*))
        Move(ctx, in, Seq(UTXO(lenderTree(ctx), minBox, ahead :+ Token(in.id, n), text), locked), f.height, Seq(Token(stableToken, 5000L)),
          data = Seq(Option(state).getOrElse(inputAt(bond, ctx, 31))))
      }
      yes(run())
      yes(run(n = 1000000000L), "the most shares")
      no(run(n = 1000000001L), "one more")
      // The vault is funded past every floor, so only the fees' own bounds are left to refuse.
      no(run(pull = pullFee - 1L, vault = slack), "a smaller pull fee")
      no(run(mint = pullFee - 1L, vault = slack), "a smaller mint fee")
      yes(run(mint = good - pullFee, vault = slack), "fees that take the whole request")
      no(run(mint = good - pullFee + 1L, vault = slack), "fees over the whole request")
      yes(run(holds = 2 * pullFee), "a request that holds only its fees")
      no(run(holds = 2 * pullFee, vault = minBox + pullFee - 1L), "a vault short of its box minimum")
      no(run(ahead = Seq(Token(stableToken, N))), "another token ahead of the shares")
      no(run(also = Seq(Token(collateralToken, 9L))), "a second token in the request, for whoever mints")
      no(run(texts = Seq("name", "about", "2", "more")), "a fourth text")
      if (!dutch) no(run().out(1, _.withRegNum(6, byte(0))), "a vault that looks pulled")
      if (dutch) {
        no(run(repayment = 0L), "a bond that repays nothing")
        val bond = inputAt(f.bond, ctx, 31)
        def settledBy(b: InputUTXO, reserve: Token = Token(f.asset, 2L)) =
          run(state = inputAt(UTXO(scripts(ctx).vault, slack, Seq(reserve), Seq(bytesValue(b.id.getBytes), byte(0))), ctx, 30), settled = b.bytes)
        yes(settledBy(bond), "a settled bond, proved by its own box")
        no(settledBy(bond, Token(stableToken, 2L)), "a settlement of something else")
        // Another bond could have a repayment of its owner's choosing.
        no(settledBy(inputAt(f.bond.setTokens(Token(stableToken, 2L) +: f.collateral: _*), ctx, 31)), "another bond's box")
      }
    }
  }

  property("wrap mint, alone in its transaction: the receipt and the vault are both funded, by no more than the request holds") {
    withCtx { ctx =>
      val s = ZcStandardSpecBase.compiled(ctx)
      def wrap(holds: Long, fee: Long, receipt: Long = minBox, vault: Long = minBox, also: Seq[Token] = Nil,
               texts: Seq[String] = Seq("name", "about", "0")): Boolean = {
        val in = inputAt(UTXO(s.wrapMint, holds, Token(share, 7L) +: also, Seq(bytesValue(hashOf(lenderTree(ctx))), ErgoValue.of(fee), textsValue(texts: _*))), ctx, 0)
        scriptAllows(buildAt(ctx, ctx.getHeight + 10, Seq(in), Seq(UTXO(lenderTree(ctx), receipt, Seq(Token(in.id, 1L)), eip4("name", "about", "0")),
          UTXO(s.wrapVault, vault, Seq(Token(in.id, 2L), Token(share, 7L)))), executor(ctx).getAddress), 0)
      }
      wrap(10 * minBox, 9 * minBox) shouldBe true
      withClue("a receipt in too small a box: ")(wrap(10 * minBox, 9 * minBox, receipt = minBox - 1L) shouldBe false)
      withClue("a vault in too small a box: ")(wrap(10 * minBox, 9 * minBox, vault = minBox - 1L) shouldBe false)
      wrap(10 * minBox, 10 * minBox) shouldBe true
      wrap(slack, minBox * 5, vault = slack - 6 * minBox) shouldBe true
      withClue("a second token in the request: ")(wrap(slack, minBox * 5, vault = slack - 6 * minBox, also = Seq(Token(stableToken, 9L))) shouldBe false)
      withClue("a fourth text: ")(wrap(slack, minBox * 5, vault = slack - 6 * minBox, texts = Seq("name", "about", "0", "more")) shouldBe false)
      withClue("a fee over the request: ")(wrap(10 * minBox, 10 * minBox + 1L) shouldBe false)
    }
  }

  // ═══ MORE OF THE ASKS ═════════════════════════════════════════════════════

  for (kind <- Seq[Kind](ErgBond, TokenBond)) property(s"$kind asks and lots: the last units sell below the minimum fill, and a lot is paid in its own currency") {
    withCtx { ctx =>
      val m = marketOf(ctx, kind)
      val h = ctx.getHeight + 10
      val seller = bytesValue(hashOf(lenderTree(ctx)))
      val per = if (kind == ErgBond) minBox else 3L
      def paid(n: Long, id: ErgoId, more: Seq[ErgoValue[_]], token: ErgoId = SigUSD, box: Long = 0L): UTXO =
        if (kind == ErgBond) UTXO(lenderTree(ctx), n + box, Nil, bytesValue(id.getBytes) +: more)
        else UTXO(lenderTree(ctx), minBox, Seq(Token(token, n)), bytesValue(id.getBytes) +: more)
      for (priced <- Seq(false, true)) {
        val box = UTXO(if (priced) m.pricedAsk else m.saleOrder, 3 * minBox, Seq(Token(share, 3L)), Seq(seller, longsValue(per, 1L, 5L, h + 100L)) ++
          (if (priced) Seq(bytesValue(alwaysTrue(ctx).hashedValueBytes), other32) else Nil))
        val base = inputAt(box, ctx, 0).withCtxVar(0.toByte, ErgoValue.of(0))
        val in = if (priced) base.withCtxVar(2.toByte, liqVar(alwaysTrue(ctx))) else base
        yes(Move(ctx, in, Seq(paid(3L * per, in.id, Seq(ErgoValue.of(3L)))), h, Seq(Token(SigUSD, 500L))), s"priced=$priced: all 3 at a minimum of 5")
        def all(edit: UTXO => UTXO): Move = {
          val made = inputAt(edit(box), ctx, 0).setCtxVars(in.ctxVars: _*)
          Move(ctx, made, Seq(paid(3L * per, made.id, Seq(ErgoValue.of(3L)))), h, Seq(Token(SigUSD, 500L)))
        }
        yes(all(identity))
        no(all(_.addToken(Token(stableToken, 9L))), s"priced=$priced: a second token, for whoever buys the first")
        def terms(extra: Int) = longsValue(Seq(per, 1L, 5L, h + 100L) ++ Seq.fill(extra)(1L): _*)
        if (priced) yes(all(_.withRegNum(5, terms(60))), "64 terms")
        no(all(_.withRegNum(5, terms(if (priced) 61 else 1))), s"priced=$priced: a term too many")
        // With no minimum fill, only the count of units sold refuses a sale of none, which would re-create the ask at will.
        val open = inputAt(box.withRegNum(5, longsValue(per, 1L, 0L, h + 100L)), ctx, 0).setCtxVars(in.ctxVars: _*).withCtxVar(1.toByte, ErgoValue.of(1))
        def kept(n: Long) = Move(ctx, open, Seq(paid(math.max(3L - n, 1L) * per, open.id, Seq(ErgoValue.of(3L - n))),
          open.toUTXO.setTokens(Token(share, n)).withRegNum(if (priced) 8 else 6, bytesValue(open.id.getBytes))), h, Seq(Token(SigUSD, 500L)))
        yes(kept(2L), s"priced=$priced: one of 3 sold")
        no(kept(3L), s"priced=$priced: none sold")
      }
      val lot = inputAt(UTXO(m.lotAuction, 3 * minBox, Seq(Token(share, 3L)), Seq(seller, longsValue(500L, 500L, h - 10L, h + 10L, h + 100L, 0L))), ctx, 0)
        .withCtxVar(0.toByte, ErgoValue.of(0))
      def sold(n: Long, token: ErgoId = SigUSD) = Move(ctx, lot, Seq(paid(n, lot.id, Nil, token, 3 * minBox)), h, Seq(Token(SigUSD, 500L), Token(stableToken, 500L)))
      yes(sold(500L))
      no(sold(499L), "one raw unit short")
      // With an R5 the payout could also count as an ask's, and pay for units in a lend offer.
      no(sold(500L).out(0, _.withRegNum(5, ErgoValue.of(3L))), "a payout that also names units")
      if (kind == TokenBond) no(sold(500L, stableToken), "paid in other money")
    }
  }
}
