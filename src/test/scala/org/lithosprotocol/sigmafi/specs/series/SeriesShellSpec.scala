package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.client.ScriptGenerator
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}
import org.lithosprotocol.sigmafi.standard.Market
import sigma.Colls

object SeriesShellSpec {
  private val cache = scala.collection.mutable.Map.empty[Market, Contract]

  /** The pool guard from its own source, with an operation in the refresh's place that allows everything. */
  def openGuard(ctx: BlockchainContext, m: Market, open: Contract): Contract = synchronized {
    cache.getOrElseUpdate(m, {
      val ops = Array.fill(7)(new Array[Byte](32)).updated(4, open.hashedValueBytes).map(Colls.fromArray(_))
      Contract.fromErgoContract(ctx.compileContract(ConstantsBuilder.create().item("CONST_REPAYMENT_TOKEN", Colls.fromArray(m.tokenBytes))
        .item("CONST_OP_HASHES", Colls.fromArray(ops)(sigma.collRType(sigma.ByteType))).build(), ScriptGenerator.mkScript("bonds/series/ZC_Series_PoolGuard")))
    })
  }
}

/**
 * The series pool's guard and operations and the bond slot, each run alone. An operation runs as the script of a box shaped
 * like the pool, so neither the guard, the policy nor the pricing rule can refuse in its place; the guard runs with an
 * operation that allows everything.
 */
class SeriesShellSpec extends SeriesSuite {
  import BondSpecBase._
  import ZcStandardSpecBase.{OracleNFT, SigUSD}

  private def yes(what: String, tx: UnsignedTransaction, input: Int = 0): Unit = withClue(s"$what: ")(scriptAllows(tx, input) shouldBe true)
  private def no(what: String, tx: UnsignedTransaction, input: Int = 0): Unit = withClue(s"$what: ")(scriptAllows(tx, input) shouldBe false)

  // ═══ FILL PRIMARY ═════════════════════════════════════════════════════════

  /** The operation alone at input 1, on `f` as `order` would have made it. */
  private def fill(w: World, f: Flow, order: UTXO => UTXO = identity, bond: UTXO => UTXO = identity,
                   witness: InputUTXO => InputUTXO = identity, oracle: Flow => InputUTXO = oracleBox(_)): UnsignedTransaction = {
    val in = inputAt(order(f.order), w.ctx, 0)
    val made = f.copy(orderIn = in, unit = f.unit.setTokens(Token(in.id, 1L)),
      bond = bond(f.bond.setTokens(Token(in.id, 2L) +: f.collateral: _*).withRegNum(4, bytesValue(in.id.getBytes))))
    val pool = w.poolIn(w.pool().setContract(w.c.fillPrimary))
    val tx = w.fill(made, pool, witness = witness, data = Seq(oracle(f)))
    tx
  }

  for (kind <- kinds) property(s"$kind primary: the order, the bond and its reserve are the operation's own checks, whatever the series' rules accept") {
    withCtx { ctx =>
      val w = World(ctx, kind)
      val f = w.order()
      yes("a fixed order", fill(w, f), 1)
      yes("a priced order", fill(w, f, order = _.setContract(w.zc.pricedOrder)), 1)
      no("a box that is no order", fill(w, f, order = _.setContract(otherTree(ctx))), 1)
      // With var 2 a collateral policy reads the bond of a purchase from a data input: another bond than this one.
      no("var 2 beside a new bond", fill(w, f, witness = at(_, 2, 0)), 1)
      no("var 3 beside a new bond", fill(w, f, witness = at(_, 3, 0)), 1)
      no("a bond under another script", fill(w, f, bond = _.setContract(otherTree(ctx))), 1)
      no("a bond with one unit", fill(w, f, bond = b => b.setTokens((b.tokens.head - 1L) +: b.tokens.tail: _*)), 1)
      no("a larger reserve than the series pays", fill(w, f, bond = _.withRegNum(9, longsValue(w.terms(4) + 1L, f.start, f.maturity))), 1)
      val thin = World(ctx, kind, _.updated(5, 10500L))
      no("a floor that leaves the reserve out", fill(thin, thin.order()), 1)
      if (!w.erg) {
        yes("an oracle as old as it may be", fill(w, f, oracle = oracleBox(_, created = w.h - 30)), 1)
        no("one block older", fill(w, f, oracle = oracleBox(_, created = w.h - 31)), 1)
        no("an oracle from the future", fill(w, f, oracle = oracleBox(_, created = w.h + 1)), 1)
        no("another token", fill(w, f, oracle = oracleBox(_, nft = otherBondAsset)), 1)
        no("two of the NFT", fill(w, f, oracle = oracleBox(_, amount = 2L)), 1)
        yes("epoch 0", fill(w, f, oracle = oracleBox(_, epoch = 0)), 1)
        no("a negative epoch", fill(w, f, oracle = oracleBox(_, epoch = -1)), 1)
      }
    }
  }

  // ═══ THE GUARD ════════════════════════════════════════════════════════════

  for (kind <- kinds) property(s"$kind guard: a pool stays a pool under any operation") {
    withCtx { ctx =>
      val w = World(ctx, kind)
      val guard = SeriesShellSpec.openGuard(ctx, w.market, alwaysTrue(ctx))
      val before = w.pool(state = Seq(1L, 100L, 90L, 5L, 7L)).setContract(guard)
      def after(edit: UTXO => UTXO) = buildAt(ctx, w.h, Seq(at(op(inputAt(before, ctx, 0), alwaysTrue(ctx)), 4, 0),
        funding(ctx, w.runner, 9, slack, Seq(Token(stableToken, Long.MaxValue - 1L)))), Seq(edit(before)), w.runner.getAddress)
      def state(v: Long*): UTXO => UTXO = _.withRegNum(4, longsValue(v: _*))
      yes("unchanged", after(identity))
      yes("another loan's figures", after(state(1L, 1L, 1L, 0L, 0L)))
      no("a sixth figure", after(state(1L, 100L, 90L, 5L, 7L, 0L)))
      no("four figures", after(state(1L, 100L, 90L, 5L)))
      no("a negative slope", after(state(1L, 100L, 90L, -1L, 7L)))
      no("a loan with no face", after(state(1L, 0L, 90L, 5L, 7L)))
      no("a loan with no principal", after(state(1L, 100L, 0L, 5L, 7L)))
      no("another token for the slots'", after(p => p.setTokens(p.tokens.updated(1, Token(stableToken, p.tokens(1).amount)): _*)))
      if (w.erg) no("a token beside ERG", after(_.addToken(Token(stableToken, 5L))))
      else no("another token for its cash", after(p => p.setTokens(p.tokens.updated(2, Token(stableToken, 5L)): _*)))
      yes("a box minimum left", after(_.setValue(minBox)))
      no("one nanoERG less", after(_.setValue(minBox - 1L)))
    }
  }

  // ═══ SWEEP AND REFILL ═════════════════════════════════════════════════════

  for (kind <- kinds) property(s"$kind sweep: the pool knows its own slots and their vault, and moves for nothing less") {
    withCtx { ctx =>
      val w = World(ctx, kind)
      val p = w.lend(w.poolIn(), w.basicPrice)
      val pool = inputAt(p.pool.toUTXO.setContract(w.c.sweepSlots), ctx, 3)
      val vault = w.repay(p, maturity - 1)
      val gas = Seq(funding(ctx, w.runner, 9))
      def direct(slot: InputUTXO = p.slot, from: InputUTXO = vault) = w.sweep(pool, Seq(slot), Seq(from),
        p.slot.value - 2 * minFee + vault.value, if (w.erg) 0L else p.face, maturity, extras = gas)
      yes("beside a box with no tokens", direct())
      no("proceeds from a box that is no vault", direct(from = inputAt(vault.toUTXO.setContract(otherTree(ctx)), ctx, 5)))
      no("another series' slot", direct(slot = inputAt(p.slot.toUTXO.withRegNum(7, w.slotIds(id = otherBondAsset)), ctx, 6)))
      no("no slot at all", w.sweep(pool, Nil, Nil, 0L, 0L, maturity, extras = gas))
    }
  }

  property("refill: the slot tokens stay, one genuine oracle prices it, and only SigUSD is paid") {
    withCtx { ctx =>
      val w = World(ctx, TokenBond)
      def refill(currency: ErgoId = SigUSD, paid: Long = 1L, nft: Long = 1L, edit: UTXO => UTXO = identity) = {
        val pool = w.pool().setContract(w.c.refillErg)
        val box = pool.setTokens(pool.tokens.updated(2, Token(currency, w.seed)): _*)
        buildAt(ctx, w.h, Seq(at(inputAt(box, ctx, 0), 4, 0), funding(ctx, w.runner, 9)),
          Seq(edit(box.addValue(10000000L).setTokens(box.tokens.updated(2, Token(currency, w.seed - paid)): _*))), w.runner.getAddress,
          dataInputs = Seq(oracleBox(w.order(), amount = nft, nft = OracleNFT)))
      }
      yes("one cent for 0.01 ERG", refill())
      no("two of the NFT", refill(nft = 2L))
      no("a slot token taken", refill(edit = p => p.setTokens(p.tokens.updated(1, p.tokens(1) - 1L): _*)))
      no("a pool of another currency", refill(currency = stableToken))
    }
  }

  // ═══ THE SLOT ═════════════════════════════════════════════════════════════

  for (kind <- kinds) property(s"$kind slot refresh: from any input, with every register and the clock as they were, and only for a real slot") {
    withCtx { ctx =>
      val w = World(ctx, kind)
      val now = ctx.getHeight + 525601
      val face = if (w.erg) 1000000000L else 1000L
      val held = w.settled(Holding, face, 0L).setValue(fundingSlot + 10 * minBox).setTokens(Token(bondAsset, 1L), Token(markerId, 1L))
      val lot = w.settled(Auction, face, face / 2, w.h, defaultCollateral, nano = 30 * minBox)
      def renew(box: UTXO, edit: UTXO => UTXO = identity) = buildAt(ctx, now, Seq(funding(ctx, w.runner, 4), at(inputAt(box, ctx, 1), 9, 0)),
        Seq(edit(box.setCreationHeight(now))), w.runner.getAddress)
      Seq("holding" -> held, "auction" -> lot).foreach { case (name, box) => withClue(s"$name: ") {
        yes("the second input, renewed as the first output", renew(box), 1)
        for (r <- 4 to 6) no(s"R$r", renew(box, _.withRegNum(r, bytesValue(originOrderId))), 1)
        val terms = box.parseCollReg[Long](4).toSeq
        no("another start", renew(box, _.withRegNum(8, longsValue(terms.updated(9, terms(9) + 1L): _*))), 1)
        no("an unknown state", renew(box.withRegNum(9, byteValue(-1))), 1)
        no("a third state", renew(box.withRegNum(9, byteValue(3))), 1)
      } }
      no("two units of the bond", renew(held.setTokens(Token(bondAsset, 2L), Token(markerId, 1L))), 1)
    }
  }

  for (kind <- kinds) property(s"$kind slot pull: a settlement it knows, its terms unchanged and its own funding left") {
    withCtx { ctx =>
      val w = World(ctx, kind)
      val p = w.lend(w.poolIn(), w.basicPrice)
      val vault = w.repay(p, maturity - 1)
      def pull(from: InputUTXO = vault, slot: InputUTXO = p.slot, edit: UTXO => UTXO = identity) =
        w.pull(slot, from, edit(w.pulled(slot, from, auction = false, maturity)), maturity)
      yes("a repayment", pull())
      no("a settlement that is neither", pull(from = inputAt(vault.toUTXO.withRegNum(5, byteValue(2)), ctx, 5)))
      val terms = p.slot.parseCollReg[Long](4).toSeq
      for (i <- 10 to 13) no(s"R8($i) changed", pull(edit = _.withRegNum(8, longsValue(terms.updated(i, terms(i) + 1L): _*))))
      // A slot short of its funding, and a settlement worth less than the shortfall.
      def poor(nano: Long) = pull(inputAt(vault.toUTXO.setValue(minBox), ctx, 5), inputAt(p.slot.toUTXO.setValue(nano), ctx, 6))
      yes("a box minimum and the sweep's fee left", poor(minBox + w.terms(14) + w.terms(15) - minBox))
      no("one nanoERG less", poor(minBox + w.terms(14) + w.terms(15) - minBox - 1L))
    }
  }

  for (kind <- kinds) property(s"$kind slot release: a cash slot takes one path at a time, and an old lot never sells below the currency it holds") {
    withCtx { ctx =>
      val w = World(ctx, kind)
      val face = if (w.erg) 1000000000L else 1000L
      val cash = inputAt(w.settled(Cash, face, face), ctx, 2)
      val t = cash.parseCollReg[Long](4).toSeq
      val pool = w.poolIn(w.pool(state = Seq(1L, t.head, t(1), t(10), t(11))))
      def sweep(slot: InputUTXO) = w.sweep(pool, Seq(slot), Nil, slot.value - w.terms(15), if (w.erg) 0L else face, w.h)
      yes("swept", sweep(cash), 1)
      no("swept and refreshed at once", sweep(at(cash, 9, 0)), 1)

      val held = face / 2
      val lot = inputAt(w.settled(Auction, face, held, w.h, defaultCollateral), ctx, 1)
      // Expiry and fallback are over, and so are the 2160 blocks in which the last resort asks for more.
      def old(kept: Long) = w.sale(lot, w.h + 300 + 2200, kept, rule = None)
      yes("for what it holds", old(held))
      no("for one unit less", old(held - 1L))
    }
  }
}
