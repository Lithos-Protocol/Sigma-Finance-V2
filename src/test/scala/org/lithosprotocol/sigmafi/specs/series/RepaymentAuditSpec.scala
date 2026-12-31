package org.lithosprotocol.sigmafi
package specs.series

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.specs.bonds.{BondSpecBase, ZcStandardSpecBase}
import org.lithosprotocol.sigmafi.standard.SalePricing
import sigma.{Coll, Colls}

import java.math.BigInteger

/**
 * Audit of the rules for unpaid loans (30 December 2026): a repayment stays its holder's whatever its sender writes beside it,
 * through every contract that collects one. And what a buyer can do to an auctioned share vault before it is filled.
 */
class RepaymentAuditSpec extends SeriesSuite {
  import BondSpecBase._
  import ZcStandardSpecBase.{SigUSD, exchange, scripts}

  private val share = ErgoId.create("5a" * 32)
  private val N = 1000L

  /** Registers a repayer may append after R5: every type a register holds, rules, real sale terms and as much as a box takes. */
  private def junk(ctx: BlockchainContext): Seq[(String, Seq[ErgoValue[_]])] = {
    val point = sigma.crypto.CryptoConstants.dlogGroup.generator
    val full = saleRegs(ctx, 700L, 60000L, ctx.getHeight.toLong, 0L, SigUSD.getBytes)
    Seq("nothing" -> Nil, "an Int" -> Seq(ErgoValue.of(7)), "a Long" -> Seq(ErgoValue.of(7L)), "a Byte" -> Seq(byteValue(1)),
      "a Short" -> Seq(ErgoValue.of(7.toShort)), "a Boolean" -> Seq(ErgoValue.of(true)), "a BigInt" -> Seq(ErgoValue.of(new BigInteger("7"))),
      "a group element" -> Seq(ErgoValue.of(sigma.data.CGroupElement(point))),
      "a SigmaProp" -> Seq(ErgoValue.of(sigma.data.TrivialProp.FalseProp: sigma.data.SigmaBoolean)),
      "Longs" -> Seq(longsValue(1L, 2L)), "texts" -> Seq(textsValue("a", "b")),
      "a pair" -> Seq(ErgoValue.pairOf(ErgoValue.of(1), ErgoValue.of(2L))),
      "tokens" -> Seq(org.lithosprotocol.sigmafi.app.Protocol.tokensValue(Seq(Token(SigUSD, 5L)))),
      "no bytes" -> Seq(emptyBytes), "a rule that never passes" -> Seq(bytesValue(neverTrue(ctx).hashedValueBytes)),
      "the sale rule alone" -> full.take(1), "a whole sale" -> full, "a sale and a last register" -> (full :+ longsValue(1L)),
      "a sale of the wrong type" -> Seq(full.head, ErgoValue.of(1), ErgoValue.of(1)),
      "three thousand bytes" -> Seq(bytesValue(Array.fill(1000)(1.toByte)), bytesValue(Array.fill(1000)(1.toByte)), bytesValue(Array.fill(1000)(1.toByte))))
  }

  for (kind <- kinds) property(s"$kind repaid: whatever is written from R6 on, the holder, both share vaults, a slot, a sweep and a refresh take it as it is") {
    withCtx { ctx =>
      val w = World(ctx, kind)
      val p = w.lend(w.poolIn(), w.basicPrice)
      val at = maturity - 1
      var tried = 0
      for ((name, more) <- junk(ctx)) withClue(s"$name: ") {
        val clean = repaidBox(p.f, p.bond).setCreationHeight(at)
        val box = clean.setRegs(clean.registers ++ more: _*).setValue(math.max(clean.value, 2 * minBox))
        val paid = accepts(p.f.owner, standardRepayTx(p.f, repayInput(p.bond), box, returnedBox(p.f, p.bond).setCreationHeight(at), at))
        val vault = output(paid, 0)
        vault.toUTXO.registers.size shouldBe 2 + more.size
        vault.bytes.length should be <= 4096

        // The holder, beside another settled bond, at once and with stray variables that a selling vault would read.
        val holder = lender(ctx)
        def claim(v: InputUTXO, burn: Long = 3L) = buildAt(ctx, at, Seq(v, funding(ctx, holder, 8, slack, Seq(Token(p.f.asset, 1L)))),
          Seq(UTXO(lenderTree(ctx), v.value, v.tokens.drop(1) ++ (if (burn < 3L) Seq(Token(p.f.asset, 3L - burn)) else Nil))), holder.getAddress, burn = Seq(Token(p.f.asset, burn)))
        accepts(holder, claim(vault))
        accepts(holder, claim(vault.withCtxVar(0.toByte, ErgoValue.of(0)).withCtxVar(8.toByte, liqVar(neverTrue(ctx)))))
        rejectsAtSigning(holder, claim(vault, burn = 2L))
        // Nobody buys from it, whatever rule it names or they bring.
        for (rule <- Seq(saleRule(ctx), alwaysTrue(ctx))) {
          val bare = UTXO(vault.toUTXO.contract, minBox, vault.tokens.take(1), vault.registers.take(2), Some(at))
          rejectsAtSigning(w.runner, buildAt(ctx, at, Seq(vault.withCtxVar(0.toByte, ErgoValue.of(0)).withCtxVar(3.toByte, ErgoValue.of(0L)).withCtxVar(8.toByte, liqVar(rule)),
            funding(ctx, w.runner, 9)), Seq(bare), w.runner.getAddress))
        }

        // Plain and auctioned shares.
        def shares(script: org.lithosprotocol.sigmafi.mutations.Contract, regs: Seq[ErgoValue[_]], after: Seq[ErgoValue[_]]): Unit = {
          val held = inputAt(UTXO(script, minBox + minFee, Seq(Token(share, N + 1L), Token(p.f.asset, 1L)), regs), ctx, 41)
          accepts(w.runner, buildAt(ctx, at, Seq(held.withCtxVar(0.toByte, ErgoValue.of(0)), vault),
            Seq(UTXO(script, held.value + vault.value - minFee, held.tokens.head +: vault.tokens.drop(1), after)), w.runner.getAddress, burn = Seq(Token(p.f.asset, 3L))))
        }
        val base = Seq(bytesValue(p.f.asset.getBytes), longsValue(N, N, minFee))
        shares(scripts(ctx).fractionalVault, base, base :+ byteValue(0))
        val auction = Seq(byteValue(0), longsValue(p.face, 11000L, 8000L, 60L, 180L, 100L, 0L), bytesValue(if (w.erg) Array.emptyByteArray else SigUSD.getBytes))
        shares(exchange(ctx).dutchVault, base ++ auction, base ++ auction)

        // The pool: straight from the vault, and through its slot.
        val direct = w.collect(p.pool, p, vault, at)
        w.state(direct).sum shouldBe 0L
        val ready = w.pulled(p.slot, vault, auction = false, at)
        accepts(w.runner, w.pull(p.slot, vault, ready, at))
        rejectsAtSigning(w.runner, w.pull(p.slot, vault, w.pulled(p.slot, vault, auction = true, at), at))

        // Two years on it is renewed without them.
        val late = at + 525601
        val next = vault.toUTXO.setRegs(vault.registers.take(2): _*).subValue(minBox).setCreationHeight(late)
        def renew(u: UTXO) = buildAt(ctx, late, Seq(vault.withCtxVar(9.toByte, ErgoValue.of(0)), funding(ctx, w.runner, 9)), Seq(u), w.runner.getAddress)
        accepts(w.runner, renew(next))
        if (more.nonEmpty) rejectsAtSigning(w.runner, renew(next.setRegs(vault.registers: _*)))
        tried += 1
      }
      info(s"$kind: $tried kinds of junk, each through eight ways to collect")
    }
  }

  property("repaid: the sender cannot move the money, the tag or the path, and a vault stamped as old as the loan is still the holder's") {
    withCtx { ctx =>
      for (kind <- kinds) withClue(s"$kind: ") {
        val w = World(ctx, kind)
        val p = w.lend(w.poolIn(), w.basicPrice)
        val at = maturity - 1
        val good = repaidBox(p.f, p.bond).setCreationHeight(at)
        def pay(u: UTXO) = standardRepayTx(p.f, repayInput(p.bond), u, returnedBox(p.f, p.bond).setCreationHeight(at), at)
        accepts(p.f.owner, pay(good))
        Seq[UTXO => UTXO](_.withRegNum(5, byteValue(1)), _.withRegNum(5, ErgoValue.of(0)), _.withRegNum(4, bytesValue(originOrderId)), _.setContract(otherTree(ctx)),
          _.subValue(1L), u => u.setRegs(u.registers.take(1): _*)).foreach(e => rejectsAtSigning(p.f.owner, pay(e(good))))
        // The bond does not pin a repayment's stamp. Ergo allows none older than the bond itself.
        val old = output(accepts(p.f.owner, pay(good.setCreationHeight(w.h))), 0)
        accepts(w.runner, w.pull(p.slot, old, w.pulled(p.slot, old, auction = false, at), at))
        accepts(w.runner, w.pull(p.slot, old, w.pulled(p.slot, old, auction = false, at + 5000), at + 5000))
        rejectsAtSigning(w.runner, w.pull(p.slot, old, w.pulled(p.slot, old, auction = true, at + 5000), at + 5000))
      }
    }
  }

  // ═══ THE SHARE VAULT'S TWO AUCTIONS ═══════════════════════════════════════

  for (kind <- kinds; (shares, threshold) <- Seq("Selective" -> 100L, "Dutch" -> Long.MaxValue)) property(s"$kind F3, $shares shares: a buyer who lifts the cash to the floor frees the rest of an auctioned lot from its own floor") {
    withCtx { ctx =>
      val erg = kind == ErgBond
      val currency = if (erg) None else Some(SigUSD)
      val unit = if (erg) 10000000L else 1L // R is 1,000 units
      val R = 1000L * unit
      val nft = Token(secondCollateral, 1L)
      val terms = Seq(R, 11000L, 8000L, 60L, 180L, threshold) // the client's defaults
      val began = 200000
      val at = began + 92
      def money(n: Long): Seq[Token] = if (erg) Nil else Seq(Token(SigUSD, n))
      val held = inputAt(UTXO(exchange(ctx).dutchVault, minBox + minFee, Seq(Token(share, N + 1L), Token(otherBondAsset, 1L)),
        Seq(bytesValue(otherBondAsset.getBytes), longsValue(N, N, minFee), byteValue(0), longsValue(terms :+ 0L: _*), bytesValue(if (erg) Array.emptyByteArray else SigUSD.getBytes))), ctx, 41)
      /** The loan's sale raised 79% of the repayment, and 28% of a lot with an NFT is left at 110%. */
      val nano = if (erg) minBox else 0L
      val sale = OnSaleVault(ctx, currency, R, nano = nano, tokens = Seq(Token(collateralToken, 100000L), nft), began = began, asset = otherBondAsset)
      val left = Whole * 28 / 100
      val sold = sale.copy(raised = 790L * unit - sale.c, left = left, tokens = Seq(Token(collateralToken, 28000L), nft))
      def pull(v: InputUTXO, state: Int, extra: Long = 0L) = {
        val value = held.value + v.value - minFee + extra
        val cash = if (erg) value else v.tokens.filter(_.id == SigUSD).map(_.amount).sum
        buildAt(ctx, at, Seq(held.withCtxVar(0.toByte, ErgoValue.of(0)), v.withCtxVar(8.toByte, liqVar(saleRule(ctx))), funding(ctx, executor(ctx), 9)),
          Seq(UTXO(held.toUTXO.contract, value, held.tokens.head +: v.tokens.drop(1), held.registers.take(2) ++ Seq(byteValue(state.toByte),
            longsValue(terms ++ Seq(at.toLong, Whole, cash): _*), held.registers(4)))), executor(ctx).getAddress, burn = Seq(Token(otherBondAsset, 3L)))
      }
      /** The least the contract takes for all it sells, at `t` blocks, and what the holders then have in cash. */
      def least(o: InputUTXO, t: Int, stays: Seq[Token]): (Long, Long) = {
        val had = if (erg) o.value else o.tokens.filter(_.id == SigUSD).map(_.amount).sum
        def passes(pay: Long) = scriptAllows(buildAt(ctx, at + t, Seq(o.withCtxVar(0.toByte, ErgoValue.of(0)), funding(ctx, executor(ctx), 9, 3 * slack, money(10000L))),
          Seq(UTXO(o.toUTXO.contract, if (erg) had + pay else minBox + (o.value - minBox), o.tokens.head +: (stays ++ money(had + pay)),
            o.registers.updated(2, byteValue(2)).updated(3, longsValue(o.parseCollReg[Long](3).toArray.toSeq.updated(7, 0L): _*)))), executor(ctx).getAddress), 0)
        var (no, yes) = (-1L, 2000L * unit)
        passes(yes) shouldBe true
        while (yes - no > 1L) { val mid = no + (yes - no) / 2; if (passes(mid)) yes = mid else no = mid }
        yes -> (had + yes)
      }
      // As things stand 79% is short of the 80% floor: the lot sells for its share of what is missing, and never under it.
      rejectsAtSigning(executor(ctx), pull(sold.in, 4))
      val honest = output(accepts(executor(ctx), pull(sold.in, 1)), 0)
      // A buyer takes 0.01% first and adds 1% of the repayment. In ERG the puller may simply add it.
      val more = 10L * unit
      val after = left - SalePricing.SmallestPart
      val lifted = sold.then(sold.ok(at, after, sold.next(at, after, more)), after)
      lifted.held shouldBe 800L * unit
      rejectsAtSigning(executor(ctx), pull(lifted.in, 1))
      val turned = output(accepts(executor(ctx), pull(lifted.in, 4)), 0)
      if (erg) accepts(executor(ctx), pull(sold.in, 4, more))
      // Selective shares now sell the NFT alone and hand out the rest. Both sell by a price with no floor.
      val rows = Seq(0, 33, 60, 120, 179).map { t =>
        val (a, holdersA) = least(honest, t, Nil)
        val (b, holdersB) = least(turned, t, if (threshold == 100L) Seq(lifted.in.tokens.find(_.id == collateralToken).get) else Nil)
        info(f"$kind, $shares, block $t%3d: floor auction asks ${BigDecimal(a) * 100 / R}%.1f%% for all, holders have ${BigDecimal(holdersA) * 100 / R}%.1f%%. " +
          f"Excess auction asks ${BigDecimal(b) * 100 / R}%.1f%% for ${if (threshold == 100L) "the NFT alone" else "all"}, holders have ${BigDecimal(holdersB) * 100 / R}%.1f%%")
        t -> (a, b)
      }.toMap
      rows(0)._2 should be > rows(0)._1
      rows(179)._1 should be >= 22L * R / 100
      rows(179)._2 should be <= 14L * R / 100
    }
  }
}
