package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, UTXO}
import org.lithosprotocol.sigmafi.standard.{SeriesPoolCompiler, SeriesPoolContracts}

class SeriesPoolSlotSpec extends SeriesPoolSlotChecks(SeriesPoolContracts)

abstract class SeriesPoolSlotChecks(compiler: SeriesPoolCompiler) extends SeriesPoolSuite(compiler) {
  import BondSpecBase._
  import ZcStandardSpecBase.{SigUSD, scripts}

  protected case class Position(w: World, f: Flow, slot: InputUTXO, bond: InputUTXO, pool: InputUTXO) {
    val ctx = w.ctx
    val price = if (w.erg) f.data(1) else f.principal.tokens.head.amount
    val face = f.data.head

    def repay(height: Int = maturity - 1): InputUTXO = {
      val vault = repaidBox(f, bond).setCreationHeight(height)
      val returned = returnedBox(f, bond).setCreationHeight(height)
      output(accepts(f.owner, standardRepayTx(f, repayInput(bond), vault, returned, height)), 0)
    }

    def liquidate(height: Int = maturity, data: Seq[InputUTXO] = Nil): InputUTXO =
      output(accepts(w.runner, standardLiquidationTx(f, liquidationInput(f, bond), data,
        out = proceedsBox(f, bond).setCreationHeight(height), height = height)), 0)

    def pulled(vault: InputUTXO, auction: Boolean, height: Int = maturity): UTXO = {
      val t = slotData(w.basicTerms, face, price, if (auction) height else 0L)
      UTXO(w.p.slot, slot.value + vault.value - minFee, slot.tokens.last +: vault.tokens.tail,
        Seq(emptyBytes, emptyBytes, emptyBytes, slot.registers(3), t, ErgoValue.of(if (auction) 1.toByte else 2.toByte)),
        Some(height))
    }

    def pull(vault: InputUTXO, result: UTXO, extra: Seq[InputUTXO] = Nil,
             burn: Long = 3L, height: Int = maturity): UnsignedTransaction =
      buildAt(ctx, height, Seq(at(slot, 0, 0), vault) ++ extra, Seq(result), w.runner.getAddress,
        burn = Seq(Token(f.asset, burn)))

    def startEarlyAuction(height: Int): InputUTXO = {
      val oracle = oracleBox(f, price = if (w.erg) 100000000L else 2000000000L, created = height)
      val vault = liquidate(height, Seq(oracle))
      val auction = pulled(vault, auction = true, height = height + 1)
      output(accepts(w.runner, pull(vault, auction, height = height + 1)), 0)
    }

    // Halfway through the fallback from 90%, after the initial 200 blocks.
    def sellHalfway(lot: InputUTXO): InputUTXO = {
      val height = lot.parseCollReg[Long](4)(9).toInt + 250
      val recovery = face * 45 / 100
      val sold = lot.toUTXO.setValue(minFee + (if (w.erg) recovery else minBox))
        .setTokens((lot.tokens.head +: w.currency(recovery)): _*)
        .withRegNum(9, ErgoValue.of(2.toByte)).setCreationHeight(height)
      val buyer = funding(ctx, w.runner, 6, slack, w.currency(recovery))
      output(accepts(w.runner, buildAt(ctx, height, Seq(at(lot, 0, 0), buyer), Seq(sold), w.runner.getAddress)), 0)
    }

    def swept(value: Long, cash: Long): UTXO =
      w.credit(pool, value, cash, -1L, -face, -price).setCreationHeight(maturity)
  }

  private def position(w: World, collateral: Seq[Token] = defaultCollateral): Position = {
    val f = w.order(collateral = collateral)
    val pool = inputAt(w.pool(), w.ctx, 1)
    val tx = accepts(w.runner, w.fill(f, pool))
    Position(w, f, output(tx, 0), output(tx, 1), output(tx, 3))
  }

  for (kind <- kinds) {
    property(s"$kind mint through close: settle a loan and redeem the creator's fungible units") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val g = genesis(w)
        val mint = accepts(w.runner, g.tx())
        val units = output(mint, 0)
        val f = w.order()
        val fill = accepts(w.runner, w.fill(f, output(mint, 1)))
        val pos = Position(w, f, output(fill, 0), output(fill, 1), output(fill, 3))
        val vault = pos.repay()
        val next = pos.swept(vault.value + fundingSlot - 2 * minFee, pos.face)
        val swept = output(accepts(w.runner, w.sweep(pos.pool, Seq(pos.slot), next, Seq(vault))), 0)
        swept.tokens(1) shouldBe Token(g.input.tokens.head.id, Long.MaxValue)
        val fees = batchingFee + 2 * minFee
        val net = w.seed - pos.price + pos.face
        swept.value shouldBe (if (w.erg) minBox + net - fees else w.buffer - fees)
        swept.tokens.drop(2) shouldBe w.currency(net)

        val owner = lender(ctx)
        val burn = Seq(Token(g.input.id, issued), swept.tokens(1))
        val close = buildAt(ctx, maturity, Seq(op(swept, w.p.depositRedeem), units, funding(ctx, owner, 8)),
          Seq(UTXO(lenderTree(ctx), swept.value, w.currency(net))), owner.getAddress, burn = burn)
        val paid = output(accepts(owner, close), 0)
        paid.value shouldBe swept.value
        paid.tokens shouldBe w.currency(net)
      }
    }

    if (!continuous) property(s"$kind only the last sweep reopens deposits after early repayment and an oracle liquidation") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val h = w.h
        val g = genesis(w)
        val initial = output(accepts(w.runner, g.tx()), 1)
        val d = w.seed / 10
        val first = w.deposit(initial, d, d * w.scale, h - 1, (w.buffer - minBox) / 10)
        val funded = output(accepts(w.runner, first), 0)
        val supply = (w.seed + d) * w.scale
        def cash(b: InputUTXO) = if (w.erg) b.value - minBox else b.tokens(2).amount
        def subscribe(b: InputUTXO, when: Int, extra: Long = 0L) = {
          val units = (BigInt(d) * supply / cash(b)).toLong + extra
          val reserve = if (w.erg) 0L else ceilDiv(BigInt(b.value - minBox) * units, supply)
          w.deposit(b, d, units, when, reserve)
        }
        def lend(f: Flow, pool: InputUTXO): Position = {
          val tx = accepts(w.runner, w.fill(f, pool))
          Position(w, f, output(tx, 0), output(tx, 1), output(tx, 3))
        }
        val a = lend(w.order(), funded)
        val second = if (w.erg) w.order(collateral = Seq(Token(SigUSD, 2500L)), collateralValue = Parameters.OneErg)
          else w.order(price = 500L)
        val b = lend(moveFill(second, h + 1), a.pool)
        rejectsAtSigning(w.runner, subscribe(b.pool, h + 2))
        val repaid = a.repay(h + 2)
        val partial = w.credit(b.pool, repaid.value + fundingSlot - 2 * minFee, a.face, -1, -a.face, -a.price)
        val oneLeft = output(accepts(w.runner, w.sweep(b.pool, Seq(a.slot), partial, Seq(repaid), height = h + 3)), 0)
        oneLeft.parseCollReg[Long](0).toSeq shouldBe Seq(1L, b.face, b.price)
        rejectsAtSigning(w.runner, subscribe(oneLeft, h + 3))

        // The Bond, its vault and its auction can all advance without touching the guard.
        val lot = b.startEarlyAuction(h + 4)
        rejectsAtSigning(w.runner, subscribe(oneLeft, h + 6))
        val sold = b.sellHalfway(lot)
        val recovery = b.face * 45 / 100
        rejectsAtSigning(w.runner, subscribe(oneLeft, h + 255))
        val next = w.credit(oneLeft, sold.value - minFee, recovery, -1, -b.face, -b.price)
        val sweep = w.sweep(oneLeft, Seq(sold), next, height = h + 256)
        val reopened = output(accepts(w.runner, sweep), 0)
        reopened.parseCollReg[Long](0).toSeq shouldBe Seq(0L, 0L, 0L)
        cash(reopened) shouldBe cash(oneLeft) + recovery
        rejectsAtSigning(w.runner, subscribe(reopened, h + 257, extra = 1))
        rejectsAtSigning(w.runner, subscribe(reopened, w.basicTerms(6).toInt))
        val deposit = accepts(w.runner, subscribe(reopened, h + 257))
        output(deposit, 1).tokens shouldBe Seq(Token(g.input.id, (BigInt(d) * supply / cash(reopened)).toLong))
        val again = lend(moveFill(w.order(collateral = Nil), h + 258), output(deposit, 0))
        again.pool.parseCollReg[Long](0)(0) shouldBe 1L
      }
    }

    property(s"$kind signed fill to actual repayment: direct and async sweeps credit the same cash and ERG") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val pos = position(w)
        val vault = pos.repay()
        val ready = pos.pulled(vault, auction = false)
        val next = pos.swept(ready.value - minFee, pos.face)
        val direct = accepts(w.runner, w.sweep(pos.pool, Seq(pos.slot), next, Seq(vault)))
        val pulled = output(accepts(w.runner, pos.pull(vault, ready)), 0)
        val swept = accepts(w.runner, w.sweep(pos.pool, Seq(pulled), next))
        val credited = output(swept, 0)
        credited.value shouldBe output(direct, 0).value
        credited.tokens shouldBe output(direct, 0).tokens
        credited.tokens(1).amount shouldBe Long.MaxValue
        credited.parseCollReg[Long](0).toSeq shouldBe Seq(0L, 0L, 0L)
        rejectsAtSigning(w.runner, pos.pull(vault, ready.subValue(1L)))
        rejectsAtSigning(w.runner, pos.pull(vault, ready.withRegNum(4, bytesValue(lpId.getBytes))))
        rejectsAtSigning(w.runner, pos.pull(vault, ready.withRegNum(9, ErgoValue.of(1.toByte))))
        rejectsAtSigning(w.runner, pos.pull(vault, ready, burn = 2L))
        rejectsAtSigning(w.runner, w.sweep(pos.pool, Seq(pos.slot), next.subValue(1), Seq(vault)))
        rejectsAtSigning(w.runner, w.sweep(pos.pool, Seq(pulled), next.subValue(1)))
        if (!w.erg) rejectsAtSigning(w.runner, w.sweep(pos.pool, Seq(pulled), next.removeToken(SigUSD, 1)))
      }
    }

    property(s"$kind Extinguish and a two-unit impostor cannot replace the pinned vault on either pull") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val pos = position(w, Nil)
        val vault = pos.repay()
        val ready = pos.pulled(vault, auction = false)
        val next = pos.swept(ready.value - minFee, pos.face)
        val fake = inputAt(vault.toUTXO.setContract(Contract.SIGMA_TRUE), ctx, 5)
        accepts(w.runner, pos.pull(vault, ready))
        rejectsAtSigning(w.runner, pos.pull(fake, ready))
        rejectsAtSigning(w.runner, w.sweep(pos.pool, Seq(pos.slot), next, Seq(fake)))
        // This live bond itself accepts Extinguish with the borrower and the three-unit burn.
        val owner = funding(ctx, pos.f.owner, 8, slack, repaymentAssets(pos.f))
        val withUnit = inputAt(pos.f.unit.setContract(Contract.SIGMA_TRUE), ctx, 6)
        accepts(pos.f.owner, buildAt(ctx, maturity, Seq(pos.bond, owner, withUnit),
          Seq(UTXO(contractOf(pos.f.owner), minBox)), pos.f.owner.getAddress, burn = Seq(Token(pos.f.asset, 3L))))
        rejectsAtSigning(pos.f.owner, pos.pull(pos.bond, ready, Seq(owner)))
        rejectsAtSigning(pos.f.owner, w.sweep(pos.pool, Seq(pos.slot), next, Seq(pos.bond), Seq(owner)))
      }
    }

    property(s"$kind 30-token liquidation fits through auction, clears metadata and recovers the slot token") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val collateral = (1 to 31).map(i => Token(ErgoId.create(f"$i%02x" * 32), Long.MaxValue))
        val pos = position(w, collateral.take(30))
        rejectsAtSigning(w.runner, w.fill(w.order(collateral = collateral), inputAt(w.pool(), ctx, 1)))
        // After acquisition the standard still allows a token bond to append SigUSD once.
        if (!w.erg) {
          val extra = Token(SigUSD, 1L)
          val collateralized = accepts(pos.f.owner, recollateralizeTx(pos.f, pos.bond,
            pos.bond.toUTXO.addToken(extra), pos.f.height + recollateralizeWait, funds = Seq(extra)))
          val enlarged = pos.copy(bond = output(collateralized, 0))
          val settled = enlarged.liquidate()
          val pulled = output(accepts(w.runner, enlarged.pull(settled, enlarged.pulled(settled, auction = true))), 0)
          pulled.tokens.size shouldBe 32
          pulled.bytes.length should be <= 4096
          info(s"After adding SigUSD: bond ${enlarged.bond.bytes.length}, pulled ${pulled.bytes.length} bytes")
        }
        val vault = pos.liquidate()
        val auction = pos.pulled(vault, auction = true)
        val lot = output(accepts(w.runner, pos.pull(vault, auction)), 0)
        Seq(pos.slot, pos.bond, pos.pool, vault, lot).foreach { b =>
          b.bytes.length should be <= 4096
          b.value should be >= (360L * b.bytes.length)
        }
        info(s"$kind box bytes: slot ${pos.slot.bytes.length}, bond ${pos.bond.bytes.length}, " +
          s"pool ${pos.pool.bytes.length}, liquidation ${vault.bytes.length}, pulled ${lot.bytes.length}")
        rejectsAtSigning(w.runner, pos.pull(vault, auction.withRegNum(9, ErgoValue.of(2.toByte))))
        rejectsAtSigning(w.runner, pos.pull(vault, auction.removeToken(collateral.head.id, 1L)))
        def stamped(h: Int) = auction.withRegNum(8, slotData(w.basicTerms, pos.face, pos.price, h))
        accepts(w.runner, pos.pull(vault, stamped(maturity - 8)))
        rejectsAtSigning(w.runner, pos.pull(vault, stamped(maturity - 9)))
        rejectsAtSigning(w.runner, pos.pull(vault, stamped(maturity + 1)))
        val early = pos.swept(auction.value - minFee, 0L)
        rejectsAtSigning(w.runner, w.sweep(pos.pool, Seq(pos.slot), early, Seq(vault)))
        rejectsAtSigning(w.runner, w.sweep(pos.pool, Seq(lot), early))
        // Sold after expiry plus fallback. A worthless lot can then clear with no new cash.
        val sold = auction.setTokens(lot.tokens.head).withRegNum(9, ErgoValue.of(2.toByte))
          .setValue(if (w.erg) lot.value else minBox + minFee).setCreationHeight(maturity + 301)
        val buyer = funding(ctx, w.runner, 7)
        val sale = accepts(w.runner, buildAt(ctx, maturity + 301, Seq(at(lot, 0, 0), buyer),
          Seq(sold), w.runner.getAddress))
        val end = pos.swept(sold.value - minFee, 0L).setCreationHeight(maturity + 301)
        accepts(w.runner, w.sweep(pos.pool, Seq(output(sale, 0)), end, height = maturity + 301))
      }
    }

    property(s"$kind auctions: opening, linear fall, floor hold, fallback and excess to one raw unit") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val face = if (w.erg) 1000000000L else 1000L
        def sale(elapsed: Int, held: Long, paid: Long, keepLot: Boolean = false) = {
          val lot = w.ready(minFee + (if (w.erg) held else 2 * minBox), held, face, face / 2,
            1, w.h, tail = defaultCollateral)
          val result = w.ready(minFee + (if (w.erg) held + paid else minBox), held + paid, face, face / 2,
            start = w.h, tail = if (keepLot) defaultCollateral else Nil)
          val buyer = funding(ctx, w.runner, 2, slack, w.currency(2 * face))
          buildAt(ctx, w.h + elapsed, Seq(at(inputAt(lot, ctx, 1), 0, 0), buyer), Seq(result), w.runner.getAddress)
        }
        val held = face / 10
        Seq(0 -> 12000, 50 -> 10500, 100 -> 9000, 150 -> 9000, 200 -> 9000, 250 -> 4500)
          .foreach { case (elapsed, bps) =>
            val price = face * bps / 10000 - held
            accepts(w.runner, sale(elapsed, held, price))
            rejectsAtSigning(w.runner, sale(elapsed, held, price - 1))
          }
        accepts(w.runner, sale(300, held, 1))
        rejectsAtSigning(w.runner, sale(300, held, 0))
        accepts(w.runner, sale(301, held, 0))
        rejectsAtSigning(w.runner, sale(301, held, -1))
        rejectsAtSigning(w.runner, sale(301, held, 0, keepLot = true))
        accepts(w.runner, sale(50, face, face * 6 / 10))
        rejectsAtSigning(w.runner, sale(50, face, face * 6 / 10 - 1))
      }
    }

    property(s"$kind 12 repaid vaults sweep directly or beside cash slots at the same credit") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        val n = 12
        val face = if (w.erg) 100000000L else 100L
        val price = face * 9 / 10
        val pool = inputAt(w.pool(count = n, face = n * face, principal = n * price), ctx, 0)
        val value = batchingFee + (if (w.erg) face else minBox)
        val net = value + fundingSlot - 2 * minFee
        val next = w.credit(pool, n * net, n * face, -n, -n * face, -n * price)
        def batch(direct: Int, credit: UTXO) = {
          val assets = (1 to direct).map(i => ErgoId.create(f"$i%02x" * 32))
          val holding = assets.zipWithIndex.map { case (id, i) =>
            val slot = w.ready(fundingSlot, 0L, face, price, state = 0)
              .setTokens(Token(id, 1L), Token(markerId, 1L))
            inputAt(slot, ctx, i + 1)
          }
          val ready = (direct + 1 to n).map(i => inputAt(w.ready(net + minFee, face, face, price), ctx, i))
          val vaults = assets.zipWithIndex.map { case (id, i) =>
            inputAt(UTXO(scripts(ctx).vault, value, Token(id, 2L) +: w.currency(face),
              Seq(bytesValue(id.getBytes), ErgoValue.of(0.toByte))), ctx, n + i + 1)
          }
          w.sweep(pool, holding ++ ready, credit, vaults)
        }
        accepts(w.runner, batch(n, next))
        accepts(w.runner, batch(n / 2, next))
        rejectsAtSigning(w.runner, batch(n, next.subValue(1L)))
        if (!w.erg) rejectsAtSigning(w.runner, batch(n / 2, next.removeToken(SigUSD, 1L)))
      }
    }

    property(s"$kind 12-slot sweep: sum every payment once and reject foreign or unbacked accounting") {
      withCtx { ctx =>
        val w = World(ctx, kind)
        def batch(n: Int, lost: Long = 0L, wrong: Boolean = false) = {
          val pool = inputAt(w.pool(count = n, face = n * 100L, principal = n * 90L), ctx, 0)
          val slots = (1 to n).map(i => inputAt(w.ready(minBox + minFee, 100L, 100L, 90L), ctx, i))
          val next = w.credit(pool, n * minBox - lost, n * 100L, -n, -100L * n, -90L * n)
          w.sweep(pool, slots, if (wrong) next.withRegNum(4, longsValue(0L, 1L, 0L)) else next)
        }
        accepts(w.runner, batch(2))
        accepts(w.runner, batch(12))
        rejectsAtSigning(w.runner, batch(13))
        rejectsAtSigning(w.runner, batch(2, lost = 1))
        rejectsAtSigning(w.runner, batch(2, wrong = true))
        val pool = inputAt(w.pool(count = 1, face = 100L, principal = 90L), ctx, 0)
        val lookalike = w.ready(minBox + minFee, 100L, 100L, 90L, marker = secondCollateral)
        val next = w.credit(pool, minBox, 100L, -1, -100L, -90L)
        // Fund a missing marker separately so a false positive cannot come from the builder.
        val topUp = funding(ctx, w.runner, 4, slack, Seq(Token(markerId, 1L)))
        rejectsAtSigning(w.runner, w.sweep(pool, Seq(inputAt(lookalike, ctx, 2)), next, extras = Seq(topUp)))
        val foreign = w.ready(minBox + minFee, 100L, 100L, 90L).withRegNum(7, bytesValue(secondCollateral.getBytes))
        rejectsAtSigning(w.runner, w.sweep(pool, Seq(inputAt(foreign, ctx, 2)), next))
      }
    }
  }
}
