package org.lithosprotocol.sigmafi
package specs.app

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.app.CliError
import org.lithosprotocol.sigmafi.app.Protocol._
import org.lithosprotocol.sigmafi.mutations.{Token, UTXO}
import org.lithosprotocol.sigmafi.standard._
import org.scalatest.LoneElement._
import org.scalatest.propspec.AnyPropSpec

import scala.util.{Failure, Random, Success, Try}

/**
 * What a loan's own sale left over, sold in parts by share vaults and series through the CLI, at random; and the CLI's
 * prices for all three kinds of sale against the table every client shares.
 */
class BackupSaleAppSpec extends AnyPropSpec with SeriesAppSupport {
  private val nft = ErgoId.create("ab" * 32)
  private def eight(n: Long): Array[Byte] = java.nio.ByteBuffer.allocate(8).putLong(n).array
  /** A way to buy: some of it, by share or by amount, or all. */
  private def part(r: Random, m: Market, most: Long): String = r.nextInt(5) match {
    case 0 => ""
    case 1 => s" --pay ${Units.amount(1L + (r.nextDouble() * most).toLong, m).split(" ").head}"
    case _ => s" --percent ${BigDecimal(1 + r.nextInt(if (r.nextBoolean()) 9999 else 1500)) / 100}"
  }

  property("the CLI prices a loan's sale, a share vault's and a series' as the shared table does, row by row") {
    withCtx { ctx =>
      def box(regs: Seq[ErgoValue[_]], value: Long, tokens: Token*) = UTXO(protocol.contracts.vault, value, tokens, regs).toDummyInput(ctx)
      val unit = Token(ErgoId.create("a1" * 32), 2L)
      SalePrices.rows.foreach { r =>
        val (price, cost) = r.kind match {
          case "loan" =>
            val s = LoanSale(box(Nil, MinBox, unit), Market.Erg, r.repayment, r.start, 1000L, r.before, r.held, Array.emptyByteArray)
            (s.price(1000L + r.blocks), s.cost(1000L + r.blocks, r.after))
          case "shares" =>
            val v = StdShareVault(box(Nil, MinBox, unit), dutch = true, nft, 1L, 1L, 0L, Some(1.toByte),
              Seq(r.repayment, r.start, r.floor, r.halving, r.expiry, 100L, 1000L, r.before, r.held), Some(Array.emptyByteArray))
            val whole = v.price(1000L + r.blocks)
            (whole, SalePricing.cost(whole, 0L, r.before - r.after))
          case _ =>
            val s = SeriesSlot(box(Seq(bytesValue(eight(r.before)), bytesValue(eight(r.held))), MinBox, unit), Market.Erg, Array.emptyByteArray,
              Seq(r.repayment, 0L, 0L, 0L, r.start, r.floor, r.halving, r.expiry, r.fallback, 1000L), SeriesProtocol.Auctioning)
            s.left shouldBe r.before
            val whole = s.price(1000L + r.blocks)
            (whole, SalePricing.cost(whole, 0L, r.before - r.after))
        }
        withClue(r.line + ": ")((price, cost) shouldBe ((r.price, r.cost)))
      }
      SalePrices.rows.map(_.kind).distinct shouldBe Seq("loan", "shares", "pool")
    }
  }

  property("share vaults sell random lots at random terms and heights: every purchase signs, and the vault ends with its floor or the lot") {
    withCtx { ctx =>
      val random = new Random(31L)
      var (parts, whole, excess, kind) = (0, 0, 0, 0)
      for (run <- 1 to 80) {
        val w = funded(ctx)
        val (l, o) = (lender(ctx), other(ctx))
        val m = Market.withOracle(random.nextInt(2))
        val erg1 = m == Market.Erg
        val share = ErgoId.create(f"$run%064x")
        val repayment = if (erg1) erg("0.5") + random.nextInt(2000000000) else 10L + random.nextInt(50000)
        val (opening, floor) = (5000L + random.nextInt(20000), 1000L + random.nextInt(4000))
        val halving = 1L + random.nextInt(120)
        val expiry = halving + random.nextInt(200)
        // Short of the floor sells everything in parts; at it only what is thin sells, whole.
        val short = random.nextInt(4) > 0
        val target = BigInt(repayment) * floor / 10000
        val cash = (if (short) (target * random.nextInt(95) / 100).toLong else target.toLong + 1L + random.nextInt(1000)).max(if (erg1) erg("0.002") else 0L)
        val lot = Seq(Token(collateralToken, 1L + random.nextInt(400))) ++ (if (random.nextBoolean()) Seq(Token(nft, 1L)) else Nil)
        val lotErg = if (erg1) 0L else random.nextInt(100000000).toLong
        val threshold = if (random.nextBoolean()) 100L else Long.MaxValue
        val reallyShort = BigInt(cash) * 10000 < BigInt(repayment) * floor
        w.fund(l, erg("0.01"), Token(share, 1000L))
        val money = m.token.filter(_ => cash > 0L).map(Token(_, cash)).toSeq
        w.seed(UTXO(protocol.contracts.dutchVault, if (erg1) cash else MinBox + lotErg, Token(share, 1001L) +: random.shuffle(lot ++ money),
          Seq(bytesValue(ErgoId.create("cd" * 32).getBytes), longsValue(1000L, 1000L, erg("0.002")), ErgoValue.of((if (reallyShort) 1 else 4).toByte),
            longsValue(repayment, opening, floor, halving, expiry, threshold, w.now.toLong, SalePricing.Whole, cash), bytesValue(m.tokenBytes)), Some(w.h)))
        def vault: StdShareVault = w.as(o).shareVault(share).get
        withClue(s"run $run, $m, $repayment, $opening to $floor by $halving until $expiry, cash $cash, lot ${lot.map(_.amount)} and $lotErg, $threshold: ") {
          var steps = 0
          while (vault.auctionOpen && w.now + 1 < vault.claimableFrom && steps < 6) {
            steps += 1
            val (before, was) = (vault.held, vault.left)
            val line = if (vault.excess) "" else part(random, m, repayment)
            Try(w.cli(o, s"buy-lot $share$line")) match {
              case Success(_) if reallyShort =>
                parts += 1
                // Never under the floor's share of what was bought.
                val missing = BigInt(repayment) * opening - BigInt(cash) * 10000
                BigInt(vault.held - before) * SalePricing.Whole * 10000 * opening should be >= missing * floor * (was - vault.left)
              case Success(_) =>
                excess += 1
                vault.assets.filterNot(t => m.token.contains(t.id)).forall(_.amount >= threshold) shouldBe true
              case Failure(e: CliError) => e.message should include("at least 0.01%")
              case Failure(e) => throw e
            }
            w.at(w.now + random.nextInt(expiry.toInt / 2 + 1))
          }
          if (vault.auctionOpen) {
            kind += 1
            w.at(math.max(w.now.toLong, vault.claimableFrom).toInt)
          } else if (reallyShort) {
            whole += 1
            // Cash and parts together reach the floor.
            BigInt(vault.held) * 10000 should be >= BigInt(repayment) * floor
          }
          w.cli(l, s"claim-shares $share --amount ${1 + random.nextInt(900)}")
          w.cli(l, s"claim-shares $share")
          w.as(o).shareVault(share) shouldBe None
        }
      }
      info(s"$parts parts; $whole lots sold out, $excess excess auctions, $kind paid in kind")
      Seq(parts, whole, excess, kind).foreach(_ should be > 5)
    }
  }

  for (m <- Market.withOracle) property(s"$m series sell random leftovers in parts at any height, the last free if need be, and sweep all of it") {
    withCtx { ctx =>
      val random = new Random(32L)
      val s = Scene(m)
      var (parts, free) = (0, 0)
      for (run <- 1 to 14) {
        val w = funded(ctx)
        val (b, e, o) = (borrower(ctx), executor(ctx), other(ctx))
        val id = open(w, s)
        val face = Units.parse(if (s.erg) "5.25" else "525", m, "")
        val order = w.cli(b, s.order(5, if (s.erg) "5.25" else "525", if (s.erg) 1 else 600, w.pool(id).terms.maturity,
          "--auction-opening 300" + (if (s.erg) s" --collateral-token $SigUsd:1700" else "") + s" --collateral-token $collateralToken:${1 + random.nextInt(200)}")).head
        w.cli(e, s"lend-series $id --order ${order.id}")
        w.at(w.pool(id).terms.maturity.toInt)
        w.cli(e, s"liquidate ${w.loans(id).loneElement.state.asInstanceOf[LivePosition].bond.box.id}")
        if (random.nextBoolean()) w.cli(o, s"buy-lot ${order.id} --percent ${1 + random.nextInt(25)}")
        w.unsold(order.id)
        w.runBatch().map(_._1.split(" ").head) shouldBe Seq("pull-slot")
        def slot = w.loans(id).loneElement
        val (cash, end) = (slot.slot.heldAtStart, slot.slot.auctionEnd)
        withClue(s"run $run, cash $cash: ") {
          while (slot.state == AuctionPosition) {
            w.at(w.now + random.nextInt(70))
            val (before, was, price) = (slot.slot.held, slot.slot.left, slot.slot.price(w.now))
            val late = w.now >= end
            price == 0 shouldBe late
            Try(w.cli(o, s"buy-slot ${slot.slot.box.id}${if (late) "" else part(random, m, face)}")) match {
              case Success(_) =>
                parts += 1
                if (late) free += 1
                val left = if (slot.state == AuctionPosition) slot.slot.left else 0L
                BigInt(slot.slot.held - before) * SalePricing.Whole should be >= price * (was - left)
              case Failure(x: CliError) => x.message should include("at least 0.01%")
              case Failure(x) => throw x
            }
          }
          slot.state shouldBe CashPosition
          w.cli(e, s"sweep-series $id")
          w.pool(id).empty shouldBe true
        }
      }
      info(s"$parts parts, $free of them free")
      parts should be > 14
    }
  }
}
