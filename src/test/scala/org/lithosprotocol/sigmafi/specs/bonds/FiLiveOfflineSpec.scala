package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token}

/**
 * FiLive's six runs on the offline mock chain: the same flow code (FiLiveFlows), with the base trait's
 * test keys as the actors (Alice borrower, Bob lender, Charlie executor, David `other`, Erin `third`), a
 * mocked oracle pool box and stand-in wallet boxes. Every transaction of a run is signed in order, each
 * spending the outputs the previous ones signed, at pinned heights, through FiStandardSpecBase's `ok`, which
 * also applies the node's creation-height and 4096-byte rules; every control is refused through its `no`.
 * The ledger the runner prints is checked too: no SigUSD is created or lost across the actors, and the
 * nanoERG they lose together is exactly the miner fees.
 */
class FiLiveOfflineSpec extends AnyPropSpec with FiLiveFlows {
  import ZcStandardSpecBase._

  /** 0.5 USD per ERG. */
  private val price: Long = 2000000000L

  override protected def signAccepted(p: ErgoProver, t: Tx): SignedTransaction = ok(p, t)
  override protected def signRefused(built: => (Tx, ErgoProver)): Option[String] = {
    val (t, p) = built
    Some(first(no(p, t)))
  }

  private def setup(ctx: BlockchainContext): Int = {
    chain = ctx
    principalUnits = 100L
    val keys = Map("BORROWER" -> borrower(ctx), "LENDER" -> lender(ctx), "KEEPER" -> executor(ctx),
      "DAVID" -> other(ctx), "ERIN" -> third(ctx))
    actors = Roles.map { case (role, display) =>
      role -> Actor(role, display, role, 0, keys(role), keys(role).getAddress)
    }.toMap
    purse = actors.keys.map(_ -> Seq.empty[InputUTXO]).toMap
    standIns = Seq.empty
    failures = Seq.empty
    refusals = Seq.empty
    needs = Map.empty
    signedTxs = Seq.empty
    highest = 0
    ctx.getHeight
  }

  private def mockOracle(ctx: BlockchainContext, h: Int): () => InputUTXO = {
    val box = oracle(ctx, price, h)
    () => box
  }

  /** The run signed every step; the ledger balances; the controls named were all refused. */
  private def balanced(run: String, controls: Int): Unit = {
    failures shouldBe empty
    refusals.size shouldBe controls
    val n = needs(run)
    n.collect { case ((_, "SIGUSD"), (_, net)) => net }.sum shouldBe 0L
    n.collect { case ((_, "ERG"), (_, net)) => net }.sum shouldBe -signedInRun * txFee
    n.values.foreach { case (short, _) => short should be >= 0L }
  }

  private def net(run: String, tag: String, asset: String): Long = needs(run)((tag, asset))._2

  /** The signed transaction of `run` whose label starts with `label`. */
  private def built(run: String, label: String): Built = {
    val found = signedTxs.filter(b => b.run == run && b.label.startsWith(label))
    withClue(s"$run, $label: ")(found.size shouldBe 1)
    found.head
  }
  /** The first `n` bytes of the hash a box names in register `reg`. */
  private def named(b: InputUTXO, reg: Int): Seq[Byte] = b.parseCollReg[Byte](reg - 4).take(32).toSeq
  /** The expression in context variable `id` of an input, by its hash. */
  private def ran(b: InputUTXO, id: Int): Seq[Byte] = scorex.crypto.hash.Blake2b256.hash(
    b.ctxVars.find(_.getId == id.toByte).get.getValue.getValue.asInstanceOf[sigma.Coll[Byte]].toArray).toSeq

  property("cycle: order, direct fill, coupon 0 creating the pot, claim from the pot, coupon 1, breach, cure, repayment sweeping the pot, unit burn") {
    withCtx { ctx =>
      val h = setup(ctx)
      cycleRun(h, price, mockOracle(ctx, h))
      balanced("cycle", 3)
      signedInRun shouldBe 9
      // Coupon 0 claimed from the pot, coupon 1 swept into the settlement: both reach Bob.
      // Coupon 1 was paid ahead of its due height, and nothing accrues until then.
      net("cycle", "BOB", "SIGUSD") shouldBe 2L * couponOf(principalUnits)
      net("cycle", "ALICE", "SIGUSD") shouldBe -2L * couponOf(principalUnits)
      // Charlie's record transaction spends only the bond: he keeps the bounty less the miner fee.
      net("cycle", "CHARLIE", "ERG") shouldBe FiStandardSpecBase.RecordBounty - txFee
    }
  }

  property("liquidate: lend offer, order, fill from the offer, coupon 0, coupon 1 missed, liquidation sweeping the pot, unit burn, cancel") {
    withCtx { ctx =>
      val h = setup(ctx)
      liquidateRun(h, price)
      balanced("liquidate", 2)
      signedInRun shouldBe 7
      // Alice keeps the principal less coupon 0, which reaches Bob in the settlement.
      net("liquidate", "ALICE", "SIGUSD") shouldBe principalUnits - couponOf(principalUnits)
      // Bob also pays the batcher, out of the offer's capital; he ends with the collateral.
      net("liquidate", "BOB", "SIGUSD") shouldBe couponOf(principalUnits) - principalUnits - BatcherUsd
      // Charlie is paid 1 raw SigUSD for the fill, whose miner fee is his, and keeps the lender's reserve for the liquidation.
      net("liquidate", "CHARLIE", "SIGUSD") shouldBe BatcherUsd
      net("liquidate", "CHARLIE", "ERG") shouldBe batchingFee - 2L * txFee
      net("liquidate", "BOB", "ERG") should be > 0L
    }
  }

  property("shares: fill, share mint, transfers, coupon 0 collected from the pot, repayment sweeping the pot, pull with no wait, three claims") {
    withCtx { ctx =>
      val h = setup(ctx)
      sharesRun(h, price)
      balanced("shares", 1)
      signedInRun shouldBe 12
      // 108 raw SigUSD pulled (coupon 5, whole, + repayment 100 + 3 of interest: coupon 1 has run 16 of its 30 blocks
      // when the repayment is built for 5 blocks ahead): 32 to David, 21 to Erin, 55 to Bob.
      net("shares", "DAVID", "SIGUSD") shouldBe part(108L, 300L, 1000L)
      net("shares", "ERIN", "SIGUSD") shouldBe part(108L - 32L, 200L, 700L)
      net("shares", "BOB", "SIGUSD") shouldBe 108L - 32L - 21L - principalUnits
      net("shares", "CHARLIE", "SIGUSD") shouldBe 0L
      // Charlie keeps the mint fee and the pull fee, each less a miner fee, and pays the miner fee of the collect.
      net("shares", "CHARLIE", "ERG") shouldBe mintFee + pullFee - 3L * txFee
      // Before the collect he holds only the mint fee less a miner fee; its miner fee and change need the rest.
      needs("shares")(("CHARLIE", "ERG"))._1 shouldBe txFee + 2L * Parameters.MinChangeValue - (mintFee - txFee)
    }
  }

  property("sale: order, Erin fills, her priced ask, coupon 0 paid, Bob's offer, the match at clean + coupon + interest, early repayment, claim, cancel") {
    withCtx { ctx =>
      val h = setup(ctx)
      saleRun(h, price, mockOracle(ctx, h))
      balanced("sale", 2)
      signedInRun shouldBe 9
      // Erin is paid what she lent: a clean 94, the coupon of 5 in the pot, and 1 of interest.
      net("sale", "ERIN", "SIGUSD") shouldBe 0L
      // Bob gets back what he paid Erin and the batcher, the coupon, and 1 of interest of the next: 7 of its 240 blocks.
      net("sale", "BOB", "SIGUSD") shouldBe couponOf(principalUnits) + 1L
      net("sale", "CHARLIE", "SIGUSD") shouldBe BatcherUsd
      // The match releases 1000000 nanoERG for the box his raw SigUSD goes into; the miner fee is his.
      net("sale", "CHARLIE", "ERG") shouldBe 1000000L - txFee
      // The unit left the ZC priced ask under the accrued-interest pricing, and the offer ran the standard policy.
      val m = built("sale", "Charlie matches")
      val Seq(ask, offer) = m.inputs.take(2)
      ask.contract shouldBe marketOf(ctx, BondSpecBase.TokenBond).pricedAsk
      named(ask, 6) shouldBe mk(ctx).token.accruedAsk.hashedValueBytes.toSeq
      ran(ask, 2) shouldBe named(ask, 6)
      ask.parseCollReg[Long](1).head shouldBe 94L
      named(offer, 6) shouldBe mk(ctx).token.policy.hashedValueBytes.toSeq
      ran(offer, 1) shouldBe named(offer, 6)
    }
  }

  property("guard: an order cancelled, an order filled directly under the standard fill guard, early repayment with interest, unit burn") {
    withCtx { ctx =>
      val h = setup(ctx)
      guardRun(h, price, mockOracle(ctx, h))
      balanced("guard", 3)
      signedInRun shouldBe 6
      highest should be <= h + 10
      // One raw SigUSD of interest: 6 of the first 240 blocks of a coupon of 5.
      net("guard", "BOB", "SIGUSD") shouldBe 1L
      net("guard", "ALICE", "SIGUSD") shouldBe -1L
      // Bob gets the reserve back with the settlement: the run costs him the miner fees of the fill and the burn.
      net("guard", "BOB", "ERG") shouldBe -2L * txFee
      // The collateral and the expiry fee of both orders return to Alice, less the miner fees of her four transactions.
      net("guard", "ALICE", "ERG") shouldBe -4L * txFee
      val order = built("guard", "Bob fills").inputs.head
      named(order, 8) shouldBe mk(ctx).token.guard.hashedValueBytes.toSeq
      ran(order, 1) shouldBe named(order, 8)
    }
  }

  property("priced: a priced order cancelled, one filled from Bob's offer under the yield line, the fill guard and the collateral policy, early repayment, burn, cancel") {
    withCtx { ctx =>
      val h = setup(ctx)
      pricedRun(h, price, mockOracle(ctx, h))
      balanced("priced", 3)
      signedInRun shouldBe 8
      highest should be <= h + 14
      // The interest, less the batcher's 1 raw SigUSD that the repayment covers.
      net("priced", "BOB", "SIGUSD") shouldBe 1L
      net("priced", "ALICE", "SIGUSD") shouldBe -(1L + BatcherUsd)
      net("priced", "CHARLIE", "SIGUSD") shouldBe BatcherUsd
      val Seq(order, offer) = built("priced", "Charlie fills").inputs.take(2)
      order.contract shouldBe mk(ctx).token.pricedOrder
      val names = order.registers(4).getValue.asInstanceOf[sigma.Coll[sigma.Coll[Byte]]].toArray.toSeq.map(_.toArray.toSeq)
      names shouldBe Seq(mk(ctx).token.yieldOrder, mk(ctx).token.guard).map(_.hashedValueBytes.toSeq)
      Seq(ran(order, 2), ran(order, 1)) shouldBe names
      named(offer, 6) shouldBe mk(ctx).token.policy.hashedValueBytes.toSeq
      ran(offer, 1) shouldBe named(offer, 6)
    }
  }

  property("priced: the yield line's least principal stays within the runner's principal from the plan to the order's expiry") {
    withCtx { ctx =>
      val h = setup(ctx)
      for (units <- Seq(100L, 101L, 250L, 1000L, 60000L)) withClue(s"principal $units: ") {
        principalUnits = units
        val w = worldOf(h, h + 2000L, 15000L, coverPolicy(price, offeredRepayment), offeredRepayment, GuardedFirst)
        val line = lineFor(w, h)
        val asked = (h until h + 200).map { at =>
          val (rate, span) = FiStandardPricing.lineAt(line, at)
          FiStandardPricing.leastPrincipal(w.terms, rate, span, w.maturity - at)
        }
        asked.head shouldBe units
        asked shouldBe asked.sorted.reverse
      }
    }
  }

  property("submit mode's checkpoint search: the next open window, past the quiet zone, and none once a coupon is missed") {
    withCtx { ctx =>
      setup(ctx)
      val w = world(ctx)
      val unpaid = fiIn(w, fiBox(w))
      val one = fiIn(w, fiBox(w, paid = 1L))
      recordable(unpaid, w.start, 0) shouldBe Some((0L, w.due(0)))
      recordable(unpaid, w.due(0) + 3, 0) shouldBe Some((0L, w.due(0) + 3))
      // Coupon 0 unpaid: its quiet zone [due + grace / 2, due + grace) shuts checkpoint 0, and from due + grace it is missed.
      recordable(unpaid, w.due(0) + grace / 2, 0) shouldBe None
      // Coupon 0 paid: checkpoint 0's window runs to due + grace, then checkpoint 1 is next.
      recordable(one, w.due(0) + grace / 2, 0) shouldBe Some((0L, w.due(0) + grace / 2))
      recordable(one, w.due(0) + grace + 1, 0) shouldBe Some((1L, w.due(1) + 1))
      recordable(one, w.due(0) + grace - 2, 3) shouldBe Some((1L, w.due(1)))
      // A breach already recorded at checkpoint 1 leaves only later ones; with coupon 1 unpaid, none.
      recordable(fiIn(w, fiBox(w, paid = 2L, last = 1L)), w.due(0), 0) shouldBe Some((2L, w.due(2)))
      recordable(fiIn(w, fiBox(w, paid = 1L, last = 1L)), w.due(0), 0) shouldBe None
      // The lead keeps the record far enough before the next miss for a cure and a repayment.
      recordable(one, w.due(1) + grace / 2 - 5, 0, lead = grace / 2 + 6) shouldBe None
    }
  }

  property("submit mode's plan: a directory with nothing signed is planned from now; a started one keeps its plan, and is refused with another principal or other contracts") {
    withCtx { ctx =>
      val h = setup(ctx)
      val text = planText(h, price)
      planOf(started = false, Some(text), h + 210, price + 1L) shouldBe ((h + 210, price + 1L))
      planOf(started = true, Some(text), h + 210, price + 1L) shouldBe ((h, price))
      val other = text.dropRight(1) + (if (text.last == '0') "1" else "0")
      // Other contracts, and a directory whose params name none.
      Seq(other, s"$h $price 100").foreach { t =>
        intercept[IllegalArgumentException](planOf(started = true, Some(t), h, price)).getMessage should include("other contracts")
      }
      principalUnits = 200L
      intercept[IllegalArgumentException](planOf(started = true, Some(text), h, price)).getMessage should include("another principal")
    }
  }

  property("liquidate asks Alice for no SigUSD of her own: the repayment that is never sent needs none in her wallet") {
    withCtx { ctx =>
      val h = setup(ctx)
      liquidateRun(h, price)
      failures shouldBe empty
      standIns.filter(s => s.startsWith("ALICE") && s.contains("SigUSD")) shouldBe empty
      needs("liquidate")(("ALICE", "SIGUSD"))._1 shouldBe 0L
    }
  }

  property("each run signs from wallets holding exactly what its FINEED lines print, and stops if any of them is 1 nanoERG short") {
    withCtx { ctx =>
      def body(run: String, h: Int): Unit = runs(h, price, mockOracle(ctx, h)).find(_._1 == run).get._2()
      for (run <- Seq("cycle", "liquidate", "shares", "sale", "guard", "priced")) withClue(s"$run: ") {
        body(run, setup(ctx))
        val printed = needs(run)
        /** The run from one box per actor that needs any ERG, `short` funded 1 nanoERG below its line. */
        def funded(short: Option[String]): Unit = {
          val h = setup(ctx)
          actors.values.foreach { a =>
            val (erg, usd) = (printed((a.tag, "ERG"))._1, printed((a.tag, "SIGUSD"))._1)
            if (erg == 0L) usd shouldBe 0L
            else standIn(a, erg - (if (short.contains(a.tag)) 1L else 0L), if (usd > 0L) Seq(Token(SigUSD, usd)) else Nil, "the printed need")
          }
          allowStandIns = false
          try body(run, h) finally allowStandIns = true
        }
        funded(None)
        failures shouldBe empty
        needs(run) shouldBe printed
        printed.collect { case ((tag, "ERG"), (erg, _)) if erg > 0L => tag }.foreach { tag =>
          withClue(s"$tag 1 nanoERG short: ") {
            intercept[RuntimeException](funded(Some(tag))).getCause.getMessage should include("would need a stand-in box: ERG short")
          }
        }
      }
    }
  }

  property("all six runs in sequence on one purse, each planned from where the last ended, as FiLive signs them") {
    withCtx { ctx =>
      val h = setup(ctx)
      val tops = runs(h, price, mockOracle(ctx, h)).map { case (_, run) => run(); highest }
      failures shouldBe empty
      refusals.size shouldBe 14
      // Each run signs above everything the runs before it signed.
      tops shouldBe tops.sorted.distinct
      tops.head should be > h
      needs.keySet shouldBe Set("cycle", "liquidate", "shares", "sale", "guard", "priced")
    }
  }

  property("hashes: every FI contract compiles, and its tree (or expression) hash is printed for the deployer") {
    withCtx { ctx =>
      import org.bouncycastle.util.encoders.Hex
      val f = fi(ctx)
      val m = mk(ctx)
      val s = shares(ctx)
      def tree(c: org.lithosprotocol.sigmafi.mutations.Contract): String = c.hashedPropBytesHex
      def expr(c: org.lithosprotocol.sigmafi.mutations.Contract): String = Hex.toHexString(c.hashedValueBytes)
      val all = Seq(
        "Bond ERG" -> tree(f.ergBond), "Bond SigUSD" -> tree(f.tokenBond),
        "CouponVault" -> tree(f.couponVault),
        "Covenant ERG" -> expr(f.ergCovenant), "Covenant SigUSD" -> expr(f.tokenCovenant),
        "FillGuard ERG" -> expr(m.erg.guard), "FillGuard SigUSD" -> expr(m.token.guard),
        "CollateralPolicy ERG" -> expr(m.erg.policy), "CollateralPolicy SigUSD" -> expr(m.token.policy),
        "FractionalMint ERG" -> tree(s.ergMint), "FractionalMint SigUSD" -> tree(s.mint),
        "FractionalVault ERG" -> tree(s.ergVault), "FractionalVault SigUSD" -> tree(s.vault),
        "LendOffer ERG" -> tree(m.erg.offer), "LendOffer SigUSD" -> tree(m.token.offer),
        "Liquidation" -> expr(f.payout),
        "Order ERG" -> tree(m.erg.order), "Order SigUSD" -> tree(m.token.order),
        "PricedOrder ERG" -> tree(m.erg.pricedOrder), "PricedOrder SigUSD" -> tree(m.token.pricedOrder),
        "AccruedAsk_Pricing ERG" -> expr(m.erg.accruedAsk), "AccruedAsk_Pricing SigUSD" -> expr(m.token.accruedAsk),
        "YieldOrder_Pricing ERG" -> expr(m.erg.yieldOrder), "YieldOrder_Pricing SigUSD" -> expr(m.token.yieldOrder))
      all.foreach { case (name, hash) =>
        hash.length shouldBe 64
        println(s"FIHASHALL|$name=$hash")
      }
    }
  }
}
