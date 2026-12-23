package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.scalatest.propspec.AnyPropSpec
import org.lithosprotocol.sigmafi.mutations.{InputUTXO, Token, UTXO}

import scala.collection.JavaConverters._
import scala.util.{Failure, Success, Try}

/**
 * FiLive's submit mode (FiLiveFlows with `live` set) when it is late, stopped and started again, or overtaken by the
 * oracle, against a simulated node and with no real one. The node holds the unspent boxes and which transaction spent the
 * others, puts a transaction in a block `pace` blocks after it is sent, and refuses one that spends or shows a spent box.
 * It does not run the scripts again at the block's height: they are run when a transaction is signed, for the next block.
 * A process is one start of the runner: its wallets are the actors' unspent boxes, its state directory outlives it.
 */
class FiLiveLateSpec extends AnyPropSpec with FiLiveFlows {
  import BondSpecBase._
  import ZcStandardSpecBase._

  /** 0.5 USD per ERG. */
  private val price: Long = 2000000000L

  // ─── the node ─────────────────────────────────────────────────────────────

  private var submitting: Boolean = false
  private var clock: Int = 0
  private var pace: Int = 1
  private var unspentBoxes: Map[String, InputUTXO] = Map.empty
  private var spentIn: Map[String, String] = Map.empty
  /** The outputs of each transaction in a block, by its id. */
  private var made: Map[String, Seq[String]] = Map.empty
  private var pool: InputUTXO = _
  private var pools: Int = 0
  /** What the oracle's next boxes say, in percent of `price`. */
  private var rise: Long = 100L
  /** At this step, the next `misses` sends are overtaken: `overtake` runs, `lost` blocks pass, and it is in no block. */
  private var missStep: Int = 0
  private var misses: Int = 0
  private var lost: Int = 5
  private var overtake: SignedTransaction => Unit = (_ => ())
  /** Boxes the node gives no answer about, and how many times. */
  private var silent: Map[String, Int] = Map.empty

  /** The state directory: the transactions as JSON, and the step after which the process dies. */
  private var dir: Map[Int, String] = Map.empty
  /** The files set aside, oldest first, and the recorded way of the run. */
  private var asides: Map[Int, Seq[String]] = Map.empty
  private var way: Option[String] = None
  /** The step number of each transaction sent. */
  private var sends: Seq[Int] = Seq.empty
  private var dieAfter: Int = 0
  /** The step after whose saving, and before whose sending, the process dies. */
  private var dieUnsent: Int = 0
  private class Died extends RuntimeException("the process died")

  private def idOf(t: SignedTransaction): String = t.getId.replace("\"", "")
  private def newPool(): Unit = {
    if (pool != null) spentIn += pool.id.toString -> "the oracle's refresh"
    pools += 1
    pool = oracle(chain, price * rise / 100L, clock, epoch = pools, index = 200 + pools)
  }

  override protected def live: Boolean = submitting
  override protected def chainHeight(): Int = clock
  override protected def arrive(planned: Int): Int = if (!live) planned else { clock = math.max(clock, planned - 1); clock }
  override protected def isSaved(n: Int): Boolean = live && dir.contains(n)
  override protected def saved(n: Int): Option[SignedTransaction] = if (isSaved(n)) Some(chain.signedTxFromJson(dir(n))) else None
  override protected def keep(n: Int, signed: SignedTransaction): Unit = {
    dir += n -> signed.toJson(false)
    if (n == dieUnsent) throw new Died
  }
  override protected def drop(n: Int): Unit = { asides += n -> (dropped(n) :+ dir(n)); dir -= n }
  private def dropped(n: Int): Seq[String] = asides.getOrElse(n, Seq.empty)
  override protected def dead(n: Int): Seq[SignedTransaction] = if (live) dropped(n).map(chain.signedTxFromJson(_)) else Seq.empty
  override protected def restore(n: Int, k: Int): Unit = {
    val was = dropped(n)(k)
    if (dir.contains(n)) drop(n)
    asides += n -> dropped(n).patch(k, Nil, 1)
    dir += n -> was
  }
  override protected def path: Option[String] = if (live) way else None
  override protected def takePath(p: String): Unit = if (live) way = Some(p)
  override protected def unitAt(asset: ErgoId, a: Actor): Option[InputUTXO] =
    unspentBoxes.values.find(b => b.contract == a.tree && b.tokens.exists(_.id == asset))
  override protected def pause(millis: Long): Unit = ()
  private def answers(boxId: String): Boolean = silent.getOrElse(boxId, 0) == 0
  override protected def spentBy(boxId: String): Option[String] =
    if (answers(boxId)) spentIn.get(boxId) else { silent += boxId -> (silent(boxId) - 1); None }
  override protected def unspent(boxId: String): Boolean = answers(boxId) && unspentBoxes.contains(boxId)
  /** As FiLive's: a transaction read back from its JSON may compute another id than the one it was sent under. */
  override protected def sameOutputs(signed: SignedTransaction, other: String): Boolean = made.get(other).exists { theirs =>
    signed.getOutputsToSpend.asScala.toSeq.zipWithIndex.map { case (b, i) =>
      InputUTXO(b).toUTXO.setCreationHeight(b.getCreationHeight).toInput(chain, ErgoId.create(other), i.toShort).id.toString
    } == theirs
  }
  /** Puts a transaction in a block. */
  private def mine(signed: SignedTransaction): Unit = {
    val ins = signed.getSignedInputs.asScala.map(_.getId.toString)
    ins.foreach(i => spentIn += i -> idOf(signed))
    made += idOf(signed) -> signed.getOutputsToSpend.asScala.map(_.getId.toString).toSeq
    unspentBoxes = (unspentBoxes -- ins) ++ signed.getOutputsToSpend.asScala.map(o => o.getId.toString -> InputUTXO(o))
  }
  override protected def send(signed: SignedTransaction): Unit = {
    val ins = signed.getSignedInputs.asScala.map(_.getId.toString)
    ins.foreach(i => require(unspentBoxes.contains(i), s"input $i is not an unspent box"))
    shownBy(signed).foreach(d => require(!spentIn.contains(d), s"data input $d is spent"))
    if (step == missStep && misses > 0) { misses -= 1; overtake(signed); clock += lost }
    else {
      clock += pace
      sends :+= step
      mine(signed)
    }
  }
  override protected def land(signed: SignedTransaction, label: String): SignedTransaction = {
    val landed = super.land(signed, label)
    if (step == dieAfter) throw new Died
    landed
  }

  // ─── the runner around it ─────────────────────────────────────────────────

  private var planned: Int = 0

  /** A new chain and no wallets, for a run planned now. */
  private def begin(ctx: BlockchainContext, principal: Long = 100L): Unit = {
    chain = ctx
    principalUnits = principal
    val keys = Map("BORROWER" -> borrower(ctx), "LENDER" -> lender(ctx), "KEEPER" -> executor(ctx),
      "DAVID" -> other(ctx), "ERIN" -> third(ctx))
    actors = Roles.map { case (role, display) => role -> Actor(role, display, role, 0, keys(role), keys(role).getAddress) }.toMap
    submitting = false
    planned = ctx.getHeight
    clock = planned
    pace = 1
    unspentBoxes = Map.empty
    spentIn = Map.empty
    made = Map.empty
    pool = null
    rise = 100L
    newPool()
    dieUnsent = 0
    missStep = 0
    misses = 0
    lost = 5
    overtake = _ => newPool()
    silent = Map.empty
    dir = Map.empty
    asides = Map.empty
    way = None
    sends = Seq.empty
    fresh()
  }

  private def fresh(): Unit = {
    failures = Seq.empty
    refusals = Seq.empty
    standIns = Seq.empty
    signedTxs = Seq.empty
    closed = Map.empty
    nodeId = Map.empty
    highest = 0
    purse = actors.map { case (role, a) => role -> unspentBoxes.values.filter(_.contract == a.tree).toSeq.sortBy(_.id.toString) }
  }

  private def fund(tag: String, erg: Long, usd: Long): Unit = if (erg > 0L) {
    val a = actors.values.find(_.tag == tag).get
    val box = UTXO(a.tree, erg, if (usd > 0L) Seq(Token(SigUSD, usd)) else Nil)
      .toInput(chain, ErgoId.create("fa" * 32), unspentBoxes.size.toShort)
    unspentBoxes += box.id.toString -> box
  }
  private def rich(): Unit = actors.values.toSeq.sortBy(_.role).foreach(a => fund(a.tag, 1000L * oneErg, 100000L))

  private def body(run: String): Unit = runs(planned, price, () => pool).find(_._1 == run).get._2()

  /** Signs the run without sending, from stand-in boxes, and gives every wallet its FINEED and, if asked, its FISPARE figures. */
  private def fundExactly(run: String, withSpare: Boolean = true): Unit = {
    allowStandIns = true
    body(run)
    failures shouldBe empty
    actors.values.toSeq.sortBy(_.role).foreach { a =>
      def figure(asset: String): Long = needs(run)((a.tag, asset))._1 + (if (withSpare) spares(run).getOrElse((a.tag, asset), 0L) else 0L)
      fund(a.tag, figure("ERG"), figure("SIGUSD"))
    }
    fresh()
  }

  /** One start of the runner on the state directory, dying once step `until` is in a block. What stopped it, if anything. */
  private def process(run: String, until: Int = 0): Option[Throwable] = {
    fresh()
    dieAfter = until
    submitting = true
    allowStandIns = false
    try Try(body(run)) match {
      case Success(_) => None
      case Failure(e) => Some(e)
    } finally { submitting = false; allowStandIns = true; dieAfter = 0 }
  }
  private def dies(run: String, until: Int): Unit = process(run, until).get shouldBe a[Died]
  private def completes(run: String, steps: Int): Unit = {
    process(run).foreach(e => throw e)
    failures shouldBe empty
    closed shouldBe empty
    dir.keySet shouldBe (1 to steps).toSet
    contractBoxes shouldBe empty
  }

  /** The unspent boxes at a script of the runs: orders, the offer, the ask, the bond, the pot and the settlement. */
  private def contractBoxes: Seq[InputUTXO] = {
    val m = mk(chain).token
    val at = Seq(m.order, m.pricedOrder, m.offer, marketOf(chain, TokenBond).pricedAsk, fi(chain).tokenBond, fi(chain).couponVault, scripts(chain).vault)
    unspentBoxes.values.filter(b => at.contains(b.contract)).toSeq
  }
  private def tx(n: Int): SignedTransaction = chain.signedTxFromJson(dir(n))
  /** What the actor's boxes hold: nanoERG and raw SigUSD. */
  private def holds(a: Actor): (Long, Long) = {
    val own = unspentBoxes.values.filter(_.contract == a.tree).toSeq
    (own.map(_.value).sum, own.map(b => usdIn(b.tokens)).sum)
  }
  private def held(): Map[String, (Long, Long)] = actors.values.map(a => a.tag -> holds(a)).toMap

  // ─── late orders ──────────────────────────────────────────────────────────

  for ((run, early, steps) <- Seq(("guard", 1 to 2, 6), ("priced", 1 to 3, 8)); n <- early)
    property(s"$run: killed after step $n and started again 250 blocks later it stops with nothing new posted; 100 blocks later it completes") {
      withCtx { ctx =>
        begin(ctx)
        rich()
        dies(run, n)
        clock += 250
        val e = process(run).get
        Seq("nothing new was posted", "new state directory").foreach(x => e.getMessage should include(x))
        failures shouldBe empty
        // The first order was cancelled if it still was there; the second, and in `priced` the offer, was not posted.
        // The offer, once posted, is cancelled in the order's place.
        dir.keySet shouldBe (1 to (if (n == 3) 4 else 2)).toSet
        contractBoxes shouldBe empty

        begin(ctx)
        rich()
        dies(run, n)
        clock += 100
        completes(run, steps)
      }
    }

  // ─── interest while the run is late ───────────────────────────────────────

  for (run <- Seq("guard", "priced", "sale"); principal <- Seq(1000L, 10000L))
    property(s"$run at a principal of $principal completes at 5 blocks a transaction from wallets holding exactly the printed need and the printed spare") {
      withCtx { ctx =>
        begin(ctx, principal)
        fundExactly(run)
        spares(run)(("ALICE", "SIGUSD")) shouldBe 2L * couponOf(principal)
        lacking(run, purse) shouldBe empty
        pace = 5
        completes(run, Map("guard" -> 6, "priced" -> 8, "sale" -> 9)(run))
        // Without the spare Alice cannot pay the interest of the blocks the run took.
        begin(ctx, principal)
        fundExactly(run, withSpare = false)
        lacking(run, purse).count(_.startsWith("ALICE: SIGUSD short by")) shouldBe 1
        pace = 5
        process(run).get.getCause.getMessage should include("SigUSD short")
      }
    }

  property("a spare is printed for every run in which Alice repays early, and the preflight finds a wallet 1 raw SigUSD under it") {
    withCtx { ctx =>
      for (run <- Seq("cycle", "liquidate", "shares", "sale", "guard", "priced")) withClue(s"$run: ") {
        begin(ctx)
        body(run)
        // One coupon a period of 30 blocks; the covenant bonds' grace is a second period of 240.
        val spare = Map("liquidate" -> 0L, "shares" -> couponOf(principalUnits)).getOrElse(run, 2L * couponOf(principalUnits))
        spares(run).get(("ALICE", "SIGUSD")) shouldBe Some(spare).filter(_ > 0L)
        val need = needs(run)(("ALICE", "SIGUSD"))._1 + math.max(spare, couponOf(principalUnits))
        def wallets(usd: Long) = actors.keys.map(_ -> Seq(UTXO(alice.tree, 1000L * oneErg, Seq(Token(SigUSD, usd))).toInput(ctx, ErgoId.create(dummyTxId), 1.toShort))).toMap
        lacking(run, wallets(need)) shouldBe empty
        lacking(run, wallets(need - 1L)).size shouldBe (if (run == "liquidate") 0 else 1)
      }
    }
  }

  // ─── controls on a resumed run ────────────────────────────────────────────

  for ((run, fill, steps) <- Seq(("guard", 4, 6), ("priced", 5, 8)))
    property(s"$run: killed after its fill and started again 210 blocks later, it completes with no problem recorded") {
      withCtx { ctx =>
        begin(ctx)
        rich()
        dies(run, fill)
        clock += 210
        completes(run, steps)
      }
    }

  // ─── wallets on a resumed run ─────────────────────────────────────────────

  property("guard: stopped after its fill, priced run to its end on the same wallets, then guard resumed: no wallet box spent by the other run is used") {
    withCtx { ctx =>
      begin(ctx)
      rich()
      dies("guard", 4)
      val guard = dir
      dir = Map.empty
      process("priced") shouldBe None
      dir = guard
      completes("guard", 6)
    }
  }

  // ─── a data input spent before the step lands ─────────────────────────────

  for ((run, at, steps) <- Seq(("cycle", 6, 9), ("cycle", 7, 9), ("guard", 4, 6), ("priced", 5, 8), ("sale", 6, 9)))
    property(s"$run, step $at: overtaken by the oracle three times it is built again and the run completes; the fourth time it stops, and can be resumed") {
      withCtx { ctx =>
        begin(ctx)
        rich()
        missStep = at
        misses = 3
        completes(run, steps)
        misses shouldBe 0
        // What landed shows the last oracle box.
        shownBy(tx(at)) should contain(pool.id.toString)

        begin(ctx)
        rich()
        missStep = at
        misses = 4
        val stopped = process(run).get.getMessage
        misses shouldBe 0
        stopped should include("STOP. A box it shows was spent before it was in a block, 4 times in a row")
        // Every contract box left on chain is named.
        contractBoxes should not be empty
        contractBoxes.foreach(b => stopped should include(b.id.toString))
        dir.keySet shouldBe (1 until at).toSet
        completes(run, steps)
      }
    }

  property("a saved step whose oracle box was spent while the runner was down is built again from the new one") {
    withCtx { ctx =>
      begin(ctx)
      rich()
      dieUnsent = 4
      process("guard").get shouldBe a[Died]
      dieUnsent = 0
      val unsent = dir(4)
      newPool()
      completes("guard", 6)
      dir(4) should not be unsent
      shownBy(tx(4)) shouldBe Seq(pool.id.toString)
    }
  }

  property("cycle: a claim whose bond was spent by somebody else stops at once, since no newer box can be shown") {
    withCtx { ctx =>
      begin(ctx)
      rich()
      missStep = 4
      misses = 4
      overtake = t => shownBy(t).foreach { b => unspentBoxes -= b; spentIn += b -> "somebody's transaction" }
      val stopped = process("cycle").get.getMessage
      misses shouldBe 3
      stopped should include("there is no newer one to show")
      contractBoxes.foreach(b => stopped should include(b.id.toString))
    }
  }

  property("a step in a block is never dropped while the node gives no answer about its first input, though the oracle box it shows is spent") {
    withCtx { ctx =>
      begin(ctx)
      rich()
      dies("guard", 4)
      newPool()
      val fill = dir(4)
      silent = Map(tx(4).getSignedInputs.get(0).getId.toString -> 3)
      completes("guard", 6)
      silent.values.sum shouldBe 0
      dir(4) shouldBe fill
    }
  }

  // ─── the sale's match too late ────────────────────────────────────────────

  /** The sale closed itself: nothing of it is on chain, no unit is left, and the wallets moved by the closing transactions only. */
  private def closedSale(before: Map[String, (Long, Long)]): Unit = {
    failures shouldBe empty
    closed.keySet shouldBe Set("sale")
    dir.keySet shouldBe (1 to 9).toSet
    contractBoxes shouldBe empty
    actors.values.foreach(a => unspentBoxes.values.filter(_.contract == a.tree).forall(plain) shouldBe true)
    val net = held().map { case (tag, (e, u)) => tag -> ((e - before(tag)._1, u - before(tag)._2)) }
    val coupon = couponOf(principalUnits)
    // The settlement: the repayment, its interest and the coupon out of the pot.
    val interest = usdIn(InputUTXO(tx(7).getOutputsToSpend.get(0)).tokens) - offeredRepayment - coupon
    interest should (be >= 1L and be <= coupon)
    val gained = offeredRepayment - principalUnits + coupon + interest
    val floor = FiStandardSpecBase.PotFloor
    // Alice signs the order, the Pay and the repayment, and the pot's floor goes with it; Erin signs the fill, the listing, the
    // cancel and the burn; Bob the offer and its cancel.
    net("ALICE") shouldBe ((-3L * txFee - floor, -gained))
    net("ERIN") shouldBe ((-4L * txFee + floor, gained))
    net("BOB") shouldBe ((-2L * txFee, 0L))
    net("CHARLIE") shouldBe ((0L, 0L))
    net("DAVID") shouldBe ((0L, 0L))
  }

  for ((principal, last) <- Seq(100L -> 49, 1000L -> 44, 10000L -> 41))
    property(s"sale at a principal of $principal: the match is built up to $last blocks after the start; one block later the run closes instead, from exactly the printed wallets") {
      withCtx { ctx =>
        for (late <- Seq(false, true)) {
          begin(ctx, principal)
          fundExactly("sale")
          val before = held()
          dies("sale", 5)
          clock = startOf(InputUTXO(tx(2).getOutputsToSpend.get(1))) + last + (if (late) 1 else 0)
          if (late) {
            process("sale") shouldBe None
            closedSale(before)
          } else completes("sale", 9)
        }
      }
    }

  property("sale: a match overtaken by the oracle until its window has passed is dropped, and the run closes") {
    withCtx { ctx =>
      begin(ctx)
      fundExactly("sale")
      val before = held()
      missStep = 6
      misses = 1
      lost = 45
      process("sale") shouldBe None
      misses shouldBe 0
      closedSale(before)
    }
  }

  property("sale: a closing run killed after any of its steps goes on closing when it is started again") {
    withCtx { ctx =>
      for (n <- 6 to 9) withClue(s"killed after step $n: ") {
        begin(ctx)
        fundExactly("sale")
        val before = held()
        dies("sale", 5)
        clock += 60
        dies("sale", n)
        clock += 20
        process("sale") shouldBe None
        closedSale(before)
      }
    }
  }

  // ─── an order too late for its schedule, or saved and never sent ──────────

  for (late <- Seq(80, 99, 150))
    property(s"liquidate: killed after Bob's offer and started again $late blocks after the plan, it " +
      (if (late == 80) "completes" else "posts no order, cancels the offer and stops, on every start")) {
      withCtx { ctx =>
        begin(ctx)
        rich()
        val before = held()
        dies("liquidate", 1)
        clock = planned + late
        if (late == 80) completes("liquidate", 7)
        else for (_ <- 1 to 2) {
          process("liquidate").get.getMessage should (include("nothing new was posted") and include("was cancelled") and include("new state directory"))
          failures shouldBe empty
          sends shouldBe Seq(1, 2)
          contractBoxes shouldBe empty
          held() shouldBe before.updated("BOB", (before("BOB")._1 - 2L * txFee, before("BOB")._2))
        }
      }
    }

  property("the last start of the runner's schedule is the last one the order contract takes") {
    withCtx { ctx =>
      begin(ctx)
      rich()
      dies("liquidate", 2)
      val last = FiStandardPricing.lastStart(InputUTXO(tx(2).getOutputsToSpend.get(0)).parseCollReg[Long](0).toSeq).toInt
      last shouldBe planned + 99
      clock = last + 1
      process("liquidate").get.getMessage should include("stopped at: Charlie fills")
      clock = last
      completes("liquidate", 7)
    }
  }

  for ((run, n) <- Seq("cycle" -> 1, "guard" -> 3, "priced" -> 4, "liquidate" -> 2))
    property(s"$run: its order saved at step $n and never sent is not sent 250 blocks later: its file is set aside and the run stops") {
      withCtx { ctx =>
        begin(ctx)
        rich()
        dieUnsent = n
        process(run).get shouldBe a[Died]
        dieUnsent = 0
        val order = dir(n)
        val offered = run == "priced" || run == "liquidate"
        clock += 250
        for (_ <- 1 to 2) {
          process(run).get.getMessage should include("nothing new was posted")
          asides shouldBe Map(n -> Seq(order))
          // Only the cancel of Bob's offer is sent in its place.
          sends shouldBe (if (offered) 1 to n else 1 until n)
          dir.keySet shouldBe sends.toSet
          dir.values should not contain order
          contractBoxes shouldBe empty
        }
      }
    }

  property("too late for the order, and Bob's offer already spent or impossible to cancel: the message says which") {
    withCtx { ctx =>
      begin(ctx)
      rich()
      dies("liquidate", 1)
      clock += 150
      strangerTakes(boxAt(mk(ctx).token.offer))
      process("liquidate").get.getMessage should include("was already spent by another transaction")
      sends shouldBe Seq(1)

      begin(ctx)
      rich()
      dies("liquidate", 1)
      clock += 150
      val offer = boxAt(mk(ctx).token.offer)
      unspentBoxes = unspentBoxes.filterNot(_._2.contract == bob.tree)
      silent = tx(1).getOutputsToSpend.asScala.map(_.getId.toString -> 1000).toMap
      process("liquidate").get.getMessage should (include("Left on chain") and include(offer.id.toString))
    }
  }

  // ─── boxes other people spend ─────────────────────────────────────────────

  private def boxAt(c: org.lithosprotocol.sigmafi.mutations.Contract): InputUTXO = {
    val found = contractBoxes.filter(_.contract == c)
    found.size shouldBe 1
    found.head
  }
  /** Somebody else's transaction spends `box` and makes `outs`. */
  private def strangerTakes(box: InputUTXO, outs: UTXO*): Unit = {
    unspentBoxes -= box.id.toString
    spentIn += box.id.toString -> "ab" * 32
    outs.zipWithIndex.foreach { case (o, i) =>
      val b = o.setCreationHeight(clock).toInput(chain, ErgoId.create("ab" * 32), i.toShort)
      unspentBoxes += b.id.toString -> b
    }
    made += "ab" * 32 -> outs.indices.map(i => s"output $i")
  }
  private def theAsk: InputUTXO = boxAt(marketOf(chain, TokenBond).pricedAsk)
  private def theOffer: InputUTXO = boxAt(mk(chain).token.offer)
  private val paidToErin: Long = 107L
  private def buyAsk(): Unit = {
    val ask = theAsk
    strangerTakes(ask, UTXO(erin.tree, minBox, Seq(Token(SigUSD, paidToErin))), UTXO(Contracts.stranger, minBox, ask.tokens))
  }
  private def refundAsk(): Unit = { val ask = theAsk; strangerTakes(ask, cancelRefund(ask, erin.tree)) }
  private object Contracts { val stranger = org.lithosprotocol.sigmafi.mutations.Contract.SIGMA_TRUE }

  /**
   * The sale ended after somebody else spent the ask: the bond, the pot and Bob's offer are spent, and each wallet moved as
   * the way it went says. `bobsCancel`: Bob took his offer back himself.
   */
  private def endedSale(before: Map[String, (Long, Long)], sold: Boolean, bobsCancel: Boolean = true): Unit = {
    failures shouldBe empty
    closed.keySet shouldBe Set("sale")
    closed("sale") should include(if (sold) "sold to a third party" else "refunded the ask to Erin")
    dir.keySet shouldBe (1 to (if (sold) 6 else 7) + (if (bobsCancel) 1 else 0)).toSet
    val settlement = InputUTXO(tx(6).getOutputsToSpend.get(0))
    settlement.contract shouldBe scripts(chain).vault
    contractBoxes.map(_.contract) shouldBe (if (sold) Seq(settlement.contract) else Nil)
    val net = held().map { case (tag, (e, u)) => tag -> ((e - before(tag)._1, u - before(tag)._2)) }
    val floor = FiStandardSpecBase.PotFloor
    val repaid = usdIn(settlement.tokens)
    repaid should be > offeredRepayment + couponOf(principalUnits)
    net("ALICE") shouldBe ((-3L * txFee - floor, principalUnits - repaid))
    // Erin signs the fill and the listing, and burns the units only if she has the unit; the settlement's nanoERG are the
    // lender's reserve and box she put in at the fill, and the pot's floor.
    net("ERIN") shouldBe (if (sold) (-2L * txFee + floor - settlement.value, paidToErin - principalUnits)
      else (-3L * txFee + floor, repaid - principalUnits))
    if (bobsCancel) net("BOB") shouldBe ((-2L * txFee, 0L))
    net("CHARLIE") shouldBe ((0L, 0L))
    net("DAVID") shouldBe ((0L, 0L))
  }

  for ((name, wait, sold) <- Seq(("bought by somebody else while Erin's cancel is on its way", 60, true),
      ("bought by somebody else while Charlie's match is on its way", 0, true),
      ("refunded to Erin by somebody else after its expiry", 400, false)); before <- Seq(true, false))
    property(s"sale: the ask $name" + (if (before) ", seen before the step is built" else "") + ": the run closes, from exactly the printed wallets, killed after any step") {
      withCtx { ctx =>
        for (kill <- 5 to 8) withClue(s"killed after step $kill: ") {
          begin(ctx)
          fundExactly("sale")
          val wallets = held()
          dies("sale", 5)
          clock += wait
          def spend(): Unit = if (sold) buyAsk() else refundAsk()
          if (before) spend() else {
            missStep = 6
            misses = 1
            lost = 1
            overtake = _ => spend()
          }
          if (kill > 5) process("sale", kill)
          process("sale") shouldBe None
          misses shouldBe 0
          endedSale(wallets, sold)
          // Nothing more is sent, or stopped at, by one more start.
          val done = sends
          process("sale") shouldBe None
          sends shouldBe done
        }
      }
    }

  property("sale: the ask bought by somebody else and Bob's offer spent too: the run closes without a cancel") {
    withCtx { ctx =>
      begin(ctx)
      rich()
      val wallets = held()
      dies("sale", 5)
      clock += 60
      buyAsk()
      strangerTakes(theOffer)
      process("sale") shouldBe None
      endedSale(wallets, sold = true, bobsCancel = false)
    }
  }

  property("sale: Bob's offer spent by somebody else before the match: there is no match, and the run closes") {
    withCtx { ctx =>
      begin(ctx)
      rich()
      dies("sale", 5)
      strangerTakes(theOffer)
      process("sale") shouldBe None
      closed.keySet shouldBe Set("sale")
      dir.keySet shouldBe (1 to 8).toSet
      contractBoxes shouldBe empty
    }
  }

  for ((run, last) <- Seq("sale" -> 9, "priced" -> 8, "liquidate" -> 7); onTheWay <- Seq(false, true))
    property(s"$run: what is left of Bob's offer spent by somebody else before his cancel is " + (if (onTheWay) "in a block" else "built") + ": the run completes with a note") {
      withCtx { ctx =>
        begin(ctx)
        rich()
        dies(run, last - 1)
        val before = held()
        if (onTheWay) { missStep = last; misses = 1; overtake = _ => strangerTakes(theOffer) } else strangerTakes(theOffer)
        completes(run, last - 1)
        misses shouldBe 0
        held() shouldBe before
        completes(run, last - 1)
      }
    }

  // ─── a transaction set aside that lands after all ─────────────────────────

  for ((run, at, steps) <- Seq(("cycle", 6, 9), ("cycle", 7, 9), ("guard", 4, 6), ("priced", 5, 8), ("sale", 6, 9)); down <- Seq(false, true))
    property(s"$run, step $at: set aside for a spent oracle box, it lands " + (if (down) "while the runner is down" else "while the one built in its place is on its way") +
      ": its file is put back and the run completes") {
      withCtx { ctx =>
        begin(ctx)
        rich()
        var original: SignedTransaction = null
        missStep = at
        misses = if (down) 4 else 2
        overtake = t => if (original == null) { original = t; newPool() } else if (down) newPool() else mine(original)
        if (down) {
          process(run).get.getMessage should include("STOP")
          mine(original)
          // Far too late to build the step again.
          if (run != "cycle") clock += 210
        }
        completes(run, steps)
        misses shouldBe 0
        idOf(tx(at)) shouldBe idOf(chain.signedTxFromJson(original.toJson(false)))
        dropped(at).size shouldBe (if (down) 3 else 1)
      }
    }

  property("sale: a match set aside lands while Erin's cancel is on its way: the sale is made, and the run completes") {
    withCtx { ctx =>
      for (kill <- Seq(0, 6)) {
        begin(ctx)
        rich()
        var original: SignedTransaction = null
        missStep = 6
        misses = 2
        lost = 45
        overtake = t => if (original == null) { original = t; newPool() } else mine(original)
        if (kill > 0) dies("sale", kill)
        completes("sale", 9)
        idOf(tx(6)) shouldBe idOf(chain.signedTxFromJson(original.toJson(false)))
      }
    }
  }

  // ─── the node's silence, and moving amounts ───────────────────────────────

  property("one missing answer about a wallet box another run has spent does not put it back in the wallet") {
    withCtx { ctx =>
      begin(ctx)
      rich()
      dies("guard", 4)
      val guard = dir
      dir = Map.empty
      process("priced") shouldBe None
      dir = guard
      // Step 4 is where the process dies, before its outputs are looked at.
      val spent = (1 to 3).flatMap(n => tx(n).getOutputsToSpend.asScala).map(_.getId.toString)
        .filter(i => spentIn.contains(i) && !(1 to 4).exists(n => tx(n).getSignedInputs.asScala.exists(_.getId.toString == i)))
      spent should not be empty
      silent = spent.map(_ -> 1).toMap
      process("guard", 4).get shouldBe a[Died]
      silent.values.sum shouldBe 0
      purse.values.flatten.map(_.id.toString).toSet.intersect(spent.toSet) shouldBe empty
      completes("guard", 6)
    }
  }

  property("cycle: the oracle price 10% up before the cure: it completes from exactly the printed need and spare, and not from the need alone") {
    withCtx { ctx =>
      for (withSpare <- Seq(true, false)) {
        begin(ctx)
        fundExactly("cycle", withSpare)
        dies("cycle", 6)
        rise = 110L
        newPool()
        if (withSpare) completes("cycle", 9)
        else process("cycle").get.getCause.getMessage should include("ERG short")
      }
    }
  }

  for ((run, bondStep, killed, steps) <- Seq(("guard", 4, 4, 6), ("sale", 2, 6, 9)))
    property(s"$run at a principal of 1000 repays 470 blocks after the start from exactly the printed wallets") {
      withCtx { ctx =>
        begin(ctx, 1000L)
        fundExactly(run)
        spareUntil(run) - planned should be >= 470
        dies(run, killed)
        clock = startOf(InputUTXO(tx(bondStep).getOutputsToSpend.get(1))) + 470
        completes(run, steps)
      }
    }
}
