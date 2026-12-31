package org.lithosprotocol.sigmafi
package specs.app

import org.lithosprotocol.sigmafi.app._
import org.lithosprotocol.sigmafi.livetest._
import org.lithosprotocol.sigmafi.mutations.Token
import org.lithosprotocol.sigmafi.standard._
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec

import scala.util.Try

/** The series live test, offline: its shape, then every step run and signed over the in-memory chain, in order. */
class SeriesLivePlanSpec extends AnyPropSpec with SeriesAppSupport with Matchers {
  private val script = new SeriesLivePlan(sigUsd = true, renew = true)
  private val plan = script.steps
  private val byId = plan.map(s => s.id -> s).toMap
  private def deps(s: Step): Seq[String] = if (s.last) plan.filterNot(_.last).map(_.id) else (s.after ++ s.settled).distinct
  private lazy val closures: Map[String, Set[String]] = {
    val memo = scala.collection.mutable.Map.empty[String, Set[String]]
    def of(id: String): Set[String] = memo.getOrElseUpdate(id, deps(byId(id)).flatMap(d => of(d) + d).toSet)
    plan.foreach(s => of(s.id))
    memo.toMap
  }

  property("the plan is well formed: known steps, no unordered rebinding, every variable found, every step explained") {
    plan.map(_.id).distinct.size shouldBe plan.size
    plan.foreach { s =>
      withClue(s"${s.id}: ") {
        deps(s).foreach(d => byId.keySet should contain(d))
        s.about should not be empty
        s.about.length should be <= 320
        val found = closures(s.id).flatMap(d => byId(d).binds.map(_.name) ++ (if (byId(d).kind == Kind.Setup) script.setupVars else Nil)) ++ s.binds.map(_.name)
        s.reads.foreach(n => found should contain(n))
        if (s.kind == Kind.Tx) LivePlan.placeholders(s.command).foreach { n =>
          val binders = plan.filter(_.binds.exists(_.name == n)).filter(_.id != s.id)
          binders.filterNot(b => closures(s.id)(b.id)).foreach(b => closures(b.id) should contain(s.id))
        }
      }
    }
    // One pool transaction at a time: any two that move the same pool are ordered.
    for (name <- Seq("poolP", "poolQ", "poolU", "poolN", "poolO")) {
      val moves = plan.filter(_.binds.exists(_.name == name))
      for (a <- moves; b <- moves if a.id < b.id) withClue(s"$name by ${a.id} and ${b.id}: ")(
        (closures(a.id)(b.id) || closures(b.id)(a.id)) shouldBe true)
    }
    val without = new SeriesLivePlan(sigUsd = false).steps
    without.exists(_.id.startsWith("U")) shouldBe false
    def run(steps: Seq[Step]) = steps.filter(_.command.nonEmpty).map(_.command.split(" ").head).toSet
    (SeriesCommands.Commands -- run(plan)) shouldBe empty
    // Only a SigUSD series needs refilling, and an ERG one takes nothing but SigUSD that a slot could auction.
    (SeriesCommands.Commands -- run(without)) shouldBe Set("refill-series", "buy-slot", "renew-series")
  }

  for ((dollars, renew) <- Seq((false, false), (true, false), (false, true)); reversed <- Seq(false, true)) {
    val script = new SeriesLivePlan(dollars, renew)
    val plan = script.steps
    property("every step runs: signed, checked, refused or listed as planned, and nothing is left at the end" +
      (if (dollars) ", with the SigUSD track" else "") + (if (renew) ", with the renewing track" else "") +
      (if (reversed) " (independent steps in the opposite order)" else "")) {
      withCtx { ctx =>
        val w = new SeriesWorld(ctx)
        val p = borrower(ctx)
        (1 to 10).foreach(_ => w.fund(p, erg("0.6")))
        w.fund(p, erg("0.1"), Token(collateralToken, LivePlan.TokenAmount), Token(SigUsd, 2500L))
        w.at(w.h)
        val before = w.nano(p)
        val node = new FakeNode(w.chain, p)
        val heights = script.heights(w.h, script.defaultMaturityBlocks).toMap
        var state = LiveState.fresh(chain = true, script.defaultMaturityBlocks).bind(
          (heights.mapValues(_.toString).toSeq :+ ("token" -> collateralToken.toString)): _*)
        val done = scala.collection.mutable.LinkedHashSet("S1")
        var fees = 0
        var (locked, lockedUsd) = (0L, 0L)
        val mine = plan.map(_.id).toSet
        def ready(s: Step): Boolean = (if (s.last) plan.filterNot(_.last).map(_.id) else deps(s)).filter(mine).forall(done.contains)
        val order = if (reversed) plan.reverse else plan
        def open(s: Step): Boolean = s.gate match {
          case Gate.Reached(h) => w.now >= heights(h)
          case Gate.Before(h) => w.now < heights(h)
          case Gate.Collectable(b) => protocol.asSettlement(NodeJson.box(node.boxById(state.vars(b)).get)).get.collectable(w.now)
          case Gate.Expired(_, b) => w.now >= expiryOf(b)
          case Gate.Unexpired(_, b) => w.now < expiryOf(b)
          case _ => true
        }
        def expiryOf(b: String): Long = {
          val box = NodeJson.box(node.boxById(state.vars(b)).get)
          SeriesProtocol.pinned.asIntent(box).map(_.expiry).orElse(SeriesProtocol.pinned.asProtected(box).map(_.expiry)).get
        }
        while (done.size < plan.size) {
          order.find(s => !done(s.id) && ready(s) && open(s)) match {
            case None =>
              w.now should be < heights.values.max + 200
              // Once the short series are over, only the renewing one waits, and only for its named heights.
              w.at(if (w.now < heights("M") + 120) w.now + 1 else heights.values.filter(_ > w.now).reduceOption(_ min _).getOrElse(w.now + 1))
            case Some(s) => withClue(s"${s.id} at ${w.now}, M ${heights("M")}: ") {
              val line = LivePlan.fill(s.command, state.vars).right.get
              val expect = s.expect.map(LivePlan.fill(_, state.vars).right.get)
              s.kind match {
                case Kind.Tx =>
                  val made = w.cli(p, line)
                  fees += 1
                  locked = math.max(locked, before - w.nano(p))
                  lockedUsd = math.max(lockedUsd, 2500L - w.tokens(p).getOrElse(SigUsd, 0L))
                  state = state.bindAs(s.id, s.binds.map(b => b.name -> made(b.output).id.toString))
                  LiveChecks.verify(s, state, node, protocol) shouldBe None
                case Kind.Refusal => val said = w.no(p, line); expect.foreach(e => said should include(e))
                case Kind.Read => val said = w.prints(p, line); expect.foreach(e => said should include(e))
                case Kind.Setup =>
              }
              done += s.id
            }
          }
        }
        w.tokens(p) shouldBe Map(collateralToken -> LivePlan.TokenAmount, SigUsd -> 2500L)
        info(s"$fees transactions, ${w.now - w.h} blocks, cost ${Fmt.erg(before - w.nano(p))}; at most ${Fmt.erg(locked)} and $lockedUsd raw SigUSD out at once")
        // What the briefing tells the person before the first transaction.
        locked should be <= erg(if (dollars) "5" else "4.2")
        lockedUsd should be <= (if (dollars) 2100L else 0L)
        (before - w.nano(p)) should be <= fees * 1000000L + 1000000L
      }
    }
  }

  property("the command that starts it picks the plan, and an unknown track of variables is refused") {
    script.setupVars.toSet shouldBe Set("token", "T0", "L", "K", "M", "NK", "NM", "NE")
    LivePlan.setupVars shouldBe LivePlan.SetupVars
    Try(new SeriesLivePlan(false).briefing(40, 75)).isSuccess shouldBe true
  }
}
