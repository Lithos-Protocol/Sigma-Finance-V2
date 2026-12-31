package org.lithosprotocol.sigmafi
package specs.app

import org.lithosprotocol.sigmafi.app._
import org.lithosprotocol.sigmafi.livetest._
import org.lithosprotocol.sigmafi.mutations.Token
import org.lithosprotocol.sigmafi.standard._
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec

/** The LIT live test, offline: its shape, then every step run and signed over the in-memory chain, in two orders. */
class LitLivePlanSpec extends AnyPropSpec with SeriesAppSupport with Matchers {
  private val script = LitLivePlan
  private val plan = script.steps
  private val byId = plan.map(s => s.id -> s).toMap
  private val Lit = Market.Lit.token.get
  private val held = script.minimumToken.get._2
  private def deps(s: Step): Seq[String] = if (s.last) plan.filterNot(_.last).map(_.id) else (s.after ++ s.settled).distinct
  private lazy val closures: Map[String, Set[String]] = {
    val memo = scala.collection.mutable.Map.empty[String, Set[String]]
    def of(id: String): Set[String] = memo.getOrElseUpdate(id, deps(byId(id)).flatMap(d => of(d) + d).toSet)
    plan.foreach(s => of(s.id))
    memo.toMap
  }

  property("the plan is well formed: known steps, no unordered rebinding, every variable found, every step explained") {
    plan.map(_.id).distinct.size shouldBe plan.size
    script.setupVars.toSet shouldBe Set("token", "T0", "M")
    script.minimumToken.get._1 shouldBe Market.Lit
    plan.foreach { s =>
      withClue(s"${s.id}: ") {
        deps(s).foreach(d => byId.keySet should contain(d))
        s.about should not be empty
        s.about.length should be <= 320
        if (s.kind == Kind.Refusal) s.expect should not be empty
        val found = closures(s.id).flatMap(d => byId(d).binds.map(_.name) ++ (if (byId(d).kind == Kind.Setup) script.setupVars else Nil)) ++ s.binds.map(_.name)
        s.reads.foreach(n => found should contain(n))
        if (s.kind == Kind.Tx) LivePlan.placeholders(s.command).foreach { n =>
          val binders = plan.filter(_.binds.exists(_.name == n)).filter(_.id != s.id)
          binders.filterNot(b => closures(s.id)(b.id)).foreach(b => closures(b.id) should contain(s.id))
        }
        // A share request, and a purchase of shares, read an origin that must be spent on chain.
        if (s.command.startsWith("fractionalize")) s.settled should not be empty
      }
    }
    // Only the end of track D, and the closing listings, wait for a price to fall.
    def waits(s: Step) = s.gate.isInstanceOf[Gate.Collectable]
    plan.filter(s => !s.last && (waits(s) || closures(s.id).exists(d => waits(byId(d))))).map(_.track).distinct shouldBe Seq("D vault auction")
  }

  for (reversed <- Seq(false, true)) property("every step runs: signed, checked, refused or listed as planned, and nothing is left at the end" +
    (if (reversed) " (independent steps in the opposite order)" else "")) {
    withCtx { ctx =>
      val w = new SeriesWorld(ctx)
      val p = borrower(ctx)
      (1 to script.splitBoxes).foreach(_ => w.fund(p, erg("0.3")))
      w.fund(p, erg("0.3"), Token(collateralToken, LivePlan.TokenAmount))
      w.fund(p, erg("0.3"), Token(Lit, held))
      w.at(w.h)
      val before = w.nano(p)
      val node = new FakeNode(w.chain, p)
      val heights = script.heights(w.h, script.defaultMaturityBlocks).toMap
      var state = LiveState.fresh(chain = true, script.defaultMaturityBlocks).bind(
        (heights.mapValues(_.toString).toSeq :+ ("token" -> collateralToken.toString)): _*)
      val done = scala.collection.mutable.LinkedHashSet("S1")
      var fees = 0
      var (locked, lockedLit) = (0L, 0L)
      val order = if (reversed) plan.reverse else plan
      def open(s: Step): Boolean = s.gate match {
        case Gate.Reached(h) => w.now >= heights(h)
        case Gate.Before(h) => w.now < heights(h)
        case Gate.Collectable(b) => protocol.asSettlement(NodeJson.box(node.boxById(state.vars(b)).get)).get.collectable(w.now)
        case Gate.Open => true
        case other => fail(s"${s.id} uses a gate this spec does not model: $other")
      }
      while (done.size < plan.size) {
        order.find(s => !done(s.id) && deps(s).forall(done.contains) && open(s)) match {
          case None =>
            w.now should be < heights("M") + 200
            w.at(w.now + 1)
          case Some(s) => withClue(s"${s.id} at ${w.now}, M ${heights("M")}: ") {
            val line = LivePlan.fill(s.command, state.vars).right.get
            val expect = s.expect.map(LivePlan.fill(_, state.vars).right.get)
            s.kind match {
              case Kind.Tx =>
                val made = w.cli(p, line)
                fees += 1
                locked = math.max(locked, before - w.nano(p))
                lockedLit = math.max(lockedLit, held - w.tokens(p).getOrElse(Lit, 0L))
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
      w.tokens(p) shouldBe Map(collateralToken -> LivePlan.TokenAmount, Lit -> held)
      info(s"$fees transactions, cost ${Fmt.erg(before - w.nano(p))}; at most ${Fmt.erg(locked)} and ${Units.amount(lockedLit, Market.Lit)} out at once")
      // What the briefing tells the person before the first transaction.
      locked should be <= erg("0.3")
      lockedLit should be <= Units.parse("3.3", Market.Lit, "")
      lockedLit should be <= script.minimumToken.get._2
      (before - w.nano(p)) should be <= fees * 1000000L + 1000000L
    }
  }
}
