package org.lithosprotocol.sigmafi
package specs.bonds

import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Economic comparison of entry prices, with no contracts and no fees.
 *  Every rule sees the same loans, deposits, repayments and losses, so pool cash is identical
 *  and only the division of shares differs. Inputs are assumptions, not market estimates.
 *  One step is 30 blocks. A 90-day series starts with 1,000 units and draws later deposits.
 */
class SeriesPoolPricingSimulationSpec extends AnyPropSpec with Matchers {
  import SeriesPoolPricingSimulationSpec._

  private val runs = 1500
  private val scenarios = Seq(
    Scenario("no defaults, swept within 1 hour", 0.0, 1),
    Scenario("no defaults, swept within 1 day", 0.0, 24),
    Scenario("5% default, swept within 1 hour", 0.05, 1),
    Scenario("5% default, swept within 1 day", 0.05, 24))

  for (s <- scenarios) property(s"entry pricing: ${s.name}") {
    val paths = (1 to runs).map(seed => simulate(s, new Random(seed)))
    info(f"mean utilization ${paths.map(_.utilization).sum / runs * 100}%.1f%%, book fully swept at " +
      f"${paths.map(_.cleanShare).sum / runs * 100}%.1f%% of steps, mean wait for that ${paths.map(_.meanWait).sum / runs}%.1f h, " +
      f"longest wait per series ${paths.map(_.maxWait).sum / runs}%.0f h")
    for ((name, r) <- rules.indices.map(i => rules(i) -> i)) {
      def rate(from: Double, to: Double) = {
        val c = paths.flatMap(p => p.cohorts.filter(c => c.at >= from && c.at < to).map(c => (c, p.finalPrice(r))))
        val profit = c.map { case (x, price) => x.shares(r) * price - x.amount }.sum
        100 * profit / c.map { case (x, _) => x.amount * (1 - x.at) * term / year }.sum
      }
      def mean(f: Path => Double) = 100 * paths.map(f).sum / runs
      info(f"$name%-8s yearly return: founders ${rate(0, 1e-9)}%5.2f%%, first half ${rate(1e-9, 0.5)}%5.2f%%, " +
        f"second half ${rate(0.5, 1)}%5.2f%% | instant gain or loss at the best and worst moment per series: " +
        f"any time ${mean(_.best(r))}%+.2f%% / ${mean(_.worst(r))}%+.2f%%, " +
        f"when swept ${mean(_.bestClean(r))}%+.2f%% / ${mean(_.worstClean(r))}%+.2f%%")
    }
    // Accounting: each rule distributes exactly the same final cash.
    paths.foreach { p =>
      rules.indices.foreach { r =>
        p.cohorts.map(_.shares(r)).sum * p.finalPrice(r) shouldBe p.cash +- (p.cash * 1e-9)
      }
      // Waiting for a complete sweep removes every immediate transfer under accrual.
      p.bestClean(Accrual) shouldBe 0.0 +- 1e-9
      p.worstClean(Accrual) shouldBe 0.0 +- 1e-9
      p.bestClean(Face) should be <= 1e-9
      if (s.default == 0) p.best(Face) should be <= 1e-9
      // Face value never charges less than accrual.
      p.cohorts.foreach(c => c.shares(Face) / p.scale(Face, c) should be <= c.shares(Accrual) / p.scale(Accrual, c) + 1e-9)
    }
  }
}

object SeriesPoolPricingSimulationSpec {
  val rules = Seq("face", "accrual", "curve")
  val Face = 0; val Accrual = 1; val Curve = 2
  val year = 262800.0
  val term = 64800.0
  val step = 30.0
  val steps: Int = (term / step).toInt
  val cutoff: Int = ((term - 720) / step).toInt

  case class Scenario(name: String, default: Double, sweepLag: Int)
  case class Cohort(at: Double, amount: Double, shares: Array[Double], supply: Array[Double])
  case class Path(cohorts: Seq[Cohort], cash: Double, supply: Array[Double], utilization: Double,
                  cleanShare: Double, meanWait: Double, maxWait: Double, best: Array[Double], worst: Array[Double],
                  bestClean: Array[Double], worstClean: Array[Double]) {
    def finalPrice(r: Int): Double = cash / supply(r)
    def scale(r: Int, c: Cohort): Double = c.supply(r)
  }
  private case class Loan(price: Double, face: Double, slope: Double, settle: Int, paid: Double, sweep: Int)

  def rate(u: Double): Double = if (u <= 0.8) 0.04 + 0.06 * u / 0.8 else 0.10 + 0.40 * (u - 0.8) / 0.2
  private def area(x: Double, total: Double): Double = {
    val kink = 0.8 * total
    val low = x min kink
    val high = (x - kink) max 0
    0.04 * low + 0.03 * low * low / kink + 0.10 * high + high * high / total
  }
  private def exp(r: Random, mean: Double): Double = -mean * math.log(1 - r.nextDouble())

  def simulate(s: Scenario, r: Random): Path = {
    var cash = 1000.0
    var live = Vector.empty[Loan]
    val supply = Array.fill(3)(1000.0)
    val cohorts = ArrayBuffer(Cohort(0, 1000, supply.clone, Array.fill(3)(1.0)))
    val best = Array.fill(3)(Double.MinValue); val worst = Array.fill(3)(Double.MaxValue)
    val bestClean = best.clone; val worstClean = worst.clone
    var used = 0.0; var clean = 0; var waited = 0.0; var dirtyRun = 0; var maxRun = 0

    def navs(t: Int, d: Double): Array[Double] = {
      val left = (steps - t) * step
      val face = live.map(_.face).sum
      val principal = live.map(_.price).sum
      Array(cash + face, cash + face - live.map(_.slope).sum * left,
        cash + face / (1 + rate(principal / (cash + d + principal)) * left / year))
    }
    for (t <- 0 until steps) {
      val (swept, kept) = live.partition(_.sweep <= t)
      cash += swept.map(_.paid).sum
      live = kept
      if (t > 0 && t < cutoff) {
        val left = (steps - t) * step
        val settled = live.exists(_.settle <= t)
        // Value with settled claims at their actual proceeds and live claims on their own line.
        val actual = cash + live.map(l => if (l.settle <= t) l.paid else l.face - l.slope * left).sum
        val small = navs(t, 1.0)
        for (i <- rules.indices) {
          val edge = actual / small(i) - 1
          best(i) = best(i) max edge; worst(i) = worst(i) min edge
          if (!settled) { bestClean(i) = bestClean(i) max edge; worstClean(i) = worstClean(i) min edge }
        }
        if (settled) { dirtyRun += 1; waited += dirtyRun } else { clean += 1; maxRun = maxRun max dirtyRun; dirtyRun = 0 }
        if (r.nextDouble() < 0.01) {
          val d = 1 + exp(r, 50)
          val price = navs(t, d)
          val before = supply.clone
          val shares = rules.indices.map(i => d * supply(i) / price(i)).toArray
          rules.indices.foreach(i => supply(i) += shares(i))
          cash += d
          cohorts += Cohort(t.toDouble / steps, d, shares, before)
        }
      }
      if (t < steps - 24 && r.nextDouble() < 0.10) {
        val price = 1 + exp(r, 40)
        val limit = 0.05 + 0.40 * r.nextDouble()
        val principal = live.map(_.price).sum
        val total = cash + principal
        val (life, bad, recovery, lag) = (exp(r, steps * 0.6), r.nextDouble() < s.default,
          0.4 + 0.6 * r.nextDouble(), 1 + r.nextInt(s.sweepLag))
        if (principal + price <= 0.98 * total) {
          val y = (area(principal + price, total) - area(principal, total)) / price
          if (y <= limit) {
            val left = (steps - t) * step
            val face = price * (1 + y * left / year)
            val settle = if (bad) t + 1 + r.nextInt(steps - t) else (t + 1 + life.toInt) min steps
            live :+= Loan(price, face, (face - price) / left, settle, if (bad) face * recovery else face, settle + lag)
            cash -= price
          }
        }
      }
      used += { val p = live.map(_.price).sum; p / (p + cash) }
    }
    cash += live.map(_.paid).sum
    maxRun = maxRun max dirtyRun
    val hours = step * 2 / 60
    // Mean wait seen by an order arriving at a uniformly random step, looking ahead by symmetry.
    Path(cohorts, cash, supply, used / steps, clean.toDouble / (cutoff - 1), waited / (cutoff - 1) * hours,
      maxRun * hours, best, worst, bestClean, worstClean)
  }
}
