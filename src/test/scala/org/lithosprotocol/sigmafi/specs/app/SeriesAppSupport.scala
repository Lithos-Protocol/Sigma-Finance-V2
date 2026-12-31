package org.lithosprotocol.sigmafi
package specs.app

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.app._
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token}
import org.lithosprotocol.sigmafi.standard._

import scala.util.Try

/** Series commands as people type them, each signed by its own wallet, over a chain whose height the spec moves. */
trait SeriesAppSupport extends StandardSpecSupport {

  protected val price = 500000000L // nanoERG per USD

  /** `lag`: how many blocks after planning a transaction its scripts run, as when a node includes it late. */
  protected class SeriesWorld(ctx: BlockchainContext, lag: Int = 0) extends World(ctx) {
    var now: Int = h
    private var priced: Option[InputUTXO] = None

    /** Moves the chain on and posts a fresh oracle price there. */
    def at(height: Int, nanoErgPerUsd: Long = price): Unit = {
      now = height
      priced.foreach(b => chain.unspent.remove(b.id.toString))
      priced = Some(oracle(nanoErgPerUsd, height))
    }

    def as(p: ErgoProver): StandardApp = new StandardApp(ctx, new FakeNode(chain, p), AppSettings(), _ => (), protocol) {
      override def height: Int = now
    }

    private def prepared(p: ErgoProver, line: String): Option[Prepared] = {
      var captured: Option[Prepared] = None
      val node = new FakeNode(chain, p)
      val app = new StandardApp(ctx, node, AppSettings(), _ => (), protocol) {
        private var late = 0
        override def height: Int = now + late
        override protected def prepare(title: String, p: Plan, notes: Seq[String]): Prepared = {
          late = lag
          try super.prepare(title, p, notes) finally late = 0
        }
        override def submit(built: Prepared): Option[String] = { captured = Some(built); None }
      }
      StandardCommands.dispatch(app, node, Args.parse(Args.tokenize(line)), hasApiKey = true)
      captured
    }
    /** Runs a command line as `p`: signed, which runs every contract, then applied to the chain. */
    def cli(p: ErgoProver, line: String): Seq[InputUTXO] = {
      val signed = withClue(s"> $line: ")(run(p, prepared(p, line).getOrElse(throw CliError("the command built nothing"))))
      (0 until signed.getOutputsToSpend.size).map(i => InputUTXO(signed.getOutputsToSpend.get(i)))
    }
    def notes(p: ErgoProver, line: String): Seq[String] = prepared(p, line).get.notes
    def no(p: ErgoProver, line: String): String = withClue(s"> $line: ")(refused(prepared(p, line)))
    def prints(p: ErgoProver, line: String): String = {
      val buffer = new java.io.ByteArrayOutputStream
      Console.withOut(buffer)(prepared(p, line))
      buffer.toString("UTF-8")
    }

    def pool(id: ErgoId): SeriesPool = as(executor(ctx)).seriesPool(id.toString)
    def loans(id: ErgoId): Seq[SeriesPosition] = as(executor(ctx)).positions(pool(id))
    /** Moves the chain to where the sale of `asset`'s bond is down to 110%, `early` blocks before it if given. No sale, no move. */
    def unsold(asset: ErgoId, early: Int = 0): Unit =
      as(executor(ctx)).settlementsOf(asset).head.collectableFrom.foreach(h => at(h.toInt - early))
    def works: Seq[String] = as(executor(ctx)).batchScan().work.map(_.command)
    def runBatch(): Seq[(String, Boolean)] = {
      val p = executor(ctx)
      as(p).runBatch(line => Try(cli(p, line)).isSuccess, maxRounds = 1)
    }
    def balance(p: ErgoProver, m: Market): Long = m.token.fold(nano(p))(id => tokens(p).getOrElse(id, 0L))
  }

  /** Amounts scaled so both markets lend comparable sums. */
  protected case class Scene(m: Market) {
    val erg: Boolean = m == Market.Erg
    def money(n: Int): String = if (erg) s"$n" else s"${n * 100}"
    def raw(n: Int): Long = Units.parse(money(n), m, "")
    val create: String = s"create-series --market $m --capital ${money(20)} --term 4000 --exact-maturity --rates 4:10:50 " +
      "--collateral-floor 130 --min-blocks 30"
    /** Repays `back` for `lent`, on ERG collateral worth `cover` times the repayment at the spec's price. */
    def order(lent: Int, back: String, collateral: Int, maturity: Long, extra: String = ""): String =
      s"create-order --market $m --principal ${money(lent)} --repayment $back --collateral-erg $collateral --maturity $maturity " +
        s"--exact-maturity --liquidation oracle --ratio 140 $extra"
  }

  protected def funded(ctx: BlockchainContext, lag: Int = 0): SeriesWorld = {
    val w = new SeriesWorld(ctx, lag)
    Seq(borrower(ctx), lender(ctx), executor(ctx), other(ctx)).foreach(p => (1 to 4).foreach(_ =>
      w.fund(p, erg("500"), Token(SigUsd, 1000000L), Token(collateralToken, 1000L))))
    w.at(w.h)
    w
  }

  /** Posts and mints the scene's series; returns its id. */
  protected def open(w: SeriesWorld, s: Scene, extra: String = ""): ErgoId = {
    val request = w.cli(lender(w.ctx), s"${s.create} $extra").head
    w.cli(executor(w.ctx), s"mint-series ${request.id}")
    request.id
  }
  protected def scriptOf(p: ErgoProver): Contract = Contract.fromAddress(p.getAddress)
}
