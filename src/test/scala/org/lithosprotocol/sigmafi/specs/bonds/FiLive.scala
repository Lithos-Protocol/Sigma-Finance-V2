package org.lithosprotocol.sigmafi
package specs.bonds

import org.ergoplatform.appkit._
import org.ergoplatform.sdk.ErgoId
import org.lithosprotocol.sigmafi.mutations.{Contract, InputUTXO, Token, TxBuilder, UTXO}
import scorex.crypto.hash.Blake2b256
import sigma.Coll
import sigma.ast.ErgoTree

import scala.collection.JavaConverters._
import scala.util.{Failure, Success, Try}

/** Thrown by `land`: boxes the transaction shows as data inputs were spent before it was in a block, so it never will be. */
private[bonds] class ShownBoxSpent(val ids: Seq[String]) extends RuntimeException(s"a box it shows was spent: ${ids.mkString(", ")}")

/** Thrown by `land`: the transaction's first input, `box`, was spent in a block by `by`, which this run never signed. */
private[bonds] class InputSpent(val box: String, val by: String, label: String, id: String)
  extends RuntimeException(s"$label: STOP. Its first input $box was spent by another transaction, $by, not by $id")

/**
 * The six FI Standard runs (ERG collateral, SigUSD principal and repayment), as flow code that does
 * not know where it runs. `FiLive` runs it against a real node; `FiLiveOfflineSpec` runs the same code
 * on the offline mock chain with the base trait's test keys. Every transaction is built from the
 * builders of FiStandardSpecBase, FiStandardMarketSpecBase, FiStandardPricingSpecBase and FiStandardSharesSpecBase; only the
 * inputs are assembled here, from the boxes earlier transactions created and the actors' wallets.
 *
 * Actors: BORROWER Alice, LENDER Bob, KEEPER Charlie, DAVID, ERIN. Every bond: 3 coupons of 5% of the
 * principal, period and grace 30, and 240 on a covenant bond, whose order takes no shorter grace. The first coupon is due
 * 10 blocks after the start, 6 on the bond that is sold, and 240 where the order names the standard fill guard, which
 * takes no fill with a first checkpoint under 120 blocks away. The repayment is the principal, and on the three
 * bonds Bob's offer pays for, the principal and the batcher's 1 raw SigUSD: an offer never spends more than the
 * repayment, its fee included. An early repayment adds the interest accrued a few blocks ahead of its height.
 *
 * Coupons are paid into the bond's pot: the first Pay creates it, with the bond as INPUTS(0), and later Pays add to
 * it. The unit holder claims from it with the live bond as a data input; the share vault collects from it the same
 * way. Either waits until 16 blocks after the pot's stamp. Repayment and liquidation move what is left in it into the settlement box and burn its NFT.
 *
 * Each signed transaction prints FILEDGER lines (per actor and asset, outputs at the actor's address
 * less inputs from it, stand-in boxes included) and each run ends with FINEED lines: what the actor's
 * wallet must hold when the run starts (what `pick` asks for at a step it signs, the miner fee and the
 * minimum change included, less what the run has brought it by then), and the net at its end. A run that may ask more of
 * a wallet when it is late prints FISPARE lines after them: what the wallet must hold beside its FINEED figure.
 */
trait FiLiveFlows extends FiStandardPricingSpecBase with FiStandardSharesSpecBase {
  import BondSpecBase._
  import ZcStandardSpecBase._

  /** `role` keys the actor; `key` is the env name whose mnemonic signs, at EIP-3 `index`. */
  protected case class Actor(role: String, display: String, key: String, index: Int, prover: ErgoProver,
                             address: Address, standIn: Boolean = false) {
    val tree: Contract = Contract.fromAddress(address)
    def tag: String = display.toUpperCase
  }

  protected val Roles: Seq[(String, String)] =
    Seq("BORROWER" -> "Alice", "LENDER" -> "Bob", "KEEPER" -> "Charlie", "DAVID" -> "David", "ERIN" -> "Erin")

  protected var chain: BlockchainContext = null
  protected var actors: Map[String, Actor] = Map.empty
  protected var purse: Map[String, Seq[InputUTXO]] = Map.empty
  protected var standIns: Seq[String] = Seq.empty
  protected var allowStandIns: Boolean = true
  protected var failures: Seq[String] = Seq.empty
  protected var refusals: Seq[String] = Seq.empty
  protected var principalUnits: Long = 100L
  /** Signed transactions of the current run, and the highest height any run has pinned. */
  protected var signedInRun: Int = 0
  protected var highest: Int = 0
  protected var step: Int = 0
  protected var runName: String = ""
  /** One signed transaction of a run, with the inputs it was signed over (what FiDisclosureSpec reads). */
  protected case class Built(run: String, label: String, tx: SignedTransaction, inputs: Seq[InputUTXO])
  protected var signedTxs: Seq[Built] = Seq.empty
  private var standInSeq: Int = 0
  private var cum: Map[(String, String), Long] = Map.empty
  private var low: Map[(String, String), Long] = Map.empty
  /** `cum` less the nanoERG in boxes `pick` leaves alone, those holding a unit or shares. */
  private var free: Map[(String, String), Long] = Map.empty
  /** ERG and SigUSD the last built step asked of its signer's wallet. */
  private var asked: Map[String, Long] = Map.empty
  /** (actor tag, asset) -> (needed in the wallet at the start, net at the end), per run. */
  protected var needs: Map[String, Map[(String, String), (Long, Long)]] = Map.empty
  /** (actor tag, asset) -> what the wallet must hold beside its need, for a run that is late, per run. */
  protected var spares: Map[String, Map[(String, String), Long]] = Map.empty
  private var spare: Map[(String, String), Long] = Map.empty
  /** Runs that could not do what they are for and were closed instead, with the reason. */
  protected var closed: Map[String, String] = Map.empty

  protected val oneErg: Long = Parameters.OneErg
  protected val txFee: Long = Parameters.MinFee
  protected val minPerByte: Long = 360L

  // The schedule of the bonds, and a covenant bond's terms.
  protected val FirstOffset: Int = 10
  /** The first offset under the standard fill guard. */
  protected val GuardedFirst: Int = 240
  /** The first offset of the bond that is sold: Bob's offer buys no unit whose paid coupon is not due yet. */
  protected val SaleFirst: Int = 6
  /** Blocks after coupon 0's due height for which the clean price of the sale leaves room for the accrued interest. */
  protected val SaleRoom: Int = 40
  protected val Period: Int = 30
  protected val Grace: Int = 30
  /** A covenant bond's period and grace: its order refuses a grace under 240. */
  protected val CovenantPeriod: Int = 240
  protected val Coupons: Long = 3L
  protected val CureWindow: Long = 30L
  protected val OracleAge: Long = 720L
  /** The offer's expiry refund fee, at the floor, nanoERG. */
  protected val OfferFee: Long = 100000000L
  /** What Bob's offer pays the batcher, raw SigUSD out of its capital. */
  protected val BatcherUsd: Long = 1L
  /** A repayment pays the interest accrued this many blocks after the height it is built at, since the amount grows. */
  protected val RepayAhead: Int = 5
  /** An order is posted only with more than this many blocks left to its expiry, so that the fill has time to land. */
  protected val FillRoom: Int = 30
  /** The same for the last start the order's coupon schedule allows. */
  protected val StartRoom: Int = 15
  /** How many times one step is built again because a box it shows was spent before it landed. */
  protected val Rebuilds: Int = 3
  /** How many times the node is asked again when it gives no answer. */
  protected val Retries: Int = 3

  // The way a run went where its steps alone do not tell: what `takePath` saves.
  /** The order came too late to fill: Bob's offer is cancelled in its place. */
  protected val PathLate: String = "late"
  /** The sale: matched after all, Erin's cancel of the ask, the ask bought by somebody else, or refunded to Erin by somebody else. */
  protected val PathMatch: String = "match"
  protected val PathCancel: String = "cancel"
  protected val PathSold: String = "sold"
  protected val PathBack: String = "returned"

  protected def alice: Actor = actors("BORROWER")
  protected def bob: Actor = actors("LENDER")
  protected def charlie: Actor = actors("KEEPER")
  protected def david: Actor = actors("DAVID")
  protected def erin: Actor = actors("ERIN")

  /** The FI order and bond of every run carry the runner's principal, not the specs' 600. */
  override protected def loanTokens(w: W): Seq[Token] =
    if (w.erg) Seq.empty else Seq(Token(SigUSD, principalUnits))

  // ─── where it runs: offline by default, FiLive overrides ────────────────────

  protected def live: Boolean = false
  /** Dry: the planned height. Submitting: waits, and returns the node height. */
  protected def arrive(planned: Int): Int = planned
  protected def chainHeight(): Int = sys.error("no node in this mode")
  protected def txCtx(): BlockchainContext = chain
  protected def signer(c: BlockchainContext, a: Actor): ErgoProver = a.prover
  protected def isSaved(n: Int): Boolean = false
  protected def saved(n: Int): Option[SignedTransaction] = None
  protected def keep(n: Int, signed: SignedTransaction): Unit = ()
  /** Sets the saved step `n` aside: it is no longer saved, and `dead` gives it. */
  protected def drop(n: Int): Unit = ()
  /** The transactions of step `n` that were set aside, oldest first. */
  protected def dead(n: Int): Seq[SignedTransaction] = Seq.empty
  /** Makes the `k`th of `dead(n)` the saved step `n` again; a newer one saved there is set aside. */
  protected def restore(n: Int, k: Int): Unit = ()
  /** The way this run was last recorded to go, if it left the usual one. */
  protected def path: Option[String] = None
  protected def takePath(p: String): Unit = ()
  /** The unspent box at the script of `a` that holds a unit of `asset`; fails when the node does not answer. */
  protected def unitAt(asset: ErgoId, a: Actor): Option[InputUTXO] = None
  protected def send(signed: SignedTransaction): Unit = ()
  protected def pause(millis: Long): Unit = Thread.sleep(millis)
  /** Whether the node holds the transaction unconfirmed. */
  protected def pending(id: String): Boolean = false
  /** The id of the transaction that spent `boxId` in a block, if any. */
  protected def spentBy(boxId: String): Option[String] = None
  /** Whether the node answers that it holds `boxId` and that nothing has spent it; false when it does not answer. */
  protected def unspent(boxId: String): Boolean = false
  /** Whether transaction `other` has exactly the outputs of `signed`; fails when the node does not answer. */
  protected def sameOutputs(signed: SignedTransaction, other: String): Boolean = false

  /** The boxes a signed transaction shows as data inputs. */
  protected def shownBy(signed: SignedTransaction): Seq[String] = signed.asInstanceOf[org.ergoplatform.appkit.impl.SignedTransactionImpl]
    .getTx.dataInputs.map(d => (d.boxId: Array[Byte]).map("%02x".format(_)).mkString)

  protected def txId(t: SignedTransaction): String = t.getId.replace("\"", "")

  /** If `t` is a transaction this run set aside at step `n`: it is the saved step again, and is returned. */
  private def revive(n: Int, t: String): Option[SignedTransaction] = {
    val all = dead(n)
    all.indexWhere(d => txId(d) == t || sameOutputs(d, t)) match {
      case -1 => None
      case k =>
        restore(n, k)
        if (txId(all(k)) != t) nodeId += txId(all(k)) -> t
        println(s"        $t, set aside earlier at step $n, is in a block after all: it is taken as the step")
        Some(all(k))
    }
  }

  /**
   * Who spent `box`, the first input of the next step, when that step is not saved and no transaction set aside at it did;
   * one that did is the saved step from here on.
   */
  private def foreignSpend(box: InputUTXO): Option[String] =
    if (!live || isSaved(step + 1)) None else spentBy(box.id.toString).filter(revive(step + 1, _).isEmpty)

  /** Whether the saved step `n` is in a block or on its way to one, or its first input is spent; false if there is none. */
  private def underway(n: Int): Boolean = saved(n).exists { t =>
    val witness = t.getSignedInputs.get(0).getId.toString
    def seen(left: Int): Boolean = spentBy(witness).isDefined || pending(txId(t)) || (!unspent(witness) && {
      if (left == 0) sys.error(s"the node does not say whether step $n, ${txId(t)}, is in a block. Run again with the same state directory")
      pause(5000L)
      seen(left - 1)
    })
    seen(Retries)
  }

  /** Whether the node says `boxId` is unspent, asked again when it gives no answer. */
  private def surelyUnspent(boxId: String, left: Int = Retries): Boolean =
    unspent(boxId) || (spentBy(boxId).isEmpty && left > 0 && { pause(5000L); surelyUnspent(boxId, left - 1) })

  /**
   * Settled when the transaction's first input is spent by it in a block, or by one set aside earlier at the same step;
   * returns the one that did. Sent unless that is so or the node already holds it; InputSpent, a STOP unless the caller has
   * another way to go on, if that input was spent by any other transaction. ShownBoxSpent if a box it shows as a
   * data input is spent, the node does not hold it, and its first input is still unspent: it can never be in a block.
   */
  protected def land(signed: SignedTransaction, label: String): SignedTransaction = {
    val id = txId(signed)
    val witness = signed.getSignedInputs.get(0).getId.toString
    val shown = shownBy(signed)
    def settled(): Option[SignedTransaction] = spentBy(witness) match {
      case Some(t) if t == id => Some(signed)
      case Some(t) if sameOutputs(signed, t) =>
        if (!nodeId.contains(id)) println(s"        the node's id for this transaction is $t (computed here as $id; outputs identical)")
        nodeId += id -> t
        Some(signed)
      case Some(t) => revive(step, t).orElse(throw new InputSpent(witness, t, label, id))
      case None => None
    }
    def stillValid(): Unit = {
      val gone = shown.filter(spentBy(_).isDefined)
      if (gone.nonEmpty && !pending(id) && unspent(witness)) throw new ShownBoxSpent(gone)
    }
    var landed = settled()
    if (landed.isEmpty && !pending(id)) {
      stillValid()
      Try(send(signed)) match {
        case Success(_) => println(s"        sent $id")
        case Failure(e) => println(s"        not sent again (${first(e).take(80)}); waiting on its first input")
      }
    }
    var tries = 0
    if (landed.isEmpty) landed = settled()
    while (landed.isEmpty) {
      stillValid()
      tries += 1
      // A send that failed, or a transaction the node dropped, is sent again every two minutes.
      if (tries % 4 == 0 && !pending(id)) Try(send(signed))
      if (tries > 120) sys.error(s"$label: $id not in a block after an hour. Run again with the same state directory; if " +
        s"the node refuses it as invalid (its block window has passed) and $witness is still unspent, first delete " +
        f"$step%02d.json in that directory, and the step is built again")
      pause(30000L)
      landed = settled()
    }
    val real = txId(landed.get)
    println(s"        in a block: ${nodeId.getOrElse(real, real)} (its first input $witness is spent by it)")
    landed.get
  }
  /** The node's id for a transaction, where it differs from the id computed here (see `land`). */
  protected var nodeId: Map[String, String] = Map.empty
  /** A transaction's outputs as the node holds them: re-identified under the node's id where that differs. */
  protected def outsOf(tx: SignedTransaction): Seq[InputBox] = {
    val made = tx.getOutputsToSpend.asScala.toSeq
    nodeId.get(txId(tx)) match {
      case None => made
      case Some(real) => made.zipWithIndex.map { case (b, i) =>
        InputUTXO(b).toUTXO.setCreationHeight(b.getCreationHeight).toInput(txCtx(), ErgoId.create(real), i.toShort).input
      }
    }
  }

  /** Signs and applies the node rules; FiLiveOfflineSpec signs through FiStandardSpecBase.ok instead. */
  protected def signAccepted(p: ErgoProver, t: Tx): SignedTransaction = {
    val s = p.sign(t.unsigned)
    nodeRules(t, s).foreach(r => failures :+= s"node rule: $r")
    s
  }

  /** None if it signed; the refusal otherwise. FiLiveOfflineSpec refuses through FiStandardSpecBase.no. */
  protected def signRefused(built: => (Tx, ErgoProver)): Option[String] = Try(built) match {
    case Failure(e) => Some(first(e))
    case Success((t, p)) => Try(p.sign(t.unsigned)) match {
      case Success(_) => None
      case Failure(e) => Some(first(e))
    }
  }

  protected def first(e: Throwable): String = {
    var t = e
    while (t.getCause != null && t.getCause != t) t = t.getCause
    Option(t.getMessage).getOrElse(t.toString).split('\n').head.take(160)
  }

  // ─── purses ──────────────────────────────────────────────────────────────

  protected def usdIn(ts: Seq[Token]): Long = ts.filter(_.id == SigUSD).map(_.amount).sum
  protected def plain(b: InputUTXO): Boolean = b.tokens.forall(_.id == SigUSD)

  protected def standIn(a: Actor, value: Long, tokens: Seq[Token], why: String): Unit = {
    if (!allowStandIns) sys.error(s"${a.display} would need a stand-in box: $why")
    standInSeq += 1
    val box = UTXO(a.tree, value, tokens).toInput(chain, ErgoId.create(dummyTxId), (100 + standInSeq).toShort)
    purse += a.role -> (purse.getOrElse(a.role, Seq.empty) :+ box)
    standIns :+= s"${a.tag}: $why"
    println(s"        STAND-IN box for ${a.tag}: $why")
  }

  /** Wallet boxes covering `need` nanoERG and `usd` SigUSD units: SigUSD holders first, then plain ERG. */
  protected def pick(a: Actor, need: Long, usd: Long): Seq[InputUTXO] = {
    def usable = purse.getOrElse(a.role, Seq.empty).filter(plain)
    val haveUsd = usable.map(b => usdIn(b.tokens)).sum
    if (haveUsd < usd) standIn(a, 10L * minBox, Seq(Token(SigUSD, usd - haveUsd)), s"SigUSD short by ${usd - haveUsd} units")
    val haveErg = usable.map(_.value).sum
    if (haveErg < need) standIn(a, need - haveErg + oneErg / 10L, Seq.empty, f"ERG short by ${(need - haveErg) / 1e9}%.4f")
    val all = usable
    var chosen = Seq.empty[InputUTXO]
    val holders = all.filter(b => usdIn(b.tokens) > 0L).sortBy(b => -usdIn(b.tokens))
    holders.foreach(h => if (chosen.map(b => usdIn(b.tokens)).sum < usd) chosen :+= h)
    (all.filter(b => usdIn(b.tokens) == 0L).sortBy(-_.value) ++ holders.filterNot(chosen.contains))
      .foreach(b => if (chosen.map(_.value).sum < need) chosen :+= b)
    require(chosen.map(_.value).sum >= need && chosen.map(b => usdIn(b.tokens)).sum >= usd, s"${a.display} cannot cover the transaction")
    chosen
  }

  /** Enters a transaction in the wallets. `replayed`, a saved one: only the outputs the node says are unspent are entered. */
  protected def settle(tx: SignedTransaction, replayed: Boolean = false): Unit = {
    val spent = tx.getSignedInputs.asScala.map(_.getId.toString).toSet
    val outs = outsOf(tx).map(b => InputUTXO(b))
    purse = actors.keys.map { role =>
      val kept = purse.getOrElse(role, Seq.empty).filterNot(b => spent(b.id.toString))
      val have = kept.map(_.id.toString).toSet
      role -> (kept ++ outs.filter(o => o.contract == actors(role).tree && !have(o.id.toString) &&
        !(replayed && !surelyUnspent(o.id.toString))))
    }.toMap
  }

  // ─── zcs1 script disclosure ──────────────────────────────────────────────

  /** Context variable 64 on INPUTS(0): the ErgoTrees of the scripts the outputs name by hash (zcs1). */
  protected val DisclosureVar: Byte = app.Protocol.DisclosureVar

  /** The hash a box names, if it is one of the FI boxes that name a script: the register holding it. */
  private def namedBy(tree: ErgoTree, regs: Seq[ErgoValue[_]]): Option[Array[Byte]] = {
    def same(cs: Contract*): Boolean = cs.exists(_.ergoTree.bytes.sameElements(tree.bytes))
    val m = mk(chain)
    // (the contracts, the register's number): the order's R6, the bond's R5, the offer's R4,
    // the share mint's R7 (first 32 bytes) and the R4 of the ZC sale order and of the ZC priced ask.
    val table: Seq[(Seq[Contract], Int)] = Seq(
      Seq(m.erg.order, m.token.order, m.erg.pricedOrder, m.token.pricedOrder) -> 6, Seq(fi(chain).ergBond, fi(chain).tokenBond) -> 5,
      Seq(m.erg.offer, m.token.offer) -> 4, Seq(shares(chain).ergMint, shares(chain).mint) -> 7,
      Seq(ErgBond, TokenBond).map(marketOf(chain, _)).flatMap(m => Seq(m.saleOrder, m.pricedAsk)) -> 4)
    table.collectFirst { case (cs, r) if same(cs: _*) && regs.size > r - 4 =>
      regs(r - 4).getValue.asInstanceOf[Coll[Byte]].toArray.take(32)
    }
  }

  /**
   * Every script the outputs of `tx` name by hash that no OUTPUT of it (change included) has as its script, as
   * trees: the unconfirmed-transaction lookup omits input ErgoTrees, so an input's script does not count.
   */
  private def undisclosed(ins: Seq[InputUTXO], tx: UnsignedTransaction, by: Actor): Seq[ErgoTree] = {
    val outs = tx.getOutputs.asScala.toSeq
    val named = outs.flatMap(o => namedBy(o.getErgoTree, o.getRegisters.asScala.toSeq))
    val have = outs.map(_.getErgoTree).map(t => Blake2b256.hash(t.bytes).toSeq).toSet
    val missing = named.map(_.toSeq).distinct.filterNot(have)
    // The trees this run knows: the actors', and what the transaction holds.
    val known = (actors.values.map(_.tree.ergoTree) ++ ins.map(_.input.getErgoTree) ++ outs.map(_.getErgoTree))
      .map(t => Blake2b256.hash(t.bytes).toSeq -> t).toMap
    missing.map(h => known.getOrElse(h, sys.error(s"cannot disclose the script with hash ${h.map("%02x".format(_)).mkString}, " +
      s"which an output of ${by.display}'s transaction names: not an actor's")))
  }

  protected def disclosureValue(trees: Seq[ErgoTree]): ErgoValue[_] = app.Protocol.treesValue(trees: _*)

  // ─── one transaction ─────────────────────────────────────────────────────

  /**
   * One transaction. `fixed` are the protocol inputs, in order; the signer's wallet boxes follow when the
   * outputs, the fee or SigUSD need them (`cosign` forces one, for a borrower- or owner-script co-spend).
   * Outputs without a creation height are stamped at `height` (submitting: at the node height).
   */
  protected case class Step(card: String, label: String, by: Actor, height: Int, fixed: Seq[InputUTXO],
                            outs: Seq[UTXO], data: Seq[InputUTXO] = Seq.empty, burn: Seq[Token] = Seq.empty,
                            wallet: Boolean = true, cosign: Boolean = false)

  private def build(s: Step, pinned: Boolean): (Tx, Seq[InputUTXO], ErgoProver) = {
    val c = if (live) txCtx() else chain
    val at = if (pinned) s.height else chainHeight() + 1
    val stamp = if (pinned) s.height else at - 1
    val outs = s.outs.map(o => if (o.creationHeight.isDefined) o else o.setCreationHeight(stamp))
    val short = outs.map(_.value).sum + txFee - s.fixed.map(_.value).sum
    val usd = math.max(0L, outs.map(o => usdIn(o.tokens)).sum - s.fixed.map(b => usdIn(b.tokens)).sum)
    // Tokens no output or burn takes go to change, which then needs a box minimum.
    val leftover = s.fixed.flatMap(_.tokens).groupBy(_.id).exists { case (id, ts) =>
      ts.map(_.amount).sum > outs.flatMap(_.tokens).filter(_.id == id).map(_.amount).sum +
        s.burn.filter(_.id == id).map(_.amount).sum
    }
    val thinChange = short < 0L && -short < Parameters.MinChangeValue
    val needWallet = s.wallet && (short > 0L || usd > 0L || s.cosign || thinChange || (leftover && short >= 0L))
    val need = math.max(short, 0L) + 2L * Parameters.MinChangeValue
    asked = if (needWallet) Map("ERG" -> need, "SIGUSD" -> usd) else Map.empty
    val own = if (!needWallet) Seq.empty[InputUTXO] else pick(s.by, need, usd).filterNot(s.fixed.contains)
    def assemble(is: Seq[InputUTXO]): UnsignedTransaction = TxBuilder(c)
      .setInputs(is: _*)
      .setDataInputs(s.data: _*)
      .setOutputs(outs: _*)
      .setPreHeader(c.createPreHeader().height(at).build())
      .buildTx(txFee, s.by.address, s.burn)
    val body = s.fixed ++ own
    // zcs1 script disclosure, once for every transaction: variable 64 on INPUTS(0) holds the scripts the
    // outputs name by hash that no output already has (an input's script does not count). The outputs are read
    // off a first assembly, so a change box counts.
    val disclosed = undisclosed(body, assemble(body), s.by)
    val withVar = if (disclosed.isEmpty) body
      else body.head.withCtxVar(DisclosureVar, disclosureValue(disclosed)) +: body.tail
    // The node keeps each input's context variables in the order the transaction JSON lists them (see
    // `varOrder`); an input holding two or more is put in the order read from a first signing.
    val ins = withVar.map(b => if (b.ctxVars.size < 2) b else orderedVars(b))
    val unsigned = assemble(ins)
    (Tx(unsigned, at, outs.size), ins, signer(c, s.by))
  }

  /**
   * The node rebuilds a transaction from its JSON and keeps each input's context variables in the order
   * the JSON lists them. A wallet signature covers them in the order held here, so the two must agree.
   * `varOrder` is that JSON order per input box, read from a first signing; `orderedVars` applies it.
   */
  protected var varOrder: Map[String, Seq[Byte]] = Map.empty
  protected def orderedVars(b: InputUTXO): InputUTXO = varOrder.get(b.id.toString) match {
    case None => b
    case Some(order) =>
      val box = b.input.withContextVars(b.ctxVars: _*)
      val ext = box.asInstanceOf[org.ergoplatform.appkit.impl.InputBoxImpl].getExtension
      val f = box.getClass.getDeclaredField("_extension")
      f.setAccessible(true)
      f.set(box, ext.copy(values = scala.collection.immutable.ListMap(order.map(k => k -> ext.values(k)): _*)))
      InputUTXO(box)
  }
  protected def jsonVarOrder(json: String): Map[String, Seq[Byte]] = {
    val inputs = json.split("\"dataInputs\"")(0)
    """"boxId"\s*:\s*"([0-9a-f]{64})"[^}]*?"extension"\s*:\s*\{([^}]*)\}""".r.findAllMatchIn(inputs).map { m =>
      m.group(1) -> """"(\d+)"\s*:""".r.findAllMatchIn(m.group(2)).map(_.group(1).toByte).toSeq
    }.filter(_._2.size > 1).toMap
  }

  /** Must be accepted; signed (and, submitting, saved, sent and waited on), then entered in the ledger. */
  protected def ok(s: Step): SignedTransaction = showing("")(Some(s)).get

  /**
   * `ok` for a step with data inputs, whose first input is `on`. When a box it shows is spent before it lands, its saved file is set aside and `make`
   * builds it again, from a new oracle box, up to `Rebuilds` times; then, or when it would show a spent box again, the run
   * stops and says what is on chain (`left`). None when `make` gives no step.
   */
  protected def showing(left: => String, on: InputUTXO = null, built: Int = 0)(make: => Option[Step]): Option[SignedTransaction] = {
    // A transaction set aside at this step may be in a block by now, when `make` could no longer build one.
    if (on != null) foreignSpend(on)
    make.flatMap(s => shown(left, on, built, s)(make))
  }

  /** The saved step just tried cannot land: it is set aside, and the next step is that one again. */
  private def undo(): Unit = {
    drop(step)
    step -= 1
  }

  private def shown(left: => String, on: InputUTXO, built: Int, s: Step)(make: => Option[Step]): Option[SignedTransaction] = {
    step += 1
    Try(run(s)) match {
      case Success(t) => Some(t)
      case Failure(e: ShownBoxSpent) =>
        undo()
        def stop(why: String): Nothing = sys.error(s"${s.label}: STOP. A box it shows was spent before it was in a block, $why. " +
          s"Left on chain: $left. Run again with the same state directory to build this step once more")
        if (built == Rebuilds) stop(s"${built + 1} times in a row")
        println(s"        a box it shows, ${e.ids.mkString(", ")}, was spent before this transaction was in a block: building it again (${built + 1} of $Rebuilds)")
        showing(left, on, built + 1)(make.map { n =>
          if (!isSaved(step + 1) && n.data.exists(d => e.ids.contains(d.id.toString))) stop("and there is no newer one to show")
          n
        })
      case Failure(e) => throw e
    }
  }

  /** Enters a transaction signed by an earlier process, or before the step was built again. */
  private def resumed(s: Step, landed: SignedTransaction): SignedTransaction = {
    settle(landed, replayed = live)
    signedInRun += 1
    println(s"FILEDGER|$runName|$step|${s.card}|${s.label}|-|-|resumed, not counted")
    landed
  }

  private def run(s: Step): SignedTransaction = {
    val before = saved(step)
    if (before.isDefined) {
      println(f"  saved ${s.by.display}%-8s [${s.card}] ${s.label}")
      return resumed(s, land(before.get, s.label))
    }
    if (live) arrive(s.height)
    Try {
      varOrder = Map.empty
      val (t0, ins0, p0) = build(s, pinned = !live)
      val sig0 = signAccepted(p0, t0)
      varOrder = if (live) jsonVarOrder(sig0.toJson(false)) else Map.empty
      if (varOrder.isEmpty) (sig0, t0, ins0) else {
        val (t, ins, p) = build(s, pinned = false)
        val again = signAccepted(p, t)
        varOrder = Map.empty
        (again, t, ins)
      }
    } match {
      case Success((signed, t, ins)) =>
        if (live) {
          keep(step, signed)
          println(f"  built ${s.by.display}%-8s [${s.card}] ${s.label}")
          val landed = land(signed, s.label)
          if (landed ne signed) return resumed(s, landed)
        }
        settle(signed)
        signedInRun += 1
        highest = math.max(highest, t.height)
        val boxes = outsOf(signed)
        val thin = boxes.zipWithIndex.filter { case (b, _) => b.getValue < b.getBytes.length * minPerByte || b.getBytes.length > MaxBox }
        val note = if (thin.isEmpty) "" else {
          failures :+= s"${s.label}: output(s) ${thin.map(_._2).mkString(",")} below the minimum value for their size, or over $MaxBox bytes"
          "  BOX UNDER MINIMUM OR OVERSIZE: " + thin.map { case (b, i) => s"#$i ${b.getValue} for ${b.getBytes.length} bytes" }.mkString(" ")
        }
        println(f"  ok    h=${t.height}%-8d cost=${signed.getCost}%-7d bytes=${signed.toBytes.length}%-5d ${s.by.display}%-8s [${s.card}] ${s.label}$note")
        ledger(s, ins, signed)
        signedTxs :+= Built(runName, s.label, signed, ins)
        signed
      case Failure(e) =>
        failures :+= s"${s.label}: rejected, ${first(e)}"
        println(f"  FAIL  h=${s.height}%-8d ${s.by.display}%-8s [${s.card}] ${s.label}: ${first(e)}")
        throw new RuntimeException(s"stopped at: ${s.label}", e)
    }
  }

  /**
   * Builds a transaction that is never sent. It may use stand-in boxes, which are then forgotten: the wallets
   * need not hold what only such a transaction would spend.
   */
  private def unsent[A](body: => A): A = {
    val (heldPurse, heldNames, allowed) = (purse, standIns, allowStandIns)
    allowStandIns = true
    try body finally { purse = heldPurse; standIns = heldNames; allowStandIns = allowed }
  }

  /** On a resumed run, a control of a step that is already signed: it was checked then, and the heights have moved on. */
  private def past(s: Step): Boolean = {
    val done = isSaved(step + 1)
    if (done) println(s"  skip  ${s.by.display} [${s.card}] ${s.label} (the next step is already signed)")
    done
  }

  /** Must be refused at signing: a control that the acceptance beside it means something. Never sent. */
  protected def no(s: Step): Unit = if (!past(s))
    unsent(signRefused { val (t, _, p) = build(s, pinned = true); (t, p) }) match {
      case None =>
        failures :+= s"${s.label}: expected a refusal, was accepted"
        println(f"  FAIL  h=${s.height}%-8d ${s.by.display}%-8s [${s.card}] ${s.label}: accepted, expected a refusal")
      case Some(why) =>
        refusals :+= s.label
        println(f"  no    h=${s.height}%-8d ${s.by.display}%-8s [${s.card}] ${s.label} (${why.take(60)})")
    }

  /** Must sign, and is never sent or kept: the accepted twin of a control, so the refusal is the height's. */
  protected def twin(s: Step): Unit = if (!past(s))
    unsent(Try { val (t, _, p) = build(s, pinned = true); p.sign(t.unsigned) }) match {
      case Success(_) => println(f"  twin  h=${s.height}%-8d ${s.by.display}%-8s [${s.card}] ${s.label} (signs; not sent)")
      case Failure(e) =>
        failures :+= s"${s.label}: expected to sign, ${first(e)}"
        println(f"  FAIL  h=${s.height}%-8d ${s.by.display}%-8s [${s.card}] ${s.label}: ${first(e)}")
    }

  // ─── the ledger ──────────────────────────────────────────────────────────

  private def ledger(s: Step, ins: Seq[InputUTXO], tx: SignedTransaction): Unit = {
    val outs = outsOf(tx)
    Roles.map(_._1).filter(actors.contains).map(actors).foreach { a =>
      val tree = a.tree.ergoTree
      val in = ins.filter(_.input.getErgoTree == tree)
      val out = outs.filter(_.getErgoTree == tree)
      val dErg = out.map(_.getValue.longValue).sum - in.map(_.value).sum
      val dUsd = out.flatMap(_.getTokens.asScala).filter(_.getId == SigUSD).map(_.getValue.longValue).sum -
        in.map(b => usdIn(b.tokens)).sum
      val dFree = out.map(b => InputUTXO(b)).filter(plain).map(_.value).sum - in.filter(plain).map(_.value).sum
      Seq("ERG" -> dErg, "SIGUSD" -> dUsd).foreach { case (asset, d) =>
        val key = (a.tag, asset)
        val c = cum.getOrElse(key, 0L) + d
        cum += key -> c
        // The wallet must hold what the step asks of it before the step's own outputs come back.
        val before = free.getOrElse(key, 0L)
        val least = if (a.role == s.by.role) math.min(c, before - asked.getOrElse(asset, 0L)) else c
        low += key -> math.min(low.getOrElse(key, 0L), least)
        free += key -> (before + (if (asset == "ERG") dFree else d))
        if (d != 0L) println(s"FILEDGER|$runName|$step|${s.card}|${s.label}|${a.tag}|$asset|$d")
      }
    }
  }

  protected def beginRun(name: String, title: String): Unit = {
    runName = name
    step = 0
    signedInRun = 0
    cum = Map.empty
    low = Map.empty
    free = Map.empty
    spare = Map.empty
    println(s"\nRUN $name  $title")
  }

  /** The last height a repayment can be built at from the need and the spare, per run in which Alice repays early. */
  protected var spareUntil: Map[String, Int] = Map.empty

  protected def endRun(): Unit = {
    val rows = for {
      (role, _) <- Roles if actors.contains(role)
      asset <- Seq("ERG", "SIGUSD")
    } yield {
      val key = (actors(role).tag, asset)
      key -> (-low.getOrElse(key, 0L), cum.getOrElse(key, 0L))
    }
    rows.foreach { case ((tag, asset), (short, net)) => println(s"FINEED|$runName|$tag|$asset|$short|$net") }
    needs += runName -> rows.toMap
    spare.toSeq.sortBy(_._1).foreach { case ((tag, asset), more) => println(s"FISPARE|$runName|$tag|$asset|$more") }
    spares += runName -> spare
  }

  /** What `wallets` lack of a finished run's FINEED and FISPARE figures together, where it has both. */
  protected def lacking(run: String, wallets: Map[String, Seq[InputUTXO]]): Seq[String] = for {
    (role, _) <- Roles
    a <- actors.get(role).toSeq
    asset <- Seq("ERG", "SIGUSD")
    more <- spares.getOrElse(run, Map.empty).get((a.tag, asset)).toSeq
    boxes = wallets.getOrElse(role, Seq.empty).filter(plain)
    have = if (asset == "ERG") boxes.map(_.value).sum else boxes.map(b => usdIn(b.tokens)).sum
    need = needs(run)((a.tag, asset))._1 + more
    if have < need
  } yield s"${a.tag}: $asset short by ${need - have} of the $need ${if (asset == "ERG") "nanoERG" else "raw units"} the run may need when it is late"

  // ─── bonds ───────────────────────────────────────────────────────────────

  protected case class Bond(w: W, asset: ErgoId, origin: InputUTXO, bond: InputUTXO, held: InputUTXO)

  protected def out(tx: SignedTransaction, i: Int): InputUTXO = InputUTXO(outsOf(tx)(i))
  protected def startOf(b: InputUTXO): Int = r9(b)(1).toInt

  protected def couponOf(principal: Long): Long = math.max(principal * 5L / 100L, 1L)

  /** Collateral worth 150% of `repayment` raw SigUSD at `price` nanoERG per USD. */
  protected def cover150(price: Long, repayment: Long): Long = (BigInt(price) * repayment * 15000L / 1000000L).toLong

  /** Collateral worth 200% of `repayment` raw SigUSD at `price` nanoERG per USD. */
  protected def cover200(price: Long, repayment: Long): Long = (BigInt(price) * repayment / 50L).toLong

  /** `cover200` and the 0.6 ERG the collateral policy asks for beside its floor: the lender's reserve and the bounty of a Record. */
  protected def coverPolicy(price: Long, repayment: Long): Long =
    cover200(price, repayment) + batchingFee + FiStandardSpecBase.RecordBounty

  /**
   * Order R4: `repayment` (raw SigUSD), 1000000 nanoERG beside the principal and as the floor,
   * fixed maturity, the order's expiry fee at the floor, then the coupon schedule from `first`; with a covenant ratio a
   * 30-block cure window and a 720-block oracle age.
   */
  protected def termsOf(maturity: Long, expiry: Long, ratio: Long, repayment: Long, first: Int = FirstOffset): Seq[Long] =
    Seq(repayment, minBox, minBox, maturity, expiry, batchingFee, 0L, couponOf(principalUnits), Coupons,
      first.toLong, if (ratio > 0L) CovenantPeriod.toLong else Period.toLong,
      if (ratio > 0L) CovenantPeriod.toLong else Grace.toLong, ratio, if (ratio > 0L) CureWindow else 0L,
      if (ratio > 0L) OracleAge else 0L)

  protected def worldOf(h: Int, maturity: Long, ratio: Long, collateral: Long, repayment: Long, first: Int = FirstOffset): W =
    W(chain, TokenBond, h + 2, maturity, termsOf(maturity, h + 200L, ratio, repayment, first), collateral, Seq.empty)

  /** The repayment of a bond Bob's offer pays the principal for. */
  protected def offeredRepayment: Long = principalUnits + BatcherUsd

  /** Stops a run whose bond `u` would be over the size a builder may give it. */
  protected def fits(u: UTXO): UTXO = {
    val n = bareBytes(chain, u)
    require(n <= FiStandardPricing.MaxFillBytes, s"the bond would be $n bytes without its reference, over ${FiStandardPricing.MaxFillBytes}")
    u
  }

  /**
   * What an order names beside its terms: a fill guard (none given: the always-true one on a covenant order) and, on a
   * priced order, the yield line in R9 and the least principal in R5, raw SigUSD.
   */
  protected case class Quote(guard: Contract = null, line: Seq[Long] = Seq.empty, least: Long = 0L) {
    def priced: Boolean = line.nonEmpty
    def name: String = if (priced) "priced order" else "order"
  }

  protected def standardGuard: Contract = mk(chain).token.guard
  protected def standardPolicy: Contract = mk(chain).token.policy

  /** The builders' order of `w` and its fill lending `amount`, on a stand-in order id. */
  protected def quoted(w: W, q: Quote, amount: Long): FiFill =
    if (!q.priced) fillOf(w, guard = q.guard) else {
      val f = pricedFill(w, amount, q.line, guard = q.guard)
      f.copy(order = f.order.withRegNum(5, app.Protocol.tokensValue(Seq(Token(SigUSD, q.least)))))
    }

  /** Whether an order of `w` posted now is too close to its expiry, or to the last start its coupon schedule allows. */
  protected def tooLate(now: Int, w: W): Boolean =
    now + FillRoom >= w.terms(4) || now + StartRoom >= FiStandardPricing.lastStart(w.terms)

  /**
   * Before the next step, unless it is in a block or on its way to one: refuses to go on with an order that can hardly be
   * filled any more. The step, if saved, is set aside unsent, and `offer`, already on chain for the order, is cancelled.
   */
  protected def canStillFill(now: Int, w: W, offer: Option[InputUTXO] = None): Unit = {
    // On this path the next step is the offer's cancel, not the order.
    val closing = offer.isDefined && path.contains(PathLate)
    if (closing || (tooLate(now, w) && !underway(step + 1))) {
      if (!closing) {
        if (isSaved(step + 1)) drop(step + 1)
        if (offer.isDefined) takePath(PathLate)
      }
      val rest = offer.fold("") { o =>
        Try(cancelOffer(now, o)) match {
          case Success(Some(_)) => s" Bob's lend offer ${o.id} was cancelled."
          case Success(None) => s" Bob's lend offer ${o.id} was already spent by another transaction."
          case Failure(e) => s" Left on chain: ${offerLeft(o)}. Its cancel failed: ${first(e)}."
        }
      }
      sys.error(s"too late, nothing new was posted: the order would expire at ${w.terms(4)}, the last start its coupon schedule allows is " +
        s"${FiStandardPricing.lastStart(w.terms)}, and it is $now.$rest Start the $runName run again in a new state directory")
    }
  }

  /** `offer`: the lend offer already posted to fill this order, if any. */
  protected def postOrder(planned: Int, w: W, q: Quote = Quote(), offer: Option[InputUTXO] = None): InputUTXO = {
    val now = arrive(planned)
    canStillFill(now, w, offer)
    val box = quoted(w, q, principalUnits).order
    val problems = FiStandardPricing.orderProblems(box, alice.tree.propBytes, priced = q.priced,
      standardGuard.hashedValueBytes, fiMarket(w).yieldOrder.hashedValueBytes)
    require(problems.isEmpty, s"Alice's order could not fill or come back: ${problems.mkString("; ")}")
    val guarded = q.guard != null && q.guard.hashedValueBytes.sameElements(standardGuard.hashedValueBytes)
    (FiStandardPricing.orderWarnings(w.terms) ++
      (if (q.priced) FiStandardPricing.parWarnings(w.terms, q.least, q.line, now, guarded) else Nil)).foreach(x => println(s"  note: $x"))
    if (FiStandardPricing.claimWindow(w.terms) <= 0L)
      println("  note: a borrower who pays each coupon in the last block allowed leaves no block to claim in; the coupons then come with the settlement")
    out(ok(Step("1", s"Alice posts the ${q.name}", alice, now, Seq.empty, Seq(box.setCreationHeight(now)))), 0)
  }

  /** Alice posts the order and takes it back in the next step: the refund names the order and holds all of it. */
  protected def postAndCancel(planned: Int, w: W, q: Quote): Unit = {
    val order = postOrder(planned, w, q)
    val now = arrive(planned + 1)
    val refund = cancelRefund(order, alice.tree)
    def cancel(label: String, outs: UTXO*): Step =
      Step("-", label, alice, now, Seq(vars(order, Seq(0 -> int(0)))), outs, cosign = true)
    no(cancel(s"control: Alice cancels the ${q.name} with a refund 1 nanoERG short", refund.subValue(1L)))
    no(cancel(s"control: Alice cancels the ${q.name} with no refund output, all of it in her change"))
    ok(cancel(s"Alice cancels the ${q.name}, all of it back at her script", refund))
  }

  /** The fill's unit, bond and principal for `order`, started at `start`: `quoted`, re-targeted at the real asset. */
  protected def fillOuts(w: W, order: InputUTXO, start: Int, holder: Actor, q: Quote = Quote(),
                         amount: Long = principalUnits): (W, UTXO, UTXO, UTXO) = {
    val ws = startedAt(w, start)
    val f = quoted(ws, q, amount)
    val asset = order.id
    (ws, f.unit.setTokens(Token(asset, 1L)).setContract(holder.tree),
      fits(f.bond.setTokens(Token(asset, 2L) +: ws.collateral: _*).withRegNum(4, bytesValue(asset.getBytes))),
      f.principal.withRegNum(4, bytesValue(asset.getBytes)))
  }

  /** The order spent by a fill, with the variables the builders' fill gives it: 1 the guard, 2 a priced order's yield expression. */
  protected def orderSpend(w: W, order: InputUTXO, q: Quote = Quote()): InputUTXO = {
    if (q.priced) {
      val named = order.registers(4).getValue.asInstanceOf[Coll[Coll[Byte]]](0).toArray
      val problems = FiStandardPricing.pricingProblems(named, fiMarket(w).yieldOrder.hashedValueBytes)
      require(problems.isEmpty, s"the order is not priced by the expression the fill runs: ${problems.mkString("; ")}")
    }
    order.setCtxVars(orderInput(quoted(w, q, principalUnits)).ctxVars: _*)
  }

  /** `by` fills `order` directly, lending `amount`; `data` holds the oracle box when the order's guard reads one. */
  protected def directFill(at: Int, label: String, w: W, order: InputUTXO, by: Actor, q: Quote = Quote(),
                           data: Seq[InputUTXO] = Seq.empty, amount: Long = principalUnits): Step = {
    val (_, held, bond, principal) = fillOuts(w, order, at, by, q, amount)
    Step("2a", label, by, at, Seq(orderSpend(w, order, q)), Seq(held, bond, principal), data = data)
  }

  protected def fillDirect(planned: Int, w: W, order: InputUTXO, by: Actor, q: Quote = Quote(),
                           data: => Seq[InputUTXO] = Seq.empty): Bond = {
    val t = showing(orderLeft(order, w), order)(Some(directFill(arrive(planned), s"${by.display} fills the order directly", w, order, by, q, data))).get
    val b = out(t, 1)
    Bond(startedAt(w, startOf(b)), order.id, order, b, out(t, 0))
  }

  /**
   * Bob's FI lend offer for exactly one fill at the principal, which must take it whole: its capital is the principal
   * and the batcher's raw SigUSD, its refund fee at the floor, its nanoERG budget what one fill lets out (the new-bond
   * fill with the bond's reserve, or a purchase), scaled for the price's part of the capital.
   */
  protected def offerBox(w: W, bounds: Bounds, policy: Contract, primary: Boolean, expiry: Long): UTXO = {
    val ergOut = minBox + (if (primary) batchingFee + minBox else minBox)
    val capital = principalUnits + BatcherUsd
    val terms = offerTerms(chain, TokenBond, OTerms(batcherFee = OfferFee, reserve = batchingFee, expiry = expiry, maxAge = OracleAge,
      minFillBps = 10000L, rewardBudget = FiStandardPricing.rewardFor(principalUnits, BatcherUsd)))
      .updated(11, capital).updated(12, FiStandardPricing.budgetFor(ergOut, principalUnits, capital))
    val value = ergOut + minBox + OfferFee
    val problems = FiStandardPricing.tokenOfferProblems(terms, ergOut, value)
    require(problems.isEmpty, s"Bob's offer could not fill: ${problems.mkString("; ")}")
    if (policy.hashedValueBytes.sameElements(fiMarket(w).policy.hashedValueBytes)) {
      val least = FiStandardPricing.leastTermProblems(terms, bounds.values, newBonds = primary)
      require(least.isEmpty, s"no bond meets Bob's offer: ${least.mkString("; ")}")
    }
    val box = fiOffer(w, OTerms(), bounds, policy).setValue(value)
      .setTokens(Token(SigUSD, capital)).withRegNum(5, longsValue(terms: _*))
    val owner = FiStandardPricing.offerOwnerProblems(box.registers, hashOf(bob.tree))
    require(owner.isEmpty, s"Bob's offer could not come back to him: ${owner.mkString("; ")}")
    box
  }

  protected def postOffer(planned: Int, w: W, bounds: Bounds, policy: Contract, primary: Boolean, expiry: Long): InputUTXO = {
    val now = arrive(planned)
    out(ok(Step("-", "Bob posts an FI lend offer for the principal and the batcher's fee", bob, now, Seq.empty,
      Seq(offerBox(w, bounds, policy, primary, expiry)))), 0)
  }

  /** Charlie fills the order from the offer: offerFillTx's outputs. `data` is the oracle box when the guard or the policy reads one. Returns the bond and the offer's continuation. */
  protected def fillFromOffer(planned: Int, w: W, order: InputUTXO, offer: InputUTXO, policy: Contract, q: Quote = Quote(),
                              data: => Seq[InputUTXO] = Seq.empty): (Bond, InputUTXO) = {
    val in = offer.withCtxVar(0.toByte, ErgoValue.of(3)).withCtxVar(1.toByte, liqVar(policy))
    val o = offer.toUTXO
    def fill: Step = {
      val now = arrive(planned)
      val (ws, held, bond, principal) = fillOuts(w, order, now, bob, q)
      val price = priceOf(ws)
      val ergOut = ergOutOf(ws, o, price, primary = true)
      Step("2b", s"Charlie fills the order from Bob's lend offer, keeping $BatcherUsd raw SigUSD and paying the miner fee", charlie, now,
        Seq(orderSpend(w, order, q), in), Seq(offerDelivery(held, in.id), bond, principal, continuationOf(ws, o, in.id, ergOut, price)), data = data)
    }
    val t = showing(s"${orderLeft(order, w)}; ${offerLeft(offer)}", order)(Some(fill)).get
    val b = out(t, 1)
    (Bond(startedAt(w, startOf(b)), order.id, order, b, out(t, 0)), out(t, 3))
  }

  /**
   * Pay the next coupon: the first Pay creates the bond's pot, a later one adds to `pot`. The bond is the first input,
   * so the first Pay's pot NFT takes its box id. Returns the bond and the pot.
   */
  protected def pay(card: String, planned: Int, b: Bond, pot: Option[InputUTXO]): (Bond, InputUTXO) = {
    val now = arrive(planned)
    val k = r9(b.bond)(3)
    val potOut = pot.fold(potBox(b.w, nft = b.bond.id, asset = b.asset))(potNext(b.w, _, b.w.coupon))
    val t = ok(Step(card, s"Alice pays coupon $k" + (if (pot.isEmpty) ", creating the coupon pot" else " into the coupon pot"),
      alice, now, vars(b.bond, Seq(4 -> int(0))) +: pot.toSeq, Seq(paid(b.w, b.bond, now), potOut), cosign = true))
    (b.copy(bond = out(t, 0)), out(t, 1))
  }

  /** The holder's unit box after a transaction: its output at `who` holding the asset. */
  protected def heldBy(t: SignedTransaction, asset: ErgoId, who: Actor): InputUTXO =
    outsOf(t).map(x => InputUTXO(x)).find(x => x.contract == who.tree && x.tokens.exists(_.id == asset)).get

  /** Waits until `pot` can be claimed, 16 blocks after its stamp. */
  protected def arriveClaimable(pot: InputUTXO): Int = {
    println(s"        the coupon pot, stamped at ${pot.input.getCreationHeight}, can be collected from height ${claimableAt(pot)}")
    arrive(claimableAt(pot))
  }

  /**
   * The unit holder claims every coupon in the pot, as soon as its wait is over, the live bond as a data input.
   * Returns the bond and the pot.
   */
  protected def claimCoupons(b: Bond, pot: InputUTXO, who: Actor): (Bond, InputUTXO) = {
    val coupons = sigUsd(pot.tokens)
    val t = showing(bondLeft(b, Some(pot)), pot)(Some(Step("4", s"${who.display} claims from the coupon pot with the bond unit ($coupons raw SigUSD)",
      who, arriveClaimable(pot), Seq(pot, b.held), Seq(claimedPot(pot, r9(b.bond)(3)), UTXO(who.tree, b.held.value, b.held.tokens),
        UTXO(who.tree, minBox, Seq(Token(SigUSD, coupons)))), data = Seq(b.bond)))).get
    (b.copy(held = heldBy(t, b.asset, who)), out(t, 0))
  }

  protected def repayIn(b: InputUTXO): InputUTXO = vars(b, Seq(1 -> int(0), 2 -> int(1)))

  // What each box is and who can spend it, for a run that stops.
  protected def orderLeft(o: InputUTXO, w: W): String =
    s"the order ${o.id} (Alice can cancel it at any height; from ${w.terms(4)} anyone can refund it to her, keeping up to 0.1 ERG)"
  protected def offerLeft(o: InputUTXO): String =
    s"the lend offer ${o.id} (Bob can cancel it at any height; from ${offerTermsOf(o.toUTXO)(6)} anyone can refund it to him, keeping up to 0.1 ERG)"
  protected def askLeft(a: InputUTXO): String =
    s"the ask ${a.id} holding the unit (Erin can cancel it at any height; anyone can buy the unit at its price before " +
      s"${a.parseCollReg[Long](1)(3)}, and send it back to her from then on)"
  protected def bondLeft(b: Bond, pot: Option[InputUTXO]): String = {
    val st = r9(b.bond)
    val until = Seq(if (st(3) < r6(b.bond)(8)) missOf(b.bond) else st(2), if (st(5) > 0L) st(5) else Long.MaxValue).min
    s"the bond ${b.bond.id} (Alice can repay it before $until" + (if (pot.isDefined) ", with the pot as an input and its NFT burned" else "") +
      "; from then on anyone can liquidate it, and the collateral goes to the unit's holder)" +
      pot.map(p => s"; the coupon pot ${p.id} (the unit's holder can claim from it; what is left goes into the settlement)").getOrElse("")
  }

  /** What a repayment built at `h` pays: what the bond asks until `RepayAhead` blocks later. */
  protected def repayAmount(b: InputUTXO, h: Int): Long = (h to h + RepayAhead).map(owedAt(b, _)).max

  /** Alice's repayment at `at`; `pot`, when the bond has one, is swept into the settlement and its NFT burned. */
  protected def repayStep(at: Int, label: String, b: Bond, pot: Option[InputUTXO]): Step =
    Step("8", label, alice, at, repayIn(b.bond) +: pot.toSeq,
      Seq(onTop(paying(b.w, b.bond, repayAmount(b.bond, at)), pot.toSeq), returned(b.w, b.bond)), burn = pot.map(_.tokens.head).toSeq, cosign = true)

  protected def repay(planned: Int, b: Bond, pot: Option[InputUTXO]): SignedTransaction = {
    // Interest grows while the run is late: by at most one coupon a period, and a covenant bond's grace is a second period.
    val more = if (b.w.terms(10) == CovenantPeriod) 2L * b.w.coupon else b.w.coupon
    spare += (alice.tag, "SIGUSD") -> more
    val now = arrive(planned)
    if (!live) {
      val miss = if (r9(b.bond)(3) < r6(b.bond)(8)) missOf(b.bond).toInt else r9(b.bond)(2).toInt
      val until = (now until miss).takeWhile(h => repayAmount(b.bond, h) <= repayAmount(b.bond, now) + more).last
      spareUntil += runName -> until
      println(s"  Alice's spare of $more raw SigUSD holds for a repayment built up to height $until, ${until - startOf(b.bond)} blocks after the start; " +
        s"the bond can be repaid before $miss")
    }
    ok(repayStep(now, "Alice repays early", b, pot))
  }

  /** The holder burns the 3 units and takes everything the settlement box holds. */
  protected def burnUnits(planned: Int, b: Bond, settlement: InputUTXO, who: Actor): SignedTransaction = {
    val now = arrive(planned)
    ok(Step("9", s"${who.display} burns the 3 units for the settlement", who, now, Seq(settlement, b.held),
      Seq(UTXO(who.tree, settlement.value, settlement.tokens.drop(1))), burn = Seq(Token(b.asset, 3L))))
  }

  protected def liquidationIn(b: Bond): InputUTXO = vars(b.bond, Seq(0 -> liqVar(fi(chain).payout), 1 -> int(0)))

  /** Bob takes back what is left of his offer; None when another transaction has spent it, which closes it too. */
  protected def cancelOffer(planned: Int, left: InputUTXO): Option[SignedTransaction] = {
    val now = arrive(planned)
    def gone(by: String): Option[SignedTransaction] = {
      println(s"  note: Bob's lend offer ${left.id} was already spent by another transaction, $by: there is nothing to cancel")
      None
    }
    foreignSpend(left) match {
      case Some(by) => gone(by)
      case None =>
        try Some(ok(Step("-", "Bob cancels what is left of his offer", bob, now, Seq(vars(left, Seq(0 -> int(0)))), Seq(cancelRefund(left, bob.tree)),
          cosign = true)))
        catch { case e: InputSpent if e.box == left.id.toString => undo(); gone(e.by) }
    }
  }

  /** The schedule's miss height for the next unpaid coupon of `b`. */
  protected def missOf(b: InputUTXO): Long = {
    val st = r9(b)
    val t = r6(b)
    st(1) + t(9) + st(3) * t(10) + t(11)
  }

  /**
   * The first checkpoint at or after `from` where Record breach can land: in [due(k), due(k) + grace],
   * below maturity - 720, before the quiet zone [m - min(720, grace / 2), m) of the next unpaid coupon and
   * so before that coupon's miss height m. `margin` blocks are kept back at the window's end, and `lead`
   * blocks before m (for the cure and the repayment, which must land before m).
   */
  protected def recordable(b: InputUTXO, from: Int, margin: Int, lead: Int = 0): Option[(Long, Int)] = {
    val st = r9(b)
    val t = r6(b)
    val firstDue = st(1) + t(9)
    val count = t(8)
    val miss = missOf(b)
    val quietFrom = if (st(3) < count) miss - math.min(720L, t(11) / 2L) else Long.MaxValue
    (st(4) + 1L until count).iterator.map { k =>
      val cp = firstDue + k * t(10)
      val lo = math.max(cp, from.toLong)
      val hi = math.min(Seq(cp + t(11), st(2) - 721L, quietFrom - 1L).min - margin, miss - lead)
      (k, lo, hi)
    }.collectFirst { case (k, lo, hi) if lo <= hi => (k, lo.toInt) }
  }

  /** The covenant's test, here: is `value - fee` nanoERG below `ratio` of the repayment at `price`? */
  protected def below(collateral: Long, price: Long, ratio: Long): Boolean =
    BigInt(collateral) * 100L * 10000L < BigInt(price) * principalUnits * ratio

  protected def priceIn(pool: InputUTXO): Long = pool.parseReg[Long](0)

  // ─── the six runs ────────────────────────────────────────────────────────

  /** Bond A: covenant, direct fill, coupon 0, the holder's claim, coupon 1, breach, cure, early repayment, burn. */
  protected def cycleRun(h: Int, price: Long, pricing: () => InputUTXO): Unit = {
    beginRun("cycle", "bond A: covenant below its ratio, direct fill, two coupons, a claim, breach, cure, early repayment")
    val coll0 = math.max((BigInt(price) * principalUnits / 100L).toLong, oneErg)
    val cover = (BigInt(coll0) * 1000000L / (BigInt(price) * principalUnits)).toLong
    // 150%, or half as much again as the cover when 1 ERG covers more than 100%: the bond starts a third short.
    val ratio = if (cover * 3L / 2L < 15000L) 15000L else cover * 3L / 2L + 1L
    println(f"  collateral ${coll0 / 1e9}%.4f ERG = $cover bps of the repayment at the oracle price; covenant ratio $ratio bps")
    val w = worldOf(h, h + 2000L, ratio, coll0, principalUnits)
    val order = postOrder(h + 1, w)
    var b = fillDirect(h + 2, w, order, bob)
    val s = startOf(b.bond)
    val (b1, pot0) = pay("3a", s + 1, b, None)
    b = b1
    val usd = sigUsd(pot0.tokens)
    no(Step("4", "control: Alice takes the coupon pot without the bond unit", alice, s + 2, Seq(pot0),
      Seq(claimedPot(pot0, r9(b.bond)(3)), UTXO(alice.tree, minBox, Seq(Token(SigUSD, usd)))), data = Seq(b.bond), cosign = true))
    no(Step("4", "control: Alice takes 1 raw SigUSD out of the coupon pot, re-creating the rest", alice, s + 2,
      Seq(pot0), Seq(pot0.toUTXO.setTokens(pot0.tokens.head, Token(SigUSD, usd - 1L)),
        UTXO(alice.tree, minBox, Seq(Token(SigUSD, 1L)))), data = Seq(b.bond), cosign = true))
    val (claimed, emptied) = claimCoupons(b, pot0, bob)
    val collected = emptied.input.getCreationHeight
    val (b2, pot1) = pay("3b", collected + 1, claimed, Some(emptied))
    b = b2
    println(s"  SKIPPED [10] Alice's voluntary top-up: Recollateralize opens at start + 60 = ${s + 60}, after the" +
      " repayment this run plans.")

    // [5] Record breach, at the first checkpoint whose window is still open.
    val planned = collected + 2
    val fee = r9(b.bond)(0)
    val bounty = math.min(FiStandardSpecBase.RecordBounty, b.bond.value - fee - minBox)
    def recordIn(x: InputUTXO): InputUTXO = vars(x, Seq(6 -> int(0), 8 -> covVar(b.w.covenant)))
    var (now, pool) = (planned, null: InputUTXO)
    def recordStep: Step = {
      val resumed = isSaved(step + 1)
      val (k, at) = if (resumed) (0L, planned) else {
        val from = if (live) chainHeight() + 1 else planned
        recordable(b.bond, from, if (live) 3 else 0, if (live) 20 else 0).getOrElse(
          sys.error(s"no checkpoint left to record a breach at: the windows close and coupon 2 is missed at ${missOf(b.bond)}"))
      }
      if (!resumed && at > planned) println(s"  the checkpoint $k window: recording at $at")
      now = arrive(at)
      pool = pricing()
      if (!resumed && !below(b.bond.value - fee, priceIn(pool), ratio))
        sys.error(s"the bond is not below its ratio at the oracle price ${priceIn(pool)}: ERG has risen too far since the order")
      Step("5", s"Charlie records a breach at checkpoint $k, keeping the bounty", charlie, now,
        Seq(recordIn(b.bond)), Seq(recorded(b.w, b.bond, now, k, now + CureWindow + 8L).subValue(bounty)), data = Seq(pool))
    }
    val rec = showing(bondLeft(b, Some(pot1)), b.bond)(Some(recordStep)).get
    b = b.copy(bond = out(rec, 0))
    val kept = r9(b.bond)(4)
    val deadline = r9(b.bond)(5)
    no(Step("5", s"control: a second Record at checkpoint $kept", charlie, now, Seq(recordIn(b.bond)),
      Seq(recorded(b.w, b.bond, now, kept, now + CureWindow + 8L).subValue(bounty)), data = Seq(pool)))

    // [6] Cure: back above the ratio at the oracle price then, with 25% to spare.
    // Refused until HEIGHT > deadline - the cure window: 9 blocks after a Record that adds 8 to its deadline.
    var now2 = 0
    def cureStep: Step = {
      now2 = arrive((deadline - CureWindow + 1L).toInt)
      val pool2 = pricing()
      if (!isSaved(step + 1) && now2 >= deadline) sys.error(s"the cure deadline $deadline has passed")
      val held = b.bond.value - fee
      val target = ((BigInt(priceIn(pool2)) * principalUnits * ratio * 5L + 4L * 1000000L - 1L) / (4L * 1000000L)).toLong
      val add = math.max(target - held, 1L)
      // The target follows the oracle price, which may rise before the cure is built.
      spare += (alice.tag, "ERG") -> ((BigInt(target) * 15L + 99L) / 100L).toLong
      Step("6", f"Alice cures, adding ${add / 1e9}%.4f ERG", alice, now2,
        Seq(vars(b.bond, Seq(7 -> int(0), 8 -> covVar(b.w.covenant)))),
        Seq(fits(succ(b.bond, r9(b.bond).updated(5, 0L), now2).addValue(add))), data = Seq(pool2), cosign = true)
    }
    val cure = showing(bondLeft(b, Some(pot1)), b.bond)(Some(cureStep)).get
    b = b.copy(bond = out(cure, 0))
    val rep = repay(now2 + 1, b, Some(pot1))
    burnUnits(now2 + 2, b, out(rep, 0), bob)
    endRun()
  }

  /** Bond B: no covenant; an offer fill, coupon 0, coupon 1 missed, liquidation sweeping the pot, burn, cancel. */
  protected def liquidateRun(h: Int, price: Long): Unit = {
    beginRun("liquidate", "bond B: no covenant, filled from Bob's lend offer, coupon 0 paid, coupon 1 missed, liquidated")
    val w = worldOf(h, h + 200L, 0L, cover150(price, offeredRepayment), offeredRepayment)
    val policy = alwaysTrue(chain)
    val bounds = Bounds(couponOf(principalUnits), Coupons, 1000L, Grace.toLong, 1000L)
    val offer = postOffer(h + 1, w, bounds, policy, primary = true, h + 400L)
    val order = postOrder(h + 1, w, offer = Some(offer))
    val (filled, left) = fillFromOffer(h + 2, w, order, offer, policy)
    val (b, pot) = pay("3a", startOf(filled.bond) + 1, filled, None)
    val miss = missOf(b.bond).toInt
    def liquidateStep(at: Int, label: String): Step = Step("7", label, charlie, at, Seq(liquidationIn(b), pot),
      Seq(onTop(proceeds(b.w, b.bond), Seq(pot))), burn = Seq(pot.tokens.head), wallet = false)
    no(liquidateStep(miss - 1, "control: liquidation one block before coupon 1's miss height"))
    twin(repayStep(miss - 1, "twin: a repayment one block before the miss height", b, Some(pot)))
    no(repayStep(miss, "control: Alice repays at the miss height (refused while liquidatable)", b, Some(pot)))
    val now = arrive(miss)
    val liq = ok(liquidateStep(now, "Charlie liquidates from coupon 1's miss height, the pot swept in, keeping the reserve"))
    burnUnits(now + 1, b, out(liq, 0), bob)
    cancelOffer(now + 1, left)
    endRun()
  }

  /**
   * Bond C: direct fill, 1000 shares, 300 to David and 200 to Erin, coupon 0 collected from the pot into the share
   * vault, repaid, pulled, claimed. Its maturity is far enough off that the pot is not in the 720 blocks before it.
   */
  protected def sharesRun(h: Int, price: Long): Unit = {
    beginRun("shares", "bond C: no covenant, Bob's unit fractionalized into 1000 shares, coupon 0 collected, repaid, pulled")
    val w = worldOf(h, h + 2000L, 0L, cover150(price, principalUnits), principalUnits)
    val order = postOrder(h + 1, w)
    val b = fillDirect(h + 2, w, order, bob)
    val s = startOf(b.bond)
    var now = arrive(s + 1)
    val asked = requestBox(b.w, b.asset)
    val problems = FiStandardPricing.mintRequestProblems(asked.registers, asked.value, hashOf(bob.tree))
    require(problems.isEmpty, s"Bob's share request could not be minted or cancelled: ${problems.mkString("; ")}")
    FiStandardPricing.ownerWarnings(bob.tree.propBytes).foreach(x => println(s"  note: $x"))
    val req = out(ok(Step("12", s"Bob requests the FI share mint ($N shares)", bob, now, Seq(b.held), Seq(asked))), 0)
    now = arrive(s + 2)
    val mint = ok(Step("12", "Charlie runs the share mint", charlie, now, Seq(req),
      Seq(shareBox(b.w, req.id), freshVault(b.w, req, asset = b.asset)), wallet = false))
    val share = req.id
    var vault = out(mint, 1)
    now = arrive(s + 3)
    val split = ok(Step("-", "Bob sends 300 shares to David and 200 to Erin", bob, now, Seq(out(mint, 0)),
      Seq(UTXO(david.tree, minBox, Seq(Token(share, 300L))), UTXO(erin.tree, minBox, Seq(Token(share, 200L))),
        UTXO(bob.tree, minBox, Seq(Token(share, N - 500L))))))
    val (b1, pot) = pay("3a", s + 4, b, None)
    now = arriveClaimable(pot)
    def collectStep(label: String, data: Seq[InputUTXO]): Step = Step("13", label, charlie, now,
      Seq(vault.withCtxVar(0.toByte, int(0)), pot), Seq(absorbed(vault, pot), claimedPot(pot, r9(b1.bond)(3))), data = data)
    no(collectStep("control: the share vault collects from the pot with no bond shown", Seq.empty))
    val collected = showing(s"${bondLeft(b1, Some(pot))}; the share vault ${vault.id} holding the unit (the share holders claim from it once the bond is settled)", vault)(
      Some(collectStep(s"Charlie collects the coupon pot into the share vault, all of it " +
        s"(${payoutTok(pot)} raw SigUSD, ${payoutErg(pot)} nanoERG), and pays the miner fee", Seq(b1.bond)))).get
    vault = out(collected, 0)
    val at = now
    val source = out(repay(at + 1, b1, Some(out(collected, 1))), 0)
    now = arrive(at + 2)
    var pv = out(ok(Step("14", "Charlie pulls the settlement into the share vault, keeping the pull fee", charlie, now,
      Seq(vault.withCtxVar(0.toByte, int(0)), source), Seq(pulledBox(vault, source)), burn = Seq(Token(b.asset, 3L)),
      wallet = false)), 0)
    def partialStep(at: Int, v: InputUTXO, shares: InputUTXO, burned: Long, who: Actor): Step = {
      val outstanding = outstandingOf(v)
      val assets = v.tokens.drop(1)
      val paidErg = part(v.value, burned, outstanding)
      val paidTokens = assets.map(t => t.id -> part(t.amount, burned, outstanding)).filter(_._2 > 0L).map { case (i, a) => Token(i, a) }
      val kept = assets.map(t => t.id -> (t.amount - part(t.amount, burned, outstanding))).filter(_._2 > 0L).map { case (i, a) => Token(i, a) }
      Step("15", s"${who.display} claims with $burned shares", who, at,
        Seq(v.withCtxVar(0.toByte, int(1)).withCtxVar(1.toByte, int(0)), shares),
        Seq(tagged(who.tree, paidErg, v.id, paidTokens),
          UTXO(v.contract, v.value - paidErg, v.tokens.head +: kept,
            Seq(v.registers.head, longsValue(N, outstanding - burned, pullFee)) ++ v.registers.drop(2))),
        burn = Seq(Token(share, burned)))
    }
    now = arrive(at + 3)
    pv = out(ok(partialStep(now, pv, out(split, 0), 300L, david)), 1)
    now = arrive(at + 4)
    pv = out(ok(partialStep(now, pv, out(split, 1), 200L, erin)), 1)
    now = arrive(at + 5)
    ok(Step("15", s"Bob claims the rest with his ${outstandingOf(pv)} shares, burning the reserve", bob, now,
      Seq(pv.withCtxVar(1.toByte, int(0)), out(split, 2)), Seq(tagged(bob.tree, pv.value, pv.id, pv.tokens.drop(1))),
      burn = Seq(Token(share, outstandingOf(pv) + N + 1L))))
    endRun()
  }

  /**
   * Bond Y: covenant, Erin fills and lists the unit in the ZC priced ask under the accrued-interest pricing, coupon 0 is
   * paid into the pot, and Charlie matches Bob's offer, which names the standard collateral policy, to the ask; repaid.
   * The ask is listed before the Pay: it sells beside a pot with coupons in it only when it is older than the pot.
   * Once the ask asks more than the offer pays, or somebody else has spent the ask, there is no match: the run is closed (`closeSale`).
   */
  protected def saleRun(h: Int, price: Long, pricing: () => InputUTXO): Unit = {
    beginRun("sale", "bond Y: covenant, Erin fills, sells the unit with accrued interest and a paid coupon to Bob's lend offer, repaid early")
    val w = worldOf(h, h + 2000L, 15000L, coverPolicy(price, offeredRepayment), offeredRepayment, SaleFirst)
    val order = postOrder(h + 1, w)
    var b = fillDirect(h + 2, w, order, erin)
    val s = startOf(b.bond)
    val due = s + SaleFirst
    var now = arrive(s + 1)
    // Bob's offer pays the principal, whatever the block of the match: the clean price leaves room for the coupon in the
    // pot and for the interest up to SaleRoom blocks after coupon 0's due height.
    def interestAt(at: Int): Long = FiStandardPricing.accrued(b.w.terms, r9(b.bond).updated(3, 1L), at)
    val clean = principalUnits - b.w.coupon - interestAt(due + SaleRoom)
    require(clean > 0L, "the principal is too small to sell the unit with a coupon and its interest")
    val listing = askBox(Live(b.w, b.origin.bytes, b.bond, None, b.held, now), terms = Seq(clean, 1L, 1L, s + 400L, b.w.maturity))
      .withRegNum(4, bytesValue(hashOf(erin.tree))).setCreationHeight(now)
    val ask = out(ok(Step("-", s"Erin lists her unit in the priced ask at a clean price of $clean raw SigUSD", erin, now,
      Seq(b.held), Seq(listing))), 0)
    val (b1, pot) = pay("3a", s + 2, b, None)
    b = b1
    /** The ask's price at a height: clean, the coupon waiting in the pot, and the interest. */
    def asks(at: Int): Long = clean + b.w.coupon + interestAt(at)
    val policy = standardPolicy
    // An ask and an offer of one owner must not cross; these two owners' must, or no match could sign.
    val bid = offerTermsOf(offerBox(b.w, tightBounds(b.w), policy, primary = false, s + 400L))
    require(FiStandardPricing.crossingProblems(b.w.terms, r9(b.bond), bid, erg = false, at => asks(at.toInt), s + 400L, due + 1L).nonEmpty,
      "Bob's offer never pays what Erin's ask asks")
    val offer = postOffer(s + 3, b.w, tightBounds(b.w), policy, primary = false, s + 400L)
    // Erin and Bob may each have to cancel, which asks their wallets for a miner fee more than they hold by then.
    Seq(erin, bob).foreach(a => spare += (a.tag, "ERG") -> txFee)
    now = arrive(due + 1)
    val paidUnits = principalUnits
    /** Whether a match built now still lands at a price the offer pays; a match already signed is taken as it is. */
    def inTime: Boolean = isSaved(step + 1) || asks(now + RepayAhead) <= paidUnits
    // The ask's inputs as `askInput` gives them: 0 the payout's index, 2 the pricing expression.
    val askIn = ask.withCtxVar(0.toByte, ErgoValue.of(0)).withCtxVar(2.toByte, liqVar(askWith(b.w)))
    def bought(label: String, paid: Long, data: InputUTXO*): Step = Step("16", label, charlie, now, Seq(askIn),
      Seq(payoutBox(b.w, askIn.id, paid).setContract(erin.tree), UTXO(charlie.tree, minBox, ask.tokens)), data = data)
    if (path.isEmpty && inTime) {
      val asked = asks(now)
      twin(bought(s"twin: Charlie buys the unit from the ask himself at its price, $asked raw SigUSD", asked, b.bond, pot))
      no(bought("control: Charlie buys the unit 1 raw SigUSD under the ask's price", asked - 1L, b.bond, pot))
      no(bought("control: Charlie buys the unit without showing the coupon pot", asked, b.bond))
    }
    // buyTx's inputs and outputs: 0 the ask, 1 the offer; 0 payout, 1 delivery, 2 continuation; the bond, the pot and the
    // oracle box as data.
    val in = offer.withCtxVar(0.toByte, ErgoValue.of(2)).withCtxVar(1.toByte, liqVar(policy))
      .withCtxVar(2.toByte, ErgoValue.of(0)).withCtxVar(3.toByte, ErgoValue.of(0))
      .withCtxVar(4.toByte, bytesValue(b.origin.bytes))
      .withCtxVar(5.toByte, ErgoValue.of(1)).withCtxVar(7.toByte, ErgoValue.of(0))
    val o = offer.toUTXO
    val ergOut = ergOutOf(b.w, o, paidUnits, primary = false)
    def matchStep: Option[Step] = {
      now = arrive(due + 1)
      // Without the offer, taken by somebody else, there is nothing to match either.
      if (!inTime || (live && !isSaved(step + 1) && spentBy(offer.id.toString).isDefined)) None
      else Some(Step("16", s"Charlie matches Bob's offer against Erin's priced ask for $paidUnits raw SigUSD", charlie, now, Seq(askIn, in),
        Seq(payoutBox(b.w, askIn.id, paidUnits).setContract(erin.tree),
          offerDelivery(UTXO(bob.tree, minBox, Seq(Token(b.asset, 1L))), in.id),
          continuationOf(b.w, o, in.id, ergOut, paidUnits)), data = Seq(b.bond, pot, pricing())))
    }
    /** Somebody else spent the ask: the way on, saved before any further step. */
    def askTaken(by: String): String = {
      val p = if (unitAt(b.asset, erin).isDefined) PathBack else PathSold
      println(s"  the ask ${ask.id} was spent by another transaction, $by: the unit ${if (p == PathBack) "is back at Erin's script" else "was sold"}")
      takePath(p)
      p
    }
    /** A step that spends the ask: the transaction that did, None if there was none to build, or the way on after somebody else's. */
    def spendAsk(make: => Option[SignedTransaction]): Either[String, Option[SignedTransaction]] = foreignSpend(ask) match {
      case Some(by) => Left(askTaken(by))
      case None => try Right(make) catch { case e: InputSpent if e.box == ask.id.toString => undo(); Left(askTaken(e.by)) }
    }
    val sale = path match {
      case Some(p) if p == PathSold || p == PathBack => Left(p)
      case Some(p) if p == PathCancel => Right(None)
      case _ => spendAsk(showing(s"${askLeft(ask)}; ${offerLeft(offer)}; ${bondLeft(b, Some(pot))}", ask)(matchStep))
    }
    val ended = sale match {
      case Right(None) =>
        println("  CLOSING: there is no match any more. Erin cancels her ask")
        takePath(PathCancel)
        spendAsk(Some(ok(Step("-", "Erin cancels her ask, the unit back at her script", erin, arrive(now), Seq(ask),
          Seq(cancelRefund(ask, erin.tree)), cosign = true))))
      case x => x
    }
    ended match {
      // A match set aside earlier may be what spent the ask, even where the cancel was tried.
      case Right(Some(m)) if m.getSignedInputs.asScala.exists(_.getId == offer.id) =>
        if (path.contains(PathCancel)) takePath(PathMatch)
        b = b.copy(held = out(m, 1))
        val rep = repay(now + 1, b, Some(pot))
        burnUnits(now + 2, b, out(rep, 0), bob)
        cancelOffer(now + 2, out(m, 2))
      case Right(back) =>
        closeSale(now, back.fold(b)(t => b.copy(held = out(t, 0))), pot, offer, PathCancel)
      case Left(p) => closeSale(now, b, pot, offer, p)
    }
    endRun()
  }

  /**
   * Charlie's match was not made, and the ask is spent: by Erin's cancel (`way` PathCancel, the unit in `b.held`), by somebody
   * else's refund to her (PathBack), or by somebody else's purchase (PathSold). Alice repays, Erin burns the units if she has
   * the unit, and Bob takes his offer back. A sold unit's holder is who may claim the settlement: it is left on chain.
   */
  protected def closeSale(at: Int, b: Bond, pot: InputUTXO, offer: InputUTXO, way: String): Unit = {
    val sold = way == PathSold
    val why = if (sold) "sold to a third party: somebody else bought the unit from Erin's ask, and the settlement is for the unit's holder"
      else if (way == PathBack) "the sale was NOT made: somebody else refunded the ask to Erin"
      else "the sale was NOT made: Bob's offer does not pay what the ask asks by now, or is gone"
    closed += runName -> why
    println(s"  CLOSING: $why. Alice repays, ${if (sold) "" else "Erin burns the units "}and Bob cancels his offer")
    val settlement = out(repay(at + 1, b, Some(pot)), 0)
    if (!sold) {
      // Once the burn is saved the unit's box is spent, and the saved transaction is used as it is.
      val unit = if (way == PathCancel || isSaved(step + 1)) b.held
        else unitAt(b.asset, erin).getOrElse(sys.error(s"the unit ${b.asset} is no longer at Erin's script"))
      burnUnits(at + 2, b.copy(held = unit), settlement, erin)
    }
    cancelOffer(at + 2, offer)
    println(if (sold) s"  CLOSED: the unit was sold to a third party; left on chain is the settlement ${settlement.id}, which the unit's holder claims"
      else "  CLOSED: the sale was not made, and nothing of this run is left on chain but the wallets' boxes")
  }

  /** An order cancelled; then bond G: covenant, an order naming the standard fill guard, direct fill, early repayment, burn. */
  protected def guardRun(h: Int, price: Long, pricing: () => InputUTXO): Unit = {
    beginRun("guard", "an order cancelled; bond G: covenant, filled directly under the standard fill guard, repaid early")
    val q = Quote(guard = standardGuard)
    val w = worldOf(h, h + 2000L, 15000L, cover200(price, principalUnits), principalUnits, GuardedFirst)
    postAndCancel(h + 1, w, q)
    val order = postOrder(h + 3, w, q)
    val now = arrive(h + 4)
    val pool = pricing()
    // The same order with the least collateral the guard takes at the oracle price, and with 1 nanoERG less. Neither is on chain.
    val least = ((BigInt(priceIn(pool)) * principalUnits * w.terms(12) + 999999L) / 1000000L).toLong
    def thin(label: String, collateral: Long): Step = {
      val x = w.copy(collateralErg = collateral)
      val box = quoted(x, q, principalUnits).order.setCreationHeight(order.input.getCreationHeight)
      directFill(now, label, x, box.toInput(chain, ErgoId.create(dummyTxId), 99.toShort), bob, q, Seq(pool))
    }
    // A fill set aside earlier that is in a block by now is the step, and the controls are past.
    foreignSpend(order)
    twin(thin("twin: Bob fills an order with collateral at exactly the covenant ratio", least))
    no(thin("control: Bob fills an order with collateral 1 nanoERG under the covenant ratio", least - 1L))
    val b = fillDirect(h + 4, w, order, bob, q, Seq(pricing()))
    val s = startOf(b.bond)
    val rep = repay(s + 1, b, None)
    burnUnits(s + 2, b, out(rep, 0), bob)
    endRun()
  }

  /**
   * A yield line from `from` to the order's expiry whose least principal at `from` is the runner's principal or just under
   * it. The yield rises by a quarter over the line, faster than the blocks to maturity run out, so the least principal
   * never rises while the order can fill.
   */
  protected def lineFor(w: W, from: Int): Seq[Long] = {
    val over = (FiStandardPricing.owed(w.terms) - principalUnits) * FiStandardPricing.Year
    val by = BigInt(principalUnits) * (w.maturity - from)
    val rate = ((over + by - 1) / by).toLong
    Seq(from.toLong, rate, w.terms(4), rate * 5L / 4L)
  }

  /**
   * A priced order cancelled; then bond P: covenant, a priced order naming the standard fill guard, filled from Bob's offer
   * under the standard collateral policy, early repayment, burn, cancel of the offer.
   */
  protected def pricedRun(h: Int, price: Long, pricing: () => InputUTXO): Unit = {
    beginRun("priced", "a priced order cancelled; bond P: covenant, a priced order filled from Bob's lend offer under the collateral policy, repaid early")
    val w = worldOf(h, h + 2000L, 15000L, coverPolicy(price, offeredRepayment), offeredRepayment, GuardedFirst)
    // The order's own least principal is half of what its yield line asks for: a principal between the two is refused by the line.
    val q = Quote(standardGuard, lineFor(w, h), math.max(principalUnits / 2L, 1L))
    postAndCancel(h + 1, w, q)
    val policy = standardPolicy
    val bounds = Bounds(couponOf(principalUnits), Coupons, 2000L, CovenantPeriod.toLong, 1000L)
    canStillFill(arrive(h + 3), w)
    val offer = postOffer(h + 3, w, bounds, policy, primary = true, h + 400L)
    val order = postOrder(h + 4, w, q, Some(offer))
    val now = arrive(h + 5)
    val pool = pricing()
    val (rate, span) = FiStandardPricing.lineAt(q.line, now)
    val least = FiStandardPricing.leastPrincipal(w.terms, rate, span, w.maturity - now)
    println(s"  the yield line asks for a principal of $least raw SigUSD at $now; the order's own least is ${q.least}")
    foreignSpend(order)
    twin(directFill(now, s"twin: Bob fills the priced order himself at the yield line's least principal, $least raw SigUSD", w, order, bob, q, Seq(pool), least))
    no(directFill(now, "control: Bob fills the priced order 1 raw SigUSD under the yield line's least principal", w, order, bob, q, Seq(pool), least - 1L))
    val (b, left) = fillFromOffer(h + 5, w, order, offer, policy, q, Seq(pricing()))
    val s = startOf(b.bond)
    val rep = repay(s + 1, b, None)
    burnUnits(s + 2, b, out(rep, 0), bob)
    cancelOffer(s + 2, left)
    endRun()
  }

  /** The hash of every script and expression the runs use: a state directory belongs to one set of contracts. */
  protected def contractsId: String = {
    val (f, m, s) = (fi(chain), mk(chain), shares(chain))
    val trees = Seq(f.couponVault, f.tokenBond, m.token.order, m.token.pricedOrder, m.token.offer, s.vault, s.mint, scripts(chain).vault,
      marketOf(chain, TokenBond).pricedAsk).map(_.propBytes) ++
      Seq(f.payout, f.tokenCovenant, m.token.guard, m.token.policy, m.token.yieldOrder, m.token.accruedAsk, alwaysTrue(chain)).map(_.valueBytes)
    Blake2b256.hash(trees.flatMap(t => Blake2b256.hash(t).toSeq).toArray).map("%02x".format(_)).mkString
  }

  /**
   * The height and price a submitted run is planned at. A directory with a signed transaction keeps the ones it was
   * started with, and is refused with another principal or other contracts; one without is planned from now, since an
   * order planned at an old height may never fill. `kept` is the directory's params: height, price, principal, contracts.
   */
  protected def planOf(started: Boolean, kept: Option[String], height: => Int, price: => Long): (Int, Long) =
    if (!started) (height, price) else {
      val p = kept.getOrElse(sys.error("this state directory holds transactions but no params")).trim.split(' ')
      require(p.length == 4 && p(3) == contractsId, "this state directory was started with other contracts: use a new one")
      require(p(2).toLong == principalUnits, "this state directory was started with another principal")
      (p(0).toInt, p(1).toLong)
    }
  protected def planText(height: Int, price: Long): String = s"$height $price $principalUnits $contractsId"

  /** Which optional actors a run needs. */
  protected val Needs: Map[String, Seq[String]] = Map("cycle" -> Seq.empty, "liquidate" -> Seq.empty,
    "shares" -> Seq("DAVID", "ERIN"), "sale" -> Seq("ERIN"), "guard" -> Seq.empty, "priced" -> Seq.empty)

  /** The runs in order; signing only, each is planned from where the last one ended. */
  protected def runs(h: Int, price: Long, pricing: () => InputUTXO): Seq[(String, () => Unit)] = {
    def base: Int = if (live) h else math.max(h, highest)
    Seq(
      "cycle" -> (() => cycleRun(base, price, pricing)),
      "liquidate" -> (() => liquidateRun(base, price)),
      "shares" -> (() => sharesRun(base, price)),
      "sale" -> (() => saleRun(base, price, pricing)),
      "guard" -> (() => guardRun(base, price, pricing)),
      "priced" -> (() => pricedRun(base, price, pricing)))
  }
}

/**
 * The FI Standard runs against a real node: every transaction of six bond lifecycles, built from the
 * real wallets and the real oracle box and signed, WITHOUT submitting. Later transactions spend the
 * outputs of earlier signed ones; heights still in the future are pinned.
 *
 *   sbt "Test/runMain org.lithosprotocol.sigmafi.specs.bonds.FiLive <path to .env> [principal raw units, default 100]"
 *
 * The .env supplies NODE_URL, the BORROWER/LENDER/KEEPER mnemonics and expected addresses, and
 * optionally DAVID_MNEMONIC and ERIN_MNEMONIC (with optional *_EXPECTED_ADDRESS). Signing only, a missing
 * David or Erin is derived (EIP-3 index 1 of LENDER, of KEEPER) and reported; where a wallet lacks ERG or
 * SigUSD a stand-in box is used and reported.
 *
 * SUBMITTING, which spends real funds, is a separate mode for one run at a time:
 *
 *   ... FiLive <path to .env> <principal> submit <cycle|liquidate|shares|sale|guard|priced> <state directory>
 *
 * It refuses to start if the run needs a missing actor or, signed first without sending, any stand-in
 * box. Each transaction is signed, saved to the state directory, sent, and waited on until its first input
 * is spent by it in a block (spent by another transaction: STOP, except for the ask and Bob's offer, below).
 * Steps wait for the heights they need.
 * A step that shows a box spent before the step landed is set aside and built again, at most 3 times. Its file NN.json
 * becomes NN.dead-K.json; if that transaction lands after all, the file is put back and the run goes on from it.
 * Started again with the same state directory it picks up where it stopped, re-sending a saved
 * transaction that never landed, but not an order it is too late for. A step still unmined after its window is cleared by
 * deleting its saved file and resuming. The file `path` records a run that left its usual way. The controls stay sign-only.
 *
 * DEADLINES. h is the planned height, s the bond's start; each transaction must be in a block BEFORE the height given.
 *   cycle: the fill h + 200, coupon 0 s + 250, the claim (from 16 blocks after coupon 0) s + 370, coupon 1 s + 490, the
 *     record s + 607, the cure (from 9 blocks after the record) the deadline the record wrote, the repayment s + 730
 *   liquidate: the fill h + 100, coupon 0 s + 40
 *   shares: the fill h + 200, coupon 0 s + 39, the collect (from 16 blocks after coupon 0) s + 55, the repayment s + 70
 *   sale: the fill h + 200, and 6 blocks after it was built; coupon 0 s + 246, the match (from s + 7) s + 46,
 *     and built by s + 41 (by s + 44 at a principal of 1000, by s + 49 at 100); the repayment s + 486. When the match can
 *     no longer be built, the sale is not made and the runner closes the run instead: Erin cancels the ask, Alice repays
 *     with the pot, Erin burns the units, Bob cancels the offer. When somebody else refunds the ask to Erin (from s + 400)
 *     her cancel is left out; when somebody else buys the unit, so is the burn, and the settlement is for the unit's
 *     holder. It is then reported as closed, not as completed. Bob's offer spent by somebody else needs no cancel
 *   guard, priced: the fill h + 200, the repayment s + 480; the cancel of the first order has none. An order is posted
 *     only while more than 30 blocks are left to its expiry and more than 15 to the last start its coupons allow
 *     (liquidate: until h + 83); after that the run stops, and Bob's offer, if it is on chain, is cancelled
 * A fill, a match, a record or a cure that shows the oracle box must also land before that box is spent, or is built again.
 * This runner cannot finish a run that misses any other. An unfilled order is then cancelled by Alice, and a bond
 * liquidated by anyone, in a transaction built by hand; so once a run has started, keep it running.
 */
object FiLive extends FiLiveFlows {
  import ZcStandardSpecBase._

  private var env: Map[String, String] = Map.empty
  private var client: ErgoClient = _
  private var submitting: Boolean = false
  private var stateDir: java.io.File = _

  override protected def live: Boolean = submitting

  private def fresh(): BlockchainContext =
    client.execute(new java.util.function.Function[BlockchainContext, BlockchainContext] {
      def apply(c: BlockchainContext): BlockchainContext = c
    })

  private def proverOf(ctx: BlockchainContext, key: String, index: Int): ErgoProver = ctx.newProverBuilder()
    .withMnemonic(Mnemonic.create(env(key + "_MNEMONIC").toCharArray, Array.emptyCharArray), false)
    .withEip3Secret(index).build()

  // The base trait's fixed test keys, replaced by the real wallets so the builders make real boxes.
  override protected def borrower(ctx: BlockchainContext): ErgoProver = alice.prover
  override protected def lender(ctx: BlockchainContext): ErgoProver = bob.prover
  override protected def executor(ctx: BlockchainContext): ErgoProver = charlie.prover
  override protected def borrowerTree(ctx: BlockchainContext): Contract = alice.tree
  override protected def lenderTree(ctx: BlockchainContext): Contract = bob.tree

  override protected def signer(c: BlockchainContext, a: Actor): ErgoProver = proverOf(c, a.key, a.index)
  override protected def txCtx(): BlockchainContext = fresh()
  override protected def chainHeight(): Int = nodeHeight()

  // ─── node ────────────────────────────────────────────────────────────────

  private def http(path: String, body: String = null): String = {
    val c = new java.net.URL(env("NODE_URL") + path).openConnection().asInstanceOf[java.net.HttpURLConnection]
    c.setConnectTimeout(10000); c.setReadTimeout(30000)
    if (body != null) {
      c.setRequestMethod("POST"); c.setRequestProperty("Content-Type", "application/json"); c.setDoOutput(true)
      val os = c.getOutputStream
      try os.write(body.getBytes("UTF-8")) finally os.close()
    }
    val is = if (c.getResponseCode >= 400) c.getErrorStream else c.getInputStream
    val s = scala.io.Source.fromInputStream(is)
    try s.mkString finally s.close()
  }

  private def boxIds(json: String): Seq[String] =
    """"boxId"\s*:\s*"([0-9a-f]{64})"""".r.findAllMatchIn(json).map(_.group(1)).toSeq.distinct

  private def walletBoxes(ctx: BlockchainContext, a: Actor): Seq[InputUTXO] = {
    val ids = boxIds(http("/blockchain/box/unspent/byAddress?offset=0&limit=100", "\"" + a.address + "\""))
    if (ids.isEmpty) Seq.empty else ctx.getBoxesById(ids: _*).toSeq.map(b => InputUTXO(b))
  }

  private def realOracle(ctx: BlockchainContext): InputUTXO = {
    val ids = boxIds(http(s"/blockchain/box/unspent/byTokenId/$OracleNFT?offset=0&limit=5"))
    require(ids.size == 1, s"expected one oracle pool box, found ${ids.size}")
    InputUTXO(ctx.getBoxesById(ids.head).head)
  }

  private def nodeHeight(): Int =
    """"fullHeight"\s*:\s*(\d+)""".r.findFirstMatchIn(http("/info")).map(_.group(1).toInt).getOrElse(sys.error("no height from the node"))

  override protected def pending(id: String): Boolean =
    Try(http(s"/transactions/unconfirmed/byTransactionId/$id").contains(id)).getOrElse(false)

  private def boxJson(boxId: String): String = http(s"/blockchain/box/byId/$boxId")
  private def spender(json: String): Option[String] =
    """"spentTransactionId"\s*:\s*"([0-9a-f]{64})"""".r.findFirstMatchIn(json).map(_.group(1))
  /** Both from the node's indexer. */
  override protected def spentBy(boxId: String): Option[String] = Try(spender(boxJson(boxId))).toOption.flatten
  override protected def unspent(boxId: String): Boolean =
    Try(boxJson(boxId)).toOption.exists(j => boxIds(j).contains(boxId) && spender(j).isEmpty)
  override protected def send(signed: SignedTransaction): Unit = fresh().sendTransaction(signed)

  /** Submitting: waits until a transaction built now lands at or after `planned`; returns the node height. */
  override protected def arrive(planned: Int): Int = if (!live) planned else {
    var h = nodeHeight()
    var waited = 0
    while (h < planned - 1) {
      val left = planned - 1 - h
      if (left <= 30 || waited % 15 == 0) println(s"        height $h, waiting for ${planned - 1} (about ${left * 2} minutes)")
      Thread.sleep(60000L); waited += 1; h = nodeHeight()
    }
    h
  }

  private def stateFile(n: Int): java.io.File = new java.io.File(stateDir, f"$n%02d.json")

  override protected def isSaved(n: Int): Boolean = live && stateFile(n).exists

  override protected def saved(n: Int): Option[SignedTransaction] =
    if (!isSaved(n)) None else {
      val src = scala.io.Source.fromFile(stateFile(n))
      try Some(fresh().signedTxFromJson(src.mkString)) finally src.close()
    }

  override protected def keep(n: Int, signed: SignedTransaction): Unit = {
    val w = new java.io.PrintWriter(stateFile(n))
    try w.write(signed.toJson(false)) finally w.close()
  }

  /** The files of step `n` that were set aside, by number. */
  private def deadFiles(n: Int): Seq[(Int, java.io.File)] = {
    val name = f"$n%02d\\.dead-(\\d+)\\.json".r
    Option(stateDir.listFiles).toSeq.flatten.flatMap(f => f.getName match {
      case name(k) => Some(k.toInt -> f)
      case _ => None
    }).sortBy(_._1)
  }
  private def move(from: java.io.File, to: java.io.File): Unit = require(!to.exists && from.renameTo(to), s"cannot rename $from to $to")

  override protected def drop(n: Int): Unit =
    move(stateFile(n), new java.io.File(stateDir, f"$n%02d.dead-${deadFiles(n).lastOption.fold(1)(_._1 + 1)}%d.json"))
  override protected def dead(n: Int): Seq[SignedTransaction] = if (!live) Seq.empty else deadFiles(n).map { case (_, f) =>
    val src = scala.io.Source.fromFile(f)
    try fresh().signedTxFromJson(src.mkString) finally src.close()
  }
  override protected def restore(n: Int, k: Int): Unit = {
    val was = deadFiles(n)(k)._2
    if (isSaved(n)) drop(n)
    move(was, stateFile(n))
  }

  private def pathFile: java.io.File = new java.io.File(stateDir, "path")
  override protected def path: Option[String] = if (!live || !pathFile.exists) None else {
    val src = scala.io.Source.fromFile(pathFile)
    try Some(src.mkString.trim) finally src.close()
  }
  override protected def takePath(p: String): Unit = if (live) {
    val w = new java.io.PrintWriter(pathFile)
    try w.write(p) finally w.close()
  }

  /** `body`, tried again a few times while the node does not answer; then the run stops. */
  private def answered[A](what: String, left: Int = Retries)(body: => A): A = Try(body) match {
    case Success(a) => a
    case Failure(_) if left > 0 => pause(5000L); answered(what, left - 1)(body)
    case Failure(e) => sys.error(s"the node does not say $what (${first(e)}). Run again with the same state directory")
  }

  /** The bond holds units of `asset` too, so an answer that names no box is not one. */
  override protected def unitAt(asset: ErgoId, a: Actor): Option[InputUTXO] = answered(s"which boxes hold $asset") {
    val ids = boxIds(http(s"/blockchain/box/unspent/byTokenId/$asset?offset=0&limit=100"))
    require(ids.nonEmpty, "no box")
    fresh().getBoxesById(ids: _*).toSeq.map(b => InputUTXO(b)).find(_.contract == a.tree)
  }

  /**
   * The node orders context variables its own way, so a transaction carrying two of them can get an id
   * there that differs from the one computed here. It is the same transaction if every output, rebuilt
   * under the node's id, has exactly the box id the node reports for that output.
   */
  override protected def sameOutputs(signed: SignedTransaction, other: String): Boolean = answered(s"what the outputs of $other are") {
    val theirs = boxIds(http(s"/blockchain/transaction/byId/$other").split("\"outputs\"")(1))
    val made = signed.getOutputsToSpend.asScala.toSeq
    val ours = made.zipWithIndex.map { case (b, i) =>
      InputUTXO(b).toUTXO.setCreationHeight(b.getCreationHeight).toInput(fresh(), ErgoId.create(other), i.toShort).id.toString
    }
    ours.nonEmpty && ours == theirs.take(ours.size) && theirs.size == ours.size
  }

  // ─── main ────────────────────────────────────────────────────────────────

  private val usage = "submit mode: <path to .env> <principal raw units> submit <cycle|liquidate|shares|sale|guard|priced> <state directory>"

  def main(args: Array[String]): Unit = {
    require(args.nonEmpty, "usage: FiLive <path to .env> [principal in raw SigUSD units, default 100]")
    val src = scala.io.Source.fromFile(args(0))
    env = try src.getLines().map(_.trim).filter(l => l.nonEmpty && !l.startsWith("#") && l.indexOf('=') > 0)
      .map(l => l.take(l.indexOf('=')).trim -> l.drop(l.indexOf('=') + 1).trim.stripPrefix("\"").stripSuffix("\"")).toMap
    finally src.close()
    val principal = if (args.length > 1) args(1).toLong else 100L
    val which = if (args.length > 2) {
      require(args.length == 5 && args(2) == "submit" && Needs.contains(args(3)), usage)
      submitting = true
      stateDir = new java.io.File(args(4))
      stateDir.mkdirs()
      Some(args(3))
    } else None
    client = RestApiErgoClient.create(env("NODE_URL"), NetworkType.MAINNET, "",
      RestApiErgoClient.getDefaultExplorerUrl(NetworkType.MAINNET))
    sys.exit(run(fresh(), principal, which))
  }

  private def actorOf(ctx: BlockchainContext, role: String, display: String): Actor = {
    val fallback = Map("DAVID" -> "LENDER", "ERIN" -> "KEEPER")
    if (env.contains(role + "_MNEMONIC")) {
      val prover = proverOf(ctx, role, 0)
      val address = prover.getEip3Addresses.get(0)
      val expected = env.get(role + "_EXPECTED_ADDRESS")
      if (fallback.contains(role)) require(expected.forall(_ == address.toString), s"$role mnemonic does not give its expected address")
      else require(expected.contains(address.toString), s"$role mnemonic does not give its expected address")
      Actor(role, display, role, 0, prover, address)
    } else {
      require(fallback.contains(role), s"${role}_MNEMONIC is missing")
      val prover = proverOf(ctx, fallback(role), 1)
      Actor(role, display, fallback(role), 1, prover, prover.getEip3Addresses.get(0), standIn = true)
    }
  }

  private def run(ctx: BlockchainContext, principal: Long, which: Option[String]): Int = {
    chain = ctx
    principalUnits = principal
    actors = Roles.map { case (role, display) => role -> actorOf(ctx, role, display) }.toMap
    actors.values.filter(_.standIn).toSeq.sortBy(_.role).foreach { a =>
      println(s"STAND-IN ACTOR ${a.tag}: no ${a.role}_MNEMONIC; derived from ${a.key} at EIP-3 index 1")
    }
    val missing = which.toSeq.flatMap(Needs).filter(r => actors(r).standIn)
    if (live && missing.nonEmpty) {
      println(s"Not submitting the ${which.get} run: it needs ${missing.mkString(" and ")}, missing from the .env (${missing.map(_ + "_MNEMONIC").mkString(", ")}).")
      return 1
    }
    // A started run keeps the height and price it was planned at, so a second start rebuilds the same terms.
    val params = if (live) new java.io.File(stateDir, "params") else null
    val started = live && stateFile(1).exists
    val keptParams = if (live && params.exists) {
      val src = scala.io.Source.fromFile(params)
      try Some(src.mkString) finally src.close()
    } else None
    val oracle = realOracle(ctx)
    val (h, price) = planOf(started, keptParams, nodeHeight(), oracle.parseReg[Long](0))
    if (live && !started) {
      val w = new java.io.PrintWriter(params)
      try w.write(planText(h, price)) finally w.close()
      pathFile.delete()
    }
    val age = nodeHeight() - oracle.input.getCreationHeight
    println(if (live) s"SUBMITTING the ${which.get} run to mainnet. Planned at height $h, state in $stateDir."
            else s"SIGN-ONLY, nothing is submitted. Node height $h, mainnet.")
    println(f"Oracle pool box ${oracle.id.toString.take(12)}…: $price nanoERG per USD (1 ERG = ${1e9 / price}%.4f USD), $age blocks old")
    println(s"Principal $principal raw SigUSD units (${principal / 100.0} SigUSD); repayment the same, and $BatcherUsd more on the bonds Bob's offer pays for; coupons ${couponOf(principal)} each, 3 of them")
    println("Actors: ALICE = BORROWER, BOB = LENDER, CHARLIE = KEEPER, DAVID, ERIN")
    println("\nWallets (real boxes on chain; boxes holding any token but SigUSD are left alone):")
    Roles.foreach { case (role, _) =>
      val a = actors(role)
      val boxes = walletBoxes(ctx, a)
      purse += role -> boxes
      val usable = boxes.filter(plain)
      println(f"  ${a.tag}%-8s ${boxes.size}%3d boxes, ${usable.map(_.value).sum / 1e9}%.4f ERG and ${usable.map(b => usdIn(b.tokens)).sum}%d SigUSD units usable" +
        f" (${boxes.size - usable.size} hold other tokens)")
      println(s"FIHAVE|${a.tag}|ERG|${usable.map(_.value).sum}")
      println(s"FIHAVE|${a.tag}|SIGUSD|${usable.map(b => usdIn(b.tokens)).sum}")
    }
    val pricing: () => InputUTXO = () => if (live) realOracle(fresh()) else oracle
    val chosen = runs(h, price, pricing).filter(r => which.forall(_ == r._1))

    // Submitting a fresh run: sign it first without sending; any stand-in box means a wallet is short.
    val resumed = live && stateFile(1).exists
    if (resumed) println("\nResuming a started run: the preflight is skipped.")
    if (live && !resumed) {
      println("\nPREFLIGHT: the run signed without sending, from the wallets as they are")
      val wallets = purse
      submitting = false
      val dry = Try(chosen.head._2())
      submitting = true
      val short = standIns ++ (if (dry.isSuccess) lacking(which.get, wallets) else Nil)
      purse = wallets
      standIns = Seq.empty
      highest = 0
      if (dry.isFailure || short.nonEmpty || failures.nonEmpty) {
        dry.failed.foreach(e => println(s"  preflight stopped: ${first(e)}"))
        short.foreach(s => println(s"  short: $s"))
        failures.foreach(f => println(s"  problem: $f"))
        println("  Not submitting: the wallets above must hold these amounts themselves, and every step must sign.")
        return 1
      }
      println("\nPREFLIGHT clean. SUBMITTING.")
    }
    allowStandIns = !live

    val done = chosen.map { case (name, body) =>
      Try(body()) match {
        case Success(_) => name -> true
        case Failure(e) =>
          if (!failures.exists(_.contains(first(e)))) failures :+= s"$name: ${first(e)}"
          println(s"  run stopped: ${e.getMessage}")
          name -> false
      }
    }
    println("\nSUMMARY")
    done.foreach { case (name, good) =>
      println(s"  ${if (!good) "STOPPED  " else if (closed.contains(name)) "CLOSED   " else "completed"}  $name${closed.get(name).map(": " + _).getOrElse("")}")
    }
    failures.distinct.foreach(f => println(s"  problem: $f"))
    if (standIns.nonEmpty) println(s"  stand-in boxes: ${standIns.mkString("; ")}")
    actors.values.filter(_.standIn).foreach(a => println(s"  stand-in actor: ${a.tag} (EIP-3 index 1 of ${a.key})"))
    println(if (live) s"  Transactions are saved in $stateDir." else "  Nothing was submitted.")
    if (failures.isEmpty && closed.isEmpty && done.forall(_._2)) 0 else 1
  }
}
